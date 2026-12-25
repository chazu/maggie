package vm

import (
	"context"
	"encoding/binary"
	"runtime"
	"slices"
	"sync"
	"unsafe"
	"weak"
)

// Channels and processes that live on another node. One that is sent to
// another node arrives there as a reference to the original, which works for as
// long as the connection. Having it is what allows its use.

type references struct {
	refsMu     sync.Mutex
	exports    map[uint64]*export
	exportIDs  map[unsafe.Pointer]uint64
	lastExport uint64
	imports    map[importKey]weak.Pointer[remoteRef]
}

// export is something of this node that the other one has a reference to.
type export struct {
	value Value
	count uint64 // how often it was sent, less what the other node has released
	code  bool   // it belongs to code from the other node
}

// importKey tells apart what this program and the other node's code got.
type importKey struct {
	id   uint64
	code bool
}

// remoteRef is a RemoteProcess or a RemoteChannel.
type remoteRef struct {
	heapHeader
	*refState
}

// refState outlives the remoteRef, to tell the other node that it is gone.
type refState struct {
	n        *Node
	id       uint64
	name     string     // of a process that was registered by name; it has no id
	code     bool       // it belongs to code that this node sent
	space    *codeSpace // of the code that has the reference, if it is not this program
	capacity int

	count uint64 // how often it was received
	inbox inbox
}

func (r *references) init() {
	r.exports = map[uint64]*export{}
	r.exportIDs = map[unsafe.Pointer]uint64{}
	r.imports = map[importKey]weak.Pointer[remoteRef]{}
}

func (r *references) clear() {
	r.refsMu.Lock()
	defer r.refsMu.Unlock()
	r.init()
}

func (r *references) share(v Value, code bool) (uint64, *export) {
	r.refsMu.Lock()
	defer r.refsMu.Unlock()
	id, ok := r.exportIDs[v.ptr]
	if !ok {
		r.lastExport++
		id = r.lastExport
		r.exportIDs[v.ptr] = id
		r.exports[id] = &export{value: v, code: code}
	}
	r.exports[id].count++
	return id, r.exports[id]
}

func (r *references) release(id, count uint64) {
	r.refsMu.Lock()
	defer r.refsMu.Unlock()
	if ex := r.exports[id]; ex != nil {
		if ex.count -= min(count, ex.count); ex.count == 0 {
			delete(r.exports, id)
			delete(r.exportIDs, ex.value.ptr)
		}
	}
}

func (r *references) exported(id uint64) *export {
	r.refsMu.Lock()
	defer r.refsMu.Unlock()
	return r.exports[id]
}

func (n *Node) spaceOf(ex *export) *codeSpace {
	if ex.code {
		return n.space
	}
	return nil
}

func remoteRefOf(v Value) *remoteRef {
	if v.ptr != nil && (v.hi == kindRemoteChannel || v.hi == kindRemoteProcess) {
		return (*remoteRef)(v.ptr)
	}
	return nil
}

func (e *encoder) reference(v Value) {
	if r := remoteRefOf(v); r != nil {
		switch {
		case r.n != e.n:
			e.fail("%s%s belongs to another node: it cannot be passed on to a third one", withArticle(e.vm.ClassFor(v).Name), e.where)
		case r.name != "":
			e.b = append(e.b, wireNamed)
			e.string(r.name)
		default:
			e.b = append(e.b, wireYours)
			e.uvarint(r.id)
		}
		return
	}
	id, ex := e.n.share(v, e.forCode)
	e.shared = append(e.shared, id)
	flags := byte(0)
	if ex.code {
		flags = flagCode
	}
	if isProcessValue(v) {
		e.b = append(e.b, wireProcess, flags)
		e.uvarint(id)
		return
	}
	e.b = append(e.b, wireChannel, flags)
	e.uvarint(id)
	e.uvarint(uint64((*ChannelObject)(v.ptr).Cap()))
}

func (d *decoder) reference(tag byte) Value {
	n := d.n
	switch tag {
	case wireNamed:
		return processToValue(n.processNamed(d.string()))
	case wireYours:
		if ex := n.exported(d.uvarint()); ex != nil {
			return ex.value
		}
		d.fail("the other node sent something that it has released")
	}
	code := d.byte()&flagCode != 0
	id, kind, capacity := d.uvarint(), kindRemoteProcess, 0
	if tag == wireChannel {
		kind, capacity = kindRemoteChannel, int(d.uvarint())
	}
	key := importKey{id, d.space != nil}
	n.refsMu.Lock()
	defer n.refsMu.Unlock()
	r := n.imports[key].Value()
	if r == nil {
		r = &remoteRef{refState: &refState{n: n, id: id, code: code, space: d.space, capacity: capacity}}
		runtime.AddCleanup(r, (*refState).dropped, r.refState)
		n.imports[key] = weak.Make(r)
	}
	r.count++
	return makeHeap(kind, unsafe.Pointer(r))
}

// dropped runs when nothing here refers to the reference any more.
func (r *refState) dropped() {
	n := r.n
	n.refsMu.Lock()
	key := importKey{r.id, r.space != nil}
	if n.imports[key].Value() == nil {
		delete(n.imports, key)
	}
	n.refsMu.Unlock()
	in := &r.inbox
	in.mu.Lock()
	defer in.mu.Unlock()
	in.dropped = true
	r.giveBack()
	r.release()
}

// release tells the other node that this reference is gone, once no more
// values from the channel can arrive. The inbox is locked.
func (r *refState) release() {
	if in := &r.inbox; in.dropped && len(in.calls) == 0 {
		_ = r.n.post(frameRelease, binary.AppendUvarint(binary.AppendUvarint(nil, r.id), r.count))
	}
}

// answer is what came of a call.
type answer struct {
	status byte
	v      Value
	err    error
}

// await waits for the answer to a call that start makes.
func (n *Node) await(start func(done func(byte, Value, error)) (uint64, error)) answer {
	arrived := make(chan answer, 1)
	call, err := start(func(status byte, v Value, err error) { arrived <- answer{status, v, err} })
	if err != nil {
		return answer{replyFailed, Nil, err}
	}
	select {
	case a := <-arrived:
		return a
	case <-n.vm.killSignal():
		n.cancel(call)
		n.vm.abortIfKilled()
		return answer{replyFailed, Nil, failf("the process was terminated")}
	}
}

// ---------------------------------------------------------------------------
// Processes
// ---------------------------------------------------------------------------

func (n *Node) processRef(name string) Value {
	return makeHeap(kindRemoteProcess, unsafe.Pointer(&remoteRef{refState: &refState{n: n, name: name, space: n.vm.codeSpace()}}))
}

// processNamed answers a process here for the other node.
func (n *Node) processNamed(name string) *ProcessObject {
	if !n.allowed.Message {
		panic(failf("the node does not let this one, whose id is %s, send messages to processes there", n.id))
	}
	proc := n.vm.getProcess(n.vm.LookupProcessName(name))
	if proc == nil {
		panic(failf("no process is registered as %s on the other node", name))
	}
	return proc
}

// target writes which process a frame is for.
func (r *refState) target(b []byte) []byte {
	if r.name != "" {
		return appendString(append(b, 1), r.name)
	}
	return binary.AppendUvarint(append(b, 0), r.id)
}

func (d *decoder) target() (*ProcessObject, *codeSpace) {
	if d.byte() == 1 {
		return d.n.processNamed(d.string()), nil
	}
	if ex := d.n.exported(d.uvarint()); ex != nil && isProcessValue(ex.value) {
		return (*ProcessObject)(ex.value.ptr), d.n.spaceOf(ex)
	}
	d.fail("the other node sent a message to nothing")
	return nil, nil
}

func (r *refState) codeFlag() byte {
	if r.space != nil {
		return flagCode
	}
	return 0
}

func (r *refState) encoder(header []byte) *encoder {
	e := newEncoder(r.n, header)
	e.withCode, e.forCode = r.code, r.space != nil
	return e
}

// send sends a message to a process, and makes sure only that it is on its way.
func (r *refState) send(sender Value, selector string, payload Value) error {
	r.n.awaitRoom()
	return r.encoder(appendString(r.target(nil), selector)).send(frameSend, sender, payload)
}

// request sends a message to a process, and resolves f with its reply.
func (r *refState) request(sender Value, selector string, payload Value, f *FutureObject) error {
	r.n.awaitRoom()
	_, err := r.n.call(r.space, f.settle, func(call uint64) error {
		header := r.target(append(binary.AppendUvarint(nil, call), r.codeFlag()))
		return r.encoder(appendString(header, selector)).send(frameRequest, sender, payload)
	})
	return err
}

func (n *Node) receiveMessage(d *decoder, call uint64) {
	toCode := call != 0 && d.byte()&flagCode != 0
	proc, space := d.target()
	selector := d.string()
	vs := d.valuesIn(space, 2)
	if call != 0 {
		f := NewFuture(n.vm)
		f.onDone = func() {
			if failure := f.failure; failure != Nil {
				n.reply(call, replyException, failure, toCode, false)
			} else {
				n.reply(call, replyValue, f.result, toCode, false)
			}
		}
		n.vm.request(proc, vs[0], selector, vs[1], f)
		return
	}
	if !proc.mailbox.TrySend(n.vm.CreateMailboxMessage(vs[0], selector, vs[1])) && !proc.isDone() {
		d.fail("a message was lost, because the mailbox of the process is full")
	}
}

func (n *Node) receiveTerminate(d *decoder) {
	if ex := n.exported(d.uvarint()); ex != nil && isProcessValue(ex.value) {
		n.vm.FinishProcess((*ProcessObject)(ex.value.ptr), ExitSignal("shutdown", Nil))
	}
}

const monitorNow = 2 // reply at once, if only to say that the process is running

// monitor asks how a process ended, or whether it has. The answer is an Array
// of the reason, the result, the exception and the trouble with sending these.
func (r *refState) monitor(flags byte, done func(byte, Value, error)) (uint64, error) {
	return r.n.call(r.space, done, func(call uint64) error {
		return r.n.post(frameMonitor, r.target(append(binary.AppendUvarint(nil, call), flags|r.codeFlag())))
	})
}

func (n *Node) receiveMonitor(d *decoder, call uint64) {
	flags := d.byte()
	var proc *ProcessObject
	var space *codeSpace
	if err := d.run(func() { proc, space = d.target() }); err != nil {
		n.replyEnd(call, n.vm.Symbols.SymbolValue("noprocess"), err)
		return
	}
	if flags&monitorNow != 0 && !proc.isDone() {
		n.replyStatus(call, replyEmpty)
		return
	}
	cancelled := make(chan struct{})
	n.serve(call, sync.OnceFunc(func() { close(cancelled) }))
	proc.waiters.Add(1)
	go func() {
		defer n.served(call)
		select {
		case <-cancelled:
			proc.waiters.Add(-1)
		case <-proc.ended():
			n.vm.unreported.Delete(proc)
			reason := proc.ExitReason()
			why, exception := n.vm.exitReasonToValue(reason), reason.ExceptionValue
			err := n.tryReply(call, replyValue, n.vm.NewArrayWithElements([]Value{why, reason.Result, exception, Nil}), flags&flagCode != 0, space != nil)
			if err != nil {
				n.replyEnd(call, why, err)
			}
		}
	}()
}

// replyEnd is the reply to receiveMonitor if there is more trouble than news.
func (n *Node) replyEnd(call uint64, reason Value, trouble error) {
	end := []Value{reason, Nil, Nil, n.vm.registry.NewStringValue(trouble.Error())}
	n.reply(call, replyValue, n.vm.NewArrayWithElements(end), false, false)
}

// ---------------------------------------------------------------------------
// Channels
// ---------------------------------------------------------------------------

const (
	channelSend byte = iota
	channelTrySend
	channelReceive
	channelTryReceive
	channelGiveBack // a value that was received, but not used
	channelClose
	channelIsClosed
	channelSize
)

// channelCall asks for an operation on a channel. An answer of replyValue means
// that it has been done; replyEmpty that it would have to wait.
func (r *refState) channelCall(op byte, done func(answer), vs ...Value) (uint64, error) {
	return r.n.call(r.space, func(status byte, v Value, err error) { done(answer{status, v, err}) }, func(call uint64) error {
		header := binary.AppendUvarint(append(binary.AppendUvarint(nil, call), r.codeFlag()), r.id)
		return r.encoder(append(header, op)).send(frameChannel, vs...)
	})
}

func (r *refState) channel(op byte, vs ...Value) answer {
	r.n.awaitRoom()
	return r.n.await(func(done func(byte, Value, error)) (uint64, error) {
		return r.channelCall(op, func(a answer) { done(a.status, a.v, a.err) }, vs...)
	})
}

func (n *Node) receiveChannel(d *decoder, call uint64) {
	toCode := d.byte()&flagCode != 0
	ex := n.exported(d.uvarint())
	if ex == nil || !isChannelValue(ex.value) {
		d.fail("the other node used a channel that does not exist")
	}
	ch := (*ChannelObject)(ex.value.ptr)
	answer := func(v Value) { n.reply(call, replyValue, v, toCode, ex.code) }
	received := func(v Value, ok bool) {
		if ok {
			answer(v)
		} else {
			n.replyStatus(call, replyClosed)
		}
	}
	// wait does what cannot be done at once.
	wait := func(f func(ctx context.Context)) {
		ctx, cancel := context.WithCancel(context.Background())
		n.serve(call, cancel)
		go func() {
			defer cancel()
			defer n.served(call)
			f(ctx)
		}()
	}
	op := d.byte()
	switch op {
	case channelSend, channelTrySend:
		v := d.valueIn(n.spaceOf(ex))
		switch {
		case ch.safeTrySend(v):
			answer(Nil)
		case ch.Closed():
			n.replyStatus(call, replyClosed)
		case op == channelTrySend:
			n.replyStatus(call, replyEmpty)
		default:
			wait(func(ctx context.Context) {
				sent, err := ch.sendCtx(ctx, v)
				switch {
				case sent:
					answer(Nil)
				case err != nil:
					n.replyStatus(call, replyCancelled)
				default:
					n.replyStatus(call, replyClosed)
				}
			})
		}
	case channelGiveBack:
		v := d.valueIn(n.spaceOf(ex))
		if !ch.safeTrySend(v) {
			go func() { _, _ = ch.sendCtx(context.Background(), v) }()
		}
		answer(Nil)
	case channelReceive, channelTryReceive:
		select {
		case v, ok := <-ch.ch:
			received(v, ok)
			return
		default:
		}
		if op == channelTryReceive {
			n.replyStatus(call, replyEmpty)
			return
		}
		wait(func(ctx context.Context) {
			if v, ok, err := ch.ReceiveCtx(ctx); err != nil {
				n.replyStatus(call, replyCancelled)
			} else {
				received(v, ok)
			}
		})
	case channelClose:
		go func() { // which may take a moment
			ch.Close()
			answer(Nil)
		}()
	case channelIsClosed:
		answer(FromBool(ch.Closed()))
	case channelSize:
		answer(FromSmallInt(int64(ch.Size())))
	default:
		d.fail("the other node asked for an unknown operation (%d)", op)
	}
}

// inbox has the processes here that wait for a value from a channel, and the
// calls that are to bring them one. A process may stop waiting while a value is
// on its way, because another case of its select won. The value is kept then
// for the next process here to receive, so that a loop around a select gets
// everything in order. When no process is left that may do so, it goes back.
type inbox struct {
	mu      sync.Mutex
	waiters []chan answer // oldest first
	calls   []*receiveCall
	ready   []answer
	staying map[*ProcessObject]bool // those that have used the channel in a select
	dropped bool                    // nothing refers to the channel any more
}

// stay makes values that proc does not wait for any more wait for it.
func (r *refState) stay(proc *ProcessObject) {
	if proc == nil {
		return
	}
	in := &r.inbox
	proc.mu.Lock()
	defer proc.mu.Unlock()
	if proc.selected[r] || proc.finished.Load() {
		return
	}
	if proc.selected == nil {
		proc.selected = map[*refState]bool{}
	}
	proc.selected[r] = true
	in.mu.Lock()
	defer in.mu.Unlock()
	if in.staying == nil {
		in.staying = map[*ProcessObject]bool{}
	}
	in.staying[proc] = true
}

// leave says that proc has ended.
func (r *refState) leave(proc *ProcessObject) {
	in := &r.inbox
	in.mu.Lock()
	defer in.mu.Unlock()
	delete(in.staying, proc)
	r.giveBack()
}

// giveBack returns the values that nobody here will receive.
func (r *refState) giveBack() {
	in := &r.inbox
	if len(in.staying) > 0 && !in.dropped {
		return
	}
	for _, a := range in.ready {
		_, _ = r.channelCall(channelGiveBack, func(answer) {}, a.v)
	}
	in.ready = nil
}

type receiveCall struct {
	id        uint64
	cancelled bool
}

// startReceive answers where the next value will arrive, or the news that the
// channel is closed, or an error. Whoever does not wait for it must say so.
func (r *refState) startReceive() chan answer {
	in := &r.inbox
	in.mu.Lock()
	defer in.mu.Unlock()
	w := make(chan answer, 1)
	if len(in.ready) > 0 {
		w <- in.ready[0]
		in.ready = in.ready[1:]
		return w
	}
	in.waiters = append(in.waiters, w)
	r.request1()
	return w
}

// request1 makes as many calls as there are processes waiting.
func (r *refState) request1() {
	in := &r.inbox
	for len(in.calls) < len(in.waiters) {
		call := &receiveCall{}
		id, err := r.channelCall(channelReceive, func(a answer) { r.received(call, a) })
		if err != nil {
			r.deliver(answer{replyFailed, Nil, err})
			continue
		}
		call.id = id
		in.calls = append(in.calls, call)
	}
}

// deliver gives a to the process that has waited longest.
func (r *refState) deliver(a answer) {
	in := &r.inbox
	if len(in.waiters) > 0 {
		in.waiters[0] <- a
		in.waiters = in.waiters[1:]
	} else if a.status == replyValue {
		in.ready = append(in.ready, a)
		r.giveBack()
	}
}

func (r *refState) received(call *receiveCall, a answer) {
	in := &r.inbox
	in.mu.Lock()
	defer in.mu.Unlock()
	in.calls = slices.DeleteFunc(in.calls, func(c *receiveCall) bool { return c == call })
	if a.status != replyCancelled {
		r.deliver(a)
	}
	r.request1()
	r.release()
}

// stopReceive says that nobody waits at w any more.
func (r *refState) stopReceive(w chan answer) {
	in := &r.inbox
	in.mu.Lock()
	defer in.mu.Unlock()
	i := slices.Index(in.waiters, w)
	if i < 0 {
		select {
		case a := <-w:
			if a.status == replyValue && len(in.waiters) == 0 {
				in.ready = slices.Insert(in.ready, 0, a)
				r.giveBack()
			} else {
				r.deliver(a)
			}
		default: // it was received
		}
		return
	}
	in.waiters = slices.Delete(in.waiters, i, i+1)
	active := 0
	for _, c := range in.calls {
		if !c.cancelled {
			active++
		}
	}
	for _, c := range slices.Backward(in.calls) {
		if active > len(in.waiters) && !c.cancelled {
			c.cancelled = true
			active--
			r.n.cancel(c.id)
		}
	}
}

// receive waits for a value.
func (r *refState) receive() answer {
	w := r.startReceive()
	select {
	case a := <-w:
		return a
	case <-r.n.vm.killSignal():
		r.stopReceive(w)
		r.n.vm.abortIfKilled()
		return answer{replyClosed, Nil, nil}
	}
}

func (r *refState) tryReceive() answer {
	in := &r.inbox
	in.mu.Lock()
	if len(in.ready) > 0 {
		defer in.mu.Unlock()
		a := in.ready[0]
		in.ready = in.ready[1:]
		return a
	}
	in.mu.Unlock()
	return r.channel(channelTryReceive)
}
