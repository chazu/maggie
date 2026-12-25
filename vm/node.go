package vm

import (
	"bufio"
	"bytes"
	"context"
	"crypto/ed25519"
	"crypto/rand"
	"crypto/tls"
	"encoding/binary"
	"errors"
	"fmt"
	"io"
	"net"
	"os"
	"sync"
	"time"
	"unsafe"
)

// Programs on several machines: see docs/distribution.md for the design. This
// file has the connections, node_wire.go what values look like on them,
// node_code.go what code looks like, node_refs.go the channels and processes
// that live on the other node, and node_primitives.go what Maggie code sees.

const (
	// nodeProtocol changes whenever a node could misunderstand one with
	// another number. That includes any change to the bytecode.
	nodeProtocol = 1

	nodeSilence      = 15 * time.Second // after which a connection is taken for lost
	nodePingInterval = 5 * time.Second
	maxFrame         = 64 << 20
	maxHello         = 1 << 10
	sendWindow       = 1 << 20 // bytes waiting to be written, beyond which senders wait
)

// The kinds of frame. A frame is its length in 4 bytes, its kind in one, and
// its contents.
const (
	frameHello     byte = iota
	framePing           // nothing: it only shows that the node is there
	frameReply          // call, status, value: ends a call
	frameCancel         // call: its caller does not need the reply any more
	frameSend           // flags, target, sender, selector, payload
	frameRequest        // call, flags, target, sender, selector, payload
	frameSpawn          // call, whether to answer the process or its result, block, arguments
	frameChannel        // call, flags, channel, operation, value
	frameMonitor        // call, target: replied to when the process ends
	frameTerminate      // process
	frameRelease        // reference, count
)

// What a reply says.
const (
	replyValue     byte = iota // the value follows
	replyException             // the exception that ended the work follows
	replyFailed                // text: this node could not do it
	replyClosed                // the channel is closed
	replyEmpty                 // the channel is empty, or full
	replyCancelled
)

// remoteFailure is what went wrong between nodes. Maggie code meets it as a
// RemoteError.
type remoteFailure struct{ text string }

func (e *remoteFailure) Error() string { return e.text }

func failf(format string, args ...any) error {
	return &remoteFailure{fmt.Sprintf(format, args...)}
}

// Node is a connection to another node. Either end may have opened it.
type Node struct {
	heapHeader

	vm      *VM
	id      NodeID
	address string
	allowed NodePermissions // what the other node may do here
	conn    *tls.Conn

	// Frames wait in queue for the writer, so that nobody has to wait for the
	// other node to read. In particular the reader does not: two nodes whose
	// readers waited for each other to read would wait forever.
	queueMu sync.Mutex
	queue   []byte
	room    *sync.Cond    // the queue has become shorter
	wake    chan struct{} // the queue is no longer empty

	mu       sync.Mutex
	calls    map[uint64]*nodeCall // that this node waits for
	serving  map[uint64]func()    // how to cancel what the other node waits for
	lastCall uint64
	lost     chan struct{} // closed when the connection is
	closing  bool
	err      error // why the connection was lost
	told     map[string]bool

	reader *ProcessObject // runs what decoding needs of Maggie code
	references
	code  codeSender
	space *codeSpace // for the code that the other node sends
}

// nodeCall is a question to the other node.
type nodeCall struct {
	space *codeSpace // where to find the classes in the reply
	done  func(status byte, v Value, err error)
}

// nodeRegistry has a VM's connections.
type nodeRegistry struct {
	configure func() (*NodeConfig, error)
	once      sync.Once
	config    *NodeConfig
	configErr error

	mu        sync.Mutex
	listeners []net.Listener
	open      map[*Node]bool
}

// ConfigureNodes tells how to find out who this node is and whom it trusts. It
// is asked when that first matters, since most programs run on one machine.
func (vm *VM) ConfigureNodes(configure func() (*NodeConfig, error)) { vm.nodes.configure = configure }

func (vm *VM) nodeConfig() (*NodeConfig, error) {
	r := &vm.nodes
	r.once.Do(func() {
		if r.configure == nil {
			r.configErr = errors.New("this program has no node key")
			return
		}
		r.config, r.configErr = r.configure()
	})
	return r.config, r.configErr
}

// ListenForNodes lets other nodes connect to an address, and answers it, with
// the port that was chosen if it asked for port 0.
func (vm *VM) ListenForNodes(address string) (string, error) {
	config, err := vm.nodeConfig()
	if err != nil {
		return "", err
	}
	l, err := net.Listen("tcp", address)
	if err != nil {
		return "", err
	}
	vm.nodes.mu.Lock()
	vm.nodes.listeners = append(vm.nodes.listeners, l)
	vm.nodes.mu.Unlock()
	go vm.acceptNodes(l, config)
	return l.Addr().String(), nil
}

func (vm *VM) acceptNodes(l net.Listener, config *NodeConfig) {
	handshakes := make(chan struct{}, 64) // strangers cannot open more at a time
	for {
		conn, err := l.Accept()
		if errors.Is(err, net.ErrClosed) {
			return
		}
		if err != nil { // such as too many open files
			time.Sleep(100 * time.Millisecond)
			continue
		}
		handshakes <- struct{}{}
		go func() {
			defer func() { <-handshakes }()
			// Whoever it is, they are told why it failed.
			_, _ = vm.openNode(conn, conn.RemoteAddr().String(), config, tls.Server)
		}()
	}
}

func (vm *VM) stopListeningForNodes() {
	vm.nodes.mu.Lock()
	defer vm.nodes.mu.Unlock()
	for _, l := range vm.nodes.listeners {
		l.Close()
	}
	vm.nodes.listeners = nil
}

// ConnectNode opens a connection to the node that listens at an address.
func (vm *VM) ConnectNode(ctx context.Context, address string) (*Node, error) {
	config, err := vm.nodeConfig()
	if err != nil {
		return nil, err
	}
	ctx, cancel := context.WithTimeout(ctx, nodeSilence)
	defer cancel()
	conn, err := (&net.Dialer{}).DialContext(ctx, "tcp", address)
	if err != nil {
		return nil, err
	}
	// Whoever gives up need not wait for the handshake.
	defer context.AfterFunc(ctx, func() { conn.SetDeadline(time.Unix(1, 0)) })()
	return vm.openNode(conn, address, config, tls.Client)
}

// ConnectToSelf answers this program as another node sees it.
func (vm *VM) ConnectToSelf() (*Node, error) {
	_, key, err := ed25519.GenerateKey(rand.Reader)
	if err != nil {
		return nil, err
	}
	config := &NodeConfig{Key: key}
	config.Trust = map[NodeID]NodePermissions{config.ID(): {Message: true, Spawn: true}}
	l, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		return nil, err
	}
	defer l.Close()
	near, err := net.Dial("tcp", l.Addr().String())
	if err != nil {
		return nil, err
	}
	far, err := l.Accept()
	if err != nil {
		near.Close()
		return nil, err
	}
	go func() { _, _ = vm.openNode(far, "loopback", config, tls.Server) }()
	return vm.openNode(near, "loopback", config, tls.Client)
}

// openNode does the handshake. After that of TLS, by which each end proves its
// id, each says whether it accepts the other.
func (vm *VM) openNode(raw net.Conn, address string, config *NodeConfig, end func(net.Conn, *tls.Config) *tls.Conn) (n *Node, err error) {
	defer func() {
		if err != nil {
			raw.Close()
			var timeout net.Error
			if errors.As(err, &timeout) && timeout.Timeout() {
				err = fmt.Errorf("%s does not answer like a node", address)
			}
		}
	}()
	settings, err := config.tlsConfig()
	if err != nil {
		return nil, err
	}
	conn := end(raw, settings)
	if err := conn.SetDeadline(time.Now().Add(nodeSilence)); err != nil {
		return nil, err
	}
	if err := conn.Handshake(); err != nil {
		return nil, fmt.Errorf("%s: %w", address, err)
	}
	id, err := peerID(conn.ConnectionState())
	if err != nil {
		return nil, fmt.Errorf("%s: %w", address, err)
	}
	permissions, trusted := config.Trust[id]
	objection := ""
	if !trusted {
		objection = fmt.Sprintf("it does not trust this node, whose id is %s", id)
	}
	hello := binary.AppendUvarint(nil, nodeProtocol)
	if _, err := conn.Write(frame(frameHello, append(hello, objection...))); err != nil {
		return nil, fmt.Errorf("%s: %w", address, err)
	}
	r := bufio.NewReaderSize(conn, 64<<10)
	kind, reply, err := readFrame(r, maxHello)
	if err != nil {
		return nil, fmt.Errorf("%s: %w", address, err)
	}
	protocol, size := binary.Uvarint(reply)
	switch {
	case kind != frameHello || size <= 0:
		return nil, fmt.Errorf("%s does not answer like a node", address)
	case protocol != nodeProtocol:
		return nil, fmt.Errorf("the node at %s runs another version of Maggie (it speaks protocol %d, not %d)", address, protocol, nodeProtocol)
	case len(reply) > size:
		return nil, fmt.Errorf("the node at %s refused: %s", address, reply[size:])
	case !trusted:
		return nil, fmt.Errorf("the node at %s is not one that this node trusts; its id is %s", address, id)
	}
	if err := conn.SetDeadline(time.Time{}); err != nil {
		return nil, err
	}

	n = &Node{vm: vm, id: id, address: address, allowed: permissions, conn: conn,
		wake: make(chan struct{}, 1), lost: make(chan struct{}),
		calls: map[uint64]*nodeCall{}, serving: map[uint64]func(){}, told: map[string]bool{}, reader: vm.createProcess()}
	n.room = sync.NewCond(&n.queueMu)
	n.references.init()
	n.space = newCodeSpace(n)
	vm.nodes.mu.Lock()
	if vm.nodes.open == nil {
		vm.nodes.open = map[*Node]bool{}
	}
	vm.nodes.open[n] = true
	vm.nodes.mu.Unlock()
	go n.write()
	go n.read(r)
	return n, nil
}

// openNodes answers the connections there are, in no particular order.
func (vm *VM) openNodes() []*Node {
	vm.nodes.mu.Lock()
	defer vm.nodes.mu.Unlock()
	nodes := make([]*Node, 0, len(vm.nodes.open))
	for n := range vm.nodes.open {
		nodes = append(nodes, n)
	}
	return nodes
}

// closeNodes ends all connections, once what was sent on them has left.
func (vm *VM) closeNodes() {
	vm.stopListeningForNodes()
	var closing sync.WaitGroup
	for _, n := range vm.openNodes() {
		closing.Go(n.close)
	}
	closing.Wait()
}

func (n *Node) toValue() Value { return makeHeap(kindNode, unsafe.Pointer(n)) }

func (n *Node) isLost() bool {
	select {
	case <-n.lost:
		return true
	default:
		return false
	}
}

// ---------------------------------------------------------------------------
// Frames
// ---------------------------------------------------------------------------

func frame(kind byte, contents []byte) []byte {
	b := binary.BigEndian.AppendUint32(make([]byte, 0, 5+len(contents)), uint32(1+len(contents)))
	return append(append(b, kind), contents...)
}

func readFrame(r io.Reader, limit int) (kind byte, contents []byte, err error) {
	var header [5]byte
	if _, err := io.ReadFull(r, header[:]); err != nil {
		return 0, nil, err
	}
	size := int64(binary.BigEndian.Uint32(header[:])) - 1
	if size < 0 || size > int64(limit) {
		return 0, nil, errors.New("the other end sent nonsense")
	}
	if size <= 64<<10 {
		contents = make([]byte, size)
		_, err = io.ReadFull(r, contents)
		return header[4], contents, err
	}
	// Memory only for what really arrives.
	contents, err = io.ReadAll(io.LimitReader(r, size))
	if err == nil && int64(len(contents)) < size {
		err = io.ErrUnexpectedEOF
	}
	return header[4], contents, err
}

// post queues a frame. It never waits.
func (n *Node) post(kind byte, contents []byte) error {
	if len(contents) >= maxFrame {
		return failf("%d MB is too much to send at once: the limit is %d MB", len(contents)>>20, maxFrame>>20)
	}
	n.queueMu.Lock()
	defer n.queueMu.Unlock()
	if n.isLost() {
		return n.lostError()
	}
	n.queue = binary.BigEndian.AppendUint32(n.queue, uint32(1+len(contents)))
	n.queue = append(append(n.queue, kind), contents...)
	select {
	case n.wake <- struct{}{}:
	default:
	}
	return nil
}

// awaitRoom makes a process that sends a lot wait for the network.
func (n *Node) awaitRoom() {
	n.queueMu.Lock()
	for len(n.queue) > sendWindow && !n.isLost() {
		n.room.Wait()
	}
	n.queueMu.Unlock()
}

func (n *Node) write() {
	ping := time.NewTicker(nodePingInterval)
	defer ping.Stop()
	var batch []byte
	for {
		select {
		case <-n.wake:
		case <-ping.C:
			_ = n.post(framePing, nil)
		case <-n.lost:
			return
		}
		n.queueMu.Lock()
		batch, n.queue = n.queue, batch[:0]
		n.room.Broadcast()
		n.queueMu.Unlock()
		for rest := batch; len(rest) > 0; {
			// A slow network is fine as long as something moves.
			part := rest[:min(len(rest), 64<<10)]
			_ = n.conn.SetWriteDeadline(time.Now().Add(nodeSilence))
			if _, err := n.conn.Write(part); err != nil {
				n.lose(err)
				return
			}
			rest = rest[len(part):]
		}
		if cap(batch) > 4*sendWindow {
			batch = nil
		}
		n.mu.Lock()
		closing := n.closing
		n.mu.Unlock()
		if closing {
			n.queueMu.Lock()
			empty := len(n.queue) == 0
			n.queueMu.Unlock()
			if empty {
				_ = n.conn.CloseWrite()
				return
			}
		}
	}
}

// aliveReader reads from a connection until it has been silent for too long.
type aliveReader struct{ conn net.Conn }

func (r aliveReader) Read(p []byte) (int, error) {
	if err := r.conn.SetReadDeadline(time.Now().Add(nodeSilence)); err != nil {
		return 0, err
	}
	return r.conn.Read(p)
}

func (n *Node) read(handshake *bufio.Reader) {
	// The handshake may have read ahead.
	ahead, _ := handshake.Peek(handshake.Buffered())
	r := bufio.NewReaderSize(io.MultiReader(bytes.NewReader(ahead), aliveReader{n.conn}), 64<<10)
	// Filling a Dictionary can take sending hash and = to its keys. Should
	// that never end, it does when the connection is lost.
	interp := n.vm.newForkedInterpreter(nil)
	interp.bindProcess(n.reader)
	n.vm.registerInterpreter(interp)
	defer n.vm.unregisterInterpreter()
	for {
		kind, contents, err := readFrame(r, maxFrame)
		if err != nil {
			n.lose(err)
			return
		}
		n.receive(kind, contents)
	}
}

// receive does what a frame asks for. It must not wait for anything: the
// frames behind this one may be what it would wait for.
func (n *Node) receive(kind byte, contents []byte) {
	d := newDecoder(n, contents)
	call := uint64(0)
	err := d.run(func() {
		switch kind {
		case framePing:
		case frameReply:
			n.receiveReply(d)
		case frameCancel:
			n.receiveCancel(d.uvarint())
		case frameSend:
			n.receiveMessage(d, 0)
		case frameRequest:
			call = d.uvarint()
			n.receiveMessage(d, call)
		case frameSpawn:
			call = d.uvarint()
			n.receiveSpawn(d, call)
		case frameChannel:
			call = d.uvarint()
			n.receiveChannel(d, call)
		case frameMonitor:
			call = d.uvarint()
			n.receiveMonitor(d, call)
		case frameTerminate:
			n.receiveTerminate(d)
		case frameRelease:
			id := d.uvarint()
			n.release(id, d.uvarint())
		default:
			d.fail("the other node sent a message of an unknown kind (%d)", kind)
		}
	})
	switch {
	case err == nil:
	case call != 0:
		n.fail(call, err)
	default:
		n.complain(err.Error())
	}
}

// complain tells whoever runs this node about trouble that no process here can
// be told of. It says the same thing once.
func (n *Node) complain(text string) {
	n.mu.Lock()
	again := n.told[text] || len(n.told) > 100
	n.told[text] = true
	n.mu.Unlock()
	if !again {
		fmt.Fprintf(os.Stderr, "Node %.8s: %s\n", n.id, text)
	}
}

// ---------------------------------------------------------------------------
// The end of a connection
// ---------------------------------------------------------------------------

func (n *Node) lostError() error {
	n.mu.Lock()
	defer n.mu.Unlock()
	return n.err
}

// lose ends the connection, and everything that needs it.
func (n *Node) lose(cause error) {
	n.mu.Lock()
	if n.err != nil {
		n.mu.Unlock()
		return
	}
	var timeout net.Error
	switch {
	case n.closing:
		n.err = failf("the connection to the node at %s is closed", n.address)
	case errors.Is(cause, io.EOF):
		n.err = failf("the node at %s closed the connection", n.address)
	case errors.As(cause, &timeout) && timeout.Timeout():
		n.err = failf("the node at %s does not respond any more", n.address)
	default:
		n.err = failf("the connection to the node at %s is lost: %v", n.address, cause)
	}
	calls, serving, err := n.calls, n.serving, n.err
	n.calls, n.serving = nil, nil
	n.mu.Unlock()

	n.vm.nodes.mu.Lock()
	delete(n.vm.nodes.open, n)
	n.vm.nodes.mu.Unlock()
	close(n.lost)
	n.conn.Close()
	n.queueMu.Lock()
	n.queue = nil
	n.room.Broadcast()
	n.queueMu.Unlock()

	n.reader.markDone(Nil, nil)
	n.space.close()
	for _, cancel := range serving {
		cancel()
	}
	for _, call := range calls {
		call.done(replyFailed, Nil, err)
	}
	n.references.clear()
}

// close ends the connection after everything that was sent has left, and the
// other node has seen it.
func (n *Node) close() {
	n.mu.Lock()
	n.closing = true
	n.mu.Unlock()
	_ = n.post(framePing, nil) // wakes the writer
	select {
	case <-n.lost: // the other node closed its end too
	case <-time.After(2 * time.Second):
		n.lose(nil)
	}
}

// ---------------------------------------------------------------------------
// Calls
// ---------------------------------------------------------------------------

// call sends a frame that starts with the number of a new call. When the reply
// arrives, or the connection is lost, done is called, once, and must not wait
// for anything.
func (n *Node) call(space *codeSpace, done func(status byte, v Value, err error), send func(call uint64) error) (uint64, error) {
	n.mu.Lock()
	if n.err != nil {
		n.mu.Unlock()
		return 0, n.err
	}
	n.lastCall++
	call := n.lastCall
	n.calls[call] = &nodeCall{space, done}
	n.mu.Unlock()
	if err := send(call); err != nil {
		if n.endCall(call) != nil {
			return 0, err
		}
		// The connection was lost, and done has been told.
	}
	return call, nil
}

func (n *Node) endCall(call uint64) *nodeCall {
	n.mu.Lock()
	defer n.mu.Unlock()
	c := n.calls[call]
	delete(n.calls, call)
	return c
}

// cancel tells the other node that nobody needs a reply any more. One may
// come nevertheless.
func (n *Node) cancel(call uint64) { _ = n.post(frameCancel, binary.AppendUvarint(nil, call)) }

func (n *Node) receiveReply(d *decoder) {
	call := n.endCall(d.uvarint())
	if call == nil {
		return
	}
	status := d.byte()
	var v Value = Nil
	err := d.run(func() {
		switch status {
		case replyFailed:
			d.fail("%s", d.string())
		case replyValue, replyException:
			v = d.valueIn(call.space)
		}
	})
	if err != nil {
		status, v = replyFailed, Nil
	}
	call.done(status, v, err)
}

// serve remembers how to cancel the work that a call asked for.
func (n *Node) serve(call uint64, cancel func()) {
	n.mu.Lock()
	lost := n.err != nil
	if !lost {
		n.serving[call] = cancel
	}
	n.mu.Unlock()
	if lost {
		cancel()
	}
}

func (n *Node) served(call uint64) {
	n.mu.Lock()
	delete(n.serving, call)
	n.mu.Unlock()
}

func (n *Node) receiveCancel(call uint64) {
	n.mu.Lock()
	cancel := n.serving[call]
	delete(n.serving, call)
	n.mu.Unlock()
	if cancel != nil {
		cancel()
	}
}

func replyHeader(call uint64, status byte) []byte {
	return append(binary.AppendUvarint(nil, call), status)
}

// tryReply ends a call of the other node, unless v cannot be sent. toCode says
// that the caller is code from this node, and fromCode that v is from code of
// the other one.
func (n *Node) tryReply(call uint64, status byte, v Value, toCode, fromCode bool) error {
	e := newEncoder(n, replyHeader(call, status))
	e.withCode, e.forCode = toCode, fromCode
	return e.send(frameReply, v)
}

// reply is tryReply, but if v cannot be sent, the caller gets to know that.
func (n *Node) reply(call uint64, status byte, v Value, toCode, fromCode bool) {
	if err := n.tryReply(call, status, v, toCode, fromCode); err != nil {
		if ex := n.vm.registry.GetExceptionFromValue(v); ex != nil && status == replyException {
			err = failf("%s: %s", ex.ExceptionClass.Name, n.vm.getStringLike(ex.MessageText))
		}
		n.fail(call, err)
	}
}

func (n *Node) replyStatus(call uint64, status byte) {
	_ = n.post(frameReply, replyHeader(call, status))
}

func (n *Node) fail(call uint64, err error) {
	_ = n.post(frameReply, appendString(replyHeader(call, replyFailed), err.Error()))
}
