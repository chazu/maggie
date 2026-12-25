package vm

import (
	"sync"
	"time"
	"unsafe"
)

// FutureObject is the outcome of something under way: a request to a process,
// or a block that runs on another node.
type FutureObject struct {
	heapHeader

	vm     *VM
	done   chan struct{} // closed when the outcome is known
	onDone func()        // if not nil, is called then, by whoever brought the outcome

	mu       sync.Mutex
	resolved bool
	result   Value
	failure  Value          // the exception that await signals, or Nil
	target   *ProcessObject // whom it asked, if it is a request
}

// NewFuture creates an unresolved Future.
func NewFuture(vm *VM) *FutureObject {
	return &FutureObject{vm: vm, done: make(chan struct{}), result: Nil, failure: Nil}
}

func futureToValue(f *FutureObject) Value { return makeHeap(kindFuture, unsafe.Pointer(f)) }

func futureOf(v Value) *FutureObject {
	if v.ptr != nil && v.hi == kindFuture {
		return (*FutureObject)(v.ptr)
	}
	return nil
}

// resolve sets the outcome, unless there is one: it answers whether it did.
func (f *FutureObject) resolve(result, failure Value) bool {
	f.mu.Lock()
	if f.resolved {
		f.mu.Unlock()
		return false
	}
	f.resolved, f.result, f.failure = true, result, failure
	f.mu.Unlock()
	if p := f.target; p != nil {
		p.mu.Lock()
		delete(p.requests, f)
		p.mu.Unlock()
	}
	close(f.done)
	if f.onDone != nil {
		f.onDone()
	}
	return true
}

// fail resolves the Future with a RemoteError.
func (f *FutureObject) fail(text string) bool {
	v, _ := f.vm.newException(f.vm.RemoteErrorClass, f.vm.registry.NewStringValue(text))
	return f.resolve(Nil, v)
}

// settle resolves the Future with the reply to a call.
func (f *FutureObject) settle(status byte, v Value, err error) {
	switch {
	case err != nil:
		f.fail(err.Error())
	case status == replyException:
		f.resolve(Nil, v)
	default:
		f.resolve(v, Nil)
	}
}

// outcome answers the result, or signals the exception that there is instead.
func (vm *VM) outcome(f *FutureObject) Value {
	if f.failure != Nil {
		return vm.signalCopy(f.failure)
	}
	return f.result
}

// awaitFuture waits for a Future for so many milliseconds, or for as long as
// it takes if ms is nil. It answers false if the time is up.
func (vm *VM) awaitFuture(selector string, f *FutureObject, ms *Value) bool {
	var timeout <-chan time.Time
	if ms != nil {
		if !ms.IsSmallInt() {
			vm.SignalTypeError(selector, 1, "an Integer (milliseconds)", *ms)
			return false
		}
		timer := time.NewTimer(time.Duration(ms.SmallInt()) * time.Millisecond)
		defer timer.Stop()
		timeout = timer.C
	}
	select {
	case <-f.done:
		return true
	default:
	}
	select {
	case <-f.done:
		return true
	case <-timeout:
		return false
	case <-vm.killSignal():
		vm.abortIfKilled()
		return false
	}
}

func (vm *VM) registerFuturePrimitives() {
	c := vm.createClass("Future", vm.ObjectClass)
	vm.FutureClass = c
	vm.globals["Future"] = vm.classValue(c)

	c.AddMethod0(vm.Selectors, "await", func(v *VM, recv Value) Value {
		f := futureOf(recv)
		if !v.awaitFuture("await", f, nil) {
			return Nil
		}
		return v.outcome(f)
	})
	c.AddMethod2(vm.Selectors, "await:ifTimeout:", func(v *VM, recv, ms, block Value) Value {
		f := futureOf(recv)
		if !v.awaitFuture("await:ifTimeout:", f, &ms) {
			return v.evaluateBlock(block, nil)
		}
		return v.outcome(f)
	})
	c.AddMethod0(vm.Selectors, "isResolved", func(v *VM, recv Value) Value {
		f := futureOf(recv)
		f.mu.Lock()
		defer f.mu.Unlock()
		return FromBool(f.resolved)
	})
}

// request puts a message in a process's mailbox that asks for a reply, and
// resolves f with that, or with the reason that there will be none.
func (vm *VM) request(proc *ProcessObject, sender Value, selector string, payload Value, f *FutureObject) {
	f.target = proc
	proc.mu.Lock()
	ended := proc.finished.Load()
	if !ended {
		if proc.requests == nil {
			proc.requests = map[*FutureObject]bool{}
		}
		proc.requests[f] = true
	}
	proc.mu.Unlock()
	if ended {
		f.fail("the process has ended")
		return
	}
	msg := vm.CreateMailboxMessage(sender, selector, payload)
	ObjectFromValue(msg).SetSlot(mailboxSlotRequest, futureToValue(f))
	if !proc.mailbox.TrySend(msg) {
		f.fail("the mailbox of the process is full")
	}
}

// failRequests ends the requests that a process has not replied to.
func failRequests(requests map[*FutureObject]bool) {
	for f := range requests {
		f.fail("the process ended without a reply")
	}
}

func (vm *VM) addMailboxReplyMethods() {
	c := vm.MailboxMessageClass
	requestOf := func(recv Value) *FutureObject {
		return futureOf(ObjectFromValue(recv).GetSlot(mailboxSlotRequest))
	}
	c.AddMethod0(vm.Selectors, "isRequest", func(v *VM, recv Value) Value {
		return FromBool(requestOf(recv) != nil)
	})
	c.AddMethod1(vm.Selectors, "reply:", func(v *VM, recv, value Value) Value {
		f := requestOf(recv)
		if f == nil {
			return v.SignalPrimitiveError("reply:", "nobody waits for a reply to this message")
		}
		if !f.resolve(value, Nil) {
			return v.SignalPrimitiveError("reply:", "this message has been replied to")
		}
		return value
	})
}
