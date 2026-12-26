package vm

import (
	"errors"
	"fmt"
	"math/rand/v2"
	"runtime"
	"sync"
	"sync/atomic"
	"time"
	"unsafe"
)

// sandboxLimits are how much the processes of a sandbox may use together. Zero
// is no limit.
type sandboxLimits struct {
	memory    int64 // bytes of objects alive at one time
	processes int64 // alive at one time
	output    int64 // bytes printed
	time      time.Duration
}

var defaultSandboxLimits = sandboxLimits{memory: 256 << 20, processes: 100, output: 1 << 20}

// budget is what a sandbox has used: a process, which is its root, with all that
// it has forked, directly or not. When the root ends, so do the others. When
// they go over a limit, all of them end, and whoever waits for the root gets
// LimitExceeded. Code in the sandbox cannot catch that.
type budget struct {
	limits sandboxLimits
	outer  *budget // of the sandbox that this one is in, which pays as well
	root   *ProcessObject
	timer  *time.Timer

	mu      sync.Mutex
	members map[*ProcessObject]bool
	ended   bool

	over   atomic.Bool
	hard   chan struct{} // closed when not even ensure: blocks may run any more
	harden sync.Once

	// Memory is an estimate. Objects report to allocated when they are made. A
	// large one counts from then until Go's garbage collector frees it. One in
	// smallSample of the small ones, picked at random, stands for the rest.
	memory   atomic.Int64
	mark     atomic.Int64 // look closer when memory gets here
	pressure atomic.Bool  // it did, in this budget or an outer one
	settling sync.Mutex
	printed  atomic.Int64
}

const (
	smallObject = 1 << 10
	smallSample = 64

	// ensureGrace is how long the ensure: blocks of a sandbox that was
	// terminated may take together.
	ensureGrace = 100 * time.Millisecond
)

func newBudget(limits sandboxLimits, outer *budget) *budget {
	b := &budget{limits: limits, outer: outer, members: map[*ProcessObject]bool{}, hard: make(chan struct{})}
	b.mark.Store(limits.memory)
	return b
}

// currentBudget answers the budget of the process that the current goroutine
// runs, or nil.
func (vm *VM) currentBudget() *budget {
	if p := vm.currentInterpreter().proc; p != nil {
		return p.budget
	}
	return nil
}

// join adds a process that has not started. It ends the sandbox and answers
// false if there are too many.
func (b *budget) join(vm *VM, proc *ProcessObject) bool {
	proc.budget = b
	for x := b; x != nil; x = x.outer {
		x.mu.Lock()
		if x.root == nil {
			x.root = proc
			budgets.Add(1)
			if x.limits.time > 0 {
				x.timer = time.AfterFunc(x.limits.time, func() {
					x.exceed(vm, fmt.Sprintf("%d milliseconds", x.limits.time.Milliseconds()))
				})
			}
		}
		full := x.limits.processes > 0 && int64(len(x.members)) >= x.limits.processes
		refused := full || x.ended
		if !refused {
			x.members[proc] = true
		}
		x.mu.Unlock()
		if refused {
			for y := b; y != x; y = y.outer {
				y.leave(proc)
			}
			if full {
				x.exceed(vm, fmt.Sprintf("%d processes", x.limits.processes))
			}
			return false
		}
	}
	return true
}

// left removes a process whose goroutine has ended from b and those around it.
func (b *budget) left(proc *ProcessObject) {
	for x := b; x != nil; x = x.outer {
		x.leave(proc)
	}
}

func (b *budget) leave(proc *ProcessObject) {
	b.mu.Lock()
	defer b.mu.Unlock()
	delete(b.members, proc)
	if b.ended && len(b.members) == 0 {
		b.harden.Do(func() { close(b.hard) })
	}
}

// finished tells the budget of a process that it has been finished: if it was
// the root, the others go too.
func (b *budget) finished(vm *VM, proc *ProcessObject) {
	if b == nil || b.root != proc {
		return
	}
	b.mu.Lock()
	if b.ended {
		b.mu.Unlock()
		return
	}
	b.ended = true
	budgets.Add(-1)
	if b.timer != nil {
		b.timer.Stop()
	}
	others := make([]*ProcessObject, 0, len(b.members))
	for p := range b.members {
		if p != proc {
			others = append(others, p)
		}
	}
	b.mu.Unlock()
	if b.over.Load() {
		b.stop()
	} else {
		time.AfterFunc(ensureGrace, b.stop)
	}
	for _, p := range others {
		vm.FinishProcess(p, ExitSignal("shutdown", Nil))
	}
}

// stop lets no process of the budget run any more code.
func (b *budget) stop() { b.harden.Do(func() { close(b.hard) }) }

// stopped reports whether that has happened, to b or one around it.
func (b *budget) stopped() bool {
	for ; b != nil; b = b.outer {
		select {
		case <-b.hard:
			return true
		default:
		}
	}
	return false
}

// exceed ends the sandbox.
func (b *budget) exceed(vm *VM, limit string) {
	if !b.over.CompareAndSwap(false, true) {
		return
	}
	text := "the sandbox needed more than " + limit
	exVal, _ := vm.newException(vm.LimitExceededClass, vm.registry.NewStringValue(text))
	vm.FinishProcess(b.root, ExitException(errors.New("LimitExceeded: "+text), exVal))
}

// print counts output.
func (b *budget) print(vm *VM, bytes int) {
	for x := b; x != nil; x = x.outer {
		if n := x.printed.Add(int64(bytes)); x.limits.output > 0 && n > x.limits.output {
			x.exceed(vm, fmt.Sprintf("%d bytes of output", x.limits.output))
		}
	}
}

// ---------------------------------------------------------------------------
// Memory
// ---------------------------------------------------------------------------

// budgets counts the sandboxes that run, so that allocating costs next to
// nothing when there are none.
var budgets atomic.Int32

// budgetOf holds the budget of each goroutine that runs a sandboxed process.
var budgetOf sync.Map // of int64 to *budget

// allocated reports memory that Maggie code will keep alive through p, which
// must point to memory that was allocated for it.
func allocated(p unsafe.Pointer, bytes int) {
	if budgets.Load() != 0 {
		allocatedInSandbox(p, int64(bytes))
	}
}

func allocatedInSandbox(p unsafe.Pointer, bytes int64) {
	if bytes < smallObject {
		if rand.Uint32N(smallSample) != 0 {
			return
		}
		bytes *= smallSample
	}
	owner, ok := budgetOf.Load(getGoroutineID())
	if !ok {
		return
	}
	b := owner.(*budget)
	b.count(bytes)
	runtime.AddCleanup((*byte)(p), func(bytes int64) {
		for x := b; x != nil; x = x.outer {
			x.memory.Add(-bytes)
		}
	}, bytes)
}

func (b *budget) count(bytes int64) {
	for x := b; x != nil; x = x.outer {
		if n := x.memory.Add(bytes); x.limits.memory > 0 && n > x.mark.Load() {
			b.pressure.Store(true)
		}
	}
}

// settle finds out whether the processes really use too much memory, or have
// garbage. They call it themselves, where it is safe to stop them.
func (b *budget) settle(vm *VM) {
	b.settling.Lock()
	defer b.settling.Unlock()
	if !b.pressure.Swap(false) {
		return
	}
	collectGarbage()
	for x := b; x != nil; x = x.outer {
		if x.limits.memory == 0 {
			continue
		}
		n := x.memory.Load()
		if n > x.limits.memory {
			x.exceed(vm, fmt.Sprintf("%d bytes of memory", x.limits.memory))
		}
		// Do not collect again for every few bytes.
		x.mark.Store(max(x.limits.memory, n+x.limits.memory/8))
	}
}

// collectGarbage returns when the memory that is garbage now has been counted
// as free, unless that takes too long.
func collectGarbage() {
	done := make(chan struct{})
	last := new([64]byte)
	runtime.AddCleanup(last, func(done chan struct{}) { close(done) }, done)
	runtime.GC()
	select {
	case <-done:
		// The cleanups run in no particular order.
		time.Sleep(time.Millisecond)
	case <-time.After(100 * time.Millisecond):
	}
}

// reserve ends the sandbox that runs, if any, when it is about to allocate more
// memory in one go than it has left. Without a sandbox it does nothing.
func (vm *VM) reserve(bytes int64) {
	b := vm.currentBudget()
	for x := b; x != nil; x = x.outer {
		if x.limits.memory > 0 && x.memory.Load()+bytes > x.limits.memory {
			if bytes <= x.limits.memory {
				collectGarbage()
			}
			if x.memory.Load()+bytes > x.limits.memory {
				x.exceed(vm, fmt.Sprintf("%d bytes of memory", x.limits.memory))
				vm.abortIfKilled()
			}
		}
	}
}

// tally adds up what a primitive that makes something large needs, while it makes
// it. It ends the sandbox that runs, if any, when that is too much, and the process
// when it has been terminated.
type tally struct {
	vm          *VM
	bytes, next int64
}

func (t *tally) add(bytes int) {
	if t.bytes += int64(bytes); t.bytes >= t.next {
		t.next = t.bytes + 1<<20
		t.vm.abortIfKilled()
		t.vm.reserve(t.bytes)
	}
}

// interned charges the current sandbox, if any, for a name in a table that nothing
// is ever taken out of, not even when the sandbox ends. Hence it costs more there.
func interned(name string) {
	if budgets.Load() == 0 {
		return
	}
	if owner, ok := budgetOf.Load(getGoroutineID()); ok {
		owner.(*budget).count(16 * int64(len(name)+64))
	}
}

// sizeOf estimates the memory of a new object, without what it refers to.
// Lists and dictionaries report their storage when they allocate it.
func sizeOf(kind heapKind, p unsafe.Pointer) int {
	const word = int(unsafe.Sizeof(Value{}))
	switch kind {
	case kindObject:
		o := (*Object)(p)
		return int(unsafe.Sizeof(*o)) + word*cap(o.overflow)
	case kindString:
		s := (*StringObject)(p)
		return int(unsafe.Sizeof(*s)) + len(s.Content)
	case kindBigInt:
		n := (*BigIntObject)(p)
		return int(unsafe.Sizeof(*n)) + 8*len(n.Value.Bits())
	case kindBlock:
		b := (*BlockValue)(p)
		return int(unsafe.Sizeof(*b)) + word*len(b.Captures)
	case kindChannel:
		c := (*ChannelObject)(p)
		return int(unsafe.Sizeof(*c)) + 256 + word*cap(c.ch) // with Go's two channels
	case kindException:
		return 512
	}
	return 128
}
