package vm

import (
	"fmt"
	"sync/atomic"
)

// late_bound.go centralises the "set once at boot, read from many
// goroutines" fields on *VM. Each is wrapped in an atomic.Pointer (or
// CoW pointer-to-map) and has explicit Get/Set accessors. Setters that
// represent boot-time injection points are guarded by Freeze(): once
// the embedding application calls vm.Freeze(), further mutation
// panics, which prevents accidental races between bootstrap-only
// writers and dispatch-time readers.
//
// See docs/vm-concurrency-audit-2026-05-03.md (Patch 3) for rationale.

// holder types — atomic.Pointer requires concrete struct types so that
// nil-vs-zero is distinguishable and function values can be stored.

type samplingProfilerHolder struct{ p *SamplingProfiler }
type fileInFuncHolder struct{ fn FileInFunc }
type fileInBatchFuncHolder struct{ fn FileInBatchFunc }

// lateBoundFields groups all post-bootstrap-but-pre-freeze atomics on
// the VM. Embedded into VM by composition.
type lateBoundFields struct {
	frozen atomic.Bool

	samplingProfiler atomic.Pointer[samplingProfilerHolder]
	fileInFunc       atomic.Pointer[fileInFuncHolder]
	fileInBatchFunc  atomic.Pointer[fileInBatchFuncHolder]
	permissions      atomic.Pointer[Permissions] // nil allows everything
	regexes          regexCache
	audit            atomic.Pointer[auditLog] // nil keeps no log
}

// Freeze marks the VM as initialised. Subsequent calls to mutators
// guarded by checkNotFrozen will panic. Idempotent.
//
// Frozen state is a one-way door: once frozen, the VM stays frozen for
// its lifetime. This codifies the previously-implicit invariant that
// bootstrap is single-threaded and "set once at boot" fields must not
// change while user goroutines are dispatching.
func (vm *VM) Freeze() {
	vm.frozen.Store(true)
}

// IsFrozen reports whether Freeze has been called.
func (vm *VM) IsFrozen() bool {
	return vm.frozen.Load()
}

// checkNotFrozen panics if the VM has been frozen. Used by setters
// representing boot-time injection points (compiler hooks, AOT table,
// distribution wiring). Always-on (no debug-build gate) so that latent
// concurrency bugs surface in production rather than going silent.
func (vm *VM) checkNotFrozen(op string) {
	if vm.frozen.Load() {
		panic(fmt.Sprintf("vm: %s called after Freeze() — this field is "+
			"set-once at boot and read concurrently from many goroutines; "+
			"mutation post-freeze would race with dispatch", op))
	}
}

// ---------------------------------------------------------------------------
// SamplingProfiler — runtime-mutable (no freeze guard); Start/Stop are
// permitted at any time per user command.
// ---------------------------------------------------------------------------

// SamplingProfiler returns the active profiler, or nil.
func (vm *VM) SamplingProfiler() *SamplingProfiler {
	if h := vm.samplingProfiler.Load(); h != nil {
		return h.p
	}
	return nil
}

// setSamplingProfiler atomically publishes the profiler pointer.
func (vm *VM) setSamplingProfiler(p *SamplingProfiler) {
	if p == nil {
		vm.samplingProfiler.Store(nil)
		return
	}
	vm.samplingProfiler.Store(&samplingProfilerHolder{p: p})
}

// ---------------------------------------------------------------------------
// FileInFunc / FileInBatchFunc — guarded by freeze. The original
// SetFileInFunc / SetFileInBatchFunc accessors in file_in.go forward
// here so existing callers keep working.
// ---------------------------------------------------------------------------

// getFileInFunc returns the registered function or nil.
func (vm *VM) getFileInFunc() FileInFunc {
	if h := vm.fileInFunc.Load(); h != nil {
		return h.fn
	}
	return nil
}

// setFileInFunc publishes the function. Must be called before Freeze().
func (vm *VM) setFileInFunc(fn FileInFunc) {
	vm.checkNotFrozen("SetFileInFunc")
	vm.fileInFunc.Store(&fileInFuncHolder{fn: fn})
}

func (vm *VM) getFileInBatchFunc() FileInBatchFunc {
	if h := vm.fileInBatchFunc.Load(); h != nil {
		return h.fn
	}
	return nil
}

func (vm *VM) setFileInBatchFunc(fn FileInBatchFunc) {
	vm.checkNotFrozen("SetFileInBatchFunc")
	vm.fileInBatchFunc.Store(&fileInBatchFuncHolder{fn: fn})
}
