package vm

import (
	"encoding/binary"
	"fmt"
	"math/big"
	"slices"
	"sync/atomic"
	"unsafe"
)

// ---------------------------------------------------------------------------
// CallFrame: Execution state for a method invocation
// ---------------------------------------------------------------------------

// CallFrame represents the execution state of a single method invocation.
type CallFrame struct {
	Method   *CompiledMethod // the method being executed
	Receiver Value           // the object receiving the message
	IP       int             // instruction pointer (offset into bytecode)
	BP       int             // base pointer (start of this frame's temps on stack)
	serial   uint64          // unique to this activation; 0 when the slot is free

	// For block frames
	Block      *BlockMethod    // nil for regular methods
	Captures   []Value         // captured variables for blocks
	HomeFrame  int             // index of the enclosing method's frame, -1 if detached
	HomeSerial uint64          // serial that frame had; see frameAlive
	HomeSelf   Value           // self from enclosing method (for ivar access in blocks)
	HomeMethod *CompiledMethod // method containing nested blocks (for cross-interpreter block execution)
}

// IsBlock returns true if this is a block frame (not a method frame).
func (f *CallFrame) IsBlock() bool {
	return f.Block != nil
}

// Bytecode returns the bytecode for this frame (from method or block).
func (f *CallFrame) Bytecode() []byte {
	if f.Block != nil {
		return f.Block.Bytecode
	}
	return f.Method.Bytecode
}

// Literals returns the literals for this frame (from method or block).
func (f *CallFrame) Literals() []Value {
	if f.Block != nil {
		return f.Block.Literals
	}
	return f.Method.Literals
}

// Self returns the appropriate self value (Receiver for methods, HomeSelf for blocks).
func (f *CallFrame) Self() Value {
	if f.Block != nil {
		return f.HomeSelf
	}
	return f.Receiver
}

// ---------------------------------------------------------------------------
// Interpreter: Bytecode execution engine
// ---------------------------------------------------------------------------

// Default limits for the interpreter stack and frame depth.
const (
	DefaultMaxStackDepth = 131072 // Maximum operand stack depth
	DefaultMaxFrameDepth = 8192   // Maximum call frame depth
	DefaultInitialStack  = 128    // Initial stack allocation; every process has one
	DefaultInitialFrames = 16     // Initial frame allocation
)

// Interpreter executes Maggie bytecode.
type Interpreter struct {
	// Global state (would be part of VM in full implementation)
	Selectors *SelectorTable
	Symbols   *SymbolTable
	Classes   *ClassTable
	// globals is a shared reference to vm.globals; renamed to lowercase
	// to match the VM-side convention. Access from outside the vm
	// package is blocked — use the VM accessors (Global / SetGlobal /
	// RangeGlobals).
	globals map[string]Value

	// Process-level restriction fields (Phase 4: process isolation)
	localWrites map[string]Value // process-local global writes (nil until first write)
	restriction *restriction     // limits the globals the process can name
	forked      bool             // true for forked interpreters (writes go to localWrites)
	processID   uint64           // ID of the ProcessObject this interpreter belongs to (0 = main)
	// proc is the process this interpreter runs (nil for the main and
	// request interpreters, which cannot be killed). killDelivered is set
	// once the kill has been raised, so ensure: blocks run during the unwind.
	proc          *ProcessObject
	killDelivered bool

	// NLR unwinding state (replaces panic/recover for non-local returns)
	unwinding    bool
	unwindValue  Value
	unwindTarget int // HomeFrame of the NLR target

	// Back-reference to owning VM for registry access.
	// nil for standalone interpreters in tests.
	vm *VM

	// Execution state
	stack  []Value     // operand stack
	sp     int         // stack pointer (points to next free slot)
	frames []CallFrame // call stack (value-type pool, no heap alloc per frame)
	fp     int         // frame pointer (current frame index)
	serial uint64      // last frame serial handed out; see newSerial

	// Configurable limits (0 means use defaults)
	MaxStackDepth int // Maximum operand stack depth before overflow
	MaxFrameDepth int // Maximum call frame depth before overflow

	// Profiling (for JIT hot code detection)
	Profiler *Profiler

	// Sampling profiler: name of currently executing primitive (nil when in bytecode).
	// Accessed atomically by the sampling goroutine.
	activePrimitiveName unsafe.Pointer // *string

	// Exception handling
	exceptionHandlers *ExceptionHandler // Stack of installed exception handlers
	handlingOverflow  bool              // a StackOverflow handler is running

	wellKnownSelectors
}

// wellKnownSelectors holds the IDs of selectors that have opcodes.
type wellKnownSelectors struct {
	selectorPlus   int
	selectorMinus  int
	selectorTimes  int
	selectorDiv    int
	selectorMod    int
	selectorLT     int
	selectorGT     int
	selectorLE     int
	selectorGE     int
	selectorEQ     int
	selectorNE     int
	selectorAt     int
	selectorAtPut  int
	selectorSize   int
	selectorValue  int
	selectorValue1 int
	selectorValue2 int
	selectorNew    int
	selectorClass  int
	selectorHash   int
}

// NewInterpreter creates a new standalone interpreter backed by a fresh VM.
// Used by tests that need independent interpreters. The underlying VM is fully
// bootstrapped (core classes, primitives, symbol dispatch) so that vtable
// resolution always has a non-nil VM back-reference.
func NewInterpreter() *Interpreter {
	return NewVM().interpreter
}

// newBareInterpreterWithConfig allocates per-goroutine execution state (stack, frames,
// profiler) using the provided config. It does NOT allocate Selectors, Classes, or
// Globals — those must be assigned by the caller (typically VM.newInterpreter or
// VM.newForkedInterpreter).
func newBareInterpreterWithConfig(cfg VMConfig) *Interpreter {
	return &Interpreter{
		stack:         make([]Value, cfg.InitialStack),
		sp:            0,
		frames:        make([]CallFrame, cfg.InitialFrames),
		fp:            -1,
		MaxStackDepth: cfg.MaxStackDepth,
		MaxFrameDepth: cfg.MaxFrameDepth,
		// Profiler is nil by default; create with NewProfiler() when needed.
		// This avoids sync.Map and block-index scanning on every frame push.
	}
}

// newBareInterpreter allocates only per-goroutine execution state (stack, frames,
// profiler) using default config values. It does NOT allocate Selectors, Classes,
// or Globals — those must be assigned by the caller.
func newBareInterpreter() *Interpreter {
	return newBareInterpreterWithConfig(DefaultVMConfig())
}

// internWellKnownSelectors populates the cached selector IDs from the current
// SelectorTable. Must be called whenever the Selectors table is replaced
// (e.g., when the VM shares its table with the interpreter).
func (interp *Interpreter) internWellKnownSelectors() {
	interp.selectorPlus = interp.Selectors.Intern("+")
	interp.selectorMinus = interp.Selectors.Intern("-")
	interp.selectorTimes = interp.Selectors.Intern("*")
	interp.selectorDiv = interp.Selectors.Intern("/")
	interp.selectorMod = interp.Selectors.Intern("\\\\")
	interp.selectorLT = interp.Selectors.Intern("<")
	interp.selectorGT = interp.Selectors.Intern(">")
	interp.selectorLE = interp.Selectors.Intern("<=")
	interp.selectorGE = interp.Selectors.Intern(">=")
	interp.selectorEQ = interp.Selectors.Intern("=")
	interp.selectorNE = interp.Selectors.Intern("~=")
	interp.selectorAt = interp.Selectors.Intern("at:")
	interp.selectorAtPut = interp.Selectors.Intern("at:put:")
	interp.selectorSize = interp.Selectors.Intern("size")
	interp.selectorValue = interp.Selectors.Intern("value")
	interp.selectorValue1 = interp.Selectors.Intern("value:")
	interp.selectorValue2 = interp.Selectors.Intern("value:value:")
	interp.selectorNew = interp.Selectors.Intern("new")
	interp.selectorClass = interp.Selectors.Intern("class")
	interp.selectorHash = interp.Selectors.Intern("hash")
}

// LookupGlobal returns the value of a global, respecting process restrictions.
func (i *Interpreter) LookupGlobal(name string) (Value, bool) {
	if i.restriction != nil && i.IsGlobalHidden(name) {
		return Nil, false
	}
	if i.localWrites != nil {
		if val, ok := i.localWrites[name]; ok {
			return val, true
		}
	}
	if i.vm != nil {
		i.vm.globalsMu.RLock()
		val, ok := i.globals[name]
		i.vm.globalsMu.RUnlock()
		return val, ok
	}
	val, ok := i.globals[name]
	return val, ok
}

// SetGlobal sets a global, respecting process restrictions and fork isolation.
func (i *Interpreter) SetGlobal(name string, val Value) {
	if i.restriction != nil && i.IsGlobalHidden(name) {
		return // the callers signal
	}
	if i.forked {
		if i.localWrites == nil {
			i.localWrites = make(map[string]Value)
		}
		i.localWrites[name] = val
	} else {
		if i.vm != nil {
			i.vm.globalsMu.Lock()
			i.globals[name] = val
			i.vm.globalsMu.Unlock()
		} else {
			i.globals[name] = val
		}
	}
}

// StackTrace returns a formatted stack trace of the current call stack.
func (i *Interpreter) StackTrace() string {
	if i.fp < 0 {
		return "  (empty stack)"
	}

	var result string
	for j := i.fp; j >= 0; j-- {
		frame := &i.frames[j]

		var location string
		if frame.Block != nil {
			// Block frame
			loc := frame.Block.SourceLocation(frame.IP)
			if loc != nil {
				location = fmt.Sprintf("  [%d] <block> at line %d, column %d", j, loc.Line, loc.Column)
			} else {
				location = fmt.Sprintf("  [%d] <block> at IP %d", j, frame.IP)
			}
		} else if frame.Method != nil {
			// Method frame
			name := frame.Method.Name() // statements outside a method have no class
			if frame.Method.Class() != nil {
				name = frame.Method.Class().Name + ">>" + name
			}
			loc := frame.Method.SourceLocation(frame.IP)
			if loc != nil {
				location = fmt.Sprintf("  [%d] %s at line %d, column %d", j, name, loc.Line, loc.Column)
			} else {
				location = fmt.Sprintf("  [%d] %s at IP %d", j, name, frame.IP)
			}
		}
		result += location + "\n"
	}

	return result
}

// ---------------------------------------------------------------------------
// Stack operations
// ---------------------------------------------------------------------------

func (i *Interpreter) push(v Value) {
	if i.sp >= len(i.stack) {
		i.growStack()
	}
	i.stack[i.sp] = v
	i.sp++
}

func (i *Interpreter) growStack() {
	stack := make([]Value, 2*len(i.stack))
	copy(stack, i.stack)
	i.stack = stack
}

func (i *Interpreter) pop() Value {
	if i.sp <= 0 {
		panic("stack underflow")
	}
	i.sp--
	return i.stack[i.sp]
}

func (i *Interpreter) top() Value {
	if i.sp <= 0 {
		panic("stack underflow")
	}
	return i.stack[i.sp-1]
}

func (i *Interpreter) popN(n int) []Value {
	if i.sp < n {
		panic("stack underflow")
	}
	result := make([]Value, n)
	i.sp -= n
	copy(result, i.stack[i.sp:i.sp+n])
	return result
}

// peekN returns a sub-slice of the stack without allocating.
// The values are valid only until the next stack mutation.
func (i *Interpreter) peekN(n int) []Value {
	if i.sp < n {
		panic("stack underflow")
	}
	return i.stack[i.sp-n : i.sp]
}

// dropN removes n values from the stack without returning them.
func (i *Interpreter) dropN(n int) {
	if i.sp < n {
		panic("stack underflow")
	}
	i.sp -= n
}

// getTemp returns a temporary variable relative to the current frame's base pointer.
func (i *Interpreter) getTemp(index int) Value {
	return i.stack[i.frames[i.fp].BP+index]
}

// setTemp sets a temporary variable relative to the current frame's base pointer.
func (i *Interpreter) setTemp(index int, v Value) {
	i.stack[i.frames[i.fp].BP+index] = v
}

// ---------------------------------------------------------------------------
// Frame management
// ---------------------------------------------------------------------------

// checkFrameOverflow checks whether pushing a new frame would exceed the
// configured MaxFrameDepth. If so, it signals a StackOverflow exception
// (catchable via on:do:) or panics with a SignaledException if there is
// no handler installed and no VM to create the exception class from.
// Returns true if execution should NOT proceed (overflow detected).
func (i *Interpreter) checkFrameOverflow() {
	maxFrames := i.MaxFrameDepth
	if maxFrames <= 0 {
		maxFrames = DefaultMaxFrameDepth
	}
	// fp is -1-based, so fp+1 is the next frame index (0-based count).
	// We check >= because we are about to push one more frame.
	if i.fp+1 < maxFrames {
		return // no overflow
	}
	msg := fmt.Sprintf("Stack overflow: frame depth exceeded limit of %d", maxFrames)
	if i.vm == nil || i.vm.StackOverflowClass == nil {
		panic(msg)
	}
	exVal, ex := i.vm.newException(i.vm.StackOverflowClass, i.vm.registry.NewStringValue(msg))
	if i.handlingOverflow {
		// The handler itself ran out of the extra room. Give up on it.
		panic(SignaledException{Exception: exVal, Object: ex})
	}
	// The handler runs on top of the stack that is full, so give it room.
	i.MaxFrameDepth = maxFrames + overflowHeadroom
	i.handlingOverflow = true
	defer func() {
		i.MaxFrameDepth = maxFrames
		i.handlingOverflow = false
	}()
	i.vm.signalExceptionObject(exVal, ex)
	panic(SignaledException{Exception: exVal, Object: ex}) // not resumable
}

// overflowHeadroom is how many frames a StackOverflow handler may use.
const overflowHeadroom = 1024

// signalMustBeBoolean signals an Error when a conditional or loop condition is
// neither true nor false.
func (i *Interpreter) signalMustBeBoolean(cond Value) {
	i.vm.signalException(i.vm.ErrorClass, i.vm.registry.NewStringValue(
		"mustBeBoolean: conditional expected true or false, got "+i.vm.describeForError(cond)))
}

// newSerial answers a number no other activation in this process has had.
// Interpreters take blocks of them from a shared counter.
func (i *Interpreter) newSerial() uint64 {
	const block = 1 << 20
	if i.serial%block == 0 {
		i.serial = serialBlocks.Add(1) * block
	}
	i.serial++
	return i.serial
}

var serialBlocks atomic.Uint64

// frameAlive reports whether the frame at index fp is still the activation
// that had the given serial. It is not once that method has returned, nor in
// a process other than the one it ran in.
func (i *Interpreter) frameAlive(fp int, serial uint64) bool {
	return fp >= 0 && fp <= i.fp && i.frames[fp].serial == serial
}

// pushTemps pushes a frame's arguments, then nil for each of its other temps.
// args may lie on the stack just above sp.
func (i *Interpreter) pushTemps(args []Value, count int) {
	count = max(count, len(args))
	for i.sp+count > len(i.stack) {
		i.growStack()
	}
	temps := i.stack[i.sp : i.sp+count]
	for j := copy(temps, args); j < count; j++ {
		temps[j] = Nil
	}
	i.sp += count
}

func (i *Interpreter) pushFrame(method *CompiledMethod, receiver Value, args []Value) {
	i.checkFrameOverflow()
	i.checkKilled()

	i.fp++
	if i.fp >= len(i.frames) {
		// Grow the frame stack dynamically instead of panicking
		newFrames := make([]CallFrame, len(i.frames)*2)
		copy(newFrames, i.frames)
		i.frames = newFrames
	}

	// Save the base pointer for this frame
	bp := i.sp

	i.pushTemps(args, method.NumTemps)

	f := &i.frames[i.fp]
	f.Method = method
	f.Receiver = receiver
	f.IP = 0
	f.BP = bp
	f.Block = nil
	f.Captures = nil
	f.serial = i.newSerial()
	f.HomeFrame = 0
	f.HomeSerial = 0
	f.HomeSelf = Nil
	f.HomeMethod = nil

	// Profile method invocation
	if i.Profiler != nil {
		i.Profiler.RecordMethodInvocation(method)
	}
}

func (i *Interpreter) pushBlockFrame(bv *BlockValue, args []Value) {
	block, homeFrame := bv.Block, bv.HomeFrame
	i.checkFrameOverflow()
	i.checkKilled()

	i.fp++
	if i.fp >= len(i.frames) {
		// Grow the frame stack dynamically instead of panicking
		newFrames := make([]CallFrame, len(i.frames)*2)
		copy(newFrames, i.frames)
		i.frames = newFrames
	}

	bp := i.sp

	i.pushTemps(args, block.NumTemps)

	f := &i.frames[i.fp]
	f.Method = nil   // block frame
	f.Receiver = Nil // blocks don't have a receiver
	f.IP = 0
	f.BP = bp
	f.Block = block
	f.serial = i.newSerial()
	f.Captures = bv.Captures
	f.HomeFrame = homeFrame
	f.HomeSerial = bv.HomeSerial
	f.HomeSelf = bv.HomeSelf
	f.HomeMethod = bv.HomeMethod // method containing nested blocks

	// Profile block invocation
	if i.Profiler != nil {
		// Try to get the owning method from the home frame
		var ownerMethod *CompiledMethod
		blockIndex := -1
		if homeFrame >= 0 && homeFrame < len(i.frames) {
			ownerMethod = i.frames[homeFrame].Method
			// Find block index in owner method
			if ownerMethod != nil {
				for idx, b := range ownerMethod.Blocks {
					if b == block {
						blockIndex = idx
						break
					}
				}
			}
		}
		i.Profiler.RecordBlockInvocation(block, ownerMethod, blockIndex)
	}
}

func (i *Interpreter) popFrame() {
	frame := &i.frames[i.fp]
	i.sp = frame.BP // Discard temps
	// Zero the frame to release GC-visible references (Receiver, Captures, etc.)
	*frame = CallFrame{}
	i.fp--
	// NOTE: nothing to release here. Blocks may escape their home frame (stored
	// in Dictionaries, instance vars, etc.) and be invoked later as callbacks;
	// they are pointer-carrying Values reclaimed by Go's GC when unreachable
	// (the old sweep-based block registry was removed in the pointer-value
	// migration).
}

// ---------------------------------------------------------------------------
// Main interpreter loop
// ---------------------------------------------------------------------------

// Execute runs a compiled method with the given receiver and arguments.
// Returns the result value.
//
// Always-on safety: panics if invoked on an interpreter that does not
// belong to the calling goroutine. The interpreter's stack/frames are
// non-shared mutable state; cross-goroutine reuse silently corrupts
// dispatch (Issue A in docs/vm-concurrency-audit-2026-05-03.md).
func (i *Interpreter) Execute(method *CompiledMethod, receiver Value, args []Value) (result Value) {
	if i.vm != nil && i.vm.interpreter != nil {
		// currentInterpreter() returns this interpreter when (a) the
		// caller's goroutine is registered to it, or (b) no
		// interpreters are registered and `i` is the main interpreter.
		// Any other return value means we're being called from the
		// wrong goroutine for this interpreter.
		if cur := i.vm.currentInterpreter(); cur != i {
			panic("vm.Interpreter.Execute called on interpreter not " +
				"owned by current goroutine — call sites that span " +
				"goroutines must use vm.currentInterpreter() (or route " +
				"through vm.Execute / vm.Send, which do).")
		}
	}
	// Record the home frame for this method
	i.pushFrame(method, receiver, args)
	homeFrame := i.fp

	result = i.runFrame()
	if i.unwinding {
		if i.unwindTarget == homeFrame {
			for i.fp > homeFrame {
				i.popFrame()
			}
			if i.fp == homeFrame {
				i.popFrame()
			}
			result = i.unwindValue
			i.unwinding = false
			i.unwindValue = Nil
			return result
		}
		// A ^ on its way to a method below us: leave i.unwinding set, so that
		// whoever called us keeps unwinding.
		return Nil
	}
	return result
}

// ExecuteBlock evaluates a block with exactly the arguments it expects.
func (i *Interpreter) ExecuteBlock(bv *BlockValue, args []Value) Value {
	i.pushBlockFrame(bv, args)
	return i.runFrame()
}

// ExecuteBlockDetached evaluates a block as the body of a process or handler
// of its own, where the method it was written in is not running: a ^ in it, or
// in blocks inside it, ends the body with that value.
func (i *Interpreter) ExecuteBlockDetached(bv *BlockValue, args []Value) Value {
	if len(args) != bv.Block.Arity {
		return i.vm.signalWrongArgumentCount(bv.Block.Arity, len(args))
	}
	detached := *bv
	detached.HomeFrame = -1
	i.pushBlockFrame(&detached, args)
	homeFrame := i.fp
	result := i.runFrame()
	if v, handled := i.handleNLR(homeFrame, result); handled {
		return v
	}
	return result
}

// runFrame is the unified interpreter loop for both methods and blocks.
func (i *Interpreter) runFrame() Value {
	// debugActive is read once per frame entry: when no debugger is attached
	// (the common case) the per-instruction hook becomes a single local-bool
	// branch instead of two pointer loads plus an IsActive() call on every
	// dispatched instruction. A debugger attaching mid-frame is observed at the
	// next frame boundary (send/call).
	debugActive := i.vm != nil && i.vm.Debugger != nil && i.vm.Debugger.IsActive()
reload:
	// A send may move the frames, so whatever may send comes back here.
	frame := &i.frames[i.fp]
	bc := frame.Bytecode()
	literals := frame.Literals()
	isBlock := frame.IsBlock()
	ip, bp := frame.IP, frame.BP

	for {
		if ip >= len(bc) {
			// Implicit return at end of frame
			receiver := frame.Receiver // save before popFrame zeroes the frame
			i.popFrame()
			if isBlock {
				return Nil // Blocks return nil implicitly
			}
			return receiver // Methods return self implicitly
		}

		// --- Debugger hook ---
		// Check for breakpoints / stepping when debugger is active.
		if debugActive {
			frame.IP = ip
			var loc *SourceLoc
			className := ""
			methodName := ""
			if frame.Block != nil {
				loc = frame.Block.SourceLocation(frame.IP)
				// Blocks inherit class/method from their enclosing method
				if frame.HomeMethod != nil {
					if frame.HomeMethod.Class() != nil {
						className = frame.HomeMethod.Class().Name
					}
					methodName = frame.HomeMethod.Name()
				}
			} else if frame.Method != nil {
				loc = frame.Method.SourceLocation(frame.IP)
				if frame.Method.Class() != nil {
					className = frame.Method.Class().Name
				}
				methodName = frame.Method.Name()
			}
			if loc != nil {
				shouldBreak, _ := i.vm.Debugger.ShouldBreak(className, methodName, loc.Line, i.fp)
				if shouldBreak {
					i.vm.Debugger.WaitForResume()
				}
			}
		}

		op := Opcode(bc[ip])
		ip++

		// These never send, so they work on ip and leave frame alone.
		switch op {
		case OpNOP:
			// Do nothing
			continue

		case OpPOP:
			i.pop()
			continue

		case OpDUP:
			i.push(i.top())
			continue

		case OpPushNil:
			i.push(Nil)
			continue

		case OpPushTrue:
			i.push(True)
			continue

		case OpPushFalse:
			i.push(False)
			continue

		case OpPushSelf:
			i.push(frame.Self())
			continue

		case OpPushInt8:
			val := int8(bc[ip])
			ip++
			i.push(FromSmallInt(int64(val)))
			continue

		case OpPushInt32:
			val := int32(binary.LittleEndian.Uint32(bc[ip:]))
			ip += 4
			i.push(FromSmallInt(int64(val)))
			continue

		case OpPushLiteral:
			idx := binary.LittleEndian.Uint16(bc[ip:])
			ip += 2
			if int(idx) >= len(literals) {
				panic(fmt.Sprintf("runFrame: literal index %d out of bounds (len=%d)",
					idx, len(literals)))
			}
			i.push(literals[idx])
			continue

		case OpPushFloat:
			bits := binary.LittleEndian.Uint64(bc[ip:])
			ip += 8
			i.push(Value{hi: bits})
			continue

		case OpPushTemp:
			idx := bc[ip]
			ip++
			i.push(i.stack[bp+int(idx)])
			continue

		case OpStoreTemp:
			idx := bc[ip]
			ip++
			i.stack[bp+int(idx)] = i.top()
			continue

		case OpPushIvar:
			idx := bc[ip]
			ip++
			obj := instanceVars(frame.Self())
			if obj != nil && int(idx) < obj.NumSlots() {
				i.push(obj.GetSlot(int(idx)))
			} else {
				i.push(Nil)
			}
			continue

		case OpStoreIvar:
			idx := bc[ip]
			ip++
			obj := instanceVars(frame.Self())
			if obj != nil && int(idx) < obj.NumSlots() {
				obj.SetSlot(int(idx), i.top())
			}
			continue

		case OpPushCaptured:
			idx := bc[ip]
			ip++
			if int(idx) < len(frame.Captures) {
				i.push(frame.Captures[idx])
			} else {
				i.push(Nil)
			}
			continue

		case OpStoreCaptured:
			idx := bc[ip]
			ip++
			if int(idx) < len(frame.Captures) {
				frame.Captures[idx] = i.top()
			}
			continue

		case OpMakeCell:
			// Pop value from stack, create a cell containing it, push cell reference
			val := i.pop()
			i.push(NewCell(val))
			continue

		case OpCellGet:
			// Pop cell reference, push the value contained in the cell
			cellRef := i.pop()
			if cellRef.IsCell() {
				val := cellRef.CellGet()
				i.push(val)
			} else {
				// If not a cell, just push the value back (graceful degradation)
				i.push(cellRef)
			}
			continue

		case OpCellSet:
			// Stack: [... cell value] -> [... value]
			// Pop value, pop cell, store value in cell, push value back
			val := i.pop()
			cellRef := i.pop()
			if cellRef.IsCell() {
				cellRef.CellSet(val)
			}
			i.push(val)
			continue

		case OpSendPlus:
			if a, b, ok := i.smallInts(); ok {
				if sum := a + b; (sum^a)&(sum^b) >= 0 {
					i.replaceTwo(shiftedSmallInt(sum))
					continue
				}
			}

		case OpSendMinus:
			if a, b, ok := i.smallInts(); ok {
				if diff := a - b; (a^b)&(a^diff) >= 0 {
					i.replaceTwo(shiftedSmallInt(diff))
					continue
				}
			}

		case OpSendLT:
			if a, b, ok := i.smallInts(); ok {
				i.replaceTwo(boolValue(a < b))
				continue
			}

		case OpSendGT:
			if a, b, ok := i.smallInts(); ok {
				i.replaceTwo(boolValue(a > b))
				continue
			}

		case OpSendLE:
			if a, b, ok := i.smallInts(); ok {
				i.replaceTwo(boolValue(a <= b))
				continue
			}

		case OpSendGE:
			if a, b, ok := i.smallInts(); ok {
				i.replaceTwo(boolValue(a >= b))
				continue
			}

		case OpSendEQ:
			if a, b, ok := i.smallInts(); ok {
				i.replaceTwo(boolValue(a == b))
				continue
			}

		case OpSendNE:
			if a, b, ok := i.smallInts(); ok {
				i.replaceTwo(boolValue(a != b))
				continue
			}

		case OpJump:
			offset := int16(binary.LittleEndian.Uint16(bc[ip:]))
			ip += 2
			ip += int(offset)
			if offset < 0 {
				// Backward jump: an inlined loop that may never send.
				i.checkKilled()
			}
			continue

		case OpJumpTrue:
			if cond := i.top(); cond == True {
				i.sp--
				ip += 2 + int(int16(binary.LittleEndian.Uint16(bc[ip:])))
				continue
			} else if cond == False {
				i.sp--
				ip += 2
				continue
			}

		case OpJumpFalse:
			if cond := i.top(); cond == False {
				i.sp--
				ip += 2 + int(int16(binary.LittleEndian.Uint16(bc[ip:])))
				continue
			} else if cond == True {
				i.sp--
				ip += 2
				continue
			}

		case OpJumpNil:
			offset := int16(binary.LittleEndian.Uint16(bc[ip:]))
			ip += 2
			cond := i.pop()
			if cond == Nil {
				ip += int(offset)
			}
			continue

		case OpJumpNotNil:
			offset := int16(binary.LittleEndian.Uint16(bc[ip:]))
			ip += 2
			cond := i.pop()
			if cond != Nil {
				ip += int(offset)
			}
			continue

		case OpCaptureTemp:
			idx := bc[ip]
			ip++
			i.push(i.stack[bp+int(idx)])
			continue

		case OpCaptureIvar:
			idx := bc[ip]
			ip++
			obj := instanceVars(frame.Self())
			if obj != nil {
				i.push(obj.GetSlot(int(idx)))
			} else {
				i.push(Nil)
			}
			continue
		}

		// The rest may send, which looks at frame.IP and may move the frames.
		frame.IP = ip
		switch op {
		// --- Push constants ---
		case OpPushContext:
			// Create a reified context (thisContext) representing the current execution state
			ctx := i.createContext(frame)
			i.push(i.vm.registry.RegisterContextValue(ctx))

		// --- Variables ---
		case OpPushGlobal:
			i.execPushGlobal(frame, bc, literals)

		case OpStoreGlobal:
			i.execStoreGlobal(frame, bc, literals)

		case OpPushClassVar:
			i.execPushClassVar(frame, bc, literals)

		case OpStoreClassVar:
			i.execStoreClassVar(frame, bc, literals)

		// --- Message sends ---
		case OpSend:
			sel := int(binary.LittleEndian.Uint16(bc[frame.IP:]))
			frame.IP += 2
			argc := int(bc[frame.IP])
			frame.IP++
			result := i.send(sel, argc)
			if i.unwinding {
				i.popFrame()
				return Nil
			}
			i.push(result)

		case OpTailSend:
			result, doContinue, doReturn := i.execTailSend(frame, bc, isBlock)
			if doContinue {
				goto reload
			}
			if doReturn {
				return Nil
			}
			i.push(result)

		case OpSendSuper:
			result, doReturn := i.execSendSuper(frame, bc, isBlock)
			if doReturn {
				return Nil
			}
			i.push(result)

		// --- Optimized sends ---
		case OpSendPlus:
			if result, doReturn := i.execOptimizedBinarySend(i.primitivePlus); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendMinus:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveMinus); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendTimes:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveTimes); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendDiv:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveDiv); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendMod:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveMod); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendLT:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveLT); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendGT:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveGT); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendLE:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveLE); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendGE:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveGE); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendEQ:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveEQ); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendNE:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveNE); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendAt:
			if result, doReturn := i.execOptimizedBinarySend(i.primitiveAt); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendAtPut:
			val := i.pop()
			idx := i.pop()
			rcvr := i.pop()
			result := i.primitiveAtPut(rcvr, idx, val)
			if i.unwinding {
				i.popFrame()
				return Nil
			}
			i.push(result)

		case OpSendSize:
			if result, doReturn := i.execOptimizedUnarySend(i.primitiveSize); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendValue:
			result := i.sendValue(0)
			if i.unwinding {
				i.popFrame()
				return Nil
			}
			i.push(result)

		case OpSendValue1:
			result := i.sendValue(1)
			if i.unwinding {
				i.popFrame()
				return Nil
			}
			i.push(result)

		case OpSendValue2:
			result := i.sendValue(2)
			if i.unwinding {
				i.popFrame()
				return Nil
			}
			i.push(result)

		case OpSendNew:
			if result, doReturn := i.execOptimizedUnarySend(i.primitiveNew); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		case OpSendClass:
			if result, doReturn := i.execOptimizedUnarySend(i.primitiveClass); doReturn {
				return Nil
			} else {
				i.push(result)
			}

		// --- Control flow ---
		case OpJumpTrue:
			// ST-80 blue-book jump semantics: inlined conditionals require an
			// actual Boolean (matches the DNU a real ifTrue:/and: send would
			// raise on a non-boolean).
			frame.IP += 2
			i.signalMustBeBoolean(i.pop())

		case OpJumpFalse:
			// ST-80 blue-book jump semantics: inlined conditionals require an
			// actual Boolean (matches the DNU a real ifTrue:/and: send would
			// raise on a non-boolean).
			frame.IP += 2
			i.signalMustBeBoolean(i.pop())

		// --- Returns ---
		case OpReturnTop:
			return i.execReturnTop(frame, isBlock)

		case OpReturnSelf:
			result := frame.Self()
			i.popFrame()
			return result

		case OpReturnNil:
			i.popFrame()
			return Nil

		case OpBlockReturn:
			// Local return from block (or method - same behavior)
			result := i.pop()
			i.popFrame()
			return result

		// --- Blocks ---
		case OpCreateBlock:
			i.execCreateBlock(frame, bc, isBlock)

		// --- Object creation ---
		case OpCreateArray:
			size := int(bc[frame.IP])
			frame.IP++
			// peekN returns a zero-allocation view into the stack.
			// NewObjectWithSlots copies elements individually, so no aliasing risk.
			elements := i.peekN(size)
			arr := i.vm.NewArrayWithElements(elements)
			i.dropN(size)
			i.push(arr)

		case OpCreateDict:
			pairs := int(bc[frame.IP])
			frame.IP++
			// Stack has interleaved key-value pairs: k1, v1, k2, v2, ...
			items := i.peekN(pairs * 2)
			dict := i.vm.registry.NewDictionaryValue()
			for j := 0; j < pairs; j++ {
				key := items[j*2]
				val := items[j*2+1]
				i.vm.DictionaryAtPut(dict, key, val)
			}
			i.dropN(pairs * 2)
			i.push(dict)

		case OpCreateObject:
			classIdx := binary.LittleEndian.Uint16(bc[frame.IP:])
			frame.IP += 2
			nSlots := int(bc[frame.IP])
			frame.IP++
			_ = classIdx
			_ = nSlots
			// Would create object with given class and slots
			i.push(Nil)

		default:
			panic(fmt.Sprintf("unknown opcode: %02X (%s)", op, op))
		}
		goto reload
	}
}

// smallInts answers the two topmost values, shifted left by 16 bits so that
// their signs and overflow are those of an int64, if both are SmallIntegers.
func (i *Interpreter) smallInts() (a, b int64, ok bool) {
	if i.sp < 2 {
		return 0, 0, false
	}
	x, y := &i.stack[i.sp-2], &i.stack[i.sp-1]
	if !x.IsSmallInt() || !y.IsSmallInt() {
		return 0, 0, false
	}
	return int64(x.hi << 16), int64(y.hi << 16), true
}

func shiftedSmallInt(n int64) Value {
	return Value{hi: nanBits | tagInt | uint64(n)>>16}
}

func boolValue(b bool) Value {
	if b {
		return True
	}
	return False
}

// replaceTwo pops two values and pushes one.
func (i *Interpreter) replaceTwo(v Value) {
	i.sp--
	i.stack[i.sp-1] = v
}

// valueWith evaluates valuable with one argument. i must be the interpreter
// of the current goroutine.
func (i *Interpreter) valueWith(valuable, arg Value) Value {
	i.push(valuable)
	i.push(arg)
	return i.sendValue(1)
}

// sendValue sends value, value: or value:value: to what lies under its argc
// arguments on the stack.
func (i *Interpreter) sendValue(argc int) Value {
	args := i.peekN(argc)
	i.dropN(argc)
	rcvr := i.pop()
	if bv := rcvr.blockPtr(); bv != nil && bv.Block.Arity == argc {
		// As in send, the frame may overwrite args as it copies them.
		i.pushBlockFrame(bv, args)
		return i.runFrame()
	}
	return i.vm.valueOf(rcvr, slices.Clone(args))
}

// ---------------------------------------------------------------------------
// Message sending
// ---------------------------------------------------------------------------

// send performs a message send via VTable lookup.
func (i *Interpreter) send(selector int, argc int) (result Value) {
	// peekN returns a zero-allocation view into the stack.
	// Safe for pushFrame (which copies values individually) and for
	// sendDoesNotUnderstand/Invoke (which read values before stack mutation).
	args := i.peekN(argc)
	i.dropN(argc)
	rcvr := i.pop()

	// Get the vtable for the receiver
	vt := i.vtableFor(rcvr)
	if vt == nil {
		// sendDoesNotUnderstand reads args immediately (createMessage copies
		// element values into an Object), so the peekN slice is safe here.
		return i.sendDoesNotUnderstand(rcvr, selector, args)
	}

	method := vt.Lookup(selector)
	if method == nil {
		return i.sendDoesNotUnderstand(rcvr, selector, args)
	}

	// Check if it's a compiled method or primitive
	if cm, ok := method.(*CompiledMethod); ok {
		// pushFrame iterates args and pushes each value individually.
		// Since sp was already decremented past the args region, pushFrame
		// writes to positions below where peekN points — no aliasing.
		i.pushFrame(cm, rcvr, args)
		homeFrame := i.fp

		result = i.runFrame()
		if v, handled := i.handleNLR(homeFrame, result); handled {
			return v
		}
		return result
	}

	// Primitive method — args may be retained by the callee, so copy
	// from the peekN view into a stack-local buffer to avoid aliasing.
	var argBuf [16]Value
	var argsCopy []Value
	if argc <= len(argBuf) {
		copy(argBuf[:argc], args)
		argsCopy = argBuf[:argc]
	} else {
		argsCopy = make([]Value, argc)
		copy(argsCopy, args)
	}
	// rcvr and argsCopy are Go locals, so Go's GC keeps everything the
	// primitive touches alive for the duration of the call. Blocks the
	// primitive evaluates (ifTrue:, whileTrue:, to:do:, …) push frames at
	// the current sp; the old arg slots below it are dead and safe to reuse.
	if i.vm != nil && i.vm.SamplingProfiler() != nil {
		name := methodName(method)
		atomic.StorePointer(&i.activePrimitiveName, unsafe.Pointer(&name))
		result = method.Invoke(i.vm, rcvr, argsCopy)
		atomic.StorePointer(&i.activePrimitiveName, nil)
	} else {
		result = method.Invoke(i.vm, rcvr, argsCopy)
	}

	// Primitives that evaluate blocks (e.g. ifTrue:, whileTrue:) can
	// trigger a non-local return, setting i.unwinding.  Propagate the
	// unwind value so the caller's runFrame loop handles it correctly
	// instead of pushing the primitive's own return value.
	if i.unwinding {
		return i.unwindValue
	}
	return result
}

// handleNLR checks whether the interpreter is unwinding due to a non-local
// return after runFrame() completes. If the unwind targets homeFrame, it pops
// frames back to (and including) homeFrame, captures the unwind value, clears
// the unwinding state, and returns (value, true). If the unwind targets a
// different frame, it returns (Nil, true) to propagate. When not unwinding it
// returns (result, false) — the caller should use result as-is.
func (i *Interpreter) handleNLR(homeFrame int, result Value) (Value, bool) {
	if !i.unwinding {
		return result, false
	}
	if i.unwindTarget == homeFrame {
		for i.fp > homeFrame {
			i.popFrame()
		}
		if i.fp == homeFrame {
			i.popFrame()
		}
		val := i.unwindValue
		i.unwinding = false
		i.unwindValue = Nil
		return val, true
	}
	return Nil, true // propagate
}

// sendDoesNotUnderstand dispatches doesNotUnderstand: with a reified Message.
// It looks up doesNotUnderstand: on the receiver's vtable and invokes it with
// a Message object containing the original selector and arguments.
// If doesNotUnderstand: is not defined (e.g. before .mag libraries are loaded),
// falls back to returning Nil for backward compatibility.
func (i *Interpreter) sendDoesNotUnderstand(receiver Value, selectorID int, args []Value) Value {
	if i.vm == nil {
		return Nil
	}

	// Look up doesNotUnderstand: on the receiver
	dnuSelectorID := i.vm.Selectors.Intern("doesNotUnderstand:")
	vt := i.vtableFor(receiver)
	if vt == nil {
		return Nil
	}

	dnuMethod := vt.Lookup(dnuSelectorID)
	if dnuMethod == nil {
		return i.vm.signalNotUnderstood(receiver, i.vm.createMessage(
			i.vm.Symbols.SymbolValue(i.vm.Selectors.Name(selectorID)), args))
	}

	// Create a Message object with the original selector and arguments.
	// Convert selector ID (from the SelectorTable) to a proper Symbol value
	// (from the SymbolTable) so the Message's selector is a real Symbol.
	selectorName := i.vm.Selectors.Name(selectorID)
	selectorSym := i.vm.Symbols.SymbolValue(selectorName)
	msg := i.vm.createMessage(selectorSym, args)

	// Invoke doesNotUnderstand: directly (not via send, to avoid recursion)
	if cm, ok := dnuMethod.(*CompiledMethod); ok {
		return i.Execute(cm, receiver, []Value{msg})
	}
	return dnuMethod.Invoke(i.vm, receiver, []Value{msg})
}

// sendSuper performs a super send.
func (i *Interpreter) sendSuper(selector int, argc int, callingMethod *CompiledMethod) (result Value) {
	args := i.peekN(argc)
	i.dropN(argc)
	rcvr := i.pop()

	// Get the defining class and determine if this is a class method
	definingClass := callingMethod.Class()
	isClassMethod := callingMethod.IsClassMethod

	// Start lookup from superclass
	if definingClass == nil || definingClass.Superclass == nil {
		return i.sendDoesNotUnderstand(rcvr, selector, args)
	}

	// For class methods, use ClassVTable; for instance methods, use VTable
	var vt *VTable
	if isClassMethod {
		vt = definingClass.Superclass.ClassVTable
	} else {
		vt = definingClass.Superclass.VTable
	}
	var method Method
	if vt != nil {
		method = vt.Lookup(selector)
	}
	if method == nil {
		return i.sendDoesNotUnderstand(rcvr, selector, args)
	}

	if cm, ok := method.(*CompiledMethod); ok {
		i.pushFrame(cm, rcvr, args)
		homeFrame := i.fp

		result = i.runFrame()
		if v, handled := i.handleNLR(homeFrame, result); handled {
			return v
		}
		return result
	}

	// Primitive method — copy args from the peekN view to avoid aliasing.
	var argBuf [16]Value
	var argsCopy []Value
	if argc <= len(argBuf) {
		copy(argBuf[:argc], args)
		argsCopy = argBuf[:argc]
	} else {
		argsCopy = make([]Value, argc)
		copy(argsCopy, args)
	}
	if i.vm != nil && i.vm.SamplingProfiler() != nil {
		name := methodName(method)
		atomic.StorePointer(&i.activePrimitiveName, unsafe.Pointer(&name))
		result = method.Invoke(i.vm, rcvr, argsCopy)
		atomic.StorePointer(&i.activePrimitiveName, nil)
	} else {
		result = method.Invoke(i.vm, rcvr, argsCopy)
	}

	// Primitives that evaluate blocks can trigger NLR (see send()).
	if i.unwinding {
		return i.unwindValue
	}
	return result
}

// vtableFor returns the vtable for a value.
// Every interpreter is backed by a VM (NewInterpreter() constructs one for
// tests), so this always uses the VM's central dispatch table.
func (i *Interpreter) vtableFor(v Value) *VTable {
	return i.vtableForVM(v, i.vm)
}

// vtableForVM uses the VM's direct class pointers and central symbol dispatch table.
func (i *Interpreter) vtableForVM(v Value, vm *VM) *VTable {
	switch {
	case v == Nil:
		return vm.UndefinedObjectClass.VTable
	case v == True:
		return vm.TrueClass.VTable
	case v == False:
		return vm.FalseClass.VTable
	case v.IsSmallInt():
		return vm.SmallIntegerClass.VTable
	case v.IsFloat():
		return vm.FloatClass.VTable
	case v.IsBlock():
		return vm.BlockClass.VTable
	case v.IsContext():
		return vm.ContextClass.VTable
	case v.IsSymbolEncoded():
		cls, isClassSide := vm.symbolDispatch.ClassForSymbolVM(v, vm)
		if cls != nil {
			if isClassSide {
				if cls.ClassVTable != nil {
					return cls.ClassVTable
				}
				return cls.VTable
			}
			return cls.VTable
		}
		// A plain Symbol — even one that spells a class name. (Classes are
		// first-class class values; treating #Object as the Object class made
		// symbol messages like asString or == answer nil.)
		return vm.SymbolClass.VTable
	case v.isHeap():
		if v.hi == kindObject {
			obj := ObjectFromValue(v)
			if obj != nil {
				return obj.VTablePtr()
			}
			return nil
		}
		if v.hi == kindClassValue {
			// Class-side dispatch via the class's ClassVTable — no metaclass
			// materialization on this hot path (see Send).
			c := (*Class)(v.ptr)
			if c == nil {
				return nil
			}
			if c.ClassVTable != nil {
				return c.ClassVTable
			}
			return c.VTable
		}
		// Other pointer-carrying heap kinds (BigInt, Result, …) resolve their
		// vtable through the class returned by classForHeap.
		if cls := vm.classForHeap(v); cls != nil {
			return cls.VTable
		}
	}
	return nil
}

// ---------------------------------------------------------------------------
// Context support (thisContext)
// ---------------------------------------------------------------------------

// createContext creates a ContextValue from the current execution state.
// This captures the state of a CallFrame at the current moment.
func (i *Interpreter) createContext(frame *CallFrame) *ContextValue {
	ctx := &ContextValue{
		Receiver:   frame.Self(),
		IP:         frame.IP,
		FrameIndex: i.fp,
	}

	// Set method or block
	if frame.Block != nil {
		ctx.Block = frame.Block
		ctx.Captures = make([]Value, len(frame.Captures))
		copy(ctx.Captures, frame.Captures)
	} else {
		ctx.Method = frame.Method
	}

	// Copy arguments (first NumArgs temps)
	numArgs := 0
	if frame.Block != nil {
		numArgs = frame.Block.Arity
	} else if frame.Method != nil {
		numArgs = frame.Method.Arity
	}
	if numArgs > 0 {
		ctx.Args = make([]Value, numArgs)
		for j := 0; j < numArgs && frame.BP+j < i.sp; j++ {
			ctx.Args[j] = i.stack[frame.BP+j]
		}
	}

	// Copy all temps
	numTemps := 0
	if frame.Block != nil {
		numTemps = frame.Block.NumTemps
	} else if frame.Method != nil {
		numTemps = frame.Method.NumTemps
	}
	if numTemps > 0 {
		ctx.Temps = make([]Value, numTemps)
		for j := 0; j < numTemps && frame.BP+j < i.sp; j++ {
			ctx.Temps[j] = i.stack[frame.BP+j]
		}
	}

	// Set sender (calling context) if there is one
	if i.fp > 0 {
		ctx.Sender = i.createContextForFrame(i.fp - 1)
	}

	// Set home context for blocks
	if frame.Block != nil && frame.HomeFrame >= 0 {
		ctx.Home = i.createContextForFrame(frame.HomeFrame)
	}

	return ctx
}

// createContextForFrame creates a context for a specific frame index.
// This is used for sender chain creation.
func (i *Interpreter) createContextForFrame(frameIdx int) *ContextValue {
	if frameIdx < 0 || frameIdx > i.fp {
		return nil
	}
	frame := &i.frames[frameIdx]

	ctx := &ContextValue{
		Receiver:   frame.Self(),
		IP:         frame.IP,
		FrameIndex: frameIdx,
	}

	if frame.Block != nil {
		ctx.Block = frame.Block
		ctx.Captures = make([]Value, len(frame.Captures))
		copy(ctx.Captures, frame.Captures)
	} else {
		ctx.Method = frame.Method
	}

	// Copy args and temps
	numArgs := 0
	numTemps := 0
	if frame.Block != nil {
		numArgs = frame.Block.Arity
		numTemps = frame.Block.NumTemps
	} else if frame.Method != nil {
		numArgs = frame.Method.Arity
		numTemps = frame.Method.NumTemps
	}

	if numArgs > 0 {
		ctx.Args = make([]Value, numArgs)
		for j := 0; j < numArgs && frame.BP+j < len(i.stack); j++ {
			ctx.Args[j] = i.stack[frame.BP+j]
		}
	}

	if numTemps > 0 {
		ctx.Temps = make([]Value, numTemps)
		for j := 0; j < numTemps && frame.BP+j < len(i.stack); j++ {
			ctx.Temps[j] = i.stack[frame.BP+j]
		}
	}

	return ctx
}

// ---------------------------------------------------------------------------
// Block support
// ---------------------------------------------------------------------------

// BlockValue wraps a block with its captures.
// This is a simplified representation; a full implementation would
// use a proper Block class.
type BlockValue struct {
	heapHeader

	Block    *BlockMethod
	Captures []Value

	// HomeFrame is the frame index of the method activation the block belongs
	// to, or -1 if there is none. The frame may be gone, and its slot reused,
	// by the time the block runs: HomeSerial tells (see frameAlive).
	HomeFrame  int
	HomeSerial uint64
	HomeSelf   Value           // self in that method
	HomeMethod *CompiledMethod // that method
}

func (i *Interpreter) createBlockValue(block *BlockMethod, captures []Value) Value {
	if i.fp < 0 {
		return makeBlockValue(&BlockValue{Block: block, Captures: captures, HomeFrame: -1, HomeSelf: Nil})
	}
	frame := &i.frames[i.fp]
	bv := &BlockValue{
		Block:      block,
		Captures:   captures,
		HomeFrame:  i.fp,
		HomeSerial: frame.serial,
		HomeSelf:   frame.Self(),
		HomeMethod: frame.Method,
	}
	if frame.Block != nil {
		bv.HomeMethod = frame.HomeMethod
		if frame.HomeFrame >= 0 {
			// A block inside a block has the same home. (Inside a detached
			// block, home is the detached block itself.)
			bv.HomeFrame, bv.HomeSerial = frame.HomeFrame, frame.HomeSerial
		}
	}
	return makeBlockValue(bv)
}

func (i *Interpreter) getBlockValue(v Value) *BlockValue {
	return v.blockPtr()
}

// ---------------------------------------------------------------------------
// Primitive operations (fast paths)
// ---------------------------------------------------------------------------

// sendUnaryFallback performs a VTable lookup for a unary message when the
// primitive fast path doesn't handle the receiver type. This allows custom
// implementations (e.g., Set>>size, class-side new) to be dispatched correctly
// by the optimized unary opcodes (OpSendSize, OpSendNew, etc.).
func (i *Interpreter) sendUnaryFallback(rcvr Value, selectorID int) (result Value) {
	var method Method
	if vt := i.vtableFor(rcvr); vt != nil {
		method = vt.Lookup(selectorID)
	}
	if method == nil {
		return i.sendDoesNotUnderstand(rcvr, selectorID, nil)
	}
	if cm, ok := method.(*CompiledMethod); ok {
		i.pushFrame(cm, rcvr, nil)
		homeFrame := i.fp

		result = i.runFrame()
		if v, handled := i.handleNLR(homeFrame, result); handled {
			return v
		}
		return result
	}
	if i.vm != nil && i.vm.SamplingProfiler() != nil {
		name := methodName(method)
		atomic.StorePointer(&i.activePrimitiveName, unsafe.Pointer(&name))
		result = method.Invoke(i.vm, rcvr, nil)
		atomic.StorePointer(&i.activePrimitiveName, nil)
		return result
	}
	return method.Invoke(i.vm, rcvr, nil)
}

// sendBinaryFallback performs a VTable lookup for a binary operator when the
// primitive fast path doesn't handle the receiver type. This allows methods
// loaded from .mag files (e.g., String comparison operators) to be dispatched
// correctly by the optimized binary opcodes (OpSendLT, OpSendGT, etc.).
func (i *Interpreter) sendBinaryFallback(rcvr, arg Value, selectorID int) (result Value) {
	var method Method
	if vt := i.vtableFor(rcvr); vt != nil {
		method = vt.Lookup(selectorID)
	}
	if method == nil {
		return i.sendDoesNotUnderstand(rcvr, selectorID, []Value{arg})
	}
	// Stack-local buffer avoids heap allocation for the single-arg slice.
	// pushFrame iterates args individually, so this is safe.
	argBuf := [1]Value{arg}
	args := argBuf[:]
	if cm, ok := method.(*CompiledMethod); ok {
		i.pushFrame(cm, rcvr, args)
		homeFrame := i.fp

		result = i.runFrame()
		if v, handled := i.handleNLR(homeFrame, result); handled {
			return v
		}
		return result
	}
	if i.vm != nil && i.vm.SamplingProfiler() != nil {
		name := methodName(method)
		atomic.StorePointer(&i.activePrimitiveName, unsafe.Pointer(&name))
		result = method.Invoke(i.vm, rcvr, args)
		atomic.StorePointer(&i.activePrimitiveName, nil)
		return result
	}
	return method.Invoke(i.vm, rcvr, args)
}

// methodName extracts the name from a Method. All concrete method types
// implement namedMethod (Name() string), but the Method interface itself
// only has Invoke(). This avoids widening the minimal interface.
func methodName(m Method) string {
	if nm, ok := m.(namedMethod); ok {
		return nm.Name()
	}
	return "<unknown>"
}

func (i *Interpreter) primitivePlus(a, b Value) Value {
	if a.IsSmallInt() && b.IsSmallInt() {
		result := a.SmallInt() + b.SmallInt()
		if v, ok := TryFromSmallInt(result); ok {
			return v
		}
		// Overflow: promote to BigInt
		return i.vm.registry.NewBigIntValue(new(big.Int).Add(big.NewInt(a.SmallInt()), big.NewInt(b.SmallInt())))
	}
	if a.IsFloat() && b.IsFloat() {
		return FromFloat64(a.Float64() + b.Float64())
	}
	if a.IsSmallInt() && b.IsFloat() {
		return FromFloat64(float64(a.SmallInt()) + b.Float64())
	}
	if a.IsFloat() && b.IsSmallInt() {
		return FromFloat64(a.Float64() + float64(b.SmallInt()))
	}
	return i.sendBinaryFallback(a, b, i.selectorPlus)
}

func (i *Interpreter) primitiveMinus(a, b Value) Value {
	if a.IsSmallInt() && b.IsSmallInt() {
		result := a.SmallInt() - b.SmallInt()
		if v, ok := TryFromSmallInt(result); ok {
			return v
		}
		// Overflow: promote to BigInt
		return i.vm.registry.NewBigIntValue(new(big.Int).Sub(big.NewInt(a.SmallInt()), big.NewInt(b.SmallInt())))
	}
	if a.IsFloat() && b.IsFloat() {
		return FromFloat64(a.Float64() - b.Float64())
	}
	if a.IsSmallInt() && b.IsFloat() {
		return FromFloat64(float64(a.SmallInt()) - b.Float64())
	}
	if a.IsFloat() && b.IsSmallInt() {
		return FromFloat64(a.Float64() - float64(b.SmallInt()))
	}
	return i.sendBinaryFallback(a, b, i.selectorMinus)
}

func (i *Interpreter) primitiveTimes(a, b Value) Value {
	if a.IsSmallInt() && b.IsSmallInt() {
		ax, bx := a.SmallInt(), b.SmallInt()
		result := ax * bx
		// Check for overflow: if b!=0 and result/b != a, overflow occurred
		if bx != 0 && result/bx != ax {
			bigResult := new(big.Int).Mul(big.NewInt(ax), big.NewInt(bx))
			return i.vm.registry.NewBigIntValue(bigResult)
		}
		if v, ok := TryFromSmallInt(result); ok {
			return v
		}
		// Fits in int64 but not SmallInt (48-bit) — promote to BigInt
		return i.vm.registry.NewBigIntValue(big.NewInt(result))
	}
	if a.IsFloat() && b.IsFloat() {
		return FromFloat64(a.Float64() * b.Float64())
	}
	if a.IsSmallInt() && b.IsFloat() {
		return FromFloat64(float64(a.SmallInt()) * b.Float64())
	}
	if a.IsFloat() && b.IsSmallInt() {
		return FromFloat64(a.Float64() * float64(b.SmallInt()))
	}
	return i.sendBinaryFallback(a, b, i.selectorTimes)
}

func (i *Interpreter) primitiveDiv(a, b Value) Value {
	if a.IsSmallInt() && b.IsSmallInt() {
		x, y := a.SmallInt(), b.SmallInt()
		if y != 0 && x%y == 0 {
			// MinSmallInt / -1 overflows the 48-bit range; promote.
			return i.vm.registry.NewIntegerValue(x / y)
		}
	} else if a.IsFloat() && b.IsFloat() && b.Float64() != 0 {
		return FromFloat64(a.Float64() / b.Float64())
	}
	// Everything else (a Fraction result, ZeroDivide, mixed kinds) is in /.
	return i.sendBinaryFallback(a, b, i.selectorDiv)
}

func (i *Interpreter) primitiveMod(a, b Value) Value {
	if a.IsSmallInt() && b.IsSmallInt() {
		if b.SmallInt() == 0 {
			return i.vm.SignalZeroDivide()
		}
		return FromSmallInt(FloorMod(a.SmallInt(), b.SmallInt()))
	}
	return i.sendBinaryFallback(a, b, i.selectorMod)
}

func (i *Interpreter) primitiveLT(a, b Value) Value {
	if a.IsSmallInt() && b.IsSmallInt() {
		if a.SmallInt() < b.SmallInt() {
			return True
		}
		return False
	}
	if a.IsFloat() && b.IsFloat() {
		if a.Float64() < b.Float64() {
			return True
		}
		return False
	}
	return i.sendBinaryFallback(a, b, i.selectorLT)
}

func (i *Interpreter) primitiveGT(a, b Value) Value {
	if a.IsSmallInt() && b.IsSmallInt() {
		if a.SmallInt() > b.SmallInt() {
			return True
		}
		return False
	}
	if a.IsFloat() && b.IsFloat() {
		if a.Float64() > b.Float64() {
			return True
		}
		return False
	}
	return i.sendBinaryFallback(a, b, i.selectorGT)
}

func (i *Interpreter) primitiveLE(a, b Value) Value {
	if a.IsSmallInt() && b.IsSmallInt() {
		if a.SmallInt() <= b.SmallInt() {
			return True
		}
		return False
	}
	return i.sendBinaryFallback(a, b, i.selectorLE)
}

func (i *Interpreter) primitiveGE(a, b Value) Value {
	if a.IsSmallInt() && b.IsSmallInt() {
		if a.SmallInt() >= b.SmallInt() {
			return True
		}
		return False
	}
	return i.sendBinaryFallback(a, b, i.selectorGE)
}

func (i *Interpreter) primitiveEQ(a, b Value) Value {
	switch {
	case a.IsSmallInt() && b.IsSmallInt():
		return FromBool(a == b)
	case a.IsFloat() && b.IsFloat():
		return FromBool(a.Float64() == b.Float64()) // NaN is not equal to itself
	case IsStringValue(a):
		return FromBool(a == b || IsStringValue(b) && i.vm.registry.CompareStrings(a, b))
	case a.IsSymbol() || a == Nil || a == True || a == False:
		return FromBool(a == b)
	}
	return i.sendBinaryFallback(a, b, i.selectorEQ)
}

func (i *Interpreter) primitiveNE(a, b Value) Value {
	if i.primitiveEQ(a, b) == True {
		return False
	}
	return True
}

func (i *Interpreter) primitiveAt(rcvr, idx Value) Value {
	return i.sendBinaryFallback(rcvr, idx, i.selectorAt)
}

func (i *Interpreter) primitiveAtPut(rcvr, idx, val Value) Value {
	return i.vm.Send(rcvr, "at:put:", []Value{idx, val})
}

func (i *Interpreter) primitiveSize(rcvr Value) Value {
	return i.sendUnaryFallback(rcvr, i.selectorSize)
}

func (i *Interpreter) primitiveNew(rcvr Value) Value {
	return i.sendUnaryFallback(rcvr, i.selectorNew)
}

func (i *Interpreter) primitiveClass(rcvr Value) Value {
	if i.vm != nil {
		return i.vm.primitiveClass(rcvr)
	}
	return Nil
}
