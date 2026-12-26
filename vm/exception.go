package vm

import (
	"cmp"
	"fmt"
	"os"
	"strings"
)

// ---------------------------------------------------------------------------
// Exception Handling Infrastructure
// ---------------------------------------------------------------------------

// ExceptionHandler is an active on:do:. Handlers form a linked list, innermost
// first; Interpreter.exceptionHandlers is its head.
type ExceptionHandler struct {
	Selector   Value             // a class, an ExceptionSet, or any object that answers handles:
	Block      Value             // the handler block, [:ex | ...]
	FrameIndex int               // frame that sent on:do:
	Prev       *ExceptionHandler // next handler out
	limits     *restriction      // on the sender of on:do:, and so on the handler block
}

// ExceptionObject is an instance of Exception or a subclass.
type ExceptionObject struct {
	heapHeader

	ExceptionClass *Class
	MessageText    Value   // Nil until set; Exception>>messageText then answers the description
	Tag            Value   // optional tag for identification
	Receiver       Value   // MessageNotUnderstood: the object that got the message
	Message        Value   // MessageNotUnderstood: the Message it did not understand
	Fields         *Object // instance variables declared by subclasses; nil if none

	// handler is the on:do: whose handler block is running for this exception,
	// nil when none is.
	handler *ExceptionHandler
	// signalFrame is the frame that signalled, valid while handler is set.
	signalFrame int

	// CapturedFrames is the call stack where the exception was first signalled.
	// Source positions are resolved on demand, so the snapshot is cheap.
	CapturedFrames []TraceFrame
}

// newException makes an exception of class cls. messageText may be Nil.
func (vm *VM) newException(cls *Class, messageText Value) (Value, *ExceptionObject) {
	ex := &ExceptionObject{ExceptionClass: cls, MessageText: messageText, Tag: Nil, Receiver: Nil, Message: Nil}
	if cls.NumSlots > 0 {
		ex.Fields = cls.NewInstance()
	}
	return vm.registry.RegisterExceptionValue(ex), ex
}

// instanceVars answers the object holding v's instance variables, or nil if v
// is of a kind that has none.
func instanceVars(v Value) *Object {
	if v.ptr == nil {
		return nil
	}
	switch v.hi {
	case kindObject:
		return (*Object)(v.ptr)
	case kindException:
		return (*ExceptionObject)(v.ptr).Fields
	case kindList:
		return (*ListObject)(v.ptr).fields
	case kindDictionary:
		return (*DictionaryObject)(v.ptr).fields
	}
	return nil
}

// TraceFrame is one entry in a captured stack trace. Designed to be cheap to
// snapshot at signal time: just three pointers, an int, and a small string.
// Source location is resolved later from Method/Block + IP.
type TraceFrame struct {
	ClassName string          // class name, or "" for blocks
	Selector  string          // selector name, or "<block>" for blocks
	IP        int             // instruction pointer at frame
	Method    *CompiledMethod // method ref (nil for pure blocks where Block is set)
	Block     *BlockMethod    // block ref (nil for non-block frames)
}

// MaxCapturedTraceDepth bounds the number of frames captured at signal time.
// The bottom of a long stack is rarely informative; this caps pathological
// runaway-recursion cost.
const MaxCapturedTraceDepth = 256

// IsException returns true if this value is an exception.
func (v Value) IsException() bool {
	return v.ptr != nil && v.hi == kindException
}

// ---------------------------------------------------------------------------
// Signalling
//
// An exception's handler runs on top of the stack that signalled it. Nothing
// is unwound until the handler decides what to do:
//
//   - resume: answers a value from the signal, and execution goes on there;
//   - return:, or simply finishing the handler block, unwinds to the on:do:
//     and answers a value from it, running ensure: blocks on the way;
//   - retry and retryUsing: unwind the same way and evaluate again;
//   - pass and outer look for the next handler out.
//
// The unwinding cases use a Go panic, so Go code between the signal and the
// on:do: is left properly.
// ---------------------------------------------------------------------------

// SignaledException is the panic value for an exception that no handler took.
// It unwinds the whole process.
type SignaledException struct {
	Exception Value
	Object    *ExceptionObject
}

// messageText answers what an exception keeps of the text it is given: a String, or
// nil for none. The displayString stands for any other object, because an
// exception that hides what it was about is worse than an odd text.
func (vm *VM) messageText(text Value) Value {
	switch {
	case text == Nil || IsStringValue(text):
		return text
	case text.IsSymbol():
		return vm.registry.NewStringValue(vm.Symbols.Name(text.SymbolID()))
	}
	return vm.Send(text, "displayString", nil)
}

// Error describes the exception, so that a stray one is readable in a Go trace.
func (s SignaledException) Error() string {
	msg := s.Object.ExceptionClass.Name
	if IsStringValue(s.Object.MessageText) {
		msg += ": " + (*StringObject)(s.Object.MessageText.ptr).Content
	}
	return msg
}

// handlerExit unwinds to the on:do: that installed handler.
type handlerExit struct {
	handler *ExceptionHandler
	value   Value // value of the on:do:

	retry       bool
	replacement Value // block for retryUsing:, or Nil

	nonLocal bool // the handler block did ^value, to frame target
	target   int

	goPanic *ExceptionObject // a Go run-time panic, turned into an Error
	goValue Value
}

// signalExit ends a handler block by going back to where its exception was
// signalled: to answer value there, or to signal another exception instead.
type signalExit struct {
	ex      *ExceptionObject
	handler *ExceptionHandler
	value   Value
	instead Value // exception to signal there, or Nil
}

// DescribePanic renders a value recovered from a panic into a human-readable
// string. An unhandled Maggie exception (a SignaledException that propagated
// out of Execute — e.g. through the server's VMWorker) becomes its message
// text, e.g. "Message not understood: foo", instead of the raw NaN-boxed Value
// + pointer that %v would print. Anything else falls back to %v. Used by
// callers that recover panics at a package boundary and cannot reach the
// unexported value formatters.
func (vm *VM) DescribePanic(r any) string {
	if sigEx, ok := r.(SignaledException); ok && sigEx.Object != nil {
		if msg := vm.valueToString(sigEx.Object.MessageText); msg != "" {
			return msg
		}
		if sigEx.Object.ExceptionClass != nil {
			return sigEx.Object.ExceptionClass.Name
		}
		return "unhandled exception"
	}
	return fmt.Sprintf("%v", r)
}

// ---------------------------------------------------------------------------
// Exception class registration
// ---------------------------------------------------------------------------

func (vm *VM) bootstrapExceptionClasses() {
	// Exception is the root of all exceptions
	vm.ExceptionClass = vm.createClass("Exception", vm.ObjectClass)

	// Error is for errors that typically can't be recovered from
	vm.ErrorClass = vm.createClass("Error", vm.ExceptionClass)

	// MessageNotUnderstood - sent when a message is not understood
	vm.MessageNotUnderstoodClass = vm.createClass("MessageNotUnderstood", vm.ErrorClass)

	// ZeroDivide - division by zero
	vm.ZeroDivideClass = vm.createClass("ZeroDivide", vm.ErrorClass)

	// SubscriptOutOfBounds - array index out of bounds
	vm.SubscriptOutOfBoundsClass = vm.createClass("SubscriptOutOfBounds", vm.ErrorClass)

	// PrimitiveError - type mismatch or invalid argument in a primitive
	vm.PrimitiveErrorClass = vm.createClass("PrimitiveError", vm.ErrorClass)

	// TypeError - wrong argument type in a primitive
	vm.TypeErrorClass = vm.createClass("TypeError", vm.PrimitiveErrorClass)

	// StackOverflow - call stack depth exceeded
	vm.StackOverflowClass = vm.createClass("StackOverflow", vm.ErrorClass)

	// RestrictedGlobal - a restricted process (forkRestricted:) touched a
	// hidden global. Signaled (catchable) instead of silently resolving to
	// nil, so sandboxed code fails at the access site rather than as a
	// mysterious nil-DNU far from the cause.
	vm.RestrictedGlobalClass = vm.createClass("RestrictedGlobal", vm.ErrorClass)
	vm.NoReplyClass = vm.createClass("NoReply", vm.ErrorClass)

	// LimitExceeded - a sandbox went over one of its limits; see budget
	vm.LimitExceededClass = vm.createClass("LimitExceeded", vm.ErrorClass)

	// PermissionDenied - the program may not use that; see Permissions
	vm.PermissionDeniedClass = vm.createClass("PermissionDenied", vm.ErrorClass)

	// NotFound - removing (or demanding) an element that is not present,
	// e.g. Set>>remove: of an absent element. A programmer error per the
	// failure doctrine (docs/CONVENTIONS.md §1); callers that expect absence
	// use the tolerant ifAbsent: variants instead.
	vm.NotFoundClass = vm.createClass("NotFound", vm.ErrorClass)

	// KeyNotFound - a keyed lookup/removal of an absent key, e.g.
	// Dictionary>>removeKey:. Subclass of NotFound so `on: NotFound` catches
	// both.
	vm.KeyNotFoundClass = vm.createClass("KeyNotFound", vm.NotFoundClass)

	// WrongArgumentCount - a block was evaluated with too many or too few arguments
	vm.WrongArgumentCountClass = vm.createClass("WrongArgumentCount", vm.ErrorClass)

	// UndefinedVariable - code used a name that nothing defines
	vm.UndefinedVariableClass = vm.createClass("UndefinedVariable", vm.ErrorClass)

	// CompilationError - source code given to the Compiler or a class does not compile
	vm.CompilationErrorClass = vm.createClass("CompilationError", vm.ErrorClass)

	// BlockCannotReturn - ^ in a block whose method has already returned
	vm.BlockCannotReturnClass = vm.createClass("BlockCannotReturn", vm.ErrorClass)

	// IllegalResumeAttempt - resume: sent to an exception that cannot resume
	vm.IllegalResumeAttemptClass = vm.createClass("IllegalResumeAttempt", vm.ErrorClass)

	// SubclassResponsibility - an abstract method was not overridden
	vm.SubclassResponsibilityClass = vm.createClass("SubclassResponsibility", vm.ErrorClass)

	// Warning is for non-fatal conditions
	vm.WarningClass = vm.createClass("Warning", vm.ExceptionClass)

	// Halt - used for debugging breakpoints
	vm.HaltClass = vm.createClass("Halt", vm.ExceptionClass)

	// Notification - informational, typically auto-resumed
	vm.NotificationClass = vm.createClass("Notification", vm.ExceptionClass)

	// Register in globals
	vm.globals["Exception"] = vm.classValue(vm.ExceptionClass)
	vm.globals["Error"] = vm.classValue(vm.ErrorClass)
	vm.globals["MessageNotUnderstood"] = vm.classValue(vm.MessageNotUnderstoodClass)
	vm.globals["ZeroDivide"] = vm.classValue(vm.ZeroDivideClass)
	vm.globals["SubscriptOutOfBounds"] = vm.classValue(vm.SubscriptOutOfBoundsClass)
	vm.globals["PrimitiveError"] = vm.classValue(vm.PrimitiveErrorClass)
	vm.globals["TypeError"] = vm.classValue(vm.TypeErrorClass)
	vm.globals["StackOverflow"] = vm.classValue(vm.StackOverflowClass)
	vm.globals["RestrictedGlobal"] = vm.classValue(vm.RestrictedGlobalClass)
	vm.globals["LimitExceeded"] = vm.classValue(vm.LimitExceededClass)
	vm.globals["PermissionDenied"] = vm.classValue(vm.PermissionDeniedClass)
	vm.globals["NoReply"] = vm.classValue(vm.NoReplyClass)
	vm.globals["NotFound"] = vm.classValue(vm.NotFoundClass)
	vm.globals["KeyNotFound"] = vm.classValue(vm.KeyNotFoundClass)
	vm.globals["WrongArgumentCount"] = vm.classValue(vm.WrongArgumentCountClass)
	vm.globals["UndefinedVariable"] = vm.classValue(vm.UndefinedVariableClass)
	vm.globals["CompilationError"] = vm.classValue(vm.CompilationErrorClass)
	vm.globals["BlockCannotReturn"] = vm.classValue(vm.BlockCannotReturnClass)
	vm.globals["IllegalResumeAttempt"] = vm.classValue(vm.IllegalResumeAttemptClass)
	vm.globals["SubclassResponsibility"] = vm.classValue(vm.SubclassResponsibilityClass)
	vm.globals["Warning"] = vm.classValue(vm.WarningClass)
	vm.globals["Halt"] = vm.classValue(vm.HaltClass)
	vm.globals["Notification"] = vm.classValue(vm.NotificationClass)
}

// ---------------------------------------------------------------------------
// Exception primitives registration
// ---------------------------------------------------------------------------

func (vm *VM) registerExceptionPrimitives() {
	ex := vm.ExceptionClass

	exceptionOf := func(v *VM, recv Value) *ExceptionObject {
		return v.registry.GetExceptionFromValue(recv)
	}

	// Class side
	ex.AddClassMethod0(vm.Selectors, "signal", func(v *VM, recv Value) Value {
		return v.Send(v.Send(recv, "new", nil), "signal", nil)
	})
	ex.AddClassMethod1(vm.Selectors, "signal:", func(v *VM, recv Value, msg Value) Value {
		return v.Send(v.Send(recv, "new", nil), "signal:", []Value{msg})
	})

	// Signalling
	ex.AddMethod0(vm.Selectors, "signal", func(v *VM, recv Value) Value {
		return v.signalExceptionObject(recv, exceptionOf(v, recv))
	})
	ex.AddMethod1(vm.Selectors, "signal:", func(v *VM, recv Value, msg Value) Value {
		exObj := exceptionOf(v, recv)
		exObj.MessageText = v.messageText(msg)
		return v.signalExceptionObject(recv, exObj)
	})
	// defaultAction - what happens when nothing handles the exception. Its
	// value is the value of the signal. Notification and Warning override it.
	ex.AddMethod0(vm.Selectors, "defaultAction", func(v *VM, recv Value) Value {
		panic(SignaledException{Exception: recv, Object: exceptionOf(v, recv)})
	})
	vm.NotificationClass.AddMethod0(vm.Selectors, "defaultAction", func(v *VM, recv Value) Value {
		return Nil
	})
	vm.WarningClass.AddMethod0(vm.Selectors, "defaultAction", func(v *VM, recv Value) Value {
		v.printTo(os.Stderr, v.exceptionSummary(recv, exceptionOf(v, recv))+"\n")
		return Nil
	})
	ex.AddMethod0(vm.Selectors, "isResumable", func(v *VM, recv Value) Value {
		cls := exceptionOf(v, recv).ExceptionClass
		return FromBool(!cls.IsSubclassOf(v.ErrorClass) || cls.IsSubclassOf(v.MessageNotUnderstoodClass))
	})

	// State
	ex.AddMethod0(vm.Selectors, "messageText", func(v *VM, recv Value) Value {
		if text := exceptionOf(v, recv).MessageText; text != Nil {
			return text
		}
		return v.Send(recv, "description", nil)
	})
	ex.AddMethod1(vm.Selectors, "messageText:", func(v *VM, recv Value, msg Value) Value {
		exceptionOf(v, recv).MessageText = v.messageText(msg)
		return recv
	})
	ex.AddMethod0(vm.Selectors, "tag", func(v *VM, recv Value) Value {
		return exceptionOf(v, recv).Tag
	})
	ex.AddMethod1(vm.Selectors, "tag:", func(v *VM, recv Value, tag Value) Value {
		exceptionOf(v, recv).Tag = tag
		return recv
	})
	ex.AddMethod0(vm.Selectors, "description", func(v *VM, recv Value) Value {
		return v.registry.NewStringValue(v.exceptionSummary(recv, exceptionOf(v, recv)))
	})
	ex.AddMethod0(vm.Selectors, "signalerContext", func(v *VM, recv Value) Value {
		exObj := exceptionOf(v, recv)
		if exObj.handler == nil {
			return Nil
		}
		ctx := v.currentInterpreter().createContextForFrame(exObj.signalFrame)
		if ctx == nil {
			return Nil
		}
		return v.registry.RegisterContextValue(ctx)
	})
	ex.AddMethod0(vm.Selectors, "selector", func(v *VM, recv Value) Value {
		exObj := exceptionOf(v, recv)
		if exObj.Message != Nil {
			return v.Send(exObj.Message, "selector", nil)
		}
		if len(exObj.CapturedFrames) == 0 {
			return Nil
		}
		return v.Symbols.SymbolValue(exObj.CapturedFrames[0].Selector)
	})
	mnu := vm.MessageNotUnderstoodClass
	mnu.AddMethod0(vm.Selectors, "receiver", func(v *VM, recv Value) Value {
		return exceptionOf(v, recv).Receiver
	})
	mnu.AddMethod0(vm.Selectors, "message", func(v *VM, recv Value) Value {
		return exceptionOf(v, recv).Message
	})

	// Leaving a handler block. Outside one there is nothing to leave:
	// return: just answers its argument and the others are errors.
	handling := func(v *VM, recv Value, selector string) *ExceptionObject {
		exObj := exceptionOf(v, recv)
		if exObj.handler == nil {
			v.SignalPrimitiveError(selector, "the exception is not being handled")
		}
		return exObj
	}
	returnFn := func(v *VM, recv Value, val Value) Value {
		if exObj := exceptionOf(v, recv); exObj.handler != nil {
			panic(&handlerExit{handler: exObj.handler, value: val, replacement: Nil})
		}
		return val
	}
	ex.AddMethod0(vm.Selectors, "return", func(v *VM, recv Value) Value { return returnFn(v, recv, Nil) })
	ex.AddMethod1(vm.Selectors, "return:", returnFn)
	ex.AddMethod0(vm.Selectors, "retry", func(v *VM, recv Value) Value {
		panic(&handlerExit{handler: handling(v, recv, "retry").handler, retry: true, replacement: Nil})
	})
	ex.AddMethod1(vm.Selectors, "retryUsing:", func(v *VM, recv Value, block Value) Value {
		panic(&handlerExit{handler: handling(v, recv, "retryUsing:").handler, retry: true, replacement: block})
	})
	resumeFn := func(v *VM, recv Value, val Value) Value {
		exObj := exceptionOf(v, recv)
		if exObj.handler == nil || v.Send(recv, "isResumable", nil) != True {
			return v.signalException(v.IllegalResumeAttemptClass, v.registry.NewStringValue(
				exObj.ExceptionClass.Name+" cannot be resumed"))
		}
		panic(&signalExit{ex: exObj, handler: exObj.handler, value: val, instead: Nil})
	}
	ex.AddMethod0(vm.Selectors, "resume", func(v *VM, recv Value) Value { return resumeFn(v, recv, Nil) })
	ex.AddMethod1(vm.Selectors, "resume:", resumeFn)
	// outer - let the next handler out have a go; answers what it resumes with.
	outerFn := func(v *VM, recv Value, selector string) Value {
		exObj := handling(v, recv, selector)
		return v.findAndRunHandler(v.currentInterpreter(), recv, exObj, exObj.handler.Prev)
	}
	ex.AddMethod0(vm.Selectors, "outer", func(v *VM, recv Value) Value { return outerFn(v, recv, "outer") })
	// pass - like outer, but this handler gets no further say.
	ex.AddMethod0(vm.Selectors, "pass", func(v *VM, recv Value) Value {
		val := outerFn(v, recv, "pass")
		exObj := exceptionOf(v, recv)
		panic(&signalExit{ex: exObj, handler: exObj.handler, value: val, instead: Nil})
	})
	ex.AddMethod1(vm.Selectors, "resignalAs:", func(v *VM, recv Value, other Value) Value {
		exObj := handling(v, recv, "resignalAs:")
		if !other.IsException() {
			return v.SignalTypeError("resignalAs:", 1, "Exception", other)
		}
		panic(&signalExit{ex: exObj, handler: exObj.handler, instead: other})
	})

	// Exception>>stackTrace - return the captured stack trace as a string.
	// The trace is captured at signal time (not at the moment this primitive
	// is invoked), so it reflects where the exception was raised.
	ex.AddMethod0(vm.Selectors, "stackTrace", func(v *VM, recv Value) Value {
		exObj := v.registry.GetExceptionFromValue(recv)
		if exObj == nil || len(exObj.CapturedFrames) == 0 {
			return v.registry.NewStringValue("  (no captured stack)")
		}
		return v.registry.NewStringValue(FormatCapturedTrace(exObj.CapturedFrames))
	})

	// Exception>>printStackTrace - convenience: description + newline + trace.
	ex.AddMethod0(vm.Selectors, "printStackTrace", func(v *VM, recv Value) Value {
		desc := v.Send(recv, "description", nil)
		descStr := ""
		if IsStringValue(desc) {
			descStr = v.registry.GetStringContent(desc)
		}
		exObj := v.registry.GetExceptionFromValue(recv)
		trace := "  (no captured stack)"
		if exObj != nil && len(exObj.CapturedFrames) > 0 {
			trace = FormatCapturedTrace(exObj.CapturedFrames)
		}
		return v.registry.NewStringValue(descStr + "\n" + trace)
	})
}

// ---------------------------------------------------------------------------
// Block on:do: primitive
// ---------------------------------------------------------------------------

func (vm *VM) registerExceptionBlockPrimitives() {
	b := vm.BlockClass

	// Block>>on:do: - evaluate block with exception handler
	onDoFn := func(v *VM, recv Value, selector Value, handlerBlock Value) Value {
		return v.evaluateBlockWithHandler(recv, selector, handlerBlock)
	}
	b.AddMethod2(vm.Selectors, "on:do:", onDoFn)
	b.AddMethod2(vm.Selectors, "primOn:do:", onDoFn)

	// Block>>ensure: - evaluate block, then always evaluate ensureBlock (on
	// normal completion, non-local return, AND exception unwind). Registered
	// under primEnsure: too so the lib Block>>ensure: can delegate here instead
	// of reimplementing it in Maggie (a pure-Maggie `result := self value.
	// finallyBlock value` skips the finally block on any abnormal exit).
	ensureFn := func(v *VM, recv Value, ensureBlock Value) Value {
		return v.evaluateBlockWithEnsure(recv, ensureBlock)
	}
	b.AddMethod1(vm.Selectors, "ensure:", ensureFn)
	b.AddMethod1(vm.Selectors, "primEnsure:", ensureFn)

	// Block>>ifCurtailed: - evaluate block, run curtailBlock only if exception occurs
	ifCurtailedFn := func(v *VM, recv Value, curtailBlock Value) Value {
		return v.evaluateBlockIfCurtailed(recv, curtailBlock)
	}
	b.AddMethod1(vm.Selectors, "ifCurtailed:", ifCurtailedFn)
	b.AddMethod1(vm.Selectors, "primIfCurtailed:", ifCurtailedFn)
}

// ---------------------------------------------------------------------------
// VM helper methods for exception handling
// ---------------------------------------------------------------------------

// signalException creates and signals an exception. It returns only if that can
// be resumed. Primitives rely on it: what signals an error does not go on, even
// if a handler puts an exception that can be resumed in its place.
func (vm *VM) signalException(exClass *Class, messageText Value) Value {
	exVal, ex := vm.newException(exClass, messageText)
	v := vm.signalExceptionObject(exVal, ex)
	if vm.Send(exVal, "isResumable", nil) == True {
		return v
	}
	exVal, ex = vm.newException(vm.IllegalResumeAttemptClass, vm.registry.NewStringValue(exClass.Name+" cannot be resumed"))
	vm.signalExceptionObject(exVal, ex)
	panic(SignaledException{Exception: exVal, Object: ex})
}

// signalExceptionObject signals an existing exception; see signalException.
func (vm *VM) signalExceptionObject(exVal Value, ex *ExceptionObject) Value {
	interp := vm.currentInterpreter()
	interp.capture(ex)
	return vm.findAndRunHandler(interp, exVal, ex, interp.exceptionHandlers)
}

// capture remembers where ex is signalled.
func (i *Interpreter) capture(ex *ExceptionObject) {
	if ex.CapturedFrames == nil {
		ex.CapturedFrames = i.CaptureTrace(MaxCapturedTraceDepth)
	}
	ex.signalFrame = i.fp
}

// findAndRunHandler runs the first handler from h outwards that takes ex, or
// the exception's default action if there is none. If the handler puts another
// exception in its place, that is signalled in turn: in a loop, since a handler
// may do so for ever.
func (vm *VM) findAndRunHandler(interp *Interpreter, exVal Value, ex *ExceptionObject, h *ExceptionHandler) Value {
	for h != nil {
		if !vm.handles(h, exVal, ex) {
			h = h.Prev
			continue
		}
		value, instead := vm.runHandler(interp, h, exVal, ex)
		if instead == Nil {
			return value
		}
		exVal, ex, h = instead, vm.registry.GetExceptionFromValue(instead), interp.exceptionHandlers
		interp.capture(ex)
	}
	return vm.Send(exVal, "defaultAction", nil)
}

// handles reports whether h takes ex.
func (vm *VM) handles(h *ExceptionHandler, exVal Value, ex *ExceptionObject) bool {
	if isClassValue(h.Selector) {
		return ex.ExceptionClass.IsSubclassOf((*Class)(h.Selector.ptr))
	}
	return vm.Send(h.Selector, "handles:", []Value{exVal}) == True
}

// runHandler evaluates h's block for ex, on top of the signalling stack and
// with only the handlers outside h in force. It returns if ex is resumed, or if
// another exception is to be signalled instead.
func (vm *VM) runHandler(interp *Interpreter, h *ExceptionHandler, exVal Value, ex *ExceptionObject) (value, instead Value) {
	savedHandlers, savedHandler := interp.exceptionHandlers, ex.handler
	savedFP, savedSP := interp.fp, interp.sp
	interp.exceptionHandlers, ex.handler = h.Prev, h

	exit := &handlerExit{handler: h, replacement: Nil}
	var back *signalExit
	func() {
		defer func() {
			interp.exceptionHandlers, ex.handler = savedHandlers, savedHandler
			r := recover()
			if r == nil {
				return
			}
			if e, ok := r.(*signalExit); ok && e.ex == ex && e.handler == h {
				interp.unwindTo(savedFP, savedSP)
				back = e
				return
			}
			panic(r)
		}()
		interp.withRights(h.limits, func() { exit.value = vm.evaluateBlockCull(h.Block, []Value{exVal}) })
	}()

	switch {
	case back != nil:
		return back.value, back.instead
	case interp.unwinding:
		exit.nonLocal, exit.value, exit.target = true, interp.unwindValue, interp.unwindTarget
		interp.unwinding, interp.unwindValue = false, Nil
	}
	panic(exit)
}

// unwindTo drops every frame above fp and resets the operand stack to sp.
func (i *Interpreter) unwindTo(fp, sp int) {
	for i.fp > fp {
		i.popFrame()
	}
	i.sp = sp
}

// exceptionSummary renders an exception as "Class: text", or just the class
// name when it has no text.
func (vm *VM) exceptionSummary(exVal Value, ex *ExceptionObject) string {
	if text := vm.getStringLike(ex.MessageText); text != "" {
		return ex.ExceptionClass.Name + ": " + text
	}
	return ex.ExceptionClass.Name
}

// withColon answers the selector ready to introduce an error message.
func withColon(selector string) string { return strings.TrimSuffix(selector, ":") + ":" }

// SignalPrimitiveError signals a PrimitiveError with a formatted message.
func (vm *VM) SignalPrimitiveError(selector string, msg string) Value {
	return vm.signalException(vm.PrimitiveErrorClass,
		vm.registry.NewStringValue(withColon(selector)+" "+msg))
}

// SignalSubscriptOutOfBounds signals a SubscriptOutOfBounds error.
func (vm *VM) SignalSubscriptOutOfBounds(selector string, index int64, size int) Value {
	return vm.signalException(vm.SubscriptOutOfBoundsClass,
		vm.registry.NewStringValue(fmt.Sprintf("%s index %d is out of bounds for size %d", withColon(selector), index, size)))
}

// SignalNotFound signals a NotFound error: selector was asked to remove an
// element that is not present.
func (vm *VM) SignalNotFound(selector string, elem Value) Value {
	return vm.signalException(vm.NotFoundClass,
		vm.registry.NewStringValue(fmt.Sprintf("%s %s not found", withColon(selector), vm.describeForError(elem))))
}

// SignalKeyNotFound signals a KeyNotFound error: selector was asked to act on
// a key that is not present.
func (vm *VM) SignalKeyNotFound(selector string, key Value) Value {
	return vm.signalException(vm.KeyNotFoundClass,
		vm.registry.NewStringValue(fmt.Sprintf("%s key %s not found", withColon(selector), vm.describeForError(key))))
}

// SignalZeroDivide signals a ZeroDivide error.
func (vm *VM) SignalZeroDivide() Value {
	return vm.signalException(vm.ZeroDivideClass,
		vm.registry.NewStringValue("division by zero"))
}

// SignalTypeError signals a TypeError with a message describing expected vs actual type.
func (vm *VM) SignalTypeError(selector string, argPos int, expected string, actual Value) Value {
	typeName := vm.valueTypeName(actual)
	msg := fmt.Sprintf("%s argument %d must be %s, got %s", withColon(selector), argPos, expected, typeName)
	return vm.signalException(vm.TypeErrorClass, vm.registry.NewStringValue(msg))
}

// describeForError renders a value for an error message without sending any
// messages (a user printString could itself signal mid-signal): literals are
// shown as literals, everything else as its type name.
func (vm *VM) describeForError(v Value) string {
	switch {
	case v.IsSmallInt():
		return fmt.Sprintf("%d", v.SmallInt())
	case v.IsSymbol():
		return "#" + vm.Symbols.Name(v.SymbolID())
	case IsStringValue(v):
		return fmt.Sprintf("%q", vm.registry.GetStringContent(v))
	case v == Nil:
		return "nil"
	case v == True:
		return "true"
	case v == False:
		return "false"
	}
	if isClassValue(v) {
		return (*Class)(v.ptr).Name + " class"
	}
	return withArticle(vm.valueTypeName(v))
}

// withArticle answers "a Foo" or "an Object".
func withArticle(name string) string {
	if name != "" && strings.ContainsRune("AEIOU", rune(name[0])) {
		return "an " + name
	}
	return "a " + name
}

// valueTypeName returns a human-readable type name for a Value.
func (vm *VM) valueTypeName(v Value) string {
	if v == Nil {
		return "nil"
	}
	if v == True || v == False {
		return "Boolean"
	}
	return vm.ClassFor(v).Name
}

// CaptureTrace snapshots the current call stack into a slice of TraceFrames.
// Cost is one allocation plus min(fp+1, maxDepth) field copies — no operand
// stack values are copied, no source lookups are performed (those are lazy).
//
// Frames are returned innermost-first (frame 0 = signal site).
func (i *Interpreter) CaptureTrace(maxDepth int) []TraceFrame {
	if i == nil || i.fp < 0 {
		return nil
	}
	if maxDepth <= 0 {
		maxDepth = MaxCapturedTraceDepth
	}
	depth := i.fp + 1
	if depth > maxDepth {
		depth = maxDepth
	}
	out := make([]TraceFrame, 0, depth)
	for j := i.fp; j >= 0 && len(out) < depth; j-- {
		out = append(out, i.traceFrame(j))
	}
	return out
}

// traceFrame describes one frame.
func (i *Interpreter) traceFrame(j int) TraceFrame {
	frame := &i.frames[j]
	tf := TraceFrame{IP: frame.IP}
	if frame.Block != nil {
		tf.Block = frame.Block
		tf.Selector = "<block>"
		// If the block has a home method, use its class name for context.
		if frame.HomeMethod != nil && frame.HomeMethod.Class() != nil {
			tf.ClassName = frame.HomeMethod.Class().Name
		}
	} else if frame.Method != nil {
		tf.Method = frame.Method
		tf.Selector = frame.Method.Name()
		if frame.Method.Class() != nil {
			tf.ClassName = frame.Method.Class().Name
		}
	}
	return tf
}

// FormatCapturedTrace renders captured frames, one on a line, with the method
// and the place in its source. What repeats, as in a recursion that does not
// end, is shown once.
func FormatCapturedTrace(frames []TraceFrame) string {
	if len(frames) == 0 {
		return "  (no captured stack)"
	}
	lines := make([]string, len(frames))
	for i, f := range frames {
		lines[i] = f.String()
	}
	var b strings.Builder
	for i := 0; i < len(lines); {
		size, times := repetition(lines[i:])
		for j := range size {
			fmt.Fprintf(&b, "  [%d] %s\n", i+j, lines[i+j])
		}
		if times > 1 {
			fmt.Fprintf(&b, "  ... and the same %d more times\n", times-1)
		}
		i += size * times
	}
	return b.String()
}

// repetition reports how many lines at the start repeat, and how often.
func repetition(lines []string) (size, times int) {
	for size := 1; size <= 8; size++ {
		same := size
		for same < len(lines) && lines[same] == lines[same-size] {
			same++
		}
		if same >= 4*size {
			return size, same / size
		}
	}
	return 1, 1
}

func (f TraceFrame) String() string {
	var name string
	var loc *SourceLoc
	switch {
	case f.Block != nil:
		name, loc = "<block>", f.Block.SourceLocation(f.IP)
		if f.ClassName != "" {
			name += " in " + f.ClassName
		}
	case f.Method != nil:
		name, loc = f.Selector, f.Method.SourceLocation(f.IP) // statements outside a method have no class
		if f.ClassName != "" {
			name = f.ClassName + ">>" + name
		}
	default:
		return cmp.Or(f.ClassName, "<unknown>") + ">>" + cmp.Or(f.Selector, "<unknown>")
	}
	if loc == nil {
		return fmt.Sprintf("%s at IP %d", name, f.IP)
	}
	return fmt.Sprintf("%s at line %d, column %d", name, loc.Line, loc.Column)
}

// evaluateBlockWithHandler implements on:do:.
func (vm *VM) evaluateBlockWithHandler(block, selector, handlerBlock Value) Value {
	if !isClassValue(selector) && !vm.respondsTo(selector, "handles:") {
		return vm.SignalTypeError("on:do:", 1, "an exception class or set", selector)
	}
	interp := vm.currentInterpreter()
	h := &ExceptionHandler{Selector: selector, Block: handlerBlock, FrameIndex: interp.fp, Prev: interp.exceptionHandlers, limits: interp.rights()}
	body := func() Value { return vm.valueOf(block, nil) }
	for {
		result, exit := vm.evaluateProtected(interp, h, body)
		switch {
		case exit == nil:
			return result
		case exit.goPanic != nil:
			// Signal it from here, with the handler in force again.
			body = func() Value { return vm.signalExceptionObject(exit.goValue, exit.goPanic) }
		case exit.retry && exit.replacement != Nil:
			return vm.valueOf(exit.replacement, nil)
		case exit.retry:
			body = func() Value { return vm.valueOf(block, nil) }
		case exit.nonLocal:
			interp.unwinding, interp.unwindValue, interp.unwindTarget = true, exit.value, exit.target
			return Nil
		default:
			return exit.value
		}
	}
}

// evaluateProtected runs body with h in force. exit is nil if body finished,
// or says how h's handler block ended.
func (vm *VM) evaluateProtected(interp *Interpreter, h *ExceptionHandler, body func() Value) (result Value, exit *handlerExit) {
	savedSP := interp.sp
	interp.exceptionHandlers = h
	defer func() {
		interp.exceptionHandlers = h.Prev
		r := recover()
		switch e := r.(type) {
		case nil:
			return
		case *handlerExit:
			if e.handler != h {
				panic(r)
			}
			exit = e
		default:
			if isUnwinding(r) {
				panic(r)
			}
			// A Go run-time panic: make it an Error, so that on: Error do:
			// catches it like any other failure.
			exVal, ex := vm.newException(vm.ErrorClass, vm.registry.NewStringValue(fmt.Sprint(r)))
			if !vm.handles(h, exVal, ex) {
				panic(r)
			}
			ex.CapturedFrames = interp.CaptureTrace(MaxCapturedTraceDepth)
			exit = &handlerExit{goPanic: ex, goValue: exVal}
		}
		interp.unwindTo(h.FrameIndex, savedSP)
		interp.unwinding = false
	}()
	return body(), nil
}

// isUnwinding reports whether a recovered panic is the VM unwinding on purpose,
// rather than a Go run-time error. Code that recovers part way must pass it on.
func isUnwinding(r any) bool {
	switch r.(type) {
	case *handlerExit, *signalExit, SignaledException, processKilled:
		return true
	}
	return false
}

// evaluateBlockWithEnsure implements ensure:. cleanup runs exactly once,
// however block is left.
func (vm *VM) evaluateBlockWithEnsure(block, cleanup Value) Value {
	return vm.evaluateBlockThen(block, cleanup, false)
}

// evaluateBlockIfCurtailed implements ifCurtailed:. cleanup runs only if block
// does not finish.
func (vm *VM) evaluateBlockIfCurtailed(block, cleanup Value) Value {
	return vm.evaluateBlockThen(block, cleanup, true)
}

func (vm *VM) evaluateBlockThen(block, cleanup Value, onlyIfCurtailed bool) Value {
	interp := vm.currentInterpreter()
	savedFP, savedSP, savedHandlers := interp.fp, interp.sp, interp.exceptionHandlers

	var result Value
	var panicked any
	func() {
		defer func() { panicked = recover() }()
		result = vm.valueOf(block, nil)
	}()

	if panicked != nil {
		interp.unwindTo(savedFP, savedSP)
		interp.exceptionHandlers = savedHandlers
		interp.unwinding = false
		vm.valueOf(cleanup, nil)
		if interp.unwinding {
			return Nil // cleanup did a ^ of its own, which wins
		}
		panic(panicked)
	}
	if interp.unwinding {
		value, target := interp.unwindValue, interp.unwindTarget
		interp.unwinding = false
		vm.valueOf(cleanup, nil)
		if !interp.unwinding {
			interp.unwinding, interp.unwindValue, interp.unwindTarget = true, value, target
		}
		return Nil
	}
	if !onlyIfCurtailed {
		vm.valueOf(cleanup, nil)
	}
	return result
}

// classFromValue extracts a Class from a value (for class-side methods).
func (vm *VM) classFromValue(v Value) *Class {
	// Check for first-class class values first
	if isClassValue(v) {
		return vm.registry.GetClassFromValue(v)
	}
	// If it's a symbol, look up the class by name (backward compatibility)
	if v.IsSymbol() {
		name := vm.Symbols.Name(v.SymbolID())
		return vm.Classes.Lookup(name)
	}
	// Otherwise, get the class of the value
	return vm.ClassFor(v)
}

func isExceptionValue(v Value) bool { return v.ptr != nil && v.hi == kindException }
