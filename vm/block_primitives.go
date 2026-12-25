package vm

import (
	"fmt"
	"slices"
	"strings"
)

// Block primitives for the Maggie VM

// ---------------------------------------------------------------------------
// Block Primitives
// ---------------------------------------------------------------------------

func (vm *VM) registerBlockPrimitives() {
	c := vm.BlockClass

	c.AddMethod0(vm.Selectors, "fork", func(v *VM, recv Value) Value {
		return v.fork(recv.blockPtr(), v.inheritedRestriction(), nil, nil)
	})

	// Primitive evaluation methods (called by Block.mag's value, value:, etc.)
	c.AddMethod0(vm.Selectors, "primValue", func(v *VM, recv Value) Value {
		return v.evaluateBlock(recv, nil)
	})

	c.AddMethod1(vm.Selectors, "primValue:", func(v *VM, recv Value, arg Value) Value {
		return v.evaluateBlock(recv, []Value{arg})
	})

	c.AddMethod2(vm.Selectors, "primValue:value:", func(v *VM, recv Value, arg1, arg2 Value) Value {
		return v.evaluateBlock(recv, []Value{arg1, arg2})
	})

	c.AddMethod3(vm.Selectors, "primValue:value:value:", func(v *VM, recv Value, arg1, arg2, arg3 Value) Value {
		return v.evaluateBlock(recv, []Value{arg1, arg2, arg3})
	})

	// Direct evaluation methods (for Go code calling blocks directly)
	c.AddMethod0(vm.Selectors, "value", func(v *VM, recv Value) Value {
		return v.evaluateBlock(recv, nil)
	})

	c.AddMethod1(vm.Selectors, "value:", func(v *VM, recv Value, arg Value) Value {
		return v.evaluateBlock(recv, []Value{arg})
	})

	c.AddMethod2(vm.Selectors, "value:value:", func(v *VM, recv Value, arg1, arg2 Value) Value {
		return v.evaluateBlock(recv, []Value{arg1, arg2})
	})

	c.AddMethod3(vm.Selectors, "value:value:value:", func(v *VM, recv Value, arg1, arg2, arg3 Value) Value {
		return v.evaluateBlock(recv, []Value{arg1, arg2, arg3})
	})

	c.AddMethod4(vm.Selectors, "value:value:value:value:", func(v *VM, recv Value, arg1, arg2, arg3, arg4 Value) Value {
		return v.evaluateBlock(recv, []Value{arg1, arg2, arg3, arg4})
	})

	c.AddMethod1(vm.Selectors, "valueWithArguments:", func(v *VM, recv Value, args Value) Value {
		elems, ok := v.elementsOf(args)
		if !ok {
			return v.SignalTypeError("valueWithArguments:", 1, "Array", args)
		}
		return v.evaluateBlock(recv, elems)
	})
	c.AddMethod0(vm.Selectors, "numArgs", func(v *VM, recv Value) Value {
		return FromSmallInt(int64(recv.blockPtr().Block.Arity))
	})
	// cull: and cull:cull: pass a block only as many arguments as it takes.
	c.AddMethod1(vm.Selectors, "cull:", func(v *VM, recv Value, arg Value) Value {
		return v.evaluateBlockCull(recv, []Value{arg})
	})
	c.AddMethod2(vm.Selectors, "cull:cull:", func(v *VM, recv Value, arg1, arg2 Value) Value {
		return v.evaluateBlockCull(recv, []Value{arg1, arg2})
	})

	// Loops. The compiler expands loops over literal blocks; these serve the rest.
	loop := func(until Value) func(v *VM, cond, body Value) Value {
		return func(v *VM, cond, body Value) Value {
			interp := v.currentInterpreter()
			for {
				c := v.evaluateBlock(cond, nil)
				if interp.unwinding || c == until {
					return Nil
				}
				if c != True && c != False {
					interp.signalMustBeBoolean(c)
				}
				if body != Nil {
					v.evaluateBlock(body, nil)
				}
			}
		}
	}
	c.AddMethod0(vm.Selectors, "whileTrue", func(v *VM, recv Value) Value { return loop(False)(v, recv, Nil) })
	c.AddMethod0(vm.Selectors, "whileFalse", func(v *VM, recv Value) Value { return loop(True)(v, recv, Nil) })
	c.AddMethod1(vm.Selectors, "whileTrue:", loop(False))
	c.AddMethod1(vm.Selectors, "whileFalse:", loop(True))
}

// ---------------------------------------------------------------------------
// Block evaluation helper
// ---------------------------------------------------------------------------

// evaluateBlock evaluates a block from Go. Primitives that take a block should
// use this (or valueOf, if any object that answers value will do).
//
// If the block does a ^, evaluateBlock answers nil with interp.unwinding set.
// The primitive need not notice: until the method returned from is reached,
// further calls do nothing, so a loop over a collection just runs out. Loops
// that end only on a block's say-so must check interp.unwinding.
func (vm *VM) evaluateBlock(block Value, args []Value) Value {
	interp := vm.currentInterpreter()
	if interp.unwinding {
		return Nil
	}
	bv := block.blockPtr()
	if bv == nil {
		return vm.valueOf(block, args)
	}
	if len(args) != bv.Block.Arity {
		return vm.signalWrongArgumentCount(bv.Block.Arity, len(args))
	}
	return interp.ExecuteBlock(bv, args)
}

// evaluateBlockCull is evaluateBlock, but a block that takes fewer arguments
// than it is offered gets only those it takes, as in on: Error do: ['oops'].
func (vm *VM) evaluateBlockCull(block Value, args []Value) Value {
	if bv := block.blockPtr(); bv != nil && len(args) > bv.Block.Arity {
		args = args[:bv.Block.Arity]
	}
	return vm.evaluateBlock(block, args)
}

func (vm *VM) signalWrongArgumentCount(want, got int) Value {
	plural := "s"
	if want == 1 {
		plural = ""
	}
	return vm.signalException(vm.WrongArgumentCountClass, vm.registry.NewStringValue(
		fmt.Sprintf("this block expects %d argument%s, but was called with %d", want, plural, got)))
}

// valueOf evaluates anything that understands value, value:, and so on.
func (vm *VM) valueOf(valuable Value, args []Value) Value {
	if valuable.IsBlock() {
		return vm.evaluateBlock(valuable, args)
	}
	selector := "value"
	if len(args) > 0 {
		selector = strings.Repeat("value:", len(args))
	}
	// The clone keeps args from escaping, so that callers need not allocate it.
	return vm.Send(valuable, selector, slices.Clone(args))
}
