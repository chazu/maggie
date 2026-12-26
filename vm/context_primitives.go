package vm

// registerContextPrimitives registers primitive methods for the Context class.
// Context represents an execution context (activation record) and provides
// access to method/block, receiver, arguments, temporaries, and sender chain.
//
// Restricted code gets no values out of a Context: the variables of the methods
// that it calls are none of its business, as little as those of its callers.
func (vm *VM) registerContextPrimitives() {
	c := vm.ContextClass

	// sender - returns the Context that called this one, or nil
	c.AddMethod0(vm.Selectors, "sender", func(v *VM, recv Value) Value {
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil || ctx.Sender == nil {
			return Nil
		}
		return makeContextValue(ctx.Sender)
	})

	// receiver - returns self in this context
	c.AddMethod0(vm.Selectors, "receiver", func(v *VM, recv Value) Value {
		v.refuseRestricted("Context receiver")
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil {
			return Nil
		}
		return ctx.Receiver
	})

	// method - returns the CompiledMethod for this context (nil for blocks)
	c.AddMethod0(vm.Selectors, "method", func(v *VM, recv Value) Value {
		_ = v.registry.GetContextFromValue(recv)
		// Methods are not first-class values in Maggie, so a context's method
		// has no Value representation — this answers nil by design (not a stub).
		return Nil
	})

	// selector - returns the selector (method name) as a Symbol
	c.AddMethod0(vm.Selectors, "selector", func(v *VM, recv Value) Value {
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil {
			return Nil
		}
		if ctx.Method != nil {
			// Return method name as symbol
			return v.Symbols.SymbolValue(ctx.Method.Name())
		}
		// Blocks don't have selectors
		return Nil
	})

	// isBlockContext - returns true if this is a block context
	c.AddMethod0(vm.Selectors, "isBlockContext", func(v *VM, recv Value) Value {
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil {
			return False
		}
		return FromBool(ctx.IsBlockContext())
	})

	// arguments - returns an Array of arguments
	c.AddMethod0(vm.Selectors, "arguments", func(v *VM, recv Value) Value {
		v.refuseRestricted("Context arguments")
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil || ctx.Args == nil {
			return v.NewArray(0)
		}
		return v.NewArrayWithElements(ctx.Args)
	})

	// tempAt: - returns the temporary at the given 1-based index (arguments
	// come first). A non-Integer or out-of-range index signals, like at:.
	c.AddMethod1(vm.Selectors, "tempAt:", func(v *VM, recv Value, idx Value) Value {
		v.refuseRestricted("Context tempAt:")
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil {
			return Nil
		}
		i, ok := v.contextTempIndex("tempAt:", ctx, idx)
		if !ok {
			return Nil
		}
		return ctx.Temps[i]
	})

	// tempAt:put: - stores a value in the temporary at the given 1-based index
	// Note: This modifies the captured snapshot, not the live execution
	c.AddMethod2(vm.Selectors, "tempAt:put:", func(v *VM, recv Value, idx Value, val Value) Value {
		v.refuseRestricted("Context tempAt:put:")
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil {
			return Nil
		}
		i, ok := v.contextTempIndex("tempAt:put:", ctx, idx)
		if !ok {
			return Nil
		}
		ctx.Temps[i] = val
		return val
	})

	// numTemps - returns the number of temporaries
	c.AddMethod0(vm.Selectors, "numTemps", func(v *VM, recv Value) Value {
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil {
			return FromSmallInt(0)
		}
		return FromSmallInt(int64(len(ctx.Temps)))
	})

	// numArgs - returns the number of arguments
	c.AddMethod0(vm.Selectors, "numArgs", func(v *VM, recv Value) Value {
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil {
			return FromSmallInt(0)
		}
		return FromSmallInt(int64(len(ctx.Args)))
	})

	// pc (program counter) - returns the instruction pointer at capture time
	c.AddMethod0(vm.Selectors, "pc", func(v *VM, recv Value) Value {
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil {
			return FromSmallInt(0)
		}
		return FromSmallInt(int64(ctx.IP))
	})

	// home - for block contexts, returns the home method context
	c.AddMethod0(vm.Selectors, "home", func(v *VM, recv Value) Value {
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil || ctx.Home == nil {
			return Nil
		}
		return makeContextValue(ctx.Home)
	})

	// printString - return a string representation
	c.AddMethod0(vm.Selectors, "printString", func(v *VM, recv Value) Value {
		ctx := v.registry.GetContextFromValue(recv)
		if ctx == nil {
			return v.registry.NewStringValue("a Context (invalid)")
		}
		if ctx.IsBlockContext() {
			return v.registry.NewStringValue("a BlockContext")
		}
		if ctx.Method != nil {
			className := "UnknownClass"
			if ctx.Method.Class() != nil {
				className = ctx.Method.Class().Name
			}
			return v.registry.NewStringValue("a MethodContext(" + className + ">>" + ctx.Method.Name() + ")")
		}
		return v.registry.NewStringValue("a Context")
	})
}

// contextTempIndex converts a 1-based temp index to a slice index, signalling
// TypeError / SubscriptOutOfBounds for a bad index (ok is false only if the
// signal returns, which it does not in a running interpreter).
func (vm *VM) contextTempIndex(selector string, ctx *ContextValue, idx Value) (int, bool) {
	if !idx.IsSmallInt() {
		vm.SignalTypeError(selector, 1, "an Integer", idx)
		return 0, false
	}
	n := idx.SmallInt()
	if n < 1 || n > int64(len(ctx.Temps)) {
		vm.SignalSubscriptOutOfBounds(selector, n, len(ctx.Temps))
		return 0, false
	}
	return int(n - 1), true
}
