package vm

// ---------------------------------------------------------------------------
// Result: Functional error handling pattern
// Result is the abstract base. Success wraps a value, Failure wraps an error.
// ---------------------------------------------------------------------------

// ResultType identifies whether a Result is Success or Failure.
type ResultType int

const (
	ResultSuccess ResultType = iota
	ResultFailure
)

// ResultObject wraps either a success value or failure reason.
type ResultObject struct {
	heapHeader

	vtable     *VTable
	resultType ResultType
	value      Value // The success value or failure reason
}

// Type returns the result type (ResultSuccess or ResultFailure).
func (r *ResultObject) Type() ResultType { return r.resultType }

// WrappedValue returns the success value or failure reason.
func (r *ResultObject) WrappedValue() Value { return r.value }

func createResult(rtype ResultType, val Value) *ResultObject {
	return &ResultObject{
		resultType: rtype,
		value:      val,
	}
}

func isResultValue(v Value) bool {
	return v.ptr != nil && v.hi == kindResult
}

// ---------------------------------------------------------------------------
// Result primitives registration
// ---------------------------------------------------------------------------

func (vm *VM) registerResultPrimitives() {
	// Success class
	s := vm.SuccessClass

	// Success class>>with: value - create a Success wrapping value (class method)
	s.AddClassMethod1(vm.Selectors, "with:", func(v *VM, recv Value, val Value) Value {
		r := createResult(ResultSuccess, val)
		return v.registry.RegisterResultValue(r)
	})

	// Which of the two it is does not depend on the object, so subclasses inherit it.
	answer := func(c *Class, selector string, value Value) {
		c.AddMethod0(vm.Selectors, selector, func(*VM, Value) Value { return value })
	}
	answer(vm.SuccessClass, "isSuccess", True)
	answer(vm.SuccessClass, "isFailure", False)
	answer(vm.FailureClass, "isSuccess", False)
	answer(vm.FailureClass, "isFailure", True)

	s.AddMethod0(vm.Selectors, "error", func(v *VM, _ Value) Value {
		return v.signalException(v.ErrorClass, v.registry.NewStringValue("a Success has no error"))
	})

	// Success>>value - the wrapped value
	s.AddMethod0(vm.Selectors, "value", func(v *VM, recv Value) Value {
		r := v.registry.GetResultFromValue(recv)
		if r == nil || r.resultType != ResultSuccess {
			return Nil
		}
		return r.value
	})

	// Success>>ifSuccess: block - evaluate block with value
	s.AddMethod1(vm.Selectors, "ifSuccess:", func(v *VM, recv Value, block Value) Value {
		r := v.registry.GetResultFromValue(recv)
		if r == nil || r.resultType != ResultSuccess {
			return Nil
		}
		return v.evaluateBlock(block, []Value{r.value})
	})

	// Success>>ifFailure: block - don't evaluate (we're Success)
	s.AddMethod1(vm.Selectors, "ifFailure:", func(_ *VM, recv Value, block Value) Value {
		return recv
	})

	// Success>>onSuccess:onFailure: - evaluate success block
	s.AddMethod2(vm.Selectors, "onSuccess:onFailure:", func(v *VM, recv Value, successBlock, failureBlock Value) Value {
		r := v.registry.GetResultFromValue(recv)
		if r == nil || r.resultType != ResultSuccess {
			return Nil
		}
		return v.evaluateBlock(successBlock, []Value{r.value})
	})

	// Success>>then: block - chain operations, evaluate block with value, return new Result
	s.AddMethod1(vm.Selectors, "then:", func(v *VM, recv Value, block Value) Value {
		r := v.registry.GetResultFromValue(recv)
		if r == nil || r.resultType != ResultSuccess {
			return recv
		}
		result := v.evaluateBlock(block, []Value{r.value})
		// If block returns a Result, return it; otherwise wrap in Success
		if isResultValue(result) {
			return result
		}
		newR := createResult(ResultSuccess, result)
		return v.registry.RegisterResultValue(newR)
	})

	// Success>>map: block - transform value, return new Success
	s.AddMethod1(vm.Selectors, "map:", func(v *VM, recv Value, block Value) Value {
		r := v.registry.GetResultFromValue(recv)
		if r == nil || r.resultType != ResultSuccess {
			return recv
		}
		newVal := v.evaluateBlock(block, []Value{r.value})
		newR := createResult(ResultSuccess, newVal)
		return v.registry.RegisterResultValue(newR)
	})

	// Failure class
	f := vm.FailureClass

	// Failure class>>with: reason - create a Failure wrapping reason (class method)
	failureWithFn := func(v *VM, recv Value, reason Value) Value {
		r := createResult(ResultFailure, reason)
		return v.registry.RegisterResultValue(r)
	}
	f.AddClassMethod1(vm.Selectors, "with:", failureWithFn)

	// Failure>>value - there is none: signal the reason
	f.AddMethod0(vm.Selectors, "value", func(v *VM, recv Value) Value {
		reason := Nil
		if r := v.registry.GetResultFromValue(recv); r != nil {
			reason = r.value
		}
		if text := v.getStringLike(reason); text != "" {
			return v.signalException(v.ErrorClass, v.registry.NewStringValue(text))
		}
		return v.signalException(v.ErrorClass, v.Send(reason, "displayString", nil))
	})

	// Failure>>error - the wrapped reason
	f.AddMethod0(vm.Selectors, "error", func(v *VM, recv Value) Value {
		r := v.registry.GetResultFromValue(recv)
		if r == nil || r.resultType != ResultFailure {
			return Nil
		}
		return r.value
	})

	// Failure>>ifSuccess: block - don't evaluate (we're Failure)
	f.AddMethod1(vm.Selectors, "ifSuccess:", func(_ *VM, recv Value, block Value) Value {
		return recv
	})

	// Failure>>ifFailure: block - evaluate block with error
	f.AddMethod1(vm.Selectors, "ifFailure:", func(v *VM, recv Value, block Value) Value {
		r := v.registry.GetResultFromValue(recv)
		if r == nil || r.resultType != ResultFailure {
			return recv
		}
		return v.evaluateBlock(block, []Value{r.value})
	})

	// Failure>>onSuccess:onFailure: - evaluate failure block
	f.AddMethod2(vm.Selectors, "onSuccess:onFailure:", func(v *VM, recv Value, successBlock, failureBlock Value) Value {
		r := v.registry.GetResultFromValue(recv)
		if r == nil || r.resultType != ResultFailure {
			return Nil
		}
		return v.evaluateBlock(failureBlock, []Value{r.value})
	})

	// Failure>>then: block - don't evaluate (propagate failure)
	f.AddMethod1(vm.Selectors, "then:", func(_ *VM, recv Value, block Value) Value {
		return recv
	})

	// Failure>>map: block - don't evaluate (propagate failure)
	f.AddMethod1(vm.Selectors, "map:", func(_ *VM, recv Value, block Value) Value {
		return recv
	})
}

// NewSuccessResult creates a Success result wrapping the given value.
// Exported for use by generated Go glue code (gowrap).
func (vm *VM) NewSuccessResult(val Value) Value {
	return vm.newSuccessResult(val)
}

// NewFailureResult creates a Failure result with the given reason string.
// Exported for use by generated Go glue code (gowrap).
func (vm *VM) NewFailureResult(reason string) Value {
	return vm.newFailureResult(reason)
}
