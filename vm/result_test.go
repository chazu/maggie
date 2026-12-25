package vm

import (
	"testing"
)

func TestSuccessWithValue(t *testing.T) {
	vm := NewVM()

	// Create Success with a value
	success := vm.Send(vm.classValue(vm.SuccessClass), "with:", []Value{FromSmallInt(42)})
	if success == Nil {
		t.Fatal("Success with: returned nil")
	}

	if !isResultValue(success) {
		t.Error("Expected result value")
	}

	// Check isSuccess
	isSuccess := vm.Send(success, "isSuccess", nil)
	if isSuccess != True {
		t.Error("Success isSuccess should be true")
	}

	// Check isFailure
	isFailure := vm.Send(success, "isFailure", nil)
	if isFailure != False {
		t.Error("Success isFailure should be false")
	}

	// Get the value
	val := vm.Send(success, "value", nil)
	if !val.IsSmallInt() || val.SmallInt() != 42 {
		t.Errorf("Success value = %v, want 42", val)
	}

	if c := signalled(func() { vm.Send(success, "error", nil) }); c != "Error" {
		t.Errorf("Success error signalled %q, want Error", c)
	}
}

func TestFailureWithReason(t *testing.T) {
	vm := NewVM()

	// Create Failure with a reason (use a symbol for the error)
	reason := vm.Symbols.SymbolValue("not found")
	failure := vm.Send(vm.classValue(vm.FailureClass), "with:", []Value{reason})
	if failure == Nil {
		t.Fatal("Failure with: returned nil")
	}

	// Check isSuccess
	isSuccess := vm.Send(failure, "isSuccess", nil)
	if isSuccess != False {
		t.Error("Failure isSuccess should be false")
	}

	// Check isFailure
	isFailure := vm.Send(failure, "isFailure", nil)
	if isFailure != True {
		t.Error("Failure isFailure should be true")
	}

	if c := signalled(func() { vm.Send(failure, "value", nil) }); c != "Error" {
		t.Errorf("Failure value signalled %q, want Error", c)
	}

	// Get the error
	err := vm.Send(failure, "error", nil)
	if err != reason {
		t.Errorf("Failure error = %v, want %v", err, reason)
	}
}

func TestFailureIfFailure(t *testing.T) {
	vm := NewVM()

	failure := vm.Send(vm.classValue(vm.FailureClass), "with:", []Value{FromSmallInt(-1)})

	// Failure should not evaluate ifSuccess: block
	result := vm.Send(failure, "ifSuccess:", []Value{Nil})
	// ifSuccess: on Failure returns self (the failure)
	if result != failure {
		t.Error("Failure ifSuccess: should return self")
	}
}

func TestFailureMap(t *testing.T) {
	vm := NewVM()

	failure := vm.Send(vm.classValue(vm.FailureClass), "with:", []Value{FromSmallInt(-1)})

	// Failure map: should return self (propagate failure)
	result := vm.Send(failure, "map:", []Value{Nil})
	if result != failure {
		t.Error("Failure map: should return self")
	}
}

func TestFailureThen(t *testing.T) {
	vm := NewVM()

	failure := vm.Send(vm.classValue(vm.FailureClass), "with:", []Value{FromSmallInt(-1)})

	// Failure then: should return self (propagate failure)
	result := vm.Send(failure, "then:", []Value{Nil})
	if result != failure {
		t.Error("Failure then: should return self")
	}
}
