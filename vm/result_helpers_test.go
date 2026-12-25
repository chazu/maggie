package vm

import "testing"

// successValue answers the value of a Success, and fails the test for anything else.
func successValue(t *testing.T, vm *VM, result Value) Value {
	t.Helper()
	r := vm.registry.GetResultFromValue(result)
	if r == nil {
		t.Fatalf("%s is not a Result", vm.valueToString(result))
	}
	if r.resultType == ResultFailure {
		t.Fatalf("Failure: %s", vm.valueToString(r.value))
	}
	return r.value
}

// failureText answers the error of a Failure, and fails the test for anything else.
func failureText(t *testing.T, vm *VM, result Value) string {
	t.Helper()
	r := vm.registry.GetResultFromValue(result)
	if r == nil || r.resultType != ResultFailure {
		t.Fatalf("%s is not a Failure", vm.valueToString(result))
	}
	return vm.valueToString(r.value)
}

// signalled answers the name of the class of the exception that fn signals, or "".
func signalled(fn func()) (class string) {
	defer func() {
		switch r := recover().(type) {
		case nil:
		case SignaledException:
			class = r.Object.ExceptionClass.Name
		default:
			panic(r)
		}
	}()
	fn()
	return ""
}
