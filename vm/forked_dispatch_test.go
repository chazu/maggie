package vm

import (
	"sync"
	"testing"
)

// TestForkedConcurrentDispatch dispatches the same method from many goroutines
// at once, for the race detector.
func TestForkedConcurrentDispatch(t *testing.T) {
	vm := NewVM()

	// A class with two methods:
	//   id     — return self.
	//   callIt — pushes self and sends id to it.
	cls := vm.createClass("BenchTarget", vm.ObjectClass)

	idSel := vm.Selectors.Intern("id")
	idMethod := &CompiledMethod{
		name:     "id",
		Bytecode: []byte{byte(OpReturnSelf)},
	}
	idMethod.SetSelector(idSel)
	idMethod.SetClass(cls)
	cls.VTable.AddMethod(idSel, idMethod)

	callerSel := vm.Selectors.Intern("callIt")
	caller := &CompiledMethod{
		name:     "callIt",
		Arity:    0,
		NumTemps: 0,
		Bytecode: []byte{
			byte(OpPushSelf),
			byte(OpSend), byte(idSel), byte(idSel >> 8), 0,
			byte(OpReturnTop),
		},
	}
	caller.SetSelector(callerSel)
	caller.SetClass(cls)
	cls.VTable.AddMethod(callerSel, caller)

	inst := cls.NewInstance().ToValue()

	const G, N = 32, 500
	var wg sync.WaitGroup
	wg.Add(G)
	start := make(chan struct{})

	for g := 0; g < G; g++ {
		go func() {
			defer wg.Done()
			interp := vm.newForkedInterpreter(nil)
			vm.registerInterpreter(interp)
			defer vm.unregisterInterpreter()
			<-start
			for i := 0; i < N; i++ {
				_ = interp.Execute(caller, inst, nil)
			}
		}()
	}
	close(start)
	wg.Wait()
}
