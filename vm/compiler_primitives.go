package vm

import (
	"bytes"
	"os"
	"path/filepath"
	"time"
)

// ---------------------------------------------------------------------------
// Compiler Primitives
// ---------------------------------------------------------------------------

func (vm *VM) registerCompilerPrimitives() {
	// Create Compiler class if it doesn't exist
	compilerClass := vm.Classes.Lookup("Compiler")
	if compilerClass == nil {
		compilerClass = vm.createClass("Compiler", vm.ObjectClass)
	}

	// Register global
	vm.globals["Compiler"] = vm.classValue(compilerClass)

	// evaluate: - Compile and execute an expression string
	// Returns the result of evaluation, or a Failure if compilation fails
	compilerClass.AddClassMethod1(vm.Selectors, "evaluate:", func(v *VM, recv Value, sourceVal Value) Value {
		source := v.stringArg("evaluate:", 1, sourceVal)
		method := v.compileOrSignal(v.CompileExpression(source))

		// Execute using the calling process's interpreter (respects restrictions)
		interp := v.currentInterpreter()
		result := interp.Execute(method, Nil, nil)

		return result
	})

	// evaluateFor:in: - Compile and execute an expression with a receiver
	// Useful for evaluating code in the context of an object
	compilerClass.AddClassMethod2(vm.Selectors, "evaluate:in:", func(v *VM, recv Value, sourceVal, contextVal Value) Value {
		source := v.stringArg("evaluate:in:", 1, sourceVal)
		method := v.compileOrSignal(v.CompileExpression(source))

		// Execute using the calling process's interpreter (respects restrictions)
		interp := v.currentInterpreter()
		result := interp.Execute(method, contextVal, nil)

		return result
	})

	// setGlobal:to: - Set a global variable directly
	// Useful for REPL bindings like 'it'
	compilerClass.AddClassMethod2(vm.Selectors, "setGlobal:to:", func(v *VM, recv Value, nameVal, valueVal Value) Value {
		name := v.stringArg("setGlobal:to:", 1, nameVal)
		// Set the global using the calling process's interpreter (respects restrictions)
		interp := v.currentInterpreter()
		interp.SetGlobal(name, valueVal)

		return valueVal
	})

	// getGlobal: - Get a global variable directly
	compilerClass.AddClassMethod1(vm.Selectors, "getGlobal:", func(v *VM, recv Value, nameVal Value) Value {
		name := v.stringArg("getGlobal:", 1, nameVal)
		// Get the global using the calling process's interpreter (respects restrictions)
		interp := v.currentInterpreter()
		if val, ok := interp.LookupGlobal(name); ok {
			return val
		}
		return v.SignalKeyNotFound("getGlobal:", nameVal)
	})
	compilerClass.AddClassMethod2(vm.Selectors, "getGlobal:ifAbsent:", func(v *VM, recv Value, nameVal, block Value) Value {
		if val, ok := v.currentInterpreter().LookupGlobal(v.stringArg("getGlobal:ifAbsent:", 1, nameVal)); ok {
			return val
		}
		return v.evaluateBlock(block, nil)
	})

	// evaluate:withLocals: - Compile and execute an expression with local variable bindings.
	// The locals parameter is a Maggie Dictionary mapping variable names (symbols/strings) to values.
	// Locals are overlaid onto globals during evaluation. Assignments write to local scope.
	// After execution, new/modified variables are written back to the locals dictionary.
	compilerClass.AddClassMethod2(vm.Selectors, "evaluate:withLocals:", func(v *VM, recv Value, sourceVal, localsVal Value) Value {
		source := v.stringArg("evaluate:withLocals:", 1, sourceVal)
		// Get the locals dictionary
		dict := v.registry.GetDictionaryObject(localsVal)
		if dict == nil {
			return v.SignalTypeError("evaluate:withLocals:", 2, "a Dictionary", localsVal)
		}

		// Get the calling process's interpreter (respects restrictions).
		// Locals are overlaid on the layer this interpreter's global
		// reads/writes actually hit: its process-local overlay when forked,
		// the shared map (under globalsMu) otherwise.
		interp := v.currentInterpreter()
		layer := evalLocalsLayer{v: v, interp: interp}

		// Extract local variable names and values from the dictionary
		localNames := make(map[string]bool)
		savedGlobals := make(map[string]Value)

		// Restore the layer even if compilation fails or the evaluation
		// signals, so locals never leak into globals.
		defer func() { layer.restore(localNames, savedGlobals) }()

		for _, e := range dict.Entries() {
			name := v.stringArg("evaluate:withLocals:", 2, e.Key)

			localNames[name] = true

			// Save existing value (if any) for restoration
			if existing, ok := layer.get(name); ok {
				savedGlobals[name] = existing
			}

			// Inject local value
			interp.SetGlobal(name, e.Value)
		}

		// Take a snapshot of the layer's keys before execution
		// so we can detect new assignments
		preExecGlobals := layer.keys()

		method := v.compileOrSignal(v.CompileExpression(source))

		// Execute the compiled method using the calling interpreter
		result := interp.Execute(method, Nil, nil)

		// Write back modified/new locals to the dictionary
		for name := range localNames {
			if val, ok := layer.get(name); ok {
				// Write current value back to locals dict
				symKey := v.Symbols.SymbolValue(name)
				dict.SetKey(v, symKey, val)
			}
		}

		// Also capture any NEW variables assigned during execution
		// (variables that didn't exist before and aren't class names)
		for name := range layer.keys() {
			if !preExecGlobals[name] && !localNames[name] {
				if val, ok := layer.get(name); ok {
					// This is a new variable created during evaluation
					// Write it to the locals dictionary
					symKey := v.Symbols.SymbolValue(name)
					dict.SetKey(v, symKey, val)
					localNames[name] = true
				}
			}
		}

		return result
	})

	// limits: memory in bytes, processes, output in bytes, time in milliseconds
	compilerClass.AddClassMethod2(vm.Selectors, "primEvaluateIsolated:limits:", func(v *VM, recv Value, source, limits Value) Value {
		const selector = "evaluateIsolated:"
		return v.evaluateIsolated(v.stringArg(selector, 1, source), v.sandboxLimits(selector, limits))
	})

	// The operations on files answer a Result.

	compilerClass.AddClassMethod1(vm.Selectors, "fileIn:", func(v *VM, recv Value, pathVal Value) Value {
		v.refuseRestricted("Compiler fileIn:")
		n, err := v.FileIn(v.mayRead(v.stringArg("fileIn:", 1, pathVal)))
		if err != nil {
			return v.newFailureResult(err.Error())
		}
		return v.newSuccessResult(FromSmallInt(int64(n)))
	})

	compilerClass.AddClassMethod1(vm.Selectors, "fileInAll:", func(v *VM, recv Value, pathVal Value) Value {
		v.refuseRestricted("Compiler fileInAll:")
		n, err := v.FileInAll(v.mayRead(v.stringArg("fileInAll:", 1, pathVal)))
		if err != nil {
			return v.newFailureResult(err.Error())
		}
		return v.newSuccessResult(FromSmallInt(int64(n)))
	})

	compilerClass.AddClassMethod2(vm.Selectors, "fileOut:to:", func(v *VM, recv Value, classVal, pathVal Value) Value {
		v.refuseRestricted("Compiler fileOut:to:")
		var class *Class
		if isClassValue(classVal) {
			class = v.classFromValue(classVal)
		} else {
			name := v.stringArg("fileOut:to:", 1, classVal)
			if class = v.Classes.Lookup(name); class == nil {
				return v.SignalPrimitiveError("fileOut:to:", "there is no class "+name)
			}
		}
		if err := os.WriteFile(v.mayWrite(v.stringArg("fileOut:to:", 2, pathVal)), []byte(FileOutClass(class, v.Selectors)), 0644); err != nil {
			return v.newFailureResult(err.Error())
		}
		return v.newSuccessResult(pathVal)
	})

	compilerClass.AddClassMethod2(vm.Selectors, "fileOutNamespace:to:", func(v *VM, recv Value, nsVal, dirVal Value) Value {
		v.refuseRestricted("Compiler fileOutNamespace:to:")
		namespace, dir := v.stringArg("fileOutNamespace:to:", 1, nsVal), v.stringArg("fileOutNamespace:to:", 2, dirVal)
		sources := FileOutNamespace(namespace, v.Classes, v.Selectors)
		if len(sources) == 0 {
			return v.SignalPrimitiveError("fileOutNamespace:to:", "there are no classes in "+namespace)
		}
		dir = v.mayWrite(dir)
		if err := os.MkdirAll(dir, 0755); err != nil {
			return v.newFailureResult(err.Error())
		}
		for name, source := range sources {
			if err := os.WriteFile(filepath.Join(dir, name+".mag"), []byte(source), 0644); err != nil {
				return v.newFailureResult(err.Error())
			}
		}
		return v.newSuccessResult(FromSmallInt(int64(len(sources))))
	})

	compilerClass.AddClassMethod1(vm.Selectors, "saveImage:", func(v *VM, recv Value, pathVal Value) Value {
		v.refuseRestricted("Compiler saveImage:")
		if err := v.SaveImageAtomic(v.mayWrite(v.stringArg("saveImage:", 1, pathVal))); err != nil {
			return v.newFailureResult(err.Error())
		}
		return v.newSuccessResult(pathVal)
	})

	// ---------------------------------------------------------------------------
	// Profiling primitives
	// ---------------------------------------------------------------------------

	// startProfiling - Start wall-clock sampling profiler at 1000 Hz
	startProf := &Method0{name: "startProfiling", fn: func(v *VM, recv Value) Value {
		v.refuseRestricted("the profiler")
		v.StartSamplingProfiler(time.Millisecond) // 1000 Hz
		return recv
	}}
	compilerClass.AddClassMethod(vm.Selectors, "startProfiling", startProf)

	// startProfiling: - Start profiler at custom Hz
	startProfHz := &Method1{name: "startProfiling:", fn: func(v *VM, recv Value, hzVal Value) Value {
		v.refuseRestricted("the profiler")
		hz := v.positiveArg("startProfiling:", 1, hzVal)
		interval := time.Second / time.Duration(hz)
		v.StartSamplingProfiler(interval)
		return recv
	}}
	compilerClass.AddClassMethod(vm.Selectors, "startProfiling:", startProfHz)

	// stopProfiling - Stop profiler and return folded-stacks string
	stopProf := &Method0{name: "stopProfiling", fn: func(v *VM, recv Value) Value {
		v.refuseRestricted("the profiler")
		sp := v.StopSamplingProfiler()
		if sp == nil {
			return v.SignalPrimitiveError("stopProfiling", "the profiler is not running")
		}
		var buf bytes.Buffer
		if err := sp.WriteFoldedStacks(&buf); err != nil {
			return v.SignalPrimitiveError("stopProfiling", err.Error())
		}
		return v.registry.NewStringValue(buf.String())
	}}
	compilerClass.AddClassMethod(vm.Selectors, "stopProfiling", stopProf)

	// isProfiling - Check if profiler is running
	isProf := &Method0{name: "isProfiling", fn: func(v *VM, recv Value) Value {
		if v.SamplingProfiler() != nil {
			return True
		}
		return False
	}}
	compilerClass.AddClassMethod(vm.Selectors, "isProfiling", isProf)
}

// evalLocalsLayer is the global layer evaluate:withLocals: overlays locals
// on: a forked interpreter's process-local writes, or the shared globals map
// (accessed under globalsMu) for a non-forked interpreter.
type evalLocalsLayer struct {
	v      *VM
	interp *Interpreter
}

func (l evalLocalsLayer) get(name string) (Value, bool) {
	if l.interp.forked {
		val, ok := l.interp.localWrites[name]
		return val, ok
	}
	return l.v.Global(name)
}

func (l evalLocalsLayer) keys() map[string]bool {
	out := make(map[string]bool)
	if l.interp.forked {
		for k := range l.interp.localWrites {
			out[k] = true
		}
		return out
	}
	l.v.RangeGlobals(func(name string, _ Value) bool {
		out[name] = true
		return true
	})
	return out
}

// restore undoes the overlay after evaluate:withLocals: execution.
// For each local name: if it had a saved value, restore it; otherwise delete it.
func (l evalLocalsLayer) restore(localNames map[string]bool, savedGlobals map[string]Value) {
	for name := range localNames {
		if saved, ok := savedGlobals[name]; ok {
			l.interp.SetGlobal(name, saved)
		} else if l.interp.forked {
			delete(l.interp.localWrites, name)
		} else {
			l.v.DeleteGlobal(name)
		}
	}
}

// newFailureResult creates a Failure result with the given reason string.
func (vm *VM) newFailureResult(reason string) Value {
	r := createResult(ResultFailure, vm.registry.NewStringValue(reason))
	return vm.registry.RegisterResultValue(r)
}

// compileOrSignal answers a method, or signals a CompilationError.
func (vm *VM) compileOrSignal(method *CompiledMethod, err error) *CompiledMethod {
	if err != nil || method == nil {
		message := "there is nothing to compile"
		if err != nil {
			message = err.Error()
		}
		vm.signalException(vm.CompilationErrorClass, vm.registry.NewStringValue(message))
		panic("an Error was resumed")
	}
	return method
}
