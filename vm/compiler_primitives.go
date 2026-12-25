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

		// Get the source string
		var source string
		if IsStringValue(sourceVal) {
			source = v.registry.GetStringContent(sourceVal)
		} else if sourceVal.IsSymbol() {
			source = v.Symbols.Name(sourceVal.SymbolID())
		} else {
			return v.newFailureResult("evaluate: requires a String argument")
		}

		// Compile the expression
		method, err := v.CompileExpression(source)
		if err != nil {
			return v.newFailureResult("Compilation error: " + err.Error())
		}
		if method == nil {
			return v.newFailureResult("Compilation returned nil")
		}

		// Execute using the calling process's interpreter (respects restrictions)
		interp := v.currentInterpreter()
		result := interp.Execute(method, Nil, nil)

		return result
	})

	// evaluateFor:in: - Compile and execute an expression with a receiver
	// Useful for evaluating code in the context of an object
	compilerClass.AddClassMethod2(vm.Selectors, "evaluate:in:", func(v *VM, recv Value, sourceVal, contextVal Value) Value {

		// Get the source string
		var source string
		if IsStringValue(sourceVal) {
			source = v.registry.GetStringContent(sourceVal)
		} else if sourceVal.IsSymbol() {
			source = v.Symbols.Name(sourceVal.SymbolID())
		} else {
			return v.newFailureResult("evaluate:in: requires a String argument")
		}

		// Compile the expression
		method, err := v.CompileExpression(source)
		if err != nil {
			return v.newFailureResult("Compilation error: " + err.Error())
		}
		if method == nil {
			return v.newFailureResult("Compilation returned nil")
		}

		// Execute using the calling process's interpreter (respects restrictions)
		interp := v.currentInterpreter()
		result := interp.Execute(method, contextVal, nil)

		return result
	})

	// setGlobal:to: - Set a global variable directly
	// Useful for REPL bindings like 'it'
	compilerClass.AddClassMethod2(vm.Selectors, "setGlobal:to:", func(v *VM, recv Value, nameVal, valueVal Value) Value {

		// Get the global name
		var name string
		if nameVal.IsSymbol() {
			name = v.Symbols.Name(nameVal.SymbolID())
		} else if IsStringValue(nameVal) {
			name = v.registry.GetStringContent(nameVal)
		} else {
			return v.newFailureResult("setGlobal:to: requires a Symbol or String name")
		}

		// Set the global using the calling process's interpreter (respects restrictions)
		interp := v.currentInterpreter()
		interp.SetGlobal(name, valueVal)

		return valueVal
	})

	// getGlobal: - Get a global variable directly
	// Returns nil if not found
	compilerClass.AddClassMethod1(vm.Selectors, "getGlobal:", func(v *VM, recv Value, nameVal Value) Value {

		// Get the global name
		var name string
		if nameVal.IsSymbol() {
			name = v.Symbols.Name(nameVal.SymbolID())
		} else if IsStringValue(nameVal) {
			name = v.registry.GetStringContent(nameVal)
		} else {
			return v.newFailureResult("getGlobal: requires a Symbol or String name")
		}

		// Get the global using the calling process's interpreter (respects restrictions)
		interp := v.currentInterpreter()
		if val, ok := interp.LookupGlobal(name); ok {
			return val
		}

		return Nil
	})

	// evaluate:withLocals: - Compile and execute an expression with local variable bindings.
	// The locals parameter is a Maggie Dictionary mapping variable names (symbols/strings) to values.
	// Locals are overlaid onto globals during evaluation. Assignments write to local scope.
	// After execution, new/modified variables are written back to the locals dictionary.
	compilerClass.AddClassMethod2(vm.Selectors, "evaluate:withLocals:", func(v *VM, recv Value, sourceVal, localsVal Value) Value {

		// Get the source string
		var source string
		if IsStringValue(sourceVal) {
			source = v.registry.GetStringContent(sourceVal)
		} else if sourceVal.IsSymbol() {
			source = v.Symbols.Name(sourceVal.SymbolID())
		} else {
			return v.newFailureResult("evaluate:withLocals: requires a String argument")
		}

		// Get the locals dictionary
		dict := v.registry.GetDictionaryObject(localsVal)
		if dict == nil {
			return v.newFailureResult("evaluate:withLocals: requires a Dictionary for locals")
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
			var name string
			if e.Key.IsSymbol() {
				name = v.Symbols.Name(e.Key.SymbolID())
			} else if IsStringValue(e.Key) {
				name = v.registry.GetStringContent(e.Key)
			} else {
				continue
			}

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

		// Compile the expression
		method, err := v.CompileExpression(source)
		if err != nil {
			return v.newFailureResult("Compilation error: " + err.Error())
		}
		if method == nil {
			return v.newFailureResult("Compilation returned nil")
		}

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

	// compileMethod: - Compile a method definition and return the CompiledMethod info
	// Returns a Dictionary with bytecode, literals, etc. (same as Maggie Compiler.compile:)
	// This is mainly for tooling/IDE use
	compilerClass.AddClassMethod1(vm.Selectors, "compileMethod:", func(v *VM, recv Value, sourceVal Value) Value {

		var source string
		if IsStringValue(sourceVal) {
			source = v.registry.GetStringContent(sourceVal)
		} else {
			return v.newFailureResult("compileMethod: requires a String argument")
		}

		method, err := v.Compile(source, nil)
		if err != nil {
			return v.newFailureResult("Compilation error: " + err.Error())
		}
		if method == nil {
			return v.newFailureResult("Compilation returned nil")
		}

		// Return info about the compiled method as a Dictionary
		return v.methodInfoDict(method)
	})

	// fileIn: - Load and compile a .mag file into the VM
	// Returns the number of methods compiled, or a Failure
	compilerClass.AddClassMethod1(vm.Selectors, "fileIn:", func(v *VM, recv Value, pathVal Value) Value {
		v.refuseRestricted("Compiler fileIn:")

		var path string
		if IsStringValue(pathVal) {
			path = v.registry.GetStringContent(pathVal)
		} else {
			return v.newFailureResult("fileIn: requires a String path")
		}

		n, err := v.FileIn(path)
		if err != nil {
			return v.newFailureResult("fileIn: " + err.Error())
		}

		return FromSmallInt(int64(n))
	})

	// fileInAll: - Recursively load all .mag files from a directory
	// Returns the total number of methods compiled, or a Failure
	compilerClass.AddClassMethod1(vm.Selectors, "fileInAll:", func(v *VM, recv Value, pathVal Value) Value {
		v.refuseRestricted("Compiler fileInAll:")

		var path string
		if IsStringValue(pathVal) {
			path = v.registry.GetStringContent(pathVal)
		} else {
			return v.newFailureResult("fileInAll: requires a String path")
		}

		n, err := v.FileInAll(path)
		if err != nil {
			return v.newFailureResult("fileInAll: " + err.Error())
		}

		return FromSmallInt(int64(n))
	})

	// fileOut:to: - Write a class to a .mag file
	// Returns the path written, or a Failure
	compilerClass.AddClassMethod2(vm.Selectors, "fileOut:to:", func(v *VM, recv Value, classNameVal, pathVal Value) Value {
		v.refuseRestricted("Compiler fileOut:to:")

		var className, path string
		if IsStringValue(classNameVal) {
			className = v.registry.GetStringContent(classNameVal)
		} else if classNameVal.IsSymbol() {
			className = v.Symbols.Name(classNameVal.SymbolID())
		} else {
			return v.newFailureResult("fileOut:to: requires a String or Symbol class name")
		}

		if IsStringValue(pathVal) {
			path = v.registry.GetStringContent(pathVal)
		} else {
			return v.newFailureResult("fileOut:to: requires a String path")
		}

		class := v.Classes.Lookup(className)
		if class == nil {
			return v.newFailureResult("fileOut:to: class not found: " + className)
		}

		source := FileOutClass(class, v.Selectors)
		if err := os.WriteFile(path, []byte(source), 0644); err != nil {
			return v.newFailureResult("fileOut:to: cannot write: " + err.Error())
		}

		return v.registry.NewStringValue(path)
	})

	// fileOutNamespace:to: - Write all classes in a namespace to a directory
	// One file per class. Returns the number of files written, or a Failure.
	compilerClass.AddClassMethod2(vm.Selectors, "fileOutNamespace:to:", func(v *VM, recv Value, nsVal, dirVal Value) Value {
		v.refuseRestricted("Compiler fileOutNamespace:to:")

		var namespace, dir string
		if IsStringValue(nsVal) {
			namespace = v.registry.GetStringContent(nsVal)
		} else if nsVal.IsSymbol() {
			namespace = v.Symbols.Name(nsVal.SymbolID())
		} else {
			return v.newFailureResult("fileOutNamespace:to: requires a String or Symbol namespace")
		}

		if IsStringValue(dirVal) {
			dir = v.registry.GetStringContent(dirVal)
		} else {
			return v.newFailureResult("fileOutNamespace:to: requires a String directory path")
		}

		// Ensure directory exists
		if err := os.MkdirAll(dir, 0755); err != nil {
			return v.newFailureResult("fileOutNamespace:to: cannot create directory: " + err.Error())
		}

		sources := FileOutNamespace(namespace, v.Classes, v.Selectors)

		count := 0
		for name, source := range sources {
			filePath := filepath.Join(dir, name+".mag")
			if err := os.WriteFile(filePath, []byte(source), 0644); err != nil {
				return v.newFailureResult("fileOutNamespace:to: cannot write " + filePath + ": " + err.Error())
			}
			count++
		}

		return FromSmallInt(int64(count))
	})

	// saveImage: - Save the current VM state as an image file
	// Returns the path written, or a Failure
	compilerClass.AddClassMethod1(vm.Selectors, "saveImage:", func(v *VM, recv Value, pathVal Value) Value {
		v.refuseRestricted("Compiler saveImage:")

		var path string
		if IsStringValue(pathVal) {
			path = v.registry.GetStringContent(pathVal)
		} else {
			return v.newFailureResult("saveImage: requires a String path")
		}

		if err := v.SaveImage(path); err != nil {
			return v.newFailureResult("saveImage: " + err.Error())
		}

		return v.registry.NewStringValue(path)
	})

	// saveImageAtomic: - Save the current VM state using crash-safe atomic writes
	// Writes to .tmp, fsyncs, renames .prev as rollback, renames .tmp to target.
	// Returns the path written, or a Failure
	compilerClass.AddClassMethod1(vm.Selectors, "saveImageAtomic:", func(v *VM, recv Value, pathVal Value) Value {
		v.refuseRestricted("Compiler saveImageAtomic:")

		var path string
		if IsStringValue(pathVal) {
			path = v.registry.GetStringContent(pathVal)
		} else {
			return v.newFailureResult("saveImageAtomic: requires a String path")
		}

		if err := v.SaveImageAtomic(path); err != nil {
			return v.newFailureResult("saveImageAtomic: " + err.Error())
		}

		return v.registry.NewStringValue(path)
	})

	// ---------------------------------------------------------------------------
	// Stack introspection
	// ---------------------------------------------------------------------------

	// captureCallStack - returns current call stack as array of dictionaries.
	// Each dict has: 'id', 'class', 'method', 'line', 'column', 'isBlock'.
	// Works without Debugger being active.
	compilerClass.AddClassMethod0(vm.Selectors, "captureCallStack", func(v *VM, recv Value) Value {
		interp := v.currentInterpreter()
		if interp == nil || interp.fp < 0 {
			return v.NewArrayWithElements(nil)
		}
		var frames []Value
		for j := interp.fp; j >= 0; j-- {
			frame := &interp.frames[j]
			dict := v.NewDictionary()
			v.DictionaryAtPut(dict, v.registry.NewStringValue("id"), FromSmallInt(int64(j)))

			className := ""
			methodName := ""
			line := 0
			column := 0
			isBlock := false

			if frame.Block != nil {
				isBlock = true
				methodName = "<block>"
				loc := frame.Block.SourceLocation(frame.IP)
				if loc != nil {
					line = loc.Line
					column = loc.Column
				}
				if frame.HomeMethod != nil && frame.HomeMethod.Class() != nil {
					className = frame.HomeMethod.Class().Name
				}
			} else if frame.Method != nil {
				methodName = frame.Method.Name()
				if frame.Method.Class() != nil {
					className = frame.Method.Class().Name
				}
				loc := frame.Method.SourceLocation(frame.IP)
				if loc != nil {
					line = loc.Line
					column = loc.Column
				}
			}

			v.DictionaryAtPut(dict, v.registry.NewStringValue("class"), v.registry.NewStringValue(className))
			v.DictionaryAtPut(dict, v.registry.NewStringValue("method"), v.registry.NewStringValue(methodName))
			v.DictionaryAtPut(dict, v.registry.NewStringValue("line"), FromSmallInt(int64(line)))
			v.DictionaryAtPut(dict, v.registry.NewStringValue("column"), FromSmallInt(int64(column)))
			if isBlock {
				v.DictionaryAtPut(dict, v.registry.NewStringValue("isBlock"), True)
			} else {
				v.DictionaryAtPut(dict, v.registry.NewStringValue("isBlock"), False)
			}

			frames = append(frames, dict)
		}
		return v.NewArrayWithElements(frames)
	})

	// ---------------------------------------------------------------------------
	// Surgical source file updates
	// ---------------------------------------------------------------------------

	// updateMethodInFile:selector:source: - Replace a single method in a .mag file
	// Finds the method by selector and replaces it with new source, preserving
	// the rest of the file (imports, comments, other methods, ordering).
	// Returns the file path on success, or a Failure.
	compilerClass.AddClassMethod3(vm.Selectors, "updateMethodInFile:selector:source:",
		func(v *VM, recv Value, fileVal, selectorVal, sourceVal Value) Value {
			v.refuseRestricted("Compiler updateMethodInFile:selector:source:")
			var filePath, selector, source string

			if IsStringValue(fileVal) {
				filePath = v.registry.GetStringContent(fileVal)
			} else {
				return v.newFailureResult("updateMethodInFile:selector:source: file path must be a String")
			}
			if IsStringValue(selectorVal) {
				selector = v.registry.GetStringContent(selectorVal)
			} else if selectorVal.IsSymbol() {
				selector = v.Symbols.Name(selectorVal.SymbolID())
			} else {
				return v.newFailureResult("updateMethodInFile:selector:source: selector must be a String or Symbol")
			}
			if IsStringValue(sourceVal) {
				source = v.registry.GetStringContent(sourceVal)
			} else {
				return v.newFailureResult("updateMethodInFile:selector:source: source must be a String")
			}

			// Try instance method first, then class method
			err := UpdateMethodInFile(filePath, selector, source, false)
			if err != nil {
				err = UpdateMethodInFile(filePath, selector, source, true)
			}
			if err != nil {
				return v.newFailureResult("updateMethodInFile: " + err.Error())
			}

			return v.registry.NewStringValue(filePath)
		})

	// ---------------------------------------------------------------------------
	// Profiling primitives
	// ---------------------------------------------------------------------------

	// startProfiling - Start wall-clock sampling profiler at 1000 Hz
	startProf := &Method0{name: "startProfiling", fn: func(v *VM, recv Value) Value {
		v.refuseRestricted("the profiler")
		v.StartSamplingProfiler(time.Millisecond) // 1000 Hz
		return True
	}}
	startProf.SetDocString("Start the wall-clock sampling profiler at 1000 Hz (1ms interval).\nSamples interpreter call stacks periodically and aggregates them\nfor flamegraph-compatible output. Stop with `Compiler stopProfiling`.")
	compilerClass.AddClassMethod(vm.Selectors, "startProfiling", startProf)

	// startProfiling: - Start profiler at custom Hz
	startProfHz := &Method1{name: "startProfiling:", fn: func(v *VM, recv Value, hzVal Value) Value {
		v.refuseRestricted("the profiler")
		hz := int64(1000)
		if hzVal.IsSmallInt() {
			hz = hzVal.SmallInt()
		}
		if hz <= 0 {
			hz = 1
		}
		interval := time.Second / time.Duration(hz)
		v.StartSamplingProfiler(interval)
		return True
	}}
	startProfHz.SetDocString("Start the wall-clock sampling profiler at the given rate (in Hz).\nFor example, `Compiler startProfiling: 500` samples 500 times per second.\nStop with `Compiler stopProfiling`.")
	compilerClass.AddClassMethod(vm.Selectors, "startProfiling:", startProfHz)

	// stopProfiling - Stop profiler and return folded-stacks string
	stopProf := &Method0{name: "stopProfiling", fn: func(v *VM, recv Value) Value {
		v.refuseRestricted("the profiler")
		sp := v.StopSamplingProfiler()
		if sp == nil {
			return Nil
		}
		var buf bytes.Buffer
		if err := sp.WriteFoldedStacks(&buf); err != nil {
			return v.newFailureResult("stopProfiling: " + err.Error())
		}
		return v.registry.NewStringValue(buf.String())
	}}
	stopProf.SetDocString("Stop the wall-clock sampling profiler and return the collected\nprofile data as a folded-stack string. The format is compatible with\nflamegraph.pl and speedscope. Returns nil if no profiler was running.")
	compilerClass.AddClassMethod(vm.Selectors, "stopProfiling", stopProf)

	// isProfiling - Check if profiler is running
	isProf := &Method0{name: "isProfiling", fn: func(v *VM, recv Value) Value {
		if v.SamplingProfiler() != nil {
			return True
		}
		return False
	}}
	isProf.SetDocString("Return true if the wall-clock sampling profiler is currently running.")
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

// methodInfoDict creates a Dictionary with info about a compiled method.
func (vm *VM) methodInfoDict(method *CompiledMethod) Value {
	dictVal := vm.registry.NewDictionaryValue()
	dict := vm.registry.GetDictionaryObject(dictVal)

	// Helper to add key-value pair
	put := func(key, value Value) {
		dict.SetKey(vm, key, value)
	}

	// Add selector
	put(vm.Symbols.SymbolValue("selector"), vm.Symbols.SymbolValue(method.Name()))

	// Add arity
	put(vm.Symbols.SymbolValue("arity"), FromSmallInt(int64(method.Arity)))

	// Add bytecode size
	put(vm.Symbols.SymbolValue("bytecodeSize"), FromSmallInt(int64(len(method.Bytecode))))

	// Add literals count
	put(vm.Symbols.SymbolValue("literalsCount"), FromSmallInt(int64(len(method.Literals))))

	return dictVal
}
