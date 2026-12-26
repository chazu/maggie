package vm

import (
	"os"
)

// ---------------------------------------------------------------------------
// System Primitives: pid, env, args, exit
// ---------------------------------------------------------------------------

var programArgs = os.Args[1:]

// SetProgramArgs sets what `System args` answers. Call it before running code.
func SetProgramArgs(args []string) { programArgs = args }

func (vm *VM) registerSystemPrimitives() {
	sysClass := vm.createClass("System", vm.ObjectClass)
	vm.globals["System"] = vm.classValue(sysClass)

	// System pid — returns os.Getpid() as SmallInt
	sysClass.AddClassMethod0(vm.Selectors, "pid", func(v *VM, recv Value) Value {
		return FromSmallInt(int64(os.Getpid()))
	})

	sysClass.AddClassMethod1(vm.Selectors, "env:", func(v *VM, recv Value, keyVal Value) Value {
		name := v.stringArg("env:", 1, keyVal)
		v.mayKnow(name)
		value, ok := os.LookupEnv(name)
		if !ok {
			return v.SignalKeyNotFound("env:", keyVal)
		}
		return v.registry.NewStringValue(value)
	})
	sysClass.AddClassMethod2(vm.Selectors, "env:ifAbsent:", func(v *VM, recv, keyVal, block Value) Value {
		name := v.stringArg("env:ifAbsent:", 1, keyVal)
		v.mayKnow(name)
		value, ok := os.LookupEnv(name)
		if !ok {
			return v.evaluateBlock(block, nil)
		}
		return v.registry.NewStringValue(value)
	})

	// System args: the program's arguments as an Array of Strings.
	sysClass.AddClassMethod0(vm.Selectors, "args", func(v *VM, recv Value) Value {
		elements := make([]Value, len(programArgs))
		for i, a := range programArgs {
			elements[i] = v.registry.NewStringValue(a)
		}
		return v.NewArrayWithElements(elements)
	})

	// System exit: code — calls os.Exit(code)
	sysClass.AddClassMethod1(vm.Selectors, "exit:", func(v *VM, recv Value, codeVal Value) Value {
		if !codeVal.IsSmallInt() {
			return v.SignalTypeError("exit:", 1, "an Integer", codeVal)
		}
		v.Shutdown()
		os.Exit(int(codeVal.SmallInt()))
		return Nil // unreachable
	})

	// System hostname — returns os.Hostname() as String
	sysClass.AddClassMethod0(vm.Selectors, "hostname", func(v *VM, recv Value) Value {
		name, err := os.Hostname()
		if err != nil {
			return v.SignalPrimitiveError("hostname", err.Error())
		}
		return v.registry.NewStringValue(name)
	})

	// System executable — returns os.Args[0] (the binary path)
	sysClass.AddClassMethod0(vm.Selectors, "executable", func(v *VM, recv Value) Value {
		return v.registry.NewStringValue(os.Args[0])
	})
}
