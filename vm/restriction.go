package vm

import (
	"fmt"
	"maps"
	"strings"
)

// restriction limits the globals that a process can name. A nil restriction
// limits nothing. It is immutable, and shared by the processes that a restricted
// process forks: they can add to it but never lift it.
type restriction struct {
	names   map[string]bool
	allowed bool             // whether names are the only visible ones, or the hidden ones
	outer   *restriction     // applies as well
	space   *codeSpace       // where its classes are, if it runs code from another node
	globals map[string]Value // that the process has of its own when it starts
}

// sandboxGlobals are the names that `forkSandboxed` leaves visible: whatever
// computes without reaching the world outside the process.
var sandboxGlobals = nameSet(`
	Array Association Bag BigInteger Block BlockCannotReturn Boolean ByteArray CancellationContext Channel
	Character Class Collection CompiledMethod Compiler Context DateTime Dictionary Error Exception ExceptionSet
	Failure False Float Fraction Future Halt IdentityDictionary IllegalResumeAttempt Integer Interval Json
	JsonParseError JsonReader JsonWriter KeyNotFound Magnitude MailboxMessage Message MessageNotUnderstood
	Metaclass Mutex NotFound Notification Number Object OrderedCollection Point PrimitiveError Process Proquint
	Random ReadStream ReadWriteStream Regex RemoteChannel RemoteError RemoteProcess RestrictedGlobal Result Semaphore SequenceableCollection Set Sha256
	Signal SmallInteger SortedCollection StackOverflow Stream String SubclassResponsibility SubscriptOutOfBounds
	Success Symbol Toml TomlParseError Transcript True TypeError UndefinedObject UndefinedVariable WaitGroup Warning
	WeakReference WriteStream WrongArgumentCount ZeroDivide`)

func nameSet(names string) map[string]bool {
	set := map[string]bool{}
	for _, name := range strings.Fields(names) {
		set[name] = true
	}
	return set
}

// restrict answers the restriction for a process that the current one forks,
// with more of its own. It must be called by the forking process.
func (vm *VM) restrict(names map[string]bool, allowed bool) *restriction {
	outer := vm.inheritedRestriction()
	return &restriction{names: names, allowed: allowed, outer: outer, space: outer.codeSpace()}
}

func (vm *VM) inheritedRestriction() *restriction {
	return vm.currentInterpreter().restriction
}

// IsGlobalHidden reports whether the process may not know a global. A name that
// means nothing, or that the process has defined itself, is not hidden.
func (i *Interpreter) IsGlobalHidden(name string) bool {
	for r := i.restriction; r != nil; r = r.outer {
		if r.names[name] == r.allowed {
			continue
		}
		if _, ok := i.localWrites[name]; ok {
			return false
		}
		if i.vm == nil {
			return true
		}
		i.vm.globalsMu.RLock()
		_, exists := i.globals[name]
		i.vm.globalsMu.RUnlock()
		return exists
	}
	return false
}

// refuseRestricted signals RestrictedGlobal if the current process is
// restricted, for the sake of primitives with effects that a list of names does
// not cover: on files, on classes that other processes share, on other processes.
func (vm *VM) refuseRestricted(what string) {
	if vm.inheritedRestriction() != nil {
		vm.signalException(vm.RestrictedGlobalClass, vm.registry.NewStringValue(what+" is not for a restricted process"))
	}
}

// restrictionNames answers the names in a collection of Strings or Symbols. It
// signals an Error for one that is not a global: a restriction with a misspelled
// name would not do what it seems to.
func (vm *VM) restrictionNames(selector string, collection Value) map[string]bool {
	elements := vm.collectionElements(selector, collection)
	names := make(map[string]bool, len(elements))
	for _, elem := range elements {
		var name string
		switch {
		case IsStringValue(elem):
			name = vm.registry.GetStringContent(elem)
		case elem.IsSymbol():
			name = vm.Symbols.Name(elem.SymbolID())
		}
		if _, ok := vm.LookupGlobal(name); !ok {
			vm.SignalPrimitiveError(selector, fmt.Sprintf("there is no global named %q", name))
		}
		names[name] = true
	}
	return names
}

func (vm *VM) registerRestrictionPrimitives() {
	c := vm.BlockClass
	c.AddMethod1(vm.Selectors, "forkRestricted:", func(v *VM, recv Value, names Value) Value {
		return v.fork(recv.blockPtr(), v.restrict(v.restrictionNames("forkRestricted:", names), false), nil, nil)
	})
	c.AddMethod0(vm.Selectors, "forkSandboxed", func(v *VM, recv Value) Value {
		return v.fork(recv.blockPtr(), v.restrict(sandboxGlobals, true), nil, nil)
	})
	c.AddMethod1(vm.Selectors, "forkSandboxedWith:", func(v *VM, recv Value, names Value) Value {
		visible := v.restrictionNames("forkSandboxedWith:", names)
		for name := range visible {
			if v.currentInterpreter().IsGlobalHidden(name) {
				v.SignalPrimitiveError("forkSandboxedWith:", "this process may not use "+name+" itself")
			}
		}
		maps.Copy(visible, sandboxGlobals)
		return v.fork(recv.blockPtr(), v.restrict(visible, true), nil, nil)
	})
}
