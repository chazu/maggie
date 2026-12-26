package vm

import (
	"fmt"
	"io"
	"maps"
	"strings"
	"time"
	"unicode"
)

// restriction limits the globals that code can name. A nil restriction limits
// nothing.
//
// It belongs to code, and not only to a process. A block keeps the restriction
// that it was made under, wherever it runs: one that a sandbox returns, or sets
// as a finalizer, is no way out of it. And whatever a restricted process calls
// is restricted as well, so that a block from outside gives it no more rights.
// Each frame has the restrictions of its caller and its own; see rights.
//
// Restrictions are immutable, and shared.
type restriction struct {
	names   map[string]bool
	allowed bool             // whether names are the only visible ones, or the hidden ones
	outer   *restriction     // applies as well
	also    *restriction     // and so does this one
	given   map[string]Value // globals of its own, whatever else has that name
}

// hides reports whether the restriction hides a global of that name.
func (r *restriction) hides(name string) bool {
	return r != nil && (r.names[name] != r.allowed || r.outer.hides(name) || r.also.hides(name))
}

// look answers the value that a name was given for the code, if any, and whether
// the name is hidden.
func (r *restriction) look(name string) (v Value, given, hidden bool) {
	if r == nil {
		return Nil, false, false
	}
	if v, ok := r.given[name]; ok {
		return v, true, false
	}
	if r.names[name] != r.allowed {
		return Nil, false, true
	}
	if v, given, hidden = r.outer.look(name); given || hidden {
		return v, given, hidden
	}
	return r.also.look(name)
}

// includes reports whether r limits all that other does, as far as can be told
// from how they were made.
func (r *restriction) includes(other *restriction) bool {
	return other == nil || r == other || r != nil && (r.outer.includes(other) || r.also.includes(other))
}

// and answers a restriction that hides what either of the two does.
func (r *restriction) and(other *restriction) *restriction {
	switch {
	case r.includes(other):
		return r
	case other.includes(r):
		return other
	}
	return &restriction{outer: r, also: other}
}

// rights answers the restriction on the code that runs now.
func (i *Interpreter) rights() *restriction {
	if i.fp >= 0 {
		return i.frames[i.fp].limits
	}
	return i.restriction
}

// callerLimits answers the restriction of the frame under the current one,
// which is new.
func (i *Interpreter) callerLimits() *restriction {
	if i.fp > 0 {
		return i.frames[i.fp-1].limits
	}
	return i.restriction
}

// withRights runs f with the rights that r leaves, instead of those of the code
// that runs now. The exception handlers of a process need this: they run on top
// of the code that signalled, but are not called by it.
func (i *Interpreter) withRights(r *restriction, f func()) {
	at := i.fp
	current := &i.restriction
	if at >= 0 {
		current = &i.frames[at].limits
	}
	if *current == r {
		f()
		return
	}
	outer := *current
	*current = r
	defer func() {
		// The frames may have moved meanwhile, or be gone.
		if at < 0 {
			i.restriction = outer
		} else if at <= i.fp {
			i.frames[at].limits = outer
		}
	}()
	f()
}

// ownsGlobals reports whether the code that runs may use the globals that the
// process has for itself, and set them. A restricted block that runs in some
// other process may not, nor may a gate that a restricted process calls: what
// that puts under the name of a global is not what the gate means.
func (i *Interpreter) ownsGlobals() bool {
	return i.rights() == i.restriction
}

// sandboxGlobals are the names that `forkSandboxed` leaves visible: whatever
// computes without reaching the world outside the process.
var sandboxGlobals = nameSet(`
	Array Association Bag BigInteger Block BlockCannotReturn Boolean ByteArray CancellationContext Channel
	Character Class Collection CompilationError CompiledMethod Compiler Context DateTime Dictionary Error
	Exception ExceptionSet Failure False Float Fraction Future Halt IdentityDictionary IllegalResumeAttempt
	Integer Interval Json JsonReader JsonWriter KeyNotFound LimitExceeded Magnitude MailboxMessage Message MessageNotUnderstood
	Metaclass Mutex NoReply NotFound Notification Number Object OrderedCollection PermissionDenied Point PrimitiveError Process Proquint
	Random ReadStream ReadWriteStream Regex RestrictedGlobal Result Sandbox
	Semaphore SequenceableCollection Set Sha256 SmallInteger SortedCollection StackOverflow Stream String
	SubclassResponsibility SubscriptOutOfBounds Success Symbol Toml Transcript True TypeError UndefinedObject
	UndefinedVariable WaitGroup Warning WeakReference WriteStream WrongArgumentCount ZeroDivide`)

func nameSet(names string) map[string]bool {
	set := map[string]bool{}
	for _, name := range strings.Fields(names) {
		set[name] = true
	}
	return set
}

// restrict answers the rights for a process that the current one forks, with a
// restriction of its own. It must be called by the forking process.
func (vm *VM) restrict(names map[string]bool, allowed bool, given map[string]Value) *restriction {
	return &restriction{names: names, allowed: allowed, outer: vm.currentRights(), given: given}
}

// currentRights answers the restriction on the code that the current goroutine
// runs.
func (vm *VM) currentRights() *restriction {
	return vm.currentInterpreter().rights()
}

// IsGlobalHidden reports whether the code that runs may not know a global. A
// name that means nothing, or that the process has defined itself, is not hidden.
func (i *Interpreter) IsGlobalHidden(name string) bool {
	if _, _, hidden := i.rights().look(name); !hidden {
		return false
	}
	if _, ok := i.localWrites[name]; ok && i.ownsGlobals() {
		return false
	}
	if i.vm == nil {
		return true
	}
	i.vm.globalsMu.RLock()
	defer i.vm.globalsMu.RUnlock()
	_, exists := i.globals[name]
	return exists
}

// refuseRestricted signals RestrictedGlobal if the code that runs is
// restricted, for the sake of primitives with effects that a list of names does
// not cover: on files, on classes that other processes share, on other processes.
func (vm *VM) refuseRestricted(what string) {
	if vm.currentRights() != nil {
		vm.record("global", what, nil, false)
		vm.signalException(vm.RestrictedGlobalClass, vm.registry.NewStringValue(what+" is not for a restricted process"))
	}
}

// refuseBorrowed signals RestrictedGlobal if the code that runs is a restricted
// block in a process that is not, such as one that a sandbox answered. That
// process, and its mailbox, are none of its business.
func (vm *VM) refuseBorrowed(what string) {
	if !vm.currentInterpreter().ownsGlobals() {
		vm.refuseRestricted(what)
	}
}

// requireGlobal signals RestrictedGlobal unless the code that runs may use a
// global, for the sake of primitives that do the same as its messages do.
func (vm *VM) requireGlobal(name, what string) {
	if vm.currentRights().hides(name) {
		vm.record("global", name, nil, false)
		vm.signalException(vm.RestrictedGlobalClass, vm.registry.NewStringValue(what+" needs "+name+", which is hidden from this process"))
	}
	vm.requireModule(name, what)
}

// guarded makes a primitive of the class side of c refuse restricted code that
// may not name c, and that of dependencies. An object that such code was given leads to its class, which
// can do more than the object: start any program, say, and not only that one.
func (c *Class) guarded(selector string, method Method) Method {
	name := c.FullName()
	if sandboxGlobals[name] && (name != "Compiler" || strings.HasPrefix(selector, "prim")) {
		return method // a dependency may not have the Compiler, but the library works with it
	}
	check := func(vm *VM, selector string) { vm.requireGlobal(name, c.Name+" "+selector) }
	switch m := method.(type) {
	case *Method0:
		return NewMethod0(m.name, func(vm *VM, recv Value) Value { check(vm, m.name); return m.fn(vm, recv) })
	case *Method1:
		return NewMethod1(m.name, func(vm *VM, recv, a Value) Value { check(vm, m.name); return m.fn(vm, recv, a) })
	case *Method2:
		return NewMethod2(m.name, func(vm *VM, recv, a, b Value) Value { check(vm, m.name); return m.fn(vm, recv, a, b) })
	case *Method3:
		return NewMethod3(m.name, func(vm *VM, recv, a, b, c Value) Value { check(vm, m.name); return m.fn(vm, recv, a, b, c) })
	case *PrimitiveMethod:
		return NewPrimitiveMethod(m.name, func(vm *VM, recv Value, args []Value) Value { check(vm, m.name); return m.fn(vm, recv, args) })
	}
	return method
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
		_, given, _ := vm.currentRights().look(name)
		if _, ok := vm.LookupGlobal(name); !ok && !given {
			vm.SignalPrimitiveError(selector, fmt.Sprintf("there is no global named %q", name))
		}
		names[name] = true
	}
	return names
}

// givenNames answers the values in a Dictionary that a sandbox gets as globals.
func (vm *VM) givenNames(selector string, dictionary Value) map[string]Value {
	given := map[string]Value{}
	for _, e := range vm.registry.GetDictionaryObject(dictionary).Entries() {
		name := vm.stringArg(selector, 2, e.Key)
		if sandboxGlobals[name] {
			vm.SignalPrimitiveError(selector, "every sandbox has its own "+name)
		}
		given[name] = e.Value
	}
	return given
}

// forkSandboxed forks a block that sees the globals of a sandbox and those named.
func (v *VM) forkSandboxed(selector string, block, names Value, limits sandboxLimits, given map[string]Value) Value {
	visible := v.restrictionNames(selector, names)
	for name := range visible {
		if v.currentInterpreter().IsGlobalHidden(name) {
			v.SignalPrimitiveError(selector, "this process may not use "+name+" itself")
		}
		v.requireModule(name, "a sandbox with it")
	}
	maps.Copy(visible, sandboxGlobals)
	b := newBudget(limits, v.currentBudget())
	return v.forkIn(b, block.blockPtr(), v.restrict(visible, true, given), nil, nil)
}

func (vm *VM) registerRestrictionPrimitives() {
	c := vm.BlockClass
	c.AddMethod1(vm.Selectors, "forkRestricted:", func(v *VM, recv Value, names Value) Value {
		return v.fork(recv.blockPtr(), v.restrict(v.restrictionNames("forkRestricted:", names), false, nil), nil, nil)
	})
	c.AddMethod0(vm.Selectors, "forkSandboxed", func(v *VM, recv Value) Value {
		return v.forkSandboxed("forkSandboxed", recv, v.NewArray(0), defaultSandboxLimits, nil)
	})
	c.AddMethod1(vm.Selectors, "forkSandboxedWith:", func(v *VM, recv Value, names Value) Value {
		return v.forkSandboxed("forkSandboxedWith:", recv, names, defaultSandboxLimits, nil)
	})
	// limits: memory in bytes, processes, output in bytes, time in milliseconds
	c.AddMethod3(vm.Selectors, "primForkSandboxedWith:limits:given:", func(v *VM, recv, names, limits, given Value) Value {
		return v.forkSandboxed("fork:", recv, names, v.sandboxLimits("fork:", limits), v.givenNames("give:as:", given))
	})
	c.AddMethod0(vm.Selectors, "asGate", func(v *VM, recv Value) Value {
		bv := *recv.blockPtr()
		bv.limits = v.currentRights().and(bv.limits)
		bv.gate = v.newLeash(bv.gate)
		return makeBlockValue(&bv)
	})
	c.AddMethod0(vm.Selectors, "revoke", func(v *VM, recv Value) Value {
		gate := recv.blockPtr().gate
		if gate == nil {
			return v.SignalPrimitiveError("revoke", "only a gate can be revoked: see asGate")
		}
		return v.revoke(gate, recv)
	})
}

// sandboxLimits reads the limits that a Sandbox passes.
func (vm *VM) sandboxLimits(selector string, limits Value) sandboxLimits {
	n := vm.collectionElements(selector, limits)
	return sandboxLimits{
		memory: n[0].SmallInt(), processes: n[1].SmallInt(), output: n[2].SmallInt(),
		time: time.Duration(n[3].SmallInt()) * time.Millisecond,
	}
}

// printTo writes text for the code that runs. If that is restricted, it can not
// use characters that do things to a terminal instead of appearing on it, and
// has to pay for what it writes.
func (vm *VM) printTo(w io.Writer, text string) {
	i := vm.currentInterpreter()
	if i.rights() != nil {
		text = harmless(text)
	}
	if i.proc != nil && i.proc.budget != nil {
		i.proc.budget.print(vm, len(text))
		i.checkKilled()
	}
	io.WriteString(w, text)
}

// harmless makes control characters visible, and those that change the
// direction of text, which can make source code look like something else.
func harmless(text string) string {
	return strings.Map(func(r rune) rune {
		switch {
		case r == '\n' || r == '\t':
			return r
		case r < ' ':
			return '\u2400' + r
		case r == 0x7f:
			return '\u2421'
		case r >= 0x80 && r < 0xa0, unicode.Is(unicode.Bidi_Control, r):
			return unicode.ReplacementChar
		}
		return r
	}, text)
}
