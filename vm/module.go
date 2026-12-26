package vm

import (
	"fmt"
	"slices"
	"strings"
)

// Module is a dependency of the program, and what the program lets it use. Its
// code can name its own classes, those of its own dependencies, and what
// computes without reaching the world outside: what a sandbox has. The rest has
// to be given to it, in maggie.toml or as an object.
//
// This is about the code that asks, not about whom it works for: a block that
// the program passes to a dependency can do what the program can.
type Module struct {
	Name       string   `cbor:"1,keyasint"`
	Uses       []string `cbor:"2,keyasint,omitempty"` // classes and namespaces
	Namespaces []string `cbor:"3,keyasint,omitempty"` // its own, and of its dependencies
}

// Hides reports whether the module may not name a class, or another global.
func (m *Module) Hides(name string) bool {
	in := func(space string) bool { return name == space || strings.HasPrefix(name, space+"::") }
	return m != nil && (name == "Compiler" || !sandboxGlobals[name]) &&
		!slices.ContainsFunc(m.Uses, in) && !slices.ContainsFunc(m.Namespaces, in)
}

// HowToAllow says what to do about a name that is hidden.
func (m *Module) HowToAllow(names ...string) string {
	return fmt.Sprintf("if it should, give %s uses = [%q] under [dependencies] in maggie.toml", m.Name, strings.Join(names, `", "`))
}

// SetOrigin says which module a method comes from, or nil if it is part of the
// program itself. A program's method in a class of the library is still its own.
func (m *CompiledMethod) SetOrigin(module *Module) {
	m.module = module
	m.added = m.class != nil && m.class.Library
}

// IsLibrary reports whether the method comes with Maggie.
func (m *CompiledMethod) IsLibrary() bool {
	return m.class != nil && m.class.Library && !m.added
}

// innermostOutsideLibrary answers the index of the frame for which the library
// works now, or -1, and its method.
func (i *Interpreter) innermostOutsideLibrary() (int, *CompiledMethod) {
	for j := i.fp; j >= 0; j-- {
		f := &i.frames[j]
		m := f.Method
		if f.Block != nil {
			m = f.HomeMethod
		}
		if m == nil || !m.IsLibrary() {
			return j, m
		}
	}
	return -1, nil
}

// currentModule answers the dependency whose code runs, or nil if it is the
// program's own.
func (vm *VM) currentModule() *Module {
	if _, m := vm.currentInterpreter().innermostOutsideLibrary(); m != nil {
		return m.module
	}
	return nil
}

// requireModule signals RestrictedGlobal if the code that runs is that of a
// dependency which may not use a global.
func (vm *VM) requireModule(name, what string) {
	if m := vm.currentModule(); m.Hides(name) {
		vm.record("global", name, nil, false)
		vm.signalException(vm.RestrictedGlobalClass, vm.registry.NewStringValue(fmt.Sprintf(
			"%s needs %s, which the dependency %s may not use; %s", what, name, m.Name, m.HowToAllow(name))))
	}
}

// refuseReflection signals RestrictedGlobal for a primitive that gets at what an
// object keeps for itself, or changes what classes do, if restricted code runs,
// or that of a dependency that may not use the Compiler.
func (vm *VM) refuseReflection(what string) {
	vm.refuseRestricted(what)
	vm.requireModule("Compiler", what)
}
