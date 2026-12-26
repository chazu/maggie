package types

import (
	"fmt"
	"strings"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/vm"
)

// Diagnostic represents a type checking warning or error.
type Diagnostic struct {
	Kind    string // "type" or "effect"
	Path    string // empty if the source did not come from a file
	Pos     compiler.Position
	Message string
}

func (d Diagnostic) String() string {
	if d.Path != "" {
		return fmt.Sprintf("%s:%d:%d: %s", d.Path, d.Pos.Line, d.Pos.Column, d.Message)
	}
	return fmt.Sprintf("line %d, col %d: %s", d.Pos.Line, d.Pos.Column, d.Message)
}

// Checker performs structural type checking on Maggie ASTs.
// It produces diagnostics (warnings) but never blocks compilation.
type Checker struct {
	Protocols   *ProtocolRegistry
	ReturnTypes *ReturnTypeTable
	VM          *vm.VM
	Verbose     bool
	Diagnostics []Diagnostic
	Path        string // the file being checked, for Diagnostics

	program   *program
	namespace string   // namespace of the file being checked
	imports   []string // imports of the file being checked
}

// NewChecker creates a type checker with the given VM for class lookups.
func NewChecker(vmInst *vm.VM) *Checker {
	c := &Checker{
		Protocols:   NewProtocolRegistry(),
		ReturnTypes: NewReturnTypeTable(),
		VM:          vmInst,
		program:     newProgram(),
	}
	selectors, _ := vmInst.ImplementedSelectors()
	c.program.undescribed = func(selector string) bool { return selectors[selector] }
	return c
}

// CheckSourceFile checks all definitions in a source file.
func (c *Checker) CheckSourceFile(sf *compiler.SourceFile) {
	c.DeclareTypes(sf)
	c.namespace = sourceNamespace(sf)
	c.imports = sourceImports(sf)

	// Check class definitions
	for _, classDef := range sf.Classes {
		c.checkClassDef(classDef)
	}
	// Check trait methods and extension methods, which were previously skipped
	// entirely — so a bad annotation in a trait or extension method went
	// unreported.
	for _, traitDef := range sf.Traits {
		for _, method := range traitDef.Methods {
			c.checkMethodDef(method, qualifyName(c.namespace, traitDef.Name), false)
		}
	}
	for _, method := range sf.Methods {
		c.checkMethodDef(method, "", false)
	}
	if sf.Script != nil {
		c.checkMethodDef(sf.Script, "UndefinedObject", false)
	}
}

// checkClassDef checks a class definition's methods.
func (c *Checker) checkClassDef(classDef *compiler.ClassDef) {
	className := qualifyName(c.namespace, classDef.Name)
	for _, method := range classDef.Methods {
		c.checkMethodDef(method, className, false)
	}
	for _, method := range classDef.ClassMethods {
		c.checkMethodDef(method, className, true)
	}
}

// checkMethodDef checks a single method definition.
// className is the (qualified) class name; classSide is true for class
// methods, where self is the class rather than an instance.
func (c *Checker) checkMethodDef(method *compiler.MethodDef, className string, classSide bool) {
	// Check that parameter types reference known types/protocols
	for i, paramType := range method.ParamTypes {
		if paramType != nil {
			c.checkTypeExists(paramType, method.Parameters[i])
		}
	}

	// Check that return type references a known type/protocol
	if method.ReturnType != nil {
		c.checkTypeExists(method.ReturnType, "return type")
	}

	// Check that temp types reference known types/protocols
	for i, tempType := range method.TempTypes {
		if tempType != nil {
			c.checkTypeExists(tempType, method.Temps[i])
		}
	}

	// Validate effect annotation names
	for _, eff := range method.Effects {
		if eff != nil && !IsValidEffect(eff.Name) {
			c.report("effect", eff.SpanVal.Start, "unknown effect <%s>: there are IO, Network, Process, State and Pure", eff.Name)
		}
	}

	// Run type inference on the method body (skip primitive stubs)
	if !method.IsPrimitiveStub && len(method.Statements) > 0 {
		inferrer := c.inferrer(c.namespace, c.imports)
		_, diags := inferrer.inferMethod(className, classSide, method)
		for _, d := range diags {
			c.addDiagnostic(d.Pos, d.Message)
		}
		if len(method.Effects) > 0 {
			c.checkEffects(className, classSide, method)
		}
	}
}

// inferrer answers an inferrer for the methods of a file.
func (c *Checker) inferrer(namespace string, imports []string) *Inferrer {
	return &Inferrer{ReturnTypes: c.ReturnTypes, Protocols: c.Protocols, VM: c.VM, Verbose: c.Verbose,
		program: c.program, namespace: namespace, imports: imports}
}

// builtinTypes are type names that are always valid, even if no class with
// that exact name exists. These cover common Smalltalk type vocabulary.
var builtinTypes = map[string]bool{
	"Dynamic": true, "Self": true, "Object": true,
	"Integer": true, "Number": true, "Boolean": true,
	"String": true, "Symbol": true, "Float": true,
	"Array": true, "Dictionary": true, "Block": true,
	"Character": true, "Nil": true,
}

// checkTypeExists verifies that a type name refers to a known class or protocol.
func (c *Checker) checkTypeExists(typeExpr *compiler.TypeExpr, context string) {
	name := typeExpr.Name

	// Built-in types are always valid
	if builtinTypes[name] {
		return
	}

	// Check protocols
	if c.Protocols.Lookup(name) != nil {
		return
	}

	// Check classes/traits defined in the sources being checked
	if c.program.find(name, c.namespace, c.imports) != nil {
		return
	}

	// Check VM classes (namespace/import aware, falling back to the bare name)
	if c.VM != nil && c.VM.Classes.LookupWithImports(name, c.namespace, c.imports) != nil {
		return
	}

	c.addDiagnostic(typeExpr.SpanVal.Start,
		fmt.Sprintf("unknown type <%s> in %s", name, context))
}

// CheckProtocolSatisfaction verifies that a class satisfies a protocol.
func (c *Checker) CheckProtocolSatisfaction(className string, protocolName string) {
	protocol := c.Protocols.Lookup(protocolName)
	if protocol == nil {
		return // Unknown protocol — already reported by checkTypeExists
	}

	if c.VM == nil {
		return
	}

	class := c.VM.Classes.Lookup(className)
	if class == nil {
		return // Unknown class — not our job to report
	}

	if !Satisfies(class, protocol, c.VM.Selectors) {
		c.addDiagnostic(compiler.Position{},
			fmt.Sprintf("class %s does not satisfy protocol %s", className, protocolName))

		// Report which methods are missing
		for selector := range protocol.Methods {
			selectorID := c.VM.Selectors.Intern(selector)
			if class.VTable == nil || class.VTable.Lookup(selectorID) == nil {
				c.addDiagnostic(compiler.Position{},
					fmt.Sprintf("  missing method: %s", selector))
			}
		}
	}
}

func (c *Checker) addDiagnostic(pos compiler.Position, message string) {
	c.report("type", pos, "%s", message)
}

func (c *Checker) report(kind string, pos compiler.Position, format string, args ...any) {
	c.Diagnostics = append(c.Diagnostics, Diagnostic{Kind: kind, Path: c.Path, Pos: pos, Message: fmt.Sprintf(format, args...)})
}

// DeclareTypes makes the classes, traits and protocols of a file known. A tool
// that checks several files declares all of them before it checks one, since
// what a method does depends on those it calls. CheckSourceFile also declares
// its own file.
func (c *Checker) DeclareTypes(sf *compiler.SourceFile) {
	c.program.add(sf, false)
	for _, protoDef := range sf.Protocols {
		c.Protocols.RegisterFromAST(protoDef)
	}
}

// sourceNamespace returns the file's `namespace:` declaration, or "".
func sourceNamespace(sf *compiler.SourceFile) string {
	if sf.Namespace == nil {
		return ""
	}
	return sf.Namespace.Name
}

// sourceImports returns the file's `import:` paths.
func sourceImports(sf *compiler.SourceFile) []string {
	var imports []string
	for _, imp := range sf.Imports {
		imports = append(imports, imp.Path)
	}
	return imports
}

// qualifyName prefixes name with namespace (Ns::Name) unless there is no
// namespace or the name is already qualified.
func qualifyName(namespace, name string) string {
	if namespace == "" || name == "" || strings.Contains(name, "::") {
		return name
	}
	return namespace + "::" + name
}
