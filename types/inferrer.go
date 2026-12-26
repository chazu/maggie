package types

import (
	"fmt"
	"slices"
	"strings"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/vm"
)

// Inferrer performs forward type inference on method bodies.
// It walks statements in order, tracking variable types via TypeEnv
// and looking up message send return types via ReturnTypeTable.
//
// The inferrer produces warnings (Diagnostic) but never errors.
// Dynamic is the escape hatch -- untyped code gets no warnings.
type Inferrer struct {
	ReturnTypes *ReturnTypeTable
	Protocols   *ProtocolRegistry
	VM          *vm.VM
	Verbose     bool

	program *program

	className   string          // class being checked (qualified)
	classSide   bool            // checking a class-side method
	namespace   string          // namespace of the file being checked
	imports     []string        // imports of the file being checked
	diagnostics []Diagnostic    // collected during inference
	sends       []send          // what the method does, for its effects
	locals      map[string]bool // parameters and temps of the method
	declared    map[string]bool // variables with a type annotation, which holds whatever they are assigned
	assigned    assignments
}

// NewInferrer creates an inferrer with the given dependencies.
func NewInferrer(rt *ReturnTypeTable, protocols *ProtocolRegistry, vmInst *vm.VM, verbose bool) *Inferrer {
	return &Inferrer{
		ReturnTypes: rt,
		Protocols:   protocols,
		VM:          vmInst,
		Verbose:     verbose,
		program:     newProgram(),
	}
}

// SetNamespace sets the namespace and imports used to resolve class names
// (e.g. `Command` inside `namespace: 'Cli'` is `Cli::Command`).
func (inf *Inferrer) SetNamespace(namespace string, imports []string) {
	inf.namespace = namespace
	inf.imports = imports
}

// classSideSuffix marks the class-side (metaclass) type of a class:
// "Foo class" is the type of the class object Foo itself.
const classSideSuffix = " class"

// ClassSideName returns the name of the class-side type of className.
// Class-side return types and effects are keyed under this name.
func ClassSideName(className string) string { return className + classSideSuffix }

// splitClassSide reports whether name is a class-side type name and returns
// the underlying class name.
func splitClassSide(name string) (string, bool) {
	if base, ok := strings.CutSuffix(name, classSideSuffix); ok {
		return base, true
	}
	return name, false
}

// InferMethod performs type inference on an instance-side method body.
// Returns the inferred return type and any diagnostics generated.
func (inf *Inferrer) InferMethod(className string, md *compiler.MethodDef) (MaggieType, []Diagnostic) {
	return inf.inferMethod(className, false, md)
}

// InferClassMethod performs type inference on a class-side method body, where
// self is the class object rather than an instance.
func (inf *Inferrer) InferClassMethod(className string, md *compiler.MethodDef) (MaggieType, []Diagnostic) {
	return inf.inferMethod(className, true, md)
}

// selfType is the type of self in the method being checked.
func (inf *Inferrer) selfType() *NamedType {
	if inf.classSide {
		return &NamedType{Name: ClassSideName(inf.className)}
	}
	return &NamedType{Name: inf.className}
}

func (inf *Inferrer) inferMethod(className string, classSide bool, md *compiler.MethodDef) (MaggieType, []Diagnostic) {
	inf.className = className
	inf.classSide = classSide
	inf.diagnostics = nil
	inf.sends = nil
	inf.locals = make(map[string]bool)
	inf.declared = make(map[string]bool)
	inf.assigned = findAssignments(md)
	for _, p := range md.Parameters {
		inf.locals[p] = true
	}
	for _, t := range md.Temps {
		inf.locals[t] = true
	}

	env := NewTypeEnv(nil)

	// Bind self
	env.Set("self", inf.selfType())

	// Bind the instance variables that have annotations
	if !classSide {
		inf.program.eachInstVarType(inf.program.classes[className], func(name string, t MaggieType) {
			env.Set(name, t)
			inf.declared[name] = true
		})
	}

	// Bind parameters from annotations (or Dynamic if untyped)
	for i, paramName := range md.Parameters {
		if i < len(md.ParamTypes) && md.ParamTypes[i] != nil {
			env.Set(paramName, typeExprToType(md.ParamTypes[i]))
		} else {
			env.Set(paramName, &DynamicType{})
		}
	}

	// Bind temps from annotations (or leave unbound for first-assignment typing)
	for i, tempName := range md.Temps {
		if i < len(md.TempTypes) && md.TempTypes[i] != nil {
			env.Set(tempName, typeExprToType(md.TempTypes[i]))
			inf.declared[tempName] = true
		}
		// Untyped temps are left unbound -- first assignment sets their type
	}

	// Walk statements, tracking the last return type
	var lastReturnType MaggieType
	for _, stmt := range md.Statements {
		switch s := stmt.(type) {
		case *compiler.ExprStmt:
			inf.inferExpr(env, s.Expr)
		case *compiler.Return:
			lastReturnType = inf.inferExpr(env, s.Value)
		}
	}

	// Check inferred return vs declared return type
	if md.ReturnType != nil && lastReturnType != nil {
		declared := typeExprToType(md.ReturnType)
		if !inf.isAssignable(lastReturnType, declared) {
			inf.addDiagnostic(md.SpanVal.Start,
				fmt.Sprintf("inferred return type %s is not assignable to declared %s",
					lastReturnType.String(), declared.String()))
		}
	}

	if lastReturnType == nil {
		lastReturnType = &DynamicType{}
	}

	diags := inf.diagnostics
	inf.diagnostics = nil
	return lastReturnType, diags
}

// inferExpr infers the type of an expression, updating the TypeEnv
// for assignments.
func (inf *Inferrer) inferExpr(env *TypeEnv, expr compiler.Expr) MaggieType {
	switch e := expr.(type) {
	case *compiler.IntLiteral:
		return &NamedType{Name: "SmallInteger"}
	case *compiler.FloatLiteral:
		return &NamedType{Name: "Float"}
	case *compiler.StringLiteral:
		return &NamedType{Name: "String"}
	case *compiler.SymbolLiteral:
		return &NamedType{Name: "Symbol"}
	case *compiler.CharLiteral:
		return &NamedType{Name: "Character"}
	case *compiler.NilLiteral:
		return &NamedType{Name: "UndefinedObject"}
	case *compiler.TrueLiteral:
		return &NamedType{Name: "Boolean"}
	case *compiler.FalseLiteral:
		return &NamedType{Name: "Boolean"}
	case *compiler.ArrayLiteral:
		// ArrayLiteral elements are compile-time literals (no sends), so no
		// traversal needed.
		return &NamedType{Name: "Array"}
	case *compiler.DynamicArray:
		// Dynamic-array elements are arbitrary expressions ({ File readAll: p })
		// — infer each so their effects are counted.
		for _, el := range e.Elements {
			inf.inferExpr(env, el)
		}
		return &NamedType{Name: "Array"}
	case *compiler.DictionaryLiteral:
		for _, k := range e.Keys {
			inf.inferExpr(env, k)
		}
		for _, v := range e.Values {
			inf.inferExpr(env, v)
		}
		return &NamedType{Name: "Dictionary"}
	case *compiler.Self:
		return inf.selfType()
	case *compiler.Super:
		return inf.selfType() // sendTo knows better where the message goes
	case *compiler.ThisContext:
		return &DynamicType{}
	case *compiler.Variable:
		t, ok := env.Lookup(e.Name)
		switch {
		case ok && !inf.declared[e.Name] && (inf.assigned.inBlock[e.Name] || env.parent != nil && inf.assigned.count[e.Name] > 1):
			return &DynamicType{} // it depends on when the block runs
		case ok:
			return t
		case inf.isOwn(e.Name):
			return &DynamicType{}
		}
		if c := inf.program.find(e.Name, inf.namespace, inf.imports); c != nil && !c.isTrait {
			return &NamedType{Name: ClassSideName(c.name), exact: true}
		}
		return &DynamicType{}
	case *compiler.Assignment:
		valType := inf.inferExpr(env, e.Value)
		if inf.declared[e.Variable] {
			if t, _ := env.Lookup(e.Variable); !inf.isAssignable(valType, t) {
				inf.addDiagnostic(e.SpanVal.Start, fmt.Sprintf("%s is declared %s but is assigned a %s", e.Variable, t, valType))
			}
			return valType
		}
		if _, known := env.Lookup(e.Variable); !known && !inf.isOwn(e.Variable) {
			inf.sends = append(inf.sends, send{pos: e.SpanVal.Start, effect: EffectState,
				what: "assigning " + e.Variable + ", which is not its own variable,"})
			return valType
		}
		env.Set(e.Variable, valType)
		return valType
	case *compiler.UnaryMessage:
		recvType := inf.inferExpr(env, e.Receiver)
		return inf.sendTo(e.Receiver, recvType, e.Selector, nil, e.SpanVal.Start)
	case *compiler.BinaryMessage:
		recvType := inf.inferExpr(env, e.Receiver)
		// The argument must be inferred too, or effects/assignments inside it
		// (e.g. `x + (File readAll: p)`) are invisible — unsound effect inference.
		inf.inferExpr(env, e.Argument)
		return inf.sendTo(e.Receiver, recvType, e.Selector, nil, e.SpanVal.Start)
	case *compiler.KeywordMessage:
		recvType := inf.inferExpr(env, e.Receiver)
		for _, arg := range e.Arguments {
			inf.inferExpr(env, arg)
		}
		return inf.sendTo(e.Receiver, recvType, e.Selector, e.Arguments, e.SpanVal.Start)
	case *compiler.Cascade:
		recvType := inf.inferExpr(env, e.Receiver)
		// Infer each cascaded message's arguments too (they were skipped
		// entirely, hiding their effects).
		// A cascade answers its last message's result; each part's chain
		// sends its later messages to the previous result.
		result := recvType
		for _, msg := range e.Messages {
			for _, arg := range msg.Arguments {
				inf.inferExpr(env, arg)
			}
			result = inf.sendTo(e.Receiver, recvType, msg.Selector, msg.Arguments, e.SpanVal.Start)
			for _, next := range msg.Then {
				for _, arg := range next.Arguments {
					inf.inferExpr(env, arg)
				}
				result = inf.sendTo(nil, result, next.Selector, next.Arguments, e.SpanVal.Start)
			}
		}
		return result
	case *compiler.Block:
		// Walk block body for effect inference (blocks may contain effectful code)
		blockEnv := NewTypeEnv(env)
		for _, param := range e.Parameters {
			blockEnv.Set(param, &DynamicType{})
		}
		for _, temp := range e.Temps {
			blockEnv.Set(temp, &DynamicType{})
		}
		for _, stmt := range e.Statements {
			switch s := stmt.(type) {
			case *compiler.ExprStmt:
				inf.inferExpr(blockEnv, s.Expr)
			case *compiler.Return:
				inf.inferExpr(blockEnv, s.Value)
			}
		}
		return &NamedType{Name: "Block"}
	default:
		return &DynamicType{}
	}
}

// inferSend looks up the return type for a message send on a known receiver type.
// If the receiver type is Dynamic, returns Dynamic with no warning.
// If the class doesn't respond to the selector, emits a warning.
func (inf *Inferrer) inferSend(recvType MaggieType, selector string, pos compiler.Position) MaggieType {
	if IsDynamic(recvType) {
		return &DynamicType{}
	}

	className := inf.resolveTypeName(recvType)
	if className == "" {
		return &DynamicType{}
	}
	// A class-side receiver ("Foo class") dispatches through Foo's
	// ClassVTable; its return types/effects are keyed by the class-side name.
	baseName, classSide := splitClassSide(className)

	// Look up return type in the table (direct class match)
	if retType, ok := inf.ReturnTypes.Lookup(className, selector); ok {
		if _, isSelf := retType.(*SelfType); isSelf {
			return recvType
		}
		return retType
	}

	// Then what its source declares
	if c := inf.program.find(baseName, inf.namespace, inf.imports); c != nil {
		if m, _ := inf.program.lookup(c, classSide, selector); m != nil {
			return inf.answerOf(m, c, classSide, recvType)
		}
		if len(inf.program.overriding(c, classSide, selector)) > 0 {
			return &DynamicType{} // the receiver may be of a subclass
		}
	}

	// Check if the class actually has this method via the VM
	if inf.VM != nil {
		class := inf.lookupClass(baseName)
		if class != nil {
			vt := class.VTable
			if classSide {
				vt = class.ClassVTable
			}
			selectorID := inf.VM.Selectors.Lookup(selector)
			hasMethod := false
			if selectorID >= 0 {
				if vt != nil && vt.Lookup(selectorID) != nil {
					hasMethod = true
				}
			}
			if !hasMethod {
				// Check if inherited from Object (common methods)
				if retType, ok := inf.ReturnTypes.Lookup("Object", selector); ok {
					if _, isSelf := retType.(*SelfType); isSelf {
						return recvType
					}
					return retType
				}
				// An Object could be anything, and a Class any class, so
				// neither says what the receiver does not understand.
				if className != "Object" && className != "Class" {
					inf.addDiagnostic(pos,
						fmt.Sprintf("%s does not understand #%s", className, selector))
				}
			}
			// Class exists but method has no return type info -> Dynamic
			return &DynamicType{}
		}
	}

	// Class not in VM -- fall back to Object entries in the return type table
	if retType, ok := inf.ReturnTypes.Lookup("Object", selector); ok {
		if _, isSelf := retType.(*SelfType); isSelf {
			return recvType
		}
		return retType
	}

	return &DynamicType{}
}

// answerOf answers the type of what a method answers, when it is sent to a
// receiver of class c.
func (inf *Inferrer) answerOf(m *methodInfo, c *classInfo, classSide bool, recv MaggieType) MaggieType {
	exact := false
	if named, ok := recv.(*NamedType); ok {
		exact = named.exact
	}
	switch {
	case m.def.Selector == "class" && m.library:
		return &NamedType{Name: ClassSideName(c.name), exact: exact && !classSide}
	case (m.def.Selector == "new" || m.def.Selector == "basicNew") && classSide && m.owner.name == "Object":
		return &NamedType{Name: c.name, exact: exact}
	case m.def.ReturnType != nil:
		t := typeExprToType(m.def.ReturnType)
		if _, isSelf := t.(*SelfType); isSelf {
			return recv
		}
		if named, ok := t.(*NamedType); ok { // what the name means where the method is
			if found := inf.program.find(named.Name, m.namespace, m.imports); found != nil {
				return &NamedType{Name: found.name}
			}
		}
		return t
	}
	return &DynamicType{}
}

// isOwn answers whether name is a variable of the method or of its object.
func (inf *Inferrer) isOwn(name string) bool {
	if inf.locals[name] {
		return true
	}
	c := inf.program.classes[inf.className]
	return c != nil && !inf.classSide && inf.program.hasInstVar(c, name)
}

// sendTo infers a message whose receiver is the value of an expression, and
// notes it as something that the method does.
func (inf *Inferrer) sendTo(to compiler.Expr, recvType MaggieType, selector string, args []compiler.Expr, pos compiler.Position) MaggieType {
	s := send{pos: pos, selector: selector}
	s.receiver, s.effect, s.what = inf.receiverOf(recvType, selector)
	if _, isSuper := to.(*compiler.Super); isSuper {
		s.receiver = receiver{}
		if c := inf.program.classes[inf.className]; c != nil && !c.isTrait {
			s.receiver = receiver{class: inf.program.parent(c), classSide: inf.classSide, exact: true}
		}
	}
	if strings.HasPrefix(selector, "perform:") && len(args) > 0 {
		if symbol, ok := args[0].(*compiler.SymbolLiteral); ok {
			s.selector = symbol.Value
		} else {
			s.effect, s.may = anyEffect, true
			s.what = selector + " with a selector that is not a literal"
		}
	}
	inf.sends = append(inf.sends, s)
	return inf.inferSend(recvType, selector, pos)
}

// receiverOf answers what a type says about where a message goes, or if it is
// a protocol that declares the effect of the message, that effect.
func (inf *Inferrer) receiverOf(t MaggieType, selector string) (r receiver, eff Effect, what string) {
	name := inf.resolveTypeName(t)
	if IsDynamic(t) || name == "" || name == "Object" || name == "Class" {
		return receiver{}, EffectNone, ""
	}
	base, classSide := splitClassSide(name)
	if protocol := inf.Protocols.Lookup(base); protocol != nil && !classSide {
		if sig := protocol.Methods[selector]; sig != nil && sig.Effects != EffectNone {
			return receiver{}, sig.Effects &^ EffectPure, base + ">>" + selector
		}
		return receiver{}, EffectNone, ""
	}
	c := inf.program.find(base, inf.namespace, inf.imports)
	if c == nil {
		return receiver{}, EffectNone, ""
	}
	named, ok := t.(*NamedType)
	return receiver{class: c, classSide: classSide, exact: ok && named.exact}, EffectNone, ""
}

// assignments is where a method assigns its variables, by name.
type assignments struct {
	count   map[string]int
	inBlock map[string]bool // assigned in a block inside the one that declares it
}

func findAssignments(md *compiler.MethodDef) assignments {
	out := assignments{count: map[string]int{}, inBlock: map[string]bool{}}
	compiler.WalkMethod(assignmentFinder{&out, nil}, md)
	return out
}

// assignmentFinder visits the code of a block, or with none, of a method.
type assignmentFinder struct {
	found *assignments
	block *compiler.Block
}

func (f assignmentFinder) Visit(node compiler.Node) compiler.Visitor {
	switch n := node.(type) {
	case *compiler.Block:
		return assignmentFinder{f.found, n}
	case *compiler.Assignment:
		f.found.count[n.Variable]++
		if f.block != nil && !slices.Contains(f.block.Temps, n.Variable) {
			f.found.inBlock[n.Variable] = true
		}
	}
	return f
}

// resolveTypeName extracts the class name from a MaggieType.
func (inf *Inferrer) resolveTypeName(t MaggieType) string {
	switch v := t.(type) {
	case *NamedType:
		return v.Name
	case *SelfType:
		return inf.selfType().Name
	default:
		return ""
	}
}

// lookupClass resolves a class name to a VM class, honoring the current
// namespace and imports and falling back to the bare name.
func (inf *Inferrer) lookupClass(name string) *vm.Class {
	if inf.VM == nil || name == "" {
		return nil
	}
	return inf.VM.Classes.LookupWithImports(name, inf.namespace, inf.imports)
}

// isAssignable reports whether a value of type from may be returned where
// type to is declared: Dynamic either way, nil to anything, anything to
// Object, SmallInteger/BigInteger to Integer, a class to its superclasses,
// and a class to a protocol it satisfies. A value that is only known to be of a
// superclass of to may be of to. When the relationship cannot be
// determined (a class neither loaded nor defined in the checked sources)
// the value is accepted — the checker only warns on what it can prove.
func (inf *Inferrer) isAssignable(from, to MaggieType) bool {
	if IsDynamic(from) || IsDynamic(to) {
		return true
	}
	fromName := inf.resolveTypeName(from)
	toName := inf.resolveTypeName(to)
	if fromName == "" || toName == "" {
		return true
	}
	if fromName == "UndefinedObject" || toName == "Object" {
		return true
	}
	if protocol := inf.Protocols.Lookup(toName); protocol != nil {
		if _, classSide := splitClassSide(fromName); classSide || inf.VM == nil {
			return true
		}
		if class := inf.lookupClass(fromName); class != nil {
			return Satisfies(class, protocol, inf.VM.Selectors)
		}
		return true
	}
	fromBase, fromSide := splitClassSide(fromName)
	toBase, toSide := splitClassSide(toName)
	if fromSide != toSide {
		return fromSide && toBase == "Class"
	}
	if named, ok := from.(*NamedType); ok && !named.exact && inf.isSubclassName(toBase, fromBase) {
		return true // it may be of the subclass
	}
	return inf.isSubclassName(fromBase, toBase)
}

// isSubclassName walks from's superclass chain looking for to. Of a class that
// is not known, it answers true: the checker only warns on what it can prove.
func (inf *Inferrer) isSubclassName(from, to string) bool {
	if inf.sameClassName(from, to) {
		return true
	}
	p := inf.program
	target := p.find(to, inf.namespace, inf.imports)
	seen := make(map[*classInfo]bool)
	for c := p.find(from, inf.namespace, inf.imports); c != nil && !seen[c]; c = p.parent(c) {
		seen[c] = true
		if c == target || target != nil && target.isTrait && slices.ContainsFunc(c.traits, func(name string) bool {
			return p.find(name, c.namespace, c.imports) == target
		}) {
			return true
		}
		if c.name == "Object" {
			return false
		}
	}
	return true
}

// sameClassName reports whether a and b name the same class, allowing one
// to be namespace-qualified and the other not.
func (inf *Inferrer) sameClassName(a, b string) bool {
	if a == b || qualifyName(inf.namespace, a) == qualifyName(inf.namespace, b) {
		return true
	}
	ca, cb := inf.program.find(a, inf.namespace, inf.imports), inf.program.find(b, inf.namespace, inf.imports)
	return ca != nil && ca == cb
}

func (inf *Inferrer) addDiagnostic(pos compiler.Position, message string) {
	inf.diagnostics = append(inf.diagnostics, Diagnostic{Kind: "type", Pos: pos, Message: message})
}
