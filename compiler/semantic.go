package compiler

import "fmt"

// Warning is advice about source code: something that compiles but will most
// likely fail when it runs.
type Warning struct {
	Pos     Position
	Message string
	Name    string // that is not defined, if it is about that
}

func (w Warning) String() string {
	return fmt.Sprintf("line %d, column %d: %s", w.Pos.Line, w.Pos.Column, w.Message)
}

// Scope tells Analyze what the code around a method defines. A nil function
// skips the check that needs it.
type Scope struct {
	InstVars   []string
	IsGlobal   func(name string) bool // classes, class variables, globals
	IsSelector func(name string) bool // some class or trait has such a method
}

// Analyze looks for names that nothing defines, messages that nothing
// understands, and statements that are never reached.
func Analyze(method *MethodDef, scope Scope) []Warning {
	a := &analyzer{scope: scope}
	a.push(scope.InstVars)
	a.analyzeBody(method.Statements, method.Parameters, method.Temps)
	return a.warnings
}

type analyzer struct {
	scope    Scope
	names    [][]string // the variables of the method and each open block
	warnings []Warning
}

func (a *analyzer) push(names ...[]string) {
	var all []string
	for _, n := range names {
		all = append(all, n...)
	}
	a.names = append(a.names, all)
}

func (a *analyzer) warn(node Node, format string, args ...any) {
	a.warnings = append(a.warnings, Warning{Pos: node.Span().Start, Message: fmt.Sprintf(format, args...)})
}

// analyzeBody checks the statements of a method or a block.
func (a *analyzer) analyzeBody(stmts []Stmt, params, temps []string) {
	a.push(params, temps)
	defer func() { a.names = a.names[:len(a.names)-1] }()

	for i, stmt := range stmts {
		if stmt == nil {
			continue
		}
		Inspect(stmt, func(n Node) bool {
			switch e := n.(type) {
			case *Variable:
				if !a.isKnown(e.Name) {
					a.warn(e, "'%s' is not defined", e.Name)
					a.warnings[len(a.warnings)-1].Name = e.Name
				}
			case *Assignment:
				if !a.isKnown(e.Variable) {
					a.warn(e, "'%s' is not defined, so this sets a global variable", e.Variable)
					a.warnings[len(a.warnings)-1].Name = e.Variable
				}
			case *UnaryMessage:
				a.checkSelector(e, e.Selector)
			case *BinaryMessage:
				a.checkSelector(e, e.Selector)
			case *KeywordMessage:
				a.checkSelector(e, e.Selector)
			case *Cascade:
				for _, m := range e.Messages {
					a.checkSelector(e, m.Selector)
					for _, then := range m.Then {
						a.checkSelector(e, then.Selector)
					}
				}
			case *Block:
				a.analyzeBody(e.Statements, e.Parameters, e.Temps)
				return false
			}
			return true
		})
		if _, isReturn := stmt.(*Return); isReturn && i < len(stmts)-1 {
			a.warn(stmts[i+1], "this is never reached: the statement before it returns")
			return
		}
	}
}

func (a *analyzer) checkSelector(node Node, selector string) {
	if a.scope.IsSelector != nil && !a.scope.IsSelector(selector) {
		a.warn(node, "no class implements '%s'", selector)
	}
}

// isKnown reports whether name is a variable in scope or a global.
func (a *analyzer) isKnown(name string) bool {
	for _, names := range a.names {
		for _, n := range names {
			if n == name {
				return true
			}
		}
	}
	return a.scope.IsGlobal == nil || a.scope.IsGlobal(name)
}
