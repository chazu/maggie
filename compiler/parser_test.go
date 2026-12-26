package compiler

import (
	"fmt"
	"slices"
	"strings"
	"testing"
)

func TestParserLiterals(t *testing.T) {
	tests := []struct {
		input string
		check func(Expr) bool
		desc  string
	}{
		{"42", func(e Expr) bool { return e.(*IntLiteral).Value == 42 }, "integer"},
		{"-5", func(e Expr) bool { return e.(*IntLiteral).Value == -5 }, "negative integer"},
		{"3.14", func(e Expr) bool { return e.(*FloatLiteral).Value == 3.14 }, "float"},
		{"'hello'", func(e Expr) bool { return e.(*StringLiteral).Value == "hello" }, "string"},
		{"#foo", func(e Expr) bool { return e.(*SymbolLiteral).Value == "foo" }, "symbol"},
		{"$a", func(e Expr) bool { return e.(*CharLiteral).Value == 'a' }, "character"},
	}

	for _, tc := range tests {
		p := NewParser(tc.input)
		expr := p.ParseExpression()
		if len(p.Errors()) > 0 {
			t.Errorf("%s: parse errors: %v", tc.desc, p.Errors())
			continue
		}
		if expr == nil {
			t.Errorf("%s: nil expression", tc.desc)
			continue
		}
		if !tc.check(expr) {
			t.Errorf("%s: check failed for %q", tc.desc, tc.input)
		}
	}
}

func TestParserVariables(t *testing.T) {
	tests := []struct {
		input string
		name  string
	}{
		{"foo", "foo"},
		{"self", ""},  // Self is its own type
		{"super", ""}, // Super is its own type
		{"nil", ""},   // NilLiteral is its own type
		{"true", ""},  // TrueLiteral is its own type
		{"false", ""}, // FalseLiteral is its own type
	}

	for _, tc := range tests {
		p := NewParser(tc.input)
		expr := p.ParseExpression()
		if len(p.Errors()) > 0 {
			t.Errorf("parse %q: errors: %v", tc.input, p.Errors())
			continue
		}

		switch tc.input {
		case "self":
			if _, ok := expr.(*Self); !ok {
				t.Errorf("parse %q: expected Self, got %T", tc.input, expr)
			}
		case "super":
			if _, ok := expr.(*Super); !ok {
				t.Errorf("parse %q: expected Super, got %T", tc.input, expr)
			}
		case "nil":
			if _, ok := expr.(*NilLiteral); !ok {
				t.Errorf("parse %q: expected NilLiteral, got %T", tc.input, expr)
			}
		case "true":
			if _, ok := expr.(*TrueLiteral); !ok {
				t.Errorf("parse %q: expected TrueLiteral, got %T", tc.input, expr)
			}
		case "false":
			if _, ok := expr.(*FalseLiteral); !ok {
				t.Errorf("parse %q: expected FalseLiteral, got %T", tc.input, expr)
			}
		default:
			v, ok := expr.(*Variable)
			if !ok {
				t.Errorf("parse %q: expected Variable, got %T", tc.input, expr)
				continue
			}
			if v.Name != tc.name {
				t.Errorf("parse %q: name = %q, want %q", tc.input, v.Name, tc.name)
			}
		}
	}
}

func TestParserUnaryMessage(t *testing.T) {
	input := "obj foo"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	msg, ok := expr.(*UnaryMessage)
	if !ok {
		t.Fatalf("expected UnaryMessage, got %T", expr)
	}
	if msg.Selector != "foo" {
		t.Errorf("selector = %q, want %q", msg.Selector, "foo")
	}

	recv, ok := msg.Receiver.(*Variable)
	if !ok {
		t.Fatalf("receiver: expected Variable, got %T", msg.Receiver)
	}
	if recv.Name != "obj" {
		t.Errorf("receiver name = %q, want %q", recv.Name, "obj")
	}
}

func TestParserUnaryChain(t *testing.T) {
	input := "obj foo bar baz"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	// Should be ((obj foo) bar) baz
	msg, ok := expr.(*UnaryMessage)
	if !ok {
		t.Fatalf("expected UnaryMessage, got %T", expr)
	}
	if msg.Selector != "baz" {
		t.Errorf("outer selector = %q, want %q", msg.Selector, "baz")
	}

	msg2, ok := msg.Receiver.(*UnaryMessage)
	if !ok {
		t.Fatalf("expected UnaryMessage, got %T", msg.Receiver)
	}
	if msg2.Selector != "bar" {
		t.Errorf("middle selector = %q, want %q", msg2.Selector, "bar")
	}
}

func TestParserBinaryMessage(t *testing.T) {
	input := "1 + 2"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	msg, ok := expr.(*BinaryMessage)
	if !ok {
		t.Fatalf("expected BinaryMessage, got %T", expr)
	}
	if msg.Selector != "+" {
		t.Errorf("selector = %q, want %q", msg.Selector, "+")
	}

	recv, ok := msg.Receiver.(*IntLiteral)
	if !ok || recv.Value != 1 {
		t.Errorf("receiver = %v, want 1", msg.Receiver)
	}

	arg, ok := msg.Argument.(*IntLiteral)
	if !ok || arg.Value != 2 {
		t.Errorf("argument = %v, want 2", msg.Argument)
	}
}

func TestParserBinaryChain(t *testing.T) {
	input := "1 + 2 * 3"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	// Smalltalk: left associative, so ((1 + 2) * 3)
	msg, ok := expr.(*BinaryMessage)
	if !ok {
		t.Fatalf("expected BinaryMessage, got %T", expr)
	}
	if msg.Selector != "*" {
		t.Errorf("outer selector = %q, want *", msg.Selector)
	}

	inner, ok := msg.Receiver.(*BinaryMessage)
	if !ok {
		t.Fatalf("expected BinaryMessage for inner, got %T", msg.Receiver)
	}
	if inner.Selector != "+" {
		t.Errorf("inner selector = %q, want +", inner.Selector)
	}
}

func TestParserKeywordMessage(t *testing.T) {
	input := "arr at: 1"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	msg, ok := expr.(*KeywordMessage)
	if !ok {
		t.Fatalf("expected KeywordMessage, got %T", expr)
	}
	if msg.Selector != "at:" {
		t.Errorf("selector = %q, want at:", msg.Selector)
	}
	if len(msg.Arguments) != 1 {
		t.Errorf("arguments count = %d, want 1", len(msg.Arguments))
	}
}

func TestParserMultiKeywordMessage(t *testing.T) {
	input := "arr at: 1 put: 42"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	msg, ok := expr.(*KeywordMessage)
	if !ok {
		t.Fatalf("expected KeywordMessage, got %T", expr)
	}
	if msg.Selector != "at:put:" {
		t.Errorf("selector = %q, want at:put:", msg.Selector)
	}
	if len(msg.Arguments) != 2 {
		t.Errorf("arguments count = %d, want 2", len(msg.Arguments))
	}
	if len(msg.Keywords) != 2 {
		t.Errorf("keywords count = %d, want 2", len(msg.Keywords))
	}
}

func TestParserMessagePrecedence(t *testing.T) {
	// Unary binds tighter than binary binds tighter than keyword
	input := "1 + 2 negated"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	// Should be 1 + (2 negated)
	msg, ok := expr.(*BinaryMessage)
	if !ok {
		t.Fatalf("expected BinaryMessage, got %T", expr)
	}
	if msg.Selector != "+" {
		t.Errorf("selector = %q, want +", msg.Selector)
	}

	unary, ok := msg.Argument.(*UnaryMessage)
	if !ok {
		t.Fatalf("expected UnaryMessage argument, got %T", msg.Argument)
	}
	if unary.Selector != "negated" {
		t.Errorf("unary selector = %q, want negated", unary.Selector)
	}
}

func TestParserParenExpr(t *testing.T) {
	input := "(1 + 2) * 3"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	msg, ok := expr.(*BinaryMessage)
	if !ok {
		t.Fatalf("expected BinaryMessage, got %T", expr)
	}
	if msg.Selector != "*" {
		t.Errorf("selector = %q, want *", msg.Selector)
	}

	inner, ok := msg.Receiver.(*BinaryMessage)
	if !ok {
		t.Fatalf("receiver: expected BinaryMessage, got %T", msg.Receiver)
	}
	if inner.Selector != "+" {
		t.Errorf("inner selector = %q, want +", inner.Selector)
	}
}

func TestParserAssignment(t *testing.T) {
	input := "x := 42"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	assign, ok := expr.(*Assignment)
	if !ok {
		t.Fatalf("expected Assignment, got %T", expr)
	}
	if assign.Variable != "x" {
		t.Errorf("variable = %q, want x", assign.Variable)
	}

	val, ok := assign.Value.(*IntLiteral)
	if !ok || val.Value != 42 {
		t.Errorf("value = %v, want 42", assign.Value)
	}
}

func TestParserBlock(t *testing.T) {
	input := "[:x | x + 1]"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	block, ok := expr.(*Block)
	if !ok {
		t.Fatalf("expected Block, got %T", expr)
	}
	if len(block.Parameters) != 1 || block.Parameters[0] != "x" {
		t.Errorf("parameters = %v, want [x]", block.Parameters)
	}
	if len(block.Statements) != 1 {
		t.Errorf("statements count = %d, want 1", len(block.Statements))
	}
}

func TestParserBlockMultipleParams(t *testing.T) {
	input := "[:a :b | a + b]"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	block, ok := expr.(*Block)
	if !ok {
		t.Fatalf("expected Block, got %T", expr)
	}
	if len(block.Parameters) != 2 {
		t.Errorf("parameters count = %d, want 2", len(block.Parameters))
	}
}

func TestParserBlockNoParams(t *testing.T) {
	input := "[42]"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	block, ok := expr.(*Block)
	if !ok {
		t.Fatalf("expected Block, got %T", expr)
	}
	if len(block.Parameters) != 0 {
		t.Errorf("parameters count = %d, want 0", len(block.Parameters))
	}
}

func TestParserLiteralArray(t *testing.T) {
	input := "#(1 2 3)"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	arr, ok := expr.(*ArrayLiteral)
	if !ok {
		t.Fatalf("expected ArrayLiteral, got %T", expr)
	}
	if len(arr.Elements) != 3 {
		t.Errorf("elements count = %d, want 3", len(arr.Elements))
	}
}

func TestParserLiteralArraySymbols(t *testing.T) {
	input := "#(foo bar baz)"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	arr, ok := expr.(*ArrayLiteral)
	if !ok {
		t.Fatalf("expected ArrayLiteral, got %T", expr)
	}
	if len(arr.Elements) != 3 {
		t.Errorf("elements count = %d, want 3", len(arr.Elements))
	}

	// Elements should be symbols
	for i, elem := range arr.Elements {
		sym, ok := elem.(*SymbolLiteral)
		if !ok {
			t.Errorf("element[%d]: expected SymbolLiteral, got %T", i, elem)
		} else if sym.Value == "" {
			t.Errorf("element[%d]: empty symbol", i)
		}
	}
}

func TestParserDynamicArray(t *testing.T) {
	input := "{1. 2. 3}"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	arr, ok := expr.(*DynamicArray)
	if !ok {
		t.Fatalf("expected DynamicArray, got %T", expr)
	}
	if len(arr.Elements) != 3 {
		t.Errorf("elements count = %d, want 3", len(arr.Elements))
	}
}

func TestParserCascade(t *testing.T) {
	input := "obj msg1; msg2; msg3"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	cascade, ok := expr.(*Cascade)
	if !ok {
		t.Fatalf("expected Cascade, got %T", expr)
	}
	if len(cascade.Messages) != 3 {
		t.Errorf("messages count = %d, want 3", len(cascade.Messages))
	}
}

func TestParserReturn(t *testing.T) {
	input := "^42"
	p := NewParser(input)
	stmt := p.ParseStatement()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	ret, ok := stmt.(*Return)
	if !ok {
		t.Fatalf("expected Return, got %T", stmt)
	}

	val, ok := ret.Value.(*IntLiteral)
	if !ok || val.Value != 42 {
		t.Errorf("return value = %v, want 42", ret.Value)
	}
}

func TestParserMethod(t *testing.T) {
	input := "increment: amount | result | result := value + amount. ^result"
	p := NewParser(input)
	method := p.ParseMethod()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}
	if method == nil {
		t.Fatal("nil method")
	}

	if method.Selector != "increment:" {
		t.Errorf("selector = %q, want increment:", method.Selector)
	}
	if len(method.Parameters) != 1 || method.Parameters[0] != "amount" {
		t.Errorf("parameters = %v, want [amount]", method.Parameters)
	}
	if len(method.Temps) != 1 || method.Temps[0] != "result" {
		t.Errorf("temps = %v, want [result]", method.Temps)
	}
	if len(method.Statements) != 2 {
		t.Errorf("statements count = %d, want 2", len(method.Statements))
	}
}

func TestParserUnaryMethod(t *testing.T) {
	input := "negated ^0 - self"
	p := NewParser(input)
	method := p.ParseMethod()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if method.Selector != "negated" {
		t.Errorf("selector = %q, want negated", method.Selector)
	}
	if len(method.Parameters) != 0 {
		t.Errorf("parameters count = %d, want 0", len(method.Parameters))
	}
}

func TestParserBinaryMethod(t *testing.T) {
	input := "+ other ^self add: other"
	p := NewParser(input)
	method := p.ParseMethod()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if method.Selector != "+" {
		t.Errorf("selector = %q, want +", method.Selector)
	}
	if len(method.Parameters) != 1 || method.Parameters[0] != "other" {
		t.Errorf("parameters = %v, want [other]", method.Parameters)
	}
}

func TestParserStatements(t *testing.T) {
	input := "x := 1. y := 2. ^x + y"
	p := NewParser(input)
	stmts := p.ParseStatements()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(stmts) != 3 {
		t.Errorf("statements count = %d, want 3", len(stmts))
	}
}

func TestParserIfTrueIfFalse(t *testing.T) {
	input := "(x > 0) ifTrue: [1] ifFalse: [-1]"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	msg, ok := expr.(*KeywordMessage)
	if !ok {
		t.Fatalf("expected KeywordMessage, got %T", expr)
	}
	if msg.Selector != "ifTrue:ifFalse:" {
		t.Errorf("selector = %q, want ifTrue:ifFalse:", msg.Selector)
	}
}

// ---------------------------------------------------------------------------
// Source file parsing tests (Trashtalk-style class definitions)
// ---------------------------------------------------------------------------

func TestParserSourceFileSimpleClass(t *testing.T) {
	input := `SmallInteger subclass: Object

  method: negated [
    ^0 - self
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if cls.Name != "SmallInteger" {
		t.Errorf("class name = %q, want SmallInteger", cls.Name)
	}
	if cls.Superclass != "Object" {
		t.Errorf("superclass = %q, want Object", cls.Superclass)
	}
	if len(cls.Methods) != 1 {
		t.Fatalf("expected 1 method, got %d", len(cls.Methods))
	}
	if cls.Methods[0].Selector != "negated" {
		t.Errorf("method selector = %q, want negated", cls.Methods[0].Selector)
	}
}

func TestParserSourceFileClassWithInstanceVars(t *testing.T) {
	input := `Counter subclass: Object
  instanceVars: value step

  method: initialize [
    value := 0.
    step := 1
  ]

  method: increment [
    value := value + step
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if cls.Name != "Counter" {
		t.Errorf("class name = %q, want Counter", cls.Name)
	}
	if len(cls.InstanceVariables) != 2 {
		t.Fatalf("expected 2 instance vars, got %d", len(cls.InstanceVariables))
	}
	if cls.InstanceVariables[0] != "value" || cls.InstanceVariables[1] != "step" {
		t.Errorf("instance vars = %v, want [value step]", cls.InstanceVariables)
	}
	if len(cls.Methods) != 2 {
		t.Errorf("expected 2 methods, got %d", len(cls.Methods))
	}
}

func TestParserSourceFileClassWithTraitInclude(t *testing.T) {
	input := `MyClass subclass: Object
  include: Debuggable
  include: Persistable

  method: foo [
    ^42
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if len(cls.Traits) != 2 {
		t.Fatalf("expected 2 traits, got %d", len(cls.Traits))
	}
	if cls.Traits[0] != "Debuggable" || cls.Traits[1] != "Persistable" {
		t.Errorf("traits = %v, want [Debuggable Persistable]", cls.Traits)
	}
}

func TestParserSourceFileKeywordMethod(t *testing.T) {
	input := `Array subclass: Object

  method: at: index put: value [
    ^self primAt: index put: value
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if len(cls.Methods) != 1 {
		t.Fatalf("expected 1 method, got %d", len(cls.Methods))
	}

	method := cls.Methods[0]
	if method.Selector != "at:put:" {
		t.Errorf("selector = %q, want at:put:", method.Selector)
	}
	if len(method.Parameters) != 2 {
		t.Fatalf("expected 2 params, got %d", len(method.Parameters))
	}
	if method.Parameters[0] != "index" || method.Parameters[1] != "value" {
		t.Errorf("params = %v, want [index value]", method.Parameters)
	}
}

func TestParserSourceFileBinaryMethod(t *testing.T) {
	input := `SmallInteger subclass: Object

  method: + other [
    ^self primAdd: other
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if len(cls.Methods) != 1 {
		t.Fatalf("expected 1 method, got %d", len(cls.Methods))
	}

	method := cls.Methods[0]
	if method.Selector != "+" {
		t.Errorf("selector = %q, want +", method.Selector)
	}
	if len(method.Parameters) != 1 || method.Parameters[0] != "other" {
		t.Errorf("params = %v, want [other]", method.Parameters)
	}
}

func TestParserSourceFileClassMethod(t *testing.T) {
	input := `Point subclass: Object
  instanceVars: x y

  classMethod: x: xVal y: yVal [
    | p |
    p := self new.
    p setX: xVal y: yVal.
    ^p
  ]

  method: setX: xVal y: yVal [
    x := xVal.
    y := yVal
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if len(cls.ClassMethods) != 1 {
		t.Fatalf("expected 1 class method, got %d", len(cls.ClassMethods))
	}
	if len(cls.Methods) != 1 {
		t.Fatalf("expected 1 instance method, got %d", len(cls.Methods))
	}

	classMethod := cls.ClassMethods[0]
	if classMethod.Selector != "x:y:" {
		t.Errorf("class method selector = %q, want x:y:", classMethod.Selector)
	}
}

func TestParserSourceFileTrait(t *testing.T) {
	input := `Debuggable trait

  method: inspect [
    ^'Instance of: ', self class name
  ]

  method: log: message [
    Transcript show: message
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Traits) != 1 {
		t.Fatalf("expected 1 trait, got %d", len(sf.Traits))
	}

	trait := sf.Traits[0]
	if trait.Name != "Debuggable" {
		t.Errorf("trait name = %q, want Debuggable", trait.Name)
	}
	if len(trait.Methods) != 2 {
		t.Fatalf("expected 2 methods, got %d", len(trait.Methods))
	}
	if trait.Methods[0].Selector != "inspect" {
		t.Errorf("first method = %q, want inspect", trait.Methods[0].Selector)
	}
	if trait.Methods[1].Selector != "log:" {
		t.Errorf("second method = %q, want log:", trait.Methods[1].Selector)
	}
}

func TestParserSourceFileMultipleClasses(t *testing.T) {
	input := `True subclass: Boolean

  method: ifTrue: trueBlock [
    ^trueBlock value
  ]

False subclass: Boolean

  method: ifTrue: trueBlock [
    ^nil
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 2 {
		t.Fatalf("expected 2 classes, got %d", len(sf.Classes))
	}

	if sf.Classes[0].Name != "True" {
		t.Errorf("first class = %q, want True", sf.Classes[0].Name)
	}
	if sf.Classes[1].Name != "False" {
		t.Errorf("second class = %q, want False", sf.Classes[1].Name)
	}
}

func TestParserSourceFileWithHashComments(t *testing.T) {
	input := `# SmallInteger.mag - integer operations

SmallInteger subclass: Object

  # Basic arithmetic
  method: negated [
    ^0 - self
  ]

  method: abs [
    # Return absolute value
    self < 0 ifTrue: [^self negated].
    ^self
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if cls.Name != "SmallInteger" {
		t.Errorf("class name = %q, want SmallInteger", cls.Name)
	}
	if len(cls.Methods) != 2 {
		t.Errorf("expected 2 methods, got %d", len(cls.Methods))
	}
}

func TestParseNamespaceDecl(t *testing.T) {
	tests := []struct {
		input     string
		namespace string
		desc      string
	}{
		{
			"namespace: 'Yutani::Widgets'\nMyButton subclass: Object\n  method: label [ ^label ]",
			"Yutani::Widgets",
			"string namespace",
		},
		{
			"namespace: Compiler\nMyClass subclass: Object\n  method: run [ ^self ]",
			"Compiler",
			"bare identifier namespace",
		},
	}

	for _, tc := range tests {
		sf, err := ParseSourceFileFromString(tc.input)
		if err != nil {
			t.Errorf("%s: parse error: %v", tc.desc, err)
			continue
		}
		if sf.Namespace == nil {
			t.Errorf("%s: namespace is nil", tc.desc)
			continue
		}
		if sf.Namespace.Name != tc.namespace {
			t.Errorf("%s: namespace = %q, want %q", tc.desc, sf.Namespace.Name, tc.namespace)
		}
		if len(sf.Classes) != 1 {
			t.Errorf("%s: expected 1 class, got %d", tc.desc, len(sf.Classes))
		}
	}
}

func TestParseImportDecls(t *testing.T) {
	input := `namespace: 'MyApp'
import: 'Yutani'
import: 'Yutani::Events'

MyView subclass: Object
  method: render [ ^self ]
`
	sf, err := ParseSourceFileFromString(input)
	if err != nil {
		t.Fatalf("parse error: %v", err)
	}

	if sf.Namespace == nil || sf.Namespace.Name != "MyApp" {
		t.Fatalf("namespace = %v, want MyApp", sf.Namespace)
	}

	if len(sf.Imports) != 2 {
		t.Fatalf("expected 2 imports, got %d", len(sf.Imports))
	}

	if sf.Imports[0].Path != "Yutani" {
		t.Errorf("import[0] = %q, want Yutani", sf.Imports[0].Path)
	}
	if sf.Imports[1].Path != "Yutani::Events" {
		t.Errorf("import[1] = %q, want Yutani::Events", sf.Imports[1].Path)
	}

	if len(sf.Classes) != 1 {
		t.Errorf("expected 1 class, got %d", len(sf.Classes))
	}
}

func TestParseNoNamespace(t *testing.T) {
	// Files without namespace/import should work exactly as before
	input := `MyClass subclass: Object
  method: hello [ ^'hello' ]
`
	sf, err := ParseSourceFileFromString(input)
	if err != nil {
		t.Fatalf("parse error: %v", err)
	}

	if sf.Namespace != nil {
		t.Errorf("expected nil namespace, got %q", sf.Namespace.Name)
	}
	if len(sf.Imports) != 0 {
		t.Errorf("expected 0 imports, got %d", len(sf.Imports))
	}
	if len(sf.Classes) != 1 {
		t.Errorf("expected 1 class, got %d", len(sf.Classes))
	}
}

func TestMethodSourceText(t *testing.T) {
	input := `MyClass subclass: Object
  method: hello [ ^'hello world' ]
  classMethod: new [ ^super new ]
`
	sf, err := ParseSourceFileFromString(input)
	if err != nil {
		t.Fatalf("parse error: %v", err)
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]

	if len(cls.Methods) != 1 {
		t.Fatalf("expected 1 instance method, got %d", len(cls.Methods))
	}

	// The source text should contain the method definition
	if cls.Methods[0].SourceText == "" {
		t.Error("instance method SourceText is empty")
	}

	if len(cls.ClassMethods) != 1 {
		t.Fatalf("expected 1 class method, got %d", len(cls.ClassMethods))
	}

	if cls.ClassMethods[0].SourceText == "" {
		t.Error("class method SourceText is empty")
	}
}

func TestParserDocstringOnClass(t *testing.T) {
	input := `"""
Array is an ordered collection.
"""
Array subclass: Object
  method: size [
    ^0
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if cls.DocString != "Array is an ordered collection." {
		t.Errorf("class DocString = %q, want %q", cls.DocString, "Array is an ordered collection.")
	}
	if cls.Name != "Array" {
		t.Errorf("class name = %q, want Array", cls.Name)
	}
}

func TestParserDocstringOnMethod(t *testing.T) {
	input := `MyClass subclass: Object

  """
  Returns the size of the collection.
  """
  method: size [
    ^0
  ]

  method: isEmpty [
    ^self size = 0
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if len(cls.Methods) != 2 {
		t.Fatalf("expected 2 methods, got %d", len(cls.Methods))
	}

	if cls.Methods[0].DocString != "Returns the size of the collection." {
		t.Errorf("method[0] DocString = %q, want %q", cls.Methods[0].DocString, "Returns the size of the collection.")
	}
	if cls.Methods[0].Selector != "size" {
		t.Errorf("method[0] selector = %q, want size", cls.Methods[0].Selector)
	}

	// Second method should have no docstring
	if cls.Methods[1].DocString != "" {
		t.Errorf("method[1] DocString = %q, want empty", cls.Methods[1].DocString)
	}
}

func TestParserDocstringOnClassAndMethods(t *testing.T) {
	input := `"""
A simple counter.
"""
Counter subclass: Object
  instanceVars: value

  """
  Returns the current value.
  """
  method: value [
    ^value
  ]

  """
  Increments the counter.
  """
  method: increment [
    value := value + 1
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	cls := sf.Classes[0]
	if cls.DocString != "A simple counter." {
		t.Errorf("class DocString = %q, want %q", cls.DocString, "A simple counter.")
	}

	if len(cls.Methods) != 2 {
		t.Fatalf("expected 2 methods, got %d", len(cls.Methods))
	}
	if cls.Methods[0].DocString != "Returns the current value." {
		t.Errorf("method[0] DocString = %q", cls.Methods[0].DocString)
	}
	if cls.Methods[1].DocString != "Increments the counter." {
		t.Errorf("method[1] DocString = %q", cls.Methods[1].DocString)
	}
}

func TestParserDocstringOnClassMethod(t *testing.T) {
	input := `MyClass subclass: Object

  """
  Creates a new instance.
  """
  classMethod: new [
    ^super new
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	cls := sf.Classes[0]
	if len(cls.ClassMethods) != 1 {
		t.Fatalf("expected 1 class method, got %d", len(cls.ClassMethods))
	}
	if cls.ClassMethods[0].DocString != "Creates a new instance." {
		t.Errorf("classMethod DocString = %q", cls.ClassMethods[0].DocString)
	}
}

func TestParserDocstringOnTrait(t *testing.T) {
	input := `"""
Provides comparison methods.
"""
Comparable trait

  """
  Returns true if receiver is less than other.
  """
  method: < other [
    ^(self compareTo: other) < 0
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Traits) != 1 {
		t.Fatalf("expected 1 trait, got %d", len(sf.Traits))
	}

	tr := sf.Traits[0]
	if tr.DocString != "Provides comparison methods." {
		t.Errorf("trait DocString = %q", tr.DocString)
	}
	if len(tr.Methods) != 1 {
		t.Fatalf("expected 1 method, got %d", len(tr.Methods))
	}
	if tr.Methods[0].DocString != "Returns true if receiver is less than other." {
		t.Errorf("trait method DocString = %q", tr.Methods[0].DocString)
	}
}

func TestParserNoDocstringWhenAbsent(t *testing.T) {
	input := `MyClass subclass: Object
  method: foo [
    ^42
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	cls := sf.Classes[0]
	if cls.DocString != "" {
		t.Errorf("class DocString = %q, want empty", cls.DocString)
	}
	if cls.Methods[0].DocString != "" {
		t.Errorf("method DocString = %q, want empty", cls.Methods[0].DocString)
	}
}

func TestParserOrphanDocstringAtFileLevel(t *testing.T) {
	input := `"""This docstring has no class or trait after it."""
`
	p := NewParser(input)
	_ = p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("unexpected parse errors: %v", p.Errors())
	}
	warnings := p.Warnings()
	if len(warnings) == 0 {
		t.Fatal("expected a warning about orphan docstring at file level, got none")
	}
	found := false
	for _, w := range warnings {
		if contains(w, "orphan docstring") {
			found = true
			break
		}
	}
	if !found {
		t.Errorf("expected warning containing 'orphan docstring', got %v", warnings)
	}
}

func TestParserOrphanDocstringInClassBody(t *testing.T) {
	input := `MyClass subclass: Object
  method: foo [
    ^42
  ]
  """This docstring is orphaned inside the class body."""
`
	p := NewParser(input)
	_ = p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("unexpected parse errors: %v", p.Errors())
	}
	warnings := p.Warnings()
	if len(warnings) == 0 {
		t.Fatal("expected a warning about orphan docstring in class body, got none")
	}
	found := false
	for _, w := range warnings {
		if contains(w, "orphan docstring") {
			found = true
			break
		}
	}
	if !found {
		t.Errorf("expected warning containing 'orphan docstring', got %v", warnings)
	}
}

func TestParserNoWarningWhenDocstringAttached(t *testing.T) {
	input := `"""A well-documented class."""
MyClass subclass: Object
  """A well-documented method."""
  method: foo [
    ^42
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("unexpected parse errors: %v", p.Errors())
	}
	if len(p.Warnings()) > 0 {
		t.Errorf("expected no warnings for properly attached docstrings, got %v", p.Warnings())
	}
	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}
	if sf.Classes[0].DocString != "A well-documented class." {
		t.Errorf("class DocString = %q, want %q", sf.Classes[0].DocString, "A well-documented class.")
	}
	if len(sf.Classes[0].Methods) != 1 {
		t.Fatalf("expected 1 method, got %d", len(sf.Classes[0].Methods))
	}
	if sf.Classes[0].Methods[0].DocString != "A well-documented method." {
		t.Errorf("method DocString = %q, want %q", sf.Classes[0].Methods[0].DocString, "A well-documented method.")
	}
}

// ---------------------------------------------------------------------------
// <primitive> stub tests
// ---------------------------------------------------------------------------

func TestParserPrimitiveStubUnary(t *testing.T) {
	input := `MyClass subclass: Object
  method: foo [ <primitive> ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}
	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}
	methods := sf.Classes[0].Methods
	if len(methods) != 1 {
		t.Fatalf("expected 1 method, got %d", len(methods))
	}
	if methods[0].Selector != "foo" {
		t.Errorf("selector = %q, want %q", methods[0].Selector, "foo")
	}
	if !methods[0].IsPrimitiveStub {
		t.Error("IsPrimitiveStub should be true")
	}
	if len(methods[0].Statements) != 0 {
		t.Errorf("expected no statements, got %d", len(methods[0].Statements))
	}
}

func TestParserPrimitiveStubKeyword(t *testing.T) {
	input := `MyClass subclass: Object
  method: at: key put: value [ <primitive> ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}
	methods := sf.Classes[0].Methods
	if len(methods) != 1 {
		t.Fatalf("expected 1 method, got %d", len(methods))
	}
	if methods[0].Selector != "at:put:" {
		t.Errorf("selector = %q, want %q", methods[0].Selector, "at:put:")
	}
	if !methods[0].IsPrimitiveStub {
		t.Error("IsPrimitiveStub should be true")
	}
}

func TestParserPrimitiveStubWithDocstring(t *testing.T) {
	input := `MyClass subclass: Object
  """Store value under key. Returns the value."""
  method: at: key put: value [ <primitive> ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}
	methods := sf.Classes[0].Methods
	if len(methods) != 1 {
		t.Fatalf("expected 1 method, got %d", len(methods))
	}
	if !methods[0].IsPrimitiveStub {
		t.Error("IsPrimitiveStub should be true")
	}
	if methods[0].DocString != "Store value under key. Returns the value." {
		t.Errorf("DocString = %q, want %q", methods[0].DocString, "Store value under key. Returns the value.")
	}
}

func TestParserPrimitiveStubClassMethod(t *testing.T) {
	input := `MyClass subclass: Object
  """Create a new instance."""
  classMethod: new [ <primitive> ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}
	classMethods := sf.Classes[0].ClassMethods
	if len(classMethods) != 1 {
		t.Fatalf("expected 1 class method, got %d", len(classMethods))
	}
	if !classMethods[0].IsPrimitiveStub {
		t.Error("IsPrimitiveStub should be true")
	}
	if classMethods[0].DocString != "Create a new instance." {
		t.Errorf("DocString = %q, want %q", classMethods[0].DocString, "Create a new instance.")
	}
}

func TestParserPrimitiveStubMultilineDocstring(t *testing.T) {
	input := `MyClass subclass: Object
  """
  Store value under key.
  ` + "```test" + `
  d := Dictionary new. d at: 'x' put: 42. d at: 'x' >>> 42
  ` + "```" + `
  """
  method: at: key put: value [ <primitive> ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}
	methods := sf.Classes[0].Methods
	if len(methods) != 1 {
		t.Fatalf("expected 1 method, got %d", len(methods))
	}
	if !methods[0].IsPrimitiveStub {
		t.Error("IsPrimitiveStub should be true")
	}
	if methods[0].DocString == "" {
		t.Error("DocString should not be empty")
	}
	if !strings.Contains(methods[0].DocString, "Store value under key.") {
		t.Errorf("DocString should contain 'Store value under key.', got %q", methods[0].DocString)
	}
}

func TestParserNormalMethodNotPrimitiveStub(t *testing.T) {
	input := `MyClass subclass: Object
  method: foo [ ^42 ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}
	methods := sf.Classes[0].Methods
	if len(methods) != 1 {
		t.Fatalf("expected 1 method, got %d", len(methods))
	}
	if methods[0].IsPrimitiveStub {
		t.Error("IsPrimitiveStub should be false for normal methods")
	}
}

// ---------------------------------------------------------------------------
// FQN (fully-qualified name) expression parsing tests
// ---------------------------------------------------------------------------

func TestParserFQN_VariableReference(t *testing.T) {
	input := "Widgets::Button"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	v, ok := expr.(*Variable)
	if !ok {
		t.Fatalf("expected Variable, got %T", expr)
	}
	if v.Name != "Widgets::Button" {
		t.Errorf("name = %q, want %q", v.Name, "Widgets::Button")
	}
}

func TestParserFQN_MultiLevel(t *testing.T) {
	input := "A::B::C"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	v, ok := expr.(*Variable)
	if !ok {
		t.Fatalf("expected Variable, got %T", expr)
	}
	if v.Name != "A::B::C" {
		t.Errorf("name = %q, want %q", v.Name, "A::B::C")
	}
}

func TestParserFQN_UnaryMessageSend(t *testing.T) {
	input := "Widgets::Button new"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	msg, ok := expr.(*UnaryMessage)
	if !ok {
		t.Fatalf("expected UnaryMessage, got %T", expr)
	}
	if msg.Selector != "new" {
		t.Errorf("selector = %q, want %q", msg.Selector, "new")
	}

	recv, ok := msg.Receiver.(*Variable)
	if !ok {
		t.Fatalf("receiver: expected Variable, got %T", msg.Receiver)
	}
	if recv.Name != "Widgets::Button" {
		t.Errorf("receiver name = %q, want %q", recv.Name, "Widgets::Button")
	}
}

func TestParserFQN_Assignment(t *testing.T) {
	input := "x := Widgets::Button new"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	assign, ok := expr.(*Assignment)
	if !ok {
		t.Fatalf("expected Assignment, got %T", expr)
	}
	if assign.Variable != "x" {
		t.Errorf("variable = %q, want %q", assign.Variable, "x")
	}

	msg, ok := assign.Value.(*UnaryMessage)
	if !ok {
		t.Fatalf("value: expected UnaryMessage, got %T", assign.Value)
	}
	if msg.Selector != "new" {
		t.Errorf("selector = %q, want %q", msg.Selector, "new")
	}

	recv, ok := msg.Receiver.(*Variable)
	if !ok {
		t.Fatalf("value receiver: expected Variable, got %T", msg.Receiver)
	}
	if recv.Name != "Widgets::Button" {
		t.Errorf("receiver name = %q, want %q", recv.Name, "Widgets::Button")
	}
}

func TestParserFQN_KeywordMessageArg(t *testing.T) {
	// FQN as argument to a keyword message
	input := "factory make: Widgets::Button"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	msg, ok := expr.(*KeywordMessage)
	if !ok {
		t.Fatalf("expected KeywordMessage, got %T", expr)
	}
	if msg.Selector != "make:" {
		t.Errorf("selector = %q, want %q", msg.Selector, "make:")
	}
	if len(msg.Arguments) != 1 {
		t.Fatalf("arguments count = %d, want 1", len(msg.Arguments))
	}

	arg, ok := msg.Arguments[0].(*Variable)
	if !ok {
		t.Fatalf("argument: expected Variable, got %T", msg.Arguments[0])
	}
	if arg.Name != "Widgets::Button" {
		t.Errorf("argument name = %q, want %q", arg.Name, "Widgets::Button")
	}
}

func TestParserFQN_ReturnStatement(t *testing.T) {
	input := "^Widgets::Button new"
	p := NewParser(input)
	stmt := p.ParseStatement()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	ret, ok := stmt.(*Return)
	if !ok {
		t.Fatalf("expected Return, got %T", stmt)
	}

	msg, ok := ret.Value.(*UnaryMessage)
	if !ok {
		t.Fatalf("return value: expected UnaryMessage, got %T", ret.Value)
	}
	if msg.Selector != "new" {
		t.Errorf("selector = %q, want %q", msg.Selector, "new")
	}

	recv, ok := msg.Receiver.(*Variable)
	if !ok {
		t.Fatalf("receiver: expected Variable, got %T", msg.Receiver)
	}
	if recv.Name != "Widgets::Button" {
		t.Errorf("receiver name = %q, want %q", recv.Name, "Widgets::Button")
	}
}

func TestParserFQN_RegularKeywordsStillWork(t *testing.T) {
	// Ensure regular keyword messages are not broken
	input := "arr at: 1 put: 42"
	p := NewParser(input)
	expr := p.ParseExpression()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	msg, ok := expr.(*KeywordMessage)
	if !ok {
		t.Fatalf("expected KeywordMessage, got %T", expr)
	}
	if msg.Selector != "at:put:" {
		t.Errorf("selector = %q, want %q", msg.Selector, "at:put:")
	}
}

func TestParserFQN_InSourceFileMethodBody(t *testing.T) {
	input := `Factory subclass: Object
  classMethod: make [
    ^Widgets::Button new
  ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if len(cls.ClassMethods) != 1 {
		t.Fatalf("expected 1 class method, got %d", len(cls.ClassMethods))
	}

	method := cls.ClassMethods[0]
	if method.Selector != "make" {
		t.Errorf("selector = %q, want %q", method.Selector, "make")
	}
	if len(method.Statements) != 1 {
		t.Fatalf("expected 1 statement, got %d", len(method.Statements))
	}

	// The statement should be: ^Widgets::Button new
	ret, ok := method.Statements[0].(*Return)
	if !ok {
		t.Fatalf("statement: expected Return, got %T", method.Statements[0])
	}

	msg, ok := ret.Value.(*UnaryMessage)
	if !ok {
		t.Fatalf("return value: expected UnaryMessage, got %T", ret.Value)
	}
	if msg.Selector != "new" {
		t.Errorf("selector = %q, want %q", msg.Selector, "new")
	}

	recv, ok := msg.Receiver.(*Variable)
	if !ok {
		t.Fatalf("receiver: expected Variable, got %T", msg.Receiver)
	}
	if recv.Name != "Widgets::Button" {
		t.Errorf("receiver name = %q, want %q", recv.Name, "Widgets::Button")
	}
}

func TestParserFQN_SuperclassIsFQN(t *testing.T) {
	input := `Button subclass: Widgets::Component
  method: label [ ^label ]
`
	p := NewParser(input)
	sf := p.ParseSourceFile()
	if len(p.Errors()) > 0 {
		t.Fatalf("parse errors: %v", p.Errors())
	}

	if len(sf.Classes) != 1 {
		t.Fatalf("expected 1 class, got %d", len(sf.Classes))
	}

	cls := sf.Classes[0]
	if cls.Superclass != "Widgets::Component" {
		t.Errorf("superclass = %q, want %q", cls.Superclass, "Widgets::Component")
	}
}

// contains checks if s contains substr (helper for warning tests).
func contains(s, substr string) bool {
	return len(s) >= len(substr) && strings.Contains(s, substr)
}

// TestParseMethodRejectsClassDefinitionKeyword regresses the mis-parse where a
// full class-body method definition fed to ParseMethod (the runtime/IDE compile
// path) was silently accepted as a method literally named `method:`.
func TestParseMethodRejectsClassDefinitionKeyword(t *testing.T) {
	for _, src := range []string{
		"method: getX [ ^x ]",
		"classMethod: make [ ^self new ]",
	} {
		p := NewParser(src)
		m := p.ParseMethod()
		if m != nil && len(p.Errors()) == 0 {
			t.Errorf("ParseMethod(%q) should error (class-definition keyword as selector), got selector %q", src, m.Selector)
		}
	}

	// The canonical bracketed form with a real selector still parses.
	p := NewParser("getX [ ^42 ]")
	if m := p.ParseMethod(); m == nil || m.Selector != "getX" {
		t.Errorf("ParseMethod(\"getX [ ^42 ]\") should yield selector getX, got %v (errs %v)", m, p.Errors())
	}
}

// A list of variables ends where the next definition starts.
func TestVariablesBeforeNextDefinition(t *testing.T) {
	sf, err := ParseSourceFileFromString(`
A subclass: Object
  instanceVars: a b

B subclass: Object
  classVars: C D

T trait
  method: x [ ^1 ]

E subclass: Object
  instanceVars: trait protocol
  class method: y [ ^2 ]
`)
	if err != nil {
		t.Fatal(err)
	}
	if len(sf.Classes) != 3 || len(sf.Traits) != 1 {
		t.Fatalf("%d classes and %d traits", len(sf.Classes), len(sf.Traits))
	}
	got := fmt.Sprint(sf.Classes[0].InstanceVariables, sf.Classes[1].ClassVariables, sf.Classes[2].InstanceVariables)
	if want := "[a b] [C D] [trait protocol]"; got != want {
		t.Errorf("got %s, but want %s", got, want)
	}
}

// A docstring is of the definition after it, also if that is not the first in
// the file.
func TestDocstringsOfLaterDefinitions(t *testing.T) {
	sf, err := ParseSourceFileFromString(`"""file"""
namespace: 'N'
"""a"""
A subclass: Object
  instanceVars: x
  """m"""
  method: m [ ^x ]
"""b"""
B subclass: Object
"""t"""
T trait
  method: m [ ^1 ]
"""p"""
P protocol
  size.
"""c"""
C subclass: Object
  """inside"""
  instanceVars: y
  """d"""
D subclass: Object
  instanceVars: y
  """inside"""
  classVars: Z
Q protocol
  """inside"""
  size.
A new m println
`)
	if err != nil {
		t.Fatal(err)
	}
	got := []string{sf.DocString, sf.Classes[0].DocString, sf.Classes[0].Methods[0].DocString, sf.Classes[1].DocString,
		sf.Traits[0].DocString, sf.Protocols[0].DocString, sf.Classes[2].DocString, sf.Classes[3].DocString, sf.Protocols[1].DocString}
	want := []string{"file", "a", "m", "b", "t", "p", "c", "d", "inside"}
	if !slices.Equal(got, want) {
		t.Errorf("got %q, want %q", got, want)
	}
	if sf.Script == nil {
		t.Error("the script is missing")
	}
}

// A script can follow a list of variables.
func TestScriptAfterVariables(t *testing.T) {
	sf, err := ParseSourceFileFromString("A subclass: Object\n  instanceVars: a\n    b\nA new println")
	if err != nil {
		t.Fatal(err)
	}
	if sf.Script == nil || len(sf.Classes[0].InstanceVariables) != 2 {
		t.Errorf("got variables %v", sf.Classes[0].InstanceVariables)
	}
}
