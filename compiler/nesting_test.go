package compiler

import (
	"strings"
	"testing"
)

// Source may come from code that nobody trusts, and running out of Go's stack
// ends the program.
func TestParser_Nesting(t *testing.T) {
	for _, open := range []string{"(", "[", "#(", "{", "[:x | ", "x := ", "^", "#{1 -> ", "3 + ("} {
		p := NewParser(strings.Repeat(open, 1<<20))
		p.ParseStatements()
		if errs := strings.Join(p.Errors(), "\n"); !strings.Contains(errs, "nested too deeply") && open != "^" {
			t.Errorf("%q: %.200s", open, errs)
		}
	}
	p := NewParser(strings.Repeat("(", 400) + "3" + strings.Repeat(")", 400))
	if p.ParseStatements(); len(p.Errors()) > 0 {
		t.Errorf("400 parentheses: %s", p.Errors())
	}
	source := "A subclass: B\n  method: x [ ^" + strings.Repeat("[", 1<<20)
	if p := NewParser(source); p.ParseSourceFile() == nil || len(p.Errors()) == 0 {
		t.Error("a method with brackets in brackets: no error")
	}
}
