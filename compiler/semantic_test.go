package compiler

import (
	"slices"
	"testing"

	"github.com/chazu/maggie/vm"
)

func TestAnalyze(t *testing.T) {
	scope := Scope{
		InstVars:   []string{"ivar"},
		IsGlobal:   func(name string) bool { return name == "Known" },
		IsSelector: func(name string) bool { return slices.Contains([]string{"+", "value", "at:put:"}, name) },
	}
	for source, want := range map[string][]string{
		"foo ^ivar + Known value":            nil,
		"foo: arg | t | t := arg. ^t":        nil,
		"foo | x | ^[:y | | z | z := x + y]": nil,
		"foo ^self at: 1 put: thisContext":   nil,
		"foo ^Unknown":                       {"line 1, column 6: 'Unknown' is not defined"},
		"foo ^[:x | x]. ^x":                  {"line 1, column 16: this is never reached: the statement before it returns"},
		"foo [:x | x] value + x":             {"line 1, column 22: 'x' is not defined"},
		"foo oops := 1":                      {"line 1, column 5: 'oops' is not defined, so this sets a global variable"},
		"foo\n  ^self vlaue":                 {"line 2, column 4: no class implements 'vlaue'"},
		"foo ^self value; at: 1 ptu: 2":      {"line 1, column 6: no class implements 'at:ptu:'"},
	} {
		p := NewParser(source)
		method := p.ParseMethod()
		if len(p.Errors()) > 0 {
			t.Fatalf("%q: %v", source, p.Errors())
		}
		var got []string
		for _, w := range Analyze(method, scope) {
			got = append(got, w.String())
		}
		if !slices.Equal(got, want) {
			t.Errorf("%q\n got %q\nwant %q", source, got, want)
		}
	}
}

func TestCheckSourceFile(t *testing.T) {
	const source = `Base subclass: Object
  instanceVars: a
  classVars: Shared
  method: a [ ^a ]

Derived subclass: Base
  method: ok [ ^{a. Shared. self a. Object new} ]
  method: typo [ ^self aa ]
  classMethod: noIvars [ ^a ]
`
	check := func(source string) (got []string) {
		sf, err := ParseSourceFileFromString(source)
		if err != nil {
			t.Fatal(err)
		}
		for _, w := range CheckSourceFile(vm.NewVM(), sf, "", sf.ImportPaths()) {
			got = append(got, w.String())
		}
		return got
	}
	want := []string{"line 8, column 19: no class implements 'aa'", "line 9, column 27: 'a' is not defined"}
	if got := check(source); !slices.Equal(got, want) {
		t.Errorf("got %q, want %q", got, want)
	}
	// A class that overrides doesNotUnderstand: may understand anything.
	got := check(source + "\nProxy subclass: Object\n  method: doesNotUnderstand: m [ ^m ]\n")
	if want := want[1:]; !slices.Equal(got, want) {
		t.Errorf("got %q, want %q", got, want)
	}
}
