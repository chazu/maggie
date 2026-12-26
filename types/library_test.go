package types

import (
	"io/fs"
	"testing"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/lib"
)

// notDeclared are library methods whose effects the checker finds, and callers
// need not know of.
var notDeclared = map[string]string{
	"Sandbox>>primEvaluate:": "the code can do no more than the sandbox allows",
}

// TestLibraryDeclaresItsEffects checks what the effects of every program are
// worked out from: that each library method declares those that it surely has.
func TestLibraryDeclaresItsEffects(t *testing.T) {
	c := NewChecker(testVM())
	for _, class := range c.program.classes {
		for _, table := range class.methods {
			for _, m := range table {
				m.library = false
			}
		}
	}
	c.analyzeEffects()
	methods := 0
	for _, class := range c.program.classes {
		for _, table := range class.methods {
			for _, m := range table {
				declared, _ := m.declared()
				for i := range m.sends {
					methods++
					var missing Effect
					var why *effectCause
					for bit := range effectCount {
						if cause := c.program.cause(&m.sends[i], bit); declared&(1<<bit) == 0 && cause != nil && !cause.may {
							missing |= 1 << bit
							why = cause
						}
					}
					if missing != 0 && notDeclared[m.String()] == "" {
						t.Errorf("%s: %s", m, why.explain(&m.sends[i], missing))
					}
				}
			}
		}
	}
	if methods < 1000 {
		t.Errorf("found only %d messages", methods)
	}
}

// TestLibraryChecks checks that `mag typecheck` has nothing to say of the library.
func TestLibraryChecks(t *testing.T) {
	c := NewChecker(testVM())
	files := map[string]*compiler.SourceFile{}
	for _, name := range libraryNames(t) {
		source, err := lib.Sources.ReadFile(name)
		if err != nil {
			t.Fatal(err)
		}
		files[name] = mustParse(t, string(source))
		c.DeclareTypes(files[name])
	}
	for name, sf := range files {
		c.Path = name
		c.CheckSourceFile(sf)
	}
	for _, d := range c.Diagnostics {
		t.Error(d)
	}
}

func libraryNames(t *testing.T) (names []string) {
	t.Helper()
	for _, pattern := range []string{"*.mag", "*/*.mag"} {
		found, err := fs.Glob(lib.Sources, pattern)
		if err != nil {
			t.Fatal(err)
		}
		names = append(names, found...)
	}
	return names
}
