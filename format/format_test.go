package format

import (
	"fmt"
	"math/rand/v2"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"

	"github.com/chazu/maggie/compiler"
)

// Formatting must not change what the code means, lose a comment, or answer
// something else when it runs again. The library is the test data.
func TestFormatLibrary(t *testing.T) {
	var files []string
	for _, pattern := range []string{"../lib/*.mag", "../lib/*/*.mag", "../examples/scripts/*.mag", "../examples/*/*.mag", "../examples/*/src/*.mag", "../test/st80/*.mag"} {
		found, err := filepath.Glob(pattern)
		if err != nil {
			t.Fatal(err)
		}
		files = append(files, found...)
	}
	if len(files) < 80 {
		t.Fatalf("found only %d files", len(files))
	}
	for _, file := range files {
		source, err := os.ReadFile(file)
		if err != nil {
			t.Fatal(err)
		}
		once, err := Format(string(source))
		if err != nil {
			t.Errorf("%s: %v", file, err)
			continue
		}
		if once != string(source) && !strings.Contains(file, "/test/") {
			t.Errorf("%s: run mag fmt", file)
		}
		twice, err := Format(once)
		if err != nil {
			t.Errorf("%s: the result does not parse: %v", file, err)
			continue
		}
		if once != twice {
			t.Errorf("%s: formatting it twice differs from once", file)
		}
		before, after := parse(t, string(source)), parse(t, once)
		if len(before.Comments) != len(after.Comments) {
			t.Errorf("%s: %d comments became %d", file, len(before.Comments), len(after.Comments))
		}
		for i, m := range methods(before) {
			got := methods(after)[i]
			if shapeOf(m) != shapeOf(got) {
				t.Errorf("%s: %s changed", file, m.Selector)
			}
		}
	}
}

// Wherever the lines of the library break, formatting keeps what it means.
func TestFormatOtherLayouts(t *testing.T) {
	files, _ := filepath.Glob("../lib/*.mag")
	random := rand.New(rand.NewPCG(1, 2))
	for _, file := range files {
		content, err := os.ReadFile(file)
		if err != nil {
			t.Fatal(err)
		}
		before := parse(t, string(content))
		var b strings.Builder
		hash := false
		for _, p := range pieces(string(content), before.Comments) {
			switch {
			case hash || p.spaced && random.IntN(3) == 0:
				b.WriteString("\n   ")
			case p.spaced:
				b.WriteString("  ")
			}
			b.WriteString(p.text)
			hash = p.comment && strings.HasPrefix(p.text, "#")
		}
		once, err := Format(b.String())
		if err != nil {
			t.Errorf("%s: %v", file, err)
			continue
		}
		if twice, err := Format(once); err != nil || once != twice {
			t.Errorf("%s: formatting it twice differs from once (%v)", file, err)
		}
		after := parse(t, once)
		if len(before.Comments) != len(after.Comments) {
			t.Errorf("%s: %d comments became %d", file, len(before.Comments), len(after.Comments))
		}
		for i, m := range methods(before) {
			got := methods(after)[i]
			m.DocString, got.DocString = "", "" // their indentation is as in the first line
			if shapeOf(m) != shapeOf(got) {
				t.Errorf("%s: %s changed", file, m.Selector)
			}
		}
	}
}

// shape writes a syntax tree without the positions of its nodes.
func shape(b *strings.Builder, v reflect.Value) {
	switch v.Kind() {
	case reflect.Pointer, reflect.Interface:
		if !v.IsNil() {
			shape(b, v.Elem())
		}
	case reflect.Slice:
		b.WriteByte('[')
		for i := range v.Len() {
			shape(b, v.Index(i))
		}
		b.WriteByte(']')
	case reflect.Struct:
		fmt.Fprintf(b, "(%s", v.Type())
		for i := range v.NumField() {
			if name := v.Type().Field(i).Name; name != "SpanVal" && name != "SourceText" && v.Field(i).Type() != reflect.TypeFor[compiler.Position]() {
				b.WriteByte(' ')
				shape(b, v.Field(i))
			}
		}
		b.WriteByte(')')
	default:
		fmt.Fprintf(b, "%#v", v)
	}
}

func shapeOf(m *compiler.MethodDef) string {
	var b strings.Builder
	shape(&b, reflect.ValueOf(m))
	return b.String()
}

func parse(t *testing.T, source string) *compiler.SourceFile {
	t.Helper()
	sf, err := compiler.ParseSourceFileFromString(source)
	if err != nil {
		t.Fatal(err)
	}
	return sf
}

func methods(sf *compiler.SourceFile) []*compiler.MethodDef {
	var out []*compiler.MethodDef
	for _, c := range sf.Classes {
		out = append(append(out, c.Methods...), c.ClassMethods...)
	}
	for _, tr := range sf.Traits {
		out = append(out, tr.Methods...)
	}
	if sf.Script != nil {
		out = append(out, sf.Script)
	}
	return out
}

func TestFormat(t *testing.T) {
	const source = `Foo subclass: Object
  "about new"
  classMethod: new [ ^super new. ]
  method: bar [ ^42 ]
  method: baz [
    "why"
    ^43 ]
"the script"
| x |
x := Foo new. "trailing"
x bar println. x baz println`
	const want = `Foo subclass: Object

  "about new"
  classMethod: new [ ^super new ]

  method: bar [ ^42 ]

  method: baz [
      "why"
      ^43
  ]

"the script"
| x |
x := Foo new. "trailing"
x bar println. x baz println
`
	got, err := Format(source)
	if err != nil || got != want {
		t.Errorf("err %v, got:\n%s\nwant:\n%s", err, got, want)
	}
}

// TestFormatBodies checks that statements keep their layout, and get canonical
// indentation and spaces.
func TestFormatBodies(t *testing.T) {
	for _, test := range []struct{ source, want string }{
		{"^16rFF+1e10 +1.50+$  value", "^16rFF + 1e10 + 1.50 + $  value"},
		{"^( a+b )*c", "^(a + b) * c"},
		{"^x , 'a',\"why\" 'b'", "^x, 'a', \"why\" 'b'"},
		{"^#+ , #foo , #at:put: , 3", "^#+ , #foo, #at:put:, 3"},
		{"^#( 1  $a at:put: at: put: (2 3)#[1  2] #b+ )", "^#(1 $a at:put: at: put: (2 3)#[1 2] #b+)"},
		{"^{ 1.2 . 3 . }", "^{1.2. 3}"},
		{"^#{ #a->1 . 'b'->2 }", "^#{#a -> 1. 'b' -> 2}"},
		{"| a b<Integer> |a:=b . ^a max:b", "| a b <Integer> | a := b. ^a max: b"},
		{"^[ :x :y| |z| z:=x . z|y ]value: 1 value:2", "^[:x :y | | z | z := x. z | y] value: 1 value: 2"},
		{"self foo ;bar: 3; + 4 ;baz", "self foo; bar: 3; + 4; baz"},
		{"", ""},
		{"\n\n", ""},
		{`
 | a |


 a := 3.   "three"
"why"
 a > 2
 ifTrue: [ :x |
 self foo.

 "last"

 ]
 ifFalse: [
     {1 .
     2}. #(
 a
 b) ].
 a
 foo: 3;
 bar: [:y | y
 baz.
 y ].
 ^(a +
 b)
`, `
      | a |

      a := 3. "three"
      "why"
      a > 2
          ifTrue: [:x |
            self foo

            "last"
          ]
          ifFalse: [
            {1.
              2}. #(
                a
                b)].
      a
          foo: 3;
          bar: [:y | y
              baz.
            y].
      ^(a +
          b)
  `},
	} {
		const start = "Foo subclass: Object\n\n  method: foo ["
		want := start + " " + test.want + " ]\n"
		if test.want == "" {
			want = start + " ]\n"
		} else if strings.Contains(test.want, "\n") {
			want = start + test.want + "]\n"
		}
		got, err := Format(start + test.source + "]")
		if err != nil || got != want {
			t.Errorf("err %v, got:\n%s\nwant:\n%s", err, got, want)
			continue
		}
		if again, err := Format(got); err != nil || again != got {
			t.Errorf("err %v, formatting again changes it to:\n%s", err, again)
		}
	}
}

// TestFormatDefinitions checks what is around the bodies.
func TestFormatDefinitions(t *testing.T) {
	const source = `"what"
"""file"""
namespace: 'N'
"""one line"""
P protocol
  at: <Integer> put: <Object> ^<Object> ! <IO, Network>.
"""
two
lines"""
T trait
  requires: #size
"""b"""
B subclass: Object
  include: T

  instanceVars: x
"""c"""
C subclass: B
`
	const want = `"what"
"""file"""
namespace: 'N'

"""one line"""
P protocol
  at: <Integer> put: <Object> ^<Object> ! <IO, Network>.

"""
two
lines
"""
T trait
  requires: #size

"""b"""
B subclass: Object
  include: T
  instanceVars: x

"""c"""
C subclass: B
`
	got, err := Format(source)
	if err != nil || got != want {
		t.Errorf("err %v, got:\n%s\nwant:\n%s", err, got, want)
	}

	if got, err := Format("\"\"\"a\"\"\"\n\"\"\"b\"\"\"\nB subclass: Object\n"); err == nil {
		t.Errorf("a docstring is lost:\n%s", got)
	}
}
