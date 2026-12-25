package format

import (
	"fmt"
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
x := Foo new.
"trailing"
x bar println.
x baz println
`
	got, err := Format(source)
	if err != nil || got != want {
		t.Errorf("err %v, got:\n%s\nwant:\n%s", err, got, want)
	}
}
