package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"

	"github.com/chazu/maggie/manifest"
)

// TestDependencyAuthority has a program with a dependency that tries to use what
// nobody gave it. The program itself may do everything.
func TestDependencyAuthority(t *testing.T) {
	const lib = "Lib subclass: Object\n  classMethod: try: x [ ^%s ]\n"
	const app = "Main subclass: Object\n  classMethod: start [ ([Lib try: %s] on: Error do: [:e | e description]) println ]\n"
	try := func(app, lib, uses string, more ...string) []string {
		return append([]string{app, lib, uses}, more...)
	}
	write := func(name, text string) {
		t.Helper()
		if err := os.MkdirAll(filepath.Dir(name), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(name, []byte(text), 0o600); err != nil {
			t.Fatal(err)
		}
	}
	refusedAtLoad := func(names string) string { return "the dependency mylib may not use\n  " + names }
	for name, test := range map[string]struct {
		files []string // the argument, what the dependency does with it, what it may use, and more files with their text
		want  string
	}{
		"computing":                    {try("3", "(Set with: x) size + (Json encode: x) size", ""), "2\n"},
		"naming a class":               {try("3", "File exists: '/'", ""), refusedAtLoad("File, as it does at")},
		"naming one that it may":       {try("3", "File exists: '/'", "'File'"), "true\n"},
		"naming two":                   {try("3", "{File. System}", "'File'"), "mylib may not use\n  System, as"},
		"a subclass":                   {try("3", "3", "", "lib/src/X.mag", "X subclass: HttpClient\n"), refusedAtLoad("HttpClient")},
		"in a trait":                   {try("3", "3", "", "lib/src/X.mag", "X trait\n  method: x [ ^File ]\n"), refusedAtLoad("File")},
		"in an initializer of a class": {try("3", "3", "", "lib/src/X.mag", "X subclass: Object\n  classMethod: initialize [ File ]\n"), refusedAtLoad("File")},
		"the Compiler":                 {try("3", "Compiler evaluate: 'File'", ""), refusedAtLoad("Compiler")},
		"a class of the program":       {try("3", "Main secret", "", "app/src/X.mag", "Main subclass: Object\n  classMethod: secret [ ^42 ]\n"), refusedAtLoad("Main")},
		"one that it may use":          {try("3", "Main secret", "'Main'", "app/src/X.mag", "Main subclass: Object\n  classMethod: secret [ ^42 ]\n"), "42\n"},

		"through the library":      {try("3", "Toml decodeFile: '/x'", ""), "RestrictedGlobal: Toml decodeFile: needs File, which the dependency mylib may not use; if it should, give mylib uses = [\"File\"]"},
		"a class that it was sent": {try("File", "x exists: '/'", ""), "needs File"},
		"the class of an object":   {try("HttpClient new", "x class new", ""), "needs HttpClient"},
		"finding the class":        {try("3", "(Object allClasses detect: [:c | c name = #File] ifNone: ['no such class']) printString", ""), "no such class"},
		"instance variables":       {try("3 -> 4", "x instVarAt: 1", ""), "RestrictedGlobal"},
		"a new method":             {try("3", "Object compileAndInstall: 'foo [ ^3 ]'", ""), "RestrictedGlobal"},
		"a sandbox with more":      {try("3", "((Sandbox new allow: #(File)) evaluate: 'File exists: ''/''') printString", ""), "a sandbox with it needs File"},
		"a sandbox":                {try("3", "(Sandbox new evaluate: '3 + 4') value", ""), "7\n"},
		"in another process":       {try("3", "[Toml decodeFile: '/x'] fork wait", ""), "needs File"},
		"in a handler":             {try("[1 / 0]", "x on: ZeroDivide do: [:e | Toml decodeFile: '/x']", ""), "needs File"},
		"in a method of its trait": {try("3", "Y new x", "", "lib/src/X.mag", "X trait\n  method: x [ ^Toml decodeFile: '/x' ]\n\nY subclass: Object\n  include: X\n"), "needs File"},

		"a block of the program":     {try("[:y | File exists: y]", "x value: '/'", ""), "true\n"},
		"and in another process":     {try("[File exists: '/']", "x fork wait", ""), "true\n"},
		"a directory":                {try("(File directory: '/') value", "x exists: 'etc'", ""), "true\n"},
		"a method of the program's":  {try("self", "x secret", "", "app/src/X.mag", "Main subclass: Object\n  classMethod: secret [ ^File exists: '/' ]\n"), "true\n"},
		"in the place of a class":    {try("3", "Json encode: x", "", "app/src/X.mag", "Main subclass: Object\n  classMethod: x [ ^Json encode: 3 ]\n", "lib/src/Json.mag", "Json subclass: Object\n  classMethod: encode: x [ ^'mine' ]\n"), "mine\n"},
		"of the program's":           {try("(Json encode: 3)", "x", "", "lib/src/Json.mag", "Json subclass: Object\n  classMethod: encode: x [ ^'replaced' ]\n"), "3\n"},
		"in the place of a trait":    {try("(X new max: X new)", "x printString", "", "app/src/X.mag", "X subclass: Object\n  include: Comparable\n  method: < x [ ^false ]\n", "lib/src/T.mag", "Comparable trait\n  method: max: x [ ^'replaced' ]\n"), "a X\n"},
		"the namespace of a program": {try("3", "3", "", "app/src/lib/X.mag", "X subclass: Object\n", "app/src/mylib/X.mag", "X subclass: Object\n"), "is in the namespace Mylib, which is that of the dependency mylib"},

		"a dependency of its own":             {try("3", "Other x", "", "lib/maggie.toml", "[project]\nname = 'mylib'\n[dependencies]\nother = {path = '../other'}\n", "other/src/O.mag", "Other subclass: Object\n  classMethod: x [ ^File exists: '/' ]\n"), "the dependency other may not use\n  File"},
		"which it gives what it has not":      {try("3", "Other x", "", "lib/maggie.toml", "[project]\nname = 'mylib'\n[dependencies]\nother = {path = '../other', uses = ['File']}\n", "other/src/O.mag", "Other subclass: Object\n  classMethod: x [ ^File exists: '/' ]\n"), "the dependency mylib lets other use File, but may not use that itself"},
		"which it gives what it has":          {try("3", "Other x", "'File'", "lib/maggie.toml", "[project]\nname = 'mylib'\n[dependencies]\nother = {path = '../other', uses = ['File']}\n", "other/src/O.mag", "Other subclass: Object\n  classMethod: x [ ^File exists: '/' ]\n"), "true\n"},
		"two dependencies with the same name": {try("Twice", "3", "", "lib/maggie.toml", "[project]\nname = 'mylib'\n[dependencies]\nother = {path = '../other'}\n", "other/src/O.mag", "Twice subclass: Object\n", "lib/src/T.mag", "Twice subclass: Object\n"), "Twice could be Mylib::Twice or Other::Src::Twice; say which"},

		"replacing a method of the library": {try("3", "x", "", "app/src/X.mag", "String subclass: Object\n  method: isEmpty [ ^true ]\n  method: isMine [ ^true ]\n"), "X.mag:2:3: warning: this replaces String>>isEmpty of the library, for all code\n"},
	} {
		t.Run(name, func(t *testing.T) {
			t.Parallel()
			dir := t.TempDir()
			fill := func(text, value string) string { return strings.ReplaceAll(text, "%s", value) }
			files := map[string]string{
				"app/maggie.toml":  "[project]\nname = 'app'\n[source]\nentry = 'Main.start'\n[dependencies]\nmylib = {path = '../lib', uses = [" + test.files[2] + "]}\n",
				"lib/maggie.toml":  "[project]\nname = 'mylib'\n",
				"app/src/Main.mag": fill(app, test.files[0]),
				"lib/src/Lib.mag":  fill(lib, test.files[1]),
			}
			for i := 3; i < len(test.files); i += 2 {
				files[test.files[i]] = test.files[i+1]
			}
			for name, text := range files {
				write(filepath.Join(dir, name), text)
			}
			cmd := exec.Command(os.Args[0], "run", "-A")
			cmd.Dir, cmd.Env = filepath.Join(dir, "app"), append(os.Environ(), "TEST_AS_MAG=1")
			if out, _ := cmd.CombinedOutput(); !strings.Contains(string(out), test.want) {
				t.Errorf("%q\nprinted %q\nbut want %q", files, out, test.want)
			}
		})
	}
}

// A dependency can use no more once the program was built.
func TestDependencyAuthority_Image(t *testing.T) {
	dir := t.TempDir()
	for name, text := range map[string]string{
		"app/maggie.toml":  "[project]\nname = 'app'\n[source]\nentry = 'Main.start'\n[dependencies]\nmylib = {path = '../lib'}\n",
		"lib/maggie.toml":  "[project]\nname = 'mylib'\n",
		"app/src/Main.mag": "Main subclass: Object\n  classMethod: start [ ([Lib try: 3] on: Error do: [:e | e description]) println ]\n",
		"lib/src/Lib.mag":  "Lib subclass: Object\n  classMethod: try: x [ ^Toml decodeFile: '/x' ]\n",
	} {
		name = filepath.Join(dir, name)
		if err := os.MkdirAll(filepath.Dir(name), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(name, []byte(text), 0o600); err != nil {
			t.Fatal(err)
		}
	}
	run := func(program string, args ...string) string {
		cmd := exec.Command(program, args...)
		cmd.Dir, cmd.Env = filepath.Join(dir, "app"), append(os.Environ(), "TEST_AS_MAG=1")
		out, _ := cmd.CombinedOutput()
		return string(out)
	}
	built := run(os.Args[0], "build", "-o", "app")
	if out := run(filepath.Join(dir, "app", "app")); !strings.Contains(out, "needs File, which the dependency mylib may not use") {
		t.Errorf("%s\nprinted %q", built, out)
	}
}

func TestDependencyAuthority_Go(t *testing.T) {
	dir := t.TempDir()
	if err := os.WriteFile(filepath.Join(dir, "maggie.toml"), []byte("[project]\nname = 'mylib'\n[[go-wrap.packages]]\nimport = 'os'\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	for uses, want := range map[string]int{"": 0, "Go": 1} {
		m := &manifest.Manifest{Dir: t.TempDir(), Dependencies: map[string]manifest.Dependency{"mylib": {Path: dir, Uses: []string{uses}}}}
		packages, _, _, err := collectDepGoWrapPackages(m, false)
		if len(packages) != want || (err == nil) != (want == 1) {
			t.Errorf("uses %q: %v, %v", uses, packages, err)
		}
	}
}
