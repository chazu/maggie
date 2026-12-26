package main

import (
	"encoding/json"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
)

// checkJSON runs mag check --json in a directory with the given files.
func checkJSON(t *testing.T, mag string, files map[string]string, exit int, args ...string) checkReport {
	t.Helper()
	dir := t.TempDir()
	for name, content := range files {
		path := filepath.Join(dir, name)
		if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(content), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	cmd := exec.Command(mag, append([]string{"check", "--json"}, args...)...)
	cmd.Dir = dir
	out, err := cmd.Output()
	if got := cmd.ProcessState.ExitCode(); got != exit {
		t.Errorf("exit code %d (%v), want %d; printed\n%s", got, err, exit, out)
	}
	var report checkReport
	if err := json.Unmarshal(out, &report); err != nil && exit != 2 {
		t.Fatalf("%v in\n%s", err, out)
	}
	return report
}

func problemLines(r checkReport) string {
	var b strings.Builder
	for _, p := range r.Problems {
		fmt.Fprintf(&b, "%s:%d:%d %s %s\n", p.File, p.Line, p.Column, p.Kind, p.Message)
	}
	return b.String()
}

const checkManifest = `[project]
name = "shop"

[source]
dirs = ["src"]
exclude = ["*Draft.mag"]

[test]
dirs = ["test"]
entry = "ShopTest.run"
`

func TestCheck(t *testing.T) {
	mag := filepath.Join(t.TempDir(), "mag")
	if out, err := exec.Command("go", "build", "-o", mag, ".").CombinedOutput(); err != nil {
		t.Fatalf("go build: %v\n%s", err, out)
	}

	const cart = `"""
A cart.

` + "```test" + `
Cart new total >>> 1
` + "```" + `
"""
Cart subclass: Object
  instanceVars: items <OrderedCollection>

  method: initialize [ items := OrderedCollection new ]

  """
  ` + "```test" + `
  Cart new total >>> 0
  Cart new last >>> 0
  ` + "```" + `
  """
  method: total ^<Integer> ! <Pure> [
      items  size println.
      ^items inject: 0 into: [:a :b | a + b]
  ]

  method: last [ items ad: 3. ^Crt ]

  method: name ^<String> [ ^items size ]
`
	const shopTest = "ShopTest subclass: Object\n\n  classMethod: run [\n      'testing' println.\n      ^Cart new total\n  ]\n"
	project := map[string]string{
		"maggie.toml":       checkManifest,
		"src/Cart.mag":      cart,
		"src/CartDraft.mag": "not Maggie [",
		"test/ShopTest.mag": shopTest,
	}

	for _, test := range []struct {
		name     string
		files    map[string]string
		args     []string
		exit     int
		problems string
		summary  string
	}{
		{"everything", project, nil, 1, `src/Cart.mag:5:1 example Cart new total >>> 1: got 0
src/Cart.mag:16:3 example Cart new last >>> 0: runtime: MessageNotUnderstood: an OrderedCollection does not understand #ad:
src/Cart.mag:20:1 format mag fmt would change this
src/Cart.mag:20:7 effect total is declared <Pure>, but println has the effect <IO>: Object>>println
src/Cart.mag:24:18 name no class implements 'ad:'
src/Cart.mag:24:32 name 'Crt' is not defined
src/Cart.mag:26:3 type inferred return type Integer is not assignable to declared String
`, "tests"},
		{"one file", project, []string{"test/ShopTest.mag"}, 0, "", "0 problems in 1 file"},
		{"clean", map[string]string{"A.mag": "A subclass: Object\n\n  method: b [ ^3 ]\n"}, nil, 0, "", "0 problems in 1 file"},
		{"scripts", map[string]string{
			"a.mag": "Thing subclass: Object\n  instanceVars: a\nThing new println\n",
			"b.mag": "Thing subclass: Object\n  instanceVars: b c\n\nNothing println\n",
		}, nil, 1, "a.mag:3:1 format mag fmt would change this\nb.mag:4:1 name 'Nothing' is not defined\n", "2 problems in 2 files"},
		{"syntax", map[string]string{"A.mag": "A subclass: Object\n\n  method: b [ ^3 + ]\n\n  method: c [ ^]\n", "B.mag": "3  println\n"}, nil, 1,
			"A.mag:3:20 syntax unexpected token: ]\nA.mag:5:16 syntax unexpected token: ]\nB.mag:1:1 format mag fmt would change this\n", "not checked: load, name, type, effect, example, test"},
		{"superclass", map[string]string{"A.mag": "A subclass: B\n\n  method: b [ ^3 ]\n"}, nil, 1,
			"A.mag:1:1 load class A: superclass B not found\n", "not checked: name"},
		{"directory", map[string]string{"maggie.toml": checkManifest}, []string{"."}, 2, "", ""},
		{"no source", map[string]string{"maggie.toml": checkManifest, "test/ShopTest.mag": shopTest}, nil, 1,
			"maggie.toml:0:0 load the source directory src does not exist\n", "1 problem in 1 file"},
		{"exit", map[string]string{"A.mag": "\"\"\"\n```test\nSystem exit: 0\n```\n\"\"\"\nA subclass: Object\n"}, nil, 1,
			":0:0 example the examples ended the program: one may send System exit:\n", ""},
		{"endless", map[string]string{"A.mag": "\"\"\"\n```test\n[true] whileTrue\n```\n\"\"\"\nA subclass: Object\n"}, []string{"--timeout", "300"}, 1,
			":0:0 example the examples did not all run: it did not end within 300ms\n", ""},
		{"not run", map[string]string{"A.mag": "\"\"\"\n```test\n1 >>> 2\n```\n\"\"\"\nA subclass: Object\n"}, []string{"--no-run"}, 0,
			"", "not checked: example, test"},
		{"permissions", map[string]string{"A.mag": "\"\"\"\n```test\n(File exists: '/etc/passwd') >>> true\n```\n\"\"\"\nA subclass: Object\n"}, nil, 1,
			"A.mag:3:1 example (File exists: '/etc/passwd') >>> true: runtime: PermissionDenied", ""},
		{"permitted", map[string]string{"A.mag": "\"\"\"\n```test\n(File exists: '/etc/passwd') >>> true\n```\n\"\"\"\nA subclass: Object\n"}, []string{"--allow-read"}, 0, "", "1 example run"},
		{"namespaces", map[string]string{
			"maggie.toml":    "[project]\nname = \"n\"\n[source]\ndirs = [\"src\"]\n",
			"src/app/A.mag":  "import: 'Lib'\n\n\"\"\"\n```test\nA new b size >>> 3\nB new size >>> 3\n```\n\"\"\"\nA subclass: Object\n\n  method: b ^<B> ! <Pure> [ ^B new ]\n\n  method: c ! <Pure> [ self b shout ]\n",
			"src/lib/B.mag":  "B subclass: Object\n\n  method: size [ ^3 ]\n\n  method: shout [ 'B' println ]\n",
			"src/lib/C.mag":  "C subclass: B\n\n  method: size [ ^super size + 1 ]\n",
			"src/lib/C2.mag": "C subclass: B\n\n  method: twice [ ^self size * 2 ]\n",
		}, nil, 1, "src/app/A.mag:13:24 effect c is declared <Pure>, but shout has the effect <IO>: Lib::B>>shout, String>>println\n", "2 examples run"},
	} {
		t.Run(test.name, func(t *testing.T) {
			t.Parallel()
			report := checkJSON(t, mag, test.files, test.exit, test.args...)
			if test.exit == 2 {
				return
			}
			got := problemLines(report)
			for _, want := range strings.SplitAfter(test.problems, "\n") {
				if !strings.Contains(got, strings.TrimSuffix(want, "\n")) {
					t.Errorf("reports\n%sbut not\n%s", got, want)
				}
			}
			if test.problems == "" && got != "" {
				t.Errorf("reports\n%s", got)
			}
			if report.OK != (test.exit == 0) || report.Problems == nil || report.Skipped == nil {
				t.Errorf("ok is %v, problems %v, skipped %v", report.OK, report.Problems, report.Skipped)
			}
			if !strings.Contains(report.summary(), test.summary) {
				t.Errorf("summary %q, want %q in it", report.summary(), test.summary)
			}
		})
	}

	t.Run("failing tests", func(t *testing.T) {
		t.Parallel()
		report := checkJSON(t, mag, map[string]string{
			"maggie.toml":       checkManifest,
			"src/Cart.mag":      "Cart subclass: Object\n",
			"test/ShopTest.mag": "ShopTest subclass: Object\n\n  classMethod: run [\n      'one < two' println.\n      self error: 'no'\n  ]\n",
		}, 1)
		if report.Tests != "failed" || len(report.Problems) != 1 || report.Problems[0].Kind != "test" || !strings.Contains(report.Problems[0].Output, "one < two\n") {
			t.Errorf("got %+v", report)
		}
	})

	// The examples are what programs look like that this has no complaints about.
	examples, _ := filepath.Glob("../../examples/*/")
	for _, dir := range examples {
		if strings.Contains(dir, "gowrap") {
			continue // its Go packages are wrapped by a build
		}
		t.Run(filepath.Base(dir), func(t *testing.T) {
			t.Parallel()
			cmd := exec.Command(mag, "check")
			cmd.Dir = dir
			if out, err := cmd.CombinedOutput(); err != nil {
				t.Errorf("%v\n%s", err, out)
			}
		})
	}
}
