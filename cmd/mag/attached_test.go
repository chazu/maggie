package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
)

// What mag build makes runs anywhere, takes its arguments itself, and may use what
// maggie.toml says. Building takes nothing but mag.
func TestBuiltProgram(t *testing.T) {
	dir := t.TempDir()
	for name, text := range map[string]string{
		"maggie.toml": "[project]\nname = 'app'\nnamespace = 'App'\n[source]\nentry = 'Main.start'\n[permissions]\nread = ['data']\n",
		"data/x.txt":  "from a file",
		"src/Main.mag": `namespace: 'App'

Main subclass: Object
  classMethod: start [
      | args |
      args := System args.
      args isEmpty ifTrue: [^0].
      args first = 'read' ifTrue: [(File readFileContents: (args at: 2)) value println. ^0].
      args first = 'fail' ifTrue: [^nil foo].
      args first = 'isolated' ifTrue: [(Sandbox new evaluateIsolated: '3 + 4') println. ^0].
      args println.
      ^7
  ]
`,
	} {
		name = filepath.Join(dir, name)
		if err := os.MkdirAll(filepath.Dir(name), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(name, []byte(text), 0o600); err != nil {
			t.Fatal(err)
		}
	}
	run := func(program string, args ...string) (string, int) {
		cmd := exec.Command(program, args...)
		cmd.Dir, cmd.Env = dir, []string{"HOME=" + dir, "PATH=/nowhere", "TEST_AS_MAG=1"}
		out, _ := cmd.CombinedOutput()
		return string(out), cmd.ProcessState.ExitCode()
	}
	app, full := filepath.Join(dir, "app"), filepath.Join(dir, "full")
	for range 2 { // the second time, app is there
		if out, code := run(os.Args[0], "build", "-o", "app"); code != 0 {
			t.Fatal(out)
		}
	}
	if out, code := run(os.Args[0], "build", "--full", "-o", "full"); code != 0 {
		t.Fatal(out)
	}
	for _, test := range []struct {
		program, args, want string
		code                int
	}{
		{app, "", "", 0},
		{app, "-v --help x", "#('-v' '--help' 'x')\n", 7},
		{app, "read data/x.txt", "from a file\n", 0},
		{app, "read maggie.toml", "PermissionDenied", 1},
		{app, "read data/x.txt -A", "from a file\n", 0},
		{app, "read maggie.toml -A", "PermissionDenied", 1},
		{app, "fail", "MessageNotUnderstood: nil does not understand #foo", 1},
		{app, "isolated", "7", 0},
		{full, "", "", 0},
		{full, "version", "mag ", 0},
		{full, "-- read data/x.txt", "from a file\n", 0},
	} {
		if out, code := run(test.program, strings.Fields(test.args)...); !strings.Contains(out, test.want) || code != test.code {
			t.Errorf("%s %s: exit code %d\n%s", filepath.Base(test.program), test.args, code, out)
		}
	}

	// A program that a damaged copy holds is not run, and it is not mag either.
	data, err := os.ReadFile(app)
	if err != nil {
		t.Fatal(err)
	}
	copy(data[len(data)-int(attachedTail):], "\xff\xff\xff\xff\xff\xff\xff\x7f")
	if err := os.WriteFile(filepath.Join(dir, "damaged"), data, 0o700); err != nil {
		t.Fatal(err)
	}
	if out, code := run(filepath.Join(dir, "damaged")); code != 1 || !strings.Contains(out, "damaged") {
		t.Errorf("exit code %d\n%s", code, out)
	}
}
