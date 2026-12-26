package main

import (
	"encoding/json"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
	"time"
)

// TestAudit runs a program that uses all kinds of things, and may not touch the
// log of that.
func TestAudit(t *testing.T) {
	dir, err := filepath.EvalSymlinks(t.TempDir())
	if err != nil {
		t.Fatal(err)
	}
	source := `
Main subclass: Object
  classMethod: try: aBlock [ ^aBlock on: Error do: [:e | e description] ]
  classMethod: start [
      File writeFileContents: 'data/x' contents: 'x'.
      self try: [File exists: '/etc'].
      (Sandbox new give: (File directory: 'data') value as: #data) evaluate: 'data readFileContents: ''x'''.
      Sandbox new evaluate: '100 timesRepeat: [[File] on: Error do: [:e | nil]]'.
      ExternalProcess run: 'echo' args: #('hello').
      self try: [System env: 'HOME'].
      self try: [HttpClient new get: 'http://localhost:1/'].
      (self try: [File writeFileContents: 'data/log' contents: '']) println.
      (self try: [File delete: 'data/log']) println.
      (self try: [File rename: 'data' to: 'other']) println
  ]
`
	if err := os.WriteFile(filepath.Join(dir, "main.mag"), []byte(source), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := os.Mkdir(filepath.Join(dir, "data"), 0o755); err != nil {
		t.Fatal(err)
	}
	cmd := exec.Command(os.Args[0], "main.mag", "-m", "Main.start", "--allow-read=data", "--allow-write=.", "--allow-run=echo", "--audit=data/log")
	cmd.Dir, cmd.Env = dir, append(os.Environ(), "TEST_AS_MAG=1")
	out, err := cmd.CombinedOutput()
	if err != nil || strings.Count(string(out), "may not change its audit log") != 3 {
		t.Errorf("%v: %s", err, out)
	}
	log, err := os.ReadFile(filepath.Join(dir, "data", "log"))
	if err != nil {
		t.Fatal(err)
	}
	var got []string
	for line := range strings.Lines(string(log)) {
		var e struct {
			Time             time.Time
			Use, Name, Args  string
			Allowed, Sandbox bool
			By               string
		}
		if err := json.Unmarshal([]byte(line), &e); err != nil || time.Since(e.Time) > time.Minute || !strings.Contains(e.By, " at line ") {
			t.Errorf("%v %s", err, line)
		}
		got = append(got, fmt.Sprint(e.Use, " ", strings.Replace(e.Name, dir, ".", 1), " ", e.Args, e.Allowed, e.Sandbox))
	}
	want := `write ./data/x true false
read /etc false false
read ./data true false
read ./data/x true true
global File false true
run echo ["hello"]true false
env HOME false false
net localhost:1 false false
write ./data/log false false
write ./data/log false false
write ./data false false`
	if strings.Join(got, "\n") != want {
		t.Errorf("the log is\n%s", log)
	}
}
