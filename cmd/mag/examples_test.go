package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
)

// TestExamples runs the programs in examples/ and compares what they print.
func TestExamples(t *testing.T) {
	mag := filepath.Join(t.TempDir(), "mag")
	if out, err := exec.Command("go", "build", "-o", mag, ".").CombinedOutput(); err != nil {
		t.Fatalf("go build: %v\n%s", err, out)
	}
	run := func(name, dir, want string, args ...string) {
		t.Run(name, func(t *testing.T) {
			t.Parallel()
			cmd := exec.Command(mag, args...)
			cmd.Dir = dir
			out, err := cmd.CombinedOutput()
			if err != nil {
				t.Errorf("%v", err)
			}
			if string(out) != want {
				t.Errorf("printed\n%s\nbut want\n%s", out, want)
			}
		})
	}

	scripts, _ := filepath.Glob("../../examples/scripts/*.mag")
	if len(scripts) == 0 {
		t.Fatal("no scripts")
	}
	for _, script := range scripts {
		want, err := os.ReadFile(strings.TrimSuffix(script, ".mag") + ".out")
		if err != nil {
			t.Error(err)
			continue
		}
		run(filepath.Base(script), filepath.Dir(script), string(want), filepath.Base(script))
	}

	run("project", "../../examples/project", `Hello, World!
Good day, World. How do you do?
Hello, Alice!
Hello, Bob!
Hello, Charlie!
`, "-m", "GreetingApp::Main.start")
	run("testing", "../../examples/testing", "Running tests...\nAll tests passed!\nTests complete!\n", "test")
	run("jobqueue", "../../examples/jobqueue", "All was well.\n", "test")
	run("site", "../../examples/site", "All pages are fine.\n", "test")
	run("multi-target", "../../examples/multi-target", "CLI tool running!\n", "-m", "MultiTarget::CLI.main")
	run("cli", "../../examples/cli", "Hello, Ann\n", "demo.mag", "--allow-env=PP_DEMO_GREETING", "-m", "CliDemo::Main.start", "--", "greet", "--name", "Ann")
}
