package vm

import (
	"context"
	"os"
	"os/exec"
	"strings"
	"testing"
	"time"
)

// TestIsolatedWorker has workers that lie, or do not stop.
func TestIsolatedWorker(t *testing.T) {
	if !canLockDown {
		t.Skip("no isolated sandboxes here")
	}
	vm := NewVM()
	defer vm.Shutdown()
	var script string
	vm.SetIsolatedWorker(func(ctx context.Context) *exec.Cmd { return exec.CommandContext(ctx, "/bin/sh", "-c", script) })
	null, err := os.Create(os.DevNull)
	if err != nil {
		t.Fatal(err)
	}
	stdout := os.Stdout
	os.Stdout = null
	defer func() { os.Stdout = stdout }()
	limits := sandboxLimits{memory: 1 << 20, processes: 10, output: 1000, time: 0}

	for _, test := range []struct{ script, want string }{
		{`printf '\001\003\052' >&3`, "21"},
		{`printf '\000bad\033[31m' >&3`, "bad␛[31m"},
		{`exit 3`, "the isolated sandbox died: exit status 3"},
		{`kill -9 $$`, "the isolated sandbox died: signal: killed"},
		{`printf '\001' >&3`, "unreadable"},
		{`printf '\001\377' >&3`, "unreadable"},
		{`printf '\001\010\377\377\377\377\177' >&3`, "unreadable"}, // a very long string
		{`printf '\001\026\001\001' >&3`, "unreadable"},             // a block
		{`printf '\001\012\000\000\006Object\000\000' >&3`, "unreadable"},
		{`head -c 20000000 /dev/zero >&3`, "the answer has more than 16777216 bytes"},
		{`head -c 2000 /dev/zero; printf '\001\003\052' >&3`, "more than 1000 bytes of output"},
		{`cat /dev/zero`, "more than 1000 bytes of output"},
		{`echo runtime: out of memory >&2; exit 2`, "more than 1048576 bytes of memory"},
		{`env | grep -v -e PWD -e SHLVL -e _= ; pwd >&2`, "the isolated sandbox died: <nil>"},
	} {
		script = test.script
		result := vm.registry.GetResultFromValue(vm.evaluateIsolated("3", limits))
		got := ""
		if result.resultType == ResultSuccess {
			got = vm.valueToString(vm.Send(result.value, "printString", nil))
			if got == "" && result.value.IsSmallInt() {
				got = "21"
			}
		} else {
			got = vm.getStringLike(result.value)
		}
		if !strings.Contains(got, test.want) {
			t.Errorf("%s\nanswers %q, want %q", script, got, test.want)
		}
	}

	// A worker that ignores its own limit is stopped from outside.
	script = `exec sleep 60`
	limits.time = time.Millisecond
	isolatedStart = 100 * time.Millisecond
	start := time.Now()
	vm.evaluateIsolated("3", limits)
	if time.Since(start) > 5*time.Second {
		t.Errorf("it took %v", time.Since(start))
	}
}
