package main

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/chazu/maggie/pipeline"
	"github.com/chazu/maggie/vm"
)

// TestSmalltalk80Conformance runs the expressions in test/st80 against the
// shipped image. The format is described in test/st80/README.md.
func TestSmalltalk80Conformance(t *testing.T) {
	dir := filepath.Join("..", "..", "test", "st80")
	files, err := filepath.Glob(filepath.Join(dir, "*.st80"))
	if err != nil || len(files) == 0 {
		t.Fatalf("no conformance files in %s: %v", dir, err)
	}
	for _, file := range files {
		name := strings.TrimSuffix(filepath.Base(file), ".st80")
		t.Run(name, func(t *testing.T) {
			vmInst := newTestVM(t)
			defer vmInst.Shutdown()
			pipe := &pipeline.Pipeline{VM: vmInst}
			if _, err := pipe.CompilePath(filepath.Join(dir, "fixtures.mag")); err != nil {
				t.Fatalf("loading fixtures: %v", err)
			}
			for _, e := range readST80Entries(t, file) {
				if got := runST80Entry(vmInst, e); got != e.want {
					t.Errorf("%s:%d: %s\n\tgot  %s\n\twant %s", filepath.Base(file), e.line, e.code, got, e.want)
				}
			}
		})
	}
}

type st80Entry struct {
	line       int
	code, want string
}

func readST80Entries(t *testing.T, file string) []st80Entry {
	data, err := os.ReadFile(file)
	if err != nil {
		t.Fatal(err)
	}
	var entries []st80Entry
	var pending []string
	start := 0
	for n, line := range strings.Split(string(data), "\n") {
		if len(pending) == 0 {
			if strings.TrimSpace(line) == "" || strings.HasPrefix(line, `"`) {
				continue
			}
			start = n + 1
		}
		code, want, done := strings.Cut(line, " ==> ")
		pending = append(pending, code)
		if done {
			entries = append(entries, st80Entry{start, strings.Join(pending, "\n"), want})
			pending = nil
		}
	}
	if len(pending) > 0 {
		t.Fatalf("%s:%d: entry has no ==>", file, start)
	}
	return entries
}

// runST80Entry answers the printString of the entry's value, or "!Name" if it
// signalled. Where the entry expects an exception that the signalled one
// inherits from, it answers the expected name.
func runST80Entry(vmInst *vm.VM, e st80Entry) (got string) {
	defer func() {
		r := recover()
		if r == nil {
			return
		}
		sig, ok := r.(vm.SignaledException)
		if !ok {
			got = fmt.Sprintf("Go panic: %v", r)
			return
		}
		for c := sig.Object.ExceptionClass; c != nil; c = c.Superclass {
			if "!"+c.Name == e.want {
				got = e.want
				return
			}
		}
		got = "!" + sig.Object.ExceptionClass.Name + " " + vmInst.DescribePanic(r)
	}()
	method, err := vmInst.CompileExpression(e.code)
	if err != nil {
		return "compile error: " + err.Error()
	}
	result := vmInst.Execute(method, vm.Nil, nil)
	str := vmInst.Send(result, "printString", nil)
	if !vm.IsStringValue(str) {
		return "printString did not answer a String"
	}
	return vmInst.Registry().GetStringContent(str)
}
