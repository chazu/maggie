package main

import (
	"os"
	"path/filepath"
	"testing"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/types"
	"github.com/chazu/maggie/vm"
)

// A class defined in a later file of the check set must be a known type in
// an earlier one: every file's classes are declared before any is checked.
func TestTypecheckFilesDeclaresAllClassesFirst(t *testing.T) {
	dir := t.TempDir()
	a := filepath.Join(dir, "a.mag")
	b := filepath.Join(dir, "b.mag")
	if err := os.WriteFile(a, []byte("User subclass: Object\n  method: p: x <Point9> ^<Point9> [ ^x ]\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(b, []byte("Point9 subclass: Object\n  method: me ^<Point9> [ ^self ]\n"), 0o644); err != nil {
		t.Fatal(err)
	}

	checker := types.NewChecker(vm.NewVM())
	if parseErrors := typecheckFiles(checker, []string{a, b}); parseErrors != 0 {
		t.Fatalf("unexpected parse errors: %d", parseErrors)
	}
	if len(checker.Diagnostics) != 0 {
		t.Errorf("expected no diagnostics, got %v", checker.Diagnostics)
	}
}

func TestLibTypechecks(t *testing.T) {
	files, err := collectMagFiles([]string{"../../lib"})
	if err != nil {
		t.Fatal(err)
	}
	v := vm.NewVM()
	if err := v.LoadImageFromBytes(embeddedImage); err != nil {
		t.Fatal(err)
	}
	checker := types.NewChecker(v)
	if parseErrors := typecheckFiles(checker, files); parseErrors != 0 {
		t.Fatalf("%d parse errors", parseErrors)
	}
	for _, d := range checker.Diagnostics {
		t.Error(d)
	}

	// The checks made when a file is loaded.
	for _, file := range files {
		source, err := os.ReadFile(file)
		if err != nil {
			t.Fatal(err)
		}
		sf, err := compiler.ParseSourceFileFromString(string(source))
		if err != nil {
			t.Fatal(err)
		}
		namespace := ""
		if sf.Namespace != nil {
			namespace = sf.Namespace.Name
		}
		for _, w := range compiler.CheckSourceFile(v, sf, namespace, sf.ImportPaths()) {
			t.Errorf("%s: %s", file, w)
		}
	}
}
