package main

import (
	"os"
	"slices"
	"strings"
	"testing"
)

// TestProtocolIsKept has the promise in docs/COMPATIBILITY.md about the library:
// what is in docs/protocol.txt stays. KEEP=1 adds what is new to that file.
func TestProtocolIsKept(t *testing.T) {
	const file = "../../docs/protocol.txt"
	text, err := os.ReadFile(file)
	if err != nil {
		t.Fatal(err)
	}
	promised := strings.Split(strings.TrimSpace(string(text)), "\n")
	v := newTestVM(t)
	understood := map[string]bool{} // with what is inherited
	var defined []string
	for _, class := range v.Classes.All() {
		if isNonCoreHelpClass(class) {
			continue
		}
		name := apiClassName(class)
		defined = append(defined, name)
		understood[name] = true
		for _, m := range apiSelectors(class.VTable, v.Selectors) {
			defined = append(defined, name+">>"+m.Selector)
		}
		for _, m := range apiSelectors(class.ClassVTable, v.Selectors) {
			defined = append(defined, name+" class>>"+m.Selector)
		}
		for c := class; c != nil; c = c.Superclass {
			for _, m := range apiSelectors(c.VTable, v.Selectors) {
				understood[name+">>"+m.Selector] = true
			}
			for _, m := range apiSelectors(c.ClassVTable, v.Selectors) {
				understood[name+" class>>"+m.Selector] = true
			}
		}
	}
	for _, name := range promised {
		if !understood[name] {
			t.Errorf("%s is gone. Programs use it: see docs/COMPATIBILITY.md", name)
		}
	}
	slices.Sort(defined)
	var added []string
	for _, name := range defined {
		if !slices.Contains(promised, name) {
			added = append(added, name)
		}
	}
	if len(added) == 0 {
		return
	}
	if os.Getenv("KEEP") == "" {
		t.Errorf("new, and to be kept from now on:\n%s\nIf that is what you want: KEEP=1 go test ./cmd/mag -run TestProtocolIsKept", strings.Join(added, "\n"))
		return
	}
	all := append(promised, added...)
	slices.Sort(all)
	if err := os.WriteFile(file, []byte(strings.TrimSpace(strings.Join(slices.Compact(all), "\n"))+"\n"), 0o644); err != nil {
		t.Fatal(err)
	}
}
