package compiler

import (
	"testing"

	"github.com/chazu/maggie/vm"
)

// Assignment used to emit STORE (which leaves the value) followed by a PUSH of
// the same variable. Answers were right, so nothing failed, but each
// assignment leaked a stack slot: a loop grew the stack by one per iteration
// and kept every value it had ever assigned alive.
func TestAssignmentLeavesOneValue(t *testing.T) {
	sources := map[string]string{
		"temp":          "m\n | i | i := 0. i := 1. ^i",
		"argument":      "m: a\n a := 3. ^a",
		"instance var":  "m\n x := 0. x := 1. ^x",
		"global":        "m\n G := 0. G := 1. ^G",
		"chained":       "m\n | a b | a := b := 1. ^a + b",
		"while loop":    "m\n | i | i := 0. [i < 9] whileTrue: [i := i + 1]. ^i",
		"nil body":      "m\n | i | i := 0. [i < 9] whileTrue: [i := i + 1. nil]. ^i",
		"nested loops":  "m\n | i j | i := 0. [i < 9] whileTrue: [j := 0. [j < i] whileTrue: [j := j + 1]. i := i + 1]. ^j",
		"conditional":   "m\n | i | i := 3. i > 2 ifTrue: [i := 4] ifFalse: [i := 5. i := 6]. ^i",
		"cell":          "m\n | i b | i := 0. b := [i := i + 1]. b value. i := 7. ^i",
		"captured cell": "m\n | i | i := 0. [ [i := i + 1. i := 2] value. i := 3 ] value. ^i",
		"block temps":   "m\n ^[:a | | t u | t := a. u := t. t := u. t] value: 1",
		"block loop":    "m\n ^[ | t | t := 0. [t < 5] whileTrue: [x := t. t := t + 1]. t ] value",
	}
	for name, src := range sources {
		t.Run(name, func(t *testing.T) {
			v := vm.NewVM()
			defer v.Shutdown()
			m, err := Compile(src, v.Selectors, v.Symbols, v.Registry(), []string{"x"})
			if err != nil {
				t.Fatal(err)
			}
			checkBalanced(t, m.Bytecode)
			for _, b := range m.Blocks {
				checkBalanced(t, b.Bytecode)
			}
		})
	}
}

func checkBalanced(t *testing.T, bc []byte) {
	t.Helper()
	if residue, err := vm.StackResidue(bc); err != nil || residue != 0 {
		t.Errorf("residue %d, err %v in:\n%s", residue, err, vm.Disassemble(bc))
	}
}

// A discarded global read still signals when the global is restricted, so the
// peephole pass must keep it, in methods and in blocks.
func TestPeepholeKeepsDiscardedGlobalRead(t *testing.T) {
	v := vm.NewVM()
	defer v.Shutdown()
	m, err := Compile("m\n File. ^[File. 1]", v.Selectors, v.Symbols, v.Registry(), nil)
	if err != nil {
		t.Fatal(err)
	}
	for _, bc := range [][]byte{m.Bytecode, m.Blocks[0].Bytecode} {
		if vm.Opcode(bc[0]) != vm.OpPushGlobal {
			t.Errorf("global read was removed:\n%s", vm.Disassemble(bc))
		}
	}
}
