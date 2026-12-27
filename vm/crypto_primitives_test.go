package vm

import (
	"crypto/sha256"
	"encoding/hex"
	"testing"
)

// helper: invoke a class-side method on a class and return the result.
func sendClass(t *testing.T, vm *VM, className, selector string, args ...Value) Value {
	t.Helper()
	cls, ok := vm.globals[className]
	if !ok {
		t.Fatalf("%s not registered", className)
	}
	return vm.Send(cls, selector, args)
}

func TestSha256HashKnownAnswers(t *testing.T) {
	vm := NewVM()

	empty := sendClass(t, vm, "Sha256", "hash:", vm.registry.NewStringValue(""))
	if got := vm.registry.GetStringContent(empty); got != "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855" {
		t.Fatalf("hash empty = %q", got)
	}

	abc := sendClass(t, vm, "Sha256", "hash:", vm.registry.NewStringValue("abc"))
	if got := vm.registry.GetStringContent(abc); got != "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" {
		t.Fatalf("hash abc = %q", got)
	}

	// hashBytes: returns raw 32 bytes
	sum := sha256.Sum256([]byte("abc"))
	raw := sendClass(t, vm, "Sha256", "hashBytes:", vm.registry.NewStringValue("abc"))
	got := string(vm.bytesOf(raw))
	if got != string(sum[:]) {
		t.Fatalf("hashBytes mismatch")
	}
}

func TestHexRoundtrip(t *testing.T) {
	vm := NewVM()
	cases := [][]byte{
		{},
		{0x00, 0xFF},
		{0xDE, 0xAD, 0xBE, 0xEF},
		[]byte("arbitrary binary \x00\x01\x02"),
	}
	for _, c := range cases {
		s := vm.newByteArray(c)
		asHex := vm.Send(s, "asHex", nil)
		if vm.registry.GetStringContent(asHex) != hex.EncodeToString(c) {
			t.Fatalf("asHex mismatch for %x", c)
		}
		back := vm.Send(vm.Send(asHex, "fromHex", nil), "value", nil)
		if string(vm.bytesOf(back)) != string(c) {
			t.Fatalf("fromHex roundtrip mismatch for %x", c)
		}
	}

	// malformed hex answers a Failure
	bad := vm.Send(vm.registry.NewStringValue("zz"), "fromHex", nil)
	if vm.Send(bad, "isFailure", nil) != True {
		t.Fatalf("fromHex of malformed input should answer a Failure")
	}
}
