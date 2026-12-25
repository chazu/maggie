package vm

import (
	"testing"
)

func TestNewStringValue(t *testing.T) {
	vm := NewVM()
	s := vm.registry.NewStringValue("hello")
	if !IsStringValue(s) {
		t.Error("NewStringValue did not create a string value")
	}

	content := vm.registry.GetStringContent(s)
	if content != "hello" {
		t.Errorf("GetStringContent returned %q, want %q", content, "hello")
	}
}

func TestIsStringValueFalse(t *testing.T) {
	// Regular symbol should not be a string
	sym := FromSymbolID(42)
	if IsStringValue(sym) {
		t.Error("Regular symbol should not be identified as a string")
	}

	// SmallInt should not be a string
	if IsStringValue(FromSmallInt(42)) {
		t.Error("SmallInt should not be identified as a string")
	}

	// Nil should not be a string
	if IsStringValue(Nil) {
		t.Error("Nil should not be identified as a string")
	}
}

func TestStringClassAssignment(t *testing.T) {
	vm := NewVM()

	s := vm.registry.NewStringValue("test")
	class := vm.ClassFor(s)

	// String values should be classified as StringClass
	if class != vm.StringClass {
		t.Errorf("String class is %v, want StringClass", class.Name)
	}
}

func TestCompareStrings(t *testing.T) {
	v := NewVM()

	// Equal strings (different Value objects, same content)
	s1 := v.registry.NewStringValue("hello")
	s2 := v.registry.NewStringValue("hello")
	if !v.registry.CompareStrings(s1, s2) {
		t.Error("CompareStrings returned false for equal strings")
	}

	// Unequal strings
	s3 := v.registry.NewStringValue("world")
	if v.registry.CompareStrings(s1, s3) {
		t.Error("CompareStrings returned true for unequal strings")
	}

	// Same Value (identity)
	if !v.registry.CompareStrings(s1, s1) {
		t.Error("CompareStrings returned false for identical value")
	}

	// Empty strings
	e1 := v.registry.NewStringValue("")
	e2 := v.registry.NewStringValue("")
	if !v.registry.CompareStrings(e1, e2) {
		t.Error("CompareStrings returned false for empty strings")
	}

	// Non-string values (symbol)
	sym := FromSymbolID(42)
	if v.registry.CompareStrings(sym, s1) {
		t.Error("CompareStrings returned true for symbol vs string")
	}

	// Non-symbol values
	num := FromSmallInt(42)
	if v.registry.CompareStrings(num, s1) {
		t.Error("CompareStrings returned true for integer vs string")
	}

	// Nil value
	if v.registry.CompareStrings(Nil, s1) {
		t.Error("CompareStrings returned true for Nil vs string")
	}
}
