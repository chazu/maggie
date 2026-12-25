package vm

import (
	"fmt"
	"unicode"
)

// registerCharacterPrimitives registers primitives on CharacterClass.
func (vm *VM) registerCharacterPrimitives() {
	c := vm.CharacterClass

	// --- Instance methods ---

	// value - return code point as SmallInt
	c.AddMethod0(vm.Selectors, "value", func(_ *VM, recv Value) Value {
		return FromSmallInt(int64(GetCharacterCodePoint(recv)))
	})

	c.AddMethod0(vm.Selectors, "asString", func(v *VM, recv Value) Value {
		return v.registry.NewStringValue(string(GetCharacterCodePoint(recv)))
	})
	c.AddMethod0(vm.Selectors, "asSymbol", func(v *VM, recv Value) Value {
		return v.Symbols.SymbolValue(string(GetCharacterCodePoint(recv)))
	})

	// printString - $a, or Character value: 13 for one that cannot be seen
	c.AddMethod0(vm.Selectors, "printString", func(v *VM, recv Value) Value {
		cp := GetCharacterCodePoint(recv)
		if cp != ' ' && !unicode.IsPrint(cp) {
			return v.registry.NewStringValue(fmt.Sprintf("Character value: %d", cp))
		}
		return v.registry.NewStringValue("$" + string(cp))
	})

	// isLetter
	c.AddMethod0(vm.Selectors, "isLetter", func(_ *VM, recv Value) Value {
		return FromBool(unicode.IsLetter(GetCharacterCodePoint(recv)))
	})

	// isDigit
	c.AddMethod0(vm.Selectors, "isDigit", func(_ *VM, recv Value) Value {
		return FromBool(unicode.IsDigit(GetCharacterCodePoint(recv)))
	})

	// isSeparator
	c.AddMethod0(vm.Selectors, "isSeparator", func(_ *VM, recv Value) Value {
		return FromBool(unicode.IsSpace(GetCharacterCodePoint(recv)))
	})

	// isUppercase
	c.AddMethod0(vm.Selectors, "isUppercase", func(_ *VM, recv Value) Value {
		return FromBool(unicode.IsUpper(GetCharacterCodePoint(recv)))
	})

	// isLowercase
	c.AddMethod0(vm.Selectors, "isLowercase", func(_ *VM, recv Value) Value {
		return FromBool(unicode.IsLower(GetCharacterCodePoint(recv)))
	})

	// asUppercase - return uppercase Character
	c.AddMethod0(vm.Selectors, "asUppercase", func(_ *VM, recv Value) Value {
		return FromCharacter(unicode.ToUpper(GetCharacterCodePoint(recv)))
	})

	// asLowercase - return lowercase Character
	c.AddMethod0(vm.Selectors, "asLowercase", func(_ *VM, recv Value) Value {
		return FromCharacter(unicode.ToLower(GetCharacterCodePoint(recv)))
	})

	for _, cmp := range numberComparisons {
		c.AddMethod1(vm.Selectors, cmp.selector, func(v *VM, recv, other Value) Value {
			if !IsCharacterValue(other) {
				return v.SignalTypeError(cmp.selector, 1, "a Character", other)
			}
			return FromBool(cmp.holds(int(GetCharacterCodePoint(recv) - GetCharacterCodePoint(other))))
		})
	}

	// --- Class methods ---

	// value: anInteger - create character from code point
	// Only valid Unicode scalar values are accepted: anything else would be
	// OR'd into the NaN-box marker bits and decode as a different immediate.
	c.AddClassMethod1(vm.Selectors, "value:", func(v *VM, recv Value, arg Value) Value {
		if !arg.IsSmallInt() {
			return v.SignalTypeError("value:", 1, "a SmallInteger", arg)
		}
		n := arg.SmallInt()
		if n < 0 || n > unicode.MaxRune || (n >= 0xD800 && n <= 0xDFFF) {
			return v.SignalPrimitiveError("Character value:",
				fmt.Sprintf("%d is not a valid Unicode code point", n))
		}
		return FromCharacter(rune(n))
	})

	// Character constants
	c.AddClassMethod0(vm.Selectors, "space", func(_ *VM, recv Value) Value {
		return FromCharacter(' ')
	})

	c.AddClassMethod0(vm.Selectors, "tab", func(_ *VM, recv Value) Value {
		return FromCharacter('\t')
	})

	c.AddClassMethod0(vm.Selectors, "cr", func(_ *VM, recv Value) Value {
		return FromCharacter('\r')
	})

	c.AddClassMethod0(vm.Selectors, "lf", func(_ *VM, recv Value) Value {
		return FromCharacter('\n')
	})

	c.AddClassMethod0(vm.Selectors, "newline", func(_ *VM, recv Value) Value {
		return FromCharacter('\n')
	})
}
