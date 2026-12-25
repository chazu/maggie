package vm

import (
	"fmt"
	"math"
	"math/big"
	"strings"
)

func (vm *VM) registerProquintPrimitives() {
	c := vm.createClass("Proquint", vm.ObjectClass)
	vm.globals["Proquint"] = vm.classValue(c)

	c.AddClassMethod1(vm.Selectors, "encode:", func(v *VM, _, arg Value) Value {
		n := v.uint64Arg("encode:", 1, arg)
		if n > math.MaxUint32 {
			return v.SignalPrimitiveError("encode:", "the argument needs more than 32 bits: use encode64:")
		}
		return v.registry.NewStringValue(proquint(n, 2))
	})
	c.AddClassMethod1(vm.Selectors, "encode64:", func(v *VM, _, arg Value) Value {
		return v.registry.NewStringValue(proquint(v.uint64Arg("encode64:", 1, arg), 4))
	})
	decode := func(selector string, words int) {
		c.AddClassMethod1(vm.Selectors, selector, func(v *VM, _, arg Value) Value {
			n, err := parseProquint(v.stringArg(selector, 1, arg), words)
			if err != nil {
				return v.newFailureResult(err.Error())
			}
			return v.newSuccessResult(v.registry.NewBigIntValue(new(big.Int).SetUint64(n)))
		})
	}
	decode("decode:", 2)
	decode("decode64:", 4)
}

// The letters that stand for four bits and for two.
const (
	proquintConsonants = "bdfghjklmnprstvz"
	proquintVowels     = "aiou"
)

// proquint writes n as the given number of words of 16 bits.
// See https://arxiv.org/html/0901.4016.
func proquint(n uint64, words int) string {
	var b strings.Builder
	for i := words - 1; i >= 0; i-- {
		w := n >> (16 * i)
		b.WriteByte(proquintConsonants[w>>12&15])
		b.WriteByte(proquintVowels[w>>10&3])
		b.WriteByte(proquintConsonants[w>>6&15])
		b.WriteByte(proquintVowels[w>>4&3])
		b.WriteByte(proquintConsonants[w&15])
		if i > 0 {
			b.WriteByte('-')
		}
	}
	return b.String()
}

func parseProquint(s string, words int) (uint64, error) {
	if len(s) != 6*words-1 {
		return 0, fmt.Errorf("%q does not consist of %d words of five letters", s, words)
	}
	var n uint64
	for i := range len(s) {
		letters, bits := proquintConsonants, 4
		switch i % 6 {
		case 1, 3:
			letters, bits = proquintVowels, 2
		case 5:
			letters, bits = "-", 0
		}
		digit := strings.IndexByte(letters, s[i])
		if digit < 0 {
			return 0, fmt.Errorf("%q cannot have %q at position %d", s, s[i], i+1)
		}
		n = n<<bits | uint64(digit)
	}
	return n, nil
}
