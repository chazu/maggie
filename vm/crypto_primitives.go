package vm

import (
	"crypto/sha256"
	"encoding/hex"
)

// registerCryptoPrimitives registers Sha256, a thin wrapper around Go's, and
// hex helpers on String and ByteArray.
//
// Binary results are ByteArrays. Arguments may be a ByteArray or a String,
// which stands for its UTF-8 bytes.
func (vm *VM) registerCryptoPrimitives() {
	vm.registerSha256Primitives()
	vm.registerHexPrimitives()
}

func (vm *VM) registerSha256Primitives() {
	c := vm.createClass("Sha256", vm.ObjectClass)
	vm.globals["Sha256"] = vm.classValue(c)

	// Sha256 hash: aByteArrayOrString — returns lowercase hex string
	c.AddClassMethod1(vm.Selectors, "hash:", func(v *VM, recv Value, arg Value) Value {
		sum := sha256.Sum256(v.binaryArg("hash:", 1, arg))
		return v.registry.NewStringValue(hex.EncodeToString(sum[:]))
	})

	// Sha256 hashBytes: aByteArrayOrString — returns a ByteArray
	c.AddClassMethod1(vm.Selectors, "hashBytes:", func(v *VM, recv Value, arg Value) Value {
		sum := sha256.Sum256(v.binaryArg("hashBytes:", 1, arg))
		return v.newByteArray(sum[:])
	})
}

func (vm *VM) registerHexPrimitives() {
	// String>>asHex — treat string content as bytes, return lowercase hex.
	vm.StringClass.AddMethod0(vm.Selectors, "asHex", func(v *VM, recv Value) Value {
		return v.registry.NewStringValue(hex.EncodeToString(v.binaryArgument(recv)))
	})

	// ByteArray>>asHex — mirror for when receivers are classified as ByteArray.
	vm.ByteArrayClass.AddMethod0(vm.Selectors, "asHex", func(v *VM, recv Value) Value {
		return v.registry.NewStringValue(hex.EncodeToString(v.binaryArgument(recv)))
	})

	// String>>fromHex — decode a hex string into a ByteArray. Malformed hex is a parse failure: answers Success wrapping
	// the bytes, or Failure carrying the reason.
	vm.StringClass.AddMethod0(vm.Selectors, "fromHex", func(v *VM, recv Value) Value {
		s := v.registry.GetStringContent(recv)
		b, err := hex.DecodeString(s)
		if err != nil {
			return v.newFailureResult("fromHex: " + err.Error())
		}
		return v.newSuccessResult(v.newByteArray(b))
	})
}

// binaryArgument answers the bytes of a ByteArray, or the UTF-8 bytes of a
// String or Symbol.
func (vm *VM) binaryArgument(v Value) []byte {
	if vm.ClassFor(v).IsSubclassOf(vm.ByteArrayClass) {
		return vm.bytesOf(v)
	}
	return []byte(vm.valueToString(v))
}
