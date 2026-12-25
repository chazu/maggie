package vm

import (
	"crypto/ed25519"
	"crypto/rand"
	"crypto/sha256"
	"encoding/hex"
)

// registerCryptoPrimitives registers the Sha256 and Ed25519 utility classes
// as thin wrappers around the Go crypto standard library, plus hex helpers
// on String.
//
// Binary results are ByteArrays. Arguments may be a ByteArray or a String,
// which stands for its UTF-8 bytes.
func (vm *VM) registerCryptoPrimitives() {
	vm.registerSha256Primitives()
	vm.registerEd25519Primitives()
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

func (vm *VM) registerEd25519Primitives() {
	c := vm.createClass("Ed25519", vm.ObjectClass)
	vm.globals["Ed25519"] = vm.classValue(c)

	// Ed25519 generate — returns Dictionary {#priv -> 32-byte seed, #pub -> 32-byte pubkey}
	c.AddClassMethod0(vm.Selectors, "generate", func(v *VM, recv Value) Value {
		pub, priv, err := ed25519.GenerateKey(rand.Reader)
		if err != nil {
			return v.SignalPrimitiveError("generate", err.Error())
		}
		seed := priv.Seed()
		return v.ed25519KeyPairDict(seed, pub)
	})

	// Ed25519 generateFromSeed: aByteArray — returns same dict; a seed that
	// is not 32 bytes is a programmer error and signals.
	c.AddClassMethod1(vm.Selectors, "generateFromSeed:", func(v *VM, recv Value, arg Value) Value {
		seed := v.binaryArg("generateFromSeed:", 1, arg)
		if len(seed) != ed25519.SeedSize {
			return v.SignalPrimitiveError("generateFromSeed:", "seed must be 32 bytes")
		}
		priv := ed25519.NewKeyFromSeed(seed)
		pub := priv.Public().(ed25519.PublicKey)
		return v.ed25519KeyPairDict(seed, pub)
	})

	// Ed25519 sign: data key: priv — priv is a 32-byte seed OR 64-byte key
	// (any other length signals). Returns 64-byte signature.
	c.AddClassMethod2(vm.Selectors, "sign:key:", func(v *VM, recv Value, dataVal, keyVal Value) Value {
		data := v.binaryArg("sign:key:", 1, dataVal)
		keyBytes := v.binaryArg("sign:key:", 2, keyVal)

		var priv ed25519.PrivateKey
		switch len(keyBytes) {
		case ed25519.SeedSize: // 32 bytes — treat as seed
			priv = ed25519.NewKeyFromSeed(keyBytes)
		case ed25519.PrivateKeySize: // 64 bytes — full private key
			priv = ed25519.PrivateKey(keyBytes)
		default:
			return v.SignalPrimitiveError("sign:key:", "private key must be 32 or 64 bytes")
		}
		sig := ed25519.Sign(priv, data)
		return v.newByteArray(sig)
	})

	// Ed25519 verify: sig data: bytes pub: pubkey — returns Boolean
	c.AddClassMethod3(vm.Selectors, "verify:data:pub:", func(v *VM, recv Value, sigVal, dataVal, pubVal Value) Value {
		sig := v.binaryArg("verify:data:pub:", 1, sigVal)
		data := v.binaryArg("verify:data:pub:", 2, dataVal)
		pub := v.binaryArg("verify:data:pub:", 3, pubVal)
		if len(pub) != ed25519.PublicKeySize {
			return v.SignalPrimitiveError("verify:data:pub:", "public key must be 32 bytes")
		}
		return FromBool(ed25519.Verify(ed25519.PublicKey(pub), data, sig)) // false if sig has another length
	})
}

// ed25519KeyPairDict builds a dictionary with #priv (32-byte seed) and #pub (32-byte pubkey).
func (vm *VM) ed25519KeyPairDict(seed, pub []byte) Value {
	dictVal := vm.registry.NewDictionaryValue()
	dict := vm.registry.GetDictionaryObject(dictVal)
	if dict == nil {
		return Nil
	}
	privKey := vm.Symbols.SymbolValue("priv")
	pubKey := vm.Symbols.SymbolValue("pub")
	privVal := vm.newByteArray(seed)
	pubVal := vm.newByteArray(pub)
	dict.SetKey(vm, privKey, privVal)
	dict.SetKey(vm, pubKey, pubVal)
	return dictVal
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
