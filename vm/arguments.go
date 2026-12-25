package vm

import "math/big"

// What a primitive's arguments have to be. Each of these answers the Go value of
// an argument, or signals a TypeError that names the selector and the position. An
// Error cannot be resumed, so they do not return then, and a primitive does not
// have to check.

// stringArg answers the characters of a String or Symbol.
func (vm *VM) stringArg(selector string, position int, v Value) string {
	if !isTextValue(v) {
		vm.badArg(selector, position, "a String", v)
	}
	return vm.getStringLike(v)
}

// stringsArg answers the elements of an Array of Strings.
func (vm *VM) stringsArg(selector string, position int, v Value) []string {
	if !vm.ClassFor(v).IsSubclassOf(vm.ArrayClass) {
		vm.badArg(selector, position, "an Array of Strings", v)
	}
	elements := vm.getArrayValue(v)
	strings := make([]string, len(elements))
	for i, element := range elements {
		if !isTextValue(element) {
			vm.badArg(selector, position, "an Array of Strings", element)
		}
		strings[i] = vm.getStringLike(element)
	}
	return strings
}

// intArg answers a SmallInteger.
func (vm *VM) intArg(selector string, position int, v Value) int64 {
	if !v.IsSmallInt() {
		vm.badArg(selector, position, "a SmallInteger", v)
	}
	return v.SmallInt()
}

// positiveArg answers a SmallInteger above 0.
func (vm *VM) positiveArg(selector string, position int, v Value) int64 {
	n := vm.intArg(selector, position, v)
	if n <= 0 {
		vm.SignalPrimitiveError(selector, "the argument must be positive")
		panic("an Error was resumed")
	}
	return n
}

// uint64Arg answers an Integer from 0 to 2^64-1.
func (vm *VM) uint64Arg(selector string, position int, v Value) uint64 {
	n := new(big.Int)
	switch {
	case v.IsSmallInt():
		n.SetInt64(v.SmallInt())
	case IsBigIntValue(v):
		n = vm.registry.GetBigInt(v).Value
	}
	if !v.IsSmallInt() && !IsBigIntValue(v) || !n.IsUint64() {
		vm.badArg(selector, position, "an Integer from 0 to 2^64-1", v)
	}
	return n.Uint64()
}

// binaryArg answers the bytes of a ByteArray, or the UTF-8 bytes of a String.
func (vm *VM) binaryArg(selector string, position int, v Value) []byte {
	if !isTextValue(v) && !vm.ClassFor(v).IsSubclassOf(vm.ByteArrayClass) {
		vm.badArg(selector, position, "a ByteArray or a String", v)
	}
	return vm.binaryArgument(v)
}

// blockArg answers a block.
func (vm *VM) blockArg(selector string, position int, v Value) *BlockValue {
	block := v.blockPtr()
	if block == nil {
		vm.badArg(selector, position, "a Block", v)
	}
	return block
}

// channelArg answers a Channel of this node.
func (vm *VM) channelArg(selector string, position int, v Value) *ChannelObject {
	ch := vm.vmGetChannel(v)
	if ch == nil {
		vm.badArg(selector, position, "a Channel", v)
	}
	return ch
}

// hollow signals that recv, which basicNew or an inherited new has made, lacks what
// the primitives of its class work with.
func (vm *VM) hollow(selector string, recv Value) {
	name := vm.valueTypeName(recv)
	vm.SignalPrimitiveError(selector, withArticle(name)+" cannot be made with new: see the class methods of "+name)
	panic("an Error was resumed")
}

func (vm *VM) badArg(selector string, position int, expected string, v Value) {
	vm.SignalTypeError(selector, position, expected, v)
	panic("an Error was resumed")
}
