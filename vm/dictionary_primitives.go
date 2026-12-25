package vm

func (vm *VM) registerDictionaryPrimitives() {
	c := vm.DictionaryClass
	s := vm.Selectors

	dictionary := func(v Value) *DictionaryObject { return (*DictionaryObject)(v.ptr) }

	c.AddMethod1(s, "at:", func(v *VM, recv, key Value) Value {
		if val, ok := dictionary(recv).GetKey(v, key); ok {
			return val
		}
		return v.SignalKeyNotFound("at:", key)
	})

	c.AddMethod2(s, "at:put:", func(v *VM, recv, key, value Value) Value {
		dictionary(recv).SetKey(v, key, value)
		return value
	})

	c.AddMethod2(s, "at:ifAbsent:", func(v *VM, recv, key, block Value) Value {
		if val, ok := dictionary(recv).GetKey(v, key); ok {
			return val
		}
		return v.valueOf(block, nil)
	})

	c.AddMethod2(s, "at:ifPresent:", func(v *VM, recv, key, block Value) Value {
		if val, ok := dictionary(recv).GetKey(v, key); ok {
			return v.evaluateBlockCull(block, []Value{val})
		}
		return Nil
	})

	c.AddMethod1(s, "includesKey:", func(v *VM, recv, key Value) Value {
		_, ok := dictionary(recv).GetKey(v, key)
		return FromBool(ok)
	})

	c.AddMethod2(s, "removeKey:ifAbsent:", func(v *VM, recv, key, block Value) Value {
		if val, ok := dictionary(recv).DeleteKey(v, key); ok {
			return val
		}
		return v.valueOf(block, nil)
	})

	c.AddMethod1(s, "removeKey:", func(v *VM, recv, key Value) Value {
		if val, ok := dictionary(recv).DeleteKey(v, key); ok {
			return val
		}
		return v.SignalKeyNotFound("removeKey:", key)
	})

	c.AddMethod0(s, "removeAll", func(v *VM, recv Value) Value {
		dictionary(recv).Clear()
		return recv
	})

	c.AddMethod0(s, "size", func(v *VM, recv Value) Value {
		return FromSmallInt(int64(dictionary(recv).Size()))
	})

	c.AddMethod0(s, "keys", func(v *VM, recv Value) Value {
		entries := dictionary(recv).Entries()
		keys := make([]Value, len(entries))
		for i, e := range entries {
			keys[i] = e.Key
		}
		return v.NewArrayWithElements(keys)
	})

	c.AddMethod0(s, "values", func(v *VM, recv Value) Value {
		entries := dictionary(recv).Entries()
		values := make([]Value, len(entries))
		for i, e := range entries {
			values[i] = e.Value
		}
		return v.NewArrayWithElements(values)
	})

	// Iteration sees the entries present when it starts.
	c.AddMethod1(s, "keysAndValuesDo:", func(v *VM, recv, block Value) Value {
		for _, e := range dictionary(recv).Entries() {
			v.valueOf(block, []Value{e.Key, e.Value})
		}
		return recv
	})
}
