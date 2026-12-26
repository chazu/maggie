package vm

import (
	"slices"
	"strings"
	"unsafe"
)

// ---------------------------------------------------------------------------
// Array and OrderedCollection primitives
// ---------------------------------------------------------------------------
//
// Only what needs the representation, or is worth the speed, is here. The rest
// of the collection protocol is Maggie code in lib/.

// elementsOf answers a copy of the elements of an Array (or ByteArray) or
// OrderedCollection.
func (vm *VM) elementsOf(v Value) ([]Value, bool) {
	if isListValue(v) {
		return (*ListObject)(v.ptr).Snapshot(), true
	}
	if obj := vm.arrayObject(v); obj != nil {
		return obj.AllSlots(), true
	}
	return nil, false
}

// arrayObject answers the object behind an Array or ByteArray, or nil.
func (vm *VM) arrayObject(v Value) *Object {
	if !v.IsObject() {
		return nil
	}
	obj := ObjectFromValue(v)
	if obj == nil || obj.vtable == nil {
		return nil
	}
	if c := obj.vtable.Class(); c == vm.ArrayClass || c == vm.ByteArrayClass ||
		c.IsSubclassOf(vm.ArrayClass) || c.IsSubclassOf(vm.ByteArrayClass) {
		return obj
	}
	return nil
}

// collectionElements answers the elements of any collection.
func (vm *VM) collectionElements(selector string, coll Value) []Value {
	if elems, ok := vm.elementsOf(coll); ok {
		return elems
	}
	if vm.ClassFor(coll).LookupMethod(vm.Selectors, "asArray") != nil {
		if elems, ok := vm.elementsOf(vm.Send(coll, "asArray", nil)); ok {
			return elems
		}
	}
	vm.SignalTypeError(selector, 1, "a collection", coll)
	return nil
}

// index answers a 1-based index argument as a 0-based one.
func (vm *VM) index(selector string, v Value) (int, bool) {
	if !v.IsSmallInt() {
		vm.SignalTypeError(selector, 1, "SmallInteger", v)
		return 0, false
	}
	return int(v.SmallInt()) - 1, true
}

// arraySize answers an argument giving the size of a new array.
func (vm *VM) arraySize(selector string, v Value) (int, bool) {
	if !v.IsSmallInt() {
		vm.SignalTypeError(selector, 1, "SmallInteger", v)
		return 0, false
	}
	n := v.SmallInt()
	if n < 0 || n > MaxArrayElements {
		vm.SignalPrimitiveError(selector, "the size must be from 0 to 134217728")
		return 0, false
	}
	vm.reserve(n * int64(unsafe.Sizeof(Value{})))
	return int(n), true
}

// MaxArrayElements bounds the size of an array a single primitive will
// allocate, so that `Array new: 1000000000000` is a catchable error and not an
// uncatchable out-of-memory crash.
const MaxArrayElements = 1 << 27

func (vm *VM) registerSequencePrimitives() {
	vm.registerArrayPrimitives(vm.ArrayClass)
	vm.registerOrderedCollectionPrimitives(vm.OrderedCollectionClass)

	c := vm.SequenceableCollectionClass
	s := vm.Selectors

	// primSortedBy: answers an Array of the elements in the order of a block
	// (or by <, if the argument is nil).
	c.AddMethod1(s, "primSortedBy:", func(v *VM, recv, block Value) Value {
		elems := v.collectionElements("sort:", recv)
		if !v.sortValues(elems, block) {
			return Nil
		}
		return v.NewArrayWithElements(elems)
	})

	c.AddMethod1(s, "primCollect:", func(v *VM, recv, block Value) Value {
		interp := v.currentInterpreter()
		out := v.collectionElements("collect:", recv)
		for i := 0; i < len(out) && !interp.unwinding; i++ {
			out[i] = v.valueOf(block, []Value{out[i]})
		}
		return v.NewArrayWithElements(out)
	})

	c.AddMethod2(s, "primCopyFrom:to:", func(v *VM, recv, first, last Value) Value {
		start, ok1 := v.index("copyFrom:to:", first)
		end, ok2 := v.index("copyFrom:to:", last)
		if !ok1 || !ok2 {
			return Nil
		}
		elems := v.collectionElements("copyFrom:to:", recv)
		end++
		switch {
		case end <= start:
			elems = nil
		case start < 0:
			return v.SignalSubscriptOutOfBounds("copyFrom:to:", int64(start)+1, len(elems))
		case end > len(elems):
			return v.SignalSubscriptOutOfBounds("copyFrom:to:", int64(end), len(elems))
		default:
			elems = elems[start:end:end]
		}
		return v.NewArrayWithElements(elems)
	})
	c.AddMethod1(s, "primConcat:", func(v *VM, recv, other Value) Value {
		return v.NewArrayWithElements(append(v.collectionElements(",", recv), v.collectionElements(",", other)...))
	})
	c.AddMethod0(s, "primReversed", func(v *VM, recv Value) Value {
		elems := v.collectionElements("reversed", recv)
		slices.Reverse(elems)
		return v.NewArrayWithElements(elems)
	})
	c.AddMethod1(s, "primIndexOf:", func(v *VM, recv, wanted Value) Value {
		interp := v.currentInterpreter()
		for i, e := range v.collectionElements("indexOf:", recv) {
			if v.equal(wanted, e) {
				return FromSmallInt(int64(i) + 1)
			}
			if interp.unwinding {
				return Nil
			}
		}
		return FromSmallInt(0)
	})

	// primJoin: answers a String of the elements' display strings.
	c.AddMethod1(s, "primJoin:", func(v *VM, recv, separator Value) Value {
		var sb strings.Builder
		used := tally{vm: v}
		sep := v.getStringLike(separator)
		for i, e := range v.collectionElements("join:", recv) {
			if i > 0 {
				sb.WriteString(sep)
			}
			if !IsStringValue(e) && !e.IsSymbol() && !IsCharacterValue(e) {
				e = v.Send(e, "displayString", nil)
			}
			text := v.getStringLike(e)
			used.add(len(sep) + len(text))
			sb.WriteString(text)
		}
		return v.registry.NewStringValue(sb.String())
	})
}

func (vm *VM) registerArrayPrimitives(c *Class) {
	s := vm.Selectors

	c.AddClassMethod1(s, "new:", func(v *VM, recv, size Value) Value {
		n, ok := v.arraySize("new:", size)
		if !ok {
			return Nil
		}
		return v.newArrayOf(v.GetClassFromValue(recv), n)
	})

	array := func(v *VM, recv Value) *Object {
		if obj := v.arrayObject(recv); obj != nil {
			return obj
		}
		v.SignalPrimitiveError("Array", "the receiver is not an Array")
		return ObjectFromValue(v.NewArray(0))
	}

	for _, c := range []*Class{c, vm.ByteArrayClass} {
		c.AddMethod0(s, "size", func(v *VM, recv Value) Value {
			return FromSmallInt(int64(array(v, recv).NumSlots()))
		})
		c.AddMethod1(s, "at:", func(v *VM, recv, index Value) Value {
			a := array(v, recv)
			i, ok := v.index("at:", index)
			if !ok {
				return Nil
			}
			if i < 0 || i >= a.NumSlots() {
				return v.SignalSubscriptOutOfBounds("at:", int64(i)+1, a.NumSlots())
			}
			return a.GetSlot(i)
		})
		c.AddMethod1(s, "do:", func(v *VM, recv, block Value) Value {
			interp := v.currentInterpreter()
			a := array(v, recv)
			for i := 0; i < a.NumSlots() && !interp.unwinding; i++ {
				v.valueOf(block, []Value{a.GetSlot(i)})
			}
			return recv
		})
	}
	c.AddMethod1(s, "primReplaceAll:", func(v *VM, recv, coll Value) Value {
		a := array(v, recv)
		for i, e := range v.collectionElements("withAll:", coll) {
			if i < a.NumSlots() {
				a.SetSlot(i, e)
			}
		}
		return recv
	})
	atPut := func(name string, c *Class, accepts func(v *VM, value Value) bool) {
		c.AddMethod2(s, name, func(v *VM, recv, index, value Value) Value {
			a := array(v, recv)
			i, ok := v.index(name, index)
			if !ok || !accepts(v, value) {
				return Nil
			}
			if i < 0 || i >= a.NumSlots() {
				return v.SignalSubscriptOutOfBounds(name, int64(i)+1, a.NumSlots())
			}
			a.SetSlot(i, value)
			return value
		})
	}
	atPut("at:put:", c, func(*VM, Value) bool { return true })
	atPut("at:put:", vm.ByteArrayClass, func(v *VM, value Value) bool {
		if value.IsSmallInt() && value.SmallInt() >= 0 && value.SmallInt() <= 255 {
			return true
		}
		v.SignalPrimitiveError("at:put:", "a ByteArray holds Integers from 0 to 255")
		return false
	})

	vm.ByteArrayClass.AddClassMethod1(s, "new:", func(v *VM, recv, size Value) Value {
		n, ok := v.arraySize("new:", size)
		if !ok {
			return Nil
		}
		return v.newByteArray(make([]byte, n))
	})
	vm.ByteArrayClass.AddMethod0(s, "asString", func(v *VM, recv Value) Value {
		return v.registry.NewStringValue(string(v.bytesOf(recv)))
	})
}

// newArrayOf answers an array of n nils, of class c.
func (vm *VM) newArrayOf(c *Class, n int) Value {
	if c == nil {
		c = vm.ArrayClass
	}
	obj := NewObject(c.VTable, n)
	obj.SetSize(n)
	return obj.ToValue()
}

// NewArray answers an Array of size nils.
func (vm *VM) NewArray(size int) Value {
	return vm.newArrayOf(vm.ArrayClass, size)
}

// NewArrayWithElements answers an Array of the given elements.
func (vm *VM) NewArrayWithElements(elements []Value) Value {
	obj := NewObjectWithSlots(vm.ArrayClass.VTable, elements)
	obj.SetSize(len(elements))
	return obj.ToValue()
}

func (vm *VM) newByteArray(data []byte) Value {
	elems := make([]Value, len(data))
	for i, b := range data {
		elems[i] = FromSmallInt(int64(b))
	}
	obj := NewObjectWithSlots(vm.ByteArrayClass.VTable, elems)
	obj.SetSize(len(elems))
	return obj.ToValue()
}

// bytesOf answers the contents of a ByteArray.
func (vm *VM) bytesOf(v Value) []byte {
	elems, _ := vm.elementsOf(v)
	data := make([]byte, len(elems))
	for i, e := range elems {
		data[i] = byte(e.SmallInt())
	}
	return data
}

func (vm *VM) registerOrderedCollectionPrimitives(c *Class) {
	s := vm.Selectors

	list := func(v *VM, recv Value) *ListObject {
		if isListValue(recv) {
			return (*ListObject)(recv.ptr)
		}
		v.SignalPrimitiveError("OrderedCollection", "the receiver is not an OrderedCollection")
		return newList(nil)
	}

	c.AddClassMethod1(s, "new:", func(v *VM, recv, capacity Value) Value {
		if n, ok := v.arraySize("new:", capacity); ok {
			_ = n // the collection grows by itself
			return v.Send(recv, "new", nil)
		}
		return Nil
	})

	c.AddMethod0(s, "size", func(v *VM, recv Value) Value {
		return FromSmallInt(int64(list(v, recv).Size()))
	})
	c.AddMethod1(s, "at:", func(v *VM, recv, index Value) Value {
		i, ok := v.index("at:", index)
		if !ok {
			return Nil
		}
		e, size, ok := list(v, recv).At(i)
		if !ok {
			return v.SignalSubscriptOutOfBounds("at:", int64(i)+1, size)
		}
		return e
	})
	c.AddMethod2(s, "at:put:", func(v *VM, recv, index, value Value) Value {
		i, ok := v.index("at:put:", index)
		if !ok {
			return Nil
		}
		if size, ok := list(v, recv).AtPut(i, value); !ok {
			return v.SignalSubscriptOutOfBounds("at:put:", int64(i)+1, size)
		}
		return value
	})

	c.AddMethod1(s, "add:", func(v *VM, recv, elem Value) Value {
		list(v, recv).Append(elem)
		return elem
	})
	c.AddMethod1(s, "addFirst:", func(v *VM, recv, elem Value) Value {
		list(v, recv).Insert(0, elem)
		return elem
	})
	c.AddMethod1(s, "addAll:", func(v *VM, recv, coll Value) Value {
		list(v, recv).Append(v.collectionElements("addAll:", coll)...)
		return coll
	})
	c.AddMethod2(s, "add:beforeIndex:", func(v *VM, recv, elem, index Value) Value {
		i, ok := v.index("add:beforeIndex:", index)
		if !ok {
			return Nil
		}
		if size, ok := list(v, recv).Insert(i, elem); !ok {
			return v.SignalSubscriptOutOfBounds("add:beforeIndex:", int64(i)+1, size)
		}
		return elem
	})

	remove := func(v *VM, selector string, recv Value, i int) Value {
		l := list(v, recv)
		e, size, ok := l.Remove(i)
		if !ok {
			return v.SignalSubscriptOutOfBounds(selector, int64(i)+1, size)
		}
		return e
	}
	c.AddMethod1(s, "removeAt:", func(v *VM, recv, index Value) Value {
		i, ok := v.index("removeAt:", index)
		if !ok {
			return Nil
		}
		return remove(v, "removeAt:", recv, i)
	})
	c.AddMethod0(s, "removeFirst", func(v *VM, recv Value) Value {
		return remove(v, "removeFirst", recv, 0)
	})
	c.AddMethod0(s, "removeLast", func(v *VM, recv Value) Value {
		return remove(v, "removeLast", recv, max(list(v, recv).Size()-1, 0))
	})
	c.AddMethod0(s, "removeAll", func(v *VM, recv Value) Value {
		list(v, recv).Replace(nil)
		return recv
	})
	// primReplaceAll: makes an Array's elements the whole contents
	c.AddMethod1(s, "primReplaceAll:", func(v *VM, recv, array Value) Value {
		list(v, recv).Replace(v.collectionElements("primReplaceAll:", array))
		return recv
	})

	c.AddMethod0(s, "asArray", func(v *VM, recv Value) Value {
		return v.NewArrayWithElements(list(v, recv).Snapshot())
	})

	// Iteration sees the elements present when it starts.
	c.AddMethod1(s, "do:", func(v *VM, recv, block Value) Value {
		interp := v.currentInterpreter()
		for _, e := range list(v, recv).Snapshot() {
			v.valueOf(block, []Value{e})
			if interp.unwinding {
				return Nil
			}
		}
		return recv
	})
}

// sortValues sorts elems in place by a stable merge sort. block answers for
// (a, b) either a Boolean, true if a may come first, or a number whose sign
// orders them; nil means a <= b. sortValues answers false if the block
// returned from its method, abandoning the sort.
func (vm *VM) sortValues(elems []Value, block Value) (completed bool) {
	interp := vm.currentInterpreter()
	// goesFirst reports whether b must come before a, which precedes it now.
	goesFirst := func(b, a Value) bool {
		if block == Nil {
			return interp.primitiveLT(b, a) == True
		}
		r := vm.valueOf(block, []Value{a, b})
		if r == True {
			return false
		}
		if r == False {
			// Not a tie, unless the block is written with < and not <=.
			return vm.valueOf(block, []Value{b, a}) == True
		}
		sign, _, ok := compareNumbers(r, FromSmallInt(0))
		if !ok && !interp.unwinding {
			vm.SignalPrimitiveError("sort:", "the block must answer a Boolean or a number")
		}
		return sign > 0
	}
	from, to := elems, make([]Value, len(elems))
	for width := 1; width < len(elems) && !interp.unwinding; width *= 2 {
		for start := 0; start < len(elems); start += 2 * width {
			mid := min(start+width, len(elems))
			end := min(mid+width, len(elems))
			l, r := start, mid
			for k := start; k < end; k++ {
				if r == end || l < mid && !goesFirst(from[r], from[l]) {
					to[k] = from[l]
					l++
				} else {
					to[k] = from[r]
					r++
				}
			}
		}
		from, to = to, from
	}
	copy(elems, from)
	return !interp.unwinding
}

// NewDictionary creates a new empty Dictionary.
func (vm *VM) NewDictionary() Value {
	return vm.newDictionary(vm.DictionaryClass)
}

// DictionaryAtPut sets a key-value pair in a dictionary.
func (vm *VM) DictionaryAtPut(dict Value, key Value, value Value) {
	if d := vm.registry.GetDictionaryObject(dict); d != nil {
		d.SetKey(vm, key, value)
	}
}

// DictionaryAt gets a value from a dictionary, or Nil if key is absent.
func (vm *VM) DictionaryAt(dict Value, key Value) Value {
	if d := vm.registry.GetDictionaryObject(dict); d != nil {
		if val, ok := d.GetKey(vm, key); ok {
			return val
		}
	}
	return Nil
}
