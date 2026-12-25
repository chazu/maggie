package vm

import (
	"fmt"
	"strings"
)

// ---------------------------------------------------------------------------
// Object Primitives
// ---------------------------------------------------------------------------

func (vm *VM) registerObjectPrimitives() {
	c := vm.ObjectClass

	// new answers an initialized instance, basicNew one with every instance
	// variable nil.
	c.AddClassMethod0(vm.Selectors, "new", func(v *VM, recv Value) Value {
		cls := v.GetClassFromValue(recv)
		instance := v.instantiate(cls, "new")
		if cls != nil && cls.LookupMethod(v.Selectors, "initialize") != nil {
			v.Send(instance, "initialize", nil)
		}
		return instance
	})
	c.AddClassMethod0(vm.Selectors, "basicNew", func(v *VM, recv Value) Value {
		return v.instantiate(v.GetClassFromValue(recv), "basicNew")
	})

	// class - return the class of the receiver (instance-side)
	c.AddMethod0(vm.Selectors, "class", func(_ *VM, recv Value) Value {
		return vm.primitiveClass(recv)
	})

	// class - return the metaclass of the receiver (class-side)
	// When you send `class` to a class value (e.g., SmallInteger class),
	// you get the metaclass ("SmallInteger class").
	c.AddClassMethod0(vm.Selectors, "class", func(v *VM, recv Value) Value {
		return vm.primitiveClass(recv)
	})

	// primClass - same as class, but a primitive that Maggie code can call
	c.AddMethod0(vm.Selectors, "primClass", func(_ *VM, recv Value) Value {
		return vm.primitiveClass(recv)
	})

	// primAsCueValue is registered by the CUE contrib plugin

	// primIsKindOf: - check if receiver is an instance of aClass or a subclass
	c.AddMethod1(vm.Selectors, "primIsKindOf:", func(v *VM, recv Value, aClass Value) Value {
		receiverClass := v.ClassFor(recv)
		if receiverClass == nil {
			return False
		}
		// Extract the target class from the argument
		var targetClass *Class
		if isClassValue(aClass) {
			targetClass = v.registry.GetClassFromValue(aClass)
		} else if aClass.IsSymbol() {
			symName := v.Symbols.Name(aClass.SymbolID())
			targetClass = v.Classes.Lookup(symName)
		}
		if targetClass == nil {
			return False
		}
		if receiverClass.IsSubclassOf(targetClass) {
			return True
		}
		return False
	})

	// primIdentical: - identity comparison primitive (called from Object.mag's ==)
	c.AddMethod1(vm.Selectors, "primIdentical:", func(_ *VM, recv Value, arg Value) Value {
		if recv == arg {
			return True
		}
		return False
	})

	// == - identity comparison (fallback if not overridden in Smalltalk)
	c.AddMethod1(vm.Selectors, "==", func(_ *VM, recv Value, arg Value) Value {
		if recv == arg {
			return True
		}
		return False
	})

	// ~~ - identity non-equality
	c.AddMethod1(vm.Selectors, "~~", func(_ *VM, recv Value, arg Value) Value {
		if recv != arg {
			return True
		}
		return False
	})

	// isNil
	c.AddMethod0(vm.Selectors, "isNil", func(_ *VM, recv Value) Value {
		return False
	})

	// notNil
	c.AddMethod0(vm.Selectors, "notNil", func(_ *VM, recv Value) Value {
		return True
	})

	// isFailure — default: false (overridden by Failure)
	c.AddMethod0(vm.Selectors, "isFailure", func(_ *VM, recv Value) Value {
		return False
	})

	// isSuccess — default: false (overridden by Success)
	c.AddMethod0(vm.Selectors, "isSuccess", func(_ *VM, recv Value) Value {
		return False
	})

	// yourself
	c.AddMethod0(vm.Selectors, "yourself", func(_ *VM, recv Value) Value {
		return recv
	})

	// ifNil: - for non-nil objects, return receiver (don't evaluate block)
	c.AddMethod1(vm.Selectors, "ifNil:", func(_ *VM, recv Value, block Value) Value {
		return recv
	})

	// ifNotNil: - for non-nil objects, evaluate block with receiver as argument
	c.AddMethod1(vm.Selectors, "ifNotNil:", func(v *VM, recv Value, block Value) Value {
		return v.evaluateBlockCull(block, []Value{recv})
	})

	// ifNil:ifNotNil: - for non-nil objects, evaluate second block with receiver
	c.AddMethod2(vm.Selectors, "ifNil:ifNotNil:", func(v *VM, recv Value, nilBlock, notNilBlock Value) Value {
		return v.evaluateBlockCull(notNilBlock, []Value{recv})
	})

	// perform: family - send a message by selector. The selector must be a
	// Symbol (or String) whose arity matches the argument count: a mismatch is
	// a programmer error and signals, rather than silently padding missing
	// arguments with nil or dropping extras.
	c.AddMethod1(vm.Selectors, "perform:", func(v *VM, recv Value, selector Value) Value {
		return v.perform("perform:", recv, selector, nil)
	})

	c.AddMethod2(vm.Selectors, "perform:with:", func(v *VM, recv Value, selector, arg Value) Value {
		return v.perform("perform:with:", recv, selector, []Value{arg})
	})

	c.AddMethod3(vm.Selectors, "perform:with:with:", func(v *VM, recv Value, selector, a1, a2 Value) Value {
		return v.perform("perform:with:with:", recv, selector, []Value{a1, a2})
	})

	c.AddMethod2(vm.Selectors, "perform:withArguments:", func(v *VM, recv Value, selector, argsVal Value) Value {
		args, ok := v.elementsOf(argsVal)
		if !ok {
			return v.SignalTypeError("perform:withArguments:", 2, "an Array", argsVal)
		}
		return v.perform("perform:withArguments:", recv, selector, args)
	})

	// respondsTo: - true if receiver's class (or any superclass) implements aSelector.
	// Walks the receiver's vtable inheritance chain via the flat dispatch table
	// without allocating an Array of method names.
	c.AddMethod1(vm.Selectors, "respondsTo:", func(v *VM, recv Value, selector Value) Value {
		var selName string
		if selector.IsSymbol() {
			selName = v.Symbols.Name(selector.SymbolID())
		} else if IsStringValue(selector) {
			selName = v.registry.GetStringContent(selector)
		} else {
			return False
		}
		cls := v.ClassFor(recv)
		if cls == nil {
			return False
		}
		if cls.LookupMethod(v.Selectors, selName) != nil {
			return True
		}
		return False
	})

	// doesNotUnderstand: - signal MessageNotUnderstood.
	c.AddMethod1(vm.Selectors, "doesNotUnderstand:", func(v *VM, recv Value, message Value) Value {
		if obj := ObjectFromValue(message); obj == nil || obj.NumSlots() < 2 {
			return v.SignalTypeError("doesNotUnderstand:", 1, "Message", message)
		}
		return v.signalNotUnderstood(recv, message)
	})

	// = - equality defaults to identity
	c.AddMethod1(vm.Selectors, "=", func(_ *VM, recv Value, arg Value) Value {
		if recv == arg {
			return True
		}
		return False
	})

	// hash - default hash (identity-based). Classes with content equality
	// (String) override this with a content hash to honor the hash/= contract.
	c.AddMethod0(vm.Selectors, "hash", func(_ *VM, recv Value) Value {
		return FromSmallInt(int64(identityHashValue(recv)))
	})

	// identityHash - always identity-based, even for classes that override
	// hash with content hashing. Must NOT be overridden.
	c.AddMethod0(vm.Selectors, "identityHash", func(_ *VM, recv Value) Value {
		return FromSmallInt(int64(identityHashValue(recv)))
	})

	// primError: - raise an error (signal proper exception, catchable by on:do:)
	c.AddMethod1(vm.Selectors, "primError:", func(v *VM, recv Value, message Value) Value {
		var msgStr string
		if IsStringValue(message) {
			msgStr = v.registry.GetStringContent(message)
		} else if message.IsSymbol() {
			msgStr = v.Symbols.Name(message.SymbolID())
		} else {
			msgStr = "<unknown error>"
		}
		v.signalException(v.ErrorClass, v.registry.NewStringValue(msgStr))
		return Nil // unreachable — signalException always panics
	})

	// ---------------------------------------------------------------------------
	// become: primitives - object identity swapping
	// ---------------------------------------------------------------------------

	c.AddMethod0(vm.Selectors, "shallowCopy", func(v *VM, recv Value) Value {
		return v.shallowCopy(recv)
	})
	c.AddMethod0(vm.Selectors, "deepCopy", func(v *VM, recv Value) Value {
		return v.deepCopy(recv, map[Value]Value{})
	})

	// become: - Two-way identity swap. All references to receiver see arg's
	// contents and vice versa. Swaps vtable, size, and all slot contents.
	c.AddMethod1(vm.Selectors, "become:", func(_ *VM, recv Value, arg Value) Value {
		// Both must be objects
		if !recv.IsObject() || !arg.IsObject() {
			return recv // Can't become: non-objects
		}
		// Use Raw to get actual objects (not resolved through forwarding)
		objA := ObjectFromValueRaw(recv)
		objB := ObjectFromValueRaw(arg)
		if objA == nil || objB == nil {
			return recv
		}
		objA.Become(objB)
		return recv
	})

	// becomeForward: - One-way forwarding. All accesses to receiver will be
	// redirected to arg. The arg is unchanged. Useful for proxies and lazy loading.
	c.AddMethod1(vm.Selectors, "becomeForward:", func(_ *VM, recv Value, arg Value) Value {
		// Both must be objects
		if !recv.IsObject() || !arg.IsObject() {
			return recv // Can't forward non-objects
		}
		// Use Raw to get actual object (not resolved through forwarding)
		objA := ObjectFromValueRaw(recv)
		objB := ObjectFromValueRaw(arg)
		if objA == nil || objB == nil {
			return recv
		}
		objA.BecomeForward(objB)
		return recv
	})

	// isForwarded - Returns true if this object has been forwarded via becomeForward:
	c.AddMethod0(vm.Selectors, "isForwarded", func(_ *VM, recv Value) Value {
		if !recv.IsObject() {
			return False
		}
		obj := ObjectFromValueRaw(recv)
		if obj == nil {
			return False
		}
		if obj.IsForwarded() {
			return True
		}
		return False
	})

	// ---------------------------------------------------------------------------
	// Instance variable access primitives (for Inspector/reflection)
	// ---------------------------------------------------------------------------

	slot := func(v *VM, selector string, recv, index Value) (*Object, int, bool) {
		i, ok := v.index(selector, index)
		if !ok {
			return nil, 0, false
		}
		n, obj := 0, instanceVars(recv)
		if obj != nil {
			n = min(obj.NumSlots(), v.ClassFor(recv).NumSlots)
		}
		if i < 0 || i >= n {
			v.SignalSubscriptOutOfBounds(selector, int64(i)+1, n)
			return nil, 0, false
		}
		return obj, i, true
	}
	c.AddMethod1(vm.Selectors, "instVarAt:", func(v *VM, recv, index Value) Value {
		if obj, i, ok := slot(v, "instVarAt:", recv, index); ok {
			return obj.GetSlot(i)
		}
		return Nil
	})
	c.AddMethod2(vm.Selectors, "instVarAt:put:", func(v *VM, recv, index, value Value) Value {
		if obj, i, ok := slot(v, "instVarAt:put:", recv, index); ok {
			obj.SetSlot(i, value)
		}
		return value
	})

	// --- Dependency / Change-Notification Protocol ---

	// primAddDependent: adds a dependent to the receiver's dependents list.
	// Uses identity (Value ==) to avoid duplicates.
	c.AddMethod1(vm.Selectors, "primAddDependent:", func(v *VM, recv Value, dep Value) Value {
		v.dependentsMu.Lock()
		deps := v.dependents[recv]
		// Check for duplicate by identity
		for _, d := range deps {
			if d == dep {
				v.dependentsMu.Unlock()
				return dep
			}
		}
		v.dependents[recv] = append(deps, dep)
		v.dependentsMu.Unlock()
		return dep
	})

	// primRemoveDependent: removes a dependent from the receiver's dependents list.
	c.AddMethod1(vm.Selectors, "primRemoveDependent:", func(v *VM, recv Value, dep Value) Value {
		v.dependentsMu.Lock()
		deps := v.dependents[recv]
		for i, d := range deps {
			if d == dep {
				// Remove by swapping with last element
				deps[i] = deps[len(deps)-1]
				deps[len(deps)-1] = Nil // clear for GC
				deps = deps[:len(deps)-1]
				if len(deps) == 0 {
					delete(v.dependents, recv)
				} else {
					v.dependents[recv] = deps
				}
				v.dependentsMu.Unlock()
				return dep
			}
		}
		v.dependentsMu.Unlock()
		return dep
	})

	// primDependents returns an Array of the receiver's dependents.
	c.AddMethod0(vm.Selectors, "primDependents", func(v *VM, recv Value) Value {
		v.dependentsMu.RLock()
		deps := v.dependents[recv]
		v.dependentsMu.RUnlock()
		if len(deps) == 0 {
			return v.NewArray(0)
		}
		// Copy slice so caller doesn't hold a reference to internal storage
		copied := make([]Value, len(deps))
		copy(copied, deps)
		return v.NewArrayWithElements(copied)
	})

	// primReleaseDependents removes all dependents for the receiver.
	c.AddMethod0(vm.Selectors, "primReleaseDependents", func(v *VM, recv Value) Value {
		v.dependentsMu.Lock()
		delete(v.dependents, recv)
		v.dependentsMu.Unlock()
		return recv
	})
}

// instantiate answers a new instance of cls, whichever representation its
// instances have. Classes whose instances exist only as literals or as the
// result of some other message signal.
func (vm *VM) instantiate(cls *Class, selector string) Value {
	if cls == nil {
		return vm.SignalPrimitiveError(selector, "the receiver is not a class")
	}
	kindOf := func(classes ...*Class) bool {
		for _, c := range classes {
			if cls.IsSubclassOf(c) {
				return true
			}
		}
		return false
	}
	switch {
	case !kindOf(vm.CollectionClass, vm.ExceptionClass, vm.MagnitudeClass, vm.BooleanClass,
		vm.UndefinedObjectClass, vm.ClassClass, vm.BlockClass, vm.CompiledMethodClass, vm.ContextClass,
		vm.NodeClass, vm.RemoteProcessClass, vm.RemoteChannelClass, vm.FutureClass):
	case kindOf(vm.OrderedCollectionClass):
		return vm.newListValue(cls, nil)
	case kindOf(vm.DictionaryClass):
		return vm.newDictionary(cls)
	case kindOf(vm.ArrayClass, vm.ByteArrayClass):
		return vm.newArrayOf(cls, 0)
	case kindOf(vm.ExceptionClass):
		ex, _ := vm.newException(cls, Nil)
		return ex
	case cls == vm.StringClass:
		return vm.registry.NewStringValue("")
	case kindOf(vm.StringClass, vm.SmallIntegerClass, vm.BigIntegerClass, vm.FloatClass, vm.CharacterClass,
		vm.BooleanClass, vm.UndefinedObjectClass, vm.ClassClass, vm.BlockClass, vm.CompiledMethodClass, vm.ContextClass,
		vm.NodeClass, vm.RemoteProcessClass, vm.RemoteChannelClass, vm.FutureClass, vm.dateTimeClass):
		return vm.SignalPrimitiveError(selector, "a "+cls.Name+" cannot be created this way")
	}
	return cls.NewInstance().ToValue()
}

// shallowCopy answers a new object of v's class with the same contents.
// Immutable values answer themselves.
func (vm *VM) shallowCopy(v Value) Value {
	cp := v
	switch {
	case v.IsObject():
		obj := ObjectFromValue(v)
		o := NewObjectWithSlots(obj.VTablePtr(), obj.AllSlots())
		o.SetSize(obj.size)
		return o.ToValue()
	case isListValue(v):
		cp = vm.newListValue(vm.ClassFor(v), (*ListObject)(v.ptr).Snapshot())
	case IsDictionaryValue(v):
		cp = vm.newDictionary(vm.ClassFor(v))
		(*DictionaryObject)(cp.ptr).copyFrom((*DictionaryObject)(v.ptr))
	case v.IsException():
		ex := *vm.registry.GetExceptionFromValue(v)
		if ex.Fields != nil {
			ex.Fields = NewObjectWithSlots(ex.Fields.VTablePtr(), ex.Fields.AllSlots())
		}
		return vm.registry.RegisterExceptionValue(&ex)
	}
	if from, to := instanceVars(v), instanceVars(cp); cp != v && from != nil {
		for i, x := range from.AllSlots() {
			to.SetSlot(i, x)
		}
	}
	return cp
}

// deepCopy copies v and everything it refers to. Objects reachable by more
// than one path, or from themselves, are copied once, as copies records.
func (vm *VM) deepCopy(v Value, copies map[Value]Value) Value {
	if cp, ok := copies[v]; ok {
		return cp
	}
	cp := vm.shallowCopy(v)
	copies[v] = cp
	if cp == v {
		return v
	}
	if obj := instanceVars(cp); obj != nil {
		for i, x := range obj.AllSlots() {
			obj.SetSlot(i, vm.deepCopy(x, copies))
		}
	}
	if isListValue(cp) {
		l := (*ListObject)(cp.ptr)
		elems := l.Snapshot()
		for i, x := range elems {
			elems[i] = vm.deepCopy(x, copies)
		}
		l.Replace(elems)
	} else if IsDictionaryValue(cp) {
		d := (*DictionaryObject)(cp.ptr)
		entries := d.Entries()
		d.Clear()
		for _, e := range entries {
			d.SetKey(vm, vm.deepCopy(e.Key, copies), vm.deepCopy(e.Value, copies))
		}
	}
	return cp
}

// perform sends selector (a Symbol or String) to recv with args, first
// checking that the selector's arity matches len(args).
func (vm *VM) perform(prim string, recv, selector Value, args []Value) Value {
	var name string
	switch {
	case selector.IsSymbol():
		name = vm.Symbols.Name(selector.SymbolID())
	case IsStringValue(selector):
		name = vm.registry.GetStringContent(selector)
	default:
		return vm.SignalTypeError(prim, 1, "Symbol", selector)
	}
	if n := selectorArity(name); n != len(args) {
		return vm.SignalPrimitiveError(prim, fmt.Sprintf("#%s takes %d argument(s), got %d", name, n, len(args)))
	}
	return vm.Send(recv, name, args)
}

// selectorArity returns the number of arguments a selector takes: one per
// colon for a keyword selector, 1 for a binary operator, 0 for a unary one.
func selectorArity(name string) int {
	if n := strings.Count(name, ":"); n > 0 {
		return n
	}
	if name != "" {
		c := name[0]
		if !(c == '_' || c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z') {
			return 1 // binary operator such as + or ->
		}
	}
	return 0
}
