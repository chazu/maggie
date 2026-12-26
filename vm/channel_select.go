package vm

import (
	"reflect"
)

// ---------------------------------------------------------------------------
// Channel Select: Multi-channel waiting using reflect.Select
// ---------------------------------------------------------------------------

// SelectCase represents a channel operation for select.
type SelectCase struct {
	Channel *ChannelObject
	Dir     reflect.SelectDir // SelectRecv or SelectSend
	Value   Value             // For send operations
	Handler Value             // Block to execute on match
}

// primitiveSelect waits until one of the cases can proceed, and answers the
// value of its handler. With a default handler it does not wait.
//
// Send cases take part in the close protocol of ChannelObject: each registers in
// the channel's senders and watches its done channel, so that Close never closes
// co.ch under a parked send, which would be a data race. A send case whose
// channel closes is dropped; if no case is left, the select answers nil.
func (vm *VM) primitiveSelect(cases []SelectCase, defaultHandler Value) Value {
	hasDefault := defaultHandler != Nil
	disabled := make([]bool, len(cases))

	for {
		reflectCases := make([]reflect.SelectCase, 0, 2*len(cases)+1)
		slotCase := make([]int, 0, 2*len(cases))    // reflect idx -> case idx
		slotIsDone := make([]bool, 0, 2*len(cases)) // true for done-watch slots
		var registered []*ChannelObject
		add := func(i int, done bool, c reflect.SelectCase) {
			reflectCases, slotCase, slotIsDone = append(reflectCases, c), append(slotCase, i), append(slotIsDone, done)
		}

		for i, c := range cases {
			switch {
			case disabled[i]:
			case c.Dir == reflect.SelectSend:
				co := c.Channel
				co.mu.Lock()
				if co.closed.Load() {
					co.mu.Unlock()
					disabled[i] = true
					continue
				}
				co.senders.Add(1) // registered under mu, like sendCtx
				co.mu.Unlock()
				registered = append(registered, co)
				add(i, false, reflect.SelectCase{Dir: reflect.SelectSend, Chan: reflect.ValueOf(co.ch), Send: reflect.ValueOf(c.Value)})
				// Close() fires done before waiting on senders: this case
				// wakes the parked select so it can vacate.
				add(i, true, reflect.SelectCase{Dir: reflect.SelectRecv, Chan: reflect.ValueOf(co.done)})
			default:
				add(i, false, reflect.SelectCase{Dir: reflect.SelectRecv, Chan: reflect.ValueOf(c.Channel.ch)})
			}
		}

		if len(reflectCases) == 0 && !hasDefault {
			return Nil // closed send channels only: nothing can ever proceed
		}

		if hasDefault {
			reflectCases = append(reflectCases, reflect.SelectCase{Dir: reflect.SelectDefault})
		} else if kill := vm.killSignal(); kill != nil {
			// A killed process must not stay parked in the select.
			reflectCases = append(reflectCases, reflect.SelectCase{Dir: reflect.SelectRecv, Chan: reflect.ValueOf(kill)})
		}

		chosen, recv, recvOK := reflect.Select(reflectCases)

		// Vacate the sendq before anything else so Close() can proceed.
		for _, co := range registered {
			co.senders.Done()
		}
		if chosen == len(slotCase) {
			if !hasDefault {
				vm.abortIfKilled()
				return Nil
			}
			return vm.valueOf(defaultHandler, nil)
		}
		i := slotCase[chosen]
		if slotIsDone[chosen] {
			// A send case's channel closed while we waited: that case can
			// never fire. Drop it and select from the rest.
			disabled[i] = true
			continue
		}
		c := cases[i]
		switch {
		case c.Dir == reflect.SelectSend:
			return vm.runSelectHandler(c.Handler, nil)
		case recvOK:
			return vm.runSelectHandler(c.Handler, []Value{recv.Interface().(Value)})
		default:
			return vm.runSelectHandler(c.Handler, []Value{Nil})
		}
	}
}

// runSelectHandler evaluates the handler of the case that won. A case without
// one just answers nil.
func (vm *VM) runSelectHandler(handler Value, args []Value) Value {
	if handler == Nil {
		return Nil
	}
	return vm.valueOf(handler, args)
}

// ---------------------------------------------------------------------------
// Channel Select Primitives Registration
// ---------------------------------------------------------------------------

func (vm *VM) registerChannelSelectPrimitives() {
	c := vm.ChannelClass

	// Channel class>>select: casesArray
	c.AddClassMethod1(vm.Selectors, "select:", func(v *VM, recv Value, casesArray Value) Value {
		return v.executeSelect(casesArray, Nil)
	})

	// Channel class>>select:ifNone:
	c.AddClassMethod2(vm.Selectors, "select:ifNone:", func(v *VM, recv Value, casesArray Value, defaultBlock Value) Value {
		return v.executeSelect(casesArray, defaultBlock)
	})

	// Channel>>onReceive: handlerBlock
	c.AddMethod1(vm.Selectors, "onReceive:", func(v *VM, recv Value, handler Value) Value {
		return v.createSelectCase(recv, handler, false, Nil)
	})

	// Channel>>onSend:do: value handlerBlock
	c.AddMethod2(vm.Selectors, "onSend:do:", func(v *VM, recv Value, value Value, handler Value) Value {
		return v.createSelectCase(recv, handler, true, value)
	})
}

// executeSelect parses the cases array and calls primitiveSelect.
func (vm *VM) executeSelect(casesArray Value, defaultBlock Value) Value {
	if !vm.ClassFor(casesArray).IsSubclassOf(vm.ArrayClass) {
		return vm.SignalTypeError("select:", 1, "an Array of cases", casesArray)
	}
	arr := vm.getArrayValue(casesArray)
	if len(arr) == 0 && defaultBlock == Nil {
		return vm.SignalPrimitiveError("select:", "there are no cases to wait for")
	}

	cases := make([]SelectCase, 0, len(arr))
	for _, caseVal := range arr {
		sc, ok := vm.parseSelectCase(caseVal)
		if !ok {
			// Signal rather than silently skipping — a skipped case previously
			// left a zero-valued (nil-channel) entry that the select machinery
			// then treated as a dead case, masking the user's malformed input.
			return vm.SignalPrimitiveError("select:", "malformed select case")
		}
		cases = append(cases, sc)
	}

	return vm.primitiveSelect(cases, defaultBlock)
}

// parseSelectCase reads what createSelectCase makes.
func (vm *VM) parseSelectCase(caseVal Value) (SelectCase, bool) {
	obj := ObjectFromValue(caseVal)
	if obj == nil || obj.NumSlots() < 2 {
		return SelectCase{}, false
	}
	c := SelectCase{Channel: vm.getChannel(obj.GetSlot(0)), Dir: reflect.SelectRecv, Handler: obj.GetSlot(1)}
	if obj.NumSlots() >= 4 && obj.GetSlot(2) == True {
		c.Dir, c.Value = reflect.SelectSend, obj.GetSlot(3)
	}
	return c, c.Channel != nil
}

// createSelectCase creates a case object for select.
func (vm *VM) createSelectCase(channel Value, handler Value, isSend bool, sendValue Value) Value {
	if !isSend {
		return vm.createAssociation(channel, handler)
	}
	obj := NewObjectWithSlots(vm.AssociationClass.VTable, []Value{channel, handler, True, sendValue})
	return obj.ToValue()
}

// createAssociation creates an Association object.
func (vm *VM) createAssociation(key Value, value Value) Value {
	obj := NewObjectWithSlots(vm.AssociationClass.VTable, []Value{key, value})
	return obj.ToValue()
}

// getArrayValue extracts the underlying slice from an array Value.
func (vm *VM) getArrayValue(v Value) []Value {
	obj := ObjectFromValue(v)
	if obj == nil {
		return nil
	}
	n := obj.NumSlots()
	result := make([]Value, n)
	for i := 0; i < n; i++ {
		result[i] = obj.GetSlot(i)
	}
	return result
}
