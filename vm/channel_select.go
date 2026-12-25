package vm

import (
	"reflect"
	"time"
)

// ---------------------------------------------------------------------------
// Channel Select: Multi-channel waiting using reflect.Select
// ---------------------------------------------------------------------------

// SelectCase represents a channel operation for select.
type SelectCase struct {
	Channel *ChannelObject    // local channel (nil if remote)
	Remote  *RemoteChannelRef // remote channel (nil if local)
	Dir     reflect.SelectDir // SelectRecv or SelectSend
	Value   Value             // For send operations
	Handler Value             // Block to execute on match
}

// primitiveSelect implements Go's select statement for multiple channels.
// It takes an array of SelectCase structs and an optional default handler.
// Returns the result of executing the matched handler block.
func (vm *VM) primitiveSelect(cases []SelectCase, defaultHandler Value) Value {
	// Separate local and remote cases
	hasRemote := false
	for _, c := range cases {
		if c.Remote != nil {
			hasRemote = true
			break
		}
	}

	// Fast path: all local channels — use reflect.Select directly
	if !hasRemote {
		return vm.primitiveSelectLocal(cases, defaultHandler)
	}

	// Mixed local + remote: use polling strategy
	return vm.primitiveSelectMixed(cases, defaultHandler)
}

// primitiveSelectLocal handles the pure-local case using reflect.Select.
//
// Send cases participate in the ChannelObject close protocol: each select
// sender registers in the channel's senders WaitGroup and watches the
// channel's done channel as an extra recv case, so Close() never closes
// co.ch under a parked select-send (that is a data race / panic). A send
// case whose channel closes is disabled and the select retries with the
// remaining cases; when no case can ever proceed the select answers nil.
func (vm *VM) primitiveSelectLocal(cases []SelectCase, defaultHandler Value) Value {
	interp := vm.currentInterpreter()
	hasDefault := defaultHandler != Nil
	disabled := make([]bool, len(cases))

	runDefault := func() Value {
		bv := interp.getBlockValue(defaultHandler)
		if bv == nil {
			return Nil
		}
		return interp.ExecuteBlock(
			bv.Block, bv.Captures, nil,
			bv.HomeFrame, bv.HomeSelf, bv.HomeMethod,
		)
	}

	for {
		reflectCases := make([]reflect.SelectCase, 0, 2*len(cases)+1)
		slotCase := make([]int, 0, 2*len(cases))    // reflect idx -> case idx
		slotIsDone := make([]bool, 0, 2*len(cases)) // true for done-watch slots
		var registered []*ChannelObject

		for i, c := range cases {
			if disabled[i] || c.Channel == nil {
				continue
			}
			if c.Dir == reflect.SelectSend {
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
				reflectCases = append(reflectCases, reflect.SelectCase{
					Dir:  reflect.SelectSend,
					Chan: reflect.ValueOf(co.ch),
					Send: reflect.ValueOf(c.Value),
				})
				slotCase = append(slotCase, i)
				slotIsDone = append(slotIsDone, false)
				// Close() fires done before waiting on senders — this case
				// wakes the parked select so it can vacate.
				reflectCases = append(reflectCases, reflect.SelectCase{
					Dir:  reflect.SelectRecv,
					Chan: reflect.ValueOf(co.done),
				})
				slotCase = append(slotCase, i)
				slotIsDone = append(slotIsDone, true)
			} else {
				reflectCases = append(reflectCases, reflect.SelectCase{
					Dir:  reflect.SelectRecv,
					Chan: reflect.ValueOf(c.Channel.ch),
				})
				slotCase = append(slotCase, i)
				slotIsDone = append(slotIsDone, false)
			}
		}

		if len(reflectCases) == 0 {
			// Every case is disabled (closed send channels): nothing can
			// ever proceed.
			if hasDefault {
				return runDefault()
			}
			return Nil
		}

		// A killed process must not stay parked in the select.
		killIdx := -1
		if kill := vm.killSignal(); kill != nil && !hasDefault {
			killIdx = len(reflectCases)
			reflectCases = append(reflectCases, reflect.SelectCase{
				Dir:  reflect.SelectRecv,
				Chan: reflect.ValueOf(kill),
			})
		}

		if hasDefault {
			reflectCases = append(reflectCases, reflect.SelectCase{
				Dir: reflect.SelectDefault,
			})
		}

		chosen, recv, recvOK := reflect.Select(reflectCases)

		// Vacate the sendq before anything else so Close() can proceed.
		for _, co := range registered {
			co.senders.Done()
		}
		if chosen == killIdx {
			vm.abortIfKilled()
			return Nil
		}

		if hasDefault && chosen == len(reflectCases)-1 {
			return runDefault()
		}
		caseIdx := slotCase[chosen]
		if slotIsDone[chosen] {
			// A send case's channel closed while we waited: that case can
			// never fire — drop it and re-select with the rest.
			disabled[caseIdx] = true
			continue
		}
		return vm.executeSelectHandler(interp, cases, caseIdx, recv, recvOK)
	}
}

// primitiveSelectMixed handles select with a mix of local and remote channels.
// Uses a polling strategy: try non-blocking ops on all channels in a loop
// with exponential backoff.
func (vm *VM) primitiveSelectMixed(cases []SelectCase, defaultHandler Value) Value {
	interp := vm.currentInterpreter()

	// If we have a default, try once non-blocking then return default
	hasDefault := defaultHandler != Nil

	maxWait := 100 * time.Millisecond
	wait := time.Millisecond

	for {
		// Try each case non-blocking, tracking whether any case could still
		// proceed. A closed channel can never satisfy its case (send: closed;
		// recv: closed and drained), so if EVERY case is dead the select can
		// never fire — return nil instead of busy-spinning the backoff forever.
		anyLive := false
		for i, c := range cases {
			if c.Dir == reflect.SelectRecv {
				val, gotValue, closed := vm.tryReceiveAny(c)
				if gotValue {
					return vm.executeSelectHandlerWithValue(interp, cases[i], val)
				}
				if !closed {
					anyLive = true
				}
			} else if c.Dir == reflect.SelectSend {
				if vm.sendCaseClosed(c) {
					continue // dead: sending on a closed channel can never succeed
				}
				anyLive = true
				if vm.trySendAny(c) {
					return vm.executeSelectHandlerNoValue(interp, cases[i])
				}
			}
		}

		// No case ready
		if hasDefault {
			bv := interp.getBlockValue(defaultHandler)
			if bv == nil {
				return Nil
			}
			return interp.ExecuteBlock(
				bv.Block, bv.Captures, nil,
				bv.HomeFrame, bv.HomeSelf, bv.HomeMethod,
			)
		}

		if !anyLive {
			return Nil // all cases closed; nothing can ever proceed
		}

		// Backoff and retry
		vm.sleepKillable(wait)
		if wait < maxWait {
			wait *= 2
			if wait > maxWait {
				wait = maxWait
			}
		}
	}
}

// sendCaseClosed reports whether a send case's channel is closed (so the send
// can never succeed).
func (vm *VM) sendCaseClosed(c SelectCase) bool {
	if c.Channel != nil {
		return c.Channel.Closed()
	}
	if c.Remote != nil {
		return c.Remote.IsClosed()
	}
	return true // no channel wired — treat as dead
}

// tryReceiveAny attempts a non-blocking receive from a local or remote channel.
// Returns (value, gotValue, closed): closed is true when the channel is closed
// and drained, so the caller can stop polling it.
func (vm *VM) tryReceiveAny(c SelectCase) (Value, bool, bool) {
	if c.Channel != nil {
		val, gotValue, open := c.Channel.TryReceive()
		if gotValue {
			return val, true, false
		}
		return Nil, false, !open
	}
	if c.Remote != nil && c.Remote.TryReceiveFunc != nil {
		data, gotValue, open, err := c.Remote.TryReceiveFunc(c.Remote.ChannelID)
		if err != nil {
			return Nil, false, c.Remote.IsClosed()
		}
		if !gotValue {
			return Nil, false, !open || c.Remote.IsClosed()
		}
		val, derr := vm.DeserializeValue(data)
		if derr != nil {
			// The value was consumed from the channel; dropping it silently
			// would lose a message. Signal (matching RemoteChannel>>receive).
			return vm.signalRemoteError("select: deserialize received value: " + derr.Error()), false, false
		}
		return val, true, false
	}
	return Nil, false, true
}

// trySendAny attempts a non-blocking send on either a local or remote channel.
func (vm *VM) trySendAny(c SelectCase) bool {
	if c.Channel != nil {
		return c.Channel.SafeTrySend(c.Value)
	}
	if c.Remote != nil && c.Remote.TrySendFunc != nil {
		data, err := vm.SerializeValue(c.Value)
		if err != nil {
			return false
		}
		sent, err := c.Remote.TrySendFunc(c.Remote.ChannelID, data)
		return err == nil && sent
	}
	return false
}

// executeSelectHandler handles the result of a chosen case from reflect.Select.
func (vm *VM) executeSelectHandler(interp *Interpreter, cases []SelectCase, chosen int, recv reflect.Value, recvOK bool) Value {
	if chosen >= len(cases) {
		return Nil
	}
	handler := cases[chosen].Handler

	bv := interp.getBlockValue(handler)
	if bv == nil {
		return Nil
	}

	var args []Value
	if cases[chosen].Dir == reflect.SelectRecv {
		if recvOK && recv.IsValid() {
			args = []Value{recv.Interface().(Value)}
		} else {
			args = []Value{Nil}
		}
	}

	return interp.ExecuteBlock(
		bv.Block, bv.Captures, args,
		bv.HomeFrame, bv.HomeSelf, bv.HomeMethod,
	)
}

// executeSelectHandlerWithValue executes a receive handler with the given value.
func (vm *VM) executeSelectHandlerWithValue(interp *Interpreter, c SelectCase, val Value) Value {
	bv := interp.getBlockValue(c.Handler)
	if bv == nil {
		return Nil
	}
	return interp.ExecuteBlock(
		bv.Block, bv.Captures, []Value{val},
		bv.HomeFrame, bv.HomeSelf, bv.HomeMethod,
	)
}

// executeSelectHandlerNoValue executes a send handler (no value argument).
func (vm *VM) executeSelectHandlerNoValue(interp *Interpreter, c SelectCase) Value {
	bv := interp.getBlockValue(c.Handler)
	if bv == nil {
		return Nil
	}
	return interp.ExecuteBlock(
		bv.Block, bv.Captures, nil,
		bv.HomeFrame, bv.HomeSelf, bv.HomeMethod,
	)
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
	arr := vm.getArrayValue(casesArray)
	if arr == nil {
		return Nil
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

// parseSelectCase extracts channel, handler, and direction from a case value.
// Supports both local Channel and RemoteChannel values.
func (vm *VM) parseSelectCase(caseVal Value) (SelectCase, bool) {
	obj := ObjectFromValue(caseVal)
	if obj == nil {
		return SelectCase{}, false
	}

	numSlots := obj.NumSlots()
	if numSlots < 2 {
		return SelectCase{}, false
	}

	key := obj.GetSlot(0)   // channel
	value := obj.GetSlot(1) // handler

	// Try local channel first
	ch := vm.getChannel(key)
	if ch != nil {
		if numSlots >= 4 {
			isSend := obj.GetSlot(2)
			if isSend == True {
				sendValue := obj.GetSlot(3)
				return SelectCase{
					Channel: ch,
					Dir:     reflect.SelectSend,
					Value:   sendValue,
					Handler: value,
				}, true
			}
		}
		return SelectCase{
			Channel: ch,
			Dir:     reflect.SelectRecv,
			Handler: value,
		}, true
	}

	// Try remote channel
	remote := vm.getRemoteChannel(key)
	if remote != nil {
		if numSlots >= 4 {
			isSend := obj.GetSlot(2)
			if isSend == True {
				sendValue := obj.GetSlot(3)
				return SelectCase{
					Remote:  remote,
					Dir:     reflect.SelectSend,
					Value:   sendValue,
					Handler: value,
				}, true
			}
		}
		return SelectCase{
			Remote:  remote,
			Dir:     reflect.SelectRecv,
			Handler: value,
		}, true
	}

	return SelectCase{}, false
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
