package vm

import "context"

// What Maggie code sees of other nodes: Node, RemoteProcess, RemoteChannel, and
// forkOn: and spawnOn: of Block.

func (vm *VM) signalRemote(err error) Value {
	return vm.signalException(vm.RemoteErrorClass, vm.registry.NewStringValue(err.Error()))
}

func (vm *VM) registerNodePrimitives() {
	vm.registerNodeClassPrimitives()
	vm.registerRemoteProcessPrimitives()
	vm.registerRemoteChannelPrimitives()

	// The argument is an Array of what the block gets.
	vm.BlockClass.AddMethod2(vm.Selectors, "primForkOn:with:", func(v *VM, block, node, args Value) Value {
		n, elements := v.spawnArguments("forkOn:", block, node, args)
		if n == nil {
			return Nil
		}
		n.awaitRoom()
		f := NewFuture(v)
		if _, err := n.spawnOn(block, elements, 0, f.settle); err != nil {
			if !n.isLost() {
				return v.signalRemote(err) // the block cannot be sent
			}
			f.fail(err.Error())
		}
		return futureToValue(f)
	})
	vm.BlockClass.AddMethod2(vm.Selectors, "primSpawnOn:with:", func(v *VM, block, node, args Value) Value {
		n, elements := v.spawnArguments("spawnOn:", block, node, args)
		if n == nil {
			return Nil
		}
		n.awaitRoom()
		a := n.await(func(done func(byte, Value, error)) (uint64, error) {
			return n.spawnOn(block, elements, spawnForProcess, done)
		})
		if a.err != nil {
			return v.signalRemote(a.err)
		}
		return a.v
	})
}

func (vm *VM) spawnArguments(selector string, block, node, args Value) (*Node, []Value) {
	n := nodeOf(node)
	if n == nil {
		vm.SignalTypeError(selector, 1, "a Node", node)
		return nil, nil
	}
	elements, _ := vm.elementsOf(args)
	if arity := block.blockPtr().Block.Arity; arity != len(elements) {
		vm.signalWrongArgumentCount(arity, len(elements))
		return nil, nil
	}
	return n, elements
}

func nodeOf(v Value) *Node {
	if v.ptr != nil && v.hi == kindNode {
		return (*Node)(v.ptr)
	}
	return nil
}

func (vm *VM) registerNodeClassPrimitives() {
	c := vm.createClass("Node", vm.ObjectClass)
	vm.NodeClass = c
	vm.globals["Node"] = vm.classValue(c)
	s := vm.Selectors

	result := func(v *VM, answer func() Value, err error) Value {
		if err != nil {
			return v.NewFailureResult(err.Error())
		}
		return v.NewSuccessResult(answer())
	}
	text := func(selector string, v *VM, arg Value) (string, bool) {
		if !IsStringValue(arg) {
			v.SignalTypeError(selector, 1, "a String", arg)
			return "", false
		}
		return v.registry.GetStringContent(arg), true
	}
	c.AddClassMethod1(s, "connect:", func(v *VM, _, address Value) Value {
		at, ok := text("connect:", v, address)
		if !ok {
			return Nil
		}
		ctx := v.killCtx()
		if ctx == nil {
			ctx = context.Background()
		}
		v.mayConnect(at)
		n, err := v.ConnectNode(ctx, at)
		v.abortIfKilled()
		return result(v, func() Value { return n.toValue() }, err)
	})
	c.AddClassMethod1(s, "listen:", func(v *VM, _, address Value) Value {
		at, ok := text("listen:", v, address)
		if !ok {
			return Nil
		}
		v.mayConnect(at)
		bound, err := v.ListenForNodes(at)
		return result(v, func() Value { return v.registry.NewStringValue(bound) }, err)
	})
	c.AddClassMethod0(s, "stopListening", func(v *VM, recv Value) Value {
		v.stopListeningForNodes()
		return recv
	})
	c.AddClassMethod0(s, "id", func(v *VM, _ Value) Value {
		config, err := v.nodeConfig()
		return result(v, func() Value { return v.registry.NewStringValue(config.ID().String()) }, err)
	})
	c.AddClassMethod0(s, "loopback", func(v *VM, _ Value) Value {
		n, err := v.ConnectToSelf()
		if err != nil {
			return v.signalRemote(err)
		}
		return n.toValue()
	})
	c.AddClassMethod0(s, "all", func(v *VM, _ Value) Value {
		var nodes []Value
		for _, n := range v.openNodes() {
			nodes = append(nodes, n.toValue())
		}
		return v.NewArrayWithElements(nodes)
	})

	c.AddMethod0(s, "address", func(v *VM, recv Value) Value { return v.registry.NewStringValue(nodeOf(recv).address) })
	c.AddMethod0(s, "id", func(v *VM, recv Value) Value { return v.registry.NewStringValue(nodeOf(recv).id.String()) })
	c.AddMethod0(s, "isConnected", func(_ *VM, recv Value) Value { return FromBool(!nodeOf(recv).isLost()) })
	c.AddMethod0(s, "close", func(_ *VM, recv Value) Value {
		nodeOf(recv).close()
		return recv
	})
	c.AddMethod1(s, "processNamed:", func(v *VM, recv, name Value) Value {
		if !IsStringValue(name) && !name.IsSymbol() {
			return v.SignalTypeError("processNamed:", 1, "a String or Symbol", name)
		}
		return nodeOf(recv).processRef(v.getStringLike(name))
	})
}

func (vm *VM) registerRemoteProcessPrimitives() {
	c := vm.createClass("RemoteProcess", vm.ObjectClass)
	vm.RemoteProcessClass = c
	vm.globals["RemoteProcess"] = vm.classValue(c)
	s := vm.Selectors

	send := func(v *VM, recv Value, selector string, payload Value) Value {
		r := remoteRefOf(recv)
		if err := r.send(v.currentProcessValue(), selector, payload); err != nil {
			if !r.n.isLost() {
				return v.signalRemote(err) // the payload cannot be sent
			}
			return False
		}
		return True
	}
	c.AddMethod1(s, "send:", func(v *VM, recv, payload Value) Value { return send(v, recv, "", payload) })
	c.AddMethod2(s, "send:with:", func(v *VM, recv, selector, payload Value) Value {
		return send(v, recv, v.getStringLike(selector), payload)
	})
	c.AddMethod2(s, "asyncSend:with:", func(v *VM, recv, selector, payload Value) Value {
		r, f := remoteRefOf(recv), NewFuture(v)
		if err := r.request(v.currentProcessValue(), v.getStringLike(selector), payload, f); err != nil {
			if !r.n.isLost() {
				return v.signalRemote(err)
			}
			f.fail(err.Error())
		}
		return futureToValue(f)
	})
	c.AddMethod0(s, "terminate", func(v *VM, recv Value) Value {
		r := remoteRefOf(recv)
		if r.name != "" {
			return v.signalRemote(failf("a process that is only known by its name cannot be terminated from another node"))
		}
		_ = r.n.post(frameTerminate, r.target(nil)[1:])
		return recv
	})
	c.AddMethod0(s, "isAlive", func(v *VM, recv Value) Value {
		r := remoteRefOf(recv)
		a := r.n.await(func(done func(byte, Value, error)) (uint64, error) { return r.monitor(monitorNow, done) })
		return FromBool(a.status == replyEmpty)
	})
	c.AddMethod0(s, "wait", func(v *VM, recv Value) Value {
		r := remoteRefOf(recv)
		a := r.n.await(func(done func(byte, Value, error)) (uint64, error) { return r.monitor(0, done) })
		return v.remoteOutcome(a)
	})
	c.AddMethod2(s, "wait:ifTimeout:", func(v *VM, recv, ms, block Value) Value {
		r, f, a := remoteRefOf(recv), NewFuture(v), answer{}
		call, err := r.monitor(0, func(status byte, end Value, err error) {
			a = answer{status, end, err}
			f.resolve(Nil, Nil)
		})
		if err != nil {
			return v.signalRemote(err)
		}
		waiting := true
		defer func() { // even if the process is terminated
			if waiting {
				r.n.cancel(call)
			}
		}()
		if !v.awaitFuture("wait:ifTimeout:", f, &ms) {
			return v.evaluateBlock(block, nil)
		}
		waiting = false
		return v.remoteOutcome(a)
	})
	c.AddMethod0(s, "node", func(_ *VM, recv Value) Value { return remoteRefOf(recv).n.toValue() })
	c.AddMethod0(s, "name", func(v *VM, recv Value) Value {
		if name := remoteRefOf(recv).name; name != "" {
			return v.registry.NewStringValue(name)
		}
		return Nil
	})
}

// remoteOutcome is processOutcome for the reply to a refState.monitor.
func (vm *VM) remoteOutcome(a answer) Value {
	if a.err != nil {
		return vm.signalRemote(a.err)
	}
	end, _ := vm.elementsOf(a.v)
	if len(end) != 4 {
		return Nil
	}
	switch reason, result, exception, trouble := end[0], end[1], end[2], end[3]; {
	case IsStringValue(trouble):
		return vm.signalRemote(failf("%s", vm.registry.GetStringContent(trouble)))
	case isExceptionValue(exception):
		return vm.signalExceptionObject(exception, vm.registry.GetExceptionFromValue(exception))
	case IsStringValue(reason):
		return vm.signalRemote(failf("%s", vm.registry.GetStringContent(reason)))
	default:
		return result
	}
}

// monitorRemote is MonitorProcess for a process on another node.
func (vm *VM) monitorRemote(watcher *ProcessObject, watched Value, r *remoteRef) *MonitorRef {
	ref := &MonitorRef{ID: vm.registry.ConcurrencyRegistry.AllocMonitorRefID(), Watcher: watcher.id}
	call, err := uint64(0), error(nil)
	ref.cancel = func() {}
	watcher.mu.Lock()
	if watcher.myMonitors == nil {
		watcher.myMonitors = make(map[uint64]*MonitorRef)
	}
	watcher.myMonitors[ref.ID] = ref
	watcher.mu.Unlock()

	ended := func(_ byte, v Value, err error) {
		reason, result := vm.Symbols.SymbolValue("noconnection"), Nil
		if end, _ := vm.elementsOf(v); err == nil && len(end) == 4 {
			reason, result = end[0], end[1]
		}
		vm.deliverDown(watcher, ref, watched, reason, result)
	}
	if call, err = r.monitor(0, ended); err != nil {
		ended(replyFailed, Nil, err)
		return ref
	}
	watcher.mu.Lock()
	ref.cancel = func() { r.n.cancel(call) }
	watcher.mu.Unlock()
	return ref
}

func (vm *VM) registerRemoteChannelPrimitives() {
	c := vm.createClass("RemoteChannel", vm.ObjectClass)
	vm.RemoteChannelClass = c
	vm.globals["RemoteChannel"] = vm.classValue(c)
	s := vm.Selectors

	c.AddMethod1(s, "send:", func(v *VM, recv, value Value) Value {
		switch a := remoteRefOf(recv).channel(channelSend, value); {
		case a.err != nil:
			return v.signalRemote(a.err)
		case a.status == replyClosed:
			return v.SignalPrimitiveError("Channel send:", "the channel is closed")
		}
		return recv
	})
	c.AddMethod1(s, "trySend:", func(v *VM, recv, value Value) Value {
		a := remoteRefOf(recv).channel(channelTrySend, value)
		if a.err != nil {
			return v.signalRemote(a.err)
		}
		return FromBool(a.status == replyValue)
	})
	// received answers a value, or what otherwise evaluates to.
	received := func(v *VM, a answer, otherwise Value) Value {
		switch {
		case a.err != nil:
			return v.signalRemote(a.err)
		case a.status == replyValue:
			return a.v
		case otherwise == Nil:
			return Nil
		default:
			return v.evaluateBlock(otherwise, nil)
		}
	}
	c.AddMethod0(s, "receive", func(v *VM, recv Value) Value {
		return received(v, remoteRefOf(recv).receive(), Nil)
	})
	c.AddMethod1(s, "receiveIfClosed:", func(v *VM, recv, block Value) Value {
		return received(v, remoteRefOf(recv).receive(), block)
	})
	c.AddMethod0(s, "tryReceive", func(v *VM, recv Value) Value {
		return received(v, remoteRefOf(recv).tryReceive(), Nil)
	})
	c.AddMethod1(s, "tryReceiveIfEmpty:", func(v *VM, recv, block Value) Value {
		return received(v, remoteRefOf(recv).tryReceive(), block)
	})
	ask := func(op byte) func(*VM, Value) Value {
		return func(v *VM, recv Value) Value { return received(v, remoteRefOf(recv).channel(op), Nil) }
	}
	c.AddMethod0(s, "close", func(v *VM, recv Value) Value {
		ask(channelClose)(v, recv)
		return recv
	})
	c.AddMethod0(s, "isClosed", ask(channelIsClosed))
	c.AddMethod0(s, "size", ask(channelSize))
	c.AddMethod0(s, "capacity", func(_ *VM, recv Value) Value { return FromSmallInt(int64(remoteRefOf(recv).capacity)) })
	c.AddMethod0(s, "node", func(_ *VM, recv Value) Value { return remoteRefOf(recv).n.toValue() })
	c.AddMethod1(s, "onReceive:", func(v *VM, recv, handler Value) Value {
		return v.createSelectCase(recv, handler, false, Nil)
	})
}
