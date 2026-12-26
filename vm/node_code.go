package vm

import (
	"bytes"
	"encoding/binary"
	"fmt"
	"maps"
	"slices"
	"strings"
	"sync"
)

// Code between nodes. A block travels with the classes of this program that it
// can reach, unless the other node has them from an earlier message. There they
// live in a codeSpace, which no program sees but the one they came from.
//
// A message with code is, after its header:
//
//	the number of new classes; each one's name, superclass and variables
//	the number of new or changed classes; each one's methods
//	the values that the message is about
//	the class variables of the new classes
//
// Classes are known by numbers that the sender gives them.

// codeSender knows which classes the other node has, and in what state.
type codeSender struct {
	mu      sync.Mutex // held while a message with code is made and sent, so that messages leave in the order that this describes
	classes map[*Class]*sentClass
	lastID  uint64
	epoch   uint64 // methodEpoch when the methods were last compared
}

type sentClass struct {
	id      uint64
	shape   string // a class with other variables is another class to the other node
	methods []byte
}

// definitions are the classes that a message has to bring along.
type definitions struct {
	added  map[*Class]*sentClass
	shells []byte
	queue  []*Class // whose methods are still to be written
}

func shapeOf(c *Class) string {
	var b strings.Builder
	for ; c != nil && !c.Library; c = c.Superclass {
		fmt.Fprintf(&b, "%s(%s)(%s)", c.FullName(), strings.Join(c.InstVars, " "), strings.Join(c.ClassVars, " "))
	}
	if c != nil {
		b.WriteString(c.FullName())
	}
	return b.String()
}

func (e *encoder) sendWithCode(kind byte, vs []Value) {
	code := &e.n.code
	code.mu.Lock()
	defer code.mu.Unlock()
	if code.classes == nil {
		code.classes = map[*Class]*sentClass{}
	}
	header := e.b
	e.b = nil
	e.defs = &definitions{added: map[*Class]*sentClass{}}
	epoch := methodEpoch.Load()
	if epoch != code.epoch {
		for c, sent := range code.classes {
			if sent.shape != shapeOf(c) {
				delete(code.classes, c)
			} else {
				e.defs.queue = append(e.defs.queue, c)
			}
		}
	}

	for _, v := range vs {
		e.value(v)
	}
	bodies := map[*sentClass][]byte{}
	var changed []byte
	for i := 0; i < len(e.defs.queue); i++ { // which grows meanwhile
		c := e.defs.queue[i]
		sent, added := e.defs.added[c]
		if !added {
			sent = code.classes[c]
		}
		body := e.methodsOf(c)
		if added {
			e.classVariables(c, sent.id)
		} else if bytes.Equal(body, sent.methods) {
			continue
		}
		bodies[sent] = body
		changed = appendString(binary.AppendUvarint(changed, sent.id), string(body))
	}
	e.b = append(e.b, 0) // the end of the class variables

	header = append(binary.AppendUvarint(header, uint64(len(e.defs.added))), e.defs.shells...)
	header = append(binary.AppendUvarint(header, uint64(len(bodies))), changed...)
	if err := e.n.post(kind, append(header, e.b...)); err != nil {
		panic(err)
	}
	for sent, body := range bodies {
		sent.methods = body
	}
	maps.Copy(code.classes, e.defs.added)
	code.epoch = epoch
}

// idOf answers the number of a class of this program, and sees to it that the
// message brings the class if necessary.
func (code *codeSender) idOf(e *encoder, c *Class) uint64 {
	if sent := code.classes[c]; sent != nil {
		return sent.id
	}
	if sent := e.defs.added[c]; sent != nil {
		return sent.id
	}
	names := c.AllInstVarNames()
	if c.Superclass == nil || c.NumSlots != len(names) {
		e.fail("the class %s cannot be sent to another node", c.FullName())
	}
	// The superclass comes first.
	shell := e.fork()
	shell.class(c.Superclass)
	shell.string(c.Namespace)
	shell.string(c.Name)
	for _, names := range [][]string{c.InstVars, c.ClassVars} {
		shell.uvarint(uint64(len(names)))
		for _, name := range names {
			shell.string(name)
		}
	}
	code.lastID++
	sent := &sentClass{id: code.lastID, shape: shapeOf(c)}
	e.defs.added[c] = sent
	e.defs.shells = appendString(binary.AppendUvarint(e.defs.shells, sent.id), string(shell.b))
	e.defs.queue = append(e.defs.queue, c)
	return sent.id
}

// fork answers an encoder for a part of the message that stands on its own.
func (e *encoder) fork() *encoder {
	return &encoder{n: e.n, vm: e.vm, withCode: true, defs: e.defs, numbers: newNumbers()}
}

func (e *encoder) classVariables(c *Class, id uint64) {
	for _, name := range c.ClassVars {
		if v := e.vm.registry.GetClassVar(c, name); v != Nil {
			e.b = append(e.b, 1)
			e.uvarint(id)
			e.string(name)
			e.where = fmt.Sprintf(" (in the class variable %s of %s)", name, c.FullName())
			e.value(v)
			e.where = ""
		}
	}
}

func (e *encoder) methodsOf(c *Class) []byte {
	e = e.fork()
	for _, vt := range []*VTable{c.VTable, c.ClassVTable} {
		methods := make(map[string]*CompiledMethod)
		for selector, m := range vt.LocalMethods() {
			name := e.vm.Selectors.Name(selector)
			compiled, ok := m.(*CompiledMethod)
			if !ok {
				e.fail("the class %s cannot be sent to another node, because its method %s is written in Go", c.FullName(), name)
			}
			methods[name] = compiled
		}
		e.uvarint(uint64(len(methods)))
		for _, name := range slices.Sorted(maps.Keys(methods)) { // so that the result only depends on the methods
			m := methods[name]
			e.string(name)
			e.uvarint(uint64(m.Arity))
			e.uvarint(uint64(m.NumTemps))
			e.instructions(c, m.Bytecode, m.Literals, m.SourceMap, nil)
			e.uvarint(uint64(len(m.Blocks)))
			for _, b := range m.Blocks {
				e.blockMethod(c, b, nil)
			}
		}
	}
	return e.b
}

func (e *encoder) blockMethod(home *Class, b *BlockMethod, renumber map[int]int) {
	e.uvarint(uint64(b.Arity))
	e.uvarint(uint64(b.NumTemps))
	e.uvarint(uint64(b.NumCaptures))
	e.instructions(home, b.Bytecode, b.Literals, b.SourceMap, renumber)
}

// eachInstruction calls f with the position of each instruction.
func eachInstruction(bc []byte, f func(op Opcode, at int)) error {
	for at := 0; at < len(bc); {
		op := Opcode(bc[at])
		if _, ok := opcodeTable[op]; !ok || at+1+op.OperandBytes() > len(bc) {
			return fmt.Errorf("unreadable code at offset %d", at)
		}
		f(op, at)
		at += 1 + op.OperandBytes()
	}
	return nil
}

func operand(bc []byte, at int) int { return int(binary.LittleEndian.Uint16(bc[at+1:])) }

func setOperand(bc []byte, at, n int) { binary.LittleEndian.PutUint16(bc[at+1:], uint16(n)) }

// instructions writes code, with what only means something here replaced:
// selector numbers by positions in a list of names, and the names of this
// program's classes by the classes. A block that is sent without its method
// gets new numbers for the blocks in it.
func (e *encoder) instructions(home *Class, bytecode []byte, literals []Value, where []SourceLoc, renumber map[int]int) {
	bc, literals := slices.Clone(bytecode), slices.Clone(literals)
	var names []string
	positions := map[int]int{}
	values := map[string]int{}
	err := eachInstruction(bc, func(op Opcode, at int) {
		switch op {
		case OpSend, OpSendSuper, OpTailSend:
			selector := operand(bc, at)
			i, ok := positions[selector]
			if !ok {
				i = len(names)
				positions[selector] = i
				names = append(names, e.vm.Selectors.Name(selector))
			}
			setOperand(bc, at, i)
		case OpPushGlobal:
			name := e.vm.getStringLike(literals[operand(bc, at)])
			i, ok := values[name]
			if !ok {
				v, found := e.ownGlobal(home, name, renumber != nil)
				if !found {
					break
				}
				i = len(literals)
				values[name] = i
				literals = append(literals, v)
			}
			bc[at] = byte(OpPushLiteral)
			setOperand(bc, at, i)
		case OpCreateBlock:
			if renumber != nil {
				setOperand(bc, at, renumber[operand(bc, at)])
			}
		}
	})
	if err != nil || len(literals) > 1<<16 {
		e.fail("some code cannot be sent to another node")
	}
	e.uvarint(uint64(len(names)))
	for _, name := range names {
		e.string(name)
	}
	e.uvarint(uint64(len(literals)))
	for _, literal := range literals {
		e.value(literal)
	}
	e.string(string(bc))
	e.uvarint(uint64(len(where)))
	for _, loc := range where {
		e.uvarint(uint64(loc.Offset))
		e.uvarint(uint64(loc.Line))
		e.uvarint(uint64(loc.Column))
	}
}

// ownGlobal answers the value of a global in code of class home, if the other
// node could not find it by its name. That is so for the classes of this
// program and, in a block, for its variables: they are copied like the
// temporary variables that the block uses, unless it assigns to them.
func (e *encoder) ownGlobal(home *Class, name string, inBlock bool) (Value, bool) {
	if home != nil && home.findClassVarOwner(name) != nil {
		return Nil, false
	}
	v, ok := e.vm.currentInterpreter().LookupGlobal(name)
	if c := e.vm.GetClassFromValue(v); c != nil {
		return v, !(c.Library && c.FullName() == name)
	}
	return v, ok && inBlock && !sandboxGlobals[name] && !e.assigned[name]
}

const (
	blockHasSelf = 1 << iota
	blockHasClass
	blockInClassMethod
)

func (e *encoder) block(bv *BlockValue) {
	home := bv.Block.Outer
	if home == nil {
		home = bv.HomeMethod
	}
	var class *Class
	if home != nil {
		class = home.Class()
	}
	// The blocks inside it come along, and what they need of the method.
	blocks, numbers := []*BlockMethod{bv.Block}, map[int]int{}
	flags := byte(0)
	for i := 0; i < len(blocks); i++ {
		b := blocks[i]
		_ = eachInstruction(b.Bytecode, func(op Opcode, at int) {
			switch op {
			case OpPushSelf, OpPushIvar, OpStoreIvar, OpReturnSelf, OpCaptureIvar, OpPushContext:
				flags |= blockHasSelf
			case OpSendSuper:
				flags |= blockHasSelf | blockHasClass
			case OpPushGlobal, OpStoreGlobal:
				if class != nil && class.findClassVarOwner(e.vm.getStringLike(b.Literals[operand(b.Bytecode, at)])) != nil {
					flags |= blockHasClass
				}
			case OpCreateBlock:
				if n := operand(b.Bytecode, at); bv.HomeMethod == nil || n >= len(bv.HomeMethod.Blocks) {
					e.fail("some code cannot be sent to another node")
				} else if _, ok := numbers[n]; !ok {
					numbers[n] = len(blocks)
					blocks = append(blocks, bv.HomeMethod.Blocks[n])
				}
			}
		})
	}
	name := ""
	if home != nil {
		name = home.name
		if home.IsClassMethod {
			flags |= blockInClassMethod
		}
	}
	outer := e.where
	e.b = append(e.b, wireBlock, flags)
	e.string(name)
	if flags&blockHasSelf != 0 {
		e.where = " (self in the block)"
		e.value(bv.HomeSelf)
	}
	if flags&blockHasClass != 0 {
		e.class(class)
	}
	e.uvarint(uint64(len(blocks)))
	for _, b := range blocks {
		e.blockMethod(class, b, numbers)
	}
	e.where = " (which the block uses)"
	e.uvarint(uint64(len(bv.Captures)))
	for _, v := range bv.Captures {
		e.value(v)
	}
	e.where = outer
}

// ---------------------------------------------------------------------------
// The receiving end
// ---------------------------------------------------------------------------

// codeSpace is where the code from another node lives: in the sandbox, with the
// classes that it brought, for as long as the connection.
type codeSpace struct {
	n      *Node
	limits *restriction

	// Used by the reader of the connection only.
	classes map[uint64]*Class
	broken  map[uint64]string // why a class that was sent cannot be used

	mu        sync.Mutex
	processes map[*ProcessObject]bool
	closed    bool
}

func newCodeSpace(n *Node) *codeSpace {
	s := &codeSpace{n: n, classes: map[uint64]*Class{}, broken: map[uint64]string{}, processes: map[*ProcessObject]bool{}}
	s.limits = &restriction{names: sandboxGlobals, allowed: true, space: s}
	return s
}

// codeSpace answers the space of the current process if it runs code from
// another node, and nil otherwise.
func (vm *VM) codeSpace() *codeSpace { return vm.currentRights().codeSpace() }

func (r *restriction) codeSpace() *codeSpace {
	if r == nil {
		return nil
	}
	return r.space
}

// started notes a process, so that it does not outlive the connection.
func (s *codeSpace) started(vm *VM, proc *ProcessObject) {
	if s == nil {
		return
	}
	s.mu.Lock()
	s.processes[proc] = true
	closed := s.closed
	s.mu.Unlock()
	if closed {
		vm.FinishProcess(proc, ExitSignal("shutdown", Nil))
	}
}

func (s *codeSpace) ended(proc *ProcessObject) {
	if s == nil {
		return
	}
	s.mu.Lock()
	delete(s.processes, proc)
	last := s.closed && len(s.processes) == 0
	s.mu.Unlock()
	if last {
		s.forget()
	}
}

// close ends the processes.
func (s *codeSpace) close() {
	s.mu.Lock()
	s.closed = true
	processes := slices.Collect(maps.Keys(s.processes))
	s.mu.Unlock()
	for _, proc := range processes {
		s.n.vm.FinishProcess(proc, ExitSignal("shutdown", Nil))
	}
	if len(processes) == 0 {
		s.forget()
	}
}

// forget frees the class variables, which the VM keeps apart from the classes.
func (s *codeSpace) forget() {
	for _, c := range s.classes {
		s.n.vm.registry.dropClassVars(c)
	}
}

// receiveCode reads the classes at the start of a message. One that cannot be
// used does no harm until something uses it.
func (d *decoder) receiveCode() {
	s := d.space
	for range d.count() {
		id := d.uvarint()
		shell := &decoder{n: d.n, vm: d.vm, b: []byte(d.string()), space: s}
		if err := d.run(func() {
			super := shell.class()
			namespace, name := shell.string(), shell.string()
			c := NewClassWithInstVars(name, super, shell.strings())
			c.Namespace, c.ClassVars = namespace, shell.strings()
			s.classes[id] = c
		}); err != nil {
			s.broken[id] = err.Error()
		}
	}
	for range d.count() {
		id := d.uvarint()
		body := &decoder{n: d.n, vm: d.vm, b: []byte(d.string()), space: s}
		if s.broken[id] != "" {
			continue
		}
		if err := d.run(func() { body.methods(s.class(id)) }); err != nil {
			s.broken[id] = err.Error()
		}
	}
}

func (s *codeSpace) class(id uint64) *Class {
	c := s.classes[id]
	if why := s.broken[id]; why != "" {
		panic(failf("%s", why))
	}
	if c == nil {
		panic(failf("the other node sent something of a class that it did not send"))
	}
	return c
}

func (d *decoder) receiveClassVariables() {
	for d.byte() != 0 {
		c, name := d.space.classes[d.uvarint()], d.string()
		if v := d.value(); c != nil {
			d.vm.registry.SetClassVar(c, name, v)
		}
	}
}

func (d *decoder) strings() []string {
	list := make([]string, d.count())
	for i := range list {
		list[i] = d.string()
	}
	return list
}

func (d *decoder) methods(c *Class) {
	for side, vt := range []*VTable{c.VTable, c.ClassVTable} {
		methods := make(map[int]Method)
		for range d.count() {
			m := &CompiledMethod{class: c, name: d.string(), IsClassMethod: side == 1, limits: d.space.limits}
			m.selector = d.vm.Selectors.Intern(m.name)
			m.Arity, m.NumTemps = d.size(), d.size()
			code := d.instructions()
			m.Bytecode, m.Literals, m.SourceMap = code.Bytecode, code.Literals, code.SourceMap
			blocks := code.blocks
			for range d.count() {
				b, inside := d.blockMethod(m)
				m.Blocks = append(m.Blocks, b)
				blocks = max(blocks, inside)
			}
			if blocks > len(m.Blocks) || m.Arity > m.NumTemps {
				panic(errTruncated)
			}
			methods[m.selector] = m
		}
		vt.replaceMethods(methods)
	}
}

func (d *decoder) size() int {
	n := d.uvarint()
	if n > 1<<16 {
		panic(errTruncated)
	}
	return int(n)
}

// blockMethod also answers how many blocks its method needs to have.
func (d *decoder) blockMethod(home *CompiledMethod) (*BlockMethod, int) {
	b := &BlockMethod{Outer: home, Arity: d.size(), NumTemps: d.size(), NumCaptures: d.size()}
	code := d.instructions()
	b.Bytecode, b.Literals, b.SourceMap = code.Bytecode, code.Literals, code.SourceMap
	if b.Arity > b.NumTemps {
		panic(errTruncated)
	}
	return b, code.blocks
}

type receivedCode struct {
	Bytecode  []byte
	Literals  []Value
	SourceMap []SourceLoc
	blocks    int
}

func (d *decoder) instructions() (code receivedCode) {
	names := d.strings()
	for range d.count() {
		code.Literals = append(code.Literals, d.value())
	}
	bc := []byte(d.string())
	bad := false
	err := eachInstruction(bc, func(op Opcode, at int) {
		switch op {
		case OpSend, OpSendSuper, OpTailSend:
			if n := operand(bc, at); n < len(names) {
				setOperand(bc, at, d.vm.Selectors.Intern(names[n]))
			} else {
				bad = true
			}
		case OpPushLiteral, OpPushGlobal, OpStoreGlobal, OpPushClassVar, OpStoreClassVar:
			bad = bad || operand(bc, at) >= len(code.Literals)
		case OpCreateBlock:
			code.blocks = max(code.blocks, operand(bc, at)+1)
		}
	})
	if err == nil {
		err = VerifyStack(bc)
	}
	if err != nil || bad {
		d.fail("the other node sent code that is damaged")
	}
	code.Bytecode = bc
	for range d.count() {
		code.SourceMap = append(code.SourceMap, SourceLoc{Offset: int(d.uvarint()), Line: int(d.uvarint()), Column: int(d.uvarint())})
	}
	return code
}

func (d *decoder) block() Value {
	if d.space == nil {
		d.fail("the other node sent code where only data will do")
	}
	home := &CompiledMethod{}
	bv := &BlockValue{HomeFrame: -1, HomeSelf: Nil, HomeMethod: home, limits: d.space.limits}
	v := d.number(makeBlockValue(bv))
	flags := d.byte()
	home.name, home.IsClassMethod = d.string(), flags&blockInClassMethod != 0
	if flags&blockHasSelf != 0 {
		bv.HomeSelf = d.value()
	}
	if flags&blockHasClass != 0 {
		home.class = d.class()
	}
	needed := 1
	for range d.count() {
		b, inside := d.blockMethod(home)
		home.Blocks = append(home.Blocks, b)
		needed = max(needed, inside)
	}
	if needed > len(home.Blocks) {
		panic(errTruncated)
	}
	bv.Block = home.Blocks[0]
	for range d.count() {
		bv.Captures = append(bv.Captures, d.value())
	}
	return v
}

// ---------------------------------------------------------------------------
// Running it
// ---------------------------------------------------------------------------

const (
	spawnForProcess = 1 << iota // reply with the process, not with its result
	spawnWithArgument
)

// spawnOn sends a block to another node, to run there.
// assignedGlobals answers the global variables that a block assigns to, one after
// the other with its value. The process on the other node starts with these.
func (e *encoder) assignedGlobals(bv *BlockValue) (names []Value) {
	e.assigned = map[string]bool{}
	seen := map[*BlockMethod]bool{}
	var look func(b *BlockMethod)
	look = func(b *BlockMethod) {
		if seen[b] {
			return
		}
		seen[b] = true
		_ = eachInstruction(b.Bytecode, func(op Opcode, at int) {
			switch op {
			case OpStoreGlobal:
				name := e.vm.getStringLike(b.Literals[operand(b.Bytecode, at)])
				if v, ok := e.vm.currentInterpreter().LookupGlobal(name); ok && !e.assigned[name] && !sandboxGlobals[name] {
					names = append(names, e.vm.registry.NewStringValue(name), v)
				}
				e.assigned[name] = true
			case OpCreateBlock:
				if n := operand(b.Bytecode, at); bv.HomeMethod != nil && n < len(bv.HomeMethod.Blocks) {
					look(bv.HomeMethod.Blocks[n])
				}
			}
		})
	}
	look(bv.Block)
	return names
}

func (n *Node) spawnOn(block Value, args []Value, flags byte, done func(byte, Value, error)) (uint64, error) {
	if len(args) > 0 {
		flags |= spawnWithArgument
	}
	return n.call(n.vm.codeSpace(), done, func(call uint64) error {
		e := newEncoder(n, append(binary.AppendUvarint(nil, call), flags))
		e.withCode = true
		globals := e.vm.NewArrayWithElements(e.assignedGlobals(block.blockPtr()))
		return e.send(frameSpawn, append([]Value{block, globals}, args...)...)
	})
}

func (n *Node) receiveSpawn(d *decoder, call uint64) {
	if !n.allowed.Spawn {
		d.fail("the node does not let this one, whose id is %s, run code there", n.id)
	}
	flags := d.byte()
	count := 2
	if flags&spawnWithArgument != 0 {
		count = 3
	}
	vs := d.valuesIn(n.space, count)
	bv, globals, args := vs[0].blockPtr(), n.vm.getArrayValue(vs[1]), vs[2:]
	if bv == nil || len(globals)%2 != 0 || bv.Block.Arity != len(args) {
		panic(errTruncated)
	}
	limits := &restriction{outer: n.space.limits, space: n.space, globals: map[string]Value{}}
	for i := 0; i < len(globals); i += 2 {
		limits.globals[n.vm.getStringLike(globals[i])] = globals[i+1]
	}
	proc := n.vm.newProcess()
	if flags&spawnForProcess != 0 {
		n.vm.startProcess(proc, bv, limits, newBudget(defaultSandboxLimits, nil), args, nil)
		n.reply(call, replyValue, processToValue(proc), false, true)
		return
	}
	proc.waiters.Add(1)
	n.vm.startProcess(proc, bv, limits, newBudget(defaultSandboxLimits, nil), args, func() {
		reason := proc.ExitReason()
		switch {
		case isExceptionValue(reason.ExceptionValue):
			n.reply(call, replyException, reason.ExceptionValue, false, true)
		case reason.Error != nil:
			n.fail(call, reason.Error)
		case !reason.Normal:
			n.fail(call, failf("the process on the other node was terminated"))
		default:
			n.reply(call, replyValue, reason.Result, false, true)
		}
	})
}
