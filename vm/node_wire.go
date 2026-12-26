package vm

import (
	"encoding/binary"
	"errors"
	"math"
	"math/big"
	"slices"
	"strings"
	"time"
	"unsafe"
)

// Values between nodes. A value is a tag and what belongs to it. Whatever has
// an identity is numbered, in the order in which it turns up, and is only
// referred to when it turns up again: so structure may be shared and cyclic.

const (
	wireNil byte = iota
	wireTrue
	wireFalse
	wireInteger    // signed varint
	wireBigInteger // whether it is negative, magnitude
	wireFloat
	wireCharacter
	wireSymbol
	wireString
	wireSeen       // number of a value that turned up before
	wireObject     // class, instance variables
	wireArray      // class, elements
	wireBytes      // a ByteArray
	wireDictionary // class, instance variables, keys and values
	wireList       // class, instance variables, elements
	wireException  // class, text, tag, receiver, message, instance variables, stack trace
	wireSuccess
	wireFailure
	wireTime // a DateTime
	wireClass
	wireMetaclass
	wireCell
	wireBlock
	wireChannel // a channel of the sender: flags, reference, capacity
	wireProcess // a process of the sender: flags, reference
	wireNamed   // a process of the sender or the receiver: whose, name
	wireYours   // a channel or process of the receiver: reference
)

const maxWireDepth = 10000

// flagCode on a reference or a message says that it belongs to code that came
// from the other node, so that the classes of values sent there go along.
const flagCode = 1

func appendString(b []byte, s string) []byte {
	return append(binary.AppendUvarint(b, uint64(len(s))), s...)
}

// ---------------------------------------------------------------------------
// Encoding
// ---------------------------------------------------------------------------

type encoder struct {
	n  *Node
	vm *VM
	b  []byte

	// withCode says that the receiver is code from this node, so that it knows
	// this program's classes by what was sent rather than by name.
	withCode bool
	// forCode says that the sender is code from the other node: messages to
	// what it shares may bring classes.
	forCode bool

	seen     []unsafe.Pointer
	numbers  map[unsafe.Pointer]uint64
	classes  []*Class
	shared   []uint64        // references that this message holds
	defs     *definitions    // the classes to bring along, if withCode
	assigned map[string]bool // the globals that the blocks in the message assign to
	data     bool            // it is for no node, but the answer of an isolated sandbox
	depth    int
	where    string // which instance variable is being encoded
}

func newEncoder(n *Node, header []byte) *encoder {
	return &encoder{n: n, vm: n.vm, b: header, numbers: newNumbers(), forCode: n.vm.codeSpace() != nil}
}

func newNumbers() map[unsafe.Pointer]uint64 { return map[unsafe.Pointer]uint64{} }

// run evaluates f, and answers the error that it failed with.
func (e *encoder) run(f func()) (err error) {
	defer recoverFailure(&err)
	f()
	return nil
}

func recoverFailure(err *error) {
	if r := recover(); r != nil {
		failure, ok := r.(*remoteFailure)
		if !ok {
			panic(r)
		}
		*err = failure
	}
}

func (e *encoder) fail(format string, args ...any) { panic(failf(format, args...)) }

// send encodes values behind what is already there, and posts the frame.
func (e *encoder) send(kind byte, vs ...Value) error {
	err := e.run(func() {
		if e.withCode {
			e.sendWithCode(kind, vs)
			return
		}
		for _, v := range vs {
			e.value(v)
		}
		if err := e.n.post(kind, e.b); err != nil {
			panic(err)
		}
	})
	if err != nil {
		e.unshare(0)
	}
	return err
}

// unshare takes back references that did not get sent after all.
func (e *encoder) unshare(keep int) {
	for _, id := range e.shared[keep:] {
		e.n.release(id, 1)
	}
	e.shared = e.shared[:keep]
}

// attempt encodes v, or nil if v cannot be sent.
func (e *encoder) attempt(v Value) {
	size, seen, classes, shared, depth := len(e.b), len(e.seen), len(e.classes), len(e.shared), e.depth
	if e.run(func() { e.value(v) }) != nil {
		for _, p := range e.seen[seen:] {
			delete(e.numbers, p)
		}
		e.b, e.seen, e.classes, e.depth = e.b[:size], e.seen[:seen], e.classes[:classes], depth
		e.unshare(shared)
		e.b = append(e.b, wireNil)
	}
}

func (e *encoder) uvarint(n uint64) { e.b = binary.AppendUvarint(e.b, n) }
func (e *encoder) string(s string)  { e.b = appendString(e.b, s) }

// again reports whether p has turned up before, and numbers it if not.
func (e *encoder) again(p unsafe.Pointer) bool {
	if n, ok := e.numbers[p]; ok {
		e.b = append(e.b, wireSeen)
		e.uvarint(n)
		return true
	}
	e.numbers[p] = uint64(len(e.seen))
	e.seen = append(e.seen, p)
	return false
}

func (e *encoder) value(v Value) {
	switch {
	case v.isHeap():
		if e.depth++; e.depth > maxWireDepth {
			e.fail("something nested more than %d deep cannot be sent to another node", maxWireDepth)
		}
		e.heapValue(v)
		e.depth--
	case v == Nil:
		e.b = append(e.b, wireNil)
	case v == True:
		e.b = append(e.b, wireTrue)
	case v == False:
		e.b = append(e.b, wireFalse)
	case v.IsSmallInt():
		e.b = binary.AppendVarint(append(e.b, wireInteger), v.SmallInt())
	case v.IsFloat():
		e.b = binary.LittleEndian.AppendUint64(append(e.b, wireFloat), math.Float64bits(v.Float64()))
	case IsCharacterValue(v):
		e.b = append(e.b, wireCharacter)
		e.uvarint(uint64(GetCharacterCodePoint(v)))
	case v.IsSymbol():
		e.b = append(e.b, wireSymbol)
		e.string(e.vm.Symbols.Name(v.SymbolID()))
	default:
		e.unsendable(v)
	}
}

func (e *encoder) unsendable(v Value) {
	if e.data {
		e.fail("%s%s cannot leave an isolated sandbox", withArticle(e.vm.ClassFor(v).FullName()), e.where)
	}
	e.fail("%s%s cannot be sent to another node", withArticle(e.vm.ClassFor(v).FullName()), e.where)
}

func (e *encoder) heapValue(v Value) {
	if e.data {
		switch v.heapKindOf() {
		case kindString, kindBigInt, kindResult, kindGoObject:
		case kindObject, kindDictionary, kindList:
			if !isDataClass(e.vm.ClassFor(v)) {
				e.unsendable(v)
			}
		default:
			e.unsendable(v)
		}
	}
	switch v.heapKindOf() {
	case kindString:
		if !e.again(v.ptr) {
			e.b = append(e.b, wireString)
			e.string((*StringObject)(v.ptr).Content)
		}
	case kindBigInt:
		if !e.again(v.ptr) {
			i := e.vm.registry.GetBigInt(v).Value
			e.b = append(e.b, wireBigInteger, byte(max(0, -i.Sign())))
			e.string(string(i.Bytes()))
		}
	case kindObject:
		obj := ObjectFromValue(v)
		if !e.again(unsafe.Pointer(obj)) {
			e.object(v, obj)
		}
	case kindDictionary:
		if !e.again(v.ptr) {
			d := (*DictionaryObject)(v.ptr)
			entries := d.Entries()
			e.collection(wireDictionary, e.vm.ClassFor(v), d.fields)
			e.uvarint(uint64(len(entries)))
			for _, entry := range entries {
				e.value(entry.Key)
				e.value(entry.Value)
			}
		}
	case kindList:
		if !e.again(v.ptr) {
			l := (*ListObject)(v.ptr)
			elements := l.Snapshot()
			e.collection(wireList, e.vm.ClassFor(v), l.fields)
			e.uvarint(uint64(len(elements)))
			for _, element := range elements {
				e.value(element)
			}
		}
	case kindResult:
		if !e.again(v.ptr) {
			r := (*ResultObject)(v.ptr)
			tag := wireFailure
			if r.resultType == ResultSuccess {
				tag = wireSuccess
			}
			e.b = append(e.b, tag)
			e.value(r.value)
		}
	case kindException:
		if !e.again(v.ptr) {
			e.exception((*ExceptionObject)(v.ptr))
		}
	case kindGoObject:
		t := e.vm.unwrapDateTime(v)
		if t == nil {
			e.unsendable(v)
		}
		b, err := t.MarshalBinary()
		if err != nil {
			e.unsendable(v)
		}
		e.b = append(e.b, wireTime)
		e.string(string(b))
	case kindClassValue:
		c := (*Class)(v.ptr)
		tag := wireClass
		if c.isMeta {
			tag, c = wireMetaclass, c.VTable.Class() // which is also that of the class side of c
			if c.isMeta {
				e.unsendable(v)
			}
		}
		e.b = append(e.b, tag)
		e.class(c)
	case kindCell:
		if !e.again(v.ptr) {
			e.b = append(e.b, wireCell)
			e.value(v.CellGet())
		}
	case kindBlock:
		if !e.withCode {
			e.fail("a Block%s cannot be sent in a message: use forkOn: or spawnOn: to run one on another node", e.where)
		}
		if !e.again(v.ptr) {
			e.block(v.blockPtr())
		}
	case kindChannel, kindProcess, kindRemoteChannel, kindRemoteProcess:
		if !e.again(v.ptr) {
			e.reference(v)
		}
	default:
		e.unsendable(v)
	}
}

// class writes a class, in full when it first turns up.
func (e *encoder) class(c *Class) {
	i := slices.Index(e.classes, c)
	if i >= 0 {
		e.uvarint(uint64(i))
		return
	}
	e.uvarint(uint64(len(e.classes)))
	e.classes = append(e.classes, c)
	if e.withCode && !c.Library {
		e.b = append(e.b, 1)
		e.uvarint(e.n.code.idOf(e, c))
		return
	}
	e.b = append(e.b, 0)
	e.string(c.FullName())
	names := c.AllInstVarNames()
	e.uvarint(uint64(len(names)))
	for _, name := range names {
		e.string(name)
	}
}

func (e *encoder) object(v Value, obj *Object) {
	c := e.vm.ClassFor(v)
	switch {
	case c == e.vm.ByteArrayClass:
		e.b = append(e.b, wireBytes)
		e.string(string(e.vm.bytesOf(v)))
		return
	case !c.IsSubclassOf(e.vm.ArrayClass):
		e.b = append(e.b, wireObject)
		e.class(c)
		e.fields(c, obj)
		return
	}
	elements := obj.AllSlots()
	e.b = append(e.b, wireArray)
	e.class(c)
	e.uvarint(uint64(len(elements)))
	for _, element := range elements {
		e.value(element)
	}
}

func (e *encoder) collection(tag byte, c *Class, fields *Object) {
	e.b = append(e.b, tag)
	e.class(c)
	e.fields(c, fields)
}

// fields writes the instance variables that c says it has.
func (e *encoder) fields(c *Class, obj *Object) {
	names, outer := c.AllInstVarNames(), e.where
	if c.NumSlots != len(names) {
		e.fail("%s cannot be sent to another node", withArticle(c.FullName()))
	}
	e.uvarint(uint64(len(names)))
	for i, name := range names {
		e.where = " (in " + name + " of " + withArticle(c.FullName()) + ")"
		e.value(obj.GetSlot(i))
	}
	e.where = outer
}

func (e *encoder) exception(ex *ExceptionObject) {
	e.b = append(e.b, wireException)
	e.class(ex.ExceptionClass)
	e.value(ex.MessageText)
	e.attempt(ex.Tag)
	e.attempt(ex.Receiver)
	e.attempt(ex.Message)
	if ex.Fields == nil {
		e.uvarint(0)
	} else {
		e.fields(ex.ExceptionClass, ex.Fields)
	}
	e.uvarint(uint64(len(ex.CapturedFrames)))
	for _, f := range ex.CapturedFrames {
		block, loc := byte(0), (*SourceLoc)(nil)
		if f.Block != nil {
			block, loc = 1, f.Block.SourceLocation(f.IP)
		} else if f.Method != nil {
			loc = f.Method.SourceLocation(f.IP)
		}
		if loc == nil {
			loc = &SourceLoc{}
		}
		e.b = append(e.b, block)
		e.string(f.ClassName)
		e.string(f.Selector)
		e.uvarint(uint64(loc.Line))
		e.uvarint(uint64(loc.Column))
	}
}

// ---------------------------------------------------------------------------
// Decoding
// ---------------------------------------------------------------------------

type decoder struct {
	n  *Node
	vm *VM
	b  []byte

	// space holds the classes that code from the other node brought along, if
	// the value is for such code, and is nil otherwise. What is for such code
	// may only be of the classes that a sandboxed process may use.
	space *codeSpace

	data    bool // it is from no node, but an isolated sandbox: see dataClasses
	seen    []Value
	classes []*Class
	depth   int

	dictionaries []pendingDictionary
}

// pendingDictionary has entries still to be added. That can take the hash of a
// key, which is not to be had before the key is complete.
type pendingDictionary struct {
	d       *DictionaryObject
	entries []Value
}

func newDecoder(n *Node, b []byte) *decoder { return &decoder{n: n, vm: n.vm, b: b} }

// run evaluates f, and answers the error that it failed with: bad input, or an
// exception from Maggie code.
func (d *decoder) run(f func()) (err error) {
	defer func() {
		switch r := recover().(type) {
		case nil:
		case *remoteFailure:
			err = r
		case SignaledException:
			err = failf("%s", d.vm.DescribePanic(r))
		default:
			err = failf("the other node sent something unreadable (%v)", r)
		}
	}()
	f()
	return nil
}

func (d *decoder) fail(format string, args ...any) { panic(failf(format, args...)) }

var errTruncated = errors.New("it is incomplete")

func (d *decoder) byte() byte {
	if len(d.b) == 0 {
		panic(errTruncated)
	}
	b := d.b[0]
	d.b = d.b[1:]
	return b
}

func (d *decoder) uvarint() uint64 {
	n, size := binary.Uvarint(d.b)
	if size <= 0 {
		panic(errTruncated)
	}
	d.b = d.b[size:]
	return n
}

// count reads how many things follow, each of which takes at least a byte.
func (d *decoder) count() int {
	n := d.uvarint()
	if n > uint64(len(d.b)) {
		panic(errTruncated)
	}
	return int(n)
}

func (d *decoder) string() string {
	n := d.count()
	s := string(d.b[:n])
	d.b = d.b[n:]
	return s
}

// valueIn reads a complete message for space, or for this program if that is nil.
func (d *decoder) valueIn(space *codeSpace) Value { return d.valuesIn(space, 1)[0] }

func (d *decoder) valuesIn(space *codeSpace, n int) []Value {
	if d.space = space; space != nil {
		d.receiveCode()
	}
	vs := make([]Value, n)
	for i := range vs {
		vs[i] = d.value()
	}
	if space != nil {
		d.receiveClassVariables()
	}
	d.fillDictionaries()
	return vs
}

func (d *decoder) fillDictionaries() {
	if len(d.dictionaries) == 0 {
		return
	}
	i := d.vm.currentInterpreter()
	rights := i.rights()
	if d.space != nil {
		rights = d.space.limits
	}
	i.withRights(rights, func() {
		// Those inside others come last, but may be keys of the others.
		for _, p := range slices.Backward(d.dictionaries) {
			for i := 0; i < len(p.entries); i += 2 {
				p.d.SetKey(d.vm, p.entries[i], p.entries[i+1])
			}
		}
	})
	d.dictionaries = nil
}

// number gives v the next number, as encoder.again does.
func (d *decoder) number(v Value) Value {
	d.seen = append(d.seen, v)
	return v
}

func (d *decoder) value() Value {
	if d.depth++; d.depth > maxWireDepth+1 {
		d.fail("the other node sent something nested too deep")
	}
	defer func() { d.depth-- }()
	tag := d.byte()
	if d.data && (tag > wireTime || tag == wireException) {
		d.fail("the sandbox answered more than data")
	}
	switch tag {
	case wireNil:
		return Nil
	case wireTrue:
		return True
	case wireFalse:
		return False
	case wireInteger:
		n, size := binary.Varint(d.b)
		if size <= 0 {
			panic(errTruncated)
		}
		d.b = d.b[size:]
		return FromSmallInt(n)
	case wireBigInteger:
		negative := d.byte() != 0
		i := new(big.Int).SetBytes([]byte(d.string()))
		if negative {
			i.Neg(i)
		}
		return d.number(d.vm.registry.NewBigIntValue(i))
	case wireFloat:
		if len(d.b) < 8 {
			panic(errTruncated)
		}
		f := math.Float64frombits(binary.LittleEndian.Uint64(d.b))
		d.b = d.b[8:]
		if math.IsNaN(f) {
			f = math.NaN() // other NaNs are how this VM writes its other values
		}
		return FromFloat64(f)
	case wireCharacter:
		return FromCharacter(rune(min(d.uvarint(), 0x10FFFF)))
	case wireSymbol:
		return d.vm.Symbols.SymbolValue(d.string())
	case wireString:
		return d.number(d.vm.registry.NewStringValue(d.string()))
	case wireSeen:
		i := d.uvarint()
		if i >= uint64(len(d.seen)) {
			panic(errTruncated)
		}
		return d.seen[i]
	case wireObject:
		return d.object()
	case wireArray:
		at := len(d.seen)
		d.number(Nil)
		c, n := d.classUnder(d.vm.ArrayClass), d.count()
		v := d.vm.newArrayOf(c, n)
		d.seen[at] = v
		for i := range n {
			ObjectFromValue(v).SetSlot(i, d.value())
		}
		return v
	case wireTime:
		t := new(time.Time)
		if err := t.UnmarshalBinary([]byte(d.string())); err != nil {
			panic(err)
		}
		return d.vm.wrapDateTime(t)
	case wireBytes:
		return d.number(d.vm.newByteArray([]byte(d.string())))
	case wireDictionary:
		at := len(d.seen)
		d.number(Nil)
		c := d.classUnder(d.vm.DictionaryClass)
		v := d.vm.newDictionary(c)
		d.seen[at] = v
		dict := (*DictionaryObject)(v.ptr)
		d.fields(c, dict.fields)
		p := len(d.dictionaries)
		d.dictionaries = append(d.dictionaries, pendingDictionary{d: dict})
		var entries []Value
		for range 2 * d.count() {
			entries = append(entries, d.value())
		}
		d.dictionaries[p].entries = entries
		return v
	case wireList:
		at := len(d.seen)
		d.number(Nil)
		c := d.classUnder(d.vm.OrderedCollectionClass)
		v := d.vm.newListValue(c, nil)
		d.seen[at] = v
		list := (*ListObject)(v.ptr)
		d.fields(c, list.fields)
		for range d.count() {
			list.Append(d.value())
		}
		return v
	case wireSuccess, wireFailure:
		kind := ResultSuccess
		if tag == wireFailure {
			kind = ResultFailure
		}
		r := createResult(kind, Nil)
		v := d.number(makeHeap(kindResult, unsafe.Pointer(r)))
		r.value = d.value()
		return v
	case wireException:
		return d.exception()
	case wireClass:
		return d.vm.classValue(d.class())
	case wireMetaclass:
		return d.vm.classValue(d.vm.MetaclassFor(d.class()))
	case wireCell:
		v := d.number(NewCell(Nil))
		v.CellSet(d.value())
		return v
	case wireBlock:
		return d.block()
	case wireChannel, wireProcess, wireNamed, wireYours:
		return d.number(d.reference(tag))
	default:
		d.fail("the other node sent a value of an unknown kind (%d)", tag)
		return Nil
	}
}

// class reads a class, and makes sure that values for this program are of its
// own classes, and values for the other node's code of those it may use.
func (d *decoder) class() *Class {
	i := d.uvarint()
	if i < uint64(len(d.classes)) {
		return d.classes[i]
	}
	if i != uint64(len(d.classes)) {
		panic(errTruncated)
	}
	if d.byte() == 1 {
		if d.space == nil {
			d.fail("the other node sent code where only data will do")
		}
		c := d.space.class(d.uvarint())
		d.classes = append(d.classes, c)
		return c
	}
	name := d.string()
	names := make([]string, d.count())
	for i := range names {
		names[i] = d.string()
	}
	c := d.vm.Classes.Lookup(name)
	switch {
	case d.data && !isDataClass(c):
		d.fail("the sandbox answered more than data")
	case d.space != nil && (c == nil || !c.Library || !sandboxGlobals[name]):
		d.fail("code from another node may not use %s here", name)
	case c == nil:
		d.fail("the class %s does not exist on the node that got it", name)
	case !slices.Equal(c.AllInstVarNames(), names):
		d.fail("%s has the instance variables (%s) on one node and (%s) on the other", name,
			strings.Join(names, " "), strings.Join(c.AllInstVarNames(), " "))
	}
	d.classes = append(d.classes, c)
	return c
}

func (d *decoder) classUnder(super *Class) *Class {
	c := d.class()
	if !c.IsSubclassOf(super) {
		d.fail("%s is not a kind of %s here", c.FullName(), super.Name)
	}
	return c
}

func (d *decoder) object() Value {
	at := len(d.seen)
	d.number(Nil)
	c := d.class()
	for _, builtin := range []*Class{d.vm.ArrayClass, d.vm.ByteArrayClass, d.vm.DictionaryClass, d.vm.OrderedCollectionClass, d.vm.ExceptionClass, d.vm.StringClass} {
		if c.IsSubclassOf(builtin) {
			d.fail("%s is a kind of %s here", c.FullName(), builtin.Name)
		}
	}
	obj := c.NewInstance()
	d.seen[at] = obj.ToValue()
	d.fields(c, obj)
	return d.seen[at]
}

func (d *decoder) fields(c *Class, obj *Object) {
	n := d.count()
	if n != c.NumSlots {
		d.fail("%s has another number of instance variables here", c.FullName())
	}
	for i := range n {
		obj.SetSlot(i, d.value())
	}
}

func (d *decoder) exception() Value {
	at := len(d.seen)
	d.number(Nil)
	var c *Class
	unknown := ""
	mark := len(d.classes)
	// An exception is news even if its class means nothing here.
	if err := d.run(func() { c = d.class() }); err != nil {
		unknown = err.Error()
		if len(d.classes) == mark {
			d.classes = append(d.classes, d.vm.RemoteErrorClass)
		}
		c = d.vm.RemoteErrorClass
	}
	if !c.IsSubclassOf(d.vm.ExceptionClass) {
		d.fail("%s is no kind of Exception here", c.FullName())
	}
	v, ex := d.vm.newException(c, Nil)
	d.seen[at] = v
	ex.MessageText = d.value()
	ex.Tag, ex.Receiver, ex.Message = d.value(), d.value(), d.value()
	if n := d.count(); unknown != "" {
		for range n {
			d.value()
		}
		ex.MessageText = d.vm.registry.NewStringValue(strings.TrimSpace(d.vm.getStringLike(ex.MessageText) + " (" + unknown + ")"))
	} else if n > 0 {
		if n != c.NumSlots || ex.Fields == nil {
			d.fail("%s has another number of instance variables here", c.FullName())
		}
		for i := range n {
			ex.Fields.SetSlot(i, d.value())
		}
	}
	for range d.count() {
		block := d.byte() != 0
		f := TraceFrame{ClassName: d.string(), Selector: d.string()}
		where := []SourceLoc{{Line: int(d.uvarint()), Column: int(d.uvarint())}}
		if where[0].Line == 0 {
			where = nil
		}
		if block {
			f.Block = &BlockMethod{SourceMap: where}
		} else {
			f.Method = &CompiledMethod{name: f.Selector, SourceMap: where}
		}
		ex.CapturedFrames = append(ex.CapturedFrames, f)
	}
	return v
}
