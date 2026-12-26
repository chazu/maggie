package vm

import (
	"encoding/binary"
	"errors"
	"fmt"
	"math"
	"math/big"
	"slices"
	"time"
	"unicode/utf8"
	"unsafe"
)

// Data written as bytes: what an isolated sandbox answers. A value is a tag and
// what belongs to it. Whatever has an identity is numbered, in the order in which
// it turns up, and is only referred to when it turns up again: so structure may
// be shared and cyclic. The decoder trusts nothing that it reads.

const (
	dataNil byte = iota
	dataTrue
	dataFalse
	dataInteger    // signed varint
	dataBigInteger // whether it is negative, magnitude
	dataFloat
	dataCharacter
	dataSymbol
	dataString
	dataSeen       // number of a value that turned up before
	dataObject     // class, instance variables
	dataArray      // class, elements
	dataBytes      // a ByteArray
	dataDictionary // class, instance variables, keys and values
	dataList       // class, instance variables, elements
	dataSuccess
	dataFailure
	dataTime // a DateTime
)

const maxDataDepth = 10000

var errTruncated = errors.New("the data is incomplete")

func appendString(b []byte, s string) []byte {
	return append(binary.AppendUvarint(b, uint64(len(s))), s...)
}

// ---------------------------------------------------------------------------
// Encoding
// ---------------------------------------------------------------------------

// notData says why something could not be written.
type notData struct{ text string }

func (e notData) Error() string { return e.text }

// encodeData answers v as bytes, or an error if it is more than data.
func (vm *VM) encodeData(v Value) (data []byte, err error) {
	defer func() {
		if r := recover(); r != nil {
			failure, ok := r.(notData)
			if !ok {
				panic(r)
			}
			err = failure
		}
	}()
	e := &encoder{vm: vm, numbers: map[unsafe.Pointer]uint64{}}
	e.value(v)
	return e.b, nil
}

func (e *encoder) fail(format string, args ...any) { panic(notData{fmt.Sprintf(format, args...)}) }

type encoder struct {
	vm *VM
	b  []byte

	seen    []unsafe.Pointer
	numbers map[unsafe.Pointer]uint64
	classes []*Class
	depth   int
	where   string // which instance variable is being encoded
}

func (e *encoder) uvarint(n uint64) { e.b = binary.AppendUvarint(e.b, n) }
func (e *encoder) string(s string)  { e.b = appendString(e.b, s) }

// again reports whether p has turned up before, and numbers it if not.
func (e *encoder) again(p unsafe.Pointer) bool {
	if n, ok := e.numbers[p]; ok {
		e.b = append(e.b, dataSeen)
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
		if e.depth++; e.depth > maxDataDepth {
			e.fail("something nested more than %d deep cannot leave an isolated sandbox", maxDataDepth)
		}
		e.heapValue(v)
		e.depth--
	case v == Nil:
		e.b = append(e.b, dataNil)
	case v == True:
		e.b = append(e.b, dataTrue)
	case v == False:
		e.b = append(e.b, dataFalse)
	case v.IsSmallInt():
		e.b = binary.AppendVarint(append(e.b, dataInteger), v.SmallInt())
	case v.IsFloat():
		e.b = binary.LittleEndian.AppendUint64(append(e.b, dataFloat), math.Float64bits(v.Float64()))
	case IsCharacterValue(v):
		e.b = append(e.b, dataCharacter)
		e.uvarint(uint64(GetCharacterCodePoint(v)))
	case v.IsSymbol():
		e.b = append(e.b, dataSymbol)
		e.string(e.vm.Symbols.Name(v.SymbolID()))
	default:
		e.refuse(v)
	}
}

func (e *encoder) refuse(v Value) {
	e.fail("%s%s cannot leave an isolated sandbox", withArticle(e.vm.ClassFor(v).FullName()), e.where)
}

func (e *encoder) heapValue(v Value) {
	switch v.heapKindOf() {
	case kindString:
		if !e.again(v.ptr) {
			e.b = append(e.b, dataString)
			e.string((*StringObject)(v.ptr).Content)
		}
	case kindBigInt:
		if !e.again(v.ptr) {
			i := e.vm.registry.GetBigInt(v).Value
			e.b = append(e.b, dataBigInteger, byte(max(0, -i.Sign())))
			e.string(string(i.Bytes()))
		}
	case kindObject:
		e.needData(v)
		obj := ObjectFromValue(v)
		if !e.again(unsafe.Pointer(obj)) {
			e.object(v, obj)
		}
	case kindDictionary:
		e.needData(v)
		if !e.again(v.ptr) {
			d := (*DictionaryObject)(v.ptr)
			entries := d.Entries()
			e.collection(dataDictionary, e.vm.ClassFor(v), d.fields)
			e.uvarint(uint64(len(entries)))
			for _, entry := range entries {
				e.value(entry.Key)
				e.value(entry.Value)
			}
		}
	case kindList:
		e.needData(v)
		if !e.again(v.ptr) {
			l := (*ListObject)(v.ptr)
			elements := l.Snapshot()
			e.collection(dataList, e.vm.ClassFor(v), l.fields)
			e.uvarint(uint64(len(elements)))
			for _, element := range elements {
				e.value(element)
			}
		}
	case kindResult:
		if !e.again(v.ptr) {
			r := (*ResultObject)(v.ptr)
			tag := dataFailure
			if r.resultType == ResultSuccess {
				tag = dataSuccess
			}
			e.b = append(e.b, tag)
			e.value(r.value)
		}
	case kindGoObject:
		t := e.vm.unwrapDateTime(v)
		if t == nil {
			e.refuse(v)
		}
		b, err := t.MarshalBinary()
		if err != nil {
			e.refuse(v)
		}
		e.b = append(e.b, dataTime)
		e.string(string(b))
	default:
		e.refuse(v)
	}
}

func (e *encoder) needData(v Value) {
	if !isDataClass(e.vm.ClassFor(v)) {
		e.refuse(v)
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
	e.string(c.FullName())
}

func (e *encoder) object(v Value, obj *Object) {
	c := e.vm.ClassFor(v)
	switch {
	case c == e.vm.ByteArrayClass:
		e.b = append(e.b, dataBytes)
		e.string(string(e.vm.bytesOf(v)))
		return
	case !c.IsSubclassOf(e.vm.ArrayClass):
		e.b = append(e.b, dataObject)
		e.class(c)
		e.fields(c, obj)
		return
	}
	elements := obj.AllSlots()
	e.b = append(e.b, dataArray)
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
		e.fail("%s cannot leave an isolated sandbox", withArticle(c.FullName()))
	}
	e.uvarint(uint64(len(names)))
	for i, name := range names {
		e.where = " (in " + name + " of " + withArticle(c.FullName()) + ")"
		e.value(obj.GetSlot(i))
	}
	e.where = outer
}

// ---------------------------------------------------------------------------
// Decoding
// ---------------------------------------------------------------------------

type decoder struct {
	vm *VM
	b  []byte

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

// decodeData answers the value that encodeData wrote.
func (vm *VM) decodeData(data []byte) (v Value, err error) {
	defer func() {
		if r := recover(); r != nil {
			err = fmt.Errorf("unreadable data: %v", r)
		}
	}()
	d := &decoder{vm: vm, b: data}
	v = d.value()
	if len(d.b) > 0 {
		return Nil, errors.New("unreadable data: more than one value")
	}
	d.fillDictionaries()
	return v, nil
}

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

func (d *decoder) fillDictionaries() {
	// Those inside others come last, but may be keys of the others.
	for _, p := range slices.Backward(d.dictionaries) {
		for i := 0; i < len(p.entries); i += 2 {
			p.d.SetKey(d.vm, p.entries[i], p.entries[i+1])
		}
	}
}

// number gives v the next number, as encoder.again does.
func (d *decoder) number(v Value) Value {
	d.seen = append(d.seen, v)
	return v
}

func (d *decoder) value() Value {
	if d.depth++; d.depth > maxDataDepth+1 {
		panic(errors.New("the data is nested too deep"))
	}
	defer func() { d.depth-- }()
	tag := d.byte()
	switch tag {
	case dataNil:
		return Nil
	case dataTrue:
		return True
	case dataFalse:
		return False
	case dataInteger:
		n, size := binary.Varint(d.b)
		if size <= 0 {
			panic(errTruncated)
		}
		d.b = d.b[size:]
		return d.vm.registry.NewIntegerValue(n)
	case dataBigInteger:
		negative := d.byte() != 0
		i := new(big.Int).SetBytes([]byte(d.string()))
		if negative {
			i.Neg(i)
		}
		return d.number(d.vm.registry.NewBigIntValue(i))
	case dataFloat:
		if len(d.b) < 8 {
			panic(errTruncated)
		}
		f := math.Float64frombits(binary.LittleEndian.Uint64(d.b))
		d.b = d.b[8:]
		if math.IsNaN(f) {
			f = math.NaN() // other NaNs are how this VM writes its other values
		}
		return FromFloat64(f)
	case dataCharacter:
		r := rune(min(d.uvarint(), 0x10FFFF))
		if !utf8.ValidRune(r) {
			r = utf8.RuneError
		}
		return FromCharacter(r)
	case dataSymbol:
		return d.vm.Symbols.SymbolValue(d.string())
	case dataString:
		return d.number(d.vm.registry.NewStringValue(d.string()))
	case dataSeen:
		i := d.uvarint()
		if i >= uint64(len(d.seen)) {
			panic(errTruncated)
		}
		return d.seen[i]
	case dataObject:
		return d.object()
	case dataArray:
		at := len(d.seen)
		d.number(Nil)
		c, n := d.classUnder(d.vm.ArrayClass), d.count()
		v := d.vm.newArrayOf(c, n)
		d.seen[at] = v
		for i := range n {
			ObjectFromValue(v).SetSlot(i, d.value())
		}
		return v
	case dataTime:
		t := new(time.Time)
		if err := t.UnmarshalBinary([]byte(d.string())); err != nil {
			panic(err)
		}
		return d.vm.wrapDateTime(t)
	case dataBytes:
		return d.number(d.vm.newByteArray([]byte(d.string())))
	case dataDictionary:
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
	case dataList:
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
	case dataSuccess, dataFailure:
		kind := ResultSuccess
		if tag == dataFailure {
			kind = ResultFailure
		}
		r := createResult(kind, Nil)
		v := d.number(makeHeap(kindResult, unsafe.Pointer(r)))
		r.value = d.value()
		return v
	default:
		panic(fmt.Errorf("the data has a value of an unknown kind (%d)", tag))
	}
}

// class reads a class, and makes sure that it is one for data.
func (d *decoder) class() *Class {
	i := d.uvarint()
	if i < uint64(len(d.classes)) {
		return d.classes[i]
	}
	if i != uint64(len(d.classes)) {
		panic(errTruncated)
	}
	name := d.string()
	c := d.vm.Classes.Lookup(name)
	if !isDataClass(c) {
		panic(fmt.Errorf("%q is no class for data", name))
	}
	d.classes = append(d.classes, c)
	return c
}

func (d *decoder) classUnder(super *Class) *Class {
	c := d.class()
	if !c.IsSubclassOf(super) {
		panic(fmt.Errorf("%s is no kind of %s", c.FullName(), super.Name))
	}
	return c
}

func (d *decoder) object() Value {
	at := len(d.seen)
	d.number(Nil)
	c := d.class()
	for _, builtin := range []*Class{d.vm.ArrayClass, d.vm.ByteArrayClass, d.vm.DictionaryClass, d.vm.OrderedCollectionClass, d.vm.ExceptionClass, d.vm.StringClass} {
		if c.IsSubclassOf(builtin) {
			panic(fmt.Errorf("%s is a kind of %s", c.FullName(), builtin.Name))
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
		panic(fmt.Errorf("%s has another number of instance variables", c.FullName()))
	}
	for i := range n {
		obj.SetSlot(i, d.value())
	}
}

// dataClasses are those whose instances can be written. They consist of nothing
// but other values.
var dataClasses = nameSet(`Array Association Bag ByteArray Dictionary Fraction IdentityDictionary Interval
	OrderedCollection Point Set`)

func isDataClass(c *Class) bool { return c != nil && c.Library && dataClasses[c.FullName()] }
