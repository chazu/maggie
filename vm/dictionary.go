package vm

import (
	"math"
	"math/big"
	"sync"
	"unsafe"
)

// ---------------------------------------------------------------------------
// Dictionary storage
// ---------------------------------------------------------------------------

// DictionaryObject is a hash table that keeps its entries in insertion order.
//
// Its lock is held only for table operations and never while Maggie code runs:
// a key's hash is computed before locking, a user-defined = is evaluated
// against candidates copied out of the table, and iteration works on a
// snapshot. Any process may therefore use a shared dictionary at any time.
type DictionaryObject struct {
	heapHeader

	mu      sync.RWMutex
	entries []dictSlot // in insertion order; removed ones stay until a rebuild
	index   []int32    // open-addressed by hash: 0 is empty, n+1 means entries[n]
	size    int        // number of entries not removed
	version uint64     // changes whenever a key is added or removed

	// byIdentity compares keys with == instead of =.
	byIdentity bool

	subclassPart
}

// subclassPart lets the built-in kinds with their own Go representation be
// subclassed from Maggie: it holds the class, if not the built-in one, and the
// instance variables that class adds.
type subclassPart struct {
	class  *Class
	fields *Object
}

// setClass makes the object an instance of c, a subclass of builtin.
func (p *subclassPart) setClass(c, builtin *Class) {
	if c == nil || c == builtin {
		return
	}
	p.class = c
	if c.NumSlots > 0 {
		p.fields = NewObject(c.VTable, c.NumSlots)
	}
}

type dictSlot struct {
	hash       uint64
	key, value Value
	removed    bool
}

// DictEntry is one key-value pair in an iteration snapshot.
type DictEntry struct {
	Key   Value
	Value Value
}

// NewDictionaryObject creates an empty dictionary object.
func NewDictionaryObject() *DictionaryObject {
	return &DictionaryObject{}
}

// IsDictionaryValue returns true if the value is a heap dictionary object.
func IsDictionaryValue(v Value) bool {
	return v.ptr != nil && v.hi == kindDictionary
}

// Size returns the number of entries.
func (d *DictionaryObject) Size() int {
	d.mu.RLock()
	defer d.mu.RUnlock()
	return d.size
}

// Entries returns a snapshot of all entries in insertion order.
func (d *DictionaryObject) Entries() []DictEntry {
	d.mu.RLock()
	defer d.mu.RUnlock()
	out := make([]DictEntry, 0, d.size)
	for i := range d.entries {
		if e := &d.entries[i]; !e.removed {
			out = append(out, DictEntry{e.key, e.value})
		}
	}
	return out
}

// copyFrom makes d, which must be new, hold the entries of another dictionary.
func (d *DictionaryObject) copyFrom(other *DictionaryObject) {
	other.mu.RLock()
	defer other.mu.RUnlock()
	d.entries = append([]dictSlot(nil), other.entries...)
	d.index = append([]int32(nil), other.index...)
	d.size = other.size
	d.reportStorage()
}

// Clear removes every entry.
func (d *DictionaryObject) Clear() {
	d.mu.Lock()
	defer d.mu.Unlock()
	d.entries, d.index, d.size = nil, nil, 0
	d.version++
}

// probe calls visit with the position of each entry whose hash is h, until it
// answers false. The caller holds the lock.
func (d *DictionaryObject) probe(h uint64, visit func(n int) bool) {
	if len(d.index) == 0 {
		return
	}
	mask := uint64(len(d.index) - 1)
	for i := mixHash(h) & mask; d.index[i] != 0; i = (i + 1) & mask {
		n := int(d.index[i] - 1)
		if e := &d.entries[n]; e.hash == h && !e.removed && !visit(n) {
			return
		}
	}
}

// add appends an entry known not to be present. The caller holds the lock.
func (d *DictionaryObject) add(h uint64, key, value Value) {
	if (len(d.entries)+1)*4 > len(d.index)*3 {
		d.rebuild()
	}
	d.entries = append(d.entries, dictSlot{hash: h, key: key, value: value})
	d.link(h, len(d.entries)-1)
	d.size++
	d.version++
}

func (d *DictionaryObject) link(h uint64, n int) {
	mask := uint64(len(d.index) - 1)
	i := mixHash(h) & mask
	for d.index[i] != 0 {
		i = (i + 1) & mask
	}
	d.index[i] = int32(n + 1)
}

// rebuild drops removed entries and sizes the index for growth.
func (d *DictionaryObject) rebuild() {
	live := make([]dictSlot, 0, d.size*3/2+4)
	for _, e := range d.entries {
		if !e.removed {
			live = append(live, e)
		}
	}
	d.entries = live
	size := 8
	for size < (len(live)+1)*2 {
		size *= 2
	}
	d.index = make([]int32, size)
	for n := range live {
		d.link(live[n].hash, n)
	}
	d.reportStorage()
}

func (d *DictionaryObject) reportStorage() {
	if cap(d.entries) > 0 {
		allocated(unsafe.Pointer(unsafe.SliceData(d.entries)), cap(d.entries)*int(unsafe.Sizeof(dictSlot{}))+4*len(d.index))
	}
}

// removeAt removes entry n and answers its value. The caller holds the lock.
func (d *DictionaryObject) removeAt(n int) Value {
	v := d.entries[n].value
	d.entries[n] = dictSlot{hash: d.entries[n].hash, removed: true}
	d.size--
	d.version++
	if d.size == 0 {
		d.entries, d.index = d.entries[:0], nil
	}
	return v
}

// ---------------------------------------------------------------------------
// Finding keys
// ---------------------------------------------------------------------------

// find locates key and calls found with its position and the dictionary
// locked, or with -1 if it is absent. write says which lock found needs.
func (d *DictionaryObject) find(vm *VM, key Value, write bool, found func(h uint64, n int)) {
	custom := !d.byIdentity && vm.customKey(key)
	var h uint64
	switch {
	case d.byIdentity:
		h = identityHashValue(key)
	case custom:
		answer := vm.Send(key, "hash", nil)
		if !answer.IsSmallInt() {
			vm.SignalTypeError("hash", 0, "a SmallInteger", answer)
		}
		h = uint64(answer.SmallInt())
	default:
		h = hashValue(key)
	}
	lock, unlock := d.mu.RLock, d.mu.RUnlock
	if write {
		lock, unlock = d.mu.Lock, d.mu.Unlock
	}
	var rejected []Value // candidates that key is known not to equal
	version, checked := uint64(0), false
	for {
		lock()
		position := -1
		var ask []Value // candidates to compare by sending =
		if checked && version != d.version {
			rejected = nil // the table changed meanwhile: start again
		}
		version, checked = d.version, true
		d.probe(h, func(n int) bool {
			k := d.entries[n].key
			switch {
			case k == key, !d.byIdentity && builtinEqual(k, key):
				position = n
				return false
			case !d.byIdentity && (custom || k.isHeap()) && !contains(rejected, k):
				ask = append(ask, k)
			}
			return true
		})
		if position >= 0 || len(ask) == 0 {
			found(h, position)
			unlock()
			return
		}
		unlock()
		for _, k := range ask {
			if (custom || vm.customKey(k)) && vm.Send(key, "=", []Value{k}) == True {
				key = k // now identical to the stored key; look again
				break
			}
			rejected = append(rejected, k)
		}
	}
}

func contains(vs []Value, v Value) bool {
	for _, x := range vs {
		if x == v {
			return true
		}
	}
	return false
}

// GetKey returns the value stored under a key equal to key.
func (d *DictionaryObject) GetKey(vm *VM, key Value) (value Value, ok bool) {
	value = Nil
	d.find(vm, key, false, func(_ uint64, n int) {
		if n >= 0 {
			value, ok = d.entries[n].value, true
		}
	})
	return value, ok
}

// SetKey stores value under key, replacing the value of an equal key.
func (d *DictionaryObject) SetKey(vm *VM, key, value Value) {
	d.find(vm, key, true, func(h uint64, n int) {
		if n >= 0 {
			d.entries[n].value = value
		} else {
			d.add(h, key, value)
		}
	})
}

// DeleteKey removes the entry whose key equals key.
func (d *DictionaryObject) DeleteKey(vm *VM, key Value) (value Value, ok bool) {
	value = Nil
	d.find(vm, key, true, func(_ uint64, n int) {
		if n >= 0 {
			value, ok = d.removeAt(n), true
		}
	})
	return value, ok
}

// equal answers a = b.
func (vm *VM) equal(a, b Value) bool {
	if a == b {
		return builtinEqual(a, b)
	}
	if vm.customKey(a) || vm.customKey(b) {
		return vm.Send(a, "=", []Value{b}) == True
	}
	return builtinEqual(a, b)
}

// customKey reports whether key's class defines its own = or hash, rather
// than using Object's or those of the kinds that builtinEqual knows.
func (vm *VM) customKey(key Value) bool {
	if !key.isHeap() || IsStringValue(key) || IsBigIntValue(key) {
		return false
	}
	vt := vm.interpreter.vtableForVM(key, vm)
	if vt == nil {
		return false
	}
	base, hash, equals := vm.ObjectClass.VTable, vm.interpreter.selectorHash, vm.interpreter.selectorEQ
	return vt.Lookup(hash) != base.Lookup(hash) || vt.Lookup(equals) != base.Lookup(equals)
}

// builtinEqual is = for immediate values, numbers and strings, and identity
// for everything else.
func builtinEqual(a, b Value) bool {
	if a == b {
		return !a.IsFloat() || !math.IsNaN(a.Float64())
	}
	if IsStringValue(a) {
		return IsStringValue(b) && (*StringObject)(a.ptr).Content == (*StringObject)(b.ptr).Content
	}
	sign, ordered, ok := compareNumbers(a, b)
	return ok && ordered && sign == 0
}

// HashValue is hashValue, exported for tests.
func HashValue(v Value) uint64 { return hashValue(v) }

// hashValue is what hash answers for the built-in kinds: a SmallInteger, equal
// for values that are builtinEqual. Strings hash by content, numbers by value
// whatever their class, anything else by identity.
func hashValue(v Value) uint64 {
	return fullHash(v) & uint64(MaxSmallInt)
}

func fullHash(v Value) uint64 {
	switch {
	case v.IsSmallInt():
		return mixHash(uint64(v.SmallInt()))
	case IsStringValue(v):
		return fnv1a([]byte((*StringObject)(v.ptr).Content))
	case IsBigIntValue(v):
		return hashBigInt((*BigIntObject)(v.ptr).Value)
	case v.IsFloat():
		f := v.Float64()
		if f != math.Trunc(f) || math.IsInf(f, 0) { // also true of NaN
			return mixHash(math.Float64bits(f))
		}
		n, _ := big.NewFloat(f).Int(nil)
		return hashBigInt(n)
	}
	return mixHash(v.hi ^ uint64(uintptr(v.ptr)))
}

func hashBigInt(n *big.Int) uint64 {
	if n.IsInt64() {
		return mixHash(uint64(n.Int64()))
	}
	h := fnv1a(n.Bytes())
	if n.Sign() < 0 {
		h = ^h
	}
	return h
}

func identityHashValue(v Value) uint64 {
	return mixHash(v.hi^uint64(uintptr(v.ptr))) & uint64(MaxSmallInt)
}

func fnv1a(data []byte) uint64 {
	h := uint64(14695981039346656037)
	for _, b := range data {
		h = (h ^ uint64(b)) * 1099511628211
	}
	return mixHash(h)
}

// mixHash spreads every bit of h over the low bits, which pick the table slot
// (the finalizer of MurmurHash3).
func mixHash(h uint64) uint64 {
	h = (h ^ h>>33) * 0xff51afd7ed558ccd
	h = (h ^ h>>33) * 0xc4ceb9fe1a85ec53
	return h ^ h>>33
}

// newDictionary answers an empty dictionary of class c, which is Dictionary
// or a subclass.
func (vm *VM) newDictionary(c *Class) Value {
	d := NewDictionaryObject()
	d.byIdentity = c != nil && c.IsSubclassOf(vm.IdentityDictionaryClass)
	d.setClass(c, vm.DictionaryClass)
	return makeHeap(kindDictionary, unsafe.Pointer(d))
}
