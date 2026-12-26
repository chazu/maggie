package vm

import (
	"sync"
	"unsafe"
)

// ---------------------------------------------------------------------------
// OrderedCollection storage
// ---------------------------------------------------------------------------

// ListObject is the growable sequence behind OrderedCollection. Adding and
// removing are amortized O(1) at both ends.
//
// Every access takes the lock, because processes may share a collection.
// Iteration uses Snapshot, so the lock is never held while Maggie code runs.
type ListObject struct {
	heapHeader

	mu   sync.RWMutex
	buf  []Value // buf[head:] are the elements; the slots before head are free
	head int

	subclassPart
}

func newList(elements []Value) *ListObject {
	return &ListObject{buf: elements}
}

// newListValue answers a collection of class c, which is OrderedCollection or
// a subclass. It keeps elements rather than copying them.
func (vm *VM) newListValue(c *Class, elements []Value) Value {
	l := newList(elements)
	l.setClass(c, vm.OrderedCollectionClass)
	l.grew(nil)
	return makeHeap(kindList, unsafe.Pointer(l))
}

func isListValue(v Value) bool {
	return v.ptr != nil && v.hi == kindList
}

// Size returns the number of elements.
func (l *ListObject) Size() int {
	l.mu.RLock()
	defer l.mu.RUnlock()
	return len(l.buf) - l.head
}

// Snapshot returns a copy of the elements.
func (l *ListObject) Snapshot() []Value {
	l.mu.RLock()
	defer l.mu.RUnlock()
	return append([]Value(nil), l.buf[l.head:]...)
}

// At returns the element at 0-based index i, or the size and false if there
// is none.
func (l *ListObject) At(i int) (v Value, size int, ok bool) {
	l.mu.RLock()
	defer l.mu.RUnlock()
	size = len(l.buf) - l.head
	if i < 0 || i >= size {
		return Nil, size, false
	}
	return l.buf[l.head+i], size, true
}

// AtPut replaces the element at 0-based index i.
func (l *ListObject) AtPut(i int, v Value) (size int, ok bool) {
	l.mu.Lock()
	defer l.mu.Unlock()
	size = len(l.buf) - l.head
	if i < 0 || i >= size {
		return size, false
	}
	l.buf[l.head+i] = v
	return size, true
}

// Append adds elements at the end.
func (l *ListObject) Append(vs ...Value) {
	l.mu.Lock()
	defer l.mu.Unlock()
	if len(l.buf)+len(vs) > cap(l.buf) && l.head > len(l.buf)/2 {
		// A queue: reuse the space its removed elements left at the front.
		n := copy(l.buf, l.buf[l.head:])
		clear(l.buf[n:])
		l.buf, l.head = l.buf[:n], 0
	}
	old := l.buf
	l.buf = append(l.buf, vs...)
	l.grew(old)
}

// Insert adds an element so that it gets 0-based index i.
func (l *ListObject) Insert(i int, v Value) (size int, ok bool) {
	l.mu.Lock()
	defer l.mu.Unlock()
	size = len(l.buf) - l.head
	if i < 0 || i > size {
		return size, false
	}
	old := l.buf
	if i <= size/2 {
		if l.head == 0 {
			room := size + 8
			grown := make([]Value, room+size)
			copy(grown[room:], l.buf)
			l.buf, l.head = grown, room
		}
		copy(l.buf[l.head-1:], l.buf[l.head:l.head+i])
		l.head--
	} else {
		l.buf = append(l.buf, Nil)
		copy(l.buf[l.head+i+1:], l.buf[l.head+i:])
	}
	l.buf[l.head+i] = v
	l.grew(old)
	return size, true
}

// Remove removes the element at 0-based index i and answers it.
func (l *ListObject) Remove(i int) (v Value, size int, ok bool) {
	l.mu.Lock()
	defer l.mu.Unlock()
	size = len(l.buf) - l.head
	if i < 0 || i >= size {
		return Nil, size, false
	}
	v = l.buf[l.head+i]
	if i < size/2 {
		copy(l.buf[l.head+1:], l.buf[l.head:l.head+i])
		l.buf[l.head] = Value{} // let it be collected
		l.head++
	} else {
		copy(l.buf[l.head+i:], l.buf[l.head+i+1:])
		l.buf[len(l.buf)-1] = Value{}
		l.buf = l.buf[:len(l.buf)-1]
	}
	return v, size, true
}

// Replace makes vs the whole contents.
func (l *ListObject) Replace(vs []Value) {
	l.mu.Lock()
	defer l.mu.Unlock()
	old := l.buf
	l.buf, l.head = vs, 0
	l.grew(old)
}

// grew reports the storage if it is not the old one any more.
func (l *ListObject) grew(old []Value) {
	if cap(l.buf) > 0 && (cap(old) == 0 || unsafe.SliceData(l.buf) != unsafe.SliceData(old)) {
		allocated(unsafe.Pointer(unsafe.SliceData(l.buf)), cap(l.buf)*int(unsafe.Sizeof(Value{})))
	}
}
