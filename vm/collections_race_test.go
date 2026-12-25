package vm

import (
	"sync"
	"testing"
)

// These tests exist to fail under `go test -race` if DictionaryObject or
// ListObject ever lose their internal locking. Shared collections in
// globals are reachable from concurrent server requests (RunIsolated) and
// forked processes; a bare concurrent map write is an uncatchable Go
// runtime fatal (review finding VM-1).

func TestDictionaryObject_ConcurrentAccess(t *testing.T) {
	vm := NewVM()
	dictVal := vm.registry.NewDictionaryValue()
	dict := vm.registry.GetDictionaryObject(dictVal)

	const goroutines = 8
	const ops = 500

	var wg sync.WaitGroup
	for g := 0; g < goroutines; g++ {
		wg.Add(1)
		go func(g int) {
			defer wg.Done()
			for i := 0; i < ops; i++ {
				key := FromSmallInt(int64(g*ops + i))
				dict.SetKey(vm, key, FromSmallInt(int64(i)))
				dict.GetKey(vm, key)
				if i%3 == 0 {
					dict.DeleteKey(vm, key)
				}
				if i%7 == 0 {
					for range dict.Entries() {
					}
					dict.Size()
				}
			}
		}(g)
	}
	wg.Wait()
}

func TestListObject_ConcurrentAccess(t *testing.T) {
	al := &ListObject{}

	const goroutines = 8
	const ops = 500

	var wg sync.WaitGroup
	for g := 0; g < goroutines; g++ {
		wg.Add(1)
		go func(g int) {
			defer wg.Done()
			for i := 0; i < ops; i++ {
				al.Append(FromSmallInt(int64(i)))
				al.At(i % 16)
				al.AtPut(i%16, FromSmallInt(int64(g)))
				if i%5 == 0 {
					al.Remove(0)
				}
				if i%9 == 0 {
					for range al.Snapshot() {
					}
					al.Size()
				}
			}
		}(g)
	}
	wg.Wait()

	if al.Size() == 0 {
		t.Error("expected surviving elements after concurrent churn")
	}
}
