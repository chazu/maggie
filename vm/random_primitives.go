package vm

import (
	"math/rand/v2"
	"reflect"
	"sync"
)

// ---------------------------------------------------------------------------
// Random Primitives
// ---------------------------------------------------------------------------
// Random provides random number generation. Class methods use the global
// source (auto-seeded by the runtime). Instance methods use a per-instance
// *rand.Rand stored via GoObjectWrapper, backed by a lockedSource because an
// instance can be shared by concurrently forked processes.

// lockedSource serializes access to a rand.Source. rand.Rand keeps all of
// its state in its Source, so a Rand over a lockedSource is safe for
// concurrent use.
type lockedSource struct {
	mu  sync.Mutex
	src rand.Source
}

func (s *lockedSource) Uint64() uint64 {
	s.mu.Lock()
	n := s.src.Uint64()
	s.mu.Unlock()
	return n
}

// newLockedRand returns a concurrency-safe *rand.Rand over src.
func newLockedRand(src rand.Source) *rand.Rand {
	return rand.New(&lockedSource{src: src})
}

func (vm *VM) registerRandomPrimitives() {
	c := vm.RandomClass

	// Register *rand.Rand as a Go type so GoObjectClass dispatch works
	vm.RegisterGoType("Random", reflect.TypeOf((*rand.Rand)(nil)))

	// The class answers random numbers itself, from a source that all share.
	shared := newLockedRand(rand.NewPCG(rand.Uint64(), rand.Uint64()))
	next := func(_ *VM, rng *rand.Rand) Value { return FromFloat64(rng.Float64()) }
	nextInt := func(v *VM, rng *rand.Rand, n Value) Value {
		return FromSmallInt(rng.Int64N(v.positiveArg("nextInt:", 1, n)))
	}
	nextBetween := func(v *VM, rng *rand.Rand, low, high Value) Value {
		lo, hi := v.intArg("nextBetween:and:", 1, low), v.intArg("nextBetween:and:", 2, high)
		if lo > hi {
			return v.SignalPrimitiveError("nextBetween:and:", "the first argument must not be greater than the second")
		}
		return FromSmallInt(lo + rng.Int64N(hi-lo+1))
	}
	c.AddClassMethod0(vm.Selectors, "next", func(v *VM, _ Value) Value { return next(v, shared) })
	c.AddClassMethod1(vm.Selectors, "nextInt:", func(v *VM, _, n Value) Value { return nextInt(v, shared, n) })
	c.AddClassMethod2(vm.Selectors, "nextBetween:and:", func(v *VM, _, low, high Value) Value {
		return nextBetween(v, shared, low, high)
	})
	c.AddMethod0(vm.Selectors, "next", func(v *VM, recv Value) Value { return next(v, v.unwrapRandom(recv)) })
	c.AddMethod1(vm.Selectors, "nextInt:", func(v *VM, recv, n Value) Value { return nextInt(v, v.unwrapRandom(recv), n) })
	c.AddMethod2(vm.Selectors, "nextBetween:and:", func(v *VM, recv, low, high Value) Value {
		return nextBetween(v, v.unwrapRandom(recv), low, high)
	})

	c.AddClassMethod0(vm.Selectors, "new", func(v *VM, _ Value) Value {
		return v.wrapRandom(newLockedRand(rand.NewPCG(rand.Uint64(), rand.Uint64())))
	})
	// new: seed - always the same numbers for the same seed
	c.AddClassMethod1(vm.Selectors, "new:", func(v *VM, _ Value, seedVal Value) Value {
		seed := uint64(v.intArg("new:", 1, seedVal))
		return v.wrapRandom(newLockedRand(rand.NewPCG(seed, seed)))
	})
}

func (vm *VM) wrapRandom(rng *rand.Rand) Value {
	v, err := vm.RegisterGoObject(rng)
	if err != nil {
		return Nil
	}
	return v
}

// unwrapRandom retrieves a *rand.Rand from a GoObject value.
func (vm *VM) unwrapRandom(recv Value) *rand.Rand {
	if wrapper := vm.registry.GetGoObject(recv); wrapper != nil {
		if rng, ok := wrapper.Value.(*rand.Rand); ok {
			return rng
		}
	}
	vm.hollow("Random", recv)
	return nil
}
