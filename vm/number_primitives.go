package vm

import (
	"iter"
	"maps"
	"slices"

	"math"
	"math/big"
	"strconv"
	"strings"
)

// ---------------------------------------------------------------------------
// Number primitives
// ---------------------------------------------------------------------------
//
// SmallInteger, BigInteger and Float share one implementation of each binary
// operator. Integer operands are exact at any size, and a Float operand makes
// the operation a Float one. Any other operand that is a kind of number
// (Fraction, Point, a user's own) takes over by adaptToNumber:andSend:.

// numberOp implements one arithmetic operator.
type numberOp struct {
	selector string
	divides  bool                              // signals ZeroDivide for a zero argument
	small    func(a, b int64) (int64, bool)    // exact answer, or false to use ints
	ints     func(vm *VM, a, b *big.Int) Value //
	floats   func(vm *VM, a, b float64) Value  //
}

var numberOps = []numberOp{
	{
		selector: "+",
		small:    func(a, b int64) (int64, bool) { return a + b, true },
		ints:     func(vm *VM, a, b *big.Int) Value { return vm.registry.NewBigIntValue(new(big.Int).Add(a, b)) },
		floats:   func(_ *VM, a, b float64) Value { return FromFloat64(a + b) },
	},
	{
		selector: "-",
		small:    func(a, b int64) (int64, bool) { return a - b, true },
		ints:     func(vm *VM, a, b *big.Int) Value { return vm.registry.NewBigIntValue(new(big.Int).Sub(a, b)) },
		floats:   func(_ *VM, a, b float64) Value { return FromFloat64(a - b) },
	},
	{
		selector: "*",
		small: func(a, b int64) (int64, bool) {
			p := a * b
			return p, b == 0 || p/b == a
		},
		ints: func(vm *VM, a, b *big.Int) Value {
			if a.BitLen()+b.BitLen() > maxIntegerBits {
				return vm.SignalPrimitiveError("*", "the result would be too large")
			}
			return vm.registry.NewBigIntValue(new(big.Int).Mul(a, b))
		},
		floats: func(_ *VM, a, b float64) Value { return FromFloat64(a * b) },
	},
	{
		selector: "/",
		divides:  true,
		small:    func(a, b int64) (int64, bool) { return a / b, a%b == 0 },
		ints:     (*VM).newFraction,
		floats:   func(_ *VM, a, b float64) Value { return FromFloat64(a / b) },
	},
	{
		selector: "//",
		divides:  true,
		small:    func(a, b int64) (int64, bool) { return floorDiv(a, b), true },
		ints: func(vm *VM, a, b *big.Int) Value {
			q, _ := floorDivBig(a, b)
			return vm.registry.NewBigIntValue(q)
		},
		floats: func(vm *VM, a, b float64) Value { return vm.integerFromFloat("//", math.Floor(a/b)) },
	},
	{
		selector: `\\`,
		divides:  true,
		small:    func(a, b int64) (int64, bool) { return FloorMod(a, b), true },
		ints: func(vm *VM, a, b *big.Int) Value {
			_, m := floorDivBig(a, b)
			return vm.registry.NewBigIntValue(m)
		},
		floats: func(_ *VM, a, b float64) Value {
			m := math.Mod(a, b)
			if m != 0 && (m < 0) != (b < 0) {
				m += b
			}
			return FromFloat64(m)
		},
	},
	{
		selector: "quo:",
		divides:  true,
		small:    func(a, b int64) (int64, bool) { return a / b, true },
		ints:     func(vm *VM, a, b *big.Int) Value { return vm.registry.NewBigIntValue(new(big.Int).Quo(a, b)) },
		floats:   func(vm *VM, a, b float64) Value { return vm.integerFromFloat("quo:", math.Trunc(a/b)) },
	},
	{
		selector: "rem:",
		divides:  true,
		small:    func(a, b int64) (int64, bool) { return a % b, true },
		ints:     func(vm *VM, a, b *big.Int) Value { return vm.registry.NewBigIntValue(new(big.Int).Rem(a, b)) },
		floats:   func(_ *VM, a, b float64) Value { return FromFloat64(math.Mod(a, b)) },
	},
}

// numberComparison implements one comparison: does the sign of receiver minus
// argument satisfy it? NaN satisfies none.
type numberComparison struct {
	selector string
	holds    func(sign int) bool
}

var numberComparisons = []numberComparison{
	{"<", func(s int) bool { return s < 0 }},
	{">", func(s int) bool { return s > 0 }},
	{"<=", func(s int) bool { return s <= 0 }},
	{">=", func(s int) bool { return s >= 0 }},
}

// bigOf answers an Integer's value, or nil for anything else.
func bigOf(v Value) *big.Int {
	switch {
	case v.IsSmallInt():
		return big.NewInt(v.SmallInt())
	case IsBigIntValue(v):
		return (*BigIntObject)(v.ptr).Value
	}
	return nil
}

// floatOf answers the value of an Integer or Float as a float64.
func floatOf(v Value) (float64, bool) {
	switch {
	case v.IsFloat():
		return v.Float64(), true
	case v.IsSmallInt():
		return float64(v.SmallInt()), true
	case IsBigIntValue(v):
		f, _ := new(big.Float).SetInt((*BigIntObject)(v.ptr).Value).Float64()
		return f, true
	}
	return 0, false
}

// arithmetic applies op to a receiver known to be an Integer or Float.
func (vm *VM) arithmetic(op *numberOp, a, b Value) Value {
	if a.IsSmallInt() && b.IsSmallInt() {
		x, y := a.SmallInt(), b.SmallInt()
		if op.divides && y == 0 {
			return vm.SignalZeroDivide()
		}
		if n, ok := op.small(x, y); ok {
			return vm.registry.NewIntegerValue(n)
		}
	}
	if x, y := bigOf(a), bigOf(b); x != nil && y != nil {
		if op.divides && y.Sign() == 0 {
			return vm.SignalZeroDivide()
		}
		return op.ints(vm, x, y)
	}
	x, _ := floatOf(a)
	if y, ok := floatOf(b); ok {
		if op.divides && y == 0 {
			return vm.SignalZeroDivide()
		}
		return op.floats(vm, x, y)
	}
	return vm.adaptArgument(op.selector, a, b)
}

// adaptArgument hands an operator whose argument the VM does not know to that
// argument, or signals if it is no kind of number.
func (vm *VM) adaptArgument(selector string, a, b Value) Value {
	if vm.ClassFor(b).LookupMethod(vm.Selectors, "adaptToNumber:andSend:") != nil {
		return vm.Send(b, "adaptToNumber:andSend:", []Value{a, vm.Symbols.SymbolValue(selector)})
	}
	return vm.SignalTypeError(selector, 1, "a number", b)
}

// compareNumbers orders two Integers or Floats exactly. ok is false if either
// is something else; ordered is false if either is NaN.
func compareNumbers(a, b Value) (sign int, ordered, ok bool) {
	if a.IsSmallInt() && b.IsSmallInt() {
		x, y := a.SmallInt(), b.SmallInt()
		switch {
		case x < y:
			return -1, true, true
		case x > y:
			return 1, true, true
		}
		return 0, true, true
	}
	x, y := bigOf(a), bigOf(b)
	if x != nil && y != nil {
		return x.Cmp(y), true, true
	}
	f, okA := floatOf(a)
	g, okB := floatOf(b)
	if !okA || !okB {
		return 0, false, false
	}
	if math.IsNaN(f) || math.IsNaN(g) {
		return 0, false, true
	}
	// A BigInteger may not fit a float64, so compare those without rounding.
	exact := func(n *big.Int, f float64) *big.Float {
		if n != nil {
			return new(big.Float).SetInt(n)
		}
		return big.NewFloat(f)
	}
	return exact(x, f).Cmp(exact(y, g)), true, true
}

// FloorMod returns a - b*floor(a/b): the sign follows the divisor, so that
// (a // b) * b + (a \\ b) = a.
func FloorMod(a, b int64) int64 {
	m := a % b
	if m != 0 && (m < 0) != (b < 0) {
		m += b
	}
	return m
}

func floorDiv(a, b int64) int64 {
	q := a / b
	if a%b != 0 && (a < 0) != (b < 0) {
		q--
	}
	return q
}

func floorDivBig(a, b *big.Int) (q, m *big.Int) {
	q, m = new(big.Int).QuoRem(a, b, new(big.Int))
	if m.Sign() != 0 && (m.Sign() < 0) != (b.Sign() < 0) {
		q.Sub(q, big.NewInt(1))
		m.Add(m, b)
	}
	return q, m
}

// newFraction answers n/d in lowest terms: an Integer if d divides n, else a
// Fraction with a positive denominator. d must not be zero.
func (vm *VM) newFraction(n, d *big.Int) Value {
	r := new(big.Rat).SetFrac(n, d)
	if r.IsInt() {
		return vm.registry.NewBigIntValue(r.Num())
	}
	return NewObjectWithSlots(vm.FractionClass.VTable, []Value{
		vm.registry.NewBigIntValue(r.Num()),
		vm.registry.NewBigIntValue(r.Denom()),
	}).ToValue()
}

// maxIntegerBits bounds the size of an Integer that one *, bitShift: or
// raisedTo: may create, so that `1 bitShift: 1000000000000` is an error and not an
// out-of-memory crash.
const maxIntegerBits = 1 << 26

func (vm *VM) registerNumberPrimitives() {
	numbers := []*Class{vm.SmallIntegerClass, vm.BigIntegerClass, vm.FloatClass}
	for i := range numberOps {
		op := &numberOps[i]
		for _, c := range numbers {
			c.AddMethod1(vm.Selectors, op.selector, func(v *VM, recv, arg Value) Value {
				return v.arithmetic(op, recv, arg)
			})
		}
	}
	for _, cmp := range numberComparisons {
		for _, c := range numbers {
			c.AddMethod1(vm.Selectors, cmp.selector, func(v *VM, recv, arg Value) Value {
				sign, ordered, ok := compareNumbers(recv, arg)
				if !ok {
					return v.adaptArgument(cmp.selector, recv, arg)
				}
				return FromBool(ordered && cmp.holds(sign))
			})
		}
	}
	for _, c := range numbers {
		c.AddMethod1(vm.Selectors, "=", func(v *VM, recv, arg Value) Value {
			return v.numberEquals(recv, arg)
		})
		c.AddMethod0(vm.Selectors, "hash", func(v *VM, recv Value) Value {
			return FromSmallInt(int64(hashValue(recv)))
		})
	}
	vm.registerIntegerPrimitives(vm.IntegerClass)
	vm.registerFloatPrimitives(vm.FloatClass)
	vm.FractionClass.AddMethod0(vm.Selectors, "asFloat", func(_ *VM, recv Value) Value {
		obj := ObjectFromValue(recv)
		f, _ := new(big.Rat).SetFrac(bigOf(obj.GetSlot(0)), bigOf(obj.GetSlot(1))).Float64()
		return FromFloat64(f)
	})
	vm.registerFloatFunctions(vm.NumberClass)
	vm.registerNumberLoops(vm.NumberClass)
}

// numberEquals compares two numbers by value; a number never equals anything
// else.
func (vm *VM) numberEquals(a, b Value) Value {
	sign, ordered, ok := compareNumbers(a, b)
	if ok {
		return FromBool(ordered && sign == 0)
	}
	if b.IsObject() && vm.ClassFor(b).IsSubclassOf(vm.NumberClass) {
		return vm.Send(b, "=", []Value{a})
	}
	return False
}

func (vm *VM) registerIntegerPrimitives(c *Class) {
	bitwise := func(selector string, apply func(a, b *big.Int) *big.Int) {
		c.AddMethod1(vm.Selectors, selector, func(v *VM, recv, arg Value) Value {
			b := bigOf(arg)
			if b == nil {
				return v.SignalTypeError(selector, 1, "Integer", arg)
			}
			return v.registry.NewBigIntValue(apply(bigOf(recv), b))
		})
	}
	bitwise("bitAnd:", func(a, b *big.Int) *big.Int { return new(big.Int).And(a, b) })
	bitwise("bitOr:", func(a, b *big.Int) *big.Int { return new(big.Int).Or(a, b) })
	bitwise("bitXor:", func(a, b *big.Int) *big.Int { return new(big.Int).Xor(a, b) })
	bitwise("gcd:", func(a, b *big.Int) *big.Int {
		return new(big.Int).GCD(nil, nil, new(big.Int).Abs(a), new(big.Int).Abs(b))
	})

	c.AddMethod1(vm.Selectors, "bitShift:", func(v *VM, recv, arg Value) Value {
		if !arg.IsSmallInt() {
			return v.SignalTypeError("bitShift:", 1, "SmallInteger", arg)
		}
		n, shift := bigOf(recv), arg.SmallInt()
		if shift < 0 {
			return v.registry.NewBigIntValue(new(big.Int).Rsh(n, uint(min(-shift, maxIntegerBits))))
		}
		if shift > maxIntegerBits {
			return v.SignalPrimitiveError("bitShift:", "the result would be too large")
		}
		return v.registry.NewBigIntValue(new(big.Int).Lsh(n, uint(shift)))
	})

	// primRaisedTo: takes a non-negative Integer exponent.
	c.AddMethod1(vm.Selectors, "primRaisedTo:", func(v *VM, recv, arg Value) Value {
		n, e := bigOf(recv), bigOf(arg)
		if n.IsInt64() && (n.Int64() == 0 || n.Int64() == 1 || n.Int64() == -1) {
			e = big.NewInt(int64(min(e.Sign(), 1) * (2 - int(e.Bit(0))))) // only parity matters
		} else if !e.IsInt64() || e.Int64() > maxIntegerBits/int64(n.BitLen()) {
			return v.SignalPrimitiveError("raisedTo:", "the result would be too large")
		}
		return v.registry.NewBigIntValue(new(big.Int).Exp(n, e, nil))
	})

	c.AddMethod0(vm.Selectors, "sqrtFloor", func(v *VM, recv Value) Value {
		n := bigOf(recv)
		if n.Sign() < 0 {
			return v.SignalPrimitiveError("sqrtFloor", "the receiver is negative")
		}
		return v.registry.NewBigIntValue(new(big.Int).Sqrt(n))
	})

	c.AddMethod0(vm.Selectors, "isPrime", func(v *VM, recv Value) Value {
		return FromBool(bigOf(recv).ProbablyPrime(20)) // certain below 2^64
	})

	c.AddMethod0(vm.Selectors, "bitCount", func(v *VM, recv Value) Value {
		count := 0
		for _, w := range bigOf(recv).Bits() {
			for ; w != 0; w &= w - 1 {
				count++
			}
		}
		return FromSmallInt(int64(count))
	})

	c.AddMethod0(vm.Selectors, "highBit", func(v *VM, recv Value) Value {
		return FromSmallInt(int64(bigOf(recv).BitLen()))
	})

	c.AddMethod0(vm.Selectors, "asFloat", func(_ *VM, recv Value) Value {
		f, _ := floatOf(recv)
		return FromFloat64(f)
	})

	c.AddMethod0(vm.Selectors, "printString", func(v *VM, recv Value) Value {
		if recv.IsSmallInt() {
			return v.registry.NewStringValue(strconv.FormatInt(recv.SmallInt(), 10))
		}
		return v.registry.NewStringValue(bigOf(recv).String())
	})

	c.AddMethod1(vm.Selectors, "printString:", func(v *VM, recv, base Value) Value {
		if !base.IsSmallInt() || base.SmallInt() < 2 || base.SmallInt() > 36 {
			return v.SignalPrimitiveError("printString:", "the base must be from 2 to 36")
		}
		return v.registry.NewStringValue(strings.ToUpper(bigOf(recv).Text(int(base.SmallInt()))))
	})

	c.AddMethod1(vm.Selectors, "timesRepeat:", func(v *VM, recv, block Value) Value {
		if !recv.IsSmallInt() {
			return v.SignalPrimitiveError("timesRepeat:", "the receiver is too large")
		}
		for n := recv.SmallInt(); n > 0; n-- {
			v.valueOf(block, nil)
			if v.currentInterpreter().unwinding {
				return Nil
			}
		}
		return recv
	})
}

func (vm *VM) registerFloatPrimitives(c *Class) {
	rounding := func(selector string, round func(float64) float64) {
		c.AddMethod0(vm.Selectors, selector, func(v *VM, recv Value) Value {
			return v.integerFromFloat(selector, round(recv.Float64()))
		})
	}
	rounding("truncated", math.Trunc)
	rounding("rounded", math.Round)
	rounding("floor", math.Floor)
	rounding("ceiling", math.Ceil)

	c.AddMethod0(vm.Selectors, "asFraction", func(v *VM, recv Value) Value {
		r := new(big.Rat).SetFloat64(recv.Float64())
		if r == nil {
			return v.SignalPrimitiveError("asFraction", "NaN and infinity have no exact value")
		}
		return v.newFraction(r.Num(), r.Denom())
	})

	c.AddMethod0(vm.Selectors, "isNaN", func(_ *VM, recv Value) Value {
		return FromBool(math.IsNaN(recv.Float64()))
	})
	c.AddMethod0(vm.Selectors, "isInfinite", func(_ *VM, recv Value) Value {
		return FromBool(math.IsInf(recv.Float64(), 0))
	})

	c.AddMethod0(vm.Selectors, "printString", func(v *VM, recv Value) Value {
		return v.registry.NewStringValue(FormatFloat(recv.Float64()))
	})

	// printString: places - fixed-point notation
	c.AddMethod1(vm.Selectors, "printShowingDecimalPlaces:", func(v *VM, recv, places Value) Value {
		if !places.IsSmallInt() || places.SmallInt() < 0 || places.SmallInt() > 1000 {
			return v.SignalPrimitiveError("printShowingDecimalPlaces:", "the argument must be from 0 to 1000")
		}
		return v.registry.NewStringValue(strconv.FormatFloat(recv.Float64(), 'f', int(places.SmallInt()), 64))
	})

	for name, f := range sortedMap(map[string]float64{
		"pi": math.Pi, "e": math.E, "infinity": math.Inf(1), "nan": math.NaN(),
	}) {
		c.AddClassMethod0(vm.Selectors, name, func(_ *VM, _ Value) Value { return FromFloat64(f) })
	}
}

// FormatFloat writes f as Smalltalk source: always with a decimal point, in
// the fewest digits that read back as f, and with an exponent only when the
// plain form would be long.
func FormatFloat(f float64) string {
	switch {
	case math.IsNaN(f):
		return "nan"
	case math.IsInf(f, 1):
		return "infinity"
	case math.IsInf(f, -1):
		return "-infinity"
	}
	if abs := math.Abs(f); abs == 0 || abs >= 1e-4 && abs < 1e16 {
		s := strconv.FormatFloat(f, 'f', -1, 64)
		if !strings.Contains(s, ".") {
			s += ".0"
		}
		return s
	}
	mantissa, exponent, _ := strings.Cut(strconv.FormatFloat(f, 'e', -1, 64), "e")
	if !strings.Contains(mantissa, ".") {
		mantissa += ".0"
	}
	n, _ := strconv.Atoi(exponent)
	return mantissa + "e" + strconv.Itoa(n)
}

// registerFloatFunctions defines the functions that always answer a Float, for
// every kind of Number.
func (vm *VM) registerFloatFunctions(c *Class) {
	toFloat := func(v *VM, selector string, arg Value) (float64, bool) {
		if f, ok := floatOf(arg); ok {
			return f, true
		}
		if arg.IsObject() && v.ClassFor(arg).IsSubclassOf(v.NumberClass) {
			if f, ok := floatOf(v.Send(arg, "asFloat", nil)); ok {
				return f, true
			}
		}
		v.SignalTypeError(selector, 1, "a number", arg)
		return 0, false
	}
	for name, fn := range sortedMap(map[string]func(float64) float64{
		"sqrt": math.Sqrt, "sin": math.Sin, "cos": math.Cos, "tan": math.Tan,
		"arcSin": math.Asin, "arcCos": math.Acos, "arcTan": math.Atan,
		"ln": math.Log, "log": math.Log10, "exp": math.Exp,
	}) {
		c.AddMethod0(vm.Selectors, name, func(v *VM, recv Value) Value {
			f, ok := toFloat(v, name, recv)
			if !ok {
				return Nil
			}
			return FromFloat64(fn(f))
		})
	}
	for name, fn := range sortedMap(map[string]func(a, b float64) float64{
		"arcTan2:": math.Atan2,
		"primPow:": math.Pow,
		"log:": func(a, b float64) float64 {
			switch b { // exact where Go is: log(1000)/log(10) is not 3
			case 10:
				return math.Log10(a)
			case 2:
				return math.Log2(a)
			}
			return math.Log(a) / math.Log(b)
		},
	}) {
		c.AddMethod1(vm.Selectors, name, func(v *VM, recv, arg Value) Value {
			a, okA := toFloat(v, name, recv)
			b, okB := toFloat(v, name, arg)
			if !okA || !okB {
				return Nil
			}
			return FromFloat64(fn(a, b))
		})
	}
}

// registerNumberLoops defines to:do: and to:by:do:, which work for any kinds
// of Number but have a fast path for SmallIntegers.
func (vm *VM) registerNumberLoops(c *Class) {
	loop := func(v *VM, start, stop, step, block Value) Value {
		interp := v.currentInterpreter()
		if start.IsSmallInt() && stop.IsSmallInt() && step.IsSmallInt() && step.SmallInt() != 0 {
			last, by := stop.SmallInt(), step.SmallInt()
			for n := start.SmallInt(); by > 0 && n <= last || by < 0 && n >= last; n += by {
				interp.valueWith(block, v.registry.NewIntegerValue(n))
				if interp.unwinding {
					return Nil
				}
			}
			return start
		}
		zero := FromSmallInt(0)
		if interp.primitiveEQ(step, zero) == True {
			return v.SignalPrimitiveError("to:by:do:", "the step must not be zero")
		}
		past := interp.primitiveGT
		if interp.primitiveLT(step, zero) == True {
			past = interp.primitiveLT
		}
		for n := int64(0); ; n++ {
			// start + (n * step), not repeated addition, which would
			// accumulate rounding errors.
			each := interp.primitivePlus(start, interp.primitiveTimes(FromSmallInt(n), step))
			if interp.unwinding || past(each, stop) == True || interp.unwinding {
				return start
			}
			interp.valueWith(block, each)
			if interp.unwinding {
				return Nil
			}
		}
	}
	c.AddMethod2(vm.Selectors, "to:do:", func(v *VM, recv, stop, block Value) Value {
		return loop(v, recv, stop, FromSmallInt(1), block)
	})
	c.AddMethod3(vm.Selectors, "to:by:do:", func(v *VM, recv, stop, step, block Value) Value {
		return loop(v, recv, stop, step, block)
	})
}

// sortedMap ranges over m in the order of its keys, so that selectors are
// interned in the same order in every VM and images can be reproduced.
func sortedMap[V any](m map[string]V) iter.Seq2[string, V] {
	return func(yield func(string, V) bool) {
		for _, k := range slices.Sorted(maps.Keys(m)) {
			if !yield(k, m[k]) {
				return
			}
		}
	}
}
