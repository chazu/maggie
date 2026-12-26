package vm

import (
	"reflect"
	"regexp"
	"regexp/syntax"
	"strings"
	"sync"
	"unsafe"
)

// ---------------------------------------------------------------------------
// Regex Primitives — wraps Go regexp.Regexp for pattern matching
// ---------------------------------------------------------------------------

// RegexObject wraps a compiled Go *regexp.Regexp for use in Maggie.
type RegexObject struct {
	re      *regexp.Regexp
	pattern string
}

// ---------------------------------------------------------------------------
// Registration
// ---------------------------------------------------------------------------

func (vm *VM) registerRegexPrimitives() {
	reType := reflect.TypeOf((*RegexObject)(nil))
	regexClass := vm.RegisterGoType("Regex", reType)

	vm.registerRegexClassMethods(regexClass)
	vm.registerRegexInstanceMethods(regexClass)
	vm.registerStringRegexMethods()
}

// ---------------------------------------------------------------------------
// Regex class methods
// ---------------------------------------------------------------------------

// isTextValue reports whether v is a String or Symbol — the argument kinds the
// regex primitives accept. Anything else is a programmer error and signals a
// TypeError rather than being silently matched as the empty string.
func isTextValue(v Value) bool {
	return IsStringValue(v) || v.IsSymbol()
}

func (vm *VM) registerRegexClassMethods(regexClass *Class) {
	// Regex compile: pattern — compile a regex pattern, returns Success(Regex) or Failure
	regexClass.AddClassMethod1(vm.Selectors, "compile:", func(v *VM, recv Value, patternVal Value) Value {
		if !isTextValue(patternVal) {
			return v.SignalTypeError("compile:", 1, "a String", patternVal)
		}
		pattern := v.stringArg("compile:", 1, patternVal)

		size := v.reserveRegex(pattern)
		re, err := regexp.Compile(pattern)
		if err != nil {
			return v.newFailureResult("Regex compile error: " + err.Error())
		}

		obj := &RegexObject{re: re, pattern: pattern}
		allocated(unsafe.Pointer(obj), size)
		val, regErr := v.RegisterGoObject(obj)
		if regErr != nil {
			return v.newFailureResult("Cannot register Regex: " + regErr.Error())
		}
		return v.newSuccessResult(val)
	})
}

// ---------------------------------------------------------------------------
// Regex instance methods
// ---------------------------------------------------------------------------

func (vm *VM) registerRegexInstanceMethods(regexClass *Class) {
	// Helper to extract RegexObject from receiver
	getRegex := func(v *VM, recv Value) *RegexObject {
		goVal, ok := v.GetGoObject(recv)
		if !ok {
			return nil
		}
		ro, ok := goVal.(*RegexObject)
		if !ok {
			return nil
		}
		return ro
	}

	// matches: string — test if string matches the pattern
	regexClass.AddMethod1(vm.Selectors, "matches:", func(v *VM, recv Value, strVal Value) Value {
		ro := getRegex(v, recv)
		if ro == nil {
			return False
		}
		s := v.stringArg("matches:", 1, strVal)
		if ro.re.MatchString(s) {
			return True
		}
		return False
	})

	// findIn: string — find first match, returns string or nil
	regexClass.AddMethod1(vm.Selectors, "findIn:", func(v *VM, recv Value, strVal Value) Value {
		ro := getRegex(v, recv)
		if ro == nil {
			return Nil
		}
		s := v.stringArg("findIn:", 1, strVal)
		match := ro.re.FindString(s)
		if match == "" && !ro.re.MatchString(s) {
			return Nil
		}
		return v.registry.NewStringValue(match)
	})

	// findAllIn: string — find all matches, returns Array of strings
	regexClass.AddMethod1(vm.Selectors, "findAllIn:", func(v *VM, recv Value, strVal Value) Value {
		ro := getRegex(v, recv)
		if ro == nil {
			return v.NewArrayWithElements(nil)
		}
		s := v.stringArg("findAllIn:", 1, strVal)
		v.reserveMatches(ro.re, s, pieceOfMatch)
		matches := ro.re.FindAllString(s, -1)
		if matches == nil {
			return v.NewArrayWithElements(nil)
		}
		values := make([]Value, len(matches))
		for i, m := range matches {
			values[i] = v.registry.NewStringValue(m)
		}
		return v.NewArrayWithElements(values)
	})

	// replaceIn:with: string replacement — replace all matches
	regexClass.AddMethod2(vm.Selectors, "replaceIn:with:", func(v *VM, recv Value, strVal Value, replVal Value) Value {
		ro := getRegex(v, recv)
		if ro == nil {
			return strVal
		}
		s := v.stringArg("replaceIn:with:", 1, strVal)
		repl := v.stringArg("replaceIn:with:", 2, replVal)
		each := strings.Count(repl, "$")
		v.reserveMatches(ro.re, s, func(match string) int { return len(repl) + each*len(match) })
		return v.registry.NewStringValue(ro.re.ReplaceAllString(s, repl))
	})

	// split: string — split string by pattern, returns Array of strings
	regexClass.AddMethod1(vm.Selectors, "split:", func(v *VM, recv Value, strVal Value) Value {
		ro := getRegex(v, recv)
		if ro == nil {
			return v.NewArrayWithElements(nil)
		}
		s := v.stringArg("split:", 1, strVal)
		v.reserveMatches(ro.re, s, pieceOfMatch)
		parts := ro.re.Split(s, -1)
		values := make([]Value, len(parts))
		for i, p := range parts {
			values[i] = v.registry.NewStringValue(p)
		}
		return v.NewArrayWithElements(values)
	})

	// pattern — return the original pattern string
	regexClass.AddMethod0(vm.Selectors, "pattern", func(v *VM, recv Value) Value {
		ro := getRegex(v, recv)
		if ro == nil {
			return Nil
		}
		return v.registry.NewStringValue(ro.pattern)
	})

	// printString — human-readable representation
	regexClass.AddMethod0(vm.Selectors, "printString", func(v *VM, recv Value) Value {
		ro := getRegex(v, recv)
		if ro == nil {
			return v.registry.NewStringValue("a Regex")
		}
		return v.registry.NewStringValue("Regex(/" + ro.pattern + "/)")
	})
}

// ---------------------------------------------------------------------------
// String convenience methods for regex
// ---------------------------------------------------------------------------

// The String conveniences take their pattern as source text, so a malformed
// pattern is a programmer error: it signals instead of answering false (which
// was indistinguishable from "no match"). Untrusted patterns belong in
// `Regex compile:`, which answers a Result.
func (vm *VM) registerStringRegexMethods() {
	c := vm.StringClass

	// matchesRegex: pattern — test if string matches a regex pattern string
	c.AddMethod1(vm.Selectors, "matchesRegex:", func(v *VM, recv Value, pattern Value) Value {
		re, err := v.regex(v.stringArg("matchesRegex:", 1, pattern))
		if err != nil {
			return v.SignalPrimitiveError("matchesRegex:", err.Error())
		}
		return FromBool(re.MatchString(v.getStringLike(recv)))
	})

	c.AddMethod1(vm.Selectors, "splitRegex:", func(v *VM, recv Value, pattern Value) Value {
		re, err := v.regex(v.stringArg("splitRegex:", 1, pattern))
		if err != nil {
			return v.SignalPrimitiveError("splitRegex:", err.Error())
		}
		text := v.getStringLike(recv)
		v.reserveMatches(re, text, pieceOfMatch)
		parts := re.Split(text, -1)
		values := make([]Value, len(parts))
		for i, part := range parts {
			values[i] = v.registry.NewStringValue(part)
		}
		return v.NewArrayWithElements(values)
	})
}

// maxKeptRegexes and maxKeptPattern limit what regex keeps.
const maxKeptRegexes, maxKeptPattern = 200, 200

// regexCache has the patterns that Strings were matched with, compiled.
type regexCache struct {
	mu   sync.Mutex
	kept map[string]*regexp.Regexp
}

// regex compiles a pattern, or answers what it became the last time.
func (vm *VM) regex(pattern string) (*regexp.Regexp, error) {
	c := &vm.regexes
	c.mu.Lock()
	re := c.kept[pattern]
	c.mu.Unlock()
	if re != nil {
		return re, nil
	}
	vm.reserveRegex(pattern)
	re, err := regexp.Compile(pattern)
	// a{1000} takes much more memory than it looks.
	if err == nil && len(pattern) <= maxKeptPattern && !strings.Contains(pattern, "{") {
		c.mu.Lock()
		if c.kept == nil || len(c.kept) >= maxKeptRegexes {
			c.kept = map[string]*regexp.Regexp{}
		}
		c.kept[pattern] = re
		c.mu.Unlock()
	}
	return re, err
}

// reserveRegex makes sure that a sandbox has room for a pattern when it is compiled,
// and answers how much that takes. Without a sandbox it answers 0.
func (vm *VM) reserveRegex(pattern string) int {
	if vm.currentBudget() == nil {
		return 0
	}
	vm.reserve(200 * int64(len(pattern)))
	parsed, err := syntax.Parse(pattern, syntax.Perl)
	if err != nil {
		return 0
	}
	program, err := syntax.Compile(parsed.Simplify())
	if err != nil {
		return 0
	}
	size := 0
	for i := range program.Inst {
		size += int(unsafe.Sizeof(program.Inst[i])) + 4*len(program.Inst[i].Rune)
	}
	vm.reserve(int64(size))
	return size
}

// reserveMatches makes sure that a sandbox has room for what is made of the matches
// of re in s. Function cost says how much each takes.
func (vm *VM) reserveMatches(re *regexp.Regexp, s string, cost func(match string) int) {
	if vm.currentBudget() == nil {
		return
	}
	used := tally{vm: vm}
	re.ReplaceAllStringFunc(s, func(match string) string {
		used.add(cost(match))
		return ""
	})
	vm.reserve(used.bytes)
}

// pieceOfMatch is for a String and its place in an Array and in Go's list.
func pieceOfMatch(string) int {
	return int(unsafe.Sizeof(StringObject{})+unsafe.Sizeof(Value{})) + 40
}
