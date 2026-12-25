package vm

import (
	"reflect"
	"regexp"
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

		re, err := regexp.Compile(pattern)
		if err != nil {
			return v.newFailureResult("Regex compile error: " + err.Error())
		}

		obj := &RegexObject{re: re, pattern: pattern}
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
		result := ro.re.ReplaceAllString(s, repl)
		return v.registry.NewStringValue(result)
	})

	// split: string — split string by pattern, returns Array of strings
	regexClass.AddMethod1(vm.Selectors, "split:", func(v *VM, recv Value, strVal Value) Value {
		ro := getRegex(v, recv)
		if ro == nil {
			return v.NewArrayWithElements(nil)
		}
		s := v.stringArg("split:", 1, strVal)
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
		re, err := regexp.Compile(v.stringArg("matchesRegex:", 1, pattern))
		if err != nil {
			return v.SignalPrimitiveError("matchesRegex:", err.Error())
		}
		return FromBool(re.MatchString(v.getStringLike(recv)))
	})

	c.AddMethod1(vm.Selectors, "splitRegex:", func(v *VM, recv Value, pattern Value) Value {
		re, err := regexp.Compile(v.stringArg("splitRegex:", 1, pattern))
		if err != nil {
			return v.SignalPrimitiveError("splitRegex:", err.Error())
		}
		parts := re.Split(v.getStringLike(recv), -1)
		values := make([]Value, len(parts))
		for i, part := range parts {
			values[i] = v.registry.NewStringValue(part)
		}
		return v.NewArrayWithElements(values)
	})
}
