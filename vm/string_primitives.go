package vm

import (
	"fmt"
	"math/big"
	"strconv"
	"strings"
	"sync/atomic"
	"unicode"
	"unicode/utf8"
)

// ---------------------------------------------------------------------------
// Strings
// ---------------------------------------------------------------------------

// StringObject is a String: an immutable sequence of characters, held as
// UTF-8. Maggie indexes it by character, not by byte.
type StringObject struct {
	heapHeader

	Content string

	length atomic.Int64           // number of characters plus one; 0 until known
	runes  atomic.Pointer[[]rune] // decoded on the first at: that needs it
}

// Len returns the number of characters. A byte that is not valid UTF-8 counts
// as one.
func (s *StringObject) Len() int {
	if n := s.length.Load(); n > 0 {
		return int(n - 1)
	}
	n := utf8.RuneCountInString(s.Content)
	s.length.Store(int64(n + 1))
	return n
}

// At returns the character at 0-based index i, which must be in range.
func (s *StringObject) At(i int) rune {
	if s.Len() == len(s.Content) && s.Content[i] < utf8.RuneSelf {
		return rune(s.Content[i])
	}
	runes := s.runes.Load()
	if runes == nil {
		decoded := []rune(s.Content)
		runes = &decoded
		s.runes.Store(runes)
	}
	return (*runes)[i]
}

// Slice returns the characters from start up to end, 0-based.
func (s *StringObject) Slice(start, end int) string {
	from := s.offset(start)
	return s.Content[from : from+(&StringObject{Content: s.Content[from:]}).offset(end-start)]
}

// offset returns the byte offset of character i.
func (s *StringObject) offset(i int) int {
	if len(s.Content) == int(s.length.Load()-1) {
		return i
	}
	at := 0
	for ; i > 0; i-- {
		_, size := utf8.DecodeRuneInString(s.Content[at:])
		at += size
	}
	return at
}

// IsStringValue reports whether v is a String. A Symbol is not one: it has a
// different representation, though Maggie treats it as a kind of String.
func IsStringValue(v Value) bool {
	return v.ptr != nil && v.hi == kindString
}

// getStringLike answers the characters of a String, Symbol or Character, and
// "" for anything else.
func (vm *VM) getStringLike(v Value) string {
	switch {
	case IsStringValue(v):
		return (*StringObject)(v.ptr).Content
	case IsCharacterValue(v):
		return string(GetCharacterCodePoint(v))
	case v.IsSymbol():
		return vm.Symbols.Name(v.SymbolID())
	}
	return ""
}

// stringReceiver answers a String or Symbol receiver.
func (vm *VM) stringReceiver(v Value) *StringObject {
	if IsStringValue(v) {
		return (*StringObject)(v.ptr)
	}
	return &StringObject{Content: vm.getStringLike(v)}
}

// stringArg answers an argument that must be a String or Symbol.
func (vm *VM) stringArg(selector string, position int, v Value) (string, bool) {
	if IsStringValue(v) || v.IsSymbol() {
		return vm.getStringLike(v), true
	}
	vm.SignalTypeError(selector, position, "a String", v)
	return "", false
}

func (vm *VM) registerStringPrimitives() {
	c := vm.StringClass
	s := vm.Selectors
	str := func(v *VM, content string) Value { return v.registry.NewStringValue(content) }

	c.AddMethod0(s, "size", func(v *VM, recv Value) Value {
		return FromSmallInt(int64(v.stringReceiver(recv).Len()))
	})
	c.AddMethod1(s, "at:", func(v *VM, recv, index Value) Value {
		i, ok := v.index("at:", index)
		if !ok {
			return Nil
		}
		s := v.stringReceiver(recv)
		if n := s.Len(); i < 0 || i >= n {
			return v.SignalSubscriptOutOfBounds("at:", int64(i)+1, n)
		}
		return FromCharacter(s.At(i))
	})
	c.AddMethod2(s, "copyFrom:to:", func(v *VM, recv, first, last Value) Value {
		start, ok1 := v.index("copyFrom:to:", first)
		end, ok2 := v.index("copyFrom:to:", last)
		if !ok1 || !ok2 {
			return Nil
		}
		s := v.stringReceiver(recv)
		n := s.Len()
		end++
		if end <= start {
			return str(v, "")
		}
		if start < 0 {
			return v.SignalSubscriptOutOfBounds("copyFrom:to:", int64(start)+1, n)
		}
		if end > n {
			return v.SignalSubscriptOutOfBounds("copyFrom:to:", int64(end), n)
		}
		return str(v, s.Slice(start, end))
	})

	c.AddMethod1(s, ",", func(v *VM, recv, arg Value) Value {
		if other, ok := v.stringArg(",", 1, arg); ok {
			return str(v, v.getStringLike(recv)+other)
		}
		return Nil
	})

	c.AddMethod1(s, "=", func(_ *VM, recv, arg Value) Value {
		return FromBool(builtinEqual(recv, arg))
	})
	c.AddMethod0(s, "hash", func(_ *VM, recv Value) Value {
		return FromSmallInt(int64(hashValue(recv)))
	})
	c.AddMethod1(s, "<", func(v *VM, recv, arg Value) Value {
		if other, ok := v.stringArg("<", 1, arg); ok {
			return FromBool(v.getStringLike(recv) < other)
		}
		return Nil
	})

	c.AddMethod1(s, "indexOf:", func(v *VM, recv, char Value) Value {
		if !IsCharacterValue(char) {
			return FromSmallInt(0)
		}
		content := v.getStringLike(recv)
		return FromSmallInt(characterIndex(content, strings.IndexRune(content, GetCharacterCodePoint(char))))
	})
	c.AddMethod1(s, "indexOfSubstring:", func(v *VM, recv, arg Value) Value {
		sub, ok := v.stringArg("indexOfSubstring:", 1, arg)
		if !ok || sub == "" {
			return FromSmallInt(0)
		}
		content := v.getStringLike(recv)
		return FromSmallInt(characterIndex(content, strings.Index(content, sub)))
	})
	test := func(selector string, holds func(s, arg string) bool) {
		c.AddMethod1(s, selector, func(v *VM, recv, arg Value) Value {
			other, ok := v.stringArg(selector, 1, arg)
			return FromBool(ok && holds(v.getStringLike(recv), other))
		})
	}
	test("includesSubstring:", strings.Contains)
	test("startsWith:", strings.HasPrefix)
	test("endsWith:", strings.HasSuffix)

	c.AddClassMethod1(s, "new:", func(v *VM, _, size Value) Value {
		n, ok := v.arraySize("new:", size)
		if !ok {
			return Nil
		}
		return str(v, strings.Repeat(" ", n))
	})
	c.AddClassMethod1(s, "withAll:", func(v *VM, _, characters Value) Value {
		var sb strings.Builder
		for _, e := range v.collectionElements("withAll:", characters) {
			if !IsCharacterValue(e) {
				return v.SignalTypeError("withAll:", 1, "a collection of Characters", characters)
			}
			sb.WriteRune(GetCharacterCodePoint(e))
		}
		return str(v, sb.String())
	})

	convert := func(selector string, f func(string) string) {
		c.AddMethod0(s, selector, func(v *VM, recv Value) Value {
			return str(v, f(v.getStringLike(recv)))
		})
	}
	convert("asUppercase", strings.ToUpper)
	convert("asLowercase", strings.ToLower)
	convert("trimSeparators", strings.TrimSpace)
	convert("reversed", reverseString)
	convert("asString", func(s string) string { return s })
	convert("printString", quoteString)

	c.AddMethod2(s, "copyReplaceAll:with:", func(v *VM, recv, old, new Value) Value {
		from, ok1 := v.stringArg("copyReplaceAll:with:", 1, old)
		to, ok2 := v.stringArg("copyReplaceAll:with:", 2, new)
		if !ok1 || !ok2 {
			return Nil
		}
		if from == "" {
			return recv
		}
		return str(v, strings.ReplaceAll(v.getStringLike(recv), from, to))
	})

	pieces := func(selector string, split func(s, separator string) []string) {
		c.AddMethod1(s, selector, func(v *VM, recv, arg Value) Value {
			separator := v.getStringLike(arg)
			if separator == "" {
				return v.SignalTypeError(selector, 1, "a Character or a String that is not empty", arg)
			}
			parts := split(v.getStringLike(recv), separator)
			elems := make([]Value, len(parts))
			for i, p := range parts {
				elems[i] = str(v, p)
			}
			return v.NewArrayWithElements(elems)
		})
	}
	// split: looks for the whole separator and keeps empty pieces.
	pieces("split:", strings.Split)
	// substrings: breaks at any of the characters and drops empty pieces.
	pieces("substrings:", func(s, separators string) []string {
		return strings.FieldsFunc(s, func(r rune) bool { return strings.ContainsRune(separators, r) })
	})

	c.AddMethod0(s, "lines", func(v *VM, recv Value) Value {
		content := v.getStringLike(recv)
		var elems []Value
		for line := range strings.Lines(content) {
			elems = append(elems, str(v, strings.TrimRight(line, "\r\n")))
		}
		return v.NewArrayWithElements(elems)
	})

	c.AddMethod0(s, "asSymbol", func(v *VM, recv Value) Value {
		return v.Symbols.SymbolValue(v.getStringLike(recv))
	})
	c.AddMethod0(s, "asArray", func(v *VM, recv Value) Value {
		content := v.getStringLike(recv)
		elems := make([]Value, 0, len(content))
		for _, r := range content {
			elems = append(elems, FromCharacter(r))
		}
		return v.NewArrayWithElements(elems)
	})
	c.AddMethod0(s, "asByteArray", func(v *VM, recv Value) Value {
		return v.newByteArray([]byte(v.getStringLike(recv)))
	})

	vm.registerStringParsing(c)

	c.AddMethod1(s, "do:", func(v *VM, recv, block Value) Value {
		interp := v.currentInterpreter()
		for _, r := range v.getStringLike(recv) {
			v.valueOf(block, []Value{FromCharacter(r)})
			if interp.unwinding {
				return Nil
			}
		}
		return recv
	})

	c.AddMethod0(s, "print", func(v *VM, recv Value) Value {
		fmt.Print(v.getStringLike(recv))
		return recv
	})
	c.AddMethod0(s, "println", func(v *VM, recv Value) Value {
		fmt.Println(v.getStringLike(recv))
		return recv
	})
}

// registerStringParsing defines the as... conversions, which signal on text
// that is not a number, and the parse... ones, which answer a Result.
func (vm *VM) registerStringParsing(c *Class) {
	s := vm.Selectors
	integer := func(v *VM, text string) (Value, bool) {
		n, ok := new(big.Int).SetString(strings.TrimPrefix(text, "+"), 10)
		if !ok {
			return Nil, false
		}
		return v.registry.NewBigIntValue(n), true
	}
	float := func(_ *VM, text string) (Value, bool) {
		f, err := strconv.ParseFloat(text, 64)
		return FromFloat64(f), err == nil && !strings.ContainsAny(text, "xX_")
	}
	number := func(v *VM, text string) (Value, bool) {
		if n, ok := integer(v, text); ok {
			return n, true
		}
		return float(v, text)
	}
	for _, p := range []struct {
		name, what string
		parse      func(*VM, string) (Value, bool)
	}{
		{"Integer", "an integer", integer}, {"Float", "a float", float}, {"Number", "a number", number},
	} {
		c.AddMethod0(s, "as"+p.name, func(v *VM, recv Value) Value {
			text := v.getStringLike(recv)
			if n, ok := p.parse(v, text); ok {
				return n
			}
			return v.SignalPrimitiveError("as"+p.name, notANumberMessage(text, p.what))
		})
		c.AddMethod0(s, "parse"+p.name, func(v *VM, recv Value) Value {
			text := v.getStringLike(recv)
			if n, ok := p.parse(v, text); ok {
				return v.newSuccessResult(n)
			}
			return v.newFailureResult("parse" + p.name + ": " + notANumberMessage(text, p.what))
		})
	}
}

// characterIndex converts a byte offset, or -1, to a 1-based character index,
// or 0.
func characterIndex(s string, offset int) int64 {
	if offset < 0 {
		return 0
	}
	return int64(utf8.RuneCountInString(s[:offset]) + 1)
}

func reverseString(s string) string {
	out := make([]byte, 0, len(s))
	for len(s) > 0 {
		_, size := utf8.DecodeLastRuneInString(s)
		out = append(out, s[len(s)-size:]...)
		s = s[:len(s)-size]
	}
	return string(out)
}

// quoteString writes s as a String literal.
func quoteString(s string) string {
	return "'" + strings.ReplaceAll(s, "'", "''") + "'"
}

// quoteSymbol writes name as a Symbol literal.
func quoteSymbol(name string) string {
	plain := name != ""
	for i, part := range strings.SplitAfter(name, ":") {
		for j, r := range strings.TrimSuffix(part, ":") {
			plain = plain && (r == '_' || unicode.IsLetter(r) || j > 0 && unicode.IsDigit(r))
		}
		plain = plain && (part != "" && part != ":" || i > 0 && part == "")
	}
	// Every part but a lone first one ends in a colon: at:put: but not at:put.
	plain = plain && (!strings.Contains(name, ":") || strings.HasSuffix(name, ":"))
	if plain || name != "" && strings.Trim(name, `+-*/\<>=~@%|&?,!`) == "" {
		return "#" + name
	}
	return "#" + quoteString(name)
}

// notANumberMessage reports text that does not parse, quoting at most a short
// prefix of it.
func notANumberMessage(s, what string) string {
	const max = 40
	if len(s) > max {
		s = s[:max] + "..."
	}
	return fmt.Sprintf("%q is not %s", s, what)
}

func (vm *VM) registerSymbolPrimitives() {
	c := vm.SymbolClass
	s := vm.Selectors
	c.AddMethod0(s, "asSymbol", func(_ *VM, recv Value) Value { return recv })
	c.AddMethod0(s, "numArgs", func(v *VM, recv Value) Value {
		return FromSmallInt(int64(selectorArity(v.getStringLike(recv))))
	})
	c.AddMethod1(s, "=", func(_ *VM, recv, arg Value) Value { return FromBool(recv == arg) })
	c.AddMethod0(s, "printString", func(v *VM, recv Value) Value {
		return v.registry.NewStringValue(quoteSymbol(v.getStringLike(recv)))
	})
}
