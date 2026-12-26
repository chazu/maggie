package vm

import (
	"fmt"
	"os"
	"strings"
	"time"

	"github.com/BurntSushi/toml"
)

// ---------------------------------------------------------------------------
// TOML Parsing and Encoding Primitives
// ---------------------------------------------------------------------------

func (vm *VM) registerTomlPrimitives() {
	// Create Toml class
	tomlClass := vm.createClass("Toml", vm.ObjectClass)
	vm.globals["Toml"] = vm.classValue(tomlClass)

	// Create TomlParseError exception class

	decode := func(v *VM, source string) Value {
		if nestedDeeply(source) {
			return v.newFailureResult("toml: nested too deeply")
		}
		v.reserveParsed(source)
		var data map[string]interface{}
		if _, err := toml.Decode(source, &data); err != nil {
			return v.newFailureResult(err.Error())
		}
		return v.newSuccessResult(v.goMapToMaggieDictionary(data))
	}
	tomlClass.AddClassMethod1(vm.Selectors, "decode:", func(v *VM, _, source Value) Value {
		return decode(v, v.stringArg("decode:", 1, source))
	})
	tomlClass.AddClassMethod1(vm.Selectors, "decodeFile:", func(v *VM, _, path Value) Value {
		name := v.stringArg("decodeFile:", 1, path)
		v.requireGlobal("File", "Toml decodeFile:")
		content, err := os.ReadFile(v.mayRead(name))
		if err != nil {
			return v.newFailureResult(err.Error())
		}
		return decode(v, string(content))
	})
	tomlClass.AddClassMethod1(vm.Selectors, "encode:", func(v *VM, _, dict Value) Value {
		if !IsDictionaryValue(dict) {
			return v.SignalTypeError("encode:", 1, "a Dictionary", dict)
		}
		data, err := v.maggieValueToGoValue(dict, 0, &tally{vm: v})
		if err != nil {
			return v.SignalPrimitiveError("encode:", err.Error())
		}
		var buf strings.Builder
		if err := toml.NewEncoder(&buf).Encode(data); err != nil {
			return v.SignalPrimitiveError("encode:", err.Error())
		}
		return v.registry.NewStringValue(buf.String())
	})
}

// nestedDeeply reports whether source may nest arrays so deeply that decoding
// them would use up Go's stack, which nothing can catch.
func nestedDeeply(source string) bool {
	depth := 0
	for i := range len(source) {
		switch source[i] {
		case '[', '{':
			depth++
		case ']', '}':
			depth--
		}
		if depth > 1000 {
			return true
		}
	}
	return false
}

// goMapToMaggieDictionary converts a Go map[string]interface{} to a Maggie Dictionary.
func (vm *VM) goMapToMaggieDictionary(m map[string]interface{}) Value {
	dict := vm.NewDictionary()
	for k, v := range m {
		key := vm.registry.NewStringValue(k)
		val := vm.goValueToMaggieValue(v)
		vm.DictionaryAtPut(dict, key, val)
	}
	return dict
}

// goValueToMaggieValue converts a Go value (from TOML decoding) to a Maggie Value.
func (vm *VM) goValueToMaggieValue(v interface{}) Value {
	switch val := v.(type) {
	case string:
		return vm.registry.NewStringValue(val)
	case int64:
		return vm.registry.NewIntegerValue(val)
	case float64:
		return FromFloat64(val)
	case bool:
		if val {
			return True
		}
		return False
	case time.Time:
		// TOML datetime -> ISO 8601 string
		return vm.registry.NewStringValue(val.Format(time.RFC3339))
	case map[string]interface{}:
		return vm.goMapToMaggieDictionary(val)
	case []map[string]interface{}:
		// Array of tables
		elements := make([]Value, len(val))
		for i, item := range val {
			elements[i] = vm.goMapToMaggieDictionary(item)
		}
		return vm.NewArrayWithElements(elements)
	case []interface{}:
		elements := make([]Value, len(val))
		for i, item := range val {
			elements[i] = vm.goValueToMaggieValue(item)
		}
		return vm.NewArrayWithElements(elements)
	default:
		return Nil
	}
}

// maggieValueToGoValue converts a value to one that the TOML encoder takes. TOML has
// no null, and its keys are strings.
func (vm *VM) maggieValueToGoValue(v Value, depth int, used *tally) (interface{}, error) {
	if depth > maxJSONDepth {
		return nil, fmt.Errorf("nesting deeper than %d (cyclic structure?)", maxJSONDepth)
	}
	used.add(64)
	switch {
	case v == True, v == False:
		return v == True, nil
	case v.IsSmallInt():
		return v.SmallInt(), nil
	case v.IsFloat():
		return v.Float64(), nil
	case isTextValue(v):
		text := vm.getStringLike(v)
		used.add(2 * len(text))
		return text, nil
	case IsBigIntValue(v):
		if n := vm.registry.GetBigInt(v).Value; n.IsInt64() {
			return n.Int64(), nil
		}
		return nil, fmt.Errorf("an integer is outside TOML's 64 bits")
	case IsDictionaryValue(v):
		result := make(map[string]interface{})
		for _, e := range vm.registry.GetDictionaryObject(v).Entries() {
			if !isTextValue(e.Key) {
				return nil, fmt.Errorf("a key must be a String or a Symbol, not %s", withArticle(vm.valueTypeName(e.Key)))
			}
			value, err := vm.maggieValueToGoValue(e.Value, depth+1, used)
			if err != nil {
				return nil, err
			}
			// A table inside others is written with all of their names.
			used.add(len(vm.getStringLike(e.Key)) * (depth + 2))
			result[vm.getStringLike(e.Key)] = value
		}
		return result, nil
	case vm.ClassFor(v).IsSubclassOf(vm.ArrayClass):
		elements := vm.getArrayValue(v)
		result := make([]interface{}, len(elements))
		for i, element := range elements {
			value, err := vm.maggieValueToGoValue(element, depth+1, used)
			if err != nil {
				return nil, err
			}
			result[i] = value
		}
		return result, nil
	}
	return nil, fmt.Errorf("TOML cannot hold %s", withArticle(vm.valueTypeName(v)))
}
