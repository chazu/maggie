package vm

import (
	"math"
	"math/big"
	"reflect"
	"testing"
	"time"
)

func dataVM(t testing.TB) *VM {
	v := NewVM()
	if err := v.LoadImage("../maggie.image"); err != nil {
		t.Fatal(err)
	}
	return v
}

func dataValues(v *VM) []Value {
	text, now := v.registry.NewStringValue("text"), time.Now()
	cyclic := v.NewArrayWithElements([]Value{Nil, text, text})
	ObjectFromValue(cyclic).SetSlot(0, cyclic)
	dictionary := v.newDictionary(v.DictionaryClass)
	(*DictionaryObject)(dictionary.ptr).SetKey(v, text, cyclic)
	(*DictionaryObject)(dictionary.ptr).SetKey(v, FromSmallInt(2), dictionary)
	return []Value{Nil, True, False, FromSmallInt(-5), FromFloat64(1.5), FromFloat64(math.Inf(-1)), FromCharacter('ä'),
		v.Symbols.SymbolValue("at:put:"), text, v.registry.NewBigIntValue(new(big.Int).Neg(new(big.Int).Lsh(big.NewInt(3), 100))),
		cyclic, v.newByteArray([]byte{0, 255}), dictionary, v.newListValue(v.OrderedCollectionClass, []Value{text, cyclic}),
		v.newSuccessResult(text), v.newFailureResult("no"), v.wrapDateTime(&now)}
}

func TestDataCodec(t *testing.T) {
	v := dataVM(t)
	for _, x := range dataValues(v) {
		data, err := v.encodeData(x)
		if err != nil {
			t.Fatal(err)
		}
		got, err := v.decodeData(data)
		if err != nil {
			t.Fatal(err)
		}
		if again, err := v.encodeData(got); err != nil || !reflect.DeepEqual(again, data) {
			t.Errorf("%q became %q %v", data, again, err)
		}
		for n := range data {
			if _, err := v.decodeData(data[:n]); err == nil {
				t.Errorf("%d bytes of %q were enough", n, data)
			}
		}
	}
	object := v.Classes.Lookup("Object").NewInstance().ToValue()
	for _, x := range []Value{object, v.classValue(v.ObjectClass), v.NewArrayWithElements([]Value{object})} {
		if data, err := v.encodeData(x); err == nil {
			t.Errorf("%q is not only data", data)
		}
	}
	for _, class := range []string{"Object", "Sandbox", "File", "Error", "String", "nothing"} {
		data := append(appendString([]byte{dataObject, 0}, class), 0)
		if x, err := v.decodeData(data); err == nil {
			t.Errorf("made %v, a %s", x, class)
		}
	}
}

// FuzzData damages data: whatever comes out of an isolated sandbox, this program
// lives on.
func FuzzData(f *testing.F) {
	v := dataVM(f)
	for _, x := range dataValues(v) {
		data, err := v.encodeData(x)
		if err != nil {
			f.Fatal(err)
		}
		f.Add(data)
	}
	f.Fuzz(func(t *testing.T, data []byte) {
		if x, err := v.decodeData(data); err == nil {
			if _, err := v.encodeData(x); err != nil {
				t.Errorf("%q was read but cannot be written: %v", data, err)
			}
		}
	})
}
