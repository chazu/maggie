package vm_test

import (
	"os"
	"testing"
	"time"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/pipeline"
	"github.com/chazu/maggie/vm"
)

const fuzzClasses = `
Animal subclass: Object
  instanceVars: name
  classVars: Count
  classMethod: named: n [ Count := (Count ifNil: [0]) + 1. ^self new setName: n ]
  method: setName: n [ name := n ]
  method: describe [ ^#(1 2) inject: name into: [:a :b | [a, b printString] value] ]

Dog subclass: Animal
  method: describe [ ^'dog ', super describe ]
  method: next: n [ ^n = 0 ifTrue: [self describe] ifFalse: [self next: n - 1] ]
`

// fuzzMessages use every kind of frame and value.
var fuzzMessages = []string{
	`p send: {1. -5. 1.5. $a. 'text'. #sym. nil. true. 100 factorial. 1/3. #[1 2]. 3 -> 4. OrderedCollection with: 1. Set with: 2}`,
	`p send: #hello: with: (Dictionary new at: 1 put: 2; at: 'x' put: #(1 (2)); yourself)`,
	`| a | a := Array new: 2. a at: 1 put: a. p send: a`,
	`p asyncSend: #x with: (Success with: DateTime now)`,
	`p send: {Channel new: 3. Process current. Object. Error class}`,
	`p send: ([1 / 0] on: ZeroDivide do: [:e | e])`,
	`Process current monitor: p`,
	`[3 + 4] forkOn: node`,
	`[:x | | s | s := 0. #(1 2 3) do: [:e | s := s + (e * x)]. s] forkOn: node with: 5`,
	`| dog | dog := Dog named: 'Rex'. [(Dog named: 'Max') next: 3. dog describe] forkOn: node`,
	`[(Animal named: 'x') foo] forkOn: node`,
	`[[Process receive] repeat] forkOn: node`,
	`| c | c := Channel new. [c receive] forkOn: node`,
}

func fuzzVM(t testing.TB) *vm.VM {
	v := vm.NewVM()
	if err := v.LoadImage("../maggie.image"); err != nil {
		t.Fatal(err)
	}
	v.UseGoCompiler(compiler.Compile)
	return v
}

func fuzzFrames(t testing.TB) (frames [][]byte) {
	v := fuzzVM(t)
	if _, err := (&pipeline.Pipeline{VM: v}).CompileSourceFile(fuzzClasses, "fuzz.mag", ""); err != nil {
		t.Fatal(err)
	}
	for _, m := range fuzzMessages {
		node, sent := v.NewTestNode()
		v.SetGlobal("node", node.TestValue())
		method, err := v.CompileExpression(`| p | p := node processNamed: 'p'. [` + m + `] fork`)
		if err != nil {
			t.Fatal(err)
		}
		v.Execute(method, vm.Nil, nil)
		var got [][]byte
		for range 200 {
			if got = append(got, sent()...); len(got) > 0 {
				break
			}
			time.Sleep(5 * time.Millisecond)
		}
		if len(got) == 0 {
			t.Fatalf("%s sent nothing", m)
		}
		frames = append(frames, got...)
	}
	return frames
}

// FuzzNodeFrames damages frames: whatever a node sends, the one that receives
// it lives on.
func FuzzNodeFrames(f *testing.F) {
	for _, frame := range fuzzFrames(f) {
		f.Add(frame)
	}
	v := fuzzVM(f)
	v.Execute(must(v.CompileExpression(`([[Process receive] repeat] fork) registerAs: 'p'`)), vm.Nil, nil)
	if null, err := os.Create(os.DevNull); err == nil {
		os.Stderr = null // the node complains there
	}
	f.Fuzz(func(t *testing.T, frame []byte) {
		if len(frame) == 0 {
			return
		}
		n, _ := v.NewTestNode()
		n.ReceiveTestFrame(frame)
		time.Sleep(50 * time.Microsecond)
		n.EndTestNode()
	})
}

func must[T any](v T, err error) T {
	if err != nil {
		panic(err)
	}
	return v
}
