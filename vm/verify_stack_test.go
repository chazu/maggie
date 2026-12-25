package vm

import (
	"strings"
	"testing"
)

func TestVerifyStack(t *testing.T) {
	loop := func(leak bool) []byte {
		b := NewBytecodeBuilder()
		top, end := b.NewLabel(), b.NewLabel()
		b.Mark(top)
		b.Emit(OpPushTrue)
		b.EmitJump(OpJumpFalse, end)
		b.Emit(OpPushNil)
		if !leak {
			b.Emit(OpPOP)
		}
		b.EmitJump(OpJump, top)
		b.Mark(end)
		b.Emit(OpReturnSelf)
		return b.Bytes()
	}
	cases := []struct {
		name, want string
		bc         []byte
	}{
		{"balanced loop", "", loop(false)},
		{"leaking loop", "on one path", loop(true)},
		{"underflow", "needs 2 stack values", []byte{byte(OpPushNil), byte(OpSendPlus), byte(OpReturnTop)}},
		{"runs off the end", "runs off the end", []byte{byte(OpPushNil)}},
		{"truncated operand", "truncated", []byte{byte(OpPushTemp)}},
		{"unknown opcode", "unknown opcode", []byte{0xFE}},
	}
	for _, c := range cases {
		err := VerifyStack(c.bc)
		if c.want == "" {
			if err != nil {
				t.Errorf("%s: %v", c.name, err)
			}
		} else if err == nil || !strings.Contains(err.Error(), c.want) {
			t.Errorf("%s: got %v, want %q", c.name, err, c.want)
		}
	}
	if n, err := StackResidue([]byte{byte(OpPushNil), byte(OpPushNil), byte(OpReturnTop)}); n != 1 || err != nil {
		t.Errorf("residue = %d, %v; want 1", n, err)
	}
}
