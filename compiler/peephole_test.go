package compiler

import (
	"bytes"
	"slices"
	"testing"

	"github.com/chazu/maggie/vm"
)

func TestConstantFoldIntAdd(t *testing.T) {
	// PushInt8(3) PushInt8(4) SendPlus → PushInt8(7)
	bc := []byte{
		byte(vm.OpPushInt8), 3,
		byte(vm.OpPushInt8), 4,
		byte(vm.OpSendPlus),
	}
	out, _ := Peephole(bc, nil)
	if len(out) != 2 {
		t.Fatalf("expected 2 bytes (PushInt8 + operand), got %d: %v", len(out), out)
	}
	if vm.Opcode(out[0]) != vm.OpPushInt8 || int8(out[1]) != 7 {
		t.Errorf("expected PushInt8(7), got opcode=%02x operand=%d", out[0], int8(out[1]))
	}
}

func TestConstantFoldIntMul(t *testing.T) {
	// PushInt8(6) PushInt8(7) SendTimes → PushInt8(42)
	bc := []byte{
		byte(vm.OpPushInt8), 6,
		byte(vm.OpPushInt8), 7,
		byte(vm.OpSendTimes),
	}
	out, _ := Peephole(bc, nil)
	if len(out) != 2 {
		t.Fatalf("expected 2 bytes, got %d", len(out))
	}
	if int8(out[1]) != 42 {
		t.Errorf("expected 42, got %d", int8(out[1]))
	}
}

func TestConstantFoldOverflowToInt32(t *testing.T) {
	// PushInt8(100) PushInt8(100) SendTimes → PushInt32(10000)
	// 10000 doesn't fit in int8 (-128..127), so should use PushInt32
	bc := []byte{
		byte(vm.OpPushInt8), 100,
		byte(vm.OpPushInt8), 100,
		byte(vm.OpSendTimes),
	}
	out, _ := Peephole(bc, nil)
	if len(out) != 5 {
		t.Fatalf("expected 5 bytes (PushInt32), got %d: %v", len(out), out)
	}
	if vm.Opcode(out[0]) != vm.OpPushInt32 {
		t.Errorf("expected PushInt32, got %02x", out[0])
	}
}

func TestConstantFoldDivByZeroSkipped(t *testing.T) {
	// PushInt8(10) PushInt8(0) SendDiv → no folding (div by zero)
	bc := []byte{
		byte(vm.OpPushInt8), 10,
		byte(vm.OpPushInt8), 0,
		byte(vm.OpSendDiv),
	}
	out, _ := Peephole(bc, nil)
	if len(out) != 5 {
		t.Fatalf("expected 5 bytes (no folding), got %d", len(out))
	}
}

func TestConstantFoldChained(t *testing.T) {
	// (3 + 4) should fold to 7. If the result is followed by another constant
	// and op, it should fold again.
	// PushInt8(3) PushInt8(4) SendPlus → PushInt8(7)
	// Then PushInt8(7) PushInt8(2) SendTimes → PushInt8(14)
	bc := []byte{
		byte(vm.OpPushInt8), 3,
		byte(vm.OpPushInt8), 4,
		byte(vm.OpSendPlus),
		byte(vm.OpPushInt8), 2,
		byte(vm.OpSendTimes),
	}
	out, _ := Peephole(bc, nil)
	// After first pass: PushInt8(7) NOP NOP NOP PushInt8(2) SendTimes
	// After second pass: PushInt8(14) NOP NOP NOP NOP NOP NOP (or stripped)
	if len(out) != 2 {
		t.Fatalf("expected 2 bytes after chained folding, got %d: %v", len(out), out)
	}
	if int8(out[1]) != 14 {
		t.Errorf("expected 14, got %d", int8(out[1]))
	}
}

func TestPushPopElimination(t *testing.T) {
	// PushNil Pop → eliminated
	bc := []byte{
		byte(vm.OpPushNil),
		byte(vm.OpPOP),
		byte(vm.OpPushSelf),
		byte(vm.OpReturnTop),
	}
	out, _ := Peephole(bc, nil)
	// PushNil+Pop should be eliminated, leaving PushSelf ReturnTop
	if len(out) != 2 {
		t.Fatalf("expected 2 bytes, got %d: %v", len(out), out)
	}
	if vm.Opcode(out[0]) != vm.OpPushSelf {
		t.Errorf("expected PushSelf, got %02x", out[0])
	}
}

func TestPushPopWithOperand(t *testing.T) {
	// PushInt8(5) Pop → eliminated
	bc := []byte{
		byte(vm.OpPushInt8), 5,
		byte(vm.OpPOP),
		byte(vm.OpReturnSelf),
	}
	out, _ := Peephole(bc, nil)
	if len(out) != 1 {
		t.Fatalf("expected 1 byte (ReturnSelf), got %d: %v", len(out), out)
	}
	if vm.Opcode(out[0]) != vm.OpReturnSelf {
		t.Errorf("expected ReturnSelf, got %02x", out[0])
	}
}

func TestDeadCodeAfterReturn(t *testing.T) {
	// ReturnTop followed by unreachable code → dead code eliminated
	bc := []byte{
		byte(vm.OpPushSelf),
		byte(vm.OpReturnTop),
		byte(vm.OpPushInt8), 42, // dead
		byte(vm.OpPOP), // dead
	}
	out, _ := Peephole(bc, nil)
	if len(out) != 2 {
		t.Fatalf("expected 2 bytes (PushSelf ReturnTop), got %d: %v", len(out), out)
	}
}

func TestSourceMapAdjusted(t *testing.T) {
	// PushNil Pop PushInt8(5) ReturnTop
	// After optimization: PushInt8(5) ReturnTop
	// Source map for PushInt8 was at offset 2, should become offset 0
	bc := []byte{
		byte(vm.OpPushNil),     // offset 0
		byte(vm.OpPOP),         // offset 1
		byte(vm.OpPushInt8), 5, // offset 2
		byte(vm.OpReturnTop), // offset 4
	}
	sm := []vm.SourceLoc{
		{Offset: 0, Line: 1, Column: 1},
		{Offset: 2, Line: 2, Column: 1},
		{Offset: 4, Line: 3, Column: 1},
	}
	_, newSM := Peephole(bc, sm)
	if len(newSM) < 2 {
		t.Fatalf("expected at least 2 source map entries, got %d", len(newSM))
	}
	// The PushInt8 entry should now be at offset 0
	found := false
	for _, loc := range newSM {
		if loc.Line == 2 && loc.Offset == 0 {
			found = true
		}
	}
	if !found {
		t.Errorf("expected source map entry for line 2 at offset 0, got %v", newSM)
	}
}

func TestNoChangeForNonOptimizable(t *testing.T) {
	// PushSelf SendSize ReturnTop — nothing to optimize
	bc := []byte{
		byte(vm.OpPushSelf),
		byte(vm.OpSendSize),
		byte(vm.OpReturnTop),
	}
	out, _ := Peephole(bc, nil)
	if len(out) != 3 {
		t.Fatalf("expected 3 bytes unchanged, got %d", len(out))
	}
}

func TestEmptyBytecode(t *testing.T) {
	out, sm := Peephole(nil, nil)
	if len(out) != 0 || len(sm) != 0 {
		t.Errorf("expected empty results for nil input")
	}
}

func TestJumpTargetsPreserved(t *testing.T) {
	// Build: PushTrue JumpFalse(+2) PushInt8(1) ReturnTop PushInt8(2) ReturnTop
	// The JumpFalse skips to PushInt8(2).
	// Dead code elimination should NOT remove PushInt8(2) because it's a jump target.
	bc := []byte{
		byte(vm.OpPushTrue),        // 0
		byte(vm.OpJumpFalse), 2, 0, // 1: jump +2 → offset 6
		byte(vm.OpPushInt8), 1, // 4
		byte(vm.OpReturnTop), // 6 — this is after the conditional path
		// But wait, offset 1+3+2 = 6. At offset 6 is ReturnTop.
	}
	// No dead code here since after ReturnTop there's nothing
	out, _ := Peephole(bc, nil)
	// Should be unchanged (nothing to optimize)
	if len(out) != len(bc) {
		t.Errorf("expected %d bytes, got %d", len(bc), len(out))
	}
}

// TestConstantFoldNotAcrossJumpTarget guards the miscompile where a jump lands
// inside a foldable PushInt8/PushInt8/SendArith window. Folding would delete the
// second push / the arith that the jumping path expects to execute.
// Regression for: (true ifTrue: [1] ifFalse: [2]) + 3 evaluating to 1 not 4.
func TestConstantFoldNotAcrossJumpTarget(t *testing.T) {
	bc := []byte{
		byte(vm.OpPushInt8), 5, // 0: first push
		byte(vm.OpPushInt8), 3, // 2: second push — jump target below
		byte(vm.OpSendPlus),         // 4
		byte(vm.OpJump), 0xFA, 0xFF, // 5: jump -6 → target = 5+3-6 = 2
	}
	out, _ := Peephole(bc, nil)
	if len(out) != len(bc) {
		t.Fatalf("fold must be suppressed across a jump target: expected %d bytes, got %d: %v", len(bc), len(out), out)
	}
	if vm.Opcode(out[2]) != vm.OpPushInt8 || vm.Opcode(out[4]) != vm.OpSendPlus {
		t.Errorf("second push / arith clobbered by fold across jump target: %v", out)
	}
}

// TestPushPopNotAcrossJumpTarget guards the miscompile where the POP at an
// inlined conditional's merge point is a jump target: removing the else-push +
// merge-POP leaves the then-branch value orphaned on the operand stack.
func TestPushPopNotAcrossJumpTarget(t *testing.T) {
	bc := []byte{
		byte(vm.OpPushTrue),        // 0: condition
		byte(vm.OpJumpFalse), 5, 0, // 1: false → else @ 9  (1+3+5)
		byte(vm.OpPushInt8), 1, // 4: then value
		byte(vm.OpJump), 2, 0, // 6: → merge POP @ 11  (6+3+2)
		byte(vm.OpPushInt8), 2, // 9: else value (pure push)
		byte(vm.OpPOP),         // 11: merge point — jump target
		byte(vm.OpPushInt8), 5, // 12
		byte(vm.OpReturnTop), // 14
	}
	out, _ := Peephole(bc, nil)
	if len(out) != len(bc) {
		t.Fatalf("push/pop elimination must be suppressed across a merge jump target: expected %d bytes, got %d: %v", len(bc), len(out), out)
	}
	if vm.Opcode(out[9]) != vm.OpPushInt8 || vm.Opcode(out[11]) != vm.OpPOP {
		t.Errorf("else-push / merge-POP clobbered across jump target: %v", out)
	}
}

// Folding \\ must agree with the runtime's floored modulo.
func TestConstantFoldModIsFloored(t *testing.T) {
	bc := []byte{
		byte(vm.OpPushInt8), byte(0xF9), // -7
		byte(vm.OpPushInt8), 2,
		byte(vm.OpSendMod),
	}
	out, _ := Peephole(bc, nil)
	if len(out) != 2 || vm.Opcode(out[0]) != vm.OpPushInt8 || int8(out[1]) != 1 {
		t.Errorf("-7 \\\\ 2 folded to %v, want PushInt8(1)", out)
	}
}

// A chain folds in one pass, stops where a jump lands, and leaves the source map
// in order, with the locations of what is gone moved to what is left.
func TestConstantFoldChain(t *testing.T) {
	bc := []byte{byte(vm.OpPushInt8), 100}
	locs := []vm.SourceLoc{{Offset: 0, Line: 1, Column: 1}}
	for i := range 3 {
		locs = append(locs, vm.SourceLoc{Offset: len(bc), Line: 2 + i, Column: 1})
		bc = append(bc, byte(vm.OpPushInt8), 10, byte(vm.OpSendPlus))
	}
	if !foldConstants(bc, nil) || foldConstants(bc, nil) {
		t.Error("one pass should fold all there is")
	}
	out, locs := Peephole(append(bc, byte(vm.OpReturnTop)), append(locs, vm.SourceLoc{Offset: len(bc), Line: 9, Column: 1}))
	if want := []byte{byte(vm.OpPushInt32), 130, 0, 0, 0, byte(vm.OpReturnTop)}; !bytes.Equal(out, want) {
		t.Errorf("100 + 10 + 10 + 10 folded to %v, want %v", out, want)
	}
	if want := []vm.SourceLoc{{Offset: 0, Line: 2, Column: 1}, {Offset: 5, Line: 9, Column: 1}}; !slices.Equal(locs, want) {
		t.Errorf("source map %v, want %v", locs, want)
	}

	bc = []byte{
		byte(vm.OpPushInt8), 1, byte(vm.OpPushInt8), 2, byte(vm.OpSendPlus),
		byte(vm.OpPushInt8), 3, byte(vm.OpSendPlus),
	}
	foldConstants(bc, map[int]bool{5: true})
	if vm.Opcode(bc[5]) != vm.OpPushInt8 || bc[1] != 3 {
		t.Errorf("folded across a jump target: %v", bc)
	}
}
