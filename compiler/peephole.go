package compiler

import (
	"encoding/binary"

	"github.com/chazu/maggie/vm"
)

// Peephole performs a bytecode-level optimization pass. It operates on the
// raw bytecode and source map in-place, replacing optimizable patterns with
// NOPs or shorter sequences. A final pass strips the NOPs and adjusts
// source map offsets and jump targets.
//
// Optimizations:
//   - Constant folding: PushInt/PushInt/SendArith → PushInt(result)
//   - Push-pop elimination: Push*/Pop pairs → NOP
//   - Dead code after unconditional jumps → NOP
func Peephole(bytecode []byte, sourceMap []vm.SourceLoc) ([]byte, []vm.SourceLoc) {
	if len(bytecode) == 0 {
		return bytecode, sourceMap
	}

	// Iterate: fold/eliminate → strip NOPs → fold again until stable.
	// Stripping NOPs can create new fold opportunities (e.g., chained arithmetic).
	for {
		changed := false
		// Jump targets are computed once per iteration. foldConstants and
		// eliminatePushPop only overwrite bytes with equal-length NOPs (they
		// never shift offsets), so the target set stays valid for both until
		// stripNOPs runs at the end of the iteration.
		targets := jumpTargets(bytecode)
		changed = foldConstants(bytecode, targets) || changed
		changed = eliminatePushPop(bytecode, targets) || changed

		eliminateDeadCode(bytecode)

		bytecode, sourceMap = stripNOPs(bytecode, sourceMap)
		if !changed {
			break
		}
	}

	return bytecode, sourceMap
}

// jumpTargets returns the set of byte offsets that are the destination of some
// jump instruction. Optimizations that rewrite or delete an instruction MUST
// NOT do so across a jump target: a control-flow path that jumps into the
// middle of a rewritten window would execute a corrupted sequence.
func jumpTargets(bc []byte) map[int]bool {
	targets := make(map[int]bool)
	i := 0
	for i < len(bc) {
		op := vm.Opcode(bc[i])
		size := instrSize(bc, i)
		if isJump(op) && i+2 < len(bc) {
			offset := int(int16(binary.LittleEndian.Uint16(bc[i+1 : i+3])))
			target := i + 3 + offset // jump is relative to end of instruction
			if target >= 0 && target < len(bc) {
				targets[target] = true
			}
		}
		i += size
	}
	return targets
}

// ---------------------------------------------------------------------------
// Phase A: Constant folding
// ---------------------------------------------------------------------------

// foldConstants replaces PushInt8/PushInt8/SendArith with PushInt8(result)
// or PushInt32(result) if the result doesn't fit in int8. Returns true if
// any changes were made.
//
// A result is tried again as the first operand of what follows, so that a chain
// like 1 + 2 + 3 folds in one pass, however long it is.
func foldConstants(bc []byte, targets map[int]bool) bool {
	changed := false
	i := 0
	for i < len(bc) {
		if vm.Opcode(bc[i]) == vm.OpPushInt8 {
			if foldAt(bc, i, targets) {
				changed = true
				continue
			}
		}
		i += instrSize(bc, i)
	}
	return changed
}

// foldAt folds the operation whose first operand is pushed at i, if it can
// be told at compile time, and answers whether it did. NOPs left by an earlier
// fold may stand between the instructions, but no jump may land on any of them:
// a path jumping there expects them to still be present.
func foldAt(bc []byte, i int, targets map[int]bool) bool {
	next := func(at int) int {
		for at < len(bc) && !targets[at] && vm.Opcode(bc[at]) == vm.OpNOP {
			at++
		}
		if at >= len(bc) || targets[at] {
			return -1
		}
		return at
	}
	second := next(i + 2)
	if second < 0 || vm.Opcode(bc[second]) != vm.OpPushInt8 {
		return false
	}
	send := next(second + 2)
	if send < 0 {
		return false
	}
	result, ok := foldArithmetic(vm.Opcode(bc[send]), int64(int8(bc[i+1])), int64(int8(bc[second+1])))
	if !ok {
		return false
	}
	// The three instructions take at least the five bytes of a PushInt32.
	for k := i; k <= send; k++ {
		bc[k] = byte(vm.OpNOP)
	}
	if result >= -128 && result <= 127 {
		bc[i] = byte(vm.OpPushInt8)
		bc[i+1] = byte(int8(result))
	} else {
		bc[i] = byte(vm.OpPushInt32)
		binary.LittleEndian.PutUint32(bc[i+1:i+5], uint32(int32(result)))
	}
	return true
}

// foldArithmetic answers a op b, and whether that can be told at compile time.
func foldArithmetic(op vm.Opcode, a, b int64) (int64, bool) {
	switch op {
	case vm.OpSendPlus:
		return a + b, true
	case vm.OpSendMinus:
		return a - b, true
	case vm.OpSendTimes:
		return a * b, true
	case vm.OpSendDiv:
		if b != 0 && a%b == 0 { // otherwise the answer is a Fraction
			return a / b, true
		}
	case vm.OpSendMod:
		if b != 0 {
			return vm.FloorMod(a, b), true
		}
	}
	return 0, false
}

// ---------------------------------------------------------------------------
// Phase B: Dead code elimination
// ---------------------------------------------------------------------------

// eliminateDeadCode replaces unreachable instructions after unconditional
// jumps with NOPs. Stops at the next jump target (any offset that is the
// target of a jump instruction).
func eliminateDeadCode(bc []byte) {
	// First pass: collect all jump targets
	targets := jumpTargets(bc)

	// Second pass: NOP out instructions after unconditional jumps
	i := 0
	for i < len(bc) {
		op := vm.Opcode(bc[i])
		size := instrSize(bc, i)
		if op == vm.OpJump || op == vm.OpReturnTop || op == vm.OpReturnSelf ||
			op == vm.OpReturnNil || op == vm.OpBlockReturn {
			// Everything after this until a jump target or end is dead
			j := i + size
			for j < len(bc) {
				if targets[j] {
					break // This offset is reachable from elsewhere
				}
				jsize := instrSize(bc, j)
				for k := 0; k < jsize; k++ {
					bc[j+k] = byte(vm.OpNOP)
				}
				j += jsize
			}
		}
		i += size
	}
}

// ---------------------------------------------------------------------------
// Phase C: Push-pop elimination
// ---------------------------------------------------------------------------

// eliminatePushPop replaces side-effect-free Push*/Pop pairs with NOPs.
// Returns true if any changes were made.
func eliminatePushPop(bc []byte, targets map[int]bool) bool {
	changed := false
	i := 0
	for i < len(bc) {
		size := instrSize(bc, i)
		op := vm.Opcode(bc[i])

		// Check if this is a side-effect-free push followed by Pop
		if isPurePush(op) {
			nextI := i + size
			// Never eliminate when the POP is a jump target: a merge point
			// (e.g. the join of an inlined ifTrue:ifFalse:) reaches the POP by
			// jumping, with a value pushed on the branch path. Removing the
			// pair would leave that value orphaned on the operand stack.
			if nextI < len(bc) && vm.Opcode(bc[nextI]) == vm.OpPOP && !targets[nextI] {
				// NOP out both the push and the pop
				for k := i; k < nextI; k++ {
					bc[k] = byte(vm.OpNOP)
				}
				bc[nextI] = byte(vm.OpNOP)
				changed = true
				i = nextI + 1
				continue
			}
		}
		i += size
	}
	return changed
}

// ---------------------------------------------------------------------------
// NOP stripping and offset adjustment
// ---------------------------------------------------------------------------

// stripNOPs removes all NOP instructions, adjusts jump targets, and
// remaps source map offsets.
func stripNOPs(bc []byte, sourceMap []vm.SourceLoc) ([]byte, []vm.SourceLoc) {
	// Build offset mapping: old offset → new offset
	offsetMap := make([]int, len(bc)+1)
	newOffset := 0
	for i := 0; i < len(bc); {
		size := instrSize(bc, i)
		// A fold can leave a source location inside an instruction: it is that
		// of the instruction.
		for k := i; k < min(i+size, len(bc)); k++ {
			offsetMap[k] = newOffset
		}
		if vm.Opcode(bc[i]) != vm.OpNOP {
			newOffset += size
		}
		i += size
	}
	offsetMap[len(bc)] = newOffset

	if newOffset == len(bc) {
		return bc, sourceMap // Nothing to strip
	}

	// Copy non-NOP instructions to new buffer, adjusting jump offsets
	out := make([]byte, 0, newOffset)
	i := 0
	for i < len(bc) {
		op := vm.Opcode(bc[i])
		size := instrSize(bc, i)
		if op == vm.OpNOP {
			i += size
			continue
		}

		if isJump(op) && size >= 3 {
			// Adjust relative jump offset
			oldTarget := i + 3 + int(int16(binary.LittleEndian.Uint16(bc[i+1:i+3])))
			newTargetPos := offsetMap[oldTarget]
			newInstrEnd := offsetMap[i] + 3 // new position of this jump + 3 bytes
			newRelOffset := int16(newTargetPos - newInstrEnd)
			out = append(out, bc[i])
			out = append(out, byte(newRelOffset), byte(newRelOffset>>8))
			if size > 3 {
				out = append(out, bc[i+3:i+size]...)
			}
		} else {
			out = append(out, bc[i:i+size]...)
		}
		i += size
	}

	// Remap source map offsets
	var newSourceMap []vm.SourceLoc
	for _, loc := range sourceMap {
		if loc.Offset < len(offsetMap) {
			newLoc := vm.SourceLoc{
				Offset: offsetMap[loc.Offset],
				Line:   loc.Line,
				Column: loc.Column,
			}
			// Deduplicate: if same offset as previous entry, replace it
			// (the later entry is more specific for the surviving instruction)
			if len(newSourceMap) > 0 && newSourceMap[len(newSourceMap)-1].Offset == newLoc.Offset {
				newSourceMap[len(newSourceMap)-1] = newLoc
				continue
			}
			newSourceMap = append(newSourceMap, newLoc)
		}
	}

	return out, newSourceMap
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

// instrSize returns the total size (opcode + operands) of the instruction
// at bc[offset]. Falls back to 1 for unknown opcodes.
func instrSize(bc []byte, offset int) int {
	if offset >= len(bc) {
		return 1
	}
	return 1 + vm.Opcode(bc[offset]).OperandBytes()
}

// isPurePush returns true if the opcode is a push with no side effects
// (safe to eliminate if immediately followed by Pop). OpPushGlobal is not one:
// reading a restricted global signals, so dropping the read hides the error.
func isPurePush(op vm.Opcode) bool {
	switch op {
	case vm.OpPushNil, vm.OpPushTrue, vm.OpPushFalse, vm.OpPushSelf,
		vm.OpPushInt8, vm.OpPushInt32, vm.OpPushFloat, vm.OpPushLiteral,
		vm.OpPushTemp, vm.OpPushIvar, vm.OpPushCaptured,
		vm.OpPushClassVar, vm.OpDUP:
		return true
	}
	return false
}

// isJump returns true if the opcode is a jump instruction (has a 16-bit
// relative offset operand).
func isJump(op vm.Opcode) bool {
	switch op {
	case vm.OpJump, vm.OpJumpTrue, vm.OpJumpFalse, vm.OpJumpNil, vm.OpJumpNotNil:
		return true
	}
	return false
}
