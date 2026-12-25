package vm

import (
	"encoding/binary"
	"fmt"
)

// VerifyStack checks that bytecode uses the operand stack consistently:
//
//   - no instruction pops below the frame's own temps;
//   - every instruction is reached at one depth, whichever path leads to it
//     (a loop that leaves a value behind on each iteration fails here).
//
// The compiler runs it on everything it emits.
//
// Results stay correct when a slot leaks, because the frame's stack is
// discarded on return, so ordinary tests cannot see it. The leak still costs
// memory for as long as the method runs and keeps the leaked object alive.
func VerifyStack(bc []byte) error {
	_, err := analyzeStack(bc)
	return err
}

// StackResidue answers how many values the method's last reachable return
// leaves on the stack. Compiled code should answer 0, except when that return
// is a ^ nested inside an argument expression, where the values pushed so far
// are legitimately abandoned.
func StackResidue(bc []byte) (int, error) {
	return analyzeStack(bc)
}

func analyzeStack(bc []byte) (residue int, err error) {
	if len(bc) == 0 {
		return 0, nil
	}
	depths := make([]int, len(bc)+1)
	for i := range depths {
		depths[i] = -1
	}

	type entry struct{ pc, depth int }
	work := []entry{{0, 0}}
	var last, lastDepth int
	flow := func(from, to, depth int) error {
		if to < 0 || to > len(bc) {
			return fmt.Errorf("offset %d: control flows to %d, outside the method", from, to)
		}
		if to == len(bc) {
			return fmt.Errorf("offset %d: control runs off the end of the method", from)
		}
		if depths[to] >= 0 {
			if depths[to] != depth {
				return fmt.Errorf("offset %d: stack depth %d on one path and %d on another (from offset %d)",
					to, depths[to], depth, from)
			}
			return nil
		}
		depths[to] = depth
		work = append(work, entry{to, depth})
		return nil
	}
	depths[0] = 0

	for len(work) > 0 {
		e := work[len(work)-1]
		work = work[:len(work)-1]
		op := Opcode(bc[e.pc])
		if _, known := opcodeTable[op]; !known {
			return 0, fmt.Errorf("offset %d: unknown opcode %02X", e.pc, byte(op))
		}
		next := e.pc + 1 + op.OperandBytes()
		if next > len(bc) {
			return 0, fmt.Errorf("offset %d: truncated %s", e.pc, op)
		}
		pops, pushes := stackUse(op, bc[e.pc+1:next])
		if e.depth < pops {
			return 0, fmt.Errorf("offset %d: %s needs %d stack values, has %d", e.pc, op, pops, e.depth)
		}
		depth := e.depth - pops + pushes
		if e.pc >= last {
			last, lastDepth = e.pc, depth
		}

		switch op {
		case OpReturnTop, OpReturnSelf, OpReturnNil, OpBlockReturn:
			continue
		case OpJump, OpJumpTrue, OpJumpFalse, OpJumpNil, OpJumpNotNil:
			offset := int(int16(binary.LittleEndian.Uint16(bc[e.pc+1:])))
			if err := flow(e.pc, next+offset, depth); err != nil {
				return 0, err
			}
			if op == OpJump {
				continue
			}
		}
		if err := flow(e.pc, next, depth); err != nil {
			return 0, err
		}
	}

	return lastDepth, nil
}

// stackUse answers how many values an instruction pops and pushes.
func stackUse(op Opcode, operands []byte) (pops, pushes int) {
	switch op {
	case OpSend, OpSendSuper, OpTailSend:
		return int(operands[2]) + 1, 1
	case OpCreateBlock:
		return int(operands[2]), 1
	case OpCreateArray:
		return int(operands[0]), 1
	case OpCreateDict:
		return 2 * int(operands[0]), 1
	case OpCreateObject:
		return 0, 1
	case OpPOP, OpJumpTrue, OpJumpFalse, OpJumpNil, OpJumpNotNil, OpReturnTop, OpBlockReturn:
		return 1, 0
	case OpDUP:
		return 1, 2
	case OpStoreTemp, OpStoreIvar, OpStoreGlobal, OpStoreCaptured, OpStoreHomeTemp, OpStoreClassVar,
		OpMakeCell, OpCellGet, OpSendSize, OpSendValue, OpSendNew, OpSendClass:
		return 1, 1
	case OpCellSet, OpSendValue1:
		return 2, 1
	case OpSendAtPut, OpSendValue2:
		return 3, 1
	}
	if op >= OpSendPlus && op <= OpSendAt {
		return 2, 1
	}
	effect := op.Info().StackEffect
	if effect < 0 {
		return -effect, 0
	}
	return 0, effect
}
