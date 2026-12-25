package compiler

import (
	"maps"

	"github.com/chazu/maggie/vm"
)

// ---------------------------------------------------------------------------
// Control-flow inlining
// ---------------------------------------------------------------------------
//
// The standard Smalltalk-80 conditional and loop selectors compile to jump
// bytecode instead of block closures + full dispatch when their block
// arguments are literal, parameterless, temp-less blocks. to:do: does too,
// when it counts from an integer literal. Anything else —
// blocks held in variables, blocks with temps, super sends — falls back to a
// real message send, so user-visible send semantics are preserved exactly
// where they can be observed.
//
// OpJumpTrue/OpJumpFalse pop their condition and trap non-boolean values with
// a catchable mustBeBoolean error (see Interpreter.signalMustBeBoolean), the
// bytecode analog of the doesNotUnderstand a real ifTrue:/and: send raises.
//
// Inlined bodies compile in the enclosing method frame: no BlockMethod is
// created, variable references resolve exactly as method-body references
// (including the cell protocol for captured variables), and a ^ inside an
// inlined block becomes a plain method return — no NLR machinery.

// inlinableBlock returns the literal block if expr can be compiled inline in
// the enclosing frame: no parameters (the inlined selectors pass none) and no
// block-local temps (inlining those would need shadowing-aware slot
// allocation; they fall back to a closure instead).
func inlinableBlock(expr Expr) (*Block, bool) {
	b, ok := expr.(*Block)
	if !ok || len(b.Parameters) != 0 || len(b.Temps) != 0 {
		return nil, false
	}
	return b, true
}

// compileInlineBody compiles a block body in the CURRENT frame, leaving the
// body's value on the stack (nil for an empty body). No frame push, no
// OpBlockReturn — the inline analog of compileBlock's body handling.
func (c *Compiler) compileInlineBody(b *Block) {
	if len(b.Statements) == 0 {
		c.frame.builder.Emit(vm.OpPushNil)
		return
	}
	c.compileStatements(b.Statements)
}

// inlineParts describes how an inlined send decomposes: exprs are evaluated
// in the enclosing scope as ordinary expressions (the boolean receiver of
// if/and/or forms); blocks have their bodies compiled directly in the
// enclosing scope. This is THE shared predicate: findCellVariables must treat
// a send as scope-transparent exactly when codegen will inline it — if the
// analysis skipped a block codegen turns into a closure, an assignment could
// silently bypass its cell.
type inlineParts struct {
	exprs  []Expr
	blocks []*Block
	loop   bool // the blocks may run more than once
}

// keywordInlineParts reports whether tryInlineControlFlow will inline msg,
// and if so which subexpressions stay expressions vs compile inline.
func keywordInlineParts(msg *KeywordMessage) (inlineParts, bool) {
	if _, isSuper := msg.Receiver.(*Super); isSuper {
		return inlineParts{}, false
	}
	switch msg.Selector {
	case "ifTrue:", "ifFalse:", "and:", "or:":
		b, ok := inlinableBlock(msg.Arguments[0])
		if !ok {
			return inlineParts{}, false
		}
		return inlineParts{exprs: []Expr{msg.Receiver}, blocks: []*Block{b}}, true
	case "ifTrue:ifFalse:", "ifFalse:ifTrue:":
		b1, ok1 := inlinableBlock(msg.Arguments[0])
		b2, ok2 := inlinableBlock(msg.Arguments[1])
		if !ok1 || !ok2 {
			return inlineParts{}, false
		}
		return inlineParts{exprs: []Expr{msg.Receiver}, blocks: []*Block{b1, b2}}, true
	case "whileTrue:", "whileFalse:":
		cond, body, ok := inlinableWhile(msg.Receiver, msg.Arguments[0])
		if !ok {
			return inlineParts{}, false
		}
		return inlineParts{blocks: []*Block{cond, body}, loop: true}, true
	case "to:do:", "to:by:do:":
		loop, ok := inlinableCountedLoop(msg)
		if !ok {
			return inlineParts{}, false
		}
		return inlineParts{exprs: []Expr{loop.stop}, blocks: []*Block{loop.body}, loop: true}, true
	}
	return inlineParts{}, false
}

// countedLoop is a to:do: or to:by:do: that can be compiled inline.
type countedLoop struct {
	start, stop Expr
	step        int64
	body        *Block
}

// inlinableCountedLoop reports whether msg counts from an integer literal in
// steps of a small one, through a literal one-argument block. The receiver
// has to be a literal because to:do: is an ordinary message: an object that
// implements it must get to see it.
func inlinableCountedLoop(msg *KeywordMessage) (loop countedLoop, ok bool) {
	start, ok := msg.Receiver.(*IntLiteral)
	if !ok || start.BigValue != nil {
		return loop, false
	}
	body, ok := msg.Arguments[len(msg.Arguments)-1].(*Block)
	if !ok || len(body.Parameters) != 1 {
		return loop, false
	}
	loop = countedLoop{start: start, stop: msg.Arguments[0], step: 1, body: body}
	if len(msg.Arguments) == 3 {
		step, ok := msg.Arguments[1].(*IntLiteral)
		if !ok || step.BigValue != nil || step.Value == 0 {
			return loop, false
		}
		loop.step = step.Value
	}
	return loop, true
}

// unaryInlineParts reports whether tryInlineUnaryControlFlow will inline msg.
func unaryInlineParts(msg *UnaryMessage) (*Block, bool) {
	if msg.Selector != "whileTrue" && msg.Selector != "whileFalse" {
		return nil, false
	}
	cond, ok := inlinableBlock(msg.Receiver)
	if !ok || len(cond.Statements) == 0 {
		return nil, false
	}
	return cond, true
}

// tryInlineControlFlow inlines the standard control-flow keyword selectors.
// Returns true if it emitted code; false means the caller must fall back to
// a real message send. The inline/fallback decision is keywordInlineParts;
// this function only emits.
func (c *Compiler) tryInlineControlFlow(msg *KeywordMessage) bool {
	if _, ok := keywordInlineParts(msg); !ok {
		return false
	}

	switch msg.Selector {
	case "ifTrue:":
		b, ok := inlinableBlock(msg.Arguments[0])
		if !ok {
			return false
		}
		c.inlineConditional(msg.Receiver, b, nil, vm.OpJumpFalse)
		return true

	case "ifFalse:":
		b, ok := inlinableBlock(msg.Arguments[0])
		if !ok {
			return false
		}
		c.inlineConditional(msg.Receiver, b, nil, vm.OpJumpTrue)
		return true

	case "ifTrue:ifFalse:":
		tb, ok1 := inlinableBlock(msg.Arguments[0])
		fb, ok2 := inlinableBlock(msg.Arguments[1])
		if !ok1 || !ok2 {
			return false
		}
		c.inlineConditional(msg.Receiver, tb, fb, vm.OpJumpFalse)
		return true

	case "ifFalse:ifTrue:":
		fb, ok1 := inlinableBlock(msg.Arguments[0])
		tb, ok2 := inlinableBlock(msg.Arguments[1])
		if !ok1 || !ok2 {
			return false
		}
		c.inlineConditional(msg.Receiver, fb, tb, vm.OpJumpTrue)
		return true

	case "and:":
		b, ok := inlinableBlock(msg.Arguments[0])
		if !ok {
			return false
		}
		c.inlineAndOr(msg.Receiver, b, vm.OpJumpFalse)
		return true

	case "or:":
		b, ok := inlinableBlock(msg.Arguments[0])
		if !ok {
			return false
		}
		c.inlineAndOr(msg.Receiver, b, vm.OpJumpTrue)
		return true

	case "whileTrue:":
		cond, body, ok := inlinableWhile(msg.Receiver, msg.Arguments[0])
		if !ok {
			return false
		}
		c.inlineWhile(cond, body, vm.OpJumpFalse)
		return true

	case "whileFalse:":
		cond, body, ok := inlinableWhile(msg.Receiver, msg.Arguments[0])
		if !ok {
			return false
		}
		c.inlineWhile(cond, body, vm.OpJumpTrue)
		return true

	case "to:do:", "to:by:do:":
		loop, ok := inlinableCountedLoop(msg)
		if !ok {
			return false
		}
		c.inlineCountedLoop(loop)
		return true
	}
	return false
}

// tryInlineUnaryControlFlow inlines [cond] whileTrue / [cond] whileFalse.
func (c *Compiler) tryInlineUnaryControlFlow(msg *UnaryMessage) bool {
	cond, ok := unaryInlineParts(msg)
	if !ok {
		return false
	}
	exitOp := vm.OpJumpFalse
	if msg.Selector == "whileFalse" {
		exitOp = vm.OpJumpTrue
	}
	c.inlineWhile(cond, nil, exitOp)
	return true
}

// inlinableWhile validates a whileTrue:/whileFalse: send for inlining: both
// the receiver and the argument must be inlinable literal blocks, and the
// condition must be non-empty ([] whileTrue: … falls back to the primitive,
// which treats a nil condition as loop exit).
func inlinableWhile(receiver, arg Expr) (cond, body *Block, ok bool) {
	cond, ok1 := inlinableBlock(receiver)
	body, ok2 := inlinableBlock(arg)
	if !ok1 || !ok2 || len(cond.Statements) == 0 {
		return nil, nil, false
	}
	return cond, body, true
}

// inlineConditional emits:
//
//	<receiver>
//	skipOp    -> Lelse     (traps non-boolean)
//	<taken body>           (value of the expression)
//	Jump      -> Lend
//	Lelse: <other body>    (or PushNil for one-armed forms)
//	Lend:
//
// skipOp jumps AWAY from the taken branch: OpJumpFalse for ifTrue:-first
// forms, OpJumpTrue for ifFalse:-first forms.
func (c *Compiler) inlineConditional(receiver Expr, taken, other *Block, skipOp vm.Opcode) {
	b := c.frame.builder
	c.compileExpr(receiver)

	elseLabel := b.NewLabel()
	endLabel := b.NewLabel()
	b.EmitJump(skipOp, elseLabel)
	c.compileInlineBody(taken)
	b.EmitJump(vm.OpJump, endLabel)
	b.Mark(elseLabel)
	if other != nil {
		c.compileInlineBody(other)
	} else {
		b.Emit(vm.OpPushNil)
	}
	b.Mark(endLabel)
}

// inlineAndOr emits short-circuit and:/or::
//
//	<receiver>
//	shortOp   -> Lshort    (traps non-boolean)
//	<block body>           (value of the expression)
//	Jump      -> Lend
//	Lshort: PushFalse      (and:) / PushTrue (or:)
//	Lend:
func (c *Compiler) inlineAndOr(receiver Expr, blk *Block, shortOp vm.Opcode) {
	b := c.frame.builder
	c.compileExpr(receiver)

	shortLabel := b.NewLabel()
	endLabel := b.NewLabel()
	b.EmitJump(shortOp, shortLabel)
	c.compileInlineBody(blk)
	b.EmitJump(vm.OpJump, endLabel)
	b.Mark(shortLabel)
	if shortOp == vm.OpJumpFalse {
		b.Emit(vm.OpPushFalse)
	} else {
		b.Emit(vm.OpPushTrue)
	}
	b.Mark(endLabel)
}

// inlineWhile emits a whileTrue:/whileFalse: loop (body nil for the unary
// forms). The loop's value is nil, per Smalltalk-80.
//
//	Lloop: <cond body>
//	exitOp    -> Lend      (traps non-boolean)
//	<body>  Pop
//	Jump      -> Lloop
//	Lend:  PushNil
func (c *Compiler) inlineWhile(cond, body *Block, exitOp vm.Opcode) {
	b := c.frame.builder

	loopLabel := b.NewLabel()
	endLabel := b.NewLabel()
	b.Mark(loopLabel) // resolved label: EmitJump computes a backward offset
	c.compileInlineBody(cond)
	b.EmitJump(exitOp, endLabel)
	if body != nil {
		c.compileInlineBody(body)
		b.Emit(vm.OpPOP)
	}
	b.EmitJump(vm.OpJump, loopLabel)
	b.Mark(endLabel)
	b.Emit(vm.OpPushNil)
}

// inlineCountedLoop emits:
//
//	<start> store count; <stop> store limit     (limit only if not a literal)
//	Lloop: count limit <=                       (>= when counting down)
//	JumpFalse -> Lend
//	<fresh argument and temps>  <body>  Pop
//	count := count + step
//	Jump      -> Lloop
//	Lend: <start>                               (to:do: answers its receiver)
//
// Each iteration has an argument and temps of its own, as a block activation
// would, so a block made in the body keeps the ones of its own iteration.
func (c *Compiler) inlineCountedLoop(loop countedLoop) {
	b := c.frame.builder
	slots := c.frame.numTemps // of the frame, outside this loop
	store := func(slot int) {
		c.checkSlotIndex(slot, "loop variable", loop.body.Parameters[0])
		b.EmitByte(vm.OpStoreTemp, byte(slot))
		b.Emit(vm.OpPOP)
	}
	newSlot := func() int {
		c.frame.numTemps++
		return c.frame.numTemps - 1
	}
	defer func() {
		// Loops that follow can use the slots again.
		c.frame.maxTemps = max(c.frame.maxTemps, c.frame.numTemps)
		c.frame.numTemps = slots
	}()

	count := newSlot()
	c.compileExpr(loop.start)
	store(count)
	pushLimit := func() { c.compileExpr(loop.stop) }
	if _, literal := loop.stop.(*IntLiteral); !literal {
		limit := newSlot()
		c.compileExpr(loop.stop)
		store(limit)
		pushLimit = func() { b.EmitByte(vm.OpPushTemp, byte(limit)) }
	}

	loopLabel, endLabel := b.NewLabel(), b.NewLabel()
	b.Mark(loopLabel)
	b.EmitByte(vm.OpPushTemp, byte(count))
	pushLimit()
	if loop.step > 0 {
		b.Emit(vm.OpSendLE)
	} else {
		b.Emit(vm.OpSendGE)
	}
	b.EmitJump(vm.OpJumpFalse, endLabel)

	// The body's own names shadow those of the frame until it ends.
	restore := c.shadow(append(append([]string{}, loop.body.Parameters...), loop.body.Temps...))
	param := loop.body.Parameters[0]
	if c.cellVars[param] || assigns(loop.body, param) {
		slot := newSlot()
		b.EmitByte(vm.OpPushTemp, byte(count))
		if c.cellVars[param] {
			b.Emit(vm.OpMakeCell)
		}
		store(slot)
		c.frame.temps[param] = slot
	} else {
		c.frame.temps[param] = count
	}
	c.frame.cellInitialized[param] = true
	seen := map[string]bool{param: true}
	for _, temp := range loop.body.Temps {
		if seen[temp] {
			c.errorf("duplicate block variable name %q", temp)
		}
		seen[temp] = true
		slot := newSlot()
		b.Emit(vm.OpPushNil)
		if c.cellVars[temp] {
			b.Emit(vm.OpMakeCell)
		}
		store(slot)
		c.frame.temps[temp] = slot
		c.frame.cellInitialized[temp] = true
	}
	c.compileInlineBody(loop.body)
	b.Emit(vm.OpPOP)
	restore()

	b.EmitByte(vm.OpPushTemp, byte(count))
	c.compileInt(loop.step)
	b.Emit(vm.OpSendPlus)
	store(count)
	b.EmitJump(vm.OpJump, loopLabel)
	b.Mark(endLabel)
	c.compileExpr(loop.start)
}

// shadow hides the frame's variables of the given names, and answers what
// brings them back.
func (c *Compiler) shadow(names []string) (restore func()) {
	f := c.frame
	args, temps, cells := maps.Clone(f.args), maps.Clone(f.temps), maps.Clone(f.cellInitialized)
	for _, name := range names {
		delete(f.args, name)
		delete(f.temps, name)
		delete(f.cellInitialized, name)
	}
	return func() { f.args, f.temps, f.cellInitialized = args, temps, cells }
}

// assigns reports whether anything in block assigns to a variable called name.
func assigns(block *Block, name string) bool {
	found := false
	for _, stmt := range block.Statements {
		Inspect(stmt, func(n Node) bool {
			if a, ok := n.(*Assignment); ok && a.Variable == name {
				found = true
			}
			return !found
		})
	}
	return found
}
