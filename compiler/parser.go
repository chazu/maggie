package compiler

import (
	"cmp"
	"fmt"
	"math/big"
	"strconv"
	"strings"
	"unicode"
)

// ---------------------------------------------------------------------------
// Parser: Recursive descent parser for Smalltalk syntax
// ---------------------------------------------------------------------------

// Parser parses Smalltalk source code into an AST.
type Parser struct {
	lexer         *Lexer
	curToken      Token
	peekToken     Token
	errors        []string
	problems      []Warning // the errors, with their positions
	nextDocString string    // see handOver
	warnings      []string
	input         string // original source text (for source preservation)
	depth         int    // of the expressions being parsed, one inside the other
}

// NewParser creates a new parser for the given input.
func NewParser(input string) *Parser {
	p := &Parser{
		lexer: NewLexer(input),
		input: input,
	}
	// Read two tokens to fill curToken and peekToken
	p.nextToken()
	p.nextToken()
	return p
}

// maxNesting is how deeply expressions may nest. The parser and the compiler
// call themselves for each level, and running out of Go's stack ends the whole
// program, even if the source came from code in a sandbox.
const maxNesting = 1000

// enter notes that an expression starts inside the current one. If that is too
// deep, it reports an error, and skips the rest of the input. Every enter needs
// a leave.
func (p *Parser) enter() {
	if p.depth++; p.depth == maxNesting {
		p.errorf("expressions are nested too deeply")
		p.lexer.readPos = len(p.lexer.input)
		p.lexer.readChar()
		p.nextToken()
		p.nextToken()
	}
}

func (p *Parser) leave() { p.depth-- }

// nextToken advances to the next token.
func (p *Parser) nextToken() {
	p.curToken = p.peekToken
	p.peekToken = p.lexer.NextToken()
}

// curTokenIs checks if the current token is of the given type.
func (p *Parser) curTokenIs(t TokenType) bool {
	return p.curToken.Type == t
}

// expectEOF records an error unless all input has been consumed. Statement
// parsing stops quietly at the first token that cannot continue a statement,
// so without this check `3 4` or a stray `]` would be silently dropped.
func (p *Parser) expectEOF() {
	p.skipTrailingPeriods()
	if !p.curTokenIs(TokenEOF) {
		p.errorf("unexpected %s %q after the last statement", p.curToken.Type, p.curToken.Literal)
	}
}

// curIsNegativeNumber reports whether the current token is a number literal
// the lexer read with a leading minus (it lexes `-1` greedily).
func (p *Parser) curIsNegativeNumber() bool {
	return (p.curTokenIs(TokenInteger) || p.curTokenIs(TokenFloat)) &&
		strings.HasPrefix(p.curToken.Literal, "-")
}

// splitNegativeNumber turns a negative number token met where a binary
// operator is expected into the binary selector `-` followed by the positive
// literal, so `x-1` parses as `x - 1` (as `3 -1` does in Pharo) instead of
// stopping the expression at the literal. The token is rewritten in place to
// the positive number; the caller then parses it as the argument.
func (p *Parser) splitNegativeNumber() {
	p.curToken.Literal = p.curToken.Literal[1:]
	p.curToken.Pos.Offset++
	p.curToken.Pos.Column++
}

// skipTrailingPeriods consumes any trailing statement-separator periods, so a
// single expression with a trailing '.' (common in REPL/eval input) is accepted
// while genuine trailing tokens still surface as errors.
func (p *Parser) skipTrailingPeriods() {
	for p.curTokenIs(TokenPeriod) {
		p.nextToken()
	}
}

// peekTokenIs checks if the peek token is of the given type.
func (p *Parser) peekTokenIs(t TokenType) bool {
	return p.peekToken.Type == t
}

// expect advances if the current token matches, otherwise records an error.
func (p *Parser) expect(t TokenType) bool {
	if p.curTokenIs(t) {
		p.nextToken()
		return true
	}
	p.errorf("expected %s, got %s", t, p.curToken.Type)
	return false
}

// errorf records a parse error.
func (p *Parser) errorf(format string, args ...interface{}) {
	msg := fmt.Sprintf("line %d: %s", p.curToken.Pos.Line, fmt.Sprintf(format, args...))
	p.errors = append(p.errors, msg)
	p.problems = append(p.problems, Warning{Pos: p.curToken.Pos, Message: fmt.Sprintf(format, args...)})
}

// Errors returns accumulated parse errors.
func (p *Parser) Errors() []string {
	return p.errors
}

// Problems returns the parse errors with their positions.
func (p *Parser) Problems() []Warning {
	return p.problems
}

// warnf records a parse warning.
func (p *Parser) warnf(format string, args ...interface{}) {
	msg := fmt.Sprintf("line %d: %s", p.curToken.Pos.Line, fmt.Sprintf(format, args...))
	p.warnings = append(p.warnings, msg)
}

// Warnings returns accumulated parse warnings.
func (p *Parser) Warnings() []string {
	return p.warnings
}

// atTopLevelResyncPoint reports whether the current token is a safe place to
// resume top-level parsing after an error: EOF, a docstring, or an identifier
// that may begin the next class/trait/protocol definition.
func (p *Parser) atTopLevelResyncPoint() bool {
	return p.curTokenIs(TokenEOF) || p.curTokenIs(TokenDocstring) || p.curTokenIs(TokenIdentifier)
}

// atBodyResyncPoint reports whether the current token is a safe place to resume
// parsing inside a class or trait body after an error: EOF, a docstring, a
// recognized body keyword, or the start of the next top-level definition.
func (p *Parser) atBodyResyncPoint() bool {
	if p.curTokenIs(TokenEOF) || p.curTokenIs(TokenDocstring) {
		return true
	}
	if p.curTokenIs(TokenKeyword) {
		switch p.curToken.Literal {
		case "method:", "classMethod:", "instanceVars:", "instanceVariables:",
			"classVars:", "classVariables:", "include:", "requires:":
			return true
		}
	}
	if p.curTokenIs(TokenIdentifier) {
		switch p.peekToken.Literal {
		case "subclass:", "trait", "protocol":
			return true
		}
		if p.curToken.Literal == "class" && p.peekToken.Literal == "method:" {
			return true
		}
	}
	return false
}

// skipUnexpected records a single parse error for an unexpected token and then
// advances to the next resync point. Without this, malformed constructs were
// silently dropped — a method with a mistyped keyword, or stray tokens, would
// simply vanish from the compiled image with no build error, surfacing later as
// a confusing doesNotUnderstand at runtime. Skipping to a resync point keeps one
// stray construct to a single error rather than flooding the error list.
func (p *Parser) skipUnexpected(context string, atResync func() bool) {
	p.errorf("unexpected %s %q in %s", p.curToken.Type, p.curToken.Literal, context)
	p.nextToken()
	for !atResync() {
		p.nextToken()
	}
}

// ---------------------------------------------------------------------------
// Top-level parsing
// ---------------------------------------------------------------------------

// ParseExpression parses a single expression.
func (p *Parser) ParseExpression() Expr {
	return p.parseKeywordSend()
}

// ParseStatement parses a single statement.
func (p *Parser) ParseStatement() Stmt {
	// Check for return
	if p.curTokenIs(TokenCaret) {
		return p.parseReturn()
	}

	// Parse expression
	expr := p.parseKeywordSend()
	if expr == nil {
		return nil
	}

	// Check for assignment
	if assign, ok := expr.(*Assignment); ok {
		return &ExprStmt{SpanVal: assign.SpanVal, Expr: assign}
	}

	return &ExprStmt{SpanVal: expr.Span(), Expr: expr}
}

// ParseStatements parses multiple statements separated by periods.
func (p *Parser) ParseStatements() []Stmt {
	var stmts []Stmt

	for !p.curTokenIs(TokenEOF) && !p.curTokenIs(TokenRBracket) && !p.curTokenIs(TokenRBrace) {
		stmt := p.ParseStatement()
		if stmt != nil {
			stmts = append(stmts, stmt)
		}

		// Consume period if present
		if p.curTokenIs(TokenPeriod) {
			p.nextToken()
		} else {
			break
		}
	}

	return stmts
}

// ParseMethod parses a method definition.
func (p *Parser) ParseMethod() *MethodDef {
	startPos := p.curToken.Pos

	// Parse method signature
	selector, params, paramTypes := p.parseMethodSignature()
	if selector == "" {
		return nil
	}

	// Guard the bracketed-definition mis-parse: ParseMethod expects a bare
	// `selector body` (no enclosing brackets). A full class-body form like
	// `method: getX [ ^x ]` otherwise parses as a method literally named
	// `method:` with a dead block body. Reject the class-definition keywords.
	switch selector {
	case "method:", "classMethod:", "instanceVars:", "instanceVariables:",
		"include:", "trait", "protocol":
		p.errorf("unexpected class-definition keyword %q as a method selector — "+
			"pass the method body without the enclosing `method: … [ … ]` wrapper", selector)
		return nil
	}

	// Parse optional return type annotation: ^<Type>
	var returnType *TypeExpr
	if p.curTokenIs(TokenCaret) && p.peekTokenIs(TokenBinarySelector) && p.peekToken.Literal == "<" {
		p.nextToken() // consume ^
		returnType = p.parseTypeExpr()
	}

	// Parse optional effect annotations: ! <Effect> or ! <Effect, Effect>
	effects := p.parseEffectAnnotations()

	// Parse temporaries (| temp1 temp2 |)
	var temps []string
	var tempTypes []*TypeExpr
	if p.curTokenIs(TokenBar) {
		temps, tempTypes = p.parseTemporaries()
	}

	// Parse statements
	stmts := p.ParseStatements()
	p.expectEOF()

	return &MethodDef{
		SpanVal:    MakeSpan(startPos, p.curToken.Pos),
		Selector:   selector,
		Parameters: params,
		Temps:      temps,
		Statements: stmts,
		ParamTypes: paramTypes,
		TempTypes:  tempTypes,
		ReturnType: returnType,
		Effects:    effects,
	}
}

// parseMethodSignature parses a method signature.
// Returns selector, parameter names, and optional type annotations (parallel to params).
func (p *Parser) parseMethodSignature() (string, []string, []*TypeExpr) {
	switch {
	case p.curTokenIs(TokenIdentifier):
		// Unary method
		selector := p.curToken.Literal
		p.nextToken()
		return selector, nil, nil

	case p.curTokenIs(TokenBinarySelector) || p.curTokenIs(TokenBar):
		// Binary method
		selector := p.curToken.Literal
		p.nextToken()
		if !p.curTokenIs(TokenIdentifier) {
			p.errorf("expected parameter name after binary selector")
			return "", nil, nil
		}
		param := p.curToken.Literal
		p.nextToken()
		var paramTypes []*TypeExpr
		if p.curTokenIs(TokenBinarySelector) && p.curToken.Literal == "<" {
			paramTypes = append(paramTypes, p.parseTypeExpr())
		} else {
			paramTypes = append(paramTypes, nil)
		}
		return selector, []string{param}, paramTypes

	case p.curTokenIs(TokenKeyword):
		// Keyword method
		var selector strings.Builder
		var params []string
		var paramTypes []*TypeExpr
		for p.curTokenIs(TokenKeyword) {
			selector.WriteString(p.curToken.Literal)
			p.nextToken()
			if !p.curTokenIs(TokenIdentifier) {
				p.errorf("expected parameter name after keyword")
				return "", nil, nil
			}
			params = append(params, p.curToken.Literal)
			p.nextToken()
			if p.curTokenIs(TokenBinarySelector) && p.curToken.Literal == "<" {
				paramTypes = append(paramTypes, p.parseTypeExpr())
			} else {
				paramTypes = append(paramTypes, nil)
			}
		}
		return selector.String(), params, paramTypes

	default:
		p.errorf("expected method signature")
		return "", nil, nil
	}
}

// parseTypeExpr parses a type annotation <TypeName>.
// Expects the current token to be a TokenBinarySelector with literal "<".
func (p *Parser) parseTypeExpr() *TypeExpr {
	startPos := p.curToken.Pos
	p.nextToken() // consume <

	if !p.curTokenIs(TokenIdentifier) {
		p.errorf("expected type name after '<'")
		return nil
	}
	name := p.curToken.Literal
	p.nextToken() // consume type name

	// Expect > — it's a TokenBinarySelector with literal ">"
	if p.curTokenIs(TokenBinarySelector) && len(p.curToken.Literal) > 0 && p.curToken.Literal[0] == '>' {
		if p.curToken.Literal == ">" {
			p.nextToken() // consume >
		} else {
			// Handle ">=" etc by consuming the whole token
			p.nextToken()
		}
	} else {
		p.errorf("expected '>' to close type annotation")
		return nil
	}

	return &TypeExpr{SpanVal: MakeSpan(startPos, p.curToken.Pos), Name: name}
}

// parseEffectAnnotations parses optional effect annotations: ! <Effect> or ! <IO, Network>.
// The ! is a TokenBinarySelector. Inside the angle brackets, effect names are
// identifiers separated by commas (which lex as TokenBinarySelector with literal ",").
// Returns nil if no effect annotation is present.
func (p *Parser) parseEffectAnnotations() []*TypeExpr {
	// Check for standalone "!" (not "!=" or "!<" etc.)
	if !p.curTokenIs(TokenBinarySelector) || p.curToken.Literal != "!" {
		return nil
	}
	// Peek must be "<" to distinguish from other uses of "!"
	if !p.peekTokenIs(TokenBinarySelector) || p.peekToken.Literal != "<" {
		return nil
	}

	p.nextToken() // consume !
	p.nextToken() // consume <

	var effects []*TypeExpr
	for {
		if !p.curTokenIs(TokenIdentifier) {
			p.errorf("expected effect name after '<' or ','")
			return nil
		}
		startPos := p.curToken.Pos
		effects = append(effects, &TypeExpr{
			SpanVal: MakeSpan(startPos, p.curToken.Pos),
			Name:    p.curToken.Literal,
		})
		p.nextToken() // consume effect name

		// Check for comma separator
		if p.curTokenIs(TokenBinarySelector) && p.curToken.Literal == "," {
			p.nextToken() // consume ,
			continue
		}
		break
	}

	// Expect closing >
	if p.curTokenIs(TokenBinarySelector) && len(p.curToken.Literal) > 0 && p.curToken.Literal[0] == '>' {
		if p.curToken.Literal == ">" {
			p.nextToken() // consume >
		} else {
			p.nextToken() // consume >= etc.
		}
	} else {
		p.errorf("expected '>' to close effect annotation")
		return nil
	}

	return effects
}

// parseTemporaries parses | temp1 temp2 |
func (p *Parser) parseTemporaries() ([]string, []*TypeExpr) {
	p.nextToken() // consume |
	var temps []string
	var tempTypes []*TypeExpr
	for p.curTokenIs(TokenIdentifier) {
		temps = append(temps, p.curToken.Literal)
		p.nextToken()
		if p.curTokenIs(TokenBinarySelector) && p.curToken.Literal == "<" {
			tempTypes = append(tempTypes, p.parseTypeExpr())
		} else {
			tempTypes = append(tempTypes, nil)
		}
	}
	if !p.expect(TokenBar) {
		return nil, nil
	}
	return temps, tempTypes
}

// parseReturn parses ^expr
func (p *Parser) parseReturn() *Return {
	startPos := p.curToken.Pos
	p.nextToken() // consume ^

	value := p.parseKeywordSend()
	if value == nil {
		return nil
	}

	return &Return{
		SpanVal: MakeSpan(startPos, value.Span().End),
		Value:   value,
	}
}

// ---------------------------------------------------------------------------
// Expression parsing (message precedence)
// ---------------------------------------------------------------------------

// parseKeywordSend parses keyword message sends (lowest precedence).
func (p *Parser) parseKeywordSend() Expr {
	p.enter()
	defer p.leave()
	receiver := p.parseBinarySendNoCascade()
	if receiver == nil {
		return nil
	}

	var result Expr

	// Check for keyword message
	if p.curTokenIs(TokenKeyword) {
		result = p.parseKeywordMessage(receiver)
	} else {
		result = receiver
	}

	// Check for cascade AFTER the full keyword/binary message
	if p.curTokenIs(TokenSemicolon) {
		return p.parseCascade(result)
	}

	return result
}

// parseKeywordMessage parses a keyword message with given receiver.
func (p *Parser) parseKeywordMessage(receiver Expr) Expr {
	startPos := receiver.Span().Start

	var selector strings.Builder
	var keywords []string
	var args []Expr

	for p.curTokenIs(TokenKeyword) {
		keyword := p.curToken.Literal
		keywords = append(keywords, keyword)
		selector.WriteString(keyword)
		p.nextToken()

		// Parse argument (binary level, not keyword to avoid ambiguity)
		// Use NoCascade version to prevent semicolons from being consumed as cascades
		arg := p.parseBinarySendNoCascade()
		if arg == nil {
			return nil
		}
		args = append(args, arg)
	}

	return &KeywordMessage{
		SpanVal:   MakeSpan(startPos, p.curToken.Pos),
		Receiver:  receiver,
		Selector:  selector.String(),
		Keywords:  keywords,
		Arguments: args,
	}
}

// parseBinarySendNoCascade parses binary message sends without cascade handling.
// Used when parsing keyword message arguments where cascades shouldn't be triggered.
func (p *Parser) parseBinarySendNoCascade() Expr {
	left := p.parseUnarySend()
	if left == nil {
		return nil
	}

	// Parse binary messages (left associative)
	// Note: TokenBar (|) is also a binary selector in expression context
	for p.curTokenIs(TokenBinarySelector) || p.curTokenIs(TokenBar) || p.curIsNegativeNumber() {
		selector := p.curToken.Literal
		if p.curIsNegativeNumber() {
			selector = "-"
			p.splitNegativeNumber()
		} else {
			p.nextToken()
		}

		right := p.parseUnarySend()
		if right == nil {
			return nil
		}

		left = &BinaryMessage{
			SpanVal:  MakeSpan(left.Span().Start, right.Span().End),
			Receiver: left,
			Selector: selector,
			Argument: right,
		}
	}

	return left
}

// parseCascade parses cascaded messages.
func (p *Parser) parseCascade(first Expr) Expr {
	// first is already the first message send result
	// We need to extract the receiver from first

	var receiver Expr
	var messages []CascadedMessage

	// Convert first to a cascaded message
	switch msg := first.(type) {
	case *UnaryMessage:
		receiver = msg.Receiver
		messages = append(messages, CascadedMessage{
			Type:     UnaryMsg,
			Selector: msg.Selector,
		})
	case *BinaryMessage:
		receiver = msg.Receiver
		messages = append(messages, CascadedMessage{
			Type:      BinaryMsg,
			Selector:  msg.Selector,
			Arguments: []Expr{msg.Argument},
		})
	case *KeywordMessage:
		receiver = msg.Receiver
		messages = append(messages, CascadedMessage{
			Type:      KeywordMsg,
			Selector:  msg.Selector,
			Keywords:  msg.Keywords,
			Arguments: msg.Arguments,
		})
	default:
		// Not a message, can't cascade
		p.errorf("cascade requires a message send")
		return first
	}

	// Parse remaining cascaded messages
	for p.curTokenIs(TokenSemicolon) {
		p.nextToken() // consume ;

		msg := p.parseCascadedMessage()
		if msg != nil {
			messages = append(messages, *msg)
		}
	}

	return &Cascade{
		SpanVal:  MakeSpan(first.Span().Start, p.curToken.Pos),
		Receiver: receiver,
		Messages: messages,
	}
}

// parseCascadedMessage parses one cascade part (without receiver): a message
// chain unary* binary* [keyword], as in ANSI. The first message goes to the
// cascade receiver; the rest are collected in Then.
func (p *Parser) parseCascadedMessage() *CascadedMessage {
	first := p.parseCascadedSingle()
	if first == nil {
		return nil
	}
	kind := first.Type
	for kind != KeywordMsg {
		var next *CascadedMessage
		switch {
		case kind == UnaryMsg && p.curTokenIs(TokenIdentifier) &&
			!p.peekTokenIs(TokenAssign) && !p.peekTokenIs(TokenColon):
			next = p.parseCascadedSingle()
		case p.curTokenIs(TokenBinarySelector) || p.curTokenIs(TokenBar) || p.curIsNegativeNumber():
			next = p.parseCascadedSingle()
		case p.curTokenIs(TokenKeyword):
			next = p.parseCascadedSingle()
		}
		if next == nil {
			break
		}
		first.Then = append(first.Then, *next)
		kind = next.Type
	}
	return first
}

// parseCascadedSingle parses a single message of a cascade part.
func (p *Parser) parseCascadedSingle() *CascadedMessage {
	switch {
	case p.curTokenIs(TokenIdentifier):
		// Unary message
		selector := p.curToken.Literal
		p.nextToken()
		return &CascadedMessage{
			Type:     UnaryMsg,
			Selector: selector,
		}

	case p.curTokenIs(TokenBinarySelector) || p.curTokenIs(TokenBar) || p.curIsNegativeNumber():
		// Binary message (`; -1` is the binary minus, as in parseBinarySendNoCascade)
		selector := p.curToken.Literal
		if p.curIsNegativeNumber() {
			selector = "-"
			p.splitNegativeNumber()
		} else {
			p.nextToken()
		}
		arg := p.parseUnarySend()
		if arg == nil {
			return nil
		}
		return &CascadedMessage{
			Type:      BinaryMsg,
			Selector:  selector,
			Arguments: []Expr{arg},
		}

	case p.curTokenIs(TokenKeyword):
		// Keyword message
		var selector strings.Builder
		var keywords []string
		var args []Expr
		for p.curTokenIs(TokenKeyword) {
			keyword := p.curToken.Literal
			keywords = append(keywords, keyword)
			selector.WriteString(keyword)
			p.nextToken()
			// Use NoCascade version to prevent semicolons from being consumed as cascades
			arg := p.parseBinarySendNoCascade()
			if arg == nil {
				return nil
			}
			args = append(args, arg)
		}
		return &CascadedMessage{
			Type:      KeywordMsg,
			Selector:  selector.String(),
			Keywords:  keywords,
			Arguments: args,
		}

	default:
		p.errorf("expected message in cascade")
		return nil
	}
}

// parseUnarySend parses unary message sends (highest precedence).
func (p *Parser) parseUnarySend() Expr {
	primary := p.parsePrimary()
	if primary == nil {
		return nil
	}

	// Parse chain of unary messages
	for p.curTokenIs(TokenIdentifier) && !p.peekTokenIs(TokenAssign) && !p.peekTokenIs(TokenColon) {
		selector := p.curToken.Literal
		p.nextToken()

		primary = &UnaryMessage{
			SpanVal:  MakeSpan(primary.Span().Start, p.curToken.Pos),
			Receiver: primary,
			Selector: selector,
		}
	}

	return primary
}

// parsePrimary parses primary expressions.
func (p *Parser) parsePrimary() Expr {
	p.enter()
	defer p.leave()
	switch p.curToken.Type {
	case TokenInteger:
		return p.parseInteger()
	case TokenFloat:
		return p.parseFloat()
	case TokenString:
		return p.parseString()
	case TokenSymbol:
		return p.parseSymbol()
	case TokenCharacter:
		return p.parseCharacter()
	case TokenHash:
		return p.parseHashLiteral()
	case TokenHashLParen:
		return p.parseLiteralArray()
	case TokenHashLBracket:
		return p.parseByteArray()
	case TokenHashLBrace:
		return p.parseDictionaryLiteral()
	case TokenLParen:
		return p.parseParenExpr()
	case TokenLBracket:
		b := p.parseBlock()
		if b == nil {
			return nil
		}
		return b
	case TokenLBrace:
		return p.parseDynamicArray()
	case TokenIdentifier:
		return p.parseIdentifier()
	case TokenSelf:
		return p.parseSelf()
	case TokenSuper:
		return p.parseSuper()
	case TokenThisContext:
		return p.parseThisContext()
	case TokenNil:
		return p.parseNil()
	case TokenTrue:
		return p.parseTrue()
	case TokenFalse:
		return p.parseFalse()
	default:
		// For a lexer error token, the literal carries the real diagnostic
		// (e.g. "unterminated comment"); surface it instead of the opaque type.
		if p.curTokenIs(TokenError) {
			p.errorf("%s", p.curToken.Literal)
		} else {
			p.errorf("unexpected token: %s", p.curToken.Type)
		}
		return nil
	}
}

// ---------------------------------------------------------------------------
// Literal parsing
// ---------------------------------------------------------------------------

func (p *Parser) parseInteger() *IntLiteral {
	pos := p.curToken.Pos
	literal := p.curToken.Literal

	// Handle radix notation (16rFF). The sign applies to the value, not the
	// radix: -16rFF is -(16rFF), so strip it before splitting on 'r'.
	var value int64
	var err error
	var digits string
	radix := 10
	sign := ""
	body := literal
	if strings.HasPrefix(body, "-") {
		sign, body = "-", body[1:]
	}
	if idx := strings.Index(body, "r"); idx > 0 {
		r, _ := strconv.ParseInt(body[:idx], 10, 64)
		radix = int(r)
		digits = sign + body[idx+1:]
		if radix < 2 || radix > 36 {
			p.errorf("invalid integer: %s (radix must be 2..36)", literal)
			p.nextToken()
			return &IntLiteral{SpanVal: MakeSpan(pos, p.curToken.Pos)}
		}
		value, err = strconv.ParseInt(digits, radix, 64)
	} else {
		digits = literal
		value, err = strconv.ParseInt(literal, 10, 64)
	}

	if err != nil {
		// A range error means the literal is a valid integer that simply does
		// not fit in int64. Preserve it exactly as a BigInteger rather than
		// silently zeroing it (which produced wrong results).
		if ne, ok := err.(*strconv.NumError); ok && ne.Err == strconv.ErrRange {
			if bigVal, bok := new(big.Int).SetString(digits, radix); bok {
				p.nextToken()
				return &IntLiteral{
					SpanVal:  MakeSpan(pos, p.curToken.Pos),
					BigValue: bigVal,
				}
			}
		}
		p.errorf("invalid integer: %s", literal)
		value = 0
	}

	p.nextToken()
	return &IntLiteral{
		SpanVal: MakeSpan(pos, p.curToken.Pos),
		Value:   value,
	}
}

func (p *Parser) parseFloat() *FloatLiteral {
	pos := p.curToken.Pos
	value, err := strconv.ParseFloat(p.curToken.Literal, 64)
	if err != nil {
		p.errorf("invalid float: %s", p.curToken.Literal)
		value = 0
	}
	p.nextToken()
	return &FloatLiteral{
		SpanVal: MakeSpan(pos, p.curToken.Pos),
		Value:   value,
	}
}

func (p *Parser) parseString() *StringLiteral {
	pos := p.curToken.Pos
	value := p.curToken.Literal
	p.nextToken()
	return &StringLiteral{
		SpanVal: MakeSpan(pos, p.curToken.Pos),
		Value:   value,
	}
}

func (p *Parser) parseSymbol() *SymbolLiteral {
	pos := p.curToken.Pos
	value := p.curToken.Literal
	p.nextToken()
	return &SymbolLiteral{
		SpanVal: MakeSpan(pos, p.curToken.Pos),
		Value:   value,
	}
}

func (p *Parser) parseCharacter() *CharLiteral {
	pos := p.curToken.Pos
	value := []rune(p.curToken.Literal)[0]
	p.nextToken()
	return &CharLiteral{
		SpanVal: MakeSpan(pos, p.curToken.Pos),
		Value:   value,
	}
}

func (p *Parser) parseHashLiteral() Expr {
	// We have a lone # - could be followed by ( for array or other things
	// This case shouldn't normally occur as lexer handles #( specially
	pos := p.curToken.Pos
	p.nextToken()
	if p.curTokenIs(TokenLParen) {
		return p.parseLiteralArray()
	}
	p.errorf("unexpected # token")
	return &SymbolLiteral{SpanVal: MakeSpan(pos, pos), Value: ""}
}

func (p *Parser) parseLiteralArray() *ArrayLiteral {
	pos := p.curToken.Pos
	p.nextToken() // consume #( or (

	var elements []Expr
	for !p.curTokenIs(TokenRParen) && !p.curTokenIs(TokenEOF) {
		elem := p.parseLiteralArrayElement()
		if elem != nil {
			elements = append(elements, elem)
		}
	}

	p.expect(TokenRParen)

	return &ArrayLiteral{
		SpanVal:  MakeSpan(pos, p.curToken.Pos),
		Elements: elements,
	}
}

func (p *Parser) parseByteArray() *ArrayLiteral {
	arr := &ArrayLiteral{Bytes: true}
	pos := p.curToken.Pos
	p.nextToken() // consume #[
	for !p.curTokenIs(TokenRBracket) && !p.curTokenIs(TokenEOF) {
		n, ok := p.parseLiteralArrayElement().(*IntLiteral)
		if !ok || n.BigValue != nil || n.Value < 0 || n.Value > 255 {
			p.errorf("a byte array holds integers from 0 to 255")
			break
		}
		arr.Elements = append(arr.Elements, n)
	}
	p.expect(TokenRBracket)
	arr.SpanVal = MakeSpan(pos, p.curToken.Pos)
	return arr
}

func (p *Parser) parseDictionaryLiteral() *DictionaryLiteral {
	pos := p.curToken.Pos
	p.nextToken() // consume #{

	var keys []Expr
	var values []Expr

	for !p.curTokenIs(TokenRBrace) && !p.curTokenIs(TokenEOF) {
		// Parse key as a primary expression (not full expression,
		// so -> is not consumed as a binary message send)
		key := p.parsePrimary()
		if key == nil {
			p.errorf("expected key expression in dictionary literal")
			break
		}

		// Expect ->
		if !p.curTokenIs(TokenBinarySelector) || p.curToken.Literal != "->" {
			p.errorf("expected '->' in dictionary literal")
			break
		}
		p.nextToken() // consume ->

		// Parse value as a full expression
		value := p.ParseExpression()
		if value == nil {
			p.errorf("expected value expression in dictionary literal")
			break
		}

		keys = append(keys, key)
		values = append(values, value)

		// Consume optional period separator
		if p.curTokenIs(TokenPeriod) {
			p.nextToken()
		}
	}

	p.expect(TokenRBrace)

	return &DictionaryLiteral{
		SpanVal: MakeSpan(pos, p.curToken.Pos),
		Keys:    keys,
		Values:  values,
	}
}

func (p *Parser) parseLiteralArrayElement() Expr {
	p.enter()
	defer p.leave()
	switch p.curToken.Type {
	case TokenInteger:
		return p.parseInteger()
	case TokenFloat:
		return p.parseFloat()
	case TokenString:
		return p.parseString()
	case TokenSymbol:
		return p.parseSymbol()
	case TokenCharacter:
		return p.parseCharacter()
	case TokenIdentifier:
		// In literal arrays, bare identifiers are symbols
		pos := p.curToken.Pos
		value := p.curToken.Literal
		p.nextToken()
		return &SymbolLiteral{SpanVal: MakeSpan(pos, p.curToken.Pos), Value: value}
	case TokenBinarySelector, TokenBar:
		pos := p.curToken.Pos
		value := p.curToken.Literal
		p.nextToken()
		return &SymbolLiteral{SpanVal: MakeSpan(pos, p.curToken.Pos), Value: value}
	case TokenKeyword:
		// at:put: with no space inside is one symbol
		pos := p.curToken.Pos
		value := p.curToken.Literal
		p.nextToken()
		for p.curTokenIs(TokenKeyword) && p.curToken.Pos.Offset == pos.Offset+len(value) {
			value += p.curToken.Literal
			p.nextToken()
		}
		return &SymbolLiteral{SpanVal: MakeSpan(pos, p.curToken.Pos), Value: value}
	case TokenHashLBracket:
		return p.parseByteArray()
	case TokenHashLParen, TokenLParen:
		return p.parseLiteralArray()
	case TokenNil:
		return p.parseNil()
	case TokenTrue:
		return p.parseTrue()
	case TokenFalse:
		return p.parseFalse()
	default:
		p.errorf("unexpected token in literal array: %s", p.curToken.Type)
		p.nextToken()
		return nil
	}
}

func (p *Parser) parseParenExpr() Expr {
	p.nextToken() // consume (
	expr := p.parseKeywordSend()
	p.expect(TokenRParen)
	return expr
}

func (p *Parser) parseDynamicArray() *DynamicArray {
	pos := p.curToken.Pos
	p.nextToken() // consume {

	var elements []Expr
	for !p.curTokenIs(TokenRBrace) && !p.curTokenIs(TokenEOF) {
		elem := p.parseKeywordSend()
		if elem != nil {
			elements = append(elements, elem)
		}
		if p.curTokenIs(TokenPeriod) {
			p.nextToken()
		} else if !p.curTokenIs(TokenRBrace) {
			break
		}
	}

	p.expect(TokenRBrace)

	return &DynamicArray{
		SpanVal:  MakeSpan(pos, p.curToken.Pos),
		Elements: elements,
	}
}

func (p *Parser) parseBlock() *Block {
	pos := p.curToken.Pos
	p.nextToken() // consume [

	// Parse block parameters :x :y |
	var params []string
	for p.curTokenIs(TokenColon) {
		p.nextToken() // consume :
		if !p.curTokenIs(TokenIdentifier) {
			p.errorf("expected parameter name after :")
			break
		}
		params = append(params, p.curToken.Literal)
		p.nextToken()
	}

	// Consume | after parameters
	if len(params) > 0 {
		if !p.expect(TokenBar) {
			return nil
		}
	}

	// Parse temporaries | temp1 temp2 |
	var temps []string
	if p.curTokenIs(TokenBar) {
		temps, _ = p.parseTemporaries()
	}

	// Parse statements
	stmts := p.ParseStatements()

	p.expect(TokenRBracket)

	return &Block{
		SpanVal:    MakeSpan(pos, p.curToken.Pos),
		Parameters: params,
		Temps:      temps,
		Statements: stmts,
	}
}

func (p *Parser) parseIdentifier() Expr {
	pos := p.curToken.Pos
	name := p.curToken.Literal
	p.nextToken()

	// Check for assignment
	if p.curTokenIs(TokenAssign) {
		p.nextToken() // consume :=
		value := p.parseKeywordSend()
		if value == nil {
			return nil
		}
		return &Assignment{
			SpanVal:  MakeSpan(pos, value.Span().End),
			Variable: name,
			Value:    value,
		}
	}

	return &Variable{
		SpanVal: MakeSpan(pos, p.curToken.Pos),
		Name:    name,
	}
}

func (p *Parser) parseSelf() *Self {
	pos := p.curToken.Pos
	p.nextToken()
	return &Self{SpanVal: MakeSpan(pos, p.curToken.Pos)}
}

func (p *Parser) parseSuper() *Super {
	pos := p.curToken.Pos
	p.nextToken()
	return &Super{SpanVal: MakeSpan(pos, p.curToken.Pos)}
}

func (p *Parser) parseThisContext() *ThisContext {
	pos := p.curToken.Pos
	p.nextToken()
	return &ThisContext{SpanVal: MakeSpan(pos, p.curToken.Pos)}
}

func (p *Parser) parseNil() *NilLiteral {
	pos := p.curToken.Pos
	p.nextToken()
	return &NilLiteral{SpanVal: MakeSpan(pos, p.curToken.Pos)}
}

func (p *Parser) parseTrue() *TrueLiteral {
	pos := p.curToken.Pos
	p.nextToken()
	return &TrueLiteral{SpanVal: MakeSpan(pos, p.curToken.Pos)}
}

func (p *Parser) parseFalse() *FalseLiteral {
	pos := p.curToken.Pos
	p.nextToken()
	return &FalseLiteral{SpanVal: MakeSpan(pos, p.curToken.Pos)}
}

// ---------------------------------------------------------------------------
// Source file parsing (Trashtalk-style class definitions)
// ---------------------------------------------------------------------------

// atScript reports whether the statements of a script start here: at anything
// that can begin a statement and is not a definition.
func (p *Parser) atScript() bool {
	switch p.curToken.Type {
	case TokenIdentifier:
		switch p.peekToken.Literal {
		case "subclass:", "trait", "protocol":
			return false
		}
		return true
	case TokenBar, TokenCaret, TokenString, TokenInteger, TokenFloat, TokenSymbol, TokenCharacter,
		TokenLParen, TokenLBracket, TokenLBrace, TokenHashLParen, TokenHashLBrace, TokenHashLBracket,
		TokenNil, TokenTrue, TokenFalse:
		return true
	}
	return false
}

// parseScript parses optional temporaries and the statements up to the end of
// the file.
func (p *Parser) parseScript() *MethodDef {
	start := p.curToken.Pos
	m := &MethodDef{Selector: "doIt"}
	if p.curTokenIs(TokenBar) {
		m.Temps, m.TempTypes = p.parseTemporaries()
	}
	m.Statements = p.ParseStatements()
	if !p.curTokenIs(TokenEOF) && len(p.errors) == 0 {
		p.errorf("unexpected %s %q after a statement (is a period missing, or a definition below the statements?)", p.curToken.Type, p.curToken.Literal)
	}
	m.SpanVal = MakeSpan(start, p.curToken.Pos)
	return m
}

// ParseSourceFile parses a complete source file: class, trait and protocol
// definitions, then the statements that make it a script, if any.
// This is the entry point for Trashtalk-style .mag files.
//
// File format:
//
//	namespace: 'Yutani::Widgets'     (optional, one per file, before classes)
//	import: 'Yutani'                 (zero or more, before classes)
//	import: 'Yutani::Events'
//
//	MyClass subclass: Object
//	  ...
func (p *Parser) ParseSourceFile() *SourceFile {
	startPos := p.curToken.Pos
	sf := &SourceFile{}

	// Parse namespace and import declarations (must come before class/trait defs).
	// Skip docstrings that may appear before or between them, preserving the
	// last one as a pending docstring for the first class/trait definition.
	// One that a namespace or import follows is of the file.
	var pendingDocString string
	for !p.curTokenIs(TokenEOF) {
		if p.curTokenIs(TokenDocstring) {
			pendingDocString = p.curToken.Literal
			p.nextToken()
			continue
		}
		if p.curTokenIs(TokenKeyword) {
			switch p.curToken.Literal {
			case "namespace:":
				ns := p.parseNamespaceDecl()
				if ns != nil {
					sf.Namespace = ns
				}
				sf.DocString, pendingDocString = cmp.Or(sf.DocString, pendingDocString), ""
				continue
			case "import:":
				imp := p.parseImportDecl()
				if imp != nil {
					sf.Imports = append(sf.Imports, imp)
				}
				sf.DocString, pendingDocString = cmp.Or(sf.DocString, pendingDocString), ""
				continue
			}
		}
		// Not a namespace/import/docstring — stop preamble parsing
		break
	}
	for !p.curTokenIs(TokenEOF) {
		if p.atScript() {
			sf.Script = p.parseScript()
			break
		}

		// Capture docstrings for the next class/trait definition
		if p.curTokenIs(TokenDocstring) {
			pendingDocString = p.curToken.Literal
			p.nextToken()
			continue
		}

		// Look for class or trait definitions
		if p.curTokenIs(TokenIdentifier) {
			name := p.curToken.Literal
			p.nextToken()

			switch {
			case p.curTokenIs(TokenKeyword) && p.curToken.Literal == "subclass:":
				// Class definition: Name subclass: Superclass
				classDef := p.parseClassDefBody(name, startPos)
				if classDef != nil {
					classDef.DocString = cmp.Or(pendingDocString, classDef.DocString)
					sf.Classes = append(sf.Classes, classDef)
				}
				pendingDocString, p.nextDocString = p.nextDocString, ""

			case p.curTokenIs(TokenIdentifier) && p.curToken.Literal == "trait":
				// Trait definition: Name trait
				traitDef := p.parseTraitDefBody(name, startPos)
				if traitDef != nil {
					traitDef.DocString = cmp.Or(pendingDocString, traitDef.DocString)
					sf.Traits = append(sf.Traits, traitDef)
				}
				pendingDocString, p.nextDocString = p.nextDocString, ""

			case p.curTokenIs(TokenIdentifier) && p.curToken.Literal == "protocol":
				// Protocol definition: Name protocol
				protocolDef := p.parseProtocolDefBody(name, startPos)
				if protocolDef != nil {
					protocolDef.DocString = cmp.Or(pendingDocString, protocolDef.DocString)
					sf.Protocols = append(sf.Protocols, protocolDef)
				}
				pendingDocString, p.nextDocString = p.nextDocString, ""

			default:
				p.errorf("expected 'subclass:', 'trait', or 'protocol' after class/trait name %s", name)
				p.nextToken()
				pendingDocString = ""
			}
		} else {
			// Unexpected token at top level — record an error rather than
			// silently dropping it, then resync to the next definition.
			p.skipUnexpected("top-level (expected a class, trait, or protocol definition)", p.atTopLevelResyncPoint)
		}

		startPos = p.curToken.Pos
	}

	if pendingDocString != "" {
		p.warnf("orphan docstring: not followed by a class or trait definition")
	}

	sf.SpanVal = MakeSpan(startPos, p.curToken.Pos)
	sf.Comments = p.lexer.Comments()
	return sf
}

// handOver keeps a docstring found at the end of a definition for the next one,
// which it was written for.
func (p *Parser) handOver(docString string) {
	if docString != "" && p.curTokenIs(TokenEOF) {
		p.warnf("orphan docstring: not followed by a definition")
	} else {
		p.nextDocString = docString
	}
}

// parseNamespaceDecl parses a namespace declaration.
// Format: namespace: 'Yutani::Widgets' or namespace: Compiler
func (p *Parser) parseNamespaceDecl() *NamespaceDecl {
	startPos := p.curToken.Pos
	p.nextToken() // consume "namespace:"

	var name string
	if p.curTokenIs(TokenString) {
		name = p.curToken.Literal
		p.nextToken()
	} else if p.curTokenIs(TokenIdentifier) {
		// Single-segment namespace can be a bare identifier
		name = p.curToken.Literal
		p.nextToken()
	} else {
		p.errorf("expected string or identifier after 'namespace:'")
		return nil
	}

	return &NamespaceDecl{
		SpanVal: MakeSpan(startPos, p.curToken.Pos),
		Name:    name,
	}
}

// parseImportDecl parses an import declaration.
// Format: import: 'Yutani::Events' or import: Yutani
func (p *Parser) parseImportDecl() *ImportDecl {
	startPos := p.curToken.Pos
	p.nextToken() // consume "import:"

	var path string
	if p.curTokenIs(TokenString) {
		path = p.curToken.Literal
		p.nextToken()
	} else if p.curTokenIs(TokenIdentifier) {
		// Single-segment import can be a bare identifier
		path = p.curToken.Literal
		p.nextToken()
	} else {
		p.errorf("expected string or identifier after 'import:'")
		return nil
	}

	return &ImportDecl{
		SpanVal: MakeSpan(startPos, p.curToken.Pos),
		Path:    path,
	}
}

// parseClassDefBody parses the body of a class definition after the class name.
// Expects: subclass: SuperclassName followed by indented body
func (p *Parser) parseClassDefBody(className string, startPos Position) *ClassDef {
	p.nextToken() // consume "subclass:"

	// Accept identifier or nil as superclass
	var superclass string
	if p.curTokenIs(TokenIdentifier) {
		superclass = p.curToken.Literal
		p.nextToken()
	} else if p.curTokenIs(TokenNil) {
		superclass = "nil"
		p.nextToken()
	} else {
		p.errorf("expected superclass name after 'subclass:'")
		return nil
	}

	classDef := &ClassDef{
		SpanVal:    MakeSpan(startPos, p.curToken.Pos),
		Name:       className,
		Superclass: superclass,
	}

	// Parse class body elements: instanceVars, include, method, classMethod
	var pendingDocString string
	for !p.curTokenIs(TokenEOF) {
		// Check if we've reached another top-level definition
		if p.curTokenIs(TokenIdentifier) && (p.peekTokenIs(TokenKeyword) || p.peekTokenIs(TokenIdentifier)) {
			// Could be another class or trait definition
			// Peek ahead to see if it's "subclass:" or "trait"
			if p.peekToken.Literal == "subclass:" || p.peekToken.Literal == "trait" || p.peekToken.Literal == "protocol" {
				break
			}
		}

		// Capture docstrings for the next method definition
		if p.curTokenIs(TokenDocstring) {
			pendingDocString = p.curToken.Literal
			p.nextToken()
			continue
		}

		if p.curTokenIs(TokenKeyword) {
			keyword := p.curToken.Literal
			switch keyword {
			case "instanceVars:", "instanceVariables:":
				vars, varTypes := p.parseInstanceVars()
				classDef.InstanceVariables = append(classDef.InstanceVariables, vars...)
				classDef.InstanceVarTypes = append(classDef.InstanceVarTypes, varTypes...)
				classDef.DocString, pendingDocString = cmp.Or(classDef.DocString, pendingDocString), ""

			case "classVars:", "classVariables:":
				classDef.ClassVariables = append(classDef.ClassVariables, p.parseClassVars()...)
				classDef.DocString, pendingDocString = cmp.Or(classDef.DocString, pendingDocString), ""

			case "include:", "uses:":
				p.nextToken() // consume "include:" or "uses:"
				if p.curTokenIs(TokenIdentifier) {
					classDef.Traits = append(classDef.Traits, p.curToken.Literal)
					p.nextToken()
				} else {
					p.errorf("expected trait name after 'include:'")
				}
				classDef.DocString, pendingDocString = cmp.Or(classDef.DocString, pendingDocString), ""

			case "method:":
				method := p.parseMethodInBrackets(false)
				if method != nil {
					method.DocString = pendingDocString
					classDef.Methods = append(classDef.Methods, method)
				}
				pendingDocString = ""

			case "classMethod:":
				method := p.parseMethodInBrackets(true)
				if method != nil {
					method.DocString = pendingDocString
					classDef.ClassMethods = append(classDef.ClassMethods, method)
				}
				pendingDocString = ""

			default:
				// Unknown keyword inside class body — surface an error.
				p.skipUnexpected(fmt.Sprintf("class %s body", className), p.atBodyResyncPoint)
				pendingDocString = ""
			}
		} else if p.curTokenIs(TokenIdentifier) && p.curToken.Literal == "class" && p.peekTokenIs(TokenKeyword) && p.peekToken.Literal == "method:" {
			// Handle two-word "class method:" syntax as a class method
			p.nextToken() // consume "class"
			// Now current token is "method:" — parse as class method
			method := p.parseMethodInBrackets(true)
			if method != nil {
				method.DocString = pendingDocString
				classDef.ClassMethods = append(classDef.ClassMethods, method)
			}
			pendingDocString = ""
		} else if p.curToken.Pos.Column == 1 && p.atScript() {
			break // the script starts here
		} else {
			// Unexpected non-keyword token inside class body — surface an error.
			p.skipUnexpected(fmt.Sprintf("class %s body", className), p.atBodyResyncPoint)
			pendingDocString = ""
		}
	}

	p.handOver(pendingDocString)

	classDef.SpanVal = MakeSpan(startPos, p.curToken.Pos)
	return classDef
}

// parseTraitDefBody parses the body of a trait definition after the trait name.
// Expects: trait followed by indented body with methods
func (p *Parser) parseTraitDefBody(traitName string, startPos Position) *TraitDef {
	p.nextToken() // consume "trait"

	traitDef := &TraitDef{
		SpanVal: MakeSpan(startPos, p.curToken.Pos),
		Name:    traitName,
	}

	// Parse trait body: method definitions
	var pendingDocString string
	for !p.curTokenIs(TokenEOF) {
		// Check if we've reached another top-level definition
		if p.curTokenIs(TokenIdentifier) && (p.peekTokenIs(TokenKeyword) || p.peekTokenIs(TokenIdentifier)) {
			if p.peekToken.Literal == "subclass:" || p.peekToken.Literal == "trait" || p.peekToken.Literal == "protocol" {
				break
			}
		}

		// Capture docstrings for the next method definition
		if p.curTokenIs(TokenDocstring) {
			pendingDocString = p.curToken.Literal
			p.nextToken()
			continue
		}

		if p.curTokenIs(TokenKeyword) {
			keyword := p.curToken.Literal
			switch keyword {
			case "method:":
				method := p.parseMethodInBrackets(false)
				if method != nil {
					method.DocString = pendingDocString
					traitDef.Methods = append(traitDef.Methods, method)
				}
				pendingDocString = ""

			case "requires:":
				// Parse required method selectors (identifiers, symbols, or
				// binary operators like `<`)
				p.nextToken() // consume "requires:"
				for p.curTokenIs(TokenSymbol) || p.curTokenIs(TokenIdentifier) || p.curTokenIs(TokenBinarySelector) {
					traitDef.Requires = append(traitDef.Requires, p.curToken.Literal)
					p.nextToken()
				}
				traitDef.DocString, pendingDocString = cmp.Or(traitDef.DocString, pendingDocString), ""

			default:
				// Unknown keyword inside trait body — surface an error.
				p.skipUnexpected(fmt.Sprintf("trait %s body", traitName), p.atBodyResyncPoint)
				pendingDocString = ""
			}
		} else if p.curToken.Pos.Column == 1 && p.atScript() {
			break // the script starts here
		} else {
			// Unexpected non-keyword token inside trait body — surface an error.
			p.skipUnexpected(fmt.Sprintf("trait %s body", traitName), p.atBodyResyncPoint)
			pendingDocString = ""
		}
	}

	p.handOver(pendingDocString)

	traitDef.SpanVal = MakeSpan(startPos, p.curToken.Pos)
	return traitDef
}

// parseInstanceVars parses instance variable declarations.
// Format: instanceVars: name1 name2 name3
// OR:     instanceVars: name1 <Type1> name2 name3 <Type3>
// OR:     instanceVariables: 'name1 name2 name3'
func (p *Parser) parseInstanceVars() ([]string, []*TypeExpr) {
	p.nextToken() // consume "instanceVars:" or "instanceVariables:"

	var vars []string
	var varTypes []*TypeExpr

	// Handle string literal format: instanceVariables: 'var1 var2 var3'
	if p.curTokenIs(TokenString) {
		str := p.curToken.Literal
		p.nextToken()
		// Split the string by whitespace to get variable names
		for _, v := range strings.Fields(str) {
			if v != "" {
				vars = append(vars, v)
				varTypes = append(varTypes, nil)
			}
		}
		return vars, varTypes
	}

	// Handle identifier format: instanceVars: var1 var2 var3
	for p.curTokenIs(TokenIdentifier) && !p.endsNames() {
		vars = append(vars, p.curToken.Literal)
		p.nextToken()
		if p.curTokenIs(TokenBinarySelector) && p.curToken.Literal == "<" {
			varTypes = append(varTypes, p.parseTypeExpr())
		} else {
			varTypes = append(varTypes, nil)
		}
	}

	return vars, varTypes
}

// endsNames reports whether the current identifier is not another name in a list
// of variables, but starts `class method:`, the next definition or the script.
func (p *Parser) endsNames() bool {
	if p.curToken.Pos.Column == 1 {
		return true
	}
	switch p.peekToken.Literal {
	case "method:":
		return p.curToken.Literal == "class" && p.peekTokenIs(TokenKeyword)
	case "subclass:":
		return p.peekTokenIs(TokenKeyword)
	case "trait", "protocol":
		return p.peekTokenIs(TokenIdentifier) && unicode.IsUpper([]rune(p.curToken.Literal)[0])
	}
	return false
}

// parseClassVars parses class variable declarations.
// Format: classVars: name1 name2 name3   OR   classVars: 'name1 name2 name3'
func (p *Parser) parseClassVars() []string {
	p.nextToken() // consume "classVars:" or "classVariables:"

	var vars []string

	// String literal form: classVars: 'a b c'
	if p.curTokenIs(TokenString) {
		str := p.curToken.Literal
		p.nextToken()
		for _, v := range strings.Fields(str) {
			if v != "" {
				vars = append(vars, v)
			}
		}
		return vars
	}

	// Identifier list form: classVars: a b c
	for p.curTokenIs(TokenIdentifier) && !p.endsNames() {
		vars = append(vars, p.curToken.Literal)
		p.nextToken()
	}

	return vars
}

// parseMethodInBrackets parses a method definition with selector and body in brackets.
// Format: method: selector [body] or classMethod: selector [body]
func (p *Parser) parseMethodInBrackets(isClassMethod bool) *MethodDef {
	startPos := p.curToken.Pos
	sourceStart := p.curToken.Pos.Offset // capture start offset for source text
	p.nextToken()                        // consume "method:" or "classMethod:"

	// Parse method signature
	selector, params, paramTypes := p.parseMethodSignature()
	if selector == "" {
		return nil
	}

	// Parse optional return type annotation: ^<Type> (before the opening bracket)
	var returnType *TypeExpr
	if p.curTokenIs(TokenCaret) && p.peekTokenIs(TokenBinarySelector) && p.peekToken.Literal == "<" {
		p.nextToken() // consume ^
		returnType = p.parseTypeExpr()
	}

	// Parse optional effect annotations: ! <Effect> or ! <Effect, Effect>
	effects := p.parseEffectAnnotations()

	// Expect opening bracket
	if !p.curTokenIs(TokenLBracket) {
		p.errorf("expected '[' after method signature")
		return nil
	}
	p.nextToken() // consume [

	// Check for <primitive> annotation (docstring-only stub)
	if p.curTokenIs(TokenBinarySelector) && p.curToken.Literal == "<" &&
		p.peekTokenIs(TokenIdentifier) && p.peekToken.Literal == "primitive" {
		p.nextToken() // consume <
		p.nextToken() // consume primitive
		if !p.curTokenIs(TokenBinarySelector) || p.curToken.Literal != ">" {
			p.errorf("expected '>' after 'primitive'")
			return nil
		}
		p.nextToken() // consume >
		if !p.expect(TokenRBracket) {
			return nil
		}
		// Capture source text
		sourceEnd := p.curToken.Pos.Offset
		var sourceText string
		if sourceEnd > sourceStart && sourceEnd <= len(p.input) {
			sourceText = strings.TrimSpace(p.input[sourceStart:sourceEnd])
		}
		return &MethodDef{
			SpanVal:         MakeSpan(startPos, p.curToken.Pos),
			Selector:        selector,
			Parameters:      params,
			IsPrimitiveStub: true,
			SourceText:      sourceText,
			ParamTypes:      paramTypes,
			ReturnType:      returnType,
			Effects:         effects,
		}
	}

	// Parse temporaries (| temp1 temp2 |)
	var temps []string
	var tempTypes []*TypeExpr
	if p.curTokenIs(TokenBar) {
		temps, tempTypes = p.parseTemporaries()
	}

	// Parse statements until ]
	stmts := p.parseStatementsUntilBracket()

	// Expect closing bracket
	if !p.expect(TokenRBracket) {
		return nil
	}

	// Capture original source text for fileOut support
	sourceEnd := p.curToken.Pos.Offset
	var sourceText string
	if sourceEnd > sourceStart && sourceEnd <= len(p.input) {
		sourceText = strings.TrimSpace(p.input[sourceStart:sourceEnd])
	}

	return &MethodDef{
		SpanVal:    MakeSpan(startPos, p.curToken.Pos),
		Selector:   selector,
		Parameters: params,
		Temps:      temps,
		Statements: stmts,
		SourceText: sourceText,
		ParamTypes: paramTypes,
		TempTypes:  tempTypes,
		ReturnType: returnType,
		Effects:    effects,
	}
}

// parseStatementsUntilBracket parses statements until a closing bracket is found.
func (p *Parser) parseStatementsUntilBracket() []Stmt {
	var stmts []Stmt

	for !p.curTokenIs(TokenEOF) && !p.curTokenIs(TokenRBracket) {
		stmt := p.ParseStatement()
		if stmt != nil {
			stmts = append(stmts, stmt)
		}

		// Consume period if present
		if p.curTokenIs(TokenPeriod) {
			p.nextToken()
		} else if !p.curTokenIs(TokenRBracket) && !p.curTokenIs(TokenEOF) {
			// No period and not at end - could be last statement
			break
		}
	}

	return stmts
}

// ---------------------------------------------------------------------------
// Protocol parsing
// ---------------------------------------------------------------------------

// parseProtocolDefBody parses the body of a protocol definition after the protocol name.
// Expects: protocol followed by entries (message signatures and includes)
func (p *Parser) parseProtocolDefBody(protocolName string, startPos Position) *ProtocolDef {
	p.nextToken() // consume "protocol"

	protDef := &ProtocolDef{
		SpanVal: MakeSpan(startPos, p.curToken.Pos),
		Name:    protocolName,
	}

	// Parse protocol body: message signatures and includes
	var pendingDocString string
	for !p.curTokenIs(TokenEOF) {
		// Check if we've reached another top-level definition
		if p.curTokenIs(TokenIdentifier) && (p.peekTokenIs(TokenKeyword) || p.peekTokenIs(TokenIdentifier)) {
			if p.peekToken.Literal == "subclass:" || p.peekToken.Literal == "trait" || p.peekToken.Literal == "protocol" {
				break
			}
		}

		if p.curToken.Pos.Column == 1 && p.atScript() {
			break // the script starts here
		}

		// A docstring is of the protocol, unless the next definition follows it
		if p.curTokenIs(TokenDocstring) {
			pendingDocString = p.curToken.Literal
			p.nextToken()
			continue
		}
		protDef.DocString, pendingDocString = cmp.Or(protDef.DocString, pendingDocString), ""

		// includes: OtherProtocol
		if p.curTokenIs(TokenKeyword) && p.curToken.Literal == "includes:" {
			p.nextToken() // consume "includes:"
			if p.curTokenIs(TokenIdentifier) {
				protDef.Includes = append(protDef.Includes, p.curToken.Literal)
				p.nextToken()
			}
			if p.curTokenIs(TokenPeriod) {
				p.nextToken()
			}
			continue
		}

		// Parse protocol entry: selector with optional param types and return type
		entry := p.parseProtocolEntry()
		if entry != nil {
			protDef.Entries = append(protDef.Entries, entry)
		} else {
			// Skip unrecognized tokens to avoid infinite loop
			p.nextToken()
		}
	}

	if p.curTokenIs(TokenEOF) && protDef.DocString == "" {
		protDef.DocString = pendingDocString
	} else {
		p.handOver(pendingDocString)
	}

	protDef.SpanVal = MakeSpan(startPos, p.curToken.Pos)
	return protDef
}

// parseProtocolEntry parses a single protocol entry like "at: <Integer> put: <Object> ^<Object>."
func (p *Parser) parseProtocolEntry() *ProtocolEntry {
	startPos := p.curToken.Pos
	entry := &ProtocolEntry{SpanVal: MakeSpan(startPos, p.curToken.Pos)}

	switch {
	case p.curTokenIs(TokenIdentifier):
		// Unary entry: "size ^<Integer>."
		entry.Selector = p.curToken.Literal
		p.nextToken()

	case p.curTokenIs(TokenBinarySelector) && p.curToken.Literal != "<":
		// Binary entry: "+ <Number> ^<Number>."
		entry.Selector = p.curToken.Literal
		p.nextToken()
		if p.curTokenIs(TokenBinarySelector) && p.curToken.Literal == "<" {
			entry.ParamTypes = append(entry.ParamTypes, p.parseTypeExpr())
		}

	case p.curTokenIs(TokenKeyword):
		// Keyword entry: "at: <Integer> put: <Object> ^<Object>."
		var selector strings.Builder
		for p.curTokenIs(TokenKeyword) {
			selector.WriteString(p.curToken.Literal)
			p.nextToken()
			if p.curTokenIs(TokenBinarySelector) && p.curToken.Literal == "<" {
				entry.ParamTypes = append(entry.ParamTypes, p.parseTypeExpr())
			} else {
				entry.ParamTypes = append(entry.ParamTypes, nil)
			}
		}
		entry.Selector = selector.String()

	default:
		return nil
	}

	// Parse optional return type: ^<Type>
	if p.curTokenIs(TokenCaret) {
		p.nextToken() // consume ^
		if p.curTokenIs(TokenBinarySelector) && p.curToken.Literal == "<" {
			entry.ReturnType = p.parseTypeExpr()
		}
	}

	// Parse optional effect annotations: ! <Effect>
	entry.Effects = p.parseEffectAnnotations()

	// Consume trailing period
	if p.curTokenIs(TokenPeriod) {
		p.nextToken()
	}

	entry.SpanVal = MakeSpan(startPos, p.curToken.Pos)
	return entry
}
