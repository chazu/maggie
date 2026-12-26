package compiler

import (
	"fmt"
	"strconv"
	"strings"
	"unicode"
	"unicode/utf8"
)

// ---------------------------------------------------------------------------
// Lexer: Tokenizer for Smalltalk syntax
// ---------------------------------------------------------------------------

// Lexer tokenizes Smalltalk source code.
type Lexer struct {
	input     string
	pos       int  // current position in input
	readPos   int  // reading position (after current char)
	ch        rune // current character
	line      int  // current line (1-based)
	col       int  // current column (1-based; 0 at a newline)
	lineStart int  // offset of current line start

	// comments collected during skipWhitespaceAndComments. They are not
	// emitted as tokens (so the parser is unaffected), but accumulate
	// for later retrieval by Comments(). The formatter uses these to
	// re-emit comments at the correct positions.
	comments []Comment
	// sawBlankLineBeforeNext is set when at least one blank line was
	// encountered while skipping whitespace; the next collected comment
	// records it via PrecededByBlankLine.
	sawBlankLineBeforeNext bool
	// pendingError holds a lexical error detected while skipping
	// whitespace/comments (e.g. an unterminated "..." comment runs to EOF).
	// Such conditions cannot return a token from skipWhitespaceAndComments, so
	// they are stashed here and surfaced as a TokenError on the next NextToken.
	pendingError string
	pendingPos   Position
}

// Comments returns all comments encountered so far, in source order.
func (l *Lexer) Comments() []Comment {
	return l.comments
}

// Offset returns where the last token ended.
func (l *Lexer) Offset() int { return l.pos }

// NewLexer creates a new lexer for the given input.
func NewLexer(input string) *Lexer {
	l := &Lexer{
		input: input,
		line:  1,
	}
	l.readChar()
	return l
}

// readChar reads the next character.
func (l *Lexer) readChar() {
	if l.readPos >= len(l.input) {
		l.ch = 0          // EOF
		l.pos = l.readPos // Update pos even at EOF
	} else {
		r, size := utf8.DecodeRuneInString(l.input[l.readPos:])
		l.ch = r
		l.pos = l.readPos
		l.readPos += size

		// Track line/column
		if r == '\n' {
			l.line++
			l.col = 0
			l.lineStart = l.readPos
		} else {
			l.col++
		}
	}
}

// peekChar returns the next character without consuming it.
func (l *Lexer) peekChar() rune {
	if l.readPos >= len(l.input) {
		return 0
	}
	r, _ := utf8.DecodeRuneInString(l.input[l.readPos:])
	return r
}

// position returns the current position.
func (l *Lexer) position() Position {
	return Position{
		Offset: l.pos,
		Line:   l.line,
		Column: max(l.col, 1),
	}
}

// NextToken returns the next token.
func (l *Lexer) NextToken() Token {
	l.skipWhitespaceAndComments()

	if l.pendingError != "" {
		tok := Token{Type: TokenError, Literal: l.pendingError, Pos: l.pendingPos}
		l.pendingError = ""
		return tok
	}

	pos := l.position()

	switch {
	case l.ch == 0:
		return Token{Type: TokenEOF, Literal: "", Pos: pos}

	case l.ch == '(':
		l.readChar()
		return Token{Type: TokenLParen, Literal: "(", Pos: pos}

	case l.ch == ')':
		l.readChar()
		return Token{Type: TokenRParen, Literal: ")", Pos: pos}

	case l.ch == '[':
		l.readChar()
		return Token{Type: TokenLBracket, Literal: "[", Pos: pos}

	case l.ch == ']':
		l.readChar()
		return Token{Type: TokenRBracket, Literal: "]", Pos: pos}

	case l.ch == '{':
		l.readChar()
		return Token{Type: TokenLBrace, Literal: "{", Pos: pos}

	case l.ch == '}':
		l.readChar()
		return Token{Type: TokenRBrace, Literal: "}", Pos: pos}

	case l.ch == '^':
		l.readChar()
		return Token{Type: TokenCaret, Literal: "^", Pos: pos}

	case l.ch == '.':
		l.readChar()
		return Token{Type: TokenPeriod, Literal: ".", Pos: pos}

	case l.ch == ';':
		l.readChar()
		return Token{Type: TokenSemicolon, Literal: ";", Pos: pos}

	case l.ch == ':':
		l.readChar()
		if l.ch == '=' {
			l.readChar()
			return Token{Type: TokenAssign, Literal: ":=", Pos: pos}
		}
		return Token{Type: TokenColon, Literal: ":", Pos: pos}

	case l.ch == '|':
		l.readChar()
		return Token{Type: TokenBar, Literal: "|", Pos: pos}

	case l.ch == '"' && l.readPos < len(l.input) && l.input[l.readPos] == '"' &&
		l.readPos+1 < len(l.input) && l.input[l.readPos+1] == '"':
		return l.readDocstring(pos)

	case l.ch == '#':
		return l.readHashToken(pos)

	case l.ch == '\'':
		return l.readString(pos)

	case l.ch == '$':
		return l.readCharacter(pos)

	case isDigit(l.ch):
		return l.readNumber(pos)

	case l.ch == '-' && isDigit(l.peekChar()):
		return l.readNumber(pos)

	case isLetter(l.ch) || l.ch == '_':
		return l.readIdentifierOrKeyword(pos)

	case IsBinaryChar(l.ch):
		return l.readBinarySelector(pos)

	default:
		ch := l.ch
		l.readChar()
		return Token{Type: TokenError, Literal: fmt.Sprintf("unexpected character: %c", ch), Pos: pos}
	}
}

// skipWhitespaceAndComments skips whitespace and comments. Comments are
// recorded into l.comments (with blank-line context) so the formatter can
// re-emit them later; the token stream itself is unaffected.
func (l *Lexer) skipWhitespaceAndComments() {
	for {
		// Skip whitespace, tracking whether a blank line appeared.
		newlineCount := 0
		for l.ch == ' ' || l.ch == '\t' || l.ch == '\n' || l.ch == '\r' {
			if l.ch == '\n' {
				newlineCount++
			}
			l.readChar()
		}
		if newlineCount >= 2 {
			l.sawBlankLineBeforeNext = true
		}

		// Smalltalk-style comments: "..."
		// But NOT triple-quote docstrings: """..."""
		if l.ch == '"' {
			// Peek ahead to check for triple-quote docstring
			if l.readPos < len(l.input) && l.input[l.readPos] == '"' &&
				l.readPos+1 < len(l.input) && l.input[l.readPos+1] == '"' {
				// This is """, break out and let NextToken handle it
				break
			}
			startPos := l.position()
			l.readChar() // consume opening "
			textStart := l.pos
			for l.ch != '"' && l.ch != 0 {
				l.readChar()
			}
			textEnd := l.pos
			if l.ch == '"' {
				l.readChar()
			} else {
				// Reached EOF without a closing quote: record an error so the
				// rest of the input is not silently swallowed (which made the
				// method body vanish and compile to an implicit ^self).
				if l.pendingError == "" {
					l.pendingError = "unterminated comment"
					l.pendingPos = startPos
				}
			}
			l.recordComment(Comment{
				Pos:                 startPos,
				Text:                l.input[textStart:textEnd],
				Style:               SmalltalkComment,
				PrecededByBlankLine: l.sawBlankLineBeforeNext,
			})
			l.sawBlankLineBeforeNext = false
			continue
		}

		// Hash comments: # followed by space/tab/newline/EOF
		// (not symbols like #foo, arrays #(, or quoted symbols #')
		if l.ch == '#' {
			peek := l.peekChar()
			if peek == ' ' || peek == '\t' || peek == '\n' || peek == '\r' || peek == 0 {
				startPos := l.position()
				l.readChar() // consume #
				// Skip the single delimiter space if present so the recorded
				// text matches the convention of "# foo" -> "foo".
				if l.ch == ' ' || l.ch == '\t' {
					l.readChar()
				}
				textStart := l.pos
				for l.ch != '\n' && l.ch != 0 {
					l.readChar()
				}
				textEnd := l.pos
				l.recordComment(Comment{
					Pos:                 startPos,
					Text:                l.input[textStart:textEnd],
					Style:               HashComment,
					PrecededByBlankLine: l.sawBlankLineBeforeNext,
				})
				l.sawBlankLineBeforeNext = false
				continue
			}
		}

		// Real token coming next — clear the pending blank-line marker so
		// it does not erroneously attach to a future comment many tokens away.
		l.sawBlankLineBeforeNext = false
		break
	}
}

// recordComment appends a comment to the lexer's comment buffer.
func (l *Lexer) recordComment(c Comment) {
	l.comments = append(l.comments, c)
}

// readHashToken reads a token starting with #.
func (l *Lexer) readHashToken(pos Position) Token {
	l.readChar() // consume #

	switch {
	case l.ch == '(':
		l.readChar()
		return Token{Type: TokenHashLParen, Literal: "#(", Pos: pos}

	case l.ch == '[':
		l.readChar()
		return Token{Type: TokenHashLBracket, Literal: "#[", Pos: pos}

	case l.ch == '{':
		l.readChar()
		return Token{Type: TokenHashLBrace, Literal: "#{", Pos: pos}

	case l.ch == '\'':
		// Quoted symbol: #'hello world'
		return l.readQuotedSymbol(pos)

	case isLetter(l.ch) || l.ch == '_':
		// Symbol: #foo or #foo:bar:
		return l.readSymbol(pos)

	case IsBinaryChar(l.ch):
		// Binary symbol: #+, #--, etc.
		start := l.pos
		for IsBinaryChar(l.ch) {
			l.readChar()
		}
		return Token{Type: TokenSymbol, Literal: l.input[start:l.pos], Pos: pos}

	default:
		return Token{Type: TokenHash, Literal: "#", Pos: pos}
	}
}

// readSymbol reads a symbol starting with a letter.
func (l *Lexer) readSymbol(pos Position) Token {
	var sb strings.Builder

	// Read identifier parts and colons
	for {
		// Read identifier part
		for isLetter(l.ch) || isDigit(l.ch) || l.ch == '_' {
			sb.WriteRune(l.ch)
			l.readChar()
		}

		// Check for colon (keyword symbol)
		if l.ch == ':' {
			sb.WriteRune(':')
			l.readChar()
			// Continue if more identifier follows
			if isLetter(l.ch) || l.ch == '_' {
				continue
			}
		}
		break
	}

	return Token{Type: TokenSymbol, Literal: sb.String(), Pos: pos}
}

// readQuotedSymbol reads a quoted symbol #'...'.
func (l *Lexer) readQuotedSymbol(pos Position) Token {
	l.readChar() // consume opening '

	var sb strings.Builder
	for l.ch != 0 {
		if l.ch == '\'' {
			if l.peekChar() == '\'' {
				// Escaped quote
				sb.WriteRune('\'')
				l.readChar() // consume first '
				l.readChar() // consume second '
				continue
			}
			// End of symbol
			break
		}
		sb.WriteRune(l.ch)
		l.readChar()
	}

	if l.ch != '\'' {
		// Like an unterminated string: reaching end of input must not
		// silently yield a symbol of whatever text followed the quote.
		return Token{Type: TokenError, Literal: "unterminated quoted symbol", Pos: pos}
	}
	l.readChar() // consume closing '

	return Token{Type: TokenSymbol, Literal: sb.String(), Pos: pos}
}

// readDocstring reads a triple-quoted docstring literal: """..."""
func (l *Lexer) readDocstring(pos Position) Token {
	// Consume opening """
	l.readChar() // first "
	l.readChar() // second "
	l.readChar() // third "

	var sb strings.Builder
	for l.ch != 0 {
		// Check for closing """
		if l.ch == '"' && l.readPos < len(l.input) && l.input[l.readPos] == '"' &&
			l.readPos+1 < len(l.input) && l.input[l.readPos+1] == '"' {
			// Found closing """
			l.readChar() // first "
			l.readChar() // second "
			l.readChar() // third "
			return Token{Type: TokenDocstring, Literal: dedentDocstring(sb.String()), Pos: pos}
		}
		sb.WriteRune(l.ch)
		l.readChar()
	}

	return Token{Type: TokenError, Literal: "unterminated docstring", Pos: pos}
}

// dedentDocstring strips common leading whitespace from a docstring.
func dedentDocstring(s string) string {
	lines := strings.Split(s, "\n")

	// Find minimum indentation across non-empty lines (skip first line which is on same line as """)
	minIndent := -1
	for i, line := range lines {
		if i == 0 {
			continue
		}
		trimmed := strings.TrimLeft(line, " \t")
		if trimmed == "" {
			continue
		}
		indent := len(line) - len(trimmed)
		if minIndent == -1 || indent < minIndent {
			minIndent = indent
		}
	}

	if minIndent <= 0 {
		// Strip leading/trailing newlines
		return strings.TrimSpace(s)
	}

	// Strip common indent from all lines except first
	for i := 1; i < len(lines); i++ {
		if len(lines[i]) >= minIndent {
			lines[i] = lines[i][minIndent:]
		}
	}

	result := strings.Join(lines, "\n")
	return strings.TrimSpace(result)
}

// readString reads a string literal.
func (l *Lexer) readString(pos Position) Token {
	l.readChar() // consume opening '

	var sb strings.Builder
	for l.ch != 0 {
		if l.ch == '\'' {
			if l.peekChar() == '\'' {
				// Escaped quote
				sb.WriteRune('\'')
				l.readChar() // consume first '
				l.readChar() // consume second '
				continue
			}
			// End of string
			break
		}
		sb.WriteRune(l.ch)
		l.readChar()
	}

	if l.ch == '\'' {
		l.readChar() // consume closing '
	} else {
		return Token{Type: TokenError, Literal: "unterminated string", Pos: pos}
	}

	return Token{Type: TokenString, Literal: sb.String(), Pos: pos}
}

// readCharacter reads a character literal.
func (l *Lexer) readCharacter(pos Position) Token {
	l.readChar() // consume $

	if l.ch == 0 {
		return Token{Type: TokenError, Literal: "unexpected EOF in character literal", Pos: pos}
	}

	ch := l.ch
	l.readChar()

	return Token{Type: TokenCharacter, Literal: string(ch), Pos: pos}
}

// readNumber reads an integer or float literal.
func (l *Lexer) readNumber(pos Position) Token {
	start := l.pos
	isFloat := false

	// Handle negative sign
	if l.ch == '-' {
		l.readChar()
	}

	// Check for radix notation (16rFF)
	for isDigit(l.ch) {
		l.readChar()
	}

	if l.ch == 'r' {
		// Radix notation: consume the digits valid in that radix (2..36),
		// so 36rZZ lexes whole while 16rFF stays clear of a following name.
		radix, _ := strconv.Atoi(strings.TrimPrefix(l.input[start:l.pos], "-"))
		l.readChar()
		for d := radixDigitValue(l.ch); d >= 0 && d < radix; d = radixDigitValue(l.ch) {
			l.readChar()
		}
		return Token{Type: TokenInteger, Literal: l.input[start:l.pos], Pos: pos}
	}

	// Check for float
	if l.ch == '.' && isDigit(l.peekChar()) {
		isFloat = true
		l.readChar() // consume .
		for isDigit(l.ch) {
			l.readChar()
		}
	}

	// Check for exponent
	if l.ch == 'e' || l.ch == 'E' {
		isFloat = true
		l.readChar()
		if l.ch == '+' || l.ch == '-' {
			l.readChar()
		}
		for isDigit(l.ch) {
			l.readChar()
		}
	}

	if isFloat {
		return Token{Type: TokenFloat, Literal: l.input[start:l.pos], Pos: pos}
	}
	return Token{Type: TokenInteger, Literal: l.input[start:l.pos], Pos: pos}
}

// radixDigitValue returns the value of ch as a digit in radix notation
// (0-9, then A-Z / a-z for 10-35), or -1 if it is not a digit.
func radixDigitValue(ch rune) int {
	switch {
	case ch >= '0' && ch <= '9':
		return int(ch - '0')
	case ch >= 'A' && ch <= 'Z':
		return int(ch-'A') + 10
	case ch >= 'a' && ch <= 'z':
		return int(ch-'a') + 10
	}
	return -1
}

// readIdentifierOrKeyword reads an identifier or keyword.
// Also handles FQN syntax: Identifier::Identifier (e.g., Widgets::Button, A::B::C).
func (l *Lexer) readIdentifierOrKeyword(pos Position) Token {
	start := l.pos

	for isLetter(l.ch) || isDigit(l.ch) || l.ch == '_' {
		l.readChar()
	}

	// Check for namespace separator :: (FQN syntax)
	// If we see :: after an identifier, consume it and the next identifier segment.
	// Repeat for chained namespaces (A::B::C).
	for l.ch == ':' && l.peekChar() == ':' {
		l.readChar() // consume first :
		l.readChar() // consume second :
		// Read next identifier segment
		if !(isLetter(l.ch) || l.ch == '_') {
			// :: not followed by identifier — leave the consumed :: in the literal
			// and let the parser deal with the error
			break
		}
		for isLetter(l.ch) || isDigit(l.ch) || l.ch == '_' {
			l.readChar()
		}
	}

	literal := l.input[start:l.pos]

	// Check for keyword (ends with :)
	// Only if the literal does NOT contain :: (FQN names are never keywords)
	if l.ch == ':' && l.peekChar() != '=' && !strings.Contains(literal, "::") {
		l.readChar() // consume :
		return Token{Type: TokenKeyword, Literal: literal + ":", Pos: pos}
	}

	// Check for reserved word (only for non-FQN identifiers)
	if !strings.Contains(literal, "::") {
		if tokType, ok := reservedWords[literal]; ok {
			return Token{Type: tokType, Literal: literal, Pos: pos}
		}
	}

	return Token{Type: TokenIdentifier, Literal: literal, Pos: pos}
}

// readBinarySelector reads a binary selector.
func (l *Lexer) readBinarySelector(pos Position) Token {
	start := l.pos

	for IsBinaryChar(l.ch) {
		// A '-' after the first character that starts a number is that
		// number's sign, not part of the selector: `x>-1` is `x > -1` and
		// `3@-4` is `3 @ -4` (as in Pharo), not the selectors `>-` / `@-`.
		if l.ch == '-' && l.pos > start && isDigit(l.peekChar()) {
			break
		}
		l.readChar()
	}

	return Token{Type: TokenBinarySelector, Literal: l.input[start:l.pos], Pos: pos}
}

// Helper functions

func isLetter(r rune) bool {
	return unicode.IsLetter(r)
}

func isDigit(r rune) bool {
	return r >= '0' && r <= '9'
}

// Tokenize returns all tokens from the input.
func Tokenize(input string) []Token {
	l := NewLexer(input)
	var tokens []Token
	for {
		tok := l.NextToken()
		tokens = append(tokens, tok)
		if tok.Type == TokenEOF || tok.Type == TokenError {
			break
		}
	}
	return tokens
}
