package format

import (
	"slices"
	"strings"

	"github.com/chazu/maggie/compiler"
)

// A body is laid out by its tokens: they, the comments and the line breaks stay
// as they were written. What changes is the indentation, the spaces between
// tokens, how many blank lines there are, and a period with nothing after it.

// piece is a token or a comment.
type piece struct {
	typ        compiler.TokenType
	comment    bool
	text       string
	start, end int
	lines      int  // how many lines end between it and the piece before
	spaced     bool // whether anything is between it and the piece before
}

// pieces splits a source text.
func pieces(source string, comments []compiler.Comment) []piece {
	var out []piece
	for _, c := range comments {
		end := c.Pos.Offset + len(c.Text) + 2
		if c.Style == compiler.HashComment {
			end = len(source)
			if n := strings.IndexByte(source[c.Pos.Offset:], '\n'); n >= 0 {
				end = c.Pos.Offset + n
			}
		}
		out = append(out, piece{comment: true, start: c.Pos.Offset, end: end})
	}
	lexer := compiler.NewLexer(source)
	for t := lexer.NextToken(); t.Type != compiler.TokenEOF; t = lexer.NextToken() {
		out = append(out, piece{typ: t.Type, start: t.Pos.Offset, end: lexer.Offset()})
	}
	slices.SortFunc(out, func(a, b piece) int { return a.start - b.start })
	last := 0
	for i := range out {
		p := &out[i]
		p.text = source[p.start:p.end]
		if p.comment {
			p.text = strings.TrimRight(p.text, " \t\r")
		}
		p.lines = strings.Count(source[last:p.start], "\n")
		p.spaced = p.start > last
		last = p.end
	}
	return out
}

func (p piece) is(types ...compiler.TokenType) bool {
	return !p.comment && slices.Contains(types, p.typ)
}

func (p piece) opens() bool {
	return p.is(compiler.TokenLParen, compiler.TokenLBracket, compiler.TokenLBrace,
		compiler.TokenHashLParen, compiler.TokenHashLBracket, compiler.TokenHashLBrace)
}

func (p piece) closes() bool {
	return p.is(compiler.TokenRParen, compiler.TokenRBracket, compiler.TokenRBrace)
}

// bodyOf answers the tokens between two offsets, and the comments before the end
// that are not written yet.
func (f *formatter) bodyOf(start, end int) []piece {
	var out []piece
	for _, p := range f.pieces {
		if p.start < end && (p.comment && p.start >= f.nextComment() || !p.comment && p.start >= start) {
			out = append(out, p)
		}
	}
	for f.nextComment() < end {
		f.cursor++
	}
	return out
}

// nextComment answers where the first comment starts that is not written yet.
func (f *formatter) nextComment() int {
	if f.cursor < len(f.comments) {
		return f.comments[f.cursor].Pos.Offset
	}
	return len(f.source)
}

// formatMethodBody writes a method from its bracket on.
func (f *formatter) formatMethodBody(method *compiler.MethodDef, indent int) {
	open := slices.IndexFunc(f.pieces, func(p piece) bool {
		return p.start >= method.Span().Start.Offset && p.is(compiler.TokenLBracket)
	})
	end, depth := open, 0
	for ; ; end++ {
		if f.pieces[end].opens() {
			depth++
		} else if f.pieces[end].closes() {
			if depth--; depth == 0 {
				break
			}
		}
	}
	early := f.bodyOf(method.Span().Start.Offset, f.pieces[open].start) // comments in the header
	early = slices.DeleteFunc(early, func(p piece) bool { return !p.comment })
	body := append(early, f.bodyOf(f.pieces[open].end, f.pieces[end].start)...)

	switch {
	case len(body) == 0:
		f.writeln(" [ ]")
	case len(early) == 0 && !strings.Contains(f.source[f.pieces[open].end:f.pieces[end].start], "\n"):
		f.write(" [ ")
		f.formatPieces(body, 0)
		f.writeln(" ]")
	default:
		f.writeln(" [")
		f.writeNIndent(indent + 2)
		f.formatPieces(body, indent+2)
		f.newline()
		f.writeNIndent(indent)
		f.writeln("]")
	}
}

// nesting is a bracket that is open, or the body itself.
type nesting struct {
	indent int  // of the line that it opened on
	array  bool // a literal array
	paren  bool
	fresh  bool // whether a statement starts here
	params bool // whether these are the parameters of a block
	temps  bool // whether these are temporary variables
	start  int  // the indentation of the line that the statement started on
}

// formatPieces writes statements, from where the first starts to where the last
// ends.
func (f *formatter) formatPieces(pieces []piece, indent int) {
	in := []nesting{{indent: indent - 1, fresh: true, start: indent}}
	line := indent
	var last piece
	for i, p := range pieces {
		top := &in[len(in)-1]
		next := i + 1
		for next < len(pieces) && pieces[next].comment {
			next++
		}
		ends := next == len(pieces) || pieces[next].closes()
		if p.is(compiler.TokenPeriod) && !top.array && (ends || pieces[next].is(compiler.TokenPeriod)) {
			if i+1 < len(pieces) {
				pieces[i+1].lines += p.lines
			}
			continue
		}

		switch {
		case i == 0:
		case p.lines > 0:
			if p.lines > 1 && !p.closes() && !last.opens() {
				f.newline()
			}
			f.newline()
			switch {
			case p.closes():
				line = top.indent
			case top.fresh || top.array || p.comment && ends:
				line = top.indent + 1
			default:
				line = top.start + 2
			}
			f.writeNIndent(line)
		case spaceBetween(last, p, *top):
			f.write(" ")
		}
		f.write(p.text)
		last = p
		if p.comment {
			continue
		}

		if top.fresh && !top.params && !top.temps {
			top.start = line
		}
		switch {
		case p.opens():
			top.fresh = false
			array := top.array || p.is(compiler.TokenHashLParen, compiler.TokenHashLBracket)
			paren := p.is(compiler.TokenLParen)
			in = append(in, nesting{indent: line, array: array, paren: paren, fresh: !array && !paren, start: line})
		case p.closes():
			if len(in) > 1 {
				in = in[:len(in)-1]
			}
		case p.is(compiler.TokenBar) && (top.params || top.temps):
			top.params, top.temps = false, false
		case top.params || top.temps:
		case p.is(compiler.TokenColon) && top.fresh:
			top.params = true
		case p.is(compiler.TokenBar) && top.fresh:
			top.temps = true
		default:
			top.fresh = p.is(compiler.TokenPeriod)
		}
	}
}

// spaceBetween answers whether a space is between two pieces on a line.
func spaceBetween(a, b piece, in nesting) bool {
	switch {
	case a.comment || b.comment:
		return true
	case a.opens() || b.closes():
		return false
	case in.array:
		return b.spaced // at:put: is one symbol, at: put: are two
	case in.temps && (a.text == "<" || b.text == ">"):
		return false // x <Integer>
	case b.is(compiler.TokenPeriod, compiler.TokenSemicolon), a.is(compiler.TokenCaret, compiler.TokenColon):
		return false
	case b.is(compiler.TokenBinarySelector) && b.text == ",":
		// #+, would be another symbol
		end := rune(a.text[len(a.text)-1])
		return a.is(compiler.TokenSymbol) && compiler.IsBinaryChar(end)
	}
	return true
}
