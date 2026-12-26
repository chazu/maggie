package format

import (
	"errors"
	"fmt"
	"slices"
	"strings"
	"unicode"

	"github.com/chazu/maggie/compiler"
)

// ---------------------------------------------------------------------------
// mag fmt — Canonical source code formatter for Maggie
// ---------------------------------------------------------------------------

// Format parses a Maggie source string and returns canonically formatted output.
// This is the library-level entry point; it does not touch the filesystem.
func Format(source string) (string, error) {
	sf, err := compiler.ParseSourceFileFromString(source)
	if err != nil {
		return "", err
	}

	f := &formatter{
		indent:   0,
		buf:      &strings.Builder{},
		comments: sf.Comments,
		source:   source,
		pieces:   pieces(source, sf.Comments),
	}

	for _, p := range f.pieces {
		if p.is(compiler.TokenDocstring) {
			f.docStrings++
		}
	}

	f.formatSourceFile(sf)
	f.flushRemainingComments()
	if f.docStrings > 0 {
		return "", errors.New("a docstring here belongs to no definition; make it a comment, or remove it")
	}

	result := f.buf.String()
	// Ensure file ends with exactly one newline
	result = strings.TrimRight(result, "\n") + "\n"
	return result, nil
}

// formatter walks the definitions and emits canonically formatted source. What
// is inside of methods it lays out piece by piece, see body.go.
type formatter struct {
	indent int
	buf    *strings.Builder

	// Comments collected by the lexer, sorted by source position. The
	// formatter walks an AST and a comment cursor in lockstep, flushing
	// any pending comments whose positions precede the next AST node.
	comments []compiler.Comment
	cursor   int

	source string
	pieces []piece // all of the source

	docStrings int // how many are not written yet
}

// flushCommentsBefore emits all pending comments whose source position
// is strictly before pos. Comments are written at the current indent
// level, each followed by a newline. A comment that was preceded by a
// blank line in the source gets a blank line emitted before it (unless
// it is the very first thing emitted). Returns true if any comments
// were emitted.
func (f *formatter) flushCommentsBefore(pos compiler.Position) bool {
	emitted := false
	for f.cursor < len(f.comments) && f.comments[f.cursor].Pos.Offset < pos.Offset {
		c := f.comments[f.cursor]
		f.cursor++
		f.emitComment(c, false)
		emitted = true
	}
	return emitted
}

// flushRemainingComments emits any comments left after the last AST
// node has been formatted (e.g. a trailing comment at end of file).
func (f *formatter) flushRemainingComments() {
	for f.cursor < len(f.comments) {
		c := f.comments[f.cursor]
		f.cursor++
		f.emitComment(c, true)
	}
}

// emitComment writes a single comment at the current indent. If the
// comment was preceded by a blank line in the source and we have already
// emitted output, a blank line is inserted before it for paragraph-style
// preservation.
func (f *formatter) emitComment(c compiler.Comment, atFileEnd bool) {
	// Preserve a blank line above the comment if the source had one,
	// but only after we've written something (no leading blank line).
	if c.PrecededByBlankLine && f.buf.Len() > 0 && !endsWithBlankLine(f.buf) {
		f.newline()
	}

	switch c.Style {
	case compiler.SmalltalkComment:
		f.writeIndent()
		// Preserve the inner text exactly, including any continuation-line
		// alignment chosen by the author. Re-indenting risks breaking
		// hand-aligned ASCII tables, code samples, etc. inside comments.
		f.write(`"` + c.Text + `"`)
		f.newline()
	case compiler.HashComment:
		f.writeIndent()
		if c.Text == "" {
			f.write("#")
		} else {
			f.write("# " + c.Text)
		}
		f.newline()
	}
}

// endsWithBlankLine reports whether the buffer's tail is "\n\n", i.e. a
// blank line is already present at the cursor.
func endsWithBlankLine(b *strings.Builder) bool {
	s := b.String()
	n := len(s)
	return n >= 2 && s[n-1] == '\n' && s[n-2] == '\n'
}

// write appends text to the output buffer.
func (f *formatter) write(s string) {
	f.buf.WriteString(s)
}

// writeln appends text followed by a newline.
func (f *formatter) writeln(s string) {
	f.buf.WriteString(s)
	f.buf.WriteByte('\n')
}

// newline writes a blank line.
func (f *formatter) newline() {
	f.buf.WriteByte('\n')
}

// writeIndent writes the current indentation prefix (two spaces per level).
func (f *formatter) writeIndent() {
	for i := 0; i < f.indent; i++ {
		f.buf.WriteString("  ")
	}
}

// ---------------------------------------------------------------------------
// Source file formatting
// ---------------------------------------------------------------------------

func (f *formatter) formatSourceFile(sf *compiler.SourceFile) {
	needsBlank := false

	if sf.DocString != "" {
		first := slices.IndexFunc(f.pieces, func(p piece) bool { return p.is(compiler.TokenDocstring) })
		f.flushCommentsBefore(compiler.Position{Offset: f.pieces[first].start})
		f.formatDocString(sf.DocString, 0)
	}

	// Namespace declaration
	if sf.Namespace != nil {
		f.writeln(fmt.Sprintf("namespace: '%s'", sf.Namespace.Name))
		needsBlank = true
	}

	// Import declarations
	for _, imp := range sf.Imports {
		f.writeln(fmt.Sprintf("import: '%s'", imp.Path))
		needsBlank = true
	}

	// Blank line after namespace/import block
	if needsBlank {
		f.newline()
	}

	// Definitions, in the order they were written
	type definition struct {
		start compiler.Position
		write func()
	}
	var defs []definition
	for _, d := range sf.Classes {
		defs = append(defs, definition{d.Span().Start, func() { f.formatClassDef(d) }})
	}
	for _, d := range sf.Protocols {
		defs = append(defs, definition{d.Span().Start, func() { f.formatProtocolDef(d) }})
	}
	for _, d := range sf.Traits {
		defs = append(defs, definition{d.Span().Start, func() { f.formatTraitDef(d) }})
	}
	slices.SortFunc(defs, func(a, b definition) int { return a.start.Offset - b.start.Offset })
	for i, d := range defs {
		if i > 0 {
			f.newline()
		}
		if f.flushCommentsBefore(d.start) {
			f.newline()
		}
		d.write()
	}

	if sf.Script != nil {
		if len(defs) > 0 {
			f.newline()
		}
		f.formatPieces(f.bodyOf(sf.Script.Span().Start.Offset, len(f.source)), 0)
		f.newline()
	}
}

// ---------------------------------------------------------------------------
// Class definition formatting
// ---------------------------------------------------------------------------

func (f *formatter) formatClassDef(cls *compiler.ClassDef) {
	// Class docstring
	if cls.DocString != "" {
		f.formatDocString(cls.DocString, 0)
	}

	// Class header
	f.writeln(fmt.Sprintf("%s subclass: %s", cls.Name, cls.Superclass))

	// Traits
	for _, trait := range cls.Traits {
		f.writeln(fmt.Sprintf("  include: %s", trait))
	}

	// Instance variables
	if len(cls.InstanceVariables) > 0 {
		f.write("  instanceVars: ")
		for i, ivar := range cls.InstanceVariables {
			if i > 0 {
				f.write(" ")
			}
			f.write(ivar)
			if i < len(cls.InstanceVarTypes) && cls.InstanceVarTypes[i] != nil {
				f.write(" <" + cls.InstanceVarTypes[i].Name + ">")
			}
		}
		f.newline()
	}

	// Class variables
	if len(cls.ClassVariables) > 0 {
		f.writeln("  classVars: " + strings.Join(cls.ClassVariables, " "))
	}

	// Methods, in the order they were written
	methods := make(map[*compiler.MethodDef]string, len(cls.Methods)+len(cls.ClassMethods))
	for _, m := range cls.Methods {
		methods[m] = "method:"
	}
	for _, m := range cls.ClassMethods {
		methods[m] = "classMethod:"
	}
	all := append(slices.Clone(cls.Methods), cls.ClassMethods...)
	slices.SortStableFunc(all, func(a, b *compiler.MethodDef) int { return a.Span().Start.Offset - b.Span().Start.Offset })
	for _, m := range all {
		f.newline()
		f.indent = 1
		f.flushCommentsBefore(m.Span().Start)
		f.indent = 0
		f.formatMethodDef(m, methods[m], 1)
	}
}

// ---------------------------------------------------------------------------
// Trait definition formatting
// ---------------------------------------------------------------------------

func (f *formatter) formatTraitDef(trait *compiler.TraitDef) {
	// Trait docstring
	if trait.DocString != "" {
		f.formatDocString(trait.DocString, 0)
	}

	// Trait header
	f.writeln(fmt.Sprintf("%s trait", trait.Name))

	// Required methods
	if len(trait.Requires) > 0 {
		f.write("  requires: ")
		for i, req := range trait.Requires {
			if i > 0 {
				f.write(" ")
			}
			if c := req[0]; c == '_' || unicode.IsLetter(rune(c)) {
				f.write("#")
			}
			f.write(req)
		}
		f.newline()
	}

	// Methods
	for _, method := range trait.Methods {
		f.newline()
		f.indent = 1
		f.flushCommentsBefore(method.Span().Start)
		f.indent = 0
		f.formatMethodDef(method, "method:", 1)
	}
}

// ---------------------------------------------------------------------------
// Protocol definition formatting
// ---------------------------------------------------------------------------

func (f *formatter) formatProtocolDef(proto *compiler.ProtocolDef) {
	// Protocol docstring
	if proto.DocString != "" {
		f.formatDocString(proto.DocString, 0)
	}

	// Protocol header
	f.writeln(fmt.Sprintf("%s protocol", proto.Name))

	// Includes
	for _, inc := range proto.Includes {
		f.writeln(fmt.Sprintf("  includes: %s.", inc))
	}

	// Entries
	for _, entry := range proto.Entries {
		f.write("  ")
		f.write(formatProtocolEntry(entry))
		f.writeln(".")
	}
}

// formatProtocolEntry formats a single protocol entry.
func formatProtocolEntry(entry *compiler.ProtocolEntry) string {
	sel := entry.Selector
	var sig string

	if len(entry.ParamTypes) == 0 && !strings.Contains(sel, ":") {
		// Unary: "size"
		sig = sel
	} else if !strings.Contains(sel, ":") {
		// Binary: "+ <Number>"
		sig = sel
		if len(entry.ParamTypes) > 0 && entry.ParamTypes[0] != nil {
			sig += " <" + entry.ParamTypes[0].Name + ">"
		}
	} else {
		// Keyword: "at: <Integer> put: <Object>"
		keywords := splitKeywordSelector(sel)
		var parts []string
		for i, kw := range keywords {
			part := kw + ":"
			if i < len(entry.ParamTypes) && entry.ParamTypes[i] != nil {
				part += " <" + entry.ParamTypes[i].Name + ">"
			}
			parts = append(parts, part)
		}
		sig = strings.Join(parts, " ")
	}

	// Return type
	if entry.ReturnType != nil {
		sig += " ^<" + entry.ReturnType.Name + ">"
	}

	return sig + formatEffects(entry.Effects)
}

// ---------------------------------------------------------------------------
// Method definition formatting
// ---------------------------------------------------------------------------

func (f *formatter) formatMethodDef(method *compiler.MethodDef, keyword string, baseIndent int) {
	// Method docstring
	if method.DocString != "" {
		f.formatDocString(method.DocString, baseIndent)
	}

	// Method header: keyword selector [
	f.writeNIndent(baseIndent)
	f.write(keyword + " ")
	f.write(formatMethodSignature(method))

	// Handle primitive stub
	if method.IsPrimitiveStub {
		f.writeln(" [ <primitive> ]")
		return
	}

	f.formatMethodBody(method, baseIndent)
}

// formatMethodSignature produces the canonical selector with parameters.
func formatMethodSignature(method *compiler.MethodDef) string {
	sel := method.Selector
	params := method.Parameters

	var sig string

	// Unary selector (no parameters)
	if len(params) == 0 {
		sig = sel
	} else if len(params) == 1 && !strings.Contains(sel, ":") {
		// Binary selector (one parameter)
		p := params[0]
		if len(method.ParamTypes) > 0 && method.ParamTypes[0] != nil {
			p += " <" + method.ParamTypes[0].Name + ">"
		}
		sig = sel + " " + p
	} else {
		// Keyword selector: split by ":" to pair keywords with parameters
		keywords := splitKeywordSelector(sel)
		var parts []string
		for i, kw := range keywords {
			if i < len(params) {
				p := params[i]
				if i < len(method.ParamTypes) && method.ParamTypes[i] != nil {
					p += " <" + method.ParamTypes[i].Name + ">"
				}
				parts = append(parts, kw+": "+p)
			} else {
				parts = append(parts, kw+":")
			}
		}
		sig = strings.Join(parts, " ")
	}

	// Append return type annotation
	if method.ReturnType != nil {
		sig += " ^<" + method.ReturnType.Name + ">"
	}

	return sig + formatEffects(method.Effects)
}

func formatEffects(effects []*compiler.TypeExpr) string {
	var names []string
	for _, eff := range effects {
		if eff != nil {
			names = append(names, eff.Name)
		}
	}
	if len(names) == 0 {
		return ""
	}
	return " ! <" + strings.Join(names, ", ") + ">"
}

// splitKeywordSelector splits "at:put:" into ["at", "put"].
func splitKeywordSelector(sel string) []string {
	parts := strings.Split(sel, ":")
	// Remove trailing empty string from "at:put:" -> ["at", "put", ""]
	var result []string
	for _, p := range parts {
		if p != "" {
			result = append(result, p)
		}
	}
	return result
}

// writeNIndent writes n levels of indentation.
func (f *formatter) writeNIndent(n int) {
	for i := 0; i < n; i++ {
		f.buf.WriteString("  ")
	}
}

// ---------------------------------------------------------------------------
// Docstring formatting
// ---------------------------------------------------------------------------

func (f *formatter) formatDocString(doc string, indentLevel int) {
	f.docStrings--
	f.writeNIndent(indentLevel)
	if line := `"""` + doc + `"""`; !strings.Contains(doc, "\n") && strings.Contains(f.source, line) {
		f.writeln(line)
		return
	}
	f.writeln(`"""`)

	lines := strings.Split(doc, "\n")
	for _, line := range lines {
		if strings.TrimSpace(line) == "" {
			f.newline()
		} else {
			f.writeNIndent(indentLevel)
			f.writeln(line)
		}
	}

	f.writeNIndent(indentLevel)
	f.writeln(`"""`)
}
