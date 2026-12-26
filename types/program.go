package types

import (
	"io/fs"
	"slices"
	"strings"
	"sync"
	"unicode"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/lib"
)

// program is every class and trait the checker knows the source of: the
// library, and the files being checked. It answers which methods a message can
// reach.
type program struct {
	classes      map[string]*classInfo         // by qualified name; traits too
	added        map[*compiler.SourceFile]bool // whether it is of the library
	implementors map[string][]*methodInfo      // by selector, both sides; nil if out of date
	undescribed  func(selector string) bool    // whether some class has a method for it that no source describes
	mentioned    map[string]bool               // the names that the program uses; those of the library do not count
	analyzed     bool                          // whether methodInfo.effects are up to date
}

// classInfo is a class or a trait.
type classInfo struct {
	name      string
	super     string
	namespace string
	imports   []string
	traits    []string
	instVars  []string
	varTypes  []*compiler.TypeExpr // of instVars; nil for those without one
	isTrait   bool
	methods   [2]map[string]*methodInfo // instance side, class side
	subs      []*classInfo              // direct subclasses; of a trait, the classes that include it
}

// methodInfo is a method, and what is known of its effects.
type methodInfo struct {
	owner     *classInfo
	classSide bool
	library   bool // it came with this program
	trusted   bool // what it does not declare, it does not do

	// Where it is written, which can be apart from the definition of its class
	namespace string
	imports   []string

	def     *compiler.MethodDef
	sends   []send                    // what the body does; see analyze
	effects [effectCount]*effectCause // for a method that declares none, those that were found
}

func (m *methodInfo) String() string {
	if m.classSide {
		return ClassSideName(m.owner.name) + ">>" + m.def.Selector
	}
	return m.owner.name + ">>" + m.def.Selector
}

// declared answers the effects that the method declares, and whether it
// declares any. A library method that declares none has none, which
// TestLibraryDeclaresItsEffects sees to.
func (m *methodInfo) declared() (Effect, bool) {
	return ParseEffects(m.def.Effects) &^ EffectPure, len(m.def.Effects) > 0 || m.trusted
}

// librarySources is the parsed source of the library.
var librarySources = sync.OnceValue(func() []*compiler.SourceFile {
	var out []*compiler.SourceFile
	err := fs.WalkDir(lib.Sources, ".", func(path string, d fs.DirEntry, err error) error {
		if err != nil || d.IsDir() {
			return err
		}
		text, err := lib.Sources.ReadFile(path)
		if err != nil {
			return err
		}
		sf, err := compiler.ParseSourceFileFromString(string(text))
		out = append(out, sf)
		return err
	})
	if err != nil {
		panic("the library that this program was built with: " + err.Error())
	}
	return out
})

func newProgram() *program {
	p := &program{classes: map[string]*classInfo{}, added: map[*compiler.SourceFile]bool{}}
	for _, sf := range librarySources() {
		p.add(sf, true)
	}
	return p
}

// add makes the classes and traits of a file known. A file may add methods to a
// class that is known already, or replace some.
func (p *program) add(sf *compiler.SourceFile, library bool) {
	if _, ok := p.added[sf]; ok {
		return
	}
	p.added[sf] = library
	p.implementors, p.analyzed = nil, false
	ns, imports := sourceNamespace(sf), sourceImports(sf)
	declare := func(name string) *classInfo {
		name = qualifyName(ns, name)
		c := p.classes[name]
		if c == nil {
			c = &classInfo{name: name, namespace: ns, imports: imports}
			c.methods[0], c.methods[1] = map[string]*methodInfo{}, map[string]*methodInfo{}
			p.classes[name] = c
		}
		return c
	}
	addMethods := func(c *classInfo, side int, defs []*compiler.MethodDef) {
		for _, def := range defs {
			c.methods[side][def.Selector] = &methodInfo{owner: c, classSide: side == 1, library: library, namespace: ns, imports: imports, def: def}
		}
	}
	for _, def := range sf.Classes {
		c := declare(def.Name)
		if c.super == "" || c.super == "Object" {
			c.super = def.Superclass
		}
		if len(def.InstanceVariables) > 0 {
			c.instVars, c.varTypes = def.InstanceVariables, def.InstanceVarTypes
		}
		c.traits = append(c.traits, def.Traits...)
		addMethods(c, 0, def.Methods)
		addMethods(c, 1, def.ClassMethods)
	}
	for _, def := range sf.Traits {
		c := declare(def.Name)
		c.isTrait = true
		addMethods(c, 0, def.Methods)
	}
}

// link brings the tables that depend on every class up to date.
func (p *program) link() {
	if p.implementors != nil {
		return
	}
	p.implementors = map[string][]*methodInfo{}
	checksLibrary := true // if the files define all of Object
	for _, m := range p.classes["Object"].methods[0] {
		checksLibrary = checksLibrary && !m.library
	}
	p.mentioned = map[string]bool{}
	if checksLibrary {
		p.undescribed = nil // the library may use what it keeps to itself
	} else {
		for sf, library := range p.added {
			if !library {
				mentions(sf, p.mentioned)
			}
		}
	}
	for _, c := range p.classes {
		c.subs = nil
	}
	for _, c := range p.classes {
		if parent := p.parent(c); parent != nil {
			parent.subs = append(parent.subs, c)
		}
		for _, name := range c.traits {
			if t := p.find(name, c.namespace, c.imports); t != nil {
				t.subs = append(t.subs, c)
			}
		}
		for _, table := range c.methods {
			for selector, m := range table {
				m.trusted = m.library || checksLibrary
				p.implementors[selector] = append(p.implementors[selector], m)
			}
		}
	}
	for _, ms := range p.implementors {
		slices.SortFunc(ms, compareMethods)
	}
}

// compareMethods puts the methods of the program before those of the library.
func compareMethods(a, b *methodInfo) int {
	if a.library != b.library {
		if b.library {
			return -1
		}
		return 1
	}
	return strings.Compare(a.String(), b.String())
}

// find answers the class that a name means in a file, or nil.
func (p *program) find(name, namespace string, imports []string) *classInfo {
	if namespace != "" {
		if c := p.classes[namespace+"::"+name]; c != nil {
			return c
		}
	}
	for _, imp := range imports {
		if c := p.classes[imp+"::"+name]; c != nil {
			return c
		}
	}
	return p.classes[name]
}

// parent answers the superclass of c, or nil.
func (p *program) parent(c *classInfo) *classInfo {
	if parent := p.find(c.super, c.namespace, c.imports); parent != c {
		return parent
	}
	return p.classes[c.super] // Stream subclass: Stream, in a namespace
}

// method answers the method that c itself has for a selector, or that its
// traits give it.
func (p *program) method(c *classInfo, classSide bool, selector string) *methodInfo {
	side := 0
	if classSide {
		side = 1
	}
	if m := c.methods[side][selector]; m != nil || classSide {
		return m
	}
	for _, name := range slices.Backward(c.traits) {
		if t := p.find(name, c.namespace, c.imports); t != nil && t.methods[0][selector] != nil {
			return t.methods[0][selector]
		}
	}
	return nil
}

// lookup answers the method that c inherits or has for a selector. known is
// whether every superclass is.
func (p *program) lookup(c *classInfo, classSide bool, selector string) (m *methodInfo, known bool) {
	seen := map[*classInfo]bool{}
	for ; c != nil && !seen[c]; c = p.parent(c) {
		seen[c] = true
		if m := p.method(c, classSide, selector); m != nil {
			return m, true
		}
		if c.name == "Object" {
			if classSide {
				return p.lookup(p.classes["Class"], false, selector)
			}
			return nil, true
		}
	}
	return nil, false
}

// overriding answers the methods that the subclasses of c have for a selector.
func (p *program) overriding(c *classInfo, classSide bool, selector string) []*methodInfo {
	p.link()
	var out []*methodInfo
	seen := map[*classInfo]bool{c: true}
	var visit func(c *classInfo)
	visit = func(c *classInfo) {
		for _, sub := range c.subs {
			if seen[sub] {
				continue
			}
			seen[sub] = true
			m := p.method(sub, classSide, selector)
			if m == nil && c.isTrait { // it may inherit what the trait asks for
				m, _ = p.lookup(sub, classSide, selector)
			}
			if m != nil && !slices.Contains(out, m) {
				out = append(out, m)
			}
			visit(sub)
		}
	}
	visit(c)
	slices.SortFunc(out, compareMethods)
	return out
}

// hasInstVar answers whether c has an instance variable of that name. A trait
// may use those of the classes that include it, whose names begin in lower case.
func (p *program) hasInstVar(c *classInfo, name string) bool {
	seen := map[*classInfo]bool{}
	for ; c != nil && !seen[c]; c = p.parent(c) {
		seen[c] = true
		if c.isTrait {
			return !unicode.IsUpper(rune(name[0]))
		}
		if slices.Contains(c.instVars, name) {
			return true
		}
	}
	return false
}

// eachInstVarType visits the instance variables of c that are declared with a
// type.
func (p *program) eachInstVarType(c *classInfo, visit func(name string, t MaggieType)) {
	seen := map[*classInfo]bool{}
	for ; c != nil && !seen[c]; c = p.parent(c) {
		seen[c] = true
		for i, name := range c.instVars {
			if i >= len(c.varTypes) || c.varTypes[i] == nil {
				continue
			}
			t := typeExprToType(c.varTypes[i])
			if named, ok := t.(*NamedType); ok { // what the name means where the class is
				if found := p.find(named.Name, c.namespace, c.imports); found != nil {
					t = &NamedType{Name: found.name}
				}
			}
			visit(name, t)
		}
	}
}

// neededFor are library classes that a program has no instance of unless it uses
// one of the given names. A message to an unknown object can not reach them.
var neededFor = map[string][]string{
	"RemoteChannel": {"Node"}, "RemoteProcess": {"Node"}, "Node": {"Node"},
	"SocketConnection": {"UnixSocketClient", "UnixSocketServer"}, "UnixSocketServer": {"UnixSocketServer"},
	"SSEConnection": {"HttpServer"}, "HttpServer": {"HttpServer"}, "HttpClient": {"HttpClient"},
	"WaitGroup": {"WaitGroup"}, "Semaphore": {"Semaphore"}, "Mutex": {"Mutex"},
	"Supervisor": {"Supervisor"}, "Sandbox": {"Sandbox"}, "ExternalProcess": {"ExternalProcess"},
}

// possible answers whether an object that nothing is known of can have m.
func (p *program) possible(m *methodInfo) bool {
	needed := neededFor[m.owner.name]
	return needed == nil || m.classSide || !m.trusted ||
		slices.ContainsFunc(needed, func(name string) bool { return p.mentioned[name] })
}

// mentions notes the names that a file uses for its globals and types.
func mentions(sf *compiler.SourceFile, names map[string]bool) {
	visit := func(defs []*compiler.MethodDef) {
		for _, def := range defs {
			for _, t := range slices.Concat(def.ParamTypes, def.TempTypes, []*compiler.TypeExpr{def.ReturnType}) {
				if t != nil {
					names[t.Name] = true
				}
			}
			compiler.WalkMethod(mentionFinder(names), def)
		}
	}
	for _, c := range sf.Classes {
		names[c.Superclass] = true
		for _, t := range c.InstanceVarTypes {
			if t != nil {
				names[t.Name] = true
			}
		}
		visit(c.Methods)
		visit(c.ClassMethods)
	}
	for _, t := range sf.Traits {
		visit(t.Methods)
	}
	if sf.Script != nil {
		visit([]*compiler.MethodDef{sf.Script})
	}
}

type mentionFinder map[string]bool

func (f mentionFinder) Visit(node compiler.Node) compiler.Visitor {
	switch n := node.(type) {
	case *compiler.Variable:
		f[n.Name] = true
	case *compiler.SymbolLiteral:
		f[n.Value] = true
	}
	return f
}
