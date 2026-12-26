package types

import (
	"fmt"
	"slices"
	"strings"

	"github.com/chazu/maggie/compiler"
)

// receiver is what is known of the object that a message goes to. With no class,
// it can be any object.
type receiver struct {
	class     *classInfo
	classSide bool
	exact     bool // the object is of that class, and not of a subclass
}

// send is something that a method body does: it sends a message, or if what is
// not empty, does that, with the given effect.
type send struct {
	pos      compiler.Position
	receiver receiver
	selector string

	effect Effect
	what   string
	may    bool
}

// effectCause is why a method, or a message, has an effect.
type effectCause struct {
	method *methodInfo // the method that has it, or nil
	what   string      // else what does
	may    bool        // only some of the objects that the receiver could be do it
}

// anyEffect is the effect of code that can not be known.
const anyEffect = EffectIO | EffectNetwork | EffectProcess | EffectState

// hooks are messages that the library answers by sending the receiver another,
// for a class to override.
var hooks = map[string]string{
	"printString": "printOn:", "asString": "printOn:", "displayString": "printOn:",
	"print": "printOn:", "println": "printOn:", "copy": "postCopy", "new": "initialize",
}

// cause answers why a method has an effect, or nil.
func (m *methodInfo) cause(bit int) *effectCause {
	if eff, ok := m.declared(); ok {
		if eff&(1<<bit) == 0 {
			return nil
		}
		return &effectCause{method: m}
	}
	if found := m.effects[bit]; found != nil {
		return &effectCause{method: m, may: found.may}
	}
	return nil
}

// cause answers why something that a body does has an effect, or nil.
func (p *program) cause(s *send, bit int) *effectCause {
	if s.what != "" {
		if s.effect&(1<<bit) == 0 {
			return nil
		}
		return &effectCause{what: s.what, may: s.may}
	}
	r := s.receiver
	var candidates []*methodInfo
	var own *methodInfo // the method that runs unless a subclass overrides it
	known := false
	if r.class != nil {
		own, known = p.lookup(r.class, r.classSide, s.selector)
		known = known || own != nil
	}
	switch {
	case !known:
		for _, m := range p.implementors[s.selector] {
			if p.possible(m) {
				candidates = append(candidates, m)
			}
		}
	case !r.exact:
		candidates = p.overriding(r.class, r.classSide, s.selector)
	}

	if own == nil && len(p.implementors[s.selector]) == 0 && p.undescribed != nil && p.undescribed(s.selector) {
		return &effectCause{what: s.selector + " (which the library keeps to itself)", may: true}
	}

	var best *effectCause
	if own != nil {
		best = own.cause(bit)
	}
	all := !known && len(candidates) > 0
	for _, m := range candidates {
		if best != nil && !best.may && !all {
			break
		}
		c := m.cause(bit)
		if c == nil {
			all = false
			continue
		}
		all = all && !c.may
		if best == nil {
			best = &effectCause{method: m, may: true}
		}
	}
	if all {
		best.may = false
	}
	if hook := hooks[s.selector]; hook != "" && (best == nil || best.may) && (own == nil || own.library) {
		if s.selector != "new" || r.classSide {
			to := send{selector: hook, receiver: r}
			to.receiver.classSide = r.classSide && s.selector != "new"
			if c := p.cause(&to, bit); c != nil {
				return c
			}
		}
	}
	return best
}

// analyzeEffects finds out what the bodies of the methods being checked do, and
// from that the effects of those that declare none.
func (c *Checker) analyzeEffects() {
	p := c.program
	if p.analyzed {
		return
	}
	p.link()
	p.analyzed = true

	var methods []*methodInfo
	for _, class := range p.classes {
		for _, table := range class.methods {
			for _, m := range table {
				if m.library {
					continue
				}
				inf := c.inferrer(m.namespace, m.imports)
				inf.inferMethod(class.name, m.classSide, m.def)
				m.sends = inf.sends
				if _, declared := m.declared(); !declared {
					methods = append(methods, m)
				}
			}
		}
	}
	slices.SortFunc(methods, compareMethods)
	for changed := true; changed; {
		changed = false
		for _, m := range methods {
			for i := range m.sends {
				for bit := range effectCount {
					if had := m.effects[bit]; had != nil && !had.may {
						continue
					}
					if found := p.cause(&m.sends[i], bit); found != nil && (m.effects[bit] == nil || !found.may) {
						m.effects[bit] = found
						changed = true
					}
				}
			}
		}
	}
}

// checkEffects reports what a method does beyond the effects it declares.
func (c *Checker) checkEffects(class string, classSide bool, method *compiler.MethodDef) {
	for _, eff := range method.Effects {
		if eff.Name == "Pure" && len(method.Effects) > 1 {
			c.report("effect", eff.SpanVal.Start, "%s is declared <Pure>, which means that it has no other effects", method.Selector)
		}
	}
	c.analyzeEffects()
	info := c.program.classes[class]
	if info == nil {
		return
	}
	side := 0
	if classSide {
		side = 1
	}
	m := info.methods[side][method.Selector]
	if m == nil || m.def != method {
		return
	}
	names := make([]string, len(method.Effects))
	for i, eff := range method.Effects {
		names[i] = eff.Name
	}
	allowed := ParseEffects(method.Effects)
	for i := range m.sends {
		s := &m.sends[i]
		var causes [2]*effectCause // of what it does, and of what it may do
		var found [2]Effect
		for bit := range effectCount {
			if allowed&(1<<bit) != 0 {
				continue
			}
			if cause := c.program.cause(s, bit); cause != nil {
				i := 0
				if cause.may {
					i = 1
				}
				if causes[i] == nil {
					causes[i] = cause
				}
				found[i] |= 1 << bit
			}
		}
		for i, cause := range causes {
			if cause != nil {
				c.report("effect", s.pos, "%s is declared <%s>, but %s", method.Selector, strings.Join(names, ", "), cause.explain(s, found[i]))
			}
		}
	}
}

// explain says what a send does, as in "save has the effect <IO>: Foo>>save,
// File class>>delete:".
func (cause effectCause) explain(s *send, eff Effect) string {
	what := s.selector
	if cause.method == nil {
		what = cause.what
	}
	verb := "has"
	if cause.may {
		verb = "may have"
	}
	text := fmt.Sprintf("%s %s the effect <%s>", what, verb, eff)
	if cause.method == nil {
		return text
	}
	bit := 0
	for eff&(1<<bit) == 0 {
		bit++
	}
	var path []string
	next := &cause
	for next != nil && len(path) < 6 {
		if next.method == nil {
			path = append(path, next.what)
			break
		}
		path = append(path, next.method.String())
		if _, declared := next.method.declared(); declared {
			break
		}
		next = next.method.effects[bit]
	}
	text += ": " + strings.Join(path, ", ")
	if cause.may && s.receiver.class == nil {
		text += ". If the receiver is something else, declare its type"
	}
	return text
}
