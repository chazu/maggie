package compiler

import (
	"slices"
	"unicode"

	"github.com/chazu/maggie/vm"
)

// CheckSourceFile analyzes every method in sf against what v defines: see
// Analyze. The classes in sf need not have been loaded into v yet. namespace
// is the one that sf is compiled in, which may come from its directory, and
// imports are those it has there.
func CheckSourceFile(v *vm.VM, sf *SourceFile, namespace string, imports []string) []Warning {
	local := make(map[string]*ClassDef, len(sf.Classes))
	for _, cd := range sf.Classes {
		local[cd.Name] = cd
	}
	globals := v.GlobalsSnapshot()
	isGlobal := func(name string) bool {
		_, ok := globals[name]
		return ok || local[name] != nil || v.Classes.LookupWithImports(name, namespace, imports) != nil
	}

	selectors, proxies := v.ImplementedSelectors()
	for _, methods := range methodLists(sf) {
		for _, m := range methods {
			selectors[m.Selector] = true
			proxies = proxies || m.Selector == "doesNotUnderstand:"
		}
	}
	isSelector := func(name string) bool { return selectors[name] }
	if proxies {
		isSelector = nil // some class answers messages that it has no method for
	}

	var out []Warning
	eachScope(v, sf, namespace, imports, func(m *MethodDef, instVars, classVars []string, inTrait bool) {
		out = append(out, Analyze(m, Scope{InstVars: instVars, IsSelector: isSelector, IsGlobal: func(name string) bool {
			// A trait's methods may use the instance variables of the classes
			// that will include it, so only class names can be checked.
			return slices.Contains(classVars, name) || inTrait && !unicode.IsUpper(rune(name[0])) || isGlobal(name)
		}})...)
	})
	return out
}

// FreeNames answers the names in sf that are no variables of the code around
// them: classes and other globals, and those that nothing defines. Each has a
// warning about it.
func FreeNames(v *vm.VM, sf *SourceFile, namespace string, imports []string) []Warning {
	var names []Warning
	add := func(name string, at Node) {
		if name != "" {
			names = append(names, Warning{Pos: at.Span().Start, Name: name})
		}
	}
	for _, cd := range sf.Classes {
		add(cd.Superclass, cd)
	}
	eachScope(v, sf, namespace, imports, func(m *MethodDef, instVars, classVars []string, _ bool) {
		scope := Scope{InstVars: instVars, IsGlobal: func(name string) bool { return slices.Contains(classVars, name) }}
		for _, w := range Analyze(m, scope) {
			if w.Name != "" {
				names = append(names, w)
			}
		}
	})
	return names
}

// eachScope calls f with the methods of sf, and with the variables of the class
// that each is in.
func eachScope(v *vm.VM, sf *SourceFile, namespace string, imports []string, f func(m *MethodDef, instVars, classVars []string, inTrait bool)) {
	local := make(map[string]*ClassDef, len(sf.Classes))
	for _, cd := range sf.Classes {
		local[cd.Name] = cd
	}
	each := func(methods []*MethodDef, instVars, classVars []string, inTrait bool) {
		for _, m := range methods {
			f(m, instVars, classVars, inTrait)
		}
	}
	for _, cd := range sf.Classes {
		var instVars, classVars []string
		// Walk up through this file's classes, then finish with the live
		// class that the chain reaches.
		seen := map[*ClassDef]bool{}
		for cur := cd; cur != nil && !seen[cur]; {
			seen[cur] = true
			instVars = append(instVars, cur.InstanceVariables...)
			classVars = append(classVars, cur.ClassVariables...)
			next := local[cur.Superclass]
			if next == nil {
				if cls := v.Classes.LookupWithImports(cur.Superclass, namespace, imports); cls != nil {
					instVars = append(instVars, cls.AllInstVarNames()...)
					classVars = append(classVars, cls.AllClassVarNames()...)
				}
			}
			cur = next
		}
		each(cd.Methods, instVars, classVars, false)
		each(cd.ClassMethods, nil, classVars, false)
	}
	for _, trait := range sf.Traits {
		each(trait.Methods, nil, nil, true)
	}
	if sf.Script != nil {
		f(sf.Script, nil, nil, false)
	}
}

func methodLists(sf *SourceFile) [][]*MethodDef {
	var lists [][]*MethodDef
	for _, cd := range sf.Classes {
		lists = append(lists, cd.Methods, cd.ClassMethods)
	}
	for _, trait := range sf.Traits {
		lists = append(lists, trait.Methods)
	}
	return lists
}

// ImportPaths answers the namespaces that sf says it imports.
func (sf *SourceFile) ImportPaths() []string {
	var paths []string
	for _, imp := range sf.Imports {
		paths = append(paths, imp.Path)
	}
	return paths
}
