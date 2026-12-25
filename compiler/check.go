package compiler

import (
	"unicode"

	"github.com/chazu/maggie/vm"
)

// CheckSourceFile analyzes every method in sf against what v defines: see
// Analyze. The classes in sf need not have been loaded into v yet. namespace
// is the one that sf is compiled in, which may come from its directory.
func CheckSourceFile(v *vm.VM, sf *SourceFile, namespace string) []Warning {
	var imports []string
	for _, imp := range sf.Imports {
		imports = append(imports, imp.Path)
	}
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
	check := func(methods []*MethodDef, instVars, classVars []string) {
		scope := Scope{InstVars: instVars, IsSelector: isSelector, IsGlobal: func(name string) bool {
			for _, cv := range classVars {
				if cv == name {
					return true
				}
			}
			return isGlobal(name)
		}}
		for _, m := range methods {
			out = append(out, Analyze(m, scope)...)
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
		check(cd.Methods, instVars, classVars)
		check(cd.ClassMethods, nil, classVars)
	}
	// A trait's methods may use the instance variables of the classes that
	// will include it, so only class names can be checked.
	names := isGlobal
	isGlobal = func(name string) bool { return !unicode.IsUpper(rune(name[0])) || names(name) }
	for _, trait := range sf.Traits {
		check(trait.Methods, nil, nil)
	}
	isGlobal = names
	if sf.Script != nil {
		check([]*MethodDef{sf.Script}, nil, nil)
	}
	return out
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
