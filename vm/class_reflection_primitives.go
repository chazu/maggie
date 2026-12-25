package vm

import (
	"sort"
	"strings"
)

// ---------------------------------------------------------------------------
// Class Reflection Primitives
// ---------------------------------------------------------------------------

// stripMethodPrefix removes "method:" or "classMethod:" prefix and surrounding brackets
// from source that was stored by methodSourceFor:, converting it back to the bare
// selector+body form that Compile() can handle.
// Handles leading docstrings: """...""" or "..." before the method: keyword.
func stripMethodPrefix(source string) string {
	trimmed := strings.TrimSpace(source)

	// Skip leading docstrings (triple-quoted """ or single "...")
	work := trimmed
	for {
		work = strings.TrimSpace(work)
		if strings.HasPrefix(work, `"""`) {
			// Triple-quoted docstring
			end := strings.Index(work[3:], `"""`)
			if end >= 0 {
				work = work[3+end+3:]
				continue
			}
		}
		if strings.HasPrefix(work, `"`) && !strings.HasPrefix(work, `""`) {
			// Single-line comment/docstring
			end := strings.Index(work[1:], `"`)
			if end >= 0 {
				work = work[1+end+1:]
				continue
			}
		}
		break
	}

	work = strings.TrimSpace(work)
	for _, prefix := range []string{"classMethod:", "method:"} {
		if strings.HasPrefix(work, prefix) {
			body := strings.TrimPrefix(work, prefix)
			body = strings.TrimSpace(body)
			// Remove surrounding [ ] if present
			if strings.HasSuffix(body, "]") {
				idx := strings.Index(body, "[")
				if idx > 0 {
					selector := strings.TrimSpace(body[:idx])
					inner := body[idx+1 : len(body)-1]
					return selector + "\n" + inner
				}
			}
			return body
		}
	}
	return source
}

func (vm *VM) registerClassReflectionPrimitives() {
	c := vm.ObjectClass

	// ---------------------------------------------------------------------------
	// Instance-side class reflection (sent to instances)
	// ---------------------------------------------------------------------------

	// className - returns the name of the receiver's class as a symbol
	c.AddMethod0(vm.Selectors, "className", func(v *VM, recv Value) Value {
		cls := v.ClassFor(recv)
		if cls == nil {
			return Nil
		}
		return v.Symbols.SymbolValue(cls.Name)
	})

	// ---------------------------------------------------------------------------
	// Class-side reflection (sent to class symbols)
	// ---------------------------------------------------------------------------

	// methodCategories - returns an array of all category names for this class
	c.AddClassMethod0(vm.Selectors, "methodCategories", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return v.NewArrayWithElements(nil)
		}
		categories := cls.MethodCategories()
		values := make([]Value, len(categories))
		for i, cat := range categories {
			values[i] = v.Symbols.SymbolValue(cat)
		}
		return v.NewArrayWithElements(values)
	})

	// classMethodCategories - returns an array of all category names for class-side methods
	c.AddClassMethod0(vm.Selectors, "classMethodCategories", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return v.NewArrayWithElements(nil)
		}
		categories := cls.ClassMethodCategories()
		values := make([]Value, len(categories))
		for i, cat := range categories {
			values[i] = v.Symbols.SymbolValue(cat)
		}
		return v.NewArrayWithElements(values)
	})

	// methodsInCategory: - returns an array of method names in the given category
	c.AddClassMethod1(vm.Selectors, "methodsInCategory:", func(v *VM, recv Value, category Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return v.NewArrayWithElements(nil)
		}
		var catName string
		if category.IsSymbol() {
			catName = v.Symbols.Name(category.SymbolID())
		} else if IsStringValue(category) {
			catName = v.registry.GetStringContent(category)
		} else {
			return v.NewArrayWithElements(nil)
		}
		names := cls.MethodNamesInCategory(catName)
		values := make([]Value, len(names))
		for i, name := range names {
			values[i] = v.Symbols.SymbolValue(name)
		}
		return v.NewArrayWithElements(values)
	})

	// allMethodNames - returns an array of all method names in this class
	c.AddClassMethod0(vm.Selectors, "allMethodNames", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return v.NewArrayWithElements(nil)
		}
		names := cls.AllMethodNames()
		values := make([]Value, len(names))
		for i, name := range names {
			values[i] = v.Symbols.SymbolValue(name)
		}
		return v.NewArrayWithElements(values)
	})

	// categoryOf: - returns the category of a method given its selector
	c.AddClassMethod1(vm.Selectors, "categoryOf:", func(v *VM, recv Value, selector Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return Nil
		}
		var selName string
		if selector.IsSymbol() {
			selName = v.Symbols.Name(selector.SymbolID())
		} else if IsStringValue(selector) {
			selName = v.registry.GetStringContent(selector)
		} else {
			return Nil
		}
		method := cls.MethodNamed(selName)
		if method == nil {
			return Nil
		}
		cat := method.Category()
		if cat == "" {
			return Nil
		}
		return v.Symbols.SymbolValue(cat)
	})

	// allInstVarNames - returns an array of all instance variable names
	c.AddClassMethod0(vm.Selectors, "allInstVarNames", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return v.NewArrayWithElements(nil)
		}
		names := cls.AllInstVarNames()
		values := make([]Value, len(names))
		for i, name := range names {
			values[i] = v.Symbols.SymbolValue(name)
		}
		return v.NewArrayWithElements(values)
	})

	// instVarNames - returns an array of this class's own instance variable names
	c.AddClassMethod0(vm.Selectors, "instVarNames", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return v.NewArrayWithElements(nil)
		}
		values := make([]Value, len(cls.InstVars))
		for i, name := range cls.InstVars {
			values[i] = v.Symbols.SymbolValue(name)
		}
		return v.NewArrayWithElements(values)
	})

	// superclassName - returns the name of the superclass as a symbol
	c.AddClassMethod0(vm.Selectors, "superclassName", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil || cls.Superclass == nil {
			return Nil
		}
		return v.Symbols.SymbolValue(cls.Superclass.Name)
	})

	// ---------------------------------------------------------------------------
	// System-wide class reflection
	// ---------------------------------------------------------------------------

	// allClasses - returns an array of all class objects in the system
	// Respects process-level restrictions: hidden classes are filtered out.
	c.AddClassMethod0(vm.Selectors, "allClasses", func(v *VM, recv Value) Value {
		interp := v.currentInterpreter()
		classes := v.Classes.All()
		var values []Value
		for _, cls := range classes {
			if !interp.IsGlobalHidden(cls.FullName()) && !interp.IsGlobalHidden(cls.Name) {
				values = append(values, v.registry.RegisterClassValue(cls))
			}
		}
		return v.NewArrayWithElements(values)
	})

	// allClassesSorted - returns an array of all class objects, sorted alphabetically by name
	// Respects process-level restrictions: hidden classes are filtered out.
	c.AddClassMethod0(vm.Selectors, "allClassesSorted", func(v *VM, recv Value) Value {
		interp := v.currentInterpreter()
		classes := v.Classes.All()
		var visible []*Class
		for _, cls := range classes {
			if !interp.IsGlobalHidden(cls.FullName()) && !interp.IsGlobalHidden(cls.Name) {
				visible = append(visible, cls)
			}
		}
		// Sort the classes themselves (not a name-keyed map, which collapsed
		// same-named classes from different namespaces into one); the full
		// name breaks ties deterministically.
		sort.Slice(visible, func(i, j int) bool {
			if visible[i].Name != visible[j].Name {
				return visible[i].Name < visible[j].Name
			}
			return visible[i].FullName() < visible[j].FullName()
		})
		values := make([]Value, len(visible))
		for i, cls := range visible {
			values[i] = v.registry.RegisterClassValue(cls)
		}
		return v.NewArrayWithElements(values)
	})

	// ---------------------------------------------------------------------------
	// Class-side identity methods (name, superclass, printString)
	// These are on ObjectClass so all classes inherit them.
	// ---------------------------------------------------------------------------

	// name - returns the class name as a symbol
	c.AddClassMethod0(vm.Selectors, "name", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return Nil
		}
		return v.Symbols.SymbolValue(cls.Name)
	})

	// superclass - returns the superclass as a class value, or nil
	c.AddClassMethod0(vm.Selectors, "superclass", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil || cls.Superclass == nil {
			return Nil
		}
		return v.registry.RegisterClassValue(cls.Superclass)
	})

	// printString - returns the class name as a string
	c.AddClassMethod0(vm.Selectors, "printString", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return v.registry.NewStringValue("a Class")
		}
		return v.registry.NewStringValue(cls.Name)
	})

	c.AddClassMethod1(vm.Selectors, "inheritsFrom:", func(v *VM, recv, other Value) Value {
		cls, ancestor := v.classFromValue(recv), v.classFromValue(other)
		return FromBool(cls != nil && ancestor != nil && cls != ancestor && cls.IsSubclassOf(ancestor))
	})

	c.AddClassMethod1(vm.Selectors, "canUnderstand:", func(v *VM, recv, selector Value) Value {
		cls := v.classFromValue(recv)
		return FromBool(cls != nil && cls.LookupMethod(v.Selectors, v.getStringLike(selector)) != nil)
	})

	// ---------------------------------------------------------------------------
	// Method source retrieval
	// ---------------------------------------------------------------------------

	// methodSourceFor: - returns the source code of a method as a string
	// Returns nil if the method doesn't exist or has no source
	c.AddClassMethod1(vm.Selectors, "methodSourceFor:", func(v *VM, recv Value, selector Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return Nil
		}
		var selName string
		if selector.IsSymbol() {
			selName = v.Symbols.Name(selector.SymbolID())
		} else if IsStringValue(selector) {
			selName = v.registry.GetStringContent(selector)
		} else {
			return Nil
		}
		method := cls.MethodNamed(selName)
		if method == nil {
			return Nil
		}
		// MethodNamed returns *CompiledMethod directly
		if method.Source != "" {
			return v.registry.NewStringValue(method.Source)
		}
		return Nil
	})

	// classMethodSourceFor: - returns the source code of a class-side method
	c.AddClassMethod1(vm.Selectors, "classMethodSourceFor:", func(v *VM, recv Value, selector Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return Nil
		}
		var selName string
		if selector.IsSymbol() {
			selName = v.Symbols.Name(selector.SymbolID())
		} else if IsStringValue(selector) {
			selName = v.registry.GetStringContent(selector)
		} else {
			return Nil
		}
		method := cls.LookupClassMethod(v.Selectors, selName)
		if method == nil {
			return Nil
		}
		// Try to get source from CompiledMethod
		if cm, ok := method.(*CompiledMethod); ok {
			if cm.Source != "" {
				return v.registry.NewStringValue(cm.Source)
			}
		}
		return Nil
	})

	// ---------------------------------------------------------------------------
	// Live method installation
	// ---------------------------------------------------------------------------

	// compileAndInstall: - compile a method source string and install it on this class.
	// Returns the selector name (Symbol) on success, or signals an error on failure.
	// Accepts both formats:
	//   'method: greet [ ^''hello'' ]'  (new-style, method: prefix stripped automatically)
	//   'greet\n    ^''hello'''         (old-style, selector on first line)
	c.AddClassMethod1(vm.Selectors, "compileAndInstall:", func(v *VM, recv Value, sourceVal Value) Value {
		v.refuseRestricted("compileAndInstall:")
		cls := v.classFromValue(recv)
		if cls == nil {
			v.signalException(v.ErrorClass, v.registry.NewStringValue("compileAndInstall: receiver is not a class"))
			return Nil
		}
		var source string
		if IsStringValue(sourceVal) {
			source = v.registry.GetStringContent(sourceVal)
		} else {
			v.signalException(v.ErrorClass, v.registry.NewStringValue("compileAndInstall: argument must be a string"))
			return Nil
		}
		// Strip method:/classMethod: prefix if present — Compile() handles the bare form
		source = stripMethodPrefix(source)
		method, err := v.Compile(source, cls)
		if err != nil {
			v.signalException(v.ErrorClass, v.registry.NewStringValue("compileAndInstall: compile error: "+err.Error()))
			return Nil
		}
		if method == nil {
			v.signalException(v.ErrorClass, v.registry.NewStringValue("compileAndInstall: compilation returned nil"))
			return Nil
		}
		method.SetClass(cls)
		selectorID := v.Selectors.Intern(method.Name())
		cls.VTable.AddMethod(selectorID, method)
		return v.Symbols.SymbolValue(method.Name())
	})

	// compileAndInstallClassMethod: - compile and install a class-side method.
	c.AddClassMethod1(vm.Selectors, "compileAndInstallClassMethod:", func(v *VM, recv Value, sourceVal Value) Value {
		v.refuseRestricted("compileAndInstallClassMethod:")
		cls := v.classFromValue(recv)
		if cls == nil {
			v.signalException(v.ErrorClass, v.registry.NewStringValue("compileAndInstallClassMethod: receiver is not a class"))
			return Nil
		}
		var source string
		if IsStringValue(sourceVal) {
			source = v.registry.GetStringContent(sourceVal)
		} else {
			v.signalException(v.ErrorClass, v.registry.NewStringValue("compileAndInstallClassMethod: argument must be a string"))
			return Nil
		}
		source = stripMethodPrefix(source)
		method, err := v.Compile(source, cls)
		if err != nil {
			v.signalException(v.ErrorClass, v.registry.NewStringValue("compileAndInstallClassMethod: compile error: "+err.Error()))
			return Nil
		}
		if method == nil {
			v.signalException(v.ErrorClass, v.registry.NewStringValue("compileAndInstallClassMethod: compilation returned nil"))
			return Nil
		}
		method.SetClass(cls)
		selectorID := v.Selectors.Intern(method.Name())
		cls.ClassVTable.AddMethod(selectorID, method)
		return v.Symbols.SymbolValue(method.Name())
	})
}

// ImplementedSelectors answers every selector that some class or trait has a
// method for, and whether a class other than Object overrides
// doesNotUnderstand: and so may answer others.
func (vm *VM) ImplementedSelectors() (selectors map[string]bool, proxies bool) {
	selectors = make(map[string]bool)
	add := func(owner *Class, table *VTable) {
		if table == nil {
			return
		}
		for id := range table.LocalMethods() {
			name := vm.Selectors.Name(id)
			selectors[name] = true
			proxies = proxies || (name == "doesNotUnderstand:" && owner != vm.ObjectClass)
		}
	}
	for _, c := range vm.Classes.All() {
		add(c, c.VTable)
		add(c, c.ClassVTable)
	}
	for _, t := range vm.Traits.All() {
		for id := range t.Methods {
			selectors[vm.Selectors.Name(id)] = true
		}
	}
	return selectors, proxies
}
