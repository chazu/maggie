package vm

import (
	"fmt"
	"os"
	"sort"
	"strings"
)

// ---------------------------------------------------------------------------
// Docstring Primitives
// ---------------------------------------------------------------------------

func (vm *VM) registerDocstringPrimitives() {
	c := vm.ObjectClass

	// ---------------------------------------------------------------------------
	// Instance-side: sent to any object
	// ---------------------------------------------------------------------------

	// help - prints the class docstring and method list to stdout, returns receiver
	c.AddMethod0(vm.Selectors, "help", func(v *VM, recv Value) Value {
		cls := v.ClassFor(recv)
		if cls == nil {
			return Nil
		}
		v.printTo(os.Stdout, FormatClassHelp(cls, v.Selectors)+"\n")
		return recv
	})

	// docString - returns the class docstring as a string (or nil)
	c.AddMethod0(vm.Selectors, "docString", func(v *VM, recv Value) Value {
		cls := v.ClassFor(recv)
		if cls == nil {
			return Nil
		}
		if cls.DocString == "" {
			return Nil
		}
		return v.registry.NewStringValue(cls.DocString)
	})

	// ---------------------------------------------------------------------------
	// Class-side: sent to class values
	// ---------------------------------------------------------------------------

	// help - prints the class docstring and method list to stdout, returns receiver
	c.AddClassMethod0(vm.Selectors, "help", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return Nil
		}
		v.printTo(os.Stdout, FormatClassHelp(cls, v.Selectors)+"\n")
		return recv
	})

	// docString - returns the class docstring as a string (or nil)
	c.AddClassMethod0(vm.Selectors, "docString", func(v *VM, recv Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return Nil
		}
		if cls.DocString == "" {
			return Nil
		}
		return v.registry.NewStringValue(cls.DocString)
	})

	// help: aSymbol - prints the docstring for a specific method
	c.AddClassMethod1(vm.Selectors, "help:", func(v *VM, recv Value, selector Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return Nil
		}

		selName := v.stringArg("help:", 1, selector)

		m, owner := findMethodForHelp(cls, selName)
		if m == nil {
			v.printTo(os.Stdout, fmt.Sprintf("%s does not understand #%s\n", cls.Name, selName))
			return Nil
		}

		v.printTo(os.Stdout, formatMethodHelpAny(owner, m)+"\n")
		return recv
	})

	// methodDocFor: aSymbol - returns the docstring of a method as a string (or nil)
	c.AddClassMethod1(vm.Selectors, "methodDocFor:", func(v *VM, recv Value, selector Value) Value {
		cls := v.classFromValue(recv)
		if cls == nil {
			return Nil
		}

		selName := v.stringArg("methodDocFor:", 1, selector)

		m, _ := findMethodForHelp(cls, selName)
		if m == nil {
			return Nil
		}

		doc := MethodDocString(m)
		if doc == "" {
			return Nil
		}
		return v.registry.NewStringValue(doc)
	})
}

// findMethodForHelp looks up a method by name for help:/methodDocFor:,
// searching instance-side then class-side methods up the superclass chain.
// It returns the method and the display name of its owner ("Foo" or
// "Foo class"), or nil if no such method exists.
func findMethodForHelp(cls *Class, name string) (Method, string) {
	for c := cls; c != nil; c = c.Superclass {
		if m := c.MethodByName(name); m != nil {
			return m, c.Name
		}
	}
	for c := cls; c != nil; c = c.Superclass {
		if m := c.ClassMethodByName(name); m != nil {
			return m, c.Name + " class"
		}
	}
	return nil, ""
}

// FormatClassHelp formats a class for display in help output.
func FormatClassHelp(cls *Class, selectors *SelectorTable) string {
	var s string

	s += cls.Name
	if cls.Superclass != nil {
		s += " (subclass of " + cls.Superclass.Name + ")"
	}
	s += "\n"

	if cls.DocString != "" {
		s += "\n" + cls.DocString + "\n"
	}

	// List instance methods (exclude prim* internals)
	localMethods := cls.VTable.LocalMethods()
	if len(localMethods) > 0 {
		var names []string
		for selectorID := range localMethods {
			name := selectors.Name(selectorID)
			if name != "" && !strings.HasPrefix(name, "prim") {
				names = append(names, name)
			}
		}
		sort.Strings(names)
		if len(names) > 0 {
			s += "\nInstance methods:\n"
			for _, name := range names {
				s += "  " + name + "\n"
			}
		}
	}

	// List class methods (exclude prim* internals)
	classLocalMethods := cls.ClassVTable.LocalMethods()
	if len(classLocalMethods) > 0 {
		var classNames []string
		for selectorID := range classLocalMethods {
			name := selectors.Name(selectorID)
			if name != "" && !strings.HasPrefix(name, "prim") {
				classNames = append(classNames, name)
			}
		}
		sort.Strings(classNames)
		if len(classNames) > 0 {
			s += "\nClass methods:\n"
			for _, name := range classNames {
				s += "  " + name + "\n"
			}
		}
	}

	return s
}

// formatMethodHelp formats a compiled method for display in help output.
func formatMethodHelp(className string, cm *CompiledMethod) string {
	return formatMethodHelpAny(className, cm)
}

// formatMethodHelpAny formats any method (compiled or primitive) for display in help output.
func formatMethodHelpAny(className string, m Method) string {
	var s string

	s += className + ">>" + MethodName(m) + "\n"

	doc := MethodDocString(m)
	if doc != "" {
		s += "\n" + doc + "\n"
	} else {
		s += "\n(no documentation)\n"
	}

	return s
}
