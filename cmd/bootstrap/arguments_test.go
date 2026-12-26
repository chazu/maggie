package main

import (
	"fmt"
	"slices"
	"strings"
	"testing"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/vm"
)

// argumentSamples has an expression for each type that the declaration of a
// primitive gives to an argument. An Object is of none of these types.
var argumentSamples = map[string]string{
	"Array":               "#('a')",
	"Boolean":             "true",
	"ByteArray":           "#[1 2 3]",
	"CancellationContext": "CancellationContext withCancel",
	"Channel":             "(Channel new: 1)",
	"Character":           "$a",
	"Class":               "Object",
	"Cli::Command":        "(Cli::Command named: 'sub')",
	"DateTime":            "DateTime now",
	"Dictionary":          "Dictionary new",
	"Exception":           "Error new",
	"HttpResponse":        "(HttpResponse new: 200 body: 'ok')",
	"Integer":             "1",
	"Number":              "1",
	"Process":             "[1] fork",
	"String":              "'1'",
	"Symbol":              "#a",
}

// receiverSamples has an expression for an instance of each class that has a
// primitive with such an argument.
var receiverSamples = map[string]string{
	"Array":               "#(1 2 3) copy",
	"BigInteger":          "(2 ** 80)",
	"Block":               "[1]",
	"ByteArray":           "#[1 2 3] copy",
	"CancellationContext": "CancellationContext withCancel",
	"Channel":             "(Channel new: 1)",
	"Character":           "$a",
	"Class":               "Object",
	"Cli::Command":        "(Cli::Command named: 'x')",
	"DateTime":            "DateTime now",
	"Directory":           "(File directory: '/tmp') value",
	"ExternalProcess":     "(ExternalProcess command: 'true')",
	"False":               "false",
	"Exception":           "Error new",
	"Float":               "1.5",
	"Future":              "[1] fork",
	"HttpClient":          "HttpClient new",
	"HttpResponse":        "(HttpResponse new: 200 body: 'ok')",
	"HttpServer":          "(HttpServer new: 0)",
	"Integer":             "1",
	"Number":              "1.5",
	"Object":              "Object new",
	"OrderedCollection":   "(OrderedCollection with: 1)",
	"Process":             "[1] fork",
	"Random":              "(Random new: 1)",
	"Regex":               "(Regex compile: 'a') value",
	"Semaphore":           "(Semaphore new: 1)",
	"SmallInteger":        "1",
	"String":              "'abc'",
	"Symbol":              "#abc",
	"True":                "true",
	"WaitGroup":           "WaitGroup new",
	"WeakReference":       "(WeakReference on: 1 -> 2)",
}

// notReceivers are the classes whose instances need a peer to exist. Tests of their
// own look at their arguments.
var notReceivers = []string{"Context", "HttpRequest", "SSEConnection", "UnixSocketConnection", "UnixSocketServer"}

// TestConventions_WrongArgumentsSignal passes to each primitive, for one after the
// other of the arguments that its declaration gives a type, something else. That is
// a mistake in the program, so it has to signal an Error. In the past many a
// primitive answered nil, or did half of its work.
func TestConventions_WrongArgumentsSignal(t *testing.T) {
	v := vm.NewVM()
	if err := v.LoadImage("../../maggie.image"); err != nil {
		t.Fatal(err)
	}
	v.UseGoCompiler(compiler.Compile)
	defs := libClassDefs(t)
	t.Chdir(t.TempDir())

	try := func(class, receiver string, m *compiler.MethodDef) {
		// The VM sends doesNotUnderstand: and nobody else does.
		if !m.IsPrimitiveStub || isPlumbing(m.Selector) || m.Selector == "doesNotUnderstand:" {
			return
		}
		args := make([]string, len(m.Parameters))
		var typed []int
		for i := range args {
			args[i] = "[:x | x]"
			if i >= len(m.ParamTypes) || m.ParamTypes[i] == nil {
				continue
			}
			name := m.ParamTypes[i].Name
			switch name {
			case "Object", "Self":
				args[i] = "Object new"
				continue
			case "Block": // anything that understands value will do
				continue
			}
			sample, ok := argumentSamples[name]
			if !ok {
				t.Errorf("%s>>%s: argumentSamples has nothing for <%s>", class, m.Selector, name)
				return
			}
			args[i], typed = sample, append(typed, i)
		}
		if len(typed) == 0 {
			return
		}
		if receiver == "" {
			if !slices.Contains(notReceivers, class) {
				t.Errorf("%s>>%s: receiverSamples has nothing for the class", class, m.Selector)
			}
			return
		}
		for _, i := range typed {
			wrong := slices.Clone(args)
			wrong[i] = "Object new"
			send := receiver + " " + message(m.Selector, wrong)
			program := fmt.Sprintf("[[%s. 'answers'] on: Error do: [:e | e return: '']] fork wait: 2000 ifTimeout: ['waits']", send)
			result := v.Send(v.MustGlobal("Compiler"), "evaluate:", []vm.Value{v.Registry().NewStringValue(program)})
			if s := v.Registry().GetStringContent(result); s != "" {
				t.Errorf("%s %s instead of signalling an Error", send, s)
			}
		}
	}
	for name, class := range defs {
		for _, m := range class.ClassMethods {
			try(name+" class", name, m)
		}
		for _, m := range class.Methods {
			try(name, receiverSamples[name], m)
		}
	}
}

func message(selector string, args []string) string {
	if !strings.HasSuffix(selector, ":") {
		return selector + " (" + args[0] + ")"
	}
	var b strings.Builder
	for i, keyword := range strings.SplitAfter(strings.TrimSuffix(selector, ":")+":", ":")[:len(args)] {
		fmt.Fprintf(&b, "%s (%s) ", keyword, args[i])
	}
	return b.String()
}
