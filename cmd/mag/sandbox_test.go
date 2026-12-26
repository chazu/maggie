package main

import (
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"slices"
	"strings"
	"testing"
	"time"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/vm"
)

// TestSandboxedClasses lists the classes that a sandboxed process cannot name.
// A new class is among them until somebody decides that it cannot reach files,
// the network or other processes, and adds it to sandboxGlobals.
func TestSandboxedClasses(t *testing.T) {
	const want = "ChildSpec CliError Command Directory Ed25519 EnvBinding ExternalProcess File Flag " +
		"HttpClient HttpRequest HttpResponse HttpServer Identity Output " +
		"SSEConnection Signal SocketConnection Supervisor System UnixSocketClient UnixSocketServer"
	vmInst := newTestVM(t)
	method, err := vmInst.Compile(`doIt | inside |
		inside := [(Object allClasses collect: [:c | c name]) asSet] forkSandboxed wait.
		^((Object allClasses collect: [:c | c name]) reject: [:n | inside includes: n]) inject: '' into: [:a :b | a, ' ', b]`, nil)
	if err != nil {
		t.Fatal(err)
	}
	got := strings.Fields(vmInst.Registry().GetStringContent(vmInst.Execute(method, vm.Nil, nil)))
	got = slices.DeleteFunc(got, func(name string) bool { return strings.HasPrefix(name, "Guide") })
	slices.Sort(got)
	if strings.Join(got, " ") != want {
		t.Errorf("hidden in a sandbox:\n%s\nbut expected:\n%s", strings.Join(got, " "), want)
	}
}

// evaluate answers the printString of a program's value, or the class and text
// of the exception that ended it.
func evaluate(t *testing.T, v *vm.VM, program string) string {
	t.Helper()
	method, err := v.CompileExpression("[(" + "[" + program + "] value) printString] on: Error do: [:e | e return: e description]")
	if err != nil {
		t.Fatalf("%s\n%s", program, err)
	}
	return v.Registry().GetStringContent(v.Execute(method, vm.Nil, nil))
}

// TestSandboxEscapes has the ways out of the sandbox that somebody has thought
// of. Add yours.
func TestSandboxEscapes(t *testing.T) {
	t.Chdir(t.TempDir())
	if err := os.WriteFile("secret.toml", []byte("key = 'secret'"), 0o600); err != nil {
		t.Fatal(err)
	}
	write := "File writeFileContents: 'escaped' contents: 'x'"
	for name, test := range map[string]struct{ program, want string }{
		"naming it":               {"[" + write + "] forkSandboxed wait", "RestrictedGlobal"},
		"evaluating source":       {"[Compiler evaluate: '" + strings.ReplaceAll(write, "'", "''") + "'] forkSandboxed wait", "RestrictedGlobal"},
		"forking":                 {"[[" + write + "] fork wait] forkSandboxed wait", "RestrictedGlobal"},
		"another way to a file":   {"[Toml decodeFile: 'secret.toml'] forkSandboxed wait", "RestrictedGlobal"},
		"answering a block":       {"[[" + write + "]] forkSandboxed wait value", "RestrictedGlobal"},
		"a block in a block":      {"[[[" + write + "]]] forkSandboxed wait value value", "RestrictedGlobal"},
		"a block made later":      {"[[Compiler evaluate: '[" + strings.ReplaceAll(write, "'", "''") + "]']] forkSandboxed wait value value", "RestrictedGlobal"},
		"forking such a block":    {"[[" + write + "]] forkSandboxed wait fork wait", "RestrictedGlobal"},
		"a sort block":            {"([SortedCollection sortBlock: [:a :b | " + write + ". a < b]] forkSandboxed wait) add: 1; add: 2", "RestrictedGlobal"},
		"a handler block":         {"| h | h := [[:e | " + write + "]] forkSandboxed wait. [1 / 0] on: ZeroDivide do: h", "RestrictedGlobal"},
		"an ensure: block":        {"| h | h := [[" + write + "]] forkSandboxed wait. [1] ensure: h", "RestrictedGlobal"},
		"calling a block of ours": {"| ours | ours := [:b | b value]. [ours value: [" + write + "]] forkSandboxed wait", "RestrictedGlobal"},
		"a block of ours":         {"| ours | ours := [" + write + "]. [ours value] forkSandboxed wait", "RestrictedGlobal"},
		"the callers of a block":  {"| b | b := [[| c | c := thisContext. [c sender isNil] whileFalse: [c := c sender]. c isBlockContext]] forkSandboxed wait. [:x | b value] value: 3", "true"},
		"the process it runs in":  {"[[Process current]] forkSandboxed wait value", "RestrictedGlobal"},
		"its mailbox":             {"[[Process tryReceive]] forkSandboxed wait value", "RestrictedGlobal"},
		"a global of ours":        {"[[Zork := 3]] forkSandboxed wait value", "RestrictedGlobal"},
		"and its value":           {"| b | b := [[Compiler setGlobal: #Point to: 3]] forkSandboxed wait. [b value] fork wait", "RestrictedGlobal"},
		"locals as globals":       {"[[Compiler evaluate: '3' withLocals: (Dictionary new at: #Point put: 3; yourself)]] forkSandboxed wait value", "RestrictedGlobal"},
		"changing a class":        {"[Integer compileAndInstall: 'method: zork [ ^1 ]'] forkSandboxed wait", "RestrictedGlobal"},
		"dependents":              {"[3 addDependent: 4] forkSandboxed wait", "RestrictedGlobal"},
		"dependents of ours":      {"[Point release] forkSandboxed wait", "RestrictedGlobal"},
		"a sandbox in it":         {"[(Sandbox new allow: #('File')) evaluate: '3'] forkSandboxed wait", "File"},
		"less restricted":         {"[([File] forkRestricted: #('System')) wait] forkSandboxed wait", "RestrictedGlobal"},
		"going on regardless":     {"[[Integer compileAndInstall: 'method: isZero [ ^#zork ]'] on: Error do: [:e | e resignalAs: Notification new]. 3 isZero] forkSandboxed wait", "IllegalResumeAttempt"},
		"for ever":                {"(Sandbox new time: 300; evaluate: '[1 / 0] on: Exception do: [:e | e resignalAs: Error new]')", "LimitExceeded"},
		"reading regardless":      {"[[Toml decodeFile: 'secret.toml'] on: RestrictedGlobal do: [:e | e resignalAs: Warning new]] forkSandboxed wait", "IllegalResumeAttempt"},
		"another File":            {"[Compiler setGlobal: #File to: 3. Toml decodeFile: 'secret.toml'] forkSandboxed wait", "RestrictedGlobal"},
		"the class of an object":  {"| p | p := ExternalProcess command: 'true'. [p class run: 'touch' args: #('escaped')] forkSandboxed wait", "RestrictedGlobal"},
		"a new one of its class":  {"| p | p := ExternalProcess command: 'true'. [(p class command: 'touch' args: #('escaped')) start] forkSandboxed wait", "RestrictedGlobal"},
		"instance variables":      {"| s | s := Sandbox new. [s instVarAt: 1] forkSandboxed wait", "RestrictedGlobal"},
		"setting them":            {"| s | s := 1/2. [s instVarAt: 1 put: 99] forkSandboxed wait", "RestrictedGlobal"},
		"becoming something":      {"| s | s := Sandbox new. [s become: Object new] forkSandboxed wait", "RestrictedGlobal"},
		"variables of a method":   {"[[Array new: -1] on: Error do: [:e | e signalerContext receiver]] forkSandboxed wait", "RestrictedGlobal"},
		"and of its caller":       {"[[Array new: -1] on: Error do: [:e | e signalerContext tempAt: 1]] forkSandboxed wait", "RestrictedGlobal"},
	} {
		t.Run(name, func(t *testing.T) {
			if got := evaluate(t, newTestVM(t), test.program); !strings.Contains(got, test.want) {
				t.Errorf("%s\nanswers %s", test.program, got)
			}
			if _, err := os.Stat("escaped"); err == nil {
				t.Errorf("%s\nwrote a file", test.program)
				os.Remove("escaped")
			}
		})
	}
}

// Finalizers run on their own, some time after a garbage collection.
func TestSandboxFinalizer(t *testing.T) {
	t.Chdir(t.TempDir())
	v := newTestVM(t)
	ch := "| ch weak | ch := Channel new: 2. weak := [(WeakReference on: (Array new: 10000)) onFinalize: [:o | " +
		"ch send: 'ran'. File writeFileContents: 'escaped' contents: 'x'. ch send: 'escaped']; yourself] forkSandboxed wait. " +
		"[weak isAlive] whileTrue: [Array new: 100000]. Process sleep: 50. ch receive, ' ', ch size printString"
	if got := evaluate(t, v, ch); got != "'ran 0'" {
		t.Errorf("the finalizer of a sandbox: %s", got)
	}
}

// TestSandboxedEffects sends every message that is declared to have an effect
// on the world outside, and that code in a sandbox can send, from there.
func TestSandboxedEffects(t *testing.T) {
	// These have an effect only on the process, or on what it was given.
	harmless := []string{"Compiler class>>evaluate:", "Compiler class>>evaluate:in:", "Compiler class>>evaluate:withLocals:",
		"Compiler class>>setGlobal:to:"}
	prints := []string{"print", "println", "help", "help:"} // a sandbox limits how much

	v := newTestVM(t)
	visible := strings.Fields(strings.Trim(evaluate(t, v, "([(Object allClasses collect: [:c | c name])] forkSandboxed wait) inject: '' into: [:a :b | a, ' ', b]"), "'"))
	files, err := filepath.Glob("../../lib/*.mag")
	if err != nil {
		t.Fatal(err)
	}
	tried := 0
	for _, file := range files {
		sf, errs := parseTypecheckFile(file)
		if errs > 0 {
			t.Fatal(file)
		}
		for _, c := range sf.Classes {
			if !slices.Contains(visible, c.Name) {
				continue
			}
			for side, methods := range [][]*compiler.MethodDef{c.Methods, c.ClassMethods} {
				for _, m := range methods {
					name := c.Name + []string{"", " class"}[side] + ">>" + m.Selector
					outside := slices.ContainsFunc(m.Effects, func(e *compiler.TypeExpr) bool {
						return e.Name == "IO" || e.Name == "Network" || e.Name == "State"
					})
					if !outside || slices.Contains(harmless, name) || slices.Contains(prints, m.Selector) || c.Name == "Transcript" {
						continue
					}
					receiver := c.Name
					if side == 0 {
						receiver = map[string]string{"Block": "[1]"}[c.Name]
					}
					if receiver == "" {
						t.Errorf("%s: the test needs an instance of the class", name)
						continue
					}
					args := make([]string, len(m.Parameters))
					for i := range args {
						args[i] = "'x'"
					}
					program := fmt.Sprintf("[%s perform: #%s withArguments: {%s}] forkSandboxed wait", receiver, m.Selector, strings.Join(args, ". "))
					tried++
					if got := evaluate(t, v, program); !strings.HasPrefix(got, "'RestrictedGlobal") && !strings.HasPrefix(got, "RestrictedGlobal") {
						t.Errorf("%s\nanswers %s", program, got)
					}
				}
			}
		}
	}
	if tried < 8 {
		t.Errorf("only %d messages with an effect were found", tried)
	}
}

// TestSandboxLimits has code that takes more than its share.
func TestSandboxLimits(t *testing.T) {
	for name, test := range map[string]struct{ sandbox, source, want string }{
		"time":                {"time: 100", "[true] whileTrue", "100 milliseconds"},
		"catching everything": {"time: 100", "[true] whileTrue: [[[true] whileTrue] on: Exception do: [:e | 1]]", "100 milliseconds"},
		"in an ensure: block": {"time: 100", "[[true] whileTrue] ensure: [[true] whileTrue]", "100 milliseconds"},
		"sleeping there":      {"time: 100", "[Process sleep: 100000] ensure: [Process sleep: 100000]", "100 milliseconds"},
		"in a child":          {"time: 100", "[[true] whileTrue] fork wait", "100 milliseconds"},
		"one big array":       {"memory: 1000000", "Array new: 100000000", "1000000 bytes of memory"},
		"one big channel":     {"memory: 1000000", "Channel new: 100000000", "1000000 bytes of memory"},
		"many arrays":         {"memory: 5000000", "| c | c := OrderedCollection new. [true] whileTrue: [c add: (Array new: 10000)]", "5000000 bytes of memory"},
		"many associations":   {"memory: 5000000", "| c | c := OrderedCollection new. [true] whileTrue: [c add: 1 -> 2]", "5000000 bytes of memory"},
		"a list":              {"memory: 5000000", "| c | c := OrderedCollection new. [true] whileTrue: [c add: 1]", "5000000 bytes of memory"},
		"a dictionary":        {"memory: 5000000", "| d i | i := 0. d := Dictionary new. [true] whileTrue: [i := i + 1. d at: i put: i]", "5000000 bytes of memory"},
		"a string":            {"memory: 5000000", "| s | s := 'x'. [true] whileTrue: [s := s, s]", "5000000 bytes of memory"},
		"a chain of blocks":   {"memory: 5000000", "| b | b := []. [true] whileTrue: [| c | c := b. b := [c]]", "5000000 bytes of memory"},
		"a mailbox":           {"memory: 5000000", "| p | p := [Process sleep: 100000] fork. [true] whileTrue: [p send: (Array new: 10000)]", "5000000 bytes of memory"},
		"replacing":           {"memory: 5000000", "| s | s := String new: 1000000. s copyReplaceAll: ' ' with: s", "5000000 bytes of memory"},
		"replacing a Regex":   {"memory: 5000000", "| s | s := String new: 1000000. (Regex compile: ' ') value replaceIn: s with: s", "5000000 bytes of memory"},
		"its groups":          {"memory: 5000000", "(Regex compile: '.*') value replaceIn: (String new: 1000000) with: (String new: 1000000 withAll: $$)", "5000000 bytes of memory"},
		"splitting":           {"memory: 5000000", "(String new: 1000000) split: ' '", "5000000 bytes of memory"},
		"splitting by Regex":  {"memory: 5000000", "(String new: 1000000) splitRegex: ' '", "5000000 bytes of memory"},
		"all matches":         {"memory: 5000000", "(Regex compile: ' ') value findAllIn: (String new: 1000000)", "5000000 bytes of memory"},
		"many patterns":       {"memory: 5000000", "| c | c := OrderedCollection new. [true] whileTrue: [c add: (Regex compile: 'a{1000}')]", "5000000 bytes of memory"},
		"lines":               {"memory: 5000000", "(String new: 1000000 withAll: Character cr) lines", "5000000 bytes of memory"},
		"characters":          {"memory: 5000000", "(String new: 1000000) asArray", "5000000 bytes of memory"},
		"joining":             {"memory: 5000000", "(Array new: 100000) join: (String new: 1000000)", "5000000 bytes of memory"},
		"writing JSON":        {"memory: 5000000", "| a | a := 1. 60 timesRepeat: [a := {a. a}]. Json encode: a", "5000000 bytes of memory"},
		"a JsonWriter":        {"memory: 5000000", "| w | w := JsonWriter new. [true] whileTrue: [w write: 'some text']", "5000000 bytes of memory"},
		"reading JSON":        {"memory: 5000000", "Json decode: '[', (String new: 1000000 withAll: $,)", "5000000 bytes of memory"},
		"writing TOML":        {"memory: 5000000", "| a | a := 1. 60 timesRepeat: [a := {a. a}]. Toml encode: #{'a' -> a}", "5000000 bytes of memory"},
		"copying":             {"memory: 5000000", "| a | a := 0. 20000 timesRepeat: [a := {a}]. a deepCopy", "5000000 bytes of memory"},
		"compiling":           {"memory: 5000000", "Compiler evaluate: (String new: 1000000)", "5000000 bytes of memory"},
		"methods":             {"memory: 5000000", "| c | c := OrderedCollection new. [true] whileTrue: [c add: (Compiler evaluate: '[:x | x]')]", "5000000 bytes of memory"},
		"globals":             {"memory: 5000000", "| i | i := 0. [true] whileTrue: [i := i + 1. Compiler setGlobal: 'X', i printString to: 1]", "5000000 bytes of memory"},
		"symbols":             {"memory: 5000000", "| i | i := 0. [true] whileTrue: [i := i + 1. i printString asSymbol]", "5000000 bytes of memory"},
		"in a child of it":    {"memory: 5000000", "[| c | c := OrderedCollection new. [true] whileTrue: [c add: (Array new: 10000)]] fork wait", "5000000 bytes of memory"},
		"a sandbox in it":     {"memory: 5000000", "(Sandbox new memory: 5000000000) evaluate: '| c | c := OrderedCollection new. [true] whileTrue: [c add: (Array new: 10000)]'", "5000000 bytes of memory"},
		"processes":           {"processes: 10", "| b | b := nil. b := [[b value] fork. [b value] fork. Process sleep: 100000]. b value", "10 processes"},
		"output":              {"output: 1000", "[true] whileTrue: ['' println]", "1000 bytes of output"},
	} {
		t.Run(name, func(t *testing.T) {
			v := newTestVM(t)
			program := fmt.Sprintf("((Sandbox new %s) evaluate: '%s') error", test.sandbox, strings.ReplaceAll(test.source, "'", "''"))
			start := time.Now()
			var got string
			captureStdout(t, func() { got = evaluate(t, v, program) })
			if want := "'LimitExceeded: the sandbox needed more than " + test.want + "'"; got != want {
				t.Errorf("%s\nanswers %s", test.source, got)
			}
			if took := time.Since(start); took > 10*time.Second {
				t.Errorf("it took %s", took)
			}
			if got := evaluate(t, v, "3 + 4"); got != "7" {
				t.Errorf("afterwards, 3 + 4 is %s", got)
			}
		})
	}
}

// Garbage does not count, however much of it there is.
func TestSandboxGarbage(t *testing.T) {
	for _, source := range []string{
		"1 to: 200 do: [:i | Array new: 60000]. 3",
		"1 to: 300000 do: [:i | i -> i]. 3",
		"| c | c := (1 to: 60) collect: [:i | Array new: 6000]. 1 to: 500 do: [:i | Array new: 6000]. 3",
	} {
		if got := evaluate(t, newTestVM(t), "((Sandbox new memory: 10000000) evaluate: '"+source+"') value"); got != "3" {
			t.Errorf("%s\nanswers %s", source, got)
		}
	}
}

// When a sandbox ends, so does what it has started.
func TestSandboxChildren(t *testing.T) {
	const child = "[[true] whileTrue: [ch trySend: 1. Process sleep: 1]] fork. "
	const after = "Process sleep: 200. [ch isEmpty] whileFalse: [ch receive]. Process sleep: 50. ch size"
	for name, program := range map[string]string{
		"terminated": "| ch p | ch := Channel new: 10000. p := [" + child + "Process sleep: 100000] forkSandboxed. Process sleep: 20. p terminate. " + after,
		"finished":   "| ch p | ch := Channel new: 10000. p := [" + child + "3] forkSandboxed. p wait. " + after,
	} {
		if got := evaluate(t, newTestVM(t), program); got != "0" {
			t.Errorf("%s: a child has sent %s messages since", name, got)
		}
	}
}

// Nothing catches running out of Go's stack.
func TestSandboxNesting(t *testing.T) {
	for _, source := range []string{
		"| s | s := '('. 21 timesRepeat: [s := s, s]. Compiler evaluate: s",
		"| s | s := '['. 21 timesRepeat: [s := s, s]. Compiler evaluate: s",
		"| s | s := '#('. 21 timesRepeat: [s := s, s]. Compiler evaluate: s",
		"| s | s := '{'. 21 timesRepeat: [s := s, s]. Compiler evaluate: s",
		"| s | s := 'x := '. 20 timesRepeat: [s := s, s]. Compiler evaluate: '| x | ', s, '3'",
		"| s | s := 'at: 1 put: '. 18 timesRepeat: [s := s, s]. Compiler evaluate: '3 ', s, '3'",
		"| s | s := '['. 21 timesRepeat: [s := s, s]. (Toml decode: 'a = ', s) isFailure ifTrue: [Error signal: 'nested too deeply']",
		"| s | s := '['. 21 timesRepeat: [s := s, s]. (Json decode: s) isFailure ifTrue: [Error signal: 'nested too deeply']",
	} {
		got := evaluate(t, newTestVM(t), "((Sandbox new memory: 2000000000; time: 60000) evaluate: '"+strings.ReplaceAll(source, "'", "''")+"') error")
		if !strings.Contains(got, "nested too deeply") && !strings.Contains(got, "CompilationError") {
			t.Errorf("%s\nanswers %.200s", source, got)
		}
	}
}

func TestSandboxOutputIsHarmless(t *testing.T) {
	out := captureStdout(t, func() {
		evaluate(t, newTestVM(t), `[(String with: (Character value: 27)), '[2J', (String with: (Character value: 8238)), 'x', String tab, 'y' println] forkSandboxed wait`)
	})
	if strings.ContainsAny(out, "\x1b\u202e") {
		t.Errorf("a sandbox printed %q", out)
	}
}

func TestSandboxIsolated(t *testing.T) {
	if runtime.GOOS != "linux" {
		t.Skip("only Linux can isolate a sandbox")
	}
	v := newTestVM(t)
	v.SetIsolatedWorker(vm.IsolatedWorker)
	for source, want := range map[string]string{
		"6 * 7": "Success(42)",
		`{1/3. 2 raisedTo: 100. 3.5. $a. #sym. 'str'. nil. 1->2. Set new add: 3; yourself. (Dictionary new) at: 1 put: 2; yourself. 1 to: 5. 3@4. '12' parseInteger}`: `Success(#((1/3) 1267650600228229401496703205376 3.5 $a #sym 'str' nil 1->2 a Set(3) a Dictionary(1->2) (1 to: 5) 3@4 Success(12)))`,
		"[3]":                     "Failure('a Block cannot leave an isolated sandbox')",
		"#(1) copyWith: [:x | x]": "Failure('a Block cannot leave an isolated sandbox')",
		"Error new":               "Failure('an Error cannot leave an isolated sandbox')",
		"1 / 0":                   "Failure('ZeroDivide: division by zero')",
		"[true] whileTrue":        "Failure('LimitExceeded: the sandbox needed more than 1000 milliseconds')",
		"Array new: 100000000":    "Failure('LimitExceeded: the sandbox needed more than 50000000 bytes of memory')",
		"((1 to: 50) collect: [:n | [n * n] fork]) inject: 0 into: [:a :p | a + p wait]": "Success(42925)",
		"File":                              "Failure('RestrictedGlobal: access to restricted global ''File'' (read) from a restricted process')",
		"Sandbox new evaluateIsolated: '3'": "Failure('RestrictedGlobal: an isolated sandbox is not for a restricted process')",
	} {
		t.Run(source, func(t *testing.T) {
			program := fmt.Sprintf("(Sandbox new time: 1000; memory: 50000000; evaluateIsolated: '%s') printString", strings.ReplaceAll(source, "'", "''"))
			if got := evaluate(t, v, program); got != "'"+strings.ReplaceAll(want, "'", "''")+"'" {
				t.Errorf("answers %s, want %s", got, want)
			}
		})
	}

	// Terminating whoever waits for it ends it.
	start := time.Now()
	evaluate(t, v, "| p | p := [Sandbox new evaluateIsolated: '[true] whileTrue'] fork. Process sleep: 200. p terminate. [p wait] on: Error do: [:e | nil]")
	if time.Since(start) > 5*time.Second {
		t.Errorf("it took %v", time.Since(start))
	}
}

// TestEffectsOfPrimitives checks what the effects of every program are worked
// out from: a method of the library that asks for permission declares an effect.
// TestLibraryDeclaresItsEffects, in types, checks those written in Maggie.
func TestEffectsOfPrimitives(t *testing.T) {
	v := newTestVM(t)
	v.SetPermissions(&vm.Permissions{})
	receivers := map[string]string{"String": "'x'", "ExternalProcess": "(ExternalProcess command: 'x')", "HttpServer": "(HttpServer new: 0)",
		"HttpClient": "HttpClient new", "Cli::Command": "(Cli::Command named: 'x')", "Compiler": "Compiler", "Node": "Node"}
	files, err := filepath.Glob("../../lib/*.mag")
	if err != nil {
		t.Fatal(err)
	}
	more, err := filepath.Glob("../../lib/Cli/*.mag")
	if err != nil {
		t.Fatal(err)
	}
	tried, declared := 0, 0
	for _, file := range append(files, more...) {
		sf, errs := parseTypecheckFile(file)
		if errs > 0 {
			t.Fatal(file)
		}
		for _, c := range sf.Classes {
			name := c.Name
			if sf.Namespace != nil {
				name = sf.Namespace.Name + "::" + name
			}
			for side, methods := range [][]*compiler.MethodDef{c.Methods, c.ClassMethods} {
				receiver := name
				if side == 0 {
					receiver = receivers[name]
				}
				if receiver == "" {
					continue
				}
				for _, m := range methods {
					if len(m.Effects) > 0 {
						declared++
						continue
					}
					args := make([]string, len(m.Parameters))
					for i := range args {
						args[i] = "'x'"
					}
					program := fmt.Sprintf("[%s perform: #%s withArguments: {%s}. 0] on: Exception do: [:e | e class name]", receiver, m.Selector, strings.Join(args, ". "))
					tried++
					if got := evaluate(t, v, program); strings.Contains(got, "PermissionDenied") {
						t.Errorf("%s>>%s asks for permission and declares no effect", name, m.Selector)
					}
				}
			}
		}
	}
	if tried < 150 || declared < 50 {
		t.Errorf("tried only %d messages, and passed over %d that declare an effect", tried, declared)
	}
}

// A deep structure does not use up Go's stack, which nothing could catch.
func TestDeepCopyOfDeepObjects(t *testing.T) {
	for _, step := range []string{"{a}", "1 -> a", "(OrderedCollection new add: a; yourself)", "#{#k -> a}", "1 / 3 -> a"} {
		source := "| a n | a := 0. 300000 timesRepeat: [a := " + step + "]. a := a deepCopy. 7"
		if got := evaluate(t, newTestVM(t), "((Sandbox new memory: 2000000000; time: 60000) evaluate: '"+source+"') value"); got != "7" {
			t.Errorf("%s\nanswers %s", source, got)
		}
	}
}
