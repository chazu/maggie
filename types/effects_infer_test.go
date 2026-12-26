package types

import (
	"fmt"
	"strings"
	"testing"

	"github.com/chazu/maggie/compiler"
)

func mustParse(t *testing.T, source string) *compiler.SourceFile {
	t.Helper()
	sf, err := compiler.ParseSourceFileFromString(source)
	if err != nil {
		t.Fatalf("%v in\n%s", err, source)
	}
	return sf
}

const effectClasses = `Base subclass: Object
  instanceVars: total store <Channel>
  classVars: Count
  method: helper: p [ [:q | self deeper: q] value: p ]
  method: deeper: q [ q isNil ifTrue: [^q]. ^File readFileContents: q ]
  method: loop: n [ ^n = 0 ifTrue: [self deeper: 'x'] ifFalse: [self loop: n - 1] ]
  method: harmless [ ^total ]
  method: draw [ ^nil ]
  method: tidy ! <IO> [ File deleteAll: 'x' ]
  method: bump [ Count := 1 ]
  classMethod: make ^<Base> [ ^self new ]

Loud subclass: Base
  method: initialize [ super initialize. 'made' println ]
  method: draw [ 'loud' println ]
  method: printOn: aStream [ File exists: 'x' ]

Sizes protocol
  measure ^<Integer> ! <Network>.

Noisy trait
  method: hush [ 'hush' println ]
  method: shout [ self words println ]

Crier subclass: Object
  include: Noisy
  method: words [ ^'hear' ]
`

// TestEffects checks what is reported of a method, by its body.
func TestEffects(t *testing.T) {
	for _, test := range []struct{ params, declared, body, want string }{
		// What it does itself
		{"", "Pure", "^3 + 4", ""},
		{"", "Pure", "File deleteAll: 'x'", "has the effect <IO>: File class>>deleteAll:"},
		{"", "IO", "File deleteAll: 'x'", ""},
		{"", "Network", "File deleteAll: 'x'", "is declared <Network>, but deleteAll: has the effect <IO>"},
		{"", "Pure", "3 println", "<IO>"},
		{"", "Pure", "Transcript show: 'a'; cr", "<IO>"},
		{"", "Pure", "^System env: 'HOME'", "<IO>"},
		{"", "Pure", "^HttpClient new get: 'http://x'", "<Network>"},
		{"", "Pure", "[3] fork", "<Process>"},
		{"", "Process", "^[3] fork wait", ""},
		{"", "Pure", "Channel new send: 3", "<Process>"},
		{"", "Pure", "^Compiler evaluate: '3'", "<IO, Network, Process, State>"},
		{"", "IO, Network", "^Compiler evaluate: '3'", "has the effect <Process, State>"},

		// Wherever in the body it is
		{"", "Pure", "^#(1 2) collect: [:e | e = 1 ifTrue: [File exists: 'x']]", "<IO>"},
		{"", "Pure", "^{1. File exists: 'x'}", "<IO>"},
		{"", "Pure", "^3 max: (File exists: 'x')", "<IO>"},
		{"", "Pure", "^OrderedCollection new add: (File exists: 'x'); yourself", "<IO>"},

		// Variables
		{"", "Pure", "| n | n := 0. #(1 2) do: [:e | n := n + e]. ^n", ""},
		{"", "Pure", "total := 3", ""},
		{"", "Pure", "Count := 3", "assigning Count, which is not its own variable, has the effect <State>"},
		{"", "IO", "Somewhere := 3", "<State>"},
		{"", "State", "Count := 3", ""},
		{"", "Pure", "| f | f := File. ^f exists: 'x'", "<IO>"},
		{"b", "Pure", "| f | f := 3. b ifTrue: [f := File]. ^f exists: 'x'", "<IO>"},
		{"", "Pure", "| f | f := 3. [f exists: 'x'] value. f := File", "<IO>"},

		// What it calls
		{"", "Pure", "^self harmless", ""},
		{"", "Pure", "^self helper: 'x'", "helper: has the effect <IO>: Base>>helper:, Base>>deeper:, File class>>readFileContents:"},
		{"", "Pure", "^self loop: 3", "<IO>"},
		{"", "Pure", "^self tidy", "has the effect <IO>: Base>>tidy"},
		{"", "Pure", "self bump", "<State>"},
		{"", "Pure", "^Base new helper: 'x'", "<IO>"},
		{"", "Pure", "^Base make helper: 'x'", "<IO>"},
		{"", "Pure", "^self class make", "may have the effect <IO>: Base class>>make, Loud>>initialize"},
		{"", "Pure", "Loud new", "has the effect <IO>: Loud>>initialize"},
		{"", "Pure", "^Base new", ""},
		{"", "Pure", "^Crier new hush", "Noisy>>hush"},

		// Subclasses
		{"", "Pure", "self draw", "may have the effect <IO>: Loud>>draw"},
		{"", "Pure", "Base new draw", ""},
		{"x <Base>", "Pure", "x draw", "may have the effect <IO>: Loud>>draw"},
		{"x <Loud>", "Pure", "^x printString", "has the effect <IO>: Loud>>printOn:"},

		// Unknown receivers
		{"x", "Pure", "^x deleteAll: 'x'", "has the effect <IO>"},
		{"x", "Pure", "^x close", "has the effect <Process>: Channel>>close"},
		{"x", "Process", "UnixSocketClient. ^x close", "may have the effect <IO>: SocketConnection>>close. If the receiver is something else, declare its type"},
		{"x <Channel>", "Process", "x close", ""},
		{"", "Process", "store close", ""},
		{"x", "Pure", "^x + 1", ""},
		{"x", "Pure", "^x size", ""},
		{"x", "Pure", "x add: 3", ""},
		{"x", "Process", "Mutex new. ^x critical: [3]", ""},
		{"x <Sizes>", "Pure", "^x measure", "has the effect <Network>"},

		// Selectors that are values
		{"", "Pure", "^File perform: #exists: with: 'x'", "<IO>"},
		{"", "Pure", "^3 perform: #+ with: 4", ""},
		{"s", "Pure", "^3 perform: s", "perform: with a selector that is not a literal may have the effect <IO, Network, Process, State>"},
		{"x", "Pure", "^x primSend: 3", "primSend: (which the library keeps to itself) may have"},

		{"", "Pure, IO", "^3", "declared <Pure>, which means that it has no other effects"},
		{"", "Quiet", "^3", "unknown effect <Quiet>"},
	} {
		name := "test"
		if test.params != "" {
			name = "test: " + test.params
		}
		source := effectClasses + fmt.Sprintf("\nBase subclass: Object\n  method: %s ! <%s> [\n    %s ]\n", name, test.declared, test.body)
		c := NewChecker(testVM())
		c.CheckSourceFile(mustParse(t, source))
		var got []string
		for _, d := range c.Diagnostics {
			if d.Kind == "effect" {
				got = append(got, d.Message)
			}
		}
		text := strings.Join(got, "\n")
		if test.want == "" && text != "" || !strings.Contains(text, test.want) {
			t.Errorf("! <%s> [ %s ]\nreports %q\nbut want %q", test.declared, test.body, text, test.want)
		}
	}
}

// TestEffectPosition checks that a report points at the message, and that what a
// method does is found in other files.
func TestEffectPosition(t *testing.T) {
	c := NewChecker(testVM())
	files := []*compiler.SourceFile{
		mustParse(t, "namespace: 'App'\nimport: 'Lib'\n\nJob subclass: Object\n  method: run ! <Pure> [\n      | x |\n      x := 3.\n      Tool new use: x\n  ]\n"),
		mustParse(t, "namespace: 'Lib'\n\nTool subclass: Object\n  method: use: x [ File exists: x ]\n"),
	}
	for _, sf := range files {
		c.DeclareTypes(sf)
	}
	c.Path = "job.mag"
	c.CheckSourceFile(files[0])
	want := "job.mag:8:7: run is declared <Pure>, but use: has the effect <IO>: Lib::Tool>>use:, File class>>exists:"
	if len(c.Diagnostics) != 1 || c.Diagnostics[0].String() != want {
		t.Errorf("got %v\nbut want %s", c.Diagnostics, want)
	}
}

// TestExtendedClass checks that a file can add methods to a library class
// without the rest of the class being forgotten.
func TestExtendedClass(t *testing.T) {
	c := NewChecker(testVM())
	c.CheckSourceFile(mustParse(t, `String subclass: SequenceableCollection
  method: shout [ self asUppercase println ]
  method: loud ! <Pure> [ ^self asUppercase ]

Caller subclass: Object
  method: one ! <Pure> [ 'a' shout ]
  method: two ! <Pure> [ 'a' println ]
`))
	if len(c.Diagnostics) != 2 || !strings.Contains(c.Diagnostics[0].Message, "String>>shout, String>>println") {
		t.Errorf("got %v", c.Diagnostics)
	}
}
