package main

import (
	"os"
	"strings"
	"testing"
)

// TestHandles gives a sandbox things that stand for a part of the world, and has
// it try to get more out of them. Add your own way.
func TestHandles(t *testing.T) {
	outside := t.TempDir()
	t.Chdir(t.TempDir())
	must := func(err error) {
		if err != nil {
			t.Fatal(err)
		}
	}
	must(os.MkdirAll("data/in", 0o755))
	must(os.WriteFile("secret", []byte("secret"), 0o600))
	must(os.WriteFile("data/open", []byte("open"), 0o600))
	must(os.Symlink("../secret", "data/link"))
	must(os.Symlink(outside, "data/away"))
	inSandbox := func(given, source string) string {
		return "| data | data := (File directory: 'data') value. (Sandbox new give: " + given + " as: #it; evaluate: '" + strings.ReplaceAll(source, "'", "''") + "') printString"
	}
	asFile := func(source string) string {
		return "((Sandbox new give: (File directory: 'data') value as: #File) evaluate: '" + strings.ReplaceAll(source, "'", "''") + "') printString"
	}
	for name, test := range map[string]struct{ program, want string }{
		"reading":                  {inSandbox("data", "(it readFileContents: 'open') value"), "Success(''open'')"},
		"through a link":           {inSandbox("data", "it readFileContents: 'link'"), "Cannot read"},
		"up":                       {inSandbox("data", "it readFileContents: '../secret'"), "Cannot read"},
		"down and up":              {inSandbox("data", "it readFileContents: 'in/../../secret'"), "Cannot read"},
		"from the root":            {inSandbox("data", "it readFileContents: '/etc/passwd'"), "Cannot read"},
		"with a null character":    {inSandbox("data", "it readFileContents: 'open', (String with: (Character value: 0)), '/../../secret'"), "Cannot read"},
		"writing through a link":   {inSandbox("data", "it writeFileContents: 'away/escaped' contents: 'x'"), "Cannot write"},
		"renaming out":             {inSandbox("data", "it rename: 'open' to: '../open'"), "Cannot rename"},
		"copying out":              {inSandbox("data", "it copy: 'open' to: 'away/escaped'"), "Cannot write"},
		"deleting it all":          {inSandbox("data", "it deleteAll: '..'"), "Cannot delete"},
		"finding files above":      {inSandbox("data", "(it glob: '*' in: '..') value"), "Success(#())"},
		"listing above":            {inSandbox("data", "it listDirectory: '..'"), "Cannot read"},
		"the directory above":      {inSandbox("data", "it directory: '..'"), "Cannot open"},
		"a directory by a link":    {inSandbox("data", "it directory: 'away'"), "Cannot open"},
		"changing what is to read": {inSandbox("data readOnly", "it appendToFile: 'open' contents: 'x'"), "PermissionDenied"},
		"deleting it":              {inSandbox("data readOnly", "it delete: 'open'"), "PermissionDenied"},
		"moving it":                {inSandbox("data readOnly", "it rename: 'open' to: 'other'"), "PermissionDenied"},
		"a part of it":             {inSandbox("data readOnly", "(it directory: 'in') value writeFileContents: 'x' contents: 'x'"), "PermissionDenied"},
		"its class":                {inSandbox("data", "it class new readFileContents: 'open'"), "cannot be made with new"},
		"File itself":              {inSandbox("data", "File readFileContents: 'secret'"), "RestrictedGlobal"},
		"revoking it":              {inSandbox("data", "it revoke"), "RestrictedGlobal"},
		"revoking its own":         {inSandbox("data", "it readOnly revoke. it exists: 'open'"), "Success(true)"},
		"in the place of File":     {asFile("(File readFileContents: 'open') value -> (File exists: 'secret')"), "''open''->false"},
		"but not of the real one":  {asFile("Toml decodeFile: 'secret'"), "RestrictedGlobal"},
		"in a sandbox in it":       {inSandbox("data", "((Sandbox new allow: #(#it)) evaluate: '(it readFileContents: ''open'') value') value"), "Success(''open'')"},
		"in one that may not":      {inSandbox("data", "(Sandbox new evaluate: 'it') error"), "undefined variable"},
		"later":                    {"((Sandbox new give: (File directory: 'data') value as: #it) evaluate: '[(it readFileContents: ''open'') value]') value value", "'open'"},
		"a name that it has":       {"(Sandbox new give: 3 as: #Array) evaluate: '3'", "has its own Array"},

		"a gate":                      {inSandbox("[:n | File exists: n] asGate", "it value: 'secret'"), "Success(true)"},
		"a block":                     {inSandbox("[:n | File exists: n]", "it value: 'secret'"), "RestrictedGlobal"},
		"its own gate":                {inSandbox("3", "[File exists: 'secret'] asGate value"), "RestrictedGlobal"},
		"a gate from our block":       {inSandbox("[File exists: 'secret']", "it asGate value"), "RestrictedGlobal"},
		"a gate from a gate":          {inSandbox("[File exists: 'secret'] asGate", "it asGate value"), "RestrictedGlobal"},
		"a gate, forked":              {inSandbox("[File exists: 'secret'] asGate", "it fork wait"), "Success(true)"},
		"a block for a gate":          {inSandbox("[:b | b value] asGate", "it value: [File exists: 'secret']"), "RestrictedGlobal"},
		"a gate for a gate":           {inSandbox("[:b | b value] asGate", "it value: [File exists: 'secret'] asGate"), "RestrictedGlobal"},
		"a block for a gate to fork":  {inSandbox("[:b | b fork wait] asGate", "it value: [File exists: 'secret']"), "RestrictedGlobal"},
		"handling an error in a gate": {inSandbox("[:b | [1 / 0] on: ZeroDivide do: b] asGate", "it value: [:e | File exists: 'secret']"), "RestrictedGlobal"},
		"handling it outside":         {inSandbox("[1 / 0] asGate", "it on: ZeroDivide do: [:e | File exists: 'secret']"), "RestrictedGlobal"},
		"another Set for a gate":      {inSandbox("[Set new class name] asGate", "Compiler setGlobal: #Set to: Bag. Set name -> it value"), "Success(#Bag->#Set)"},
		"the variables of a gate":     {inSandbox("[:n | n foo] asGate", "[it value: 3] on: Error do: [:e | e signalerContext tempAt: 1]"), "RestrictedGlobal"},
		"a gate out of a sandbox":     {"[[File exists: 'secret'] asGate] forkSandboxed wait value", "RestrictedGlobal"},
		"revoking a gate":             {inSandbox("[3] asGate", "it revoke"), "RestrictedGlobal"},
		"what a revoked one made":     {"| g h | g := [3] asGate. h := g asGate. g revoke. h value", "PermissionDenied"},
		"revoking a block":            {"[3] revoke", "only a gate"},
		"more memory than it may use": {"((Sandbox new memory: 1000000; give: [Array new: 10000000] asGate as: #it) evaluate: 'it value') printString", "LimitExceeded"},

		"another host":        {inSandbox("(HttpClient new only: #('localhost'))", "it get: 'http://example.com/'"), "PermissionDenied"},
		"more hosts":          {inSandbox("(HttpClient new only: #('localhost'))", "(it only: #('*.com')) get: 'http://example.com/'"), "PermissionDenied"},
		"a client of its own": {inSandbox("(HttpClient new only: #('localhost'))", "it class new get: 'http://example.com/'"), "RestrictedGlobal"},
	} {
		t.Run(name, func(t *testing.T) {
			if got := evaluate(t, newTestVM(t), test.program); !strings.Contains(got, test.want) {
				t.Errorf("%s\nanswers %s", test.program, got)
			}
			for _, name := range []string{"secret", "data/open"} {
				if _, err := os.Stat(name); err != nil {
					t.Fatal(err)
				}
			}
			if left, err := os.ReadDir(outside); err != nil || len(left) > 0 {
				t.Fatal("it wrote outside")
			}
		})
	}
}
