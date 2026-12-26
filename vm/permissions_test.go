package vm

import (
	"go/ast"
	"go/parser"
	"go/token"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

// reachesOut are the functions of Go's library that use something outside the
// program, by package.
var reachesOut = map[string]string{
	"os": ` Chdir Chmod Chown Chtimes Create CreateTemp DirFS Environ FindProcess Getenv Hostname Lchown Link
		LookupEnv Lstat Mkdir MkdirAll MkdirTemp Open OpenFile OpenInRoot OpenRoot ReadDir ReadFile Readlink Remove
		RemoveAll Rename Setenv StartProcess Stat Symlink Truncate Unsetenv UserCacheDir UserConfigDir UserHomeDir WriteFile `,
	"exec":     " Command CommandContext LookPath ",
	"net":      " Dial DialTCP DialTimeout DialUDP DialUnix Dialer Listen ListenConfig ListenPacket ListenTCP ListenUDP ListenUnix LookupAddr LookupHost LookupIP ",
	"http":     " Client DefaultClient DefaultTransport Dir Get Head ListenAndServe ListenAndServeTLS Post PostForm Serve ServeFile Transport ",
	"filepath": " EvalSymlinks Glob Walk WalkDir ",
	"syscall":  " Exec ForkExec Kill Open ",
}

// asks are the functions that ask for permission.
const asks = " mayRead mayWrite mayReplace mayConnect mayRequest mayRun mayKnow visibleFiles "

// needNotAsk are functions that reach out and leave the asking to someone else.
var needNotAsk = map[string]string{
	"permissions.go":     "it decides",
	"image_reader.go":    "mag loads images",
	"image_writer.go":    "saveImage: asks",
	"file_in.go":         "fileIn: and fileInAll: ask",
	"node_identity.go":   "it reads this node's own key",
	"node.go":            "listenAt: and connect: ask",
	"isolated.go":        "it starts this program, with no rights",
	"isolated_linux.go":  "it gives up what it has",
	"buildEnv":           "begin asks",
	"HandleForkedPanic":  "it reads MAGGIE_DEBUG",
	`"new"`:              "HttpClient: each request asks",
	`"hostname"`:         "it is no secret",
	`"workingDirectory"`: "it is no secret",
	`"primClose"`:        "it removes the socket that listenAt: made",
}

// TestPermissionsAreAsked finds the functions in this package that reach outside
// the program, and checks that each asks for permission. A primitive is a
// function for itself.
func TestPermissionsAreAsked(t *testing.T) {
	files, err := filepath.Glob("*.go")
	if err != nil {
		t.Fatal(err)
	}
	found := 0
	for _, file := range files {
		if strings.HasSuffix(file, "_test.go") || needNotAsk[file] != "" {
			continue
		}
		fset := token.NewFileSet()
		tree, err := parser.ParseFile(fset, file, nil, 0)
		if err != nil {
			t.Fatal(err)
		}
		// check looks at one function, and at those inside it unless they are
		// primitives.
		var check func(name string, body ast.Node)
		check = func(name string, body ast.Node) {
			var reaches []string
			asked := false
			ast.Inspect(body, func(n ast.Node) bool {
				switch n := n.(type) {
				case *ast.CallExpr:
					if f, ok := n.Fun.(*ast.SelectorExpr); ok {
						asked = asked || strings.Contains(asks, " "+f.Sel.Name+" ")
						if strings.HasPrefix(f.Sel.Name, "Add") && strings.Contains(f.Sel.Name, "Method") && len(n.Args) == 3 {
							selector, _ := n.Args[1].(*ast.BasicLit)
							if selector != nil {
								check(selector.Value, n.Args[2])
								return false
							}
						}
					}
				case *ast.SelectorExpr:
					if p, ok := n.X.(*ast.Ident); ok && slices.Contains(strings.Fields(reachesOut[p.Name]), n.Sel.Name) {
						reaches = append(reaches, fset.Position(n.Pos()).String()+": "+p.Name+"."+n.Sel.Name)
					}
				}
				return true
			})
			found += len(reaches)
			if _, ok := needNotAsk[name]; len(reaches) > 0 && !asked && !ok {
				t.Errorf("%s does not ask for permission\n%s", name, strings.Join(reaches, "\n"))
			}
		}
		for _, d := range tree.Decls {
			if f, ok := d.(*ast.FuncDecl); ok && f.Body != nil {
				check(f.Name.Name, f.Body)
			}
		}
	}
	if found < 40 {
		t.Errorf("found only %d places that reach out", found)
	}
}

func TestPermissions_Files(t *testing.T) {
	dir, err := filepath.EvalSymlinks(t.TempDir())
	if err != nil {
		t.Fatal(err)
	}
	for _, name := range []string{"in/deep", "out"} {
		if err := os.MkdirAll(filepath.Join(dir, name), 0o755); err != nil {
			t.Fatal(err)
		}
	}
	for link, target := range map[string]string{
		"in/up": "..", "in/out": dir + "/out", "in/dangling": "../out/new", "in/here": "deep",
		"in/loop": "loop", "in/deep/back": "../../in", "also": "in", "in/chain": "out", "in/twice": "chain/..",
	} {
		if err := os.Symlink(target, filepath.Join(dir, link)); err != nil {
			t.Fatal(err)
		}
	}
	t.Chdir(dir)
	p := &Permissions{}
	p.Allow("read", dir+"/in")
	p.Allow("write", "in")
	p.Allow("write", "out/one")

	for path, want := range map[string]string{ // "" if not allowed
		"in":                   "in",
		"in/":                  "in",
		"./in//new":            "in/new",
		"in/new/newer":         "in/new/newer",
		"out/../in/x":          "in/x",
		"also/x":               "in/x",
		"in/here/x":            "in/deep/x",
		"in/deep/back/deep/x":  "in/deep/x",
		"out/one":              "out/one",
		"out/one/two":          "out/one/two",
		"in/up/in/x":           "in/x",
		"":                     "",
		".":                    "",
		"/":                    "",
		"in/..":                "",
		"in/../out/x":          "",
		"innocent":             "",
		"in/up/out/x":          "",
		"in/out":               "",
		"in/out/x":             "",
		"in/dangling":          "",
		"in/chain/x":           "",
		"in/twice":             "",
		"in/loop":              "",
		"in/loop/x":            "",
		"out/oneself":          "",
		"in/nothing/../../out": "",
		"in/maggie.toml":       "",
		"in/deep/Maggie.TOML":  "",
		"in/.maggie/node.key":  "",
		"in/.maggie":           "",
		"in/my.maggie":         "in/my.maggie",
	} {
		real, ok := realPath(path, true)
		if ok = ok && p.allowsPath("write", real); ok != (want != "") || ok && real != filepath.Join(dir, want) {
			t.Errorf("%q: %q %t, want %q", path, real, ok, want)
		}
	}

	// To delete or rename a link is to change the folder it is in.
	for path, want := range map[string]string{"in/out": "in/out", "in/dangling": "in/dangling", "in/out/": "in/out", "in/out/x": "", "in/up/out": "", "in/here/x": "in/deep/x", "also": ""} {
		real, ok := realPath(path, false)
		if ok = ok && p.allowsPath("write", real); ok != (want != "") || ok && real != filepath.Join(dir, want) {
			t.Errorf("to replace %q: %q %t, want %q", path, real, ok, want)
		}
	}

	if !p.allowsPath("read", dir+"/in/maggie.toml") || p.allowsPath("read", dir+"/in/.maggie/node.key") || p.allowsPath("read", dir+"/out/one") {
		t.Error("reading")
	}
	p.Allow("write", "in/maggie.toml")
	if !p.allowsPath("write", dir+"/in/maggie.toml") {
		t.Error("maggie.toml was allowed by its name")
	}
}

func TestPermissions_Addresses(t *testing.T) {
	p := &Permissions{}
	for _, name := range []string{"api.example.com", "*.Example.org", "localhost:7400", ":8080", "[::1]:99", "10.0.0.1"} {
		p.Allow("net", name)
	}
	for address, want := range map[string]bool{
		"api.example.com:443": true, "API.example.com.:80": true, "example.com:443": false, "api.example.com.evil.com:443": false,
		"a.example.org:1": true, "example.org:1": false, "evilexample.org:1": false, "localhost:7400": true, "localhost:80": false,
		":8080": true, "example.net:8080": false, ":80": false, "[::1]:99": true, "[::1]:98": false, "10.0.0.1:5": true, "10.0.0.11:5": false,
		"nonsense": false, "": false,
	} {
		if p.allowsAddress(address) != want {
			t.Errorf("%q: %t", address, !want)
		}
	}
}

func TestPermissions_Programs(t *testing.T) {
	dir := t.TempDir()
	if err := os.WriteFile(filepath.Join(dir, "tool"), []byte("#!/bin/sh\n"), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, "sh"), []byte("#!/bin/sh\n"), 0o755); err != nil {
		t.Fatal(err)
	}
	p := &Permissions{}
	p.Allow("run", "sh")
	p.Allow("run", dir+"/tool")
	for _, test := range []struct {
		command, dir string
		want         bool
	}{
		{"sh", "", true}, {"sh", dir, true}, {"./sh", dir, false}, {dir + "/sh", "", false}, {"ls", "", false},
		{"./tool", dir, true}, {dir + "/tool", "/", true}, {"./tool", "", false}, {"tool", "", false},
	} {
		if p.AllowsProgram(test.command, test.dir) != test.want {
			t.Errorf("%s in %q: %t", test.command, test.dir, !test.want)
		}
	}
}
