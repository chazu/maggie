package main

import (
	"net/http"
	"net/http/httptest"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
)

// TestPermissions runs programs as a user does, with and without permission.
func TestPermissions(t *testing.T) {
	elsewhere := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) { _, _ = w.Write([]byte("elsewhere")) }))
	t.Cleanup(elsewhere.Close)
	web := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if r.URL.Path == "/away" {
			http.Redirect(w, r, elsewhere.URL, http.StatusFound)
		}
		_, _ = w.Write([]byte("here"))
	}))
	t.Cleanup(web.Close)
	host := strings.TrimPrefix(web.URL, "http://")

	program := func(body string) string { return "Main subclass: Object\n  classMethod: start [ " + body + " ]\n" }
	const (
		read     = "(File readFileContents: 'data/a.txt') println"
		write    = "(File writeFileContents: 'out/b.txt' contents: 'x') println"
		escalate = "(File writeFileContents: 'maggie.toml' contents: 'x') println"
		run      = "(ExternalProcess run: 'echo' args: #('ran')) println"
		env      = "(System env: 'PERMISSION_TEST') println"
	)
	get := func(path string) string { return "(HttpClient new get: '" + web.URL + path + "') value body println" }
	for _, test := range []struct{ name, body, permissions, args, want string }{
		{"nothing", read, "", "run", "may not read data/a.txt; --allow-read=data/a.txt would allow it"},
		{"a flag", read, "", "run --allow-read=data", "Success('secret')"},
		{"a flag in front", read, "", "--allow-read=data run", "Success('secret')"},
		{"another folder", read, "", "run --allow-read=out", "may not read data/a.txt"},
		{"writing is not reading", read, "", "run --allow-write", "may not read data/a.txt"},
		{"everything", read, "", "run -A", "Success('secret')"},
		{"maggie.toml", read, "read = ['data']", "run", "Success('secret')"},
		{"all in maggie.toml", read, "read = true", "run", "Success('secret')"},
		{"none in maggie.toml", read, "read = false", "run", "may not read"},
		{"flags replace maggie.toml", read, "read = true", "run --allow-env", "may not read"},
		{"-m", read, "read = ['data']", "-m Main.start", "Success('secret')"},
		{"mag test", read, "read = ['data']", "test", "Success('secret')"},
		{"mag test without", read, "", "test", "may not read"},
		{"a wrong kind", read, "reed = true", "run", `[permissions] has no "reed"`},
		{"a wrong value", read, "read = 'data'", "run", "a permission is true, false or an array of names"},
		{"an empty name", read, "read = ['']", "run", "a permission is true, false or an array of names"},
		{"a wrong flag", read, "", "run --allow-reed", "there is no flag --allow-reed"},
		{"writing", write, "", "run", "may not write out/b.txt"},
		{"writing with permission", write, "write = ['out']", "run", "Success('out/b.txt')"},
		{"more permissions", escalate, "write = ['.']", "run", "may not write maggie.toml"},
		{"running", run, "", "run", "may not run echo"},
		{"running with permission", run, "run = ['echo']", "run", "Success('ran\n')"},
		{"the environment", env, "", "run", "may not read the environment variable PERMISSION_TEST"},
		{"the environment with permission", env, "env = ['PERMISSION_TEST']", "run", "known"},
		{"the network", get("/"), "", "run", "may not connect to " + host},
		{"the network with permission", get("/"), "net = ['" + host + "']", "run", "here"},
		{"a redirect", get("/away"), "net = ['" + host + "']", "run", "may not connect to " + strings.TrimPrefix(elsewhere.URL, "http://")},
		{"a redirect with permission", get("/away"), "net = ['127.0.0.1']", "run", "elsewhere"},
		{"a server", "(HttpServer new: 0) start println", "net = ['localhost']", "run", "may not listen at :0"},
		{"handling it", "[" + read + "] on: PermissionDenied do: [:e | 'handled' println]", "", "run", "handled"},
		{"a sandbox", "(Sandbox new allow: #('File'); evaluate: 'File exists: ''/etc''') println", "", "run", "PermissionDenied: this program may not read /etc"},
	} {
		t.Run(test.name, func(t *testing.T) {
			t.Parallel()
			dir := t.TempDir()
			for name, text := range map[string]string{
				"src/Main.mag": program(test.body), "data/a.txt": "secret", "out/.keep": "",
				"maggie.toml": "[project]\nname = 'x'\n[source]\nentry = 'Main.start'\n[test]\nentry = 'Main.start'\n[permissions]\n" + test.permissions + "\n",
			} {
				if err := os.MkdirAll(filepath.Dir(filepath.Join(dir, name)), 0o755); err != nil {
					t.Fatal(err)
				}
				if err := os.WriteFile(filepath.Join(dir, name), []byte(text), 0o600); err != nil {
					t.Fatal(err)
				}
			}
			cmd := exec.Command(os.Args[0], strings.Fields(test.args)...)
			cmd.Dir, cmd.Env = dir, append(os.Environ(), "TEST_AS_MAG=1", "PERMISSION_TEST=known")
			out, _ := cmd.CombinedOutput()
			if !strings.Contains(string(out), test.want) {
				t.Errorf("mag %s with %s\nprinted %q\nbut want %q", test.args, test.permissions, out, test.want)
			}
		})
	}
}

// The scripts in maggie.toml are commands for a shell, and `mag test` in a
// project that somebody has just cloned must not run them.
func TestPermissions_Scripts(t *testing.T) {
	dir := t.TempDir()
	write := func(permissions string) {
		text := "[project]\nname = 'x'\n[test]\nentry = 'Object.printString'\n[scripts]\npretest = 'echo from the script'\n[permissions]\n" + permissions
		if err := os.WriteFile(filepath.Join(dir, "maggie.toml"), []byte(text), 0o600); err != nil {
			t.Fatal(err)
		}
	}
	for permissions, want := range map[string]string{"": "may not run its pretest script", "run = ['sh']": "from the script\n"} {
		write(permissions)
		cmd := exec.Command(os.Args[0], "test")
		cmd.Dir, cmd.Env = dir, append(os.Environ(), "TEST_AS_MAG=1")
		if out, _ := cmd.CombinedOutput(); !strings.Contains(string(out), want) || permissions == "" && strings.HasPrefix(string(out), "from") {
			t.Errorf("with %q: %s", permissions, out)
		}
	}
}
