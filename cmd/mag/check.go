package main

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"io"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"
	"time"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/manifest"
	"github.com/chazu/maggie/pipeline"
	"github.com/chazu/maggie/types"
	"github.com/chazu/maggie/vm"
)

// Problem is something that `mag check` found.
type Problem struct {
	Kind    string `json:"kind"` // see checkKinds
	File    string `json:"file,omitempty"`
	Line    int    `json:"line,omitempty"`
	Column  int    `json:"column,omitempty"`
	Message string `json:"message"`
	Output  string `json:"output,omitempty"` // a trace, or the end of what was printed
}

func (p Problem) String() string {
	var b strings.Builder
	if p.File != "" {
		b.WriteString(p.File)
		if p.Line > 0 {
			fmt.Fprintf(&b, ":%d:%d", p.Line, p.Column)
		}
		b.WriteString(": ")
	}
	fmt.Fprintf(&b, "%s: %s", p.Kind, p.Message)
	if p.Output != "" {
		b.WriteString("\n    " + strings.ReplaceAll(strings.TrimRight(p.Output, "\n"), "\n", "\n    "))
	}
	return b.String()
}

// checkKinds are the kinds of problems, in the order they are looked for.
var checkKinds = [][2]string{
	{"syntax", "the file does not parse"},
	{"format", "`mag fmt` would change the file"},
	{"load", "the program does not load"},
	{"name", "a name is not defined, or nothing implements a message"},
	{"type", "the types do not fit"},
	{"effect", "a method does more than it declares"},
	{"example", "a ```test in a comment does not hold"},
	{"test", "`mag test` fails"},
}

// checkReport is what `mag check --json` prints.
type checkReport struct {
	OK       bool      `json:"ok"`
	Files    int       `json:"files"`    // how many were checked
	Examples int       `json:"examples"` // how many ran
	Tests    string    `json:"tests"`    // "passed", "failed", or "none" if there are none for what was checked
	Skipped  []string  `json:"skipped"`  // the kinds of problems that were not looked for
	Problems []Problem `json:"problems"`
}

func (r *checkReport) add(kind, file string, pos compiler.Position, message string) {
	// What follows the first line is a trace, or something else to read later.
	message, output, _ := strings.Cut(message, "\n")
	r.Problems = append(r.Problems, Problem{Kind: kind, File: relativePath(file), Line: pos.Line, Column: pos.Column,
		Message: message, Output: strings.TrimRight(output, "\n")})
}

func (r *checkReport) skipAfter(kind string) {
	i := slices.IndexFunc(checkKinds, func(k [2]string) bool { return k[0] == kind })
	for _, k := range checkKinds[i+1:] {
		r.Skipped = append(r.Skipped, k[0])
	}
}

// relativePath is how to name a file to someone who works in this directory.
func relativePath(path string) string {
	if dir, err := os.Getwd(); err == nil {
		if rel, err := filepath.Rel(dir, path); err == nil && !strings.HasPrefix(rel, "..") {
			return rel
		}
	}
	return path
}

func handleCheckCommand(args []string, out io.Writer) int {
	if wantsHelp(args) {
		subcmdUsage("check [flags] [files or dirs...]",
			"Check formatting, names, types, effects, examples and tests, all at once.",
			usageFlags([][2]string{
				{"--json", "Print one JSON object"},
				{"--no-run", "Run no examples and tests"},
				{"--timeout <ms>", "How long the examples, and the tests, may take (default 60000)"},
			}),
			"\nKinds of problems:\n"+func() (s string) {
				for _, k := range checkKinds {
					s += fmt.Sprintf("  %-28s %s\n", k[0], k[1])
				}
				return s
			}(),
			usageExamples([][2]string{
				{"mag check", "Check the project, or without one, this directory"},
				{"mag check src/Main.mag", "Check only that file, as part of the project"},
				{"mag check --json", "For a program to read"},
			}),
			"\nExits with 0 if there is no problem, with 1 if there is one, and with 2 if it could\nnot check.\n"+permissionsUsage)
	}
	fs := flag.NewFlagSet("check", flag.ContinueOnError)
	asJSON := fs.Bool("json", false, "")
	noRun := fs.Bool("no-run", false, "")
	timeout := fs.Int("timeout", 60000, "")
	examplesTo := fs.String("examples-to", "", "") // what the process that runs the examples gets
	var paths []string
	for len(args) > 0 { // flags may follow paths
		if err := fs.Parse(args); err != nil {
			return 2
		}
		if args = fs.Args(); len(args) > 0 {
			paths = append(paths, args[0])
			args = args[1:]
		}
	}

	c, err := newCheck(paths)
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		return 2
	}
	if *examplesTo != "" {
		if err := c.runExamples(*examplesTo); err != nil {
			fmt.Fprintf(os.Stderr, "Error: %v\n", err)
			return 2
		}
		return 0
	}
	report := c.check(!*noRun, paths, time.Duration(*timeout)*time.Millisecond)
	if *asJSON {
		enc := json.NewEncoder(out)
		enc.SetEscapeHTML(false)
		enc.SetIndent("", "  ")
		if err := enc.Encode(report); err != nil {
			fmt.Fprintf(os.Stderr, "Error: %v\n", err)
			return 2
		}
	} else {
		for _, p := range report.Problems {
			fmt.Fprintln(out, p)
		}
		fmt.Fprintln(out, report.summary())
	}
	if !report.OK {
		return 1
	}
	return 0
}

func (r *checkReport) summary() string {
	count := func(n int, what string) string {
		if n != 1 {
			what += "s"
		}
		return fmt.Sprintf("%d %s", n, what)
	}
	s := count(len(r.Problems), "problem") + " in " + count(r.Files, "file")
	if r.Examples > 0 {
		s += ", " + count(r.Examples, "example") + " run"
	}
	if r.Tests != "none" {
		s += ", tests " + r.Tests
	}
	if len(r.Skipped) > 0 {
		s += "; not checked: " + strings.Join(r.Skipped, ", ")
	}
	return s
}

// ---------------------------------------------------------------------------
// What to check
// ---------------------------------------------------------------------------

// check is a set of files to check.
type check struct {
	missing []string           // source directories of the project that do not exist
	project *manifest.Manifest // nil if there is none
	files   map[string]bool    // the files to report on
	units   []checkUnit
}

// checkUnit is code that is loaded together: the project, a set of files, or a
// script.
type checkUnit struct {
	project *manifest.Manifest
	files   []foundFile // if there is no project
}

type foundFile struct{ path, basePath string }

// newCheck answers what to check for the given paths, or if there are none, for
// the current directory.
func newCheck(paths []string) (*check, error) {
	m, err := manifest.FindAndLoad(".")
	if err != nil {
		return nil, err
	}
	c := &check{project: m, files: map[string]bool{}}
	inProject := map[string]bool{}
	if m != nil {
		for _, dir := range append(m.SourceDirPaths(), m.TestDirPaths()...) {
			if _, err := os.Stat(dir); err != nil {
				if slices.Contains(m.SourceDirPaths(), dir) {
					c.missing = append(c.missing, dir)
				}
				continue
			}
			found, _, err := pipeline.FindFiles(dir+"/...", m.Source.Exclude)
			if err != nil {
				return nil, err
			}
			for _, f := range found {
				inProject[f] = true
			}
		}
	}

	var others []foundFile
	usesProject := false
	add := func(files []string, basePath string) {
		for _, f := range files {
			if c.files[f] {
				continue
			}
			c.files[f] = true
			if inProject[f] {
				usesProject = true
			} else {
				others = append(others, foundFile{f, basePath})
			}
		}
	}
	switch {
	case len(paths) > 0:
		for _, path := range paths {
			if info, err := os.Stat(path); err == nil && info.IsDir() {
				path += "/..."
			}
			found, base, err := pipeline.FindFiles(path, nil)
			if err != nil {
				return nil, err
			}
			add(found, base)
		}
	case m != nil:
		for f := range inProject {
			add([]string{f}, "")
		}
	default:
		found, base, err := pipeline.FindFiles("./...", nil)
		if err != nil {
			return nil, err
		}
		add(found, base)
	}
	if len(c.files) == 0 {
		return nil, errors.New("there are no .mag files to check")
	}
	if usesProject {
		c.units = append(c.units, checkUnit{project: m})
	}

	// Outside a project, a script is a program for itself.
	var together []foundFile
	for _, f := range others {
		if pf, err := pipeline.ReadFile(f.path, ""); err == nil && pf.SF.Script != nil {
			c.units = append(c.units, checkUnit{files: []foundFile{{f.path, ""}}})
		} else {
			together = append(together, f)
		}
	}
	if len(together) > 0 {
		c.units = append(c.units, checkUnit{files: together})
	}
	return c, nil
}

// load compiles the unit in a virtual machine of its own. Nothing runs yet.
func (u checkUnit) load() (*vm.VM, []pipeline.ParsedFile, error) {
	v, err := loadVM("", false)
	if err != nil {
		return nil, nil, err
	}
	if err := wireVM(v, false); err != nil {
		return nil, nil, err
	}
	v.SetPermissions(permissionsFor(u.project))
	var loaded []pipeline.ParsedFile
	pipe := &pipeline.Pipeline{VM: v, DevMode: true, AllowScripts: true,
		OnCompiled: func(files []pipeline.ParsedFile) { loaded = append(loaded, files...) }}
	if u.project == nil {
		var files []pipeline.ParsedFile
		for _, f := range u.files {
			pf, err := pipeline.ReadFile(f.path, f.basePath)
			if err != nil {
				return v, nil, err
			}
			files = append(files, pf)
		}
		_, err := pipe.CompileAll(files)
		return v, loaded, err
	}
	pipe.Exclude = u.project.Source.Exclude
	if _, err := pipe.LoadProject(u.project); err != nil {
		return v, loaded, err
	}
	for _, dir := range u.project.TestDirPaths() {
		if _, err := os.Stat(dir); err != nil {
			continue
		}
		if _, err := pipe.CompilePath(dir + "/..."); err != nil {
			return v, loaded, err
		}
	}
	return v, loaded, nil
}

// ---------------------------------------------------------------------------
// The checks
// ---------------------------------------------------------------------------

func (c *check) check(run bool, paths []string, timeout time.Duration) *checkReport {
	r := &checkReport{Files: len(c.files), Tests: "none", Skipped: []string{}, Problems: []Problem{}}
	defer func() {
		r.OK = len(r.Problems) == 0
		slices.SortStableFunc(r.Problems, func(a, b Problem) int {
			if byFile := strings.Compare(a.File, b.File); byFile != 0 && a.File != "" && b.File != "" {
				return byFile
			} else if byFile != 0 {
				return -byFile // the problems without a file come last
			}
			return a.Line - b.Line
		})
	}()

	parses := true
	for path := range c.files {
		parses = r.checkText(path) && parses
	}
	if !parses {
		r.skipAfter("format")
		return r
	}

	sources := map[string]*compiler.SourceFile{}
	loads := true
	if len(c.units) > 0 && c.units[0].project != nil {
		for _, dir := range c.missing {
			loads = false
			message := "the source directory " + relativePath(dir) + " does not exist"
			if len(c.project.GoWrap.Packages) > 0 {
				message += "; mag wrap may make it"
			}
			r.add("load", filepath.Join(c.project.Dir, "maggie.toml"), compiler.Position{}, message)
		}
	}
	if !loads {
		r.skipAfter("load")
		return r
	}
	for _, u := range c.units {
		v, files, err := u.load()
		if err != nil {
			loads = false
			var at *pipeline.SourceError
			if errors.As(err, &at) {
				r.add("load", at.Path, at.Pos, err.Error())
			} else {
				r.add("load", "", compiler.Position{}, err.Error())
			}
		} else {
			c.checkCode(r, v, files)
			for _, pf := range files {
				sources[pf.Path] = pf.SF
			}
		}
		if v != nil {
			v.Shutdown()
		}
	}
	if !loads {
		r.skipAfter("load")
		return r
	}

	if !run {
		r.skipAfter("effect")
		return r
	}
	c.checkExamples(r, sources, paths, timeout)
	if c.project != nil && len(paths) == 0 && c.project.Test.Entry != "" {
		out, err := runMag(timeout, "test")
		r.Tests = "passed"
		if err != nil {
			r.Tests = "failed"
			r.Problems = append(r.Problems, Problem{Kind: "test", Message: fmt.Sprintf("mag test: %v", err), Output: out})
		}
	}
	return r
}

// checkText checks the syntax and the formatting of a file. It answers whether
// the file parses.
func (r *checkReport) checkText(path string) bool {
	content, err := os.ReadFile(path)
	if err != nil {
		r.add("syntax", path, compiler.Position{}, err.Error())
		return false
	}
	p := compiler.NewParser(string(content))
	p.ParseSourceFile()
	if problems := p.Problems(); len(problems) > 0 {
		for _, w := range problems {
			r.add("syntax", path, w.Pos, w.Message)
		}
		return false
	}
	formatted, err := Format(string(content))
	if err != nil {
		r.add("format", path, compiler.Position{}, err.Error())
	} else if formatted != string(content) {
		line := 1
		was, is := strings.Split(string(content), "\n"), strings.Split(formatted, "\n")
		for line <= len(was) && line <= len(is) && was[line-1] == is[line-1] {
			line++
		}
		r.add("format", path, compiler.Position{Line: line, Column: 1}, "mag fmt would change this")
	}
	return true
}

// checkCode checks the names, types and effects of loaded files.
func (c *check) checkCode(r *checkReport, v *vm.VM, files []pipeline.ParsedFile) {
	checker := types.NewChecker(v)
	for i := range files {
		// The checker goes by what the file says; loading may have added to that.
		pf := &files[i]
		if pf.Namespace != "" {
			pf.SF.Namespace = &compiler.NamespaceDecl{Name: pf.Namespace}
		}
		pf.SF.Imports = nil
		for _, imp := range pf.Imports {
			pf.SF.Imports = append(pf.SF.Imports, &compiler.ImportDecl{Path: imp})
		}
		checker.DeclareTypes(pf.SF)
	}
	for _, pf := range files {
		if !c.files[pf.Path] {
			continue
		}
		named := map[compiler.Position]bool{}
		for _, w := range compiler.CheckSourceFile(v, pf.SF, pf.Namespace, pf.Imports) {
			r.add("name", pf.Path, w.Pos, w.Message)
			named[w.Pos] = true
		}
		checker.Path, checker.Diagnostics = pf.Path, nil
		checker.CheckSourceFile(pf.SF)
		for _, d := range checker.Diagnostics {
			if d.Kind == "type" && named[d.Pos] && strings.Contains(d.Message, "does not understand") {
				continue // that nothing does has been said
			}
			r.add(d.Kind, pf.Path, d.Pos, d.Message)
		}
	}
}

// ---------------------------------------------------------------------------
// Running examples and tests
// ---------------------------------------------------------------------------

// examplesResult is what the process that runs the examples answers.
type examplesResult struct {
	Examples int
	Failed   []failedExample
}

type failedExample struct {
	Class     string
	ClassSide bool
	Selector  string // "" for one in the comment of the class
	Line      string // the example
	Message   string
}

// checkExamples runs the examples in another process, which they can end, or
// keep from ending, or print from.
func (c *check) checkExamples(r *checkReport, sources map[string]*compiler.SourceFile, paths []string, timeout time.Duration) {
	fail := func(message, output string) {
		r.Problems = append(r.Problems, Problem{Kind: "example", Message: message, Output: output})
	}
	f, err := os.CreateTemp("", "mag-check-*.json")
	if err != nil {
		fail(err.Error(), "")
		return
	}
	defer os.Remove(f.Name())
	defer f.Close()
	out, err := runMag(timeout, append([]string{"check", "--examples-to=" + f.Name()}, paths...)...)
	if err != nil {
		fail(fmt.Sprintf("the examples did not all run: %v", err), out)
		return
	}
	var result examplesResult
	if err := json.NewDecoder(f).Decode(&result); err != nil {
		fail("the examples ended the program: one may send System exit:", out)
		return
	}
	r.Examples = result.Examples
	for _, e := range result.Failed {
		path, pos := c.findExample(sources, e)
		r.add("example", path, pos, e.Message)
	}
}

// runExamples runs the examples of the files to report on, and writes an
// examplesResult to a file.
func (c *check) runExamples(to string) error {
	var result examplesResult
	for _, u := range c.units {
		v, files, err := u.load()
		if err != nil {
			return err
		}
		files = slices.DeleteFunc(files, func(pf pipeline.ParsedFile) bool { return !c.files[pf.Path] })
		imports := importsOfClasses(files)
		wanted := func(class *vm.Class) bool { _, ok := imports[class.FullName()]; return ok }
		for _, m := range collectAndRunDoctests(v, wanted, imports) {
			for _, e := range m.Results {
				if e.Assertion.Expected != "" {
					result.Examples++
				}
				if e.Passed {
					continue
				}
				failed := failedExample{Class: m.ClassName, ClassSide: m.IsClassSide, Line: e.Assertion.Line}
				if m.Selector != doctestOfClass {
					failed.Selector = m.Selector
				}
				failed.Message = fmt.Sprintf("%s: got %s", e.Assertion.Line, e.ActualStr)
				if e.Error != "" {
					failed.Message = fmt.Sprintf("%s: %s", e.Assertion.Line, e.Error)
				}
				result.Failed = append(result.Failed, failed)
			}
		}
		v.Shutdown()
	}
	data, err := json.Marshal(result)
	if err != nil {
		return err
	}
	return os.WriteFile(to, data, 0o600)
}

// importsOfClasses answers what the files of classes import.
func importsOfClasses(files []pipeline.ParsedFile) map[string][]string {
	imports := map[string][]string{}
	for _, pf := range files {
		for _, class := range pf.SF.Classes {
			name := classFullName(pf.Namespace, class.Name)
			imports[name] = append(imports[name], pf.Imports...)
		}
	}
	return imports
}

func classFullName(namespace, name string) string {
	if namespace == "" {
		return name
	}
	return namespace + "::" + name
}

// findExample answers where an example is: the last such line before what it is
// about, or else the next one.
func (c *check) findExample(sources map[string]*compiler.SourceFile, e failedExample) (string, compiler.Position) {
	for path, sf := range sources {
		if !c.files[path] {
			continue
		}
		namespace := ""
		if sf.Namespace != nil {
			namespace = sf.Namespace.Name
		}
		for _, class := range sf.Classes {
			if classFullName(namespace, class.Name) != e.Class {
				continue
			}
			def := class.SpanVal.Start
			if e.Selector != "" {
				methods := class.Methods
				if e.ClassSide {
					methods = class.ClassMethods
				}
				i := slices.IndexFunc(methods, func(m *compiler.MethodDef) bool { return m.Selector == e.Selector })
				if i < 0 {
					continue // the class is in several files
				}
				def = methods[i].SpanVal.Start
			}
			content, err := os.ReadFile(path)
			if err != nil {
				return path, def
			}
			first, _, _ := strings.Cut(e.Line, "\n")
			lines := strings.Split(string(content), "\n")
			is := func(n int) bool { return strings.TrimSpace(lines[n-1]) == first }
			n := min(def.Line, len(lines))
			for n > 1 && !is(n) {
				n--
			}
			if !is(n) { // the first class starts with its comment
				for n = def.Line; n < len(lines) && !is(n); n++ {
				}
			}
			if !is(n) {
				return path, def
			}
			return path, compiler.Position{Line: n, Column: strings.Index(lines[n-1], first) + 1}
		}
	}
	return "", compiler.Position{}
}

// runMag runs this program with the permissions that it was given. It answers
// the end of what that printed.
func runMag(timeout time.Duration, args ...string) (string, error) {
	self, err := os.Executable()
	if err != nil {
		return "", err
	}
	ctx, cancel := context.WithTimeout(context.Background(), timeout)
	defer cancel()
	cmd := exec.CommandContext(ctx, self, append(slices.Clone(permissionFlags), args...)...)
	cmd.WaitDelay = time.Second // for programs that it started
	var out lastBytes
	cmd.Stdout, cmd.Stderr = &out, &out
	err = cmd.Run()
	if ctx.Err() != nil {
		err = fmt.Errorf("it did not end within %v", timeout)
	}
	return out.String(), err
}

// lastBytes keeps the end of what is written to it.
type lastBytes struct {
	bytes.Buffer
	cut bool
}

const keepOutput = 8000

func (b *lastBytes) Write(p []byte) (int, error) {
	b.Buffer.Write(p)
	if extra := b.Len() - 2*keepOutput; extra > 0 {
		b.Next(extra + keepOutput)
		b.cut = true
	}
	return len(p), nil
}

func (b *lastBytes) String() string {
	if n := b.Len() - keepOutput; n > 0 {
		b.Next(n)
		b.cut = true
	}
	text := strings.ToValidUTF8(b.Buffer.String(), "")
	if b.cut {
		text = "..." + text
	}
	return text
}
