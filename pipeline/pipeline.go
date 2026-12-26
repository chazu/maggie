package pipeline

import (
	"errors"
	"fmt"
	"io"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/manifest"
	"github.com/chazu/maggie/vm"
)

// ParsedFile holds a parsed source file along with its resolved metadata.
type ParsedFile struct {
	SF        *compiler.SourceFile
	Namespace string   // effective namespace (override or declared)
	Imports   []string // import paths
	Path      string   // source file path
	BasePath  string   // for error messages

	// NamespaceDeclared is true when Namespace came from the file's own
	// `namespace:` declaration rather than its directory. A declared
	// namespace is already absolute, so dependency prefixing must remap it
	// instead of nesting it (see PrefixDepNamespaces).
	NamespaceDeclared bool

	Module *vm.Module // the dependency that the file is part of, if any
}

// Pipeline orchestrates compilation of Maggie source files into a VM.
type Pipeline struct {
	VM      *vm.VM
	Verbose io.Writer // nil = silent
	Warn    io.Writer // where to report likely mistakes; nil = nowhere
	Exclude []string  // source exclude glob patterns from manifest
	DevMode bool      // when true, include dev-dependencies

	// AllowScripts accepts files that are named one by one and that end in
	// statements. Their code is added to Scripts for the caller to run.
	// Elsewhere statements are an error: nothing would run them.
	AllowScripts bool
	Scripts      []*vm.CompiledMethod

	// OnCompiled, if set, gets the files of each batch once they are compiled.
	OnCompiled func(files []ParsedFile)
}

// SourceError is an error in a file, and where in it.
type SourceError struct {
	Path string
	Pos  compiler.Position // of the definition with the error
	Err  error
}

func (e *SourceError) Error() string { return e.Err.Error() }
func (e *SourceError) Unwrap() error { return e.Err }

// logf prints to Verbose if non-nil.
func (p *Pipeline) logf(format string, args ...interface{}) {
	if p.Verbose != nil {
		fmt.Fprintf(p.Verbose, format, args...)
	}
}

// CollectFiles resolves a path (file, directory, or .../...) into parsed files.
// It reads, parses, and derives namespaces but does NOT compile anything.
// Optional exclude patterns filter out files matching any glob pattern.
func CollectFiles(path string, exclude ...[]string) ([]ParsedFile, error) {
	var excludePatterns []string
	if len(exclude) > 0 {
		excludePatterns = exclude[0]
	}
	return collectFilesImpl(path, excludePatterns)
}

func collectFilesImpl(path string, exclude []string) ([]ParsedFile, error) {
	filePaths, basePath, err := FindFiles(path, exclude)
	if err != nil {
		return nil, err
	}
	var result []ParsedFile
	for _, fp := range filePaths {
		pf, err := ReadFile(fp, basePath)
		if err != nil {
			return nil, err
		}
		result = append(result, pf)
	}
	return result, nil
}

// FindFiles resolves a path (file, directory, or .../...) into the .mag files
// there, and the directory that their namespaces derive from.
func FindFiles(path string, exclude []string) (filePaths []string, basePath string, err error) {
	// Check for recursive pattern
	recursive := false
	if strings.HasSuffix(path, "/...") {
		recursive = true
		path = strings.TrimSuffix(path, "/...")
	}

	// Resolve path
	path, err = filepath.Abs(path)
	if err != nil {
		return nil, "", fmt.Errorf("invalid path %q: %w", path, err)
	}

	info, err := os.Stat(path)
	if err != nil {
		return nil, "", fmt.Errorf("cannot access %q: %w", path, err)
	}

	// basePath is the root from which namespaces are derived
	basePath = path

	if info.IsDir() {
		if recursive {
			err = filepath.Walk(path, func(p string, info os.FileInfo, err error) error {
				if err != nil {
					return err
				}
				if !info.IsDir() && strings.HasSuffix(p, ".mag") {
					filePaths = append(filePaths, p)
				}
				return nil
			})
			if err != nil {
				return nil, "", fmt.Errorf("walking %q: %w", path, err)
			}
		} else {
			entries, err := os.ReadDir(path)
			if err != nil {
				return nil, "", fmt.Errorf("reading %q: %w", path, err)
			}
			for _, e := range entries {
				if !e.IsDir() && strings.HasSuffix(e.Name(), ".mag") {
					filePaths = append(filePaths, filepath.Join(path, e.Name()))
				}
			}
		}
	} else {
		basePath = ""
		if strings.HasSuffix(path, ".mag") {
			filePaths = append(filePaths, path)
		} else {
			return nil, "", fmt.Errorf("%q is not a .mag file", path)
		}
	}

	// Apply exclude patterns
	if len(exclude) > 0 {
		filePaths = filterExcluded(filePaths, basePath, exclude)
	}

	return filePaths, basePath, nil
}

// ReadFile parses one file. basePath is the directory that its namespace derives
// from, or "" for a file that was named by itself.
func ReadFile(path, basePath string) (ParsedFile, error) {
	content, err := os.ReadFile(path)
	if err != nil {
		return ParsedFile{}, fmt.Errorf("reading %q: %w", path, err)
	}
	sf, err := compiler.ParseSourceFileFromString(string(content))
	if err != nil {
		return ParsedFile{}, fmt.Errorf("parse error in %s: %v", path, err)
	}

	// Derive namespace: file declaration > directory derivation
	namespace := ""
	if sf.Namespace != nil {
		namespace = sf.Namespace.Name
	} else if basePath != "" {
		namespace = DeriveNamespace(path, basePath)
	}

	// Collect import paths
	return ParsedFile{
		SF:                sf,
		Namespace:         namespace,
		Imports:           sf.ImportPaths(),
		Path:              path,
		BasePath:          basePath,
		NamespaceDeclared: sf.Namespace != nil,
	}, nil
}

// filterExcluded removes file paths matching any of the glob patterns.
// Patterns are matched against relative paths from basePath and against base names.
func filterExcluded(paths []string, basePath string, patterns []string) []string {
	if len(patterns) == 0 {
		return paths
	}
	var kept []string
	for _, p := range paths {
		rel := filepath.Base(p)
		if basePath != "" {
			if r, err := filepath.Rel(basePath, p); err == nil {
				rel = r
			}
		}
		excluded := false
		for _, pat := range patterns {
			if matched, _ := filepath.Match(pat, rel); matched {
				excluded = true
				break
			}
			if matched, _ := filepath.Match(pat, filepath.Base(p)); matched {
				excluded = true
				break
			}
		}
		if !excluded {
			kept = append(kept, p)
		}
	}
	return kept
}

// CompileAll implements two-pass compilation over a set of parsed files.
//
// Pass 1a: Register class and trait skeletons (names only, ObjectClass as temporary superclass).
// Pass 1b: Resolve actual superclass pointers using import resolution.
// Pass 2:  Compile trait methods, class methods (instance + class), and apply trait inclusions.
func (p *Pipeline) CompileAll(files []ParsedFile) (int, error) {
	vmInst := p.VM

	// Track classes created in this batch so we can fix up superclasses in pass 1b.
	type classEntry struct {
		class    *vm.Class
		classDef *compiler.ClassDef
		pf       *ParsedFile
		created  bool // skeleton created by this batch (not a pre-existing class being extended)
	}
	var classEntries []classEntry
	// Classes created by this load. Several files may declare the same
	// class (a definition plus method-only extensions); until the load
	// finishes such a class has no instances, so its layout is still open.
	createdHere := make(map[*vm.Class]bool)

	// ---------------------------------------------------------------
	// Pass 1a — Register class and trait skeletons
	// ---------------------------------------------------------------
	for i := range files {
		pf := &files[i]

		// Register trait skeletons
		for _, traitDef := range pf.SF.Traits {
			trait := vm.NewTrait(traitDef.Name)
			if pf.Namespace != "" {
				trait.Namespace = pf.Namespace
			}
			if traitDef.DocString != "" {
				trait.DocString = traitDef.DocString
			}
			vmInst.Traits.Register(trait)

			p.logf("  Registered trait %s\n", qualifiedName(pf.Namespace, traitDef.Name))
		}

		// Register class skeletons
		for _, classDef := range pf.SF.Classes {
			// Check if the class already exists (e.g., extending a core class
			// from the image). A namespaced file only extends classes in its
			// own namespace: `namespace:` sets the namespace for every class
			// the file defines, so `Stream subclass: Object` there declares
			// App::Stream — falling back to the bare name would silently
			// rewrite core Stream. Root (non-namespaced) files extend by
			// bare name as documented.
			var class *vm.Class
			if pf.Namespace != "" {
				class = vmInst.Classes.LookupInNamespace(pf.Namespace, classDef.Name)
			} else {
				class = vmInst.Classes.Lookup(classDef.Name)
			}

			if class == nil {
				// Create with ObjectClass as temporary superclass — resolved in pass 1b
				class = vm.NewClassWithInstVars(classDef.Name, vmInst.ObjectClass, classDef.InstanceVariables)

				if pf.Namespace != "" {
					class.Namespace = pf.Namespace
				}
				if classDef.DocString != "" {
					class.DocString = classDef.DocString
				}

				vmInst.Classes.Register(class)

				// Register as first-class class value in Globals.
				// Namespaced classes are registered ONLY under the FQN.
				classVal := vmInst.ClassValue(class)
				if pf.Namespace != "" {
					fullName := pf.Namespace + "::" + classDef.Name
					vmInst.SetGlobal(fullName, classVal)
				} else {
					vmInst.SetGlobal(classDef.Name, classVal)
				}

				p.logf("  Created class %s (skeleton)\n", qualifiedName(pf.Namespace, classDef.Name))

				createdHere[class] = true
				classEntries = append(classEntries, classEntry{class: class, classDef: classDef, pf: pf, created: true})
			} else {
				// Class already exists (extending core class) — still track for method compilation.
				// A file that omits instanceVars: is a method-only extension.
				// Otherwise the instance variables must agree: the names
				// would otherwise compile as globals.
				if len(classDef.InstanceVariables) > 0 && !slices.Equal(classDef.InstanceVariables, class.InstVars) {
					switch {
					case createdHere[class] && len(class.InstVars) == 0:
						// An extension earlier in this load created the
						// class; this is its definition. No instances exist
						// yet, so adopt its ivars (pass 1c sizes the slots).
						class.InstVars = append([]string(nil), classDef.InstanceVariables...)
					case createdHere[class]:
						return 0, &SourceError{pf.Path, classDef.SpanVal.Start, fmt.Errorf("class %s: conflicting instance variables %v and %v\n  declared in: %s",
							class.FullName(), class.InstVars, classDef.InstanceVariables, pf.Path)}
					default:
						// Existing instances keep their slot layout.
						return 0, &SourceError{pf.Path, classDef.SpanVal.Start, fmt.Errorf("class %s: already defined with instance variables %v; redefining it with %v is not supported in a running image (restart to reload it)\n  declared in: %s",
							class.FullName(), class.InstVars, classDef.InstanceVariables, pf.Path)}
					}
				}
				if classDef.DocString != "" && class.DocString == "" {
					class.DocString = classDef.DocString
				}
				classEntries = append(classEntries, classEntry{class: class, classDef: classDef, pf: pf})
			}

			// Declare class variables (extension files may add more). The
			// interpreter resolves them before globals, so each class gets
			// its own storage instead of sharing one global of that name.
			for _, name := range classDef.ClassVariables {
				if !slices.Contains(class.ClassVars, name) {
					class.ClassVars = append(class.ClassVars, name)
				}
			}
		}
	}

	// ---------------------------------------------------------------
	// Pass 1b — Resolve superclass pointers
	// ---------------------------------------------------------------
	for _, ce := range classEntries {
		if ce.classDef.Superclass == "" || ce.classDef.Superclass == "Object" {
			continue
		}

		if ce.class.Superclass != nil && ce.class.Superclass != vmInst.ObjectClass {
			continue
		}

		resolved := vmInst.Classes.LookupWithImports(ce.classDef.Superclass, ce.pf.Namespace, ce.pf.Imports)
		if resolved == ce.class {
			// `Stream subclass: Stream` in namespace App: the superclass
			// reference cannot name the class being declared, so it means
			// the class of that name outside this namespace.
			resolved = vmInst.Classes.Lookup(ce.classDef.Superclass)
		}
		if resolved == nil {
			return 0, &SourceError{ce.pf.Path, ce.classDef.SpanVal.Start, fmt.Errorf("class %s: superclass %s not found\n  declared in: %s\n  namespace: %s\n  imports searched: %v",
				ce.classDef.Name, ce.classDef.Superclass, ce.pf.Path, ce.pf.Namespace, ce.pf.Imports)}
		}
		if resolved.IsSubclassOf(ce.class) {
			return 0, &SourceError{ce.pf.Path, ce.classDef.SpanVal.Start, fmt.Errorf("class %s: circular superclass chain through %s\n  declared in: %s",
				ce.classDef.Name, resolved.FullName(), ce.pf.Path)}
		}

		// Re-parenting a class that already existed before this load must
		// not change its slot layout: existing instances (and subclasses'
		// NumSlots) were laid out for the old chain.
		if !createdHere[ce.class] && len(resolved.AllInstVarNames())+len(ce.class.InstVars) != ce.class.NumSlots {
			return 0, &SourceError{ce.pf.Path, ce.classDef.SpanVal.Start, fmt.Errorf("class %s: changing its superclass to %s would change the layout of existing instances; this is not supported in a running image (restart to reload it)\n  declared in: %s",
				ce.class.FullName(), resolved.FullName(), ce.pf.Path)}
		}

		ce.class.Superclass = resolved
		ce.class.VTable.SetParent(resolved.VTable)
		ce.class.ClassVTable.SetParent(resolved.ClassVTable)

		p.logf("  Resolved %s superclass -> %s\n", ce.classDef.Name, resolved.FullName())
	}

	// ---------------------------------------------------------------
	// Pass 1c — Recompute slot counts from the fully resolved chains
	// ---------------------------------------------------------------
	// Only now is every superclass pointer final. Computing NumSlots in
	// pass 1b would read a superclass that may still be temporarily
	// parented to Object (declaration order is arbitrary). AllInstVarNames
	// walks the live chain, so each count is correct regardless of the
	// order entries are visited in.
	for _, ce := range classEntries {
		if ce.created {
			ce.class.NumSlots = len(ce.class.AllInstVarNames())
		}
	}

	// ---------------------------------------------------------------
	// Pass 2 — Compile trait methods and class methods
	// ---------------------------------------------------------------
	if err := p.checkNames(files); err != nil {
		return 0, err
	}
	compiled := 0

	for i := range files {
		pf := &files[i]

		// Compile trait methods
		for _, traitDef := range pf.SF.Traits {
			trait := vmInst.Traits.LookupWithImports(traitDef.Name, pf.Namespace, nil)
			if trait == nil {
				return compiled, fmt.Errorf("internal error: trait %s not found after registration", traitDef.Name)
			}

			for _, methodDef := range traitDef.Methods {
				method, err := compiler.CompileMethodDefWithContext(methodDef, vmInst.Selectors, vmInst.Symbols, vmInst.Registry(), nil, pf.Namespace, pf.Imports, vmInst.Classes)
				if err != nil {
					return compiled, &SourceError{pf.Path, methodDef.SpanVal.Start, fmt.Errorf("error compiling trait %s>>%s in %s: %v", traitDef.Name, methodDef.Selector, pf.Path, err)}
				}

				if methodDef.SourceText != "" {
					method.Source = methodDef.SourceText
				}
				if methodDef.DocString != "" {
					method.SetDocString(methodDef.DocString)
				}

				method.SetOrigin(pf.Module)
				selectorID := vmInst.Selectors.Intern(method.Name())
				trait.AddMethod(selectorID, method)
				compiled++
			}

			// Add required method selectors
			for _, reqSelector := range traitDef.Requires {
				selectorID := vmInst.Selectors.Intern(reqSelector)
				trait.AddRequires(selectorID)
			}

			p.logf("  trait %s: %d methods\n", traitDef.Name, len(traitDef.Methods))
		}
	}

	// Compile class methods (separate loop so all traits are fully compiled first)
	for _, ce := range classEntries {
		class := ce.class
		classDef := ce.classDef
		pf := ce.pf

		// Compile instance methods
		allIvars := class.AllInstVarNames()
		for _, methodDef := range classDef.Methods {
			if methodDef.IsPrimitiveStub {
				if methodDef.DocString != "" {
					selectorID := vmInst.Selectors.Lookup(methodDef.Selector)
					if selectorID >= 0 {
						existing := class.VTable.Lookup(selectorID)
						if existing != nil {
							if ds, ok := existing.(vm.DocStringable); ok {
								ds.SetDocString(methodDef.DocString)
							}
						}
					}
				}
				continue
			}

			method, err := compiler.CompileMethodDefWithContext(methodDef, vmInst.Selectors, vmInst.Symbols, vmInst.Registry(), allIvars, pf.Namespace, pf.Imports, vmInst.Classes)
			if err != nil {
				return compiled, &SourceError{pf.Path, methodDef.SpanVal.Start, fmt.Errorf("error compiling %s>>%s: %v", classDef.Name, methodDef.Selector, err)}
			}

			if methodDef.SourceText != "" {
				method.Source = methodDef.SourceText
			}
			if methodDef.DocString != "" {
				method.SetDocString(methodDef.DocString)
			}

			instVarMap := make(map[string]int, len(allIvars))
			for idx, name := range allIvars {
				instVarMap[name] = idx
			}

			method.SetClass(class)
			method.SetOrigin(pf.Module)
			p.warnReplaced(pf, class, class.VTable, methodDef)
			selectorID := vmInst.Selectors.Intern(method.Name())
			class.VTable.AddMethod(selectorID, method)
			compiled++
		}

		// Compile class methods
		for _, methodDef := range classDef.ClassMethods {
			if methodDef.IsPrimitiveStub {
				if methodDef.DocString != "" {
					selectorID := vmInst.Selectors.Lookup(methodDef.Selector)
					if selectorID >= 0 {
						existing := class.ClassVTable.Lookup(selectorID)
						if existing != nil {
							if ds, ok := existing.(vm.DocStringable); ok {
								ds.SetDocString(methodDef.DocString)
							}
						}
					}
				}
				continue
			}

			method, err := compiler.CompileMethodDefWithContext(methodDef, vmInst.Selectors, vmInst.Symbols, vmInst.Registry(), nil, pf.Namespace, pf.Imports, vmInst.Classes)
			if err != nil {
				return compiled, &SourceError{pf.Path, methodDef.SpanVal.Start, fmt.Errorf("error compiling %s class>>%s: %v", classDef.Name, methodDef.Selector, err)}
			}

			if methodDef.SourceText != "" {
				method.Source = methodDef.SourceText
			}
			if methodDef.DocString != "" {
				method.SetDocString(methodDef.DocString)
			}

			method.SetClass(class)
			method.IsClassMethod = true
			method.SetOrigin(pf.Module)
			p.warnReplaced(pf, class, class.ClassVTable, methodDef)
			selectorID := vmInst.Selectors.Intern(method.Name())
			class.ClassVTable.AddMethod(selectorID, method)
			compiled++
		}

		// Apply trait inclusions
		for _, traitName := range classDef.Traits {
			trait := vmInst.Traits.LookupWithImports(traitName, pf.Namespace, pf.Imports)
			errMsg := "unknown trait: " + traitName
			if trait != nil {
				errMsg = class.IncludeTrait(trait, vmInst.Selectors, vmInst.Symbols)
			}
			if errMsg != "" {
				return compiled, &SourceError{pf.Path, classDef.SpanVal.Start, fmt.Errorf("error including trait %s in %s (%s): %s", traitName, classDef.Name, pf.Path, errMsg)}
			}
			p.logf("    included trait %s (%d methods)\n", traitName, trait.MethodCount())
		}

		if len(classDef.Methods)+len(classDef.ClassMethods) > 0 {
			p.logf("  %s: %d methods\n", classDef.Name, len(classDef.Methods)+len(classDef.ClassMethods))
		}
	}

	for i := range files {
		pf := &files[i]
		if pf.SF.Script == nil {
			continue
		}
		pos := pf.SF.Script.Span().Start
		if !p.AllowScripts || pf.BasePath != "" {
			return compiled, &SourceError{pf.Path, pos, fmt.Errorf("%s:%d:%d: statement outside a class; only a file named on the command line can be a script", pf.Path, pos.Line, pos.Column)}
		}
		method, err := compiler.CompileMethodDefWithContext(pf.SF.Script, vmInst.Selectors, vmInst.Symbols, vmInst.Registry(), nil, pf.Namespace, pf.Imports, vmInst.Classes)
		if err != nil {
			return compiled, &SourceError{pf.Path, pos, fmt.Errorf("error compiling %s: %v", pf.Path, err)}
		}
		p.Scripts = append(p.Scripts, method)
	}

	if p.OnCompiled != nil {
		p.OnCompiled(files)
	}
	if p.Warn != nil {
		for i := range files {
			for _, w := range compiler.CheckSourceFile(vmInst, files[i].SF, files[i].Namespace, files[i].Imports) {
				fmt.Fprintf(p.Warn, "%s:%d:%d: warning: %s\n", files[i].Path, w.Pos.Line, w.Pos.Column, w.Message)
			}
		}
	}

	return compiled, nil
}

// CompilePath compiles .mag files from a path into the VM.
// Supports ./... syntax for recursive loading.
func (p *Pipeline) CompilePath(path string) (int, error) {
	files, err := CollectFiles(path, p.Exclude)
	if err != nil {
		return 0, err
	}
	return p.CompileAll(files)
}

// CompileFile compiles a single .mag file into the VM.
func (p *Pipeline) CompileFile(path string) (int, error) {
	content, err := os.ReadFile(path)
	if err != nil {
		return 0, err
	}

	return p.CompileSourceFile(string(content), path, "")
}

// CompileSourceFile compiles source text into the VM.
// nsOverride is an optional namespace override; if empty, the file's own
// namespace: declaration is used.
func (p *Pipeline) CompileSourceFile(source, sourcePath, nsOverride string) (int, error) {
	sf, err := compiler.ParseSourceFileFromString(source)
	if err != nil {
		return 0, fmt.Errorf("parse error in %s: %v", sourcePath, err)
	}

	namespace := nsOverride
	if namespace == "" && sf.Namespace != nil {
		namespace = sf.Namespace.Name
	}

	pf := ParsedFile{
		SF:        sf,
		Namespace: namespace,
		Imports:   sf.ImportPaths(),
		Path:      sourcePath,
	}

	return p.CompileAll([]ParsedFile{pf})
}

// LoadProject resolves dependencies and loads source directories from a project manifest.
// Collects all files from all deps + project sources, then compiles in one two-pass batch.
func (p *Pipeline) LoadProject(m *manifest.Manifest) (int, error) {
	return p.load(m, m.SourceDirPaths(), m.Source.Exclude)
}

// LoadTarget resolves dependencies and loads sources for a specific build target.
func (p *Pipeline) LoadTarget(m *manifest.Manifest, target *manifest.ResolvedTarget) (int, error) {
	var dirs []string
	for _, dir := range target.Dirs {
		dirs = append(dirs, filepath.Join(m.Dir, dir))
	}
	return p.load(m, dirs, target.Exclude)
}

func (p *Pipeline) load(m *manifest.Manifest, dirs, exclude []string) (int, error) {
	files, deps, err := p.collectDependencies(m)
	if err != nil {
		return 0, err
	}
	for _, dir := range dirs {
		if _, err := os.Stat(dir); err != nil {
			p.logf("  Skipping missing source dir: %s\n", dir)
			continue
		}
		own, err := CollectFiles(dir+"/...", exclude)
		if err != nil {
			return 0, fmt.Errorf("collecting source %s: %w", dir, err)
		}
		for _, pf := range own {
			// A file can say that it is about a dependency's namespace. It
			// does not get there because a directory has the same name.
			for _, dep := range deps {
				if !pf.NamespaceDeclared && inNamespace(pf.Namespace, dep.Namespace) {
					return 0, fmt.Errorf("%s is in the namespace %s, which is that of the dependency %s; give that another namespace in maggie.toml", pf.Path, pf.Namespace, dep.Name)
				}
			}
		}
		files = append(files, own...)
	}

	// Auto-import: within a project, all namespaces are implicitly available
	applyAutoImports(files)

	return p.CompileAll(files)
}

// collectDependencies reads the files of all that a project depends on.
func (p *Pipeline) collectDependencies(m *manifest.Manifest) ([]ParsedFile, []manifest.ResolvedDep, error) {
	wanted := m.Dependencies
	if p.DevMode {
		var err error
		if wanted, err = m.AllDependencies(); err != nil {
			return nil, nil, err
		}
	}
	if len(wanted) == 0 {
		return nil, nil, nil
	}
	deps, err := manifest.NewResolver(m, p.Verbose != nil, wanted).Resolve()
	if err != nil {
		return nil, nil, fmt.Errorf("dependency resolution failed: %w", err)
	}
	if err := CheckNamespaceCollisions(deps); err != nil {
		return nil, nil, err
	}
	namespaces := map[string]string{}
	for _, dep := range deps {
		namespaces[dep.Name] = dep.Namespace
		if ns := m.Project.Namespace; ns != "" && inNamespace(dep.Namespace, ns) {
			return nil, nil, fmt.Errorf("the dependency %s has the namespace %s, which is the project's; give it another one in maggie.toml", dep.Name, dep.Namespace)
		}
	}

	var files []ParsedFile
	for _, dep := range deps {
		dirs := []string{dep.LocalPath}
		if dep.Manifest != nil {
			dirs = dep.Manifest.SourceDirPaths()
		}
		module := &vm.Module{Name: dep.Name, Uses: dep.Uses, Namespaces: []string{dep.Namespace}}
		for _, name := range dep.Needs {
			module.Namespaces = append(module.Namespaces, namespaces[name])
		}
		for _, dir := range dirs {
			if _, err := os.Stat(dir); err != nil && dep.Manifest != nil {
				continue
			}
			depFiles, err := CollectFiles(dir + "/...")
			if err != nil {
				return nil, nil, fmt.Errorf("collecting dependency %s: %w", dep.Name, err)
			}
			PrefixDepNamespaces(depFiles, dep, p.Verbose)
			for i := range depFiles {
				depFiles[i].Module = module
			}
			files = append(files, depFiles...)
		}
	}
	return files, deps, nil
}

// applyAutoImports lets every file name what the others define, without an
// import. What its own part of the program defines comes first: the project, or
// the dependency that it is from. Then what has no namespace, such as the
// library, so that nothing else can take the place of that; and then the
// dependencies.
func applyAutoImports(files []ParsedFile) {
	namespaces := map[*vm.Module][]string{}
	for _, pf := range files {
		if pf.Namespace != "" && !slices.Contains(namespaces[pf.Module], pf.Namespace) {
			namespaces[pf.Module] = append(namespaces[pf.Module], pf.Namespace)
		}
	}
	for _, list := range namespaces {
		slices.Sort(list)
	}
	for i := range files {
		pf := &files[i]
		add := func(ns string) {
			if ns != pf.Namespace && !slices.Contains(pf.Imports, ns) {
				pf.Imports = append(pf.Imports, ns)
			}
		}
		for _, ns := range namespaces[pf.Module] {
			add(ns)
		}
		pf.Imports = append(pf.Imports, "") // the classes without a namespace
		var others []string
		for module, list := range namespaces {
			if module == nil || module == pf.Module {
				continue // no dependency is about the program
			}
			for _, ns := range list {
				if pf.Module == nil || !pf.Module.Hides(ns) {
					others = append(others, ns)
				}
			}
		}
		slices.Sort(others)
		for _, ns := range others {
			add(ns)
		}
	}
}

// checkNames reports names that mean two things, and those that a dependency
// may not use.
func (p *Pipeline) checkNames(files []ParsedFile) error {
	globals := p.VM.GlobalsSnapshot()
	refused := map[*vm.Module]map[string]string{} // by name, where it is
	for i := range files {
		pf := &files[i]
		root := slices.Index(pf.Imports, "")
		if root < 0 && pf.Module == nil {
			continue // there are no other parts
		}
		for _, n := range compiler.FreeNames(p.VM, pf.SF, pf.Namespace, pf.Imports) {
			at := fmt.Sprintf("%s:%d:%d", pf.Path, n.Pos.Line, n.Pos.Column)
			name := n.Name
			if class := p.VM.Classes.LookupWithImports(name, pf.Namespace, pf.Imports); class != nil {
				if class.Namespace != "" && root >= 0 && p.VM.Classes.LookupWithImports(name, pf.Namespace, pf.Imports[:root+1]) == nil {
					var also []string
					for _, ns := range pf.Imports[root+1:] {
						if p.VM.Classes.LookupInNamespace(ns, name) != nil {
							also = append(also, ns+"::"+name)
						}
					}
					if len(also) > 1 {
						return &SourceError{pf.Path, n.Pos, fmt.Errorf("%s: %s could be %s; say which, or import: its namespace", at, name, strings.Join(also, " or "))}
					}
				}
				name = class.FullName()
			} else if _, ok := globals[name]; !ok {
				continue
			}
			if pf.Module.Hides(name) {
				if refused[pf.Module] == nil {
					refused[pf.Module] = map[string]string{}
				}
				if refused[pf.Module][name] == "" {
					refused[pf.Module][name] = at
				}
			}
		}
	}
	var errs []error
	for module, names := range refused {
		sorted := slices.Sorted(maps.Keys(names))
		text := fmt.Sprintf("the dependency %s may not use", module.Name)
		for _, name := range sorted {
			text += fmt.Sprintf("\n  %s, as it does at %s", name, names[name])
		}
		errs = append(errs, errors.New(text+"\n"+module.HowToAllow(sorted...)))
	}
	slices.SortFunc(errs, func(a, b error) int { return strings.Compare(a.Error(), b.Error()) })
	return errors.Join(errs...)
}

// warnReplaced says that a method takes the place of the library's in one of its
// classes, where it had one or inherited it.
func (p *Pipeline) warnReplaced(pf *ParsedFile, class *vm.Class, table *vm.VTable, m *compiler.MethodDef) {
	if p.Warn == nil || !class.Library {
		return
	}
	old := table.Lookup(p.VM.Selectors.Intern(m.Selector))
	if old == nil {
		return
	}
	if old, ok := old.(*vm.CompiledMethod); ok && (!old.IsLibrary() || old.Source == m.SourceText) {
		return
	}
	side := ""
	if table == class.ClassVTable {
		side = " class"
	}
	fmt.Fprintf(p.Warn, "%s:%d:%d: warning: this replaces %s%s>>%s of the library, for all code\n",
		pf.Path, m.SpanVal.Start.Line, m.SpanVal.Start.Column, class.Name, side, m.Selector)
}

// qualifiedName returns "ns::name" if ns is non-empty, otherwise just "name".
func qualifiedName(ns, name string) string {
	if ns != "" {
		return ns + "::" + name
	}
	return name
}
