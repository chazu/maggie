// Maggie CLI - the main entry point for running Maggie programs
package main

import (
	_ "embed"
	"flag"
	"fmt"
	"io"
	"maps"
	"net"
	"os"
	"path/filepath"
	"runtime/debug"
	"runtime/pprof"
	"slices"
	"strconv"
	"strings"
	"time"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/manifest"
	"github.com/chazu/maggie/pipeline"
	"github.com/chazu/maggie/server"
	"github.com/chazu/maggie/version"
	"github.com/chazu/maggie/vm"
)

//go:embed maggie.image
var embeddedImage []byte

// projectEntryPoint is the default entry point for full-system builds.
// When non-empty, the binary runs this entry point when invoked with no
// arguments instead of dropping to the REPL. Set via init() in a generated
// project_config.go during "mag build --full".
var projectEntryPoint string

// projectNamespace is the project namespace for full-system builds.
// Used to qualify the projectEntryPoint class name.
var projectNamespace string

// projectWrapperRegistrars holds Go-wrap package registration functions
// for full-system builds. Populated by init() in generated project_config.go.
var projectWrapperRegistrars []func(*vm.VM)

// reorderArgs moves flags (arguments starting with "-") before positional
// arguments so that Go's flag package parses them even when interspersed
// with paths (e.g., "mag ./src/... --save-image app.image").
//
// Once a known subcommand is encountered, all remaining arguments are passed
// through unchanged so that subcommand-specific flags (like --help) are not
// intercepted by the top-level flag parser.
func reorderArgs(args []string) []string {
	// Subcommands that handle their own flags
	subcommands := map[string]bool{
		"build": true, "deps": true, "fmt": true, "new": true,
		"wrap": true, "doc": true, "doctest": true,
		"help": true, "lsp": true, "test": true, "run": true,
		"typecheck": true, "api": true, "check": true, "version": true,
	}
	// Known top-level flags that take a value argument
	valueFlags := map[string]bool{
		"-m": true, "--m": true,
		"-save-image": true, "--save-image": true,
		"-image": true, "--image": true,
		"-port": true, "--port": true,
		"-profile-rate": true, "--profile-rate": true,
		"-profile-output": true, "--profile-output": true,
	}
	var flags, positional []string
	for i := 0; i < len(args); i++ {
		a := args[i]
		// If this is a known subcommand, pass it and everything after it through as-is
		if subcommands[a] {
			positional = append(positional, args[i:]...)
			break
		}
		if strings.HasPrefix(a, "-") {
			flags = append(flags, a)
			// If this flag takes a value and it's not using "=" syntax, consume next arg too
			if !strings.Contains(a, "=") && valueFlags[a] && i+1 < len(args) {
				i++
				flags = append(flags, args[i])
			}
		} else {
			positional = append(positional, a)
		}
	}
	return append(flags, positional...)
}

func main() {
	program, err := takeAttached()
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		os.Exit(1)
	}
	if os.Args[0] == vm.IsolatedWorkerName {
		vmInst, err := loadVM("", false)
		if err == nil {
			vmInst.UseGoCompiler(compiler.Compile)
			vmInst.ServeIsolated()
		}
		os.Exit(0)
	}
	// Programs in Maggie make many short-lived objects, and most have little
	// that lives long. Collecting half as often as Go does by default costs
	// little memory and makes them up to a third faster.
	if os.Getenv("GOGC") == "" {
		debug.SetGCPercent(200)
	}
	if program != nil && !program.Full {
		os.Exit(runAttached(program))
	}
	os.Exit(run())
}

func run() (exitCode int) {
	// Recover from panics so deferred profiler/pprof flushes still run.
	defer func() {
		if r := recover(); r != nil {
			fmt.Fprintf(os.Stderr, "%v\n", r)
			exitCode = 1
		}
	}()
	// What follows `--` belongs to the program: see `System args`.
	args, programArgs := os.Args[1:], []string(nil)
	if projectEntryPoint != "" {
		programArgs = args // a binary made by `mag build --full` is the program
	}
	if i := slices.Index(args, "--"); i >= 0 {
		args, programArgs = args[:i], args[i+1:]
	}
	vm.SetProgramArgs(programArgs)
	args, err := takePermissionFlags(args)
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		return 2
	}
	os.Args = append(os.Args[:1:1], reorderArgs(args)...)
	verbose := flag.Bool("v", false, "Verbose output")
	interactive := flag.Bool("i", false, "Start interactive REPL")
	mainEntry := flag.String("m", "", "Main entry point (e.g., 'Main.run' or just 'main')")
	noRC := flag.Bool("no-rc", false, "Skip loading ~/.maggierc")
	saveImagePath := flag.String("save-image", "", "Save VM state to image file after loading sources")
	customImagePath := flag.String("image", "", "Load custom image instead of embedded default")
	serveMode := flag.Bool("serve", false, "Start language server (gRPC + Connect HTTP/JSON)")
	servePort := flag.Int("port", 4567, "Language server port (used with --serve)")
	serveHost := flag.String("host", "127.0.0.1", "Language server bind address (used with --serve); eval is unauthenticated, so bind beyond loopback (e.g. 0.0.0.0 in a container) only on a trusted network")
	lspMode := flag.Bool("lsp", false, "Start LSP server on stdio")
	versionFlag := flag.Bool("version", false, "Print the version")
	profileMode := flag.Bool("profile", false, "Enable wall-clock sampling profiler")
	profileRate := flag.Int("profile-rate", 1000, "Sampling rate in Hz (default 1000)")
	profileOutput := flag.String("profile-output", "profile.folded", "Profile output file")
	pprofMode := flag.Bool("pprof", false, "Enable Go pprof CPU profiler")

	flag.Usage = func() {
		p := progName()
		fmt.Fprintf(os.Stderr, "Usage: %s [options] [paths...] [-- program arguments...]\n", p)
		fmt.Fprintf(os.Stderr, "       %s check [--json] [files or dirs...]    (formatting, names, types, effects and tests)\n", p)
		fmt.Fprintf(os.Stderr, "       %s deps [resolve|update|list]\n", p)
		fmt.Fprintf(os.Stderr, "       %s fmt [--check] [files or dirs...]\n", p)
		fmt.Fprintf(os.Stderr, "       %s wrap [packages...]                 (generate Go bindings)\n", p)
		fmt.Fprintf(os.Stderr, "       %s build [--full] [-o output]           (compile custom binary)\n", p)
		fmt.Fprintf(os.Stderr, "       %s help [ClassName|Class>>method]       (show help for classes/methods)\n", p)
		fmt.Fprintf(os.Stderr, "       %s doc [--output dir] [--title title]\n", p)
		fmt.Fprintf(os.Stderr, "       %s doctest [--verbose] [--class name]\n", p)
		fmt.Fprintf(os.Stderr, "       %s run [-t target]                      (run the project entry point)\n", p)
		fmt.Fprintf(os.Stderr, "       %s test [dir]                           (run project tests)\n", p)
		fmt.Fprintf(os.Stderr, "       %s typecheck [files or dirs...]         (optional type checking)\n", p)
		fmt.Fprintf(os.Stderr, "       %s api [class] [--json]                 (show the image API)\n", p)
		fmt.Fprintf(os.Stderr, "       %s new [name]                           (scaffold a project)\n\n", p)
		fmt.Fprintf(os.Stderr, "Starts Maggie with the default image and compiles .mag files from the given paths.\n")
		fmt.Fprintf(os.Stderr, "If no paths are given and a maggie.toml exists, loads the project from it.\n\n")
		fmt.Fprintf(os.Stderr, "Options:\n")
		flag.PrintDefaults()
		fmt.Fprintf(os.Stderr, "\nExamples:\n")
		fmt.Fprintf(os.Stderr, "  %s -i                 # Start REPL\n", p)
		fmt.Fprintf(os.Stderr, "  %s hello.mag           # Run a script: definitions, then statements\n", p)
		fmt.Fprintf(os.Stderr, "  %s ./src -m main      # Load src/, run 'main' method\n", p)
		fmt.Fprintf(os.Stderr, "  %s ./... -m App.start # Load recursively, run App.start\n", p)
		fmt.Fprint(os.Stderr, permissionsUsage)
		fmt.Fprintf(os.Stderr, "\nImages:\n")
		fmt.Fprintf(os.Stderr, "  %s ./src/... --save-image app.image  # Compile sources, save image\n", p)
		fmt.Fprintf(os.Stderr, "  %s --image app.image -m Main.start   # Run from custom image\n", p)
		fmt.Fprintf(os.Stderr, "\nProject & Dependencies:\n")
		fmt.Fprintf(os.Stderr, "  %s -m Main.start      # Load project from maggie.toml, run entry point\n", p)
		fmt.Fprintf(os.Stderr, "  %s deps               # Resolve and fetch dependencies\n", p)
		fmt.Fprintf(os.Stderr, "  %s deps update         # Re-resolve ignoring lock file\n", p)
		fmt.Fprintf(os.Stderr, "  %s deps list           # Show dependency tree\n", p)
		fmt.Fprintf(os.Stderr, "\nFormatting:\n")
		fmt.Fprintf(os.Stderr, "  %s fmt                        # Format all .mag files in current dir\n", p)
		fmt.Fprintf(os.Stderr, "  %s fmt lib/Array.mag          # Format a specific file\n", p)
		fmt.Fprintf(os.Stderr, "  %s fmt --check lib/           # Check formatting (non-zero exit if changes needed)\n", p)
		fmt.Fprintf(os.Stderr, "\nProject:\n")
		fmt.Fprintf(os.Stderr, "  %s new myapp                  # Create a new Maggie project\n", p)
		fmt.Fprintf(os.Stderr, "\nHelp:\n")
		fmt.Fprintf(os.Stderr, "  %s help                       # List all classes\n", p)
		fmt.Fprintf(os.Stderr, "  %s help Array                 # Show Array class help\n", p)
		fmt.Fprintf(os.Stderr, "  %s help Array>>at:            # Show method docstring\n", p)
		fmt.Fprintf(os.Stderr, "  %s help MyApp::Button         # Show FQN class help\n", p)
		fmt.Fprintf(os.Stderr, "\nDocumentation:\n")
		fmt.Fprintf(os.Stderr, "  %s doc                        # Generate HTML docs from image\n", p)
		fmt.Fprintf(os.Stderr, "  %s doc --output ./site        # Generate to specific directory\n", p)
		fmt.Fprintf(os.Stderr, "  %s doc --serve                # Generate docs and serve on :8080\n", p)
		fmt.Fprintf(os.Stderr, "  %s doc --serve --port 3000    # Generate docs and serve on :3000\n", p)
		fmt.Fprintf(os.Stderr, "  %s doctest                    # Run docstring tests\n", p)
		fmt.Fprintf(os.Stderr, "  %s doctest --verbose          # Run with detailed output\n", p)
		fmt.Fprintf(os.Stderr, "\nLanguage Server:\n")
		fmt.Fprintf(os.Stderr, "  %s --serve                    # Start language server on 127.0.0.1:4567\n", p)
		fmt.Fprintf(os.Stderr, "  %s ./lib/... --serve --port 8080  # Load libs, serve on 127.0.0.1:8080\n", p)
		fmt.Fprintf(os.Stderr, "  %s --serve --host 0.0.0.0     # All interfaces (unauthenticated eval!)\n", p)
		fmt.Fprintf(os.Stderr, "  %s --lsp                      # Start LSP server on stdio\n", p)
		fmt.Fprintf(os.Stderr, "  %s lsp                        # Same as --lsp (subcommand form)\n", p)
		fmt.Fprintf(os.Stderr, "\nLearning Maggie:\n")
		fmt.Fprintf(os.Stderr, "  %s help <topic>                       # API reference for any class or method\n", p)
		fmt.Fprintf(os.Stderr, "  %s doc --serve                        # Browsable HTML docs on localhost\n", p)
		fmt.Fprintf(os.Stderr, "  %s doctest                            # Run doc tests to verify examples\n", p)
		fmt.Fprintf(os.Stderr, "  examples/                              # Runnable example programs\n")
		fmt.Fprintf(os.Stderr, "  lib/guide/                             # Tutorial chapters (start here!)\n")
	}
	flag.Parse()

	// Handle subcommands
	args = flag.Args()
	if *versionFlag || len(args) > 0 && args[0] == "version" {
		fmt.Println("mag", version.Version)
		return
	}
	var docMode string // "doc" or "doctest"
	var docArgs []string
	var helpArgs []string
	var apiArgs []string
	var apiRequested bool
	var typecheckArgs []string
	if len(args) > 0 {
		switch args[0] {
		case "lsp":
			*lspMode = true
		case "deps":
			handleDepsCommand(args[1:], *verbose)
			return
		case "fmt":
			handleFmtCommand(args[1:])
			return
		case "new":
			handleNewCommand(args[1:])
			return
		case "wrap":
			handleWrapCommand(args[1:], *verbose)
			return
		case "build":
			handleBuildCommand(args[1:], *verbose)
			return
		case "test":
			handleTestCommand(args[1:], *verbose)
			return
		case "run":
			handleRunCommand(args[1:], *verbose)
			return
		case "check":
			return handleCheckCommand(args[1:], os.Stdout)
		case "typecheck":
			typecheckArgs = args[1:]
		case "help":
			helpArgs = args[1:]
		case "api":
			apiArgs = args[1:]
			apiRequested = true
		case "doc":
			docMode = "doc"
			docArgs = args[1:]
		case "doctest":
			docMode = "doctest"
			docArgs = args[1:]
		}
		// Also look for doc/doctest after source paths (e.g., "mag ./src doc --output dir")
		if docMode == "" {
			for i, arg := range args {
				if arg == "doc" || arg == "doctest" {
					docMode = arg
					docArgs = args[i+1:]
					args = args[:i] // keep only source paths before the subcommand
					break
				}
			}
		}
	}

	vmInst, err := loadVM(*customImagePath, *verbose)
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		return 1
	}
	defer vmInst.Shutdown()
	if err := wireVM(vmInst, *verbose); err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		return 1
	}

	pipe := newPipeline(vmInst, *verbose)
	imports := map[string][]string{}
	pipe.OnCompiled = func(files []pipeline.ParsedFile) { maps.Copy(imports, importsOfClasses(files)) }
	pipe.AllowScripts = true

	if !*noRC {
		if err := loadRC(vmInst, *verbose); err != nil {
			fmt.Fprintf(os.Stderr, "Warning: error loading ~/.maggierc: %v\n", err)
		}
	}

	// The user's own .maggierc may do what they may; programs need permission.
	vmInst.SetPermissions(permissionsFor(nil))

	if *pprofMode {
		stop, err := startPprof(*verbose)
		if err != nil {
			fmt.Fprintf(os.Stderr, "Error: %v\n", err)
			return 1
		}
		defer stop()
	}
	if *profileMode {
		stop := startSamplingProfiler(vmInst, *profileRate, *profileOutput, *verbose)
		defer stop()
	}

	// Compile paths from command line or project manifest
	// Use trimmed args if doc/doctest was found mid-args, otherwise flag.Args()
	paths := args
	if *lspMode && len(paths) > 0 && paths[0] == "lsp" {
		paths = paths[1:] // strip "lsp" subcommand from paths
	}
	if docMode != "" && len(paths) > 0 && (paths[0] == "doc" || paths[0] == "doctest") {
		paths = nil // doc/doctest at start: no source paths
	}
	if helpArgs != nil && len(paths) > 0 && paths[0] == "help" {
		paths = nil // help at start: no source paths
	}
	if typecheckArgs != nil && len(paths) > 0 && paths[0] == "typecheck" {
		paths = nil // typecheck at start: no source paths
	}
	if apiRequested && len(paths) > 0 && paths[0] == "api" {
		paths = nil // api at start: no source paths
	}

	var loadedManifest *manifest.Manifest
	if len(paths) > 0 {
		totalMethods := 0
		for _, path := range paths {
			methods, err := pipe.CompilePath(path)
			if err != nil {
				fmt.Fprintf(os.Stderr, "Error: %v\n", err)
				return 1
			}
			totalMethods += methods
		}
		if *verbose && totalMethods > 0 {
			fmt.Printf("Compiled %d methods\n", totalMethods)
		}
	} else if docMode != "" || helpArgs != nil || apiRequested || *mainEntry != "" || *saveImagePath != "" {
		// No paths but doc/doctest/main/save-image requested: try loading from maggie.toml
		if m, _ := manifest.FindAndLoad("."); m != nil {
			loadedManifest = m
			if projectNamespace == "" {
				projectNamespace = m.Project.Namespace
			}
			vmInst.SetPermissions(permissionsFor(m))
			methods, err := pipe.LoadProject(m)
			if err != nil {
				fmt.Fprintf(os.Stderr, "Error loading project: %v\n", err)
				return 1
			}
			if *verbose && methods > 0 {
				fmt.Printf("Project %s: compiled %d methods\n", m.Project.Name, methods)
			}
			// Use project entry point as main if not specified
			if *mainEntry == "" && m.Source.Entry != "" {
				*mainEntry = m.Source.Entry
			}
		}
	}

	// Save image if requested (after loading all sources, before running main)
	if *saveImagePath != "" {
		// [image] include-source applies whether the sources came from the
		// manifest or from explicit paths inside the project.
		opts := vm.ImageSaveOptions{}
		m := loadedManifest
		if m == nil {
			m, _ = manifest.FindAndLoad(".")
		}
		if m != nil {
			opts.StripSource = !m.Image.KeepsSource()
		}
		if err := vmInst.SaveImageWith(*saveImagePath, opts); err != nil {
			fmt.Fprintf(os.Stderr, "Error saving image: %v\n", err)
			return 1
		}
		if *verbose {
			fmt.Printf("Image saved to %s\n", *saveImagePath)
		}
	}

	// Handle doc/doctest subcommands (after sources are compiled)
	if docMode == "doc" {
		handleDocCommand(vmInst, docArgs)
		// Check if --serve was requested
		if docArgsContain(docArgs, "--serve") {
			port := docArgPort(docArgs)
			outputDir := docArgOutput(docArgs)
			handleDocServe(vmInst, outputDir, port)
		}
		return 0
	}
	if docMode == "doctest" {
		handleDoctestCommand(vmInst, imports, docArgs)
		return 0
	}

	// Handle help subcommand (after sources are compiled)
	if helpArgs != nil {
		handleHelpCommand(vmInst, helpArgs)
		return 0
	}

	// Handle api subcommand (compact machine-readable API index)
	if apiRequested {
		return handleApiCommand(vmInst, apiArgs)
	}

	// Handle typecheck subcommand (after VM initialized)
	if typecheckArgs != nil {
		handleTypecheckCommand(typecheckArgs, vmInst)
		return 0
	}

	// Start language server if --serve is set (background if -m also set)
	if *serveMode {
		addr := languageServerAddr(*serveHost, *servePort)
		if !isLoopbackHost(*serveHost) {
			fmt.Fprintf(os.Stderr, "WARNING: language server bound to %s: its eval service runs arbitrary code with no authentication — anyone who can reach this address can execute code as you.\n", addr)
		}
		srv := newLanguageServer(vmInst, addr)
		defer srv.Stop()
		if *mainEntry != "" {
			startServerBackground(srv, addr)
		} else {
			vmInst.Freeze()
			if err := srv.ListenAndServe(addr); err != nil {
				fmt.Fprintf(os.Stderr, "Server error: %v\n", err)
				return 1
			}
			return 0
		}
	}

	vmInst.Freeze()

	for _, script := range pipe.Scripts {
		result, err := catchUnhandled(vmInst, func() vm.Value { return vmInst.Execute(script, vm.Nil, nil) })
		if err != nil {
			fmt.Fprintf(os.Stderr, "Error: %v\n", err)
			return 1
		}
		if result.IsSmallInt() {
			return entryExitCode(result.SmallInt())
		}
	}

	if *mainEntry != "" {
		result, err := runMain(vmInst, *mainEntry, *verbose)
		if err != nil {
			fmt.Fprintf(os.Stderr, "Error: %v\n", err)
			return 1
		}
		if result.IsSmallInt() {
			return entryExitCode(result.SmallInt())
		}
		return 0
	}

	if *lspMode {
		lsp := server.NewLSP(vmInst)
		if err := lsp.Run(); err != nil {
			fmt.Fprintf(os.Stderr, "LSP error: %v\n", err)
			return 1
		}
		return 0
	}

	// If this is a full-system build with a default entry point, run it
	// when no explicit -m was given and no other action was taken.
	if projectEntryPoint != "" && *mainEntry == "" && len(paths) == 0 && !*interactive {
		result, err := runMain(vmInst, projectEntryPoint, *verbose)
		if err != nil {
			fmt.Fprintf(os.Stderr, "Error: %v\n", err)
			return 1
		}
		if result.IsSmallInt() {
			return entryExitCode(result.SmallInt())
		}
		return 0
	}

	// Start REPL if requested or if no paths given
	if *interactive || (len(paths) == 0 && *mainEntry == "") {
		if flagPermissions == nil {
			vmInst.SetPermissions(nil) // it is the user who types there
		}
		runREPL(vmInst)
	}
	return 0
}

// loadRC loads ~/.maggierc if it exists
func loadVM(customImagePath string, verbose bool) (*vm.VM, error) {
	vmInst := vm.NewVM()
	if customImagePath != "" {
		if err := vmInst.LoadImage(customImagePath); err != nil {
			return nil, fmt.Errorf("loading image %s: %w", customImagePath, err)
		}
	} else {
		if err := vmInst.LoadImageFromBytes(embeddedImage); err != nil {
			return nil, fmt.Errorf("loading embedded image: %w", err)
		}
	}
	vmInst.ReRegisterNilPrimitives()
	applyPrimitiveDocstrings(vmInst)
	vmInst.ReRegisterBooleanPrimitives()

	if verbose {
		fmt.Printf("Loaded default image (%d bytes)\n", len(embeddedImage))
	}
	return vmInst, nil
}

func wireVM(vmInst *vm.VM, verbose bool) error {
	vmInst.UseGoCompiler(compiler.Compile)
	vmInst.SetIsolatedWorker(vm.IsolatedWorker)
	if auditFile != "" {
		if err := vmInst.SetAudit(auditFile); err != nil {
			return fmt.Errorf("the audit log: %w", err)
		}
	}
	for _, register := range projectWrapperRegistrars {
		register(vmInst)
	}

	vmInst.SetFileInFunc(func(v *vm.VM, source string, sourcePath string, nsOverride string, verbose bool) (int, error) {
		p := &pipeline.Pipeline{VM: v, Warn: os.Stderr}
		if verbose {
			p.Verbose = os.Stdout
		}
		return p.CompileSourceFile(source, sourcePath, nsOverride)
	})
	vmInst.SetFileInBatchFunc(func(v *vm.VM, dirPath string, verbose bool) (int, error) {
		p := &pipeline.Pipeline{VM: v, Warn: os.Stderr}
		if verbose {
			p.Verbose = os.Stdout
		}
		return p.CompilePath(dirPath + "/...")
	})

	if verbose {
		fmt.Printf("Compiler: %s\n", vmInst.CompilerName())
	}
	return nil
}

func newPipeline(vmInst *vm.VM, verbose bool) *pipeline.Pipeline {
	var verboseWriter io.Writer
	if verbose {
		verboseWriter = os.Stdout
	}
	return &pipeline.Pipeline{VM: vmInst, Verbose: verboseWriter, Warn: os.Stderr}
}

func startPprof(verbose bool) (func(), error) {
	f, err := os.Create("cpu.pprof")
	if err != nil {
		return nil, fmt.Errorf("creating cpu.pprof: %w", err)
	}
	if err := pprof.StartCPUProfile(f); err != nil {
		f.Close()
		return nil, fmt.Errorf("starting pprof: %w", err)
	}
	return func() {
		pprof.StopCPUProfile()
		f.Close()
		if verbose {
			fmt.Println("Go CPU profile written to cpu.pprof")
		}
	}, nil
}

func startSamplingProfiler(vmInst *vm.VM, rate int, output string, verbose bool) func() {
	interval := time.Second / time.Duration(rate)
	vmInst.StartSamplingProfiler(interval)
	if verbose {
		fmt.Printf("Sampling profiler started at %d Hz\n", rate)
	}
	return func() {
		sp := vmInst.StopSamplingProfiler()
		if sp == nil {
			return
		}
		f, err := os.Create(output)
		if err != nil {
			fmt.Fprintf(os.Stderr, "Error creating profile output: %v\n", err)
			return
		}
		defer f.Close()
		if err := sp.WriteFoldedStacks(f); err != nil {
			fmt.Fprintf(os.Stderr, "Error writing profile: %v\n", err)
			return
		}
		stats := sp.Stats()
		if verbose {
			fmt.Printf("Profile written to %s (%d samples, %d dropped)\n",
				output, stats.TotalSamples, stats.Dropped)
		} else {
			fmt.Printf("Profile written to %s\n", output)
		}
	}
}

// languageServerAddr is the --serve listen address. The default host is
// loopback: the IDE services include unauthenticated eval.
func languageServerAddr(host string, port int) string {
	return net.JoinHostPort(host, strconv.Itoa(port))
}

// isLoopbackHost reports whether host only accepts local connections.
func isLoopbackHost(host string) bool {
	if host == "localhost" {
		return true
	}
	ip := net.ParseIP(host)
	return ip != nil && ip.IsLoopback()
}

func newLanguageServer(vmInst *vm.VM, addr string) *server.MaggieServer {
	return server.New(vmInst)
}

func startServerBackground(srv *server.MaggieServer, addr string) {
	go func() {
		if err := srv.ListenAndServe(addr); err != nil {
			fmt.Fprintf(os.Stderr, "Server error: %v\n", err)
		}
	}()
	time.Sleep(50 * time.Millisecond)
}

func loadRC(vmInst *vm.VM, verbose bool) error {
	home, err := os.UserHomeDir()
	if err != nil {
		return nil // Can't find home dir, skip silently
	}

	rcPath := filepath.Join(home, ".maggierc")
	if _, err := os.Stat(rcPath); os.IsNotExist(err) {
		return nil // No .maggierc, that's fine
	}

	if verbose {
		fmt.Printf("Loading %s\n", rcPath)
	}

	p := &pipeline.Pipeline{VM: vmInst, Warn: os.Stderr}
	if verbose {
		p.Verbose = os.Stdout
	}
	_, err = p.CompileFile(rcPath)
	return err
}

// runMain executes the specified main entry point
// entryExitCode maps an entry point's SmallInteger result to a process exit
// status. POSIX keeps only the low 8 bits, so passing the value through would
// turn e.g. 256 failures into exit 0 (success); anything outside 0..255 is
// reported as a generic failure instead.
func entryExitCode(n int64) int {
	if n < 0 || n > 255 {
		return 1
	}
	return int(n)
}

// runMainEntry sends the entry-point message and converts an unhandled Maggie
// exception (propagated as a panic) into a readable error instead of letting it
// reach the top-level recover, which prints the raw Go struct via %v.
func catchUnhandled(vmInst *vm.VM, run func() vm.Value) (result vm.Value, err error) {
	defer func() {
		if r := recover(); r != nil {
			if msg, ok := vm.FormatUnhandledPanic(vmInst, r); ok {
				result = vm.Nil
				err = fmt.Errorf("%s", msg)
				return
			}
			panic(r)
		}
	}()
	return run(), nil
}

func runMainEntry(vmInst *vm.VM, receiver vm.Value, selector string) (vm.Value, error) {
	return catchUnhandled(vmInst, func() vm.Value { return vmInst.Send(receiver, selector, nil) })
}

func runMain(vmInst *vm.VM, entry string, verbose bool) (vm.Value, error) {
	var className, methodName string

	// Parse entry point: "ClassName.methodName" or just "methodName"
	if strings.Contains(entry, ".") {
		parts := strings.SplitN(entry, ".", 2)
		className = parts[0]
		methodName = parts[1]
	} else {
		// Look for a global method or Object method
		className = "Object"
		methodName = entry
	}

	if verbose {
		fmt.Printf("Looking for %s.%s\n", className, methodName)
	}

	// Find the class — try bare name first, then with project namespace
	qualifiedName := className
	class := vmInst.Classes.Lookup(className)
	if class == nil && projectNamespace != "" {
		qualifiedName = projectNamespace + "::" + className
		class = vmInst.Classes.Lookup(qualifiedName)
	}
	if class == nil {
		return vm.Nil, fmt.Errorf("class %q not found", className)
	}

	if verbose {
		fmt.Printf("Found class %s\n", qualifiedName)
	}

	// Check for class method first, then instance method
	selectorID := vmInst.Selectors.Intern(methodName)
	classMethod := class.ClassVTable.Lookup(selectorID)
	if classMethod != nil {
		if verbose {
			fmt.Printf("Found class method %s, executing...\n", methodName)
		}
		// Execute class method - send to the class itself (a first-class
		// class value; a Symbol naming the class is just a Symbol)
		classValue := vmInst.ClassValue(class)
		return runMainEntry(vmInst, classValue, methodName)
	}

	if verbose {
		fmt.Printf("No class method found, checking instance methods...\n")
	}

	// Check for instance method
	method := class.LookupMethod(vmInst.Selectors, methodName)
	if method == nil {
		return vm.Nil, fmt.Errorf("method %q not found on %s", methodName, className)
	}

	if verbose {
		fmt.Printf("Found instance method %s, executing...\n", methodName)
	}

	// Execute instance method on nil
	return runMainEntry(vmInst, vm.Nil, methodName)
}

// vmConfigFromManifest converts a manifest's [runtime] section into a vm.VMConfig.
// Zero-valued fields are left at zero so that VMConfig.mergeDefaults() fills them.
func vmConfigFromManifest(m *manifest.Manifest) vm.VMConfig {
	if m == nil {
		return vm.VMConfig{}
	}
	return vm.VMConfig{
		MaxStackDepth:   m.Runtime.MaxStackDepth,
		MaxFrameDepth:   m.Runtime.MaxFrameDepth,
		InitialStack:    m.Runtime.InitialStack,
		InitialFrames:   m.Runtime.InitialFrames,
		MailboxCapacity: m.Runtime.MailboxCapacity,
	}
}
