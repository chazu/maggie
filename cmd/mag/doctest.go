// Maggie docstring test runner — Phase 3.2 of the documentation system.
//
// Extracts test blocks from method docstrings across all classes, parses
// >>> assertion lines, compiles and evaluates both sides, and compares results.
//
// Usage:
//
//	mag doctest                    # Run all docstring tests
//	mag doctest --verbose          # Show each test as it runs
//	mag doctest --class Array      # Run tests only for Array class
package main

import (
	"fmt"
	"os"
	"sort"
	"strings"
	"time"

	"github.com/chazu/maggie/compiler"
	"github.com/chazu/maggie/vm"
)

// ---------------------------------------------------------------------------
// Test model
// ---------------------------------------------------------------------------

// doctestAssertion represents a single >>> assertion within a test block.
type doctestAssertion struct {
	Line     string // full original line
	Expr     string // left-hand expression
	Expected string // right-hand expected expression (empty for setup lines)
}

// doctestResult captures the outcome of a single assertion.
type doctestResult struct {
	Assertion   doctestAssertion
	Passed      bool
	ActualStr   string // printString of actual result
	ExpectedStr string // printString of expected result
	Error       string // non-empty if compilation or execution failed
}

// doctestOfClass stands for a selector where a test is of the class itself.
const doctestOfClass = "(class docstring)"

// doctestMethodResult groups results for one method.
type doctestMethodResult struct {
	ClassName   string
	Selector    string
	IsClassSide bool
	Results     []doctestResult
}

// ---------------------------------------------------------------------------
// Entry point
// ---------------------------------------------------------------------------

// handleDoctestCommand is the entry point for `mag doctest`.
// imports holds what the files of classes import.
func handleDoctestCommand(vmInst *vm.VM, imports map[string][]string, args []string) {
	if wantsHelp(args) {
		subcmdUsage("doctest [flags]",
			"Run tests embedded in method docstrings.",
			usageFlags([][2]string{
				{"-v, --verbose", "Show each test as it runs"},
				{"-c, --class <name>", "Run tests only for the named class"},
			}),
			usageExamples([][2]string{
				{"mag doctest", "Run all docstring tests"},
				{"mag doctest --verbose", "Run with detailed output"},
				{"mag doctest --class Array", "Run tests for Array only"},
			}),
		)
	}

	verbose := false
	classFilter := ""

	// Parse doctest-specific flags.
	for i := 0; i < len(args); i++ {
		switch args[i] {
		case "--verbose", "-v":
			verbose = true
		case "--class", "-c":
			if i+1 < len(args) {
				i++
				classFilter = args[i]
			} else {
				fmt.Fprintf(os.Stderr, "Error: --class requires a class name argument\n")
				os.Exit(1)
			}
		default:
			if strings.HasPrefix(args[i], "--class=") {
				classFilter = strings.TrimPrefix(args[i], "--class=")
			} else if strings.HasPrefix(args[i], "-") {
				fmt.Fprintf(os.Stderr, "Unknown doctest flag: %s\n", args[i])
				os.Exit(1)
			}
		}
	}

	fmt.Println("Running docstring tests...")
	fmt.Println()

	startTime := time.Now()
	allResults := collectAndRunDoctests(vmInst, func(cls *vm.Class) bool {
		return classFilter == "" || cls.Name == classFilter || cls.FullName() == classFilter
	}, imports)
	elapsed := time.Since(startTime)

	// Print results grouped by class.
	printDoctestResults(allResults, verbose)

	// Summarize.
	passed, failed, total := tallyDoctestResults(allResults)

	fmt.Println(dtColorDim + strings.Repeat(dtRule, 40) + dtColorReset)
	if failed > 0 {
		fmt.Printf("Results: %s%d passed%s, %s%d failed%s, %d total (%s)\n",
			dtColorGreen, passed, dtColorReset, dtColorRed, failed, dtColorReset, total, elapsed.Round(time.Millisecond))
	} else if total > 0 {
		fmt.Printf("Results: %s%d passed%s, %d total (%s)\n",
			dtColorGreen, passed, dtColorReset, total, elapsed.Round(time.Millisecond))
	} else {
		fmt.Printf("No docstring tests found.\n")
	}

	if failed > 0 {
		os.Exit(1)
	}
}

// ---------------------------------------------------------------------------
// Test collection and execution
// ---------------------------------------------------------------------------

// collectAndRunDoctests walks all classes and methods, extracts test blocks
// from docstrings, and executes the assertions, for the classes that wanted
// answers true for. Results are grouped by method. A test sees the names that its
// class sees; imports holds what the files of classes import.
func collectAndRunDoctests(vmInst *vm.VM, wanted func(*vm.Class) bool, imports map[string][]string) []doctestMethodResult {
	var allResults []doctestMethodResult

	classes := vmInst.Classes.All()
	// Sort classes by name for deterministic output.
	sort.Slice(classes, func(i, j int) bool {
		return classes[i].FullName() < classes[j].FullName()
	})

	for _, cls := range classes {
		if !wanted(cls) {
			continue
		}
		scope := doctestScope{vmInst, cls.Namespace, imports[cls.FullName()]}

		// Class-level docstring.
		if cls.DocString != "" {
			sections := ParseDocString(cls.DocString)
			var classResults []doctestResult
			for _, sec := range sections {
				if sec.Type != DocTest {
					continue
				}
				assertions := parseDoctestAssertions(sec.Content)
				classResults = append(classResults,
					scope.runBlock(assertions)...)
			}
			if len(classResults) > 0 {
				allResults = append(allResults, doctestMethodResult{
					ClassName:   cls.FullName(),
					Selector:    doctestOfClass,
					IsClassSide: false,
					Results:     classResults,
				})
			}
		}

		// Instance methods.
		instanceMethods := cls.VTable.LocalMethods()
		allResults = append(allResults,
			scope.runMethods(cls, instanceMethods, false)...)

		// Class methods.
		classMethods := cls.ClassVTable.LocalMethods()
		allResults = append(allResults,
			scope.runMethods(cls, classMethods, true)...)
	}

	return allResults
}

// doctestScope is where the code of tests is compiled.
type doctestScope struct {
	vm        *vm.VM
	namespace string
	imports   []string
}

// evaluate answers the value of the last statement of source.
func (s doctestScope) evaluate(source string) (vm.Value, error) {
	def, err := compiler.ParseDoIt(source)
	if err != nil {
		return vm.Nil, fmt.Errorf("compile: %w", err)
	}
	method, err := compiler.CompileMethodDefWithContext(def, s.vm.Selectors, s.vm.Symbols, s.vm.Registry(), nil, s.namespace, s.imports, s.vm.Classes)
	if err != nil {
		return vm.Nil, fmt.Errorf("compile: %w", err)
	}
	method.Source = source
	result, err := s.vm.ExecuteSafe(method, vm.Nil, nil)
	if err != nil {
		return vm.Nil, fmt.Errorf("runtime: %w", err)
	}
	return result, nil
}

// runMethods runs docstring tests for a map of methods on a single class.
func (s doctestScope) runMethods(cls *vm.Class, methods map[int]vm.Method, isClassSide bool) []doctestMethodResult {
	var results []doctestMethodResult

	// Collect and sort selector IDs for deterministic order.
	selectorIDs := make([]int, 0, len(methods))
	for selID := range methods {
		selectorIDs = append(selectorIDs, selID)
	}
	sort.Ints(selectorIDs)

	for _, selID := range selectorIDs {
		method := methods[selID]

		docStr := vm.MethodDocString(method)
		if docStr == "" {
			continue
		}

		sections := ParseDocString(docStr)
		if len(sections) == 0 {
			continue
		}

		selectorName := s.vm.Selectors.Name(selID)
		if selectorName == "" {
			selectorName = vm.MethodName(method)
		}

		var methodResults []doctestResult

		for _, sec := range sections {
			if sec.Type != DocTest {
				continue
			}

			assertions := parseDoctestAssertions(sec.Content)
			if len(assertions) == 0 {
				continue
			}

			// Run the test block with shared scope by compiling all
			// lines into a single method that collects assertion results.
			methodResults = append(methodResults,
				s.runBlock(assertions)...)
		}

		if len(methodResults) > 0 {
			results = append(results, doctestMethodResult{
				ClassName:   cls.FullName(),
				Selector:    selectorName,
				IsClassSide: isClassSide,
				Results:     methodResults,
			})
		}
	}

	return results
}

// isSmalltalkCommentOnly reports whether the trimmed line is entirely a
// Smalltalk comment. Double-quoted spans are comments (strings use single
// quotes), so such a line carries no statement and must not be assembled into
// a doIt. "" inside a comment is an escaped quote.
func isSmalltalkCommentOnly(s string) bool {
	if !strings.HasPrefix(s, "\"") {
		return false
	}
	i := 1
	for i < len(s) {
		if s[i] == '"' {
			if i+1 < len(s) && s[i+1] == '"' {
				i += 2
				continue
			}
			return strings.TrimSpace(s[i+1:]) == "" // closing quote → rest must be blank
		}
		i++
	}
	return false // unterminated comment — leave as-is for the compiler to report
}

// doctestStatements splits a block into its statements. Each starts on a line
// of its own and goes on over the lines that are indented further, or that
// close its brackets or a string.
func doctestStatements(content string) []string {
	var out []string
	first, depth := 0, 0
	var quote byte // the one that is open where the line starts
	for _, line := range strings.Split(content, "\n") {
		trimmed := strings.TrimSpace(line)
		indent := len(line) - len(strings.TrimLeft(line, " \t"))
		switch {
		case quote != 0: // what is in a string counts as it is
			trimmed = strings.TrimPrefix(line, strings.Repeat(" ", min(first, indent)))
			out[len(out)-1] += "\n" + trimmed
		case trimmed == "":
			continue
		case len(out) > 0 && (depth > 0 || indent > first):
			out[len(out)-1] += "\n" + trimmed
		default:
			out = append(out, trimmed)
			first, depth = indent, 0
		}
		var n int
		n, quote = openBrackets(trimmed, quote)
		depth += n
	}
	return out
}

// openBrackets counts the brackets that a line opens, less those it closes,
// outside strings, comments and characters. It starts within quotes if quote
// is not 0, and answers what it ends in.
func openBrackets(line string, quote byte) (int, byte) {
	n := 0
	for i := 0; i < len(line); i++ {
		switch c := line[i]; {
		case quote != 0:
			if c == quote {
				quote = 0
			}
		case c == '\'' || c == '"':
			quote = c
		case c == '$':
			i++
		case c == '(' || c == '[' || c == '{':
			n++
		case c == ')' || c == ']' || c == '}':
			n--
		}
	}
	return n, quote
}

// parseDoctestAssertions extracts assertion lines (containing >>>) and setup
// lines from a test block's content. Setup lines are evaluated for side
// effects only.
func parseDoctestAssertions(content string) []doctestAssertion {
	var assertions []doctestAssertion

	for _, trimmed := range doctestStatements(content) {
		if isSmalltalkCommentOnly(trimmed) {
			// A "..." comment line is not a statement (Smalltalk strings use
			// single quotes). Treating it as a setup expression would splice
			// an empty statement into the assembled doIt → a parse error.
			continue
		}

		if !strings.Contains(trimmed, ">>>") {
			// Setup line: wrap as an assertion with no expected value.
			// We still run it; it just always "passes" (unless it errors).
			assertions = append(assertions, doctestAssertion{
				Line: trimmed,
				Expr: trimmed,
			})
			continue
		}

		parts := strings.SplitN(trimmed, ">>>", 2)
		if len(parts) != 2 {
			continue
		}

		expr := strings.TrimSpace(parts[0])
		expected := strings.TrimSpace(parts[1])

		if expr == "" {
			// Malformed: nothing before >>>. Skip with warning.
			fmt.Fprintf(os.Stderr, "Warning: skipping malformed assertion (empty expression): %s\n", trimmed)
			continue
		}
		if expected == "" {
			// Malformed: nothing after >>>. Skip with warning.
			fmt.Fprintf(os.Stderr, "Warning: skipping malformed assertion (empty expected value): %s\n", trimmed)
			continue
		}

		assertions = append(assertions, doctestAssertion{
			Line:     trimmed,
			Expr:     expr,
			Expected: expected,
		})
	}

	return assertions
}

// extractTempDecl detects a leading Smalltalk temp-declaration block in a
// doctest line. If the trimmed line begins with `|`, it returns the declared
// variable names (type annotations like `<Foo>` stripped) and the remainder of
// the line after the closing `|`. Otherwise it returns (nil, line unchanged).
func extractTempDecl(line string) (names []string, rest string) {
	trimmed := strings.TrimSpace(line)
	if !strings.HasPrefix(trimmed, "|") {
		return nil, line
	}
	end := strings.Index(trimmed[1:], "|")
	if end < 0 {
		return nil, line
	}
	inner := trimmed[1 : 1+end]
	rest = trimmed[1+end+1:]

	// Strip type annotations (`<...>`), then split on whitespace.
	for {
		lt := strings.Index(inner, "<")
		if lt < 0 {
			break
		}
		gt := strings.Index(inner[lt:], ">")
		if gt < 0 {
			break
		}
		inner = inner[:lt] + " " + inner[lt+gt+1:]
	}
	return append(names, strings.Fields(inner)...), rest
}

// runBlock runs a test block by compiling all lines into
// a single method. Each assertion captures its result into an array slot,
// so setup runs exactly once and variables persist across all lines.
func (s doctestScope) runBlock(assertions []doctestAssertion) []doctestResult {
	var results []doctestResult

	// Separate assertions that have expected values from setup lines.
	// Build a single method body that:
	// 1. Executes all lines in order
	// 2. Stores each assertion result into a results array
	// 3. Returns the results array
	type indexedAssertion struct {
		asrt      doctestAssertion
		resultIdx int // index in the results array, -1 for setup
	}

	var indexed []indexedAssertion
	assertionCount := 0
	for _, asrt := range assertions {
		if asrt.Expected == "" {
			indexed = append(indexed, indexedAssertion{asrt: asrt, resultIdx: -1})
		} else {
			indexed = append(indexed, indexedAssertion{asrt: asrt, resultIdx: assertionCount})
			assertionCount++
		}
	}

	// failBlock reports a compile or runtime error for the whole block. The
	// error is charged to the assertions; setup lines are only charged when
	// there are no assertions — otherwise a setup-only block that fails to
	// compile or signals at runtime would be reported as passing.
	failBlock := func(errMsg string) []doctestResult {
		for _, ia := range indexed {
			if ia.resultIdx >= 0 || assertionCount == 0 {
				results = append(results, doctestResult{Assertion: ia.asrt, Passed: false, Error: errMsg})
			} else {
				results = append(results, doctestResult{Assertion: ia.asrt, Passed: true})
			}
		}
		return results
	}

	// Build method body: __results := Array new: N. <lines>. ^__results
	// A line may itself open with a temp-declaration block (e.g.
	// `| ds <DistributedSupervisor> |`). Smalltalk allows only one temp block,
	// at the very start of a method, so such inline declarations are hoisted
	// into the single prelude and stripped from the body — otherwise the
	// assembled method has two `| ... |` blocks and fails to parse.
	tempNames := []string{"__dtResults"}
	seenTemp := map[string]bool{"__dtResults": true}

	var bodyLines []string
	bodyLines = append(bodyLines, fmt.Sprintf("__dtResults := Array new: %d", assertionCount))

	for _, ia := range indexed {
		expr := strings.TrimSpace(ia.asrt.Expr)
		if !strings.HasSuffix(expr, "$.") { // the character, not a full stop
			expr = strings.TrimSuffix(expr, ".")
		}
		names, rest := extractTempDecl(expr)
		for _, n := range names {
			if !seenTemp[n] {
				seenTemp[n] = true
				tempNames = append(tempNames, n)
			}
		}
		expr = strings.TrimSpace(rest)
		if ia.resultIdx < 0 {
			// Setup line (may now be empty if it was a bare declaration)
			if expr != "" {
				bodyLines = append(bodyLines, expr)
			}
		} else {
			// Assertion: store the value of its last statement
			bodyLines = append(bodyLines, fmt.Sprintf("__dtResults at: %d put: [%s] value", ia.resultIdx+1, expr))
		}
	}
	bodyLines = append(bodyLines, "^__dtResults")

	source := "| " + strings.Join(tempNames, " ") + " |\n    " + strings.Join(bodyLines, ".\n    ")

	resultsArray, err := s.evaluate(source)
	if err != nil {
		return failBlock(err.Error())
	}

	// Extract results and compare
	for _, ia := range indexed {
		if ia.resultIdx < 0 {
			results = append(results, doctestResult{Assertion: ia.asrt, Passed: true})
			continue
		}

		// Get actual value from results array
		actual := s.vm.Send(resultsArray, "at:", []vm.Value{vm.FromSmallInt(int64(ia.resultIdx + 1))})

		// Evaluate expected
		expected, err := s.evaluate(ia.asrt.Expected)
		if err != nil {
			results = append(results, doctestResult{
				Assertion: ia.asrt,
				Passed:    false,
				Error:     fmt.Sprintf("expected-value error: %s", err),
			})
			continue
		}

		pass, actualStr, expectedStr := doctestCompareValues(s.vm, actual, expected)
		results = append(results, doctestResult{
			Assertion:   ia.asrt,
			Passed:      pass,
			ActualStr:   actualStr,
			ExpectedStr: expectedStr,
		})
	}

	return results
}

// ---------------------------------------------------------------------------
// Value comparison
// ---------------------------------------------------------------------------

// doctestCompareValues compares two Maggie values. It first tries direct
// bitwise equality (fast path), then falls back to comparing their printString
// output. Returns (passed, actualStr, expectedStr).
func doctestCompareValues(vmInst *vm.VM, actual, expected vm.Value) (bool, string, string) {
	// Fast path: bitwise-identical values always match.
	if actual == expected {
		str := doctestPrintString(vmInst, actual)
		return true, str, str
	}

	// Compare via printString.
	actualStr := doctestPrintString(vmInst, actual)
	expectedStr := doctestPrintString(vmInst, expected)

	return actualStr == expectedStr, actualStr, expectedStr
}

// doctestPrintString sends printString to a value and returns the Go string.
// Falls back to a simple representation if printString fails.
func doctestPrintString(vmInst *vm.VM, v vm.Value) string {
	// Handle well-known values directly to avoid dispatch overhead and panics.
	switch v {
	case vm.Nil:
		return "nil"
	case vm.True:
		return "true"
	case vm.False:
		return "false"
	}

	if v.IsSmallInt() {
		return fmt.Sprintf("%d", v.SmallInt())
	}

	// Try sending printString via a safe wrapper to catch panics.
	result, ok := doctestSafeSend(vmInst, v, "printString")
	if ok && vm.IsStringValue(result) {
		return vmInst.Registry().GetStringContent(result)
	}

	// Fallback for floats.
	if v.IsFloat() {
		return fmt.Sprintf("%g", v.Float64())
	}

	// Fallback for strings (they are encoded as symbols).
	if vm.IsStringValue(v) {
		return "'" + vmInst.Registry().GetStringContent(v) + "'"
	}

	// Last resort: hex representation.
	return fmt.Sprintf("<value:0x%X>", v.RawBits())
}

// doctestSafeSend sends a message to a value and recovers from any panic.
func doctestSafeSend(vmInst *vm.VM, receiver vm.Value, selector string) (result vm.Value, ok bool) {
	defer func() {
		if r := recover(); r != nil {
			result = vm.Nil
			ok = false
		}
	}()
	result = vmInst.Send(receiver, selector, nil)
	return result, true
}

// ---------------------------------------------------------------------------
// Output
// ---------------------------------------------------------------------------

// ANSI color codes and result glyphs. These are variables, not constants, so
// they can be blanked out when color is disabled — an AI agent (or a log file)
// consuming `mag doctest` output should not have to strip escape sequences and
// box-drawing characters from its context. Disabled when NO_COLOR is set or
// stdout is not a terminal.
var (
	dtColorReset = "\033[0m"
	dtColorBold  = "\033[1m"
	dtColorRed   = "\033[31m"
	dtColorGreen = "\033[32m"
	dtColorDim   = "\033[90m"
	dtCheck      = "✓"
	dtCross      = "✗"
	dtRule       = "─"
)

func init() {
	if os.Getenv("NO_COLOR") != "" || !stdoutIsTerminal() {
		dtColorReset, dtColorBold, dtColorRed, dtColorGreen, dtColorDim = "", "", "", "", ""
		dtCheck, dtCross, dtRule = "ok ", "X ", "-"
	}
}

func stdoutIsTerminal() bool {
	fi, err := os.Stdout.Stat()
	return err == nil && (fi.Mode()&os.ModeCharDevice) != 0
}

// printDoctestResults renders the test results grouped by class and method.
func printDoctestResults(results []doctestMethodResult, verbose bool) {
	if len(results) == 0 {
		return
	}

	lastClass := ""

	for _, mr := range results {
		// Print class heading when it changes.
		if mr.ClassName != lastClass {
			if lastClass != "" {
				fmt.Println() // blank line between classes
			}
			fmt.Printf("%s%s%s\n", dtColorBold, mr.ClassName, dtColorReset)
			lastClass = mr.ClassName
		}

		// Print method heading.
		if mr.IsClassSide {
			fmt.Printf("  class>>%s\n", mr.Selector)
		} else {
			fmt.Printf("  >>%s\n", mr.Selector)
		}

		// Print each assertion result.
		for _, r := range mr.Results {
			// Skip setup lines in non-verbose mode if they passed.
			if r.Assertion.Expected == "" {
				if r.Passed {
					if verbose {
						fmt.Printf("    %s%s (setup)%s\n", dtColorDim, r.Assertion.Expr, dtColorReset)
					}
					continue
				}
				// Failed setup line.
				fmt.Printf("    %s%s %s (setup)%s\n", dtColorRed, dtCross, r.Assertion.Expr, dtColorReset)
				if r.Error != "" {
					fmt.Printf("      %sError: %s%s\n", dtColorRed, r.Error, dtColorReset)
				}
				continue
			}

			if r.Passed {
				fmt.Printf("    %s%s%s %s\n", dtColorGreen, dtCheck, dtColorReset, r.Assertion.Line)
			} else {
				fmt.Printf("    %s%s%s %s\n", dtColorRed, dtCross, dtColorReset, r.Assertion.Line)
				if r.Error != "" {
					fmt.Printf("      %sError: %s%s\n", dtColorRed, r.Error, dtColorReset)
				} else {
					fmt.Printf("      Expected: %s\n", r.ExpectedStr)
					fmt.Printf("      Got:      %s\n", r.ActualStr)
				}
			}
		}
	}

	fmt.Println()
}

// tallyDoctestResults counts passed, failed, and total assertions.
// Setup lines that passed are not counted in the total.
func tallyDoctestResults(results []doctestMethodResult) (passed, failed, total int) {
	for _, mr := range results {
		for _, r := range mr.Results {
			// Only count assertion lines (those with expected values) and
			// failed setup lines in the tally.
			if r.Assertion.Expected == "" && r.Passed {
				continue // successful setup -- not counted
			}
			total++
			if r.Passed {
				passed++
			} else {
				failed++
			}
		}
	}
	return
}
