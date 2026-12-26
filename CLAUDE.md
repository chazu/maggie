## PUDL Observation Collection

Record notable observations with `pudl facts observe` before your session ends.

```
pudl facts observe "<one-sentence description>" --kind <kind> --scope <repo:path> [--source <agent-name>]
```

`--scope` takes a `repo:path` value (e.g. `maggie:vm/heap_gc.go`). Kinds: fact, obstacle, pattern, antipattern, suggestion, bug, opportunity. You MUST post at least one observation before your work is considered complete.

---

## Language Reference

Maggie is a Smalltalk-family language VM written in Go. For full API docs:

- **Guide:** `lib/guide/Guide*.mag` (collections, concurrency, modules, etc.), checked by `mag doctest`
- **Lib source:** `lib/*.mag`; `mag api ClassName` lists a class's protocol
- **What counts as correct:** Smalltalk-80, except where `docs/CONVENTIONS.md` rules otherwise. `test/st80/*.st80` is the conformance suite; add an entry for any language or core library behaviour you change

### Key Non-Obvious Facts

- **1-based indexing** — Maggie uses 1-based indexing (Smalltalk-80 convention). `indexOf:` returns 0 for not-found. `copyFrom:to:` uses closed intervals `[from, to]`.
- **Values** — `Value` is `{hi uint64; ptr unsafe.Pointer}` (`vm/value.go`): immediates are NaN-boxed in `hi`, heap objects are Go pointers traced by Go's GC. There is no custom collector
- **`fork` NLR semantics** — `fork` treats non-local returns (^) as local within the forked process to prevent NLR crashes across goroutines (there is no `forkWithResult`; use `Process>>wait`)
- **Process-level restriction** — `forkSandboxed` shows only `sandboxGlobals` (`vm/restriction.go`), `forkRestricted:` hides given globals; touching a hidden global signals a catchable `RestrictedGlobal` error. Restrictions belong to code, not only to processes: a block keeps those it was made under (`Interpreter.rights`). `lib/Sandbox.mag` adds limits (`vm/budget.go`). A primitive that reaches outside the process must declare its effect, and refuse with `requireGlobal`/`refuseRestricted` if a sandbox can name its class; `cmd/mag/sandbox_test.go` checks
- **Permissions** — programs may use nothing outside themselves without `--allow-read=…` flags (or `write`, `net`, `run`, `env`; `-A` for all) or `[permissions]` in `maggie.toml`. A primitive asks first, with `mayRead` etc. (`vm/permissions.go`), which signals `PermissionDenied`; `TestPermissionsAreAsked` checks. `mag doctest -A lib/`
- **Handles and gates** — `File directory:` (`vm/directory.go`), `HttpClient>>only:` and `Block>>asGate` stand for one part of the world; `Sandbox>>give:as:` hands them over, `revoke` takes them back. `TestHandles` attacks them
- **Dependencies** — may name what a sandbox can and what `uses = […]` in `maggie.toml` allows: `Pipeline.checkNames` at load, `requireModule` (`vm/module.go`) in primitives. A primitive that gets at an object's insides calls `refuseReflection`. `TestDependencyAuthority`
- **Memory limits** — a primitive that can make much more than it is given calls `vm.reserve` first, or a `tally` as it goes (`vm/budget.go`); it must not recurse in Go over Maggie objects without a limit
- **Protocol** — `docs/protocol.txt` lists what stays from 1.0 on (`docs/COMPATIBILITY.md`); `KEEP=1 go test ./cmd/mag -run TestProtocolIsKept` adds what is new
- **`mag build`** — attaches the image to a copy of `mag` (`cmd/mag/attached.go`); only programs with Go packages go through `gowrap/build.go`
- **Audit log** — `--audit=FILE`; every `may*` function and refusal calls `record` (`vm/audit.go`)
- **Isolated sandboxes** — `Sandbox>>evaluateIsolated:` starts this binary again as a worker, which locks itself down with seccomp before it reads the code (`vm/isolated.go`, `vm/isolated_linux.go`); only data comes back
- **Tail-call optimization** — compiler auto-detects `^self selector: args` in tail position → `OpTailSend`
- **Control-flow inlining** — `ifTrue:`/`ifFalse:`/`ifTrue:ifFalse:`/`and:`/`or:`/`whileTrue:`/`whileFalse:` compile to jump bytecode when blocks are literal (param-less, temp-less), and so do `to:do:`/`to:by:do:` from an integer literal, with a fresh argument and temps per iteration; `keywordInlineParts` in `compiler/inline_control_flow.go` is the single predicate shared by codegen AND `findCellVariables` — keep them in lockstep. Non-boolean conditions raise a catchable `mustBeBoolean` Error.
- **Failure doctrine** (`docs/CONVENTIONS.md`) — expected failures return `Result`, programmer errors signal, nil never signals. File/HttpClient return Results; `Future>>await` signals on error; `Channel>>receiveIfClosed:`/`tryReceiveIfEmpty:` disambiguate nil.
- **Stack overflow** at 8192 frames → catchable `StackOverflow` exception
- **Numbers** — SmallInteger (48-bit) overflows to BigInteger; `/` is exact and answers a Fraction, `//` and `quo:` answer Integers; `1 = 1.0`
- **`new` sends `initialize`**, `printString` goes through `printOn:`, and `add:` answers its argument
- **Warnings at load** — `compiler.CheckSourceFile` reports undefined names and messages nothing implements
- **Type annotations** are optional, Strongtalk-model — checked by `mag typecheck`, never affect runtime
- **Effects** — `! <IO, Network, Process, State>` or `! <Pure>` after a signature; `types/effects_infer.go` follows calls to check them. Every library method must declare those it has: `TestLibraryDeclaresItsEffects`, `TestEffectsOfPrimitives`
- **`mag check [--json]`** — formatting, names, types, effects, examples and tests of a project in one go (`cmd/mag/check.go`). Run it on any Maggie project you change; `lib/` itself is checked by `go test ./format ./types`
- **Image format** is CBOR-based (tagged envelope with string/symbol/class/method/object/trait tables; the trait table lets post-load code `include:` lib traits)
- **`CompiledMethod.Source`** is the source text field (not `SourceText`)
- **Image rebuild after lib changes:** `go run ./cmd/bootstrap/ && cp maggie.image cmd/mag/`

### Module System Summary

- `namespace:` / `import:` declarations before class definitions
- `::` separator (e.g., `MyApp::Widgets::Button`)
- Directory-as-namespace: `src/myapp/models/User.mag` → `MyApp::Models`
- FQN resolution at compile time, no runtime cost
- Project manifest: `maggie.toml` (see `lib/guide/Guide11Projects.mag`)
- Two-pass loading: skeleton registration → superclass resolution → method compilation
- Dep namespace resolution: consumer override > producer manifest > PascalCase fallback

### Concurrency Quick Reference

All primitives are fully implemented. See `lib/guide/Guide09Concurrency.mag` for details.

| Primitive | Key files |
|-----------|-----------|
| Channel, Channel select | `vm/concurrency.go`, `vm/channel_select.go`, `lib/Channel.mag` |
| Process, Mailboxes, Links/Monitors | `vm/concurrency.go`, `vm/process_lifecycle.go`, `vm/mailbox.go`, `vm/monitor.go` |
| Mutex, WaitGroup, Semaphore | `vm/mutex.go`, `vm/waitgroup.go`, `vm/semaphore.go` |
| CancellationContext | `vm/cancellation.go` |
| Future | `vm/future.go` |
| Supervisor Trees | `lib/Supervisor.mag` |

---

## Profiling

```bash
mag --profile -m Main.start                     # 1000 Hz → profile.folded
mag --profile --profile-rate 500 -m Main.start   # Custom rate
mag --pprof -m Main.start                        # Go pprof → cpu.pprof
```

Maggie API: `Compiler startProfiling` / `stopProfiling` / `isProfiling`. Profiler in `vm/sampling_profiler.go`.

---

## Benchmarking

```bash
./scripts/bench-compare.sh                       # Compare against baseline
go test -bench=BenchmarkHotPath -run='^$' -count=10 -benchmem ./vm/ > benchmarks/baseline.txt  # New baseline
```

Requires `benchstat`.

<!-- gitnexus:start -->
# GitNexus — Code Intelligence

This project is indexed by GitNexus as **maggie** (11627 symbols, 48176 relationships, 588 execution flows).

> Index stale? Run `node .gitnexus/run.cjs analyze --index-only` from the project root — it auto-selects an available runner. No `.gitnexus/run.cjs` yet? Bootstrap with `npx`, `bunx`, or `pnpm dlx` — e.g. `bunx gitnexus@latest analyze` (npm 11 npx crash; #1939).

## Always Do

- **MUST run impact before editing.** Use `impact({target: "symbolName", direction: "upstream"})` or `node .gitnexus/run.cjs impact "symbolName" --direction upstream --repo .`; report callers, processes, and risk. Never substitute grep for graph analysis.
- **MUST analyze graph changes before committing.** Use `detect_changes({scope: "all"})` (MCP) or `node .gitnexus/run.cjs detect-changes --scope all --repo .` (CLI fallback). `partial: true` or `truncated: true` is not a clean check — a zero means unseen, not unaffected; re-run it. For regression review: `detect_changes({scope: "compare", base_ref: "main"})` or `node .gitnexus/run.cjs detect-changes --scope compare --base-ref "main" --repo .`.
- MUST warn on HIGH/CRITICAL `risk` pre-edit; never use `riskSharedAxes` to waive a HIGH/CRITICAL `risk` warning. Compare File/symbol: MCP File omits axes; Graph-RAG expands File.
- **MUST treat `risk: UNKNOWN` as unresolved, not as low.** An empty caller set is not evidence the symbol is unused — it can also mean the callers are not resolvable by the index (plain-object property access, dynamic dispatch, cross-language calls). `impact` pairs `UNKNOWN` with a `riskNote` saying so. Confirm with a text search before treating the symbol as safe to change or delete; do not proceed on the strength of a zero.
- **MUST use `query({search_query: "concept"})` for concepts/flows, `context({name: "symbolName"})` for a named symbol, or `impact` for blast radius, on read-only callers, dependencies, imports, or execution flow.** Graph first; text search only for empty/`UNKNOWN`/literals.
- For security review, `explain({target: "fileOrSymbol"})` lists taint findings (source→sink flows; needs `analyze --pdg`).

## Never Do

- NEVER edit a function, class, or method before MCP/CLI impact analysis.
- NEVER ignore HIGH or CRITICAL risk warnings from impact analysis, and never read `UNKNOWN` as an all-clear — it means the walk could not answer, which is the one verdict that requires confirming by other means.
- NEVER rename symbols with find-and-replace — use `rename` which understands the call graph.
- NEVER commit before MCP/CLI graph change analysis.

## Resources

| Resource | Use for |
| --- | --- |
| `gitnexus://repo/maggie/context` | Codebase overview, check index freshness |
| `gitnexus://repo/maggie/clusters` | All functional areas |
| `gitnexus://repo/maggie/processes` | All execution flows |
| `gitnexus://repo/maggie/process/{name}` | Step-by-step execution trace |

## CLI

| Task | Read this skill file |
| --- | --- |
| Understand architecture / "How does X work?" | `.claude/skills/gitnexus-exploring/SKILL.md` |
| Blast radius / "What breaks if I change X?" | `.claude/skills/gitnexus-impact-analysis/SKILL.md` |
| Trace bugs / "Why is X failing?" | `.claude/skills/gitnexus-debugging/SKILL.md` |
| Rename / extract / split / refactor | `.claude/skills/gitnexus-refactoring/SKILL.md` |
| Tools, resources, schema reference | `.claude/skills/gitnexus-guide/SKILL.md` |
| Index, status, clean, wiki CLI commands | `.claude/skills/gitnexus-cli/SKILL.md` |

<!-- gitnexus:end -->
