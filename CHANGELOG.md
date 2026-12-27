# Changelog

## 0.21.0 (2026-12-27) — No elliptic curves

`Ed25519` and `Identity` are gone. A quantum computer could forge their signatures, and
from 1.0 on they would have to stay. If the library gets signatures again, they will be
post-quantum ones. Until then a program that needs some can wrap a Go package. `Sha256`
and `Proquint` stay.

## 0.20.0 (2026-12-26) — Ready to promise

**Code in a sandbox could crash the program around it.** We attacked the sandbox
ourselves, and found that in all versions since 0.15.0
- `deepCopy` of a deeply nested object used up Go's stack, which nothing can catch;
- one message could make something much larger than the limit before anyone looked:
  `copyReplaceAll:with:`, `join:`, `split:`, `lines`, `asArray`, the messages of `Regex`,
  `Json`, `Toml` and `Compiler`. They now count what they need as they go;
- symbols, compiled code, patterns, global variables and what a JsonWriter holds did not count
  as memory at all.

Code in `evaluateIsolated:` could only end its own process that way.

**What is promised** is written down: [SECURITY](SECURITY.md) for the sandbox and
permissions, [COMPATIBILITY](docs/COMPATIBILITY.md) for what stays from 1.0 on. A
test keeps the classes and messages in `docs/protocol.txt`.

**[`examples/site`](examples/site)** is a program of some size: it makes a website out of
Markdown files, serves it, and makes it again when they change. Writing it led to
- `indexOf:startingAt:` and `indexOfSubstring:startingAt:`;
- faster comparison of Characters, and of Strings with patterns, which are not compiled
  again each time;
- examples in comments that hold a String of several lines;
- Results that are equal if what they hold is. Before, `(Success with: 3) = (Success with: 3)`
  was false;
- `HttpServer>>sseRoute:handler:` runs its block in a process of its own. A block that
  never ended used to send nothing, and an error in it printed Go's stack.

**`mag build` takes no time and nothing but `mag`.** It used to need Go and the source of
Maggie, and now only does for programs with Go packages. The programs it makes report
errors like `mag` does, and an Integer that `entry` answers is their exit code. They no longer
open a port for Go's profiler when `MAG_PPROF` is set.

`mag version` and `mag --version` print the version. Pushing a tag builds `mag` for
Linux and macOS.

## 0.19.0 (2026-12-26) — Handing over

**Give code one thing, and not everything of a kind.**
- `File directory:` answers a Directory: the files in one directory, with the
  messages of `File`. Links and `..` do not lead out of it. `readOnly` answers one
  that changes nothing.
- `HttpClient>>only:` answers a client that reaches some hosts.
- `Block>>asGate` answers a block that does what you can, whoever calls it.
- `Sandbox>>give:as:` gives such an object, or any other, to the code in a sandbox.
- `revoke` takes each of them back from all that have it.

**Dependencies may use what they compute with, and what you allow them.** The code of
a dependency that names `File`, `HttpClient`, `Compiler` or a class of your program does
not load, unless `maggie.toml` says so: `lib = { path = "../lib", uses = ["File"] }`.
The error says what to add. *You have to do this for the dependencies that you have.*

**Nothing takes the place of the library in silence.** Until now a dependency with a
class `Json` replaced the library's in your program, and one with a trait `Comparable`
did as well. Now names mean what your program defines, then what the library does, then
what dependencies do. A name that two dependencies define is an error, unless you say
which. A program that replaces a method of the library gets a warning.

**`--audit=FILE`** appends a line of JSON for each use of files, network, programs and
environment variables, and for each that was refused.

## 0.18.0 (2026-12-26) — One machine

**Distribution is gone.** It had yet to prove itself, and every version from 1.0 on
would have to keep it as it is. Commit `e6bca35` is the last that has it, should it
come back. Removed are the classes `Node`, `RemoteProcess` and `RemoteChannel`,
`forkOn:` and `spawnOn:`, `mag node` and `[[trust]]` in `maggie.toml`.

`RemoteError` is now `NoReply`. A Future signals it if the process that was asked
has ended or cannot take more messages.

**Two holes in the sandbox are closed.** Update if you run code that you do not
trust.
- A handler that did `resignalAs:` with a Notification made a refused primitive go on.
  So sandboxed code could change classes that the whole program uses, and read files.
  An error from a primitive cannot be replaced by something that resumes it any more:
  that signals `IllegalResumeAttempt`.
- A handler that replaced exceptions for ever crashed the program.

**An object given to restricted code is only what its messages do.** Such code cannot
send `instVarAt:`, `instVarAt:put:` and `become:` any more, nor read the variables in
a Context. And from an object it does not get to more than that through its class: the
primitives of a class that it may not name, such as `ExternalProcess class>>run:`,
refuse it.

Programs that may write to a directory may still not write to a `.maggie` in it, but
those that may read it may read that.

## 0.17.0 (2026-12-26) — Checks

**`mag check`** looks for everything at once: formatting, undefined names, types,
effects, examples in comments and tests. `--json` answers one object, in which each
problem has a kind, a file, a line and a message, for editors and agents.

**Effects are checked.** `! <Pure>`, `! <IO>` and so on were compared with a short
list of names before. Now `mag typecheck` works out what each method does, through
all that it calls, in subclasses and other files too, and reports what a method does
that it does not declare, with the way to it. The library declares its effects, and
tests hold it to that. Programs with effect declarations may get new reports. The
guide's chapter on classes has the rules.

**`mag fmt` leaves more alone.** It keeps your line breaks, parentheses and literals,
where it turned `16rFF` into `255`, joined lines and moved comments out of methods. It
also deleted docstrings and lost the effects in protocols.

Fixed:
- The docstring of every class but the first in a file was ignored, and so were the
  tests in it.
- Examples in a class in a namespace did not see the names that the class sees.
- In a script, a statement right after `instanceVars:` was read as more variables.
- The type checker reported messages that a subclass understands, and took the type
  of a variable from its first assignment, where a block could change it.

Added: `halt`. `Point class isKindOf: Metaclass` answers true.

## 0.16.0 (2026-12-26) — Permissions

**Programs can use nothing outside themselves unless you allow it.** That is files,
the network, other programs and environment variables, for `mag file.mag`, `-m`,
`run`, `test`, `doctest` and executables from `mag build`. Allow it with flags, such
as `--allow-read=data --allow-net=api.example.com`, or `-A` for everything, or with
`[permissions]` in `maggie.toml`. If there are flags, only they count. What is not
allowed signals the new `PermissionDenied`, which says which flag is missing. The
REPL is as before. The guide's chapter on projects has the details.

The `[scripts]` in `maggie.toml` need permission as well: `run = ["sh"]`. Before,
`mag test` in a project that you had just cloned ran whatever it said there.

**`Sandbox>>evaluateIsolated:`** evaluates source in a process of its own, for code
that means harm. Before it looks at the code, that process gives up all system
calls but those that computing takes, so it can open no file or connection even if
the code takes over the virtual machine. Only data can come back. This works on
Linux; elsewhere the answer is a Failure.

`mag run` and `mag test` can use nodes, `Compiler fileIn:` and wrapped Go packages,
which only worked with `mag -m`.

## 0.15.0 (2026-12-26) — Safety

**The sandbox has fewer holes.** All of these let code in `forkSandboxed` do more
than compute:
- A block that a sandbox made got the rights of whoever evaluated it: a finalizer
  that it set, or the sort block of a collection that it answered, could write
  files. Blocks now keep the restrictions they were made under.
- Such a block could also climb up the stack of its caller with `thisContext`, use
  `Process current` and its mailbox, and set globals.
- `Toml decodeFile:` read any file.
- Deeply nested source, or TOML, used up Go's stack, which ends the whole program.
  It is a `CompilationError` or a Failure now.
- Processes that a sandbox had forked went on after it was terminated, as did
  `ensure:` blocks that did not end.
- `addDependent:` could be used to change what others see, and control characters
  to do things to the terminal.

**Sandboxes have limits.** New class `Sandbox`, with limits on memory, processes,
output and time, and `evaluate:`, which answers a Result. `forkSandboxed` has the
first three as well: 256 MB, 100 processes and 1 MB of output. A sandbox that goes
over a limit is ended with all it has forked, and `wait` signals the new
`LimitExceeded`.

Changed: when the first process of a sandbox ends, so do the others in it. `*`
signals if the result would have more than 2^26 bits, as `raisedTo:` did.

## 0.14.0 (2026-12-25) — The protocol for 1.0

Every message of the library was looked at once more: is it needed, does its name
fit, and what does it do when it fails? What is left is declared and documented in
`lib/`, and `mag api` shows it all. Maggie now has the MIT license.

**Failures**
- Passing the wrong kind of argument to anything built in signals `TypeError`.
  Before, `File writeFileContents: path contents: 42` left an empty file and
  answered a Success, `Sha256 hash: nil` answered the hash of nothing, and others
  answered nil.
- `Json decode:`, `JsonReader>>next`, `Toml decode:`, `Toml decodeFile:`,
  `ExternalProcess run:args:`, `Proquint decode:`, `Compiler fileIn:`,
  `fileInAll:`, `fileOut:to:`, `fileOutNamespace:to:` and `saveImage:` answer a
  Result. `JsonParseError` and `TomlParseError` are gone.
- `Compiler evaluate:` and `compileAndInstall:` signal the new `CompilationError`
  if the source is not valid.
- `value` of a Failure signals an Error with the reason, and `error` of a Success
  signals too. Both answered nil.
- `System env:` and `Compiler getGlobal:` signal `KeyNotFound`; there are
  `env:ifAbsent:` and `getGlobal:ifAbsent:`. `HttpRequest>>header:` and
  `queryParam:` answer nil if there is none, not an empty String.
- `Error signal: 42` and `self error: 42` keep the 42; it got lost.

**Removed because something else does the same**

| Gone | Use |
| --- | --- |
| `reverse`, `startsWith:`, `subStrings:`, `Character>>codePoint` | `reversed`, `beginsWith:`, `substrings:`, `value` |
| `printStringBase:`, `ByteArray>>hex`, `Transcript nl` | `printString:`, `asHex`, `cr` |
| `Mutex>>withLock:`, `Semaphore>>withPermit:` | `critical:` |
| `Channel>>next`, `nextPut:` | `receive`, `send:` |
| `Process fork:`, `Process forkWithout:do:` | `[...] fork`, `[...] forkRestricted:` |
| `Process>>result` (nil for a process that failed) | `wait` |
| `Result success:`, `Result failure:`, `flatMap:`, `reason` | `Success with:`, `Failure with:`, `then:`, `error` |
| `allMethodNames`, `className`, `superclassName`, `instanceVariableNames` | `selectors`, `class name`, `superclass name`, `instVarNames` |
| `System epochSeconds`, `System pidString` | `DateTime now epochSeconds`, `System pid printString` |
| `Signal trapAll:toChannel:` | `trap:toChannel:` for each |
| `saveImageAtomic:` | `saveImage:`, which now replaces the file in one step |
| `Cli::Command new:`, `registerSubcommand:`, `stringFlag:` and its kind | `named:`, `addSubcommand:`, `flagValue:` |

**Removed altogether**: the `Debugger` class, whose breakpoints had no front end;
the `DocServer` class, which let anyone on the network evaluate code (`mag doc
--serve` does not); method categories; `becomeForward:`, which did not work;
`Compiler updateMethodInFile:...`, `compileMethod:` and `captureCallStack`;
`HttpServer>>asyncRoute...`; `Proquint random` and `encodeHex:`.

**Fixed**
- `docString` of the classes in the core of the library answered nil, and so did
  `methodSourceFor:` for every method of the library.
- `Proquint` used an alphabet of its own. Its words are now those of the standard,
  so `Identity>>proquint` answers another one than before.
- `Signal trap:toChannel:` sends `#SIGTERM`, not `#SIGTERMINATED`.
- `Compiler fileOut:to:` takes the name of a class, as documented.
- Trapping signals of the operating system is no longer possible in a sandbox.

## 0.13.0 (2026-12-25) — A small, solid Smalltalk

The project is cut back to the language, and the language now behaves like
Smalltalk-80 wherever `docs/CONVENTIONS.md` does not say otherwise. The suite
in `test/st80/` pins that down with about 700 ordinary expressions.

**Removed**: CUE, TupleSpace and ConstraintStore; the DuckDB, SQLite, Ganso
and gRPC bindings; the Yutani IDE; the unfinished self-hosted compiler; gossip
membership, HashRing and DistributedSupervisor; `mag sync` and the content
hashes that it went by. The `mag` binary shrinks from
97 MB to 32 MB and builds without cgo. All of it is in the history at b461c77.

**Exceptions**
- A handler runs on top of the code that signalled, so `resume:`, `retry`,
  `outer`, `pass` and `signalerContext` work; `ensure:` blocks run in order.
- An undefined name, a block given the wrong number of arguments, `^` out of
  a method that has returned and an abstract method each signal an error.
- `ZeroDivide, KeyNotFound` makes an `ExceptionSet` for `on:do:`.

**Numbers**
- `/` is exact: `10 / 4` is the Fraction `5/2`. Use `//` or `quo:` for whole
  numbers. `1 = 1.0`, and numbers of every kind mix and compare exactly.
- A Float always prints with a decimal point.
- `pow:`, `asin`, `acos`, `atan`, `atan2:`, `log10` and `asSmallInt` are now
  `raisedTo:` or `**`, `arcSin`, `arcCos`, `arcTan`, `arcTan2:`, `log` and
  `asInteger`.

**Collections and streams**
- `ArrayList` is now `OrderedCollection`, with `addFirst:` and
  `removeFirst` as cheap as at the other end. `Bag`, `SortedCollection`,
  `IdentityDictionary`, `Interval`, `Association`, `Point` and `ByteArray`
  (with `#[1 2 3]` literals) are new.
- Sets and Dictionaries keep insertion order, and use the `=` and `hash` that
  a key defines. `Dictionary>>at:` signals `KeyNotFound`.
- `add:` and `addAll:` answer what was added; use `yourself` to get the
  collection from a cascade.
- `max`, `min`, `detect:` and `removeFirst` signal when there is nothing to
  answer.
- `ReadStream`, `WriteStream` and `ReadWriteStream` are the ST-80 streams.
- Inside a literal array, `true`, `false` and `nil` are themselves, and symbols
  and nested arrays need no `#`: `#(1 foo nil (2 3))`.

**Objects**
- `new` sends `initialize`. A `new` that did so itself now does it twice.
- Printing goes through `printOn:`; a class that overrode `printString`
  should override `printOn:` instead.
- `instVarAt:` counts from 1 and signals when out of range.
- Cryptographic primitives and `fromHex` answer ByteArrays, not Strings.
  Strings are sequences of characters, not bytes.

- `DateTime` is a Magnitude: it understands `=`, `<` and what builds on them.

**Processes**
- `forkSandboxed` and `forkSandboxedWith:` evaluate a block in a process that
  sees only the core of the language. They replace `Sandbox`, which hid nothing
  by default. No restricted process can change classes, or use `Compiler` to
  read and write files, any more.
- `wait` signals the exception that ended the process, and returns only after
  its `ensure:` blocks have run. `wait:ifTimeout:` is new. A process that dies
  of an error nobody asks about prints it on the standard error output.
- `Supervisor` is rewritten and absorbs `DynamicSupervisor`: children added at
  run time are supervised, restarts are counted per period, too many of them
  are an error, and `stop` returns when every child has ended.
- `Channel send:` to a closed channel, `Semaphore release` without a permit, a
  misspelled name in `forkRestricted:` and arguments of the wrong type signal.
- Processes that race on a variable each see some value that was stored, where
  they could crash the VM before.
- `HttpClient` answers a Success with an `HttpResponse`, not only its body, so
  that a program can tell a 404 from a 200. `timeout:` and
  `request:url:body:headers:` are new; the latter replaces
  `post:body:contentType:headers:`.
- `repeat` runs for as long as it takes. It used to overflow the stack after
  8192 rounds.
- A process that is terminated while it waits for a message ends there.
  Now and then it went on with nil.
- `HttpServer listen` takes the port before `start` serves it, and port 0 lets
  the system choose one.

**Distribution** is new from the ground up. See chapter 15 of the guide.
- Two nodes share one connection, which either may open, and which carries
  everything in both directions. `Node connect:` and the new `Node listen:`
  answer a Result, and `mag node` runs a node without a program.
- Every node that may connect is listed by its id in `maggie.toml`, as a
  `[[trust]]` entry with what it `may` do. This replaces `[trust]` and `[sync]`.
- A block takes along the classes it uses, the variables around it and
  `self`. It runs in the sandbox, and its classes stay apart from those of the
  node and of other clients.
- Channels work across nodes in both directions, also to receive in a
  `select`. Sent to another node, a process arrives as a `RemoteProcess`.
- When a node is lost, whatever waits for it gets a `RemoteError`, monitors
  report `#noconnection`, and the processes it started end. Errors in a remote
  block come back as themselves.
- `RemoteProcess` has `send:with:` where it had `cast:with:`. `Future` has
  `await`, `await:ifTimeout:` and `isResolved`; the first two signal errors.
- `Node loopback` connects a program to itself, for tests.
- `Process` understands `asyncSend:with:` too.

**Speed**
- `to:do:` from an integer literal compiles inline, integer arithmetic stays
  in the interpreter loop, and starting a process costs about 7 µs instead of
  50. Loops, blocks and collections run 1.3 to 2.5 times faster.
- Long expressions of constants compile in linear time, not quadratic.
- `mag` lets the heap grow to three times what is live before it collects,
  not twice. Set `GOGC` to choose another percentage.

**Tools**
- A `.mag` file named on the command line can be a script: definitions first,
  if any, then statements. `System args` holds what follows `--`.
- Statements in a doctest may take several lines.
- `mag fmt` keeps methods in the order you wrote them and short ones on a line.
- The column in an error message is the right one, not the next.
- What repeats in a stack trace, as in a runaway recursion, is shown once.
- Loading a file warns, with its path and line, about a name that nothing
  defines and a message that no class implements.
- `mag typecheck` names the file in each warning.

## 2026-09-29 — Fresh-eyes audit: semantics and wire changes

Most fixes in this sweep restore documented behaviour; these change what
existing code or deployments observe:

**Breaking**
- **`\\` is floored modulo.** Like Smalltalk-80/Pharo, `\\` now takes the
  sign of the divisor and pairs with `//` (`-7 \\ 2` is `1`, was `-1`).
  The new `rem:` is the truncated remainder that pairs with `/`
  (`-7 rem: 2` is `-1`).
- **Wire protocol v2.** Signed envelopes carry a timestamp and are rejected
  outside ±30s of the receiver's clock (the window request authentication
  already uses); v1 envelopes are rejected, so upgrade nodes together.
  Evicted trust records keep their nonce marks for that window, closing a
  replay-after-key-flood hole.
- **Namespaces keep acronyms.** Directory/dependency names map to
  namespaces by upper-casing each word's first letter only: `UI` stays
  `UI` and `HTTPServer` stays `HTTPServer` (were `Ui`, `Httpserver`).
- **`classVars:` are per-class.** They previously compiled to one global
  shared by every class declaring the name; `Compiler getGlobal:` no longer
  sees them.
- **Class redefinition is checked.** Loading a class again with different
  instance variables, or a superclass that shifts its slots, is now an
  error instead of silently miscompiling.
- **Class chunks are re-hashed on receipt.** Sync and code-on-demand now
  recompute a class chunk's hash from its decoded structure and reject a
  mismatch (legacy bare-name class chunks are rejected). Multi-line class
  docstrings travel as a quoted `DOCQ` line; they previously failed to
  decode and the class was indexed under its whole content blob.
- **Class hashes cover instance-variable order** (class-hash format
  0x02). Objects cross the wire as positional slots matched to a class by
  hash, so classes differing only in ivar order used to swap field values
  silently. Class hashes change, so upgrade nodes together; chunk-cache
  entries in the old format are skipped on load.
- **Classes inherit Object's protocol.** `Object class` now falls through
  to `Class` and `Object` like Smalltalk-80, so `Array == Array`, `hash`,
  `isNil`, `error:` and message-not-understood work on classes; each used
  to answer nil silently.
- **`String>>fromHex` answers a Result** (`Success` wrapping the bytes, or
  `Failure`); `Ed25519 generateFromSeed:`/`sign:key:` signal on a key of
  the wrong length instead of answering a Failure in place of the value.
- **`String>>asInteger`/`asFloat` signal on malformed text** (were nil).
  For untrusted input use the new `parseInteger`/`parseFloat`, which
  answer `Success`/`Failure`.
- **`Context>>tempAt:` is 1-based** like every other subscript (was
  0-based), and a bad index signals `SubscriptOutOfBounds`/`TypeError`
  instead of answering nil.

**Now honoured**
- `[image] include-source = false` strips method source from images saved
  by `mag --save-image` and `mag build`; a `[[target]]` can switch it
  either way. (`[image] output` is still not read by any command.)
- The lock file pins the locked commit; a changed dependency URL re-clones.
- The node identity and chunk cache live in the project root's `.maggie`.

## 2026-07-17 — Distribution: request-response, code-on-demand, cluster membership

Three distribution features plus a second full adversarial-review sweep the day
after the 2026-07-16 review was remediated (six parallel review agents over VM
core, dist/wire/server, compiler/types/manifest, `lib/*.mag`, and tooling/docs).

**Request-response over the wire.** `RemoteProcess>>asyncSend:with:` Futures now
resolve with the remote handler's **reply value**, not just an ack. A message
carries a `__reply__` correlation token; the handler's `msg reply: <v>` (or a
method's return value) is serialized back and delivered to the waiting Future
(`vm/remote_request.go`). Previously reply values were dropped on the floor.

**Code-on-demand.** The deserializer auto-pulls missing classes: receiving an
object whose class the local VM doesn't have triggers a content-addressed class
fetch from the sender, so a peer can send you an instance of a type you've never
compiled (`vm/serial.go`).

**Cluster membership (Phase 1).** Gossip-based membership with pluggable
`Discovery` and `FailureDetector` interfaces (`vm/dist/membership.go`,
`discovery.go`, `failure_detector.go`, `gossip_wire.go`). The `__gossip__` RPC is
gated on `PermSync` — membership is separated from trust — and wired through
`cmd/mag`. `Cluster.mag` gains the Go-backed primitives in `vm/cluster.go` /
`vm/cluster_primitives.go`. Design in
`docs/plans/2026-07-17-cluster-membership-plan.md`.

**Second review sweep — P0 breakage fixed.** All reproduced by throwaway tests
against the real compiler/VM:
- **Peephole constant folding was jump-target-blind.** `foldConstants` collapsed
  `PushInt a; PushInt b; SendArith` even when a jump label pointed into the
  middle of the window, so `^(true ifTrue: [1] ifFalse: [2]) + 3` returned `1`.
  The fold and push/pop phases now compute jump targets like `eliminateDeadCode`.
- **`FinishProcess` double-finish aborted the whole VM.** No terminated-guard, so
  a second finish double-fired `waitGroup.Done()`/`close(proc.done)` →
  `sync: negative WaitGroup counter` panicking inside the deferred finish →
  unrecoverable exit. Process finish is now idempotent (CAS), with link-exit
  routing and the `markDone` leak fixed alongside.
- **`BigInteger>>isZero`/`asSmallInt` were phantom API** — wrappers called
  `primIsZero`/`primAsSmallInt` but Go registered them unprefixed, so the
  wrappers overwrote the primitives and then DNU'd (`20 factorial isZero`). Fixed
  to primitive stubs; a conventions test now gates phantom `prim*` sends in lib
  bodies.

**Second review sweep — other fixes.** `Mutex>>unlock` / `WaitGroup>>done` signal
a catchable error instead of fatally aborting; `Future>>await` is re-entrant and
wakes all waiters; mixed `select` terminates on all-closed and signals on
deserialize error; cascades on `super` emit super sends; peer bookkeeping keys on
the peer's id (not our own); per-stream nonce replay windows; exported-channel IDs
are unguessable capabilities rather than sequential; the trust store bounds its
transient peer records; the `mag` CLI signs envelopes with the persistent node
identity; HTTP route/SSE/async handlers persist their global writes; instance
variables are threaded into the runtime/IDE compile path; LSP formatting actually
formats (shared `format` package); `mag typecheck` inference is sound over
arguments and cascades and exits non-zero on failure. Details in
`docs/reviews/2026-07-17-adversarial-system-review.md`.

## 2026-07-16 — Structural adversarial-review fixes (post-migration)

Remediation of the 2026-07-16 review (four parallel deep reviews — VM core,
compiler/types/pipeline, server/dist, language design — over the freshly-merged
pointer-value migration). The review found the debt concentrated in three rings
around a clean migration core; all five structural fixes landed. Full findings in
`docs/reviews/2026-07-16-adversarial-system-review.md`.

**Registry ring deleted.** The half-deleted registry layer that survived the
migration as load-bearing-looking shells is gone: the Futures registry (a pure
leak, capped at 2^24 forever, swept by nobody), the 378-line dead
`typed_registry.go`, and the registry ring itself — finishing the `Process`
pointer migration. Future/Process/Channel Values are pointer-carrying; the maps
served no liveness role.

**Knowledge de-duplicated (every confirmed miscompile was drift between copies).**
- **AST traversal** centralized in `ast.Walk` (was five separate walkers), with
  hash guards and `TagBigIntLiteral`.
- **Envelopes** unified: a `vm/wire` leaf package, fully-signed envelopes, and an
  auth interceptor — the signature now covers routing and freshness, not just
  payload bytes. Value-format skew fails loudly (unknown-tag rejection,
  hash-first lookup, shape check).
- **Eval paths** unified: `CompileDoIt` does AST-level eval compilation and
  surfaces semantic warnings; server workspace eval uses the AST doIt compiler,
  not the textual dot-splitter.

**Concurrency correctness under the parallel server.** The two workhorse shared
collections that Stage 5's concurrent `DoConcurrent` exposed — `DictionaryObject`
and `ArrayListObject` — got synchronization (bare map writes were an uncatchable
`fatal error: concurrent map writes`). Dictionary collision handling rewritten to
bucketed storage with an equality probe. `localIdentity` lazy init synchronized.
The dispatch queue was deleted in favor of interpreter ownership for unregistered
goroutines.

**Control-flow inlining.** `ifTrue:`/`ifFalse:`/`and:`/`or:`/`whileTrue:` etc.
with literal blocks now compile to jump bytecode instead of block sends
(`compiler/inline_control_flow.go`); the `keywordInlineParts` predicate is shared
by codegen and `findCellVariables` so they stay in lockstep.

**Failure-doctrine migration.** `HttpClient`, `Future`, `File`, and `Channel`
migrated to the `docs/CONVENTIONS.md` doctrine — expected failures return
`Result`, `Future>>await` signals, `Channel` disambiguates nil via
`receiveIfClosed:`/`tryReceiveIfEmpty:`. Distributed failures signal instead of
vanishing into nil. Also landed the conventions doctrine itself: surface-parity +
doctest CI, `RestrictedGlobal`, and phantom-API removal.

**Distributed robustness.** Node-death cleanup (remote refs/channels torn down),
context-aware channel RPCs with race-free channel close, and serializer backref
alignment with bounded recursion.

## 2026-07-04 — Pointer-carrying Value: delete the custom GC; concurrent server

The #1 architectural decision from the 2026-07-04 codebase review, backed by a
measured spike (heap access ~23× faster, alloc ~12× faster and Go-GC-reclaimed).
`Value` changed from a NaN-boxed `uint64` to a `{hi uint64; ptr unsafe.Pointer}`
struct: immediates keep the existing NaN-box in `hi` with `ptr == nil`; the ~35
heap kinds (String, Dictionary, ArrayList, Object, Cell, BigInt, Channel,
Process, Mutex, …, and contrib http/grpc/cue/json) put the Go object behind
`ptr`, now traced by Go's GC, with `hi` holding a small `kind` tag. Access is a
pointer deref, not a registry map lookup. Migrated in staged commits, each ending
compiling/green. Plan: `docs/plans/2026-07-04-pointer-value-migration.md`.

**~1.8k lines of custom memory management deleted.** Because a live `Value` now
keeps its heap object reachable through `ptr`, the Go runtime traces the whole
graph, so the custom collector and the ID registries are unnecessary and gone:
`heap_gc.go`, `registry_gc.go`, `gc_safepoint.go` (the STW collector + safepoint
polling), `typed_registry.go` (`AutoIDRegistry`), the ID-keyed object/concurrency
maps, `keepAlive`, weak-ref liveness plumbing, block slot+generation recycling,
and the 2^24 ID-exhaustion machinery. `WeakReference` became Go-native
(`weak.Pointer`).

**Server requests now run concurrently.** With the single-goroutine VMWorker
funnel no longer needed for GC safety, requests run on per-request isolated
interpreters (`vm.RunIsolated`) behind an RWMutex gate — `VMWorker.Do` takes it
exclusively, `DoConcurrent` shares it. A spike had shown the old server was fully
serialized (`docs/plans/2026-07-04-stage5-server-parallelism.md`).

**Housekeeping in the same sweep.** Removed the AOT compiler and shelved the
self-hosted compiler (deleting the dead module-chunk path); added `mag api`, a
compact machine-readable API index for agents, and hid internal `prim*` selectors
from it; freed heap back to the OS after each GC sweep; added CI library doctests
and fuzzers for the `vm/` decoders (envelope, chunk, value, spawn-block); and
closed a fork-restriction escape, a permissive `--serve`, and an unenforced
`PermMessage`.

## 2026-06-30 — Adversarial review hardening sweep

A multi-round adversarial review (parallel subagent reviewers across
performance, robustness, compiler correctness, GC/memory, and stdlib, iterated
to convergence) found and fixed ~25 issues. All changes ship with regression
tests; the Go suite, `-race`, and `mag doctest` (1166 cases) stay green.

**Garbage collection — two default-on use-after-frees fixed.** The tracing GC
(on by default) did not mark several live roots, so a value reachable only
through them was swept and its id recycled, silently corrupting data:
- **Futures** now mark their cached `result`/`exceptionValue` (`markRoots` §12).
- **Channels** now mirror buffered and in-flight send values in a `pending`
  slice marked by `markRoots` (§13); every send records and every receive
  (including `reflect.Select` send/recv and the select fast path) pops, keeping
  the mirror a superset of the buffer. Blocking sends now `enterBlocked` so the
  collector can reach a safepoint (a parked send previously stalled every GC
  cycle until a receiver drained).

**Exception machinery.**
- `ensure:` now runs its finally block on **all** exits. The lib `Block>>ensure:`
  was a pure-Maggie `result := self value. finallyBlock value` that skipped the
  finally on any non-local return or exception; it now delegates to the correct
  `primEnsure:` primitive.
- `retry`/`resume:`/`pass` no longer leak the handler block's frame. A handler
  escaping via one of these left `fp` offset, so a successful `retry` returned
  into the leaked frame and **every statement after `on:do:` was silently
  skipped**. `evaluateHandlerBlock` now pops leaked frames in its recover.
- `e resume: <v>` returned `0` instead of `<v>` (its outcome reused
  `handlerDone` and was overwritten by the normal-completion path); fixed with a
  distinct `handlerResume` action.

**Number tower — made consistent across SmallInteger / Float / BigInteger.**
Every comparison and arithmetic operator now coerces or answers correctly for
all type pairs (verified by an exhaustive sweep):
- Integer & BigInteger `/` and `\\` by zero now raise a catchable `ZeroDivide`
  (was a silent `nil`).
- `=` via the `OpSendEQ` fast path dispatched identity only, so BigInteger
  value-equality and every user-defined `=` override were bypassed
  (`(100 factorial) = (100 factorial)` was `false`); it now dispatches for
  BigInteger and object receivers.
- BigInteger `< > <= >=` with a Float argument returned `nil`; they now promote
  via `big.Float`. Float `+ - * / < >` now accept a BigInteger argument
  (promote to Float). SmallInteger `< > <= >=` with a Float argument raised an
  error (`7 < 2.5`); they now coerce, matching SmallInteger arithmetic.
- Float `<=` and `>=` were unimplemented (returned `nil`, breaking `ifTrue:`
  and `between:and:`); added as primitives.
- BigInteger `abs`/`negated` called nonexistent `primAbs`/`primNegated` (a
  `doesNotUnderstand`); fixed to use the registered primitives.
- Integer literals beyond the SmallInteger range now compile to exact
  BigIntegers (were lossy Floats, or `0` past int64).
- `Dictionary`/`Set` BigInteger keys hashed by their NaN-boxed handle, so
  lookups always missed; they now hash by value.

**Safety / reliability.**
- `Process` self-link / self-unlink deadlocked the VM (same non-reentrant mutex
  locked twice); now a no-op.
- Unbounded user-controlled allocations (`Array`/`ArrayList`/`Channel new:`,
  `bitShift:`) fatally OOM-killed the process; they now raise a catchable error
  past a sane cap.
- `ExecuteSafe` left `fp`/`sp` elevated after an unhandled exception, so the
  REPL / doctest runner / LSP accumulated stale frames and eventually threw a
  spurious `StackOverflow`; it now restores them.
- Unhandled top-level exceptions printed the raw Go struct (`{9222… 0x…}`);
  they now render `ClassName: messageText` plus a stack trace and exit non-zero.
- `String>>do:` ran the block via a plain send, so a non-local return out of it
  crashed the VM uncatchably; it now uses `evaluateBlock` (matching the other
  collections).

**Compiler diagnostics.** `CompileExpr` now errors on trailing tokens
(`3 4`), an unterminated `"`-comment now produces an error instead of silently
swallowing the rest of the input, and duplicate method/block parameter or temp
names are now rejected.

**Standard library additions & fixes.** `join:`/`joinWith:` now coerce each
element via a new `displayString` (were dropping non-strings; `Object`/`String`/
`Character`/`Symbol` implement it). `Dictionary` gained `select:`/`collect:`/
`valuesDo:` and a fixed `reject:` (the inherited one called a missing
`select:`). `Enumerable` gained `do:separatedBy:`, `asArray`,
`asOrderedCollection`, `asSet`, `sum`, `max`, `min`. `Array` gained `reversed`
and `with:collect:`. `ArrayList` gained `remove:`/`remove:ifAbsent:`/
`removeFirst`/`sorted`/`sorted:`. `String` gained `collect:`/`select:`/
`reversed`.

**Performance (low-risk).** `size` fast path uses a pointer compare instead of
two class-name string compares; the per-instruction debugger probe is hoisted
to a per-frame local (free when no debugger is attached).

**Tooling.** The doctest runner now hoists temp declarations from setup lines
into its single prelude, so doctests whose setup declares its own temporaries
(`| ds <T> |`) compile instead of failing.

Deferred for dedicated, separately-reviewed work (documented with plans):
sweeping the `keepAlive` object/ArrayList registries (a bounded leak — but a
naive sweep risks a worse use-after-free via `becomeForward:` stubs and
Go-held objects); class-side dispatch falling back to `Object` instance
protocol (so `self error:` is not a no-op in a class method); a boolean
`sort:`/`sorted:` sort-block; an operand-stack depth cap; and true
resume-at-signal `resume:` semantics.

## 2026-06-25 — Parser surfaces previously-silent syntax errors

`mag build` / compile no longer silently drops malformed source. The parser had
three skip branches (top-level, class body, trait body) that advanced past
unexpected tokens *without recording an error*, so a mistyped `method:` keyword
or stray tokens vanished from the compiled image with no build error —
surfacing later as a confusing `doesNotUnderstand` at runtime. (Diagnosed in
`procyon-park`, where it repeatedly cost real debugging time.) Unexpected
tokens now produce `line N: unexpected <TYPE> "<lit>" in <context>` and fail
the build; resync to the next definition keeps one stray construct to a single
error rather than flooding.

This also fixed a latent gap: the parser had no `classVars:` case, so class
variable declarations were silently dropped at parse time. They are now parsed
into `ClassDef.ClassVariables`. (Not yet wired into `vm.Class` on the
fresh-compile path — only image rehydrate sets `ClassVars` — so class variables
still do not function from fresh source; deferred to avoid changing class
content hashes.)

Stdlib `--` section-separator lines (not valid Maggie — comments are `#`) in
`lib/Cli/Output.mag` and `lib/Process.mag`, previously silently dropped, were
corrected to `#` comments.

## 2026-06-18 — String & dictionary GC on by default

The string/dictionary collector (added below) is now **enabled by default** —
leaving the registries unbounded OOM-kills any long-running process, so the
safe behavior should not require opt-in. Disable with `MAGGIE_GC=0` (also
`off` / `false` / `no`) for the unsupported concurrent-`vm.Send`-shared-main-
interpreter pattern. Cost is ~2 % on a pure tight integer loop and unmeasurable
on dispatch-heavy code; disabled, the hot path is unchanged.

## 2026-06-18 — String & dictionary garbage collection

Maggie `Value`s are NaN-boxed `uint64`s, so the Go runtime GC cannot see the
heap objects they reference. Strings and dictionaries were registered in
`AutoIDRegistry`s that were never swept, so a program that creates many
distinct strings — e.g. a long-running server re-rendering HTML on every tick —
grew without bound until the OS OOM-killed it. (Diagnosed in `procyon-park`'s
`pp serve`: RSS climbed ~1 GB/min, 90 % of the live heap was strings from
`String>>,` concatenation.)

Added a precise, stop-the-world mark-sweep collector for the string and
dictionary registries:

- **Tracing.** Marks from the complete live-root set — every interpreter's
  operand stack / frames / exception handlers, globals, class variables,
  compiled-method & block literal pools, processes (result + mailbox), blocks,
  cells, contexts, results, exceptions — descends through objects, dictionaries,
  array-lists and cells, and sweeps the strings and dictionaries that are not
  reachable.
- **Stop-the-world via cooperative safepoints.** Interpreters poll a safepoint
  at loop back-edges and frame entry; blocking primitives (`Process sleep:`,
  mailbox/channel receive, HTTP serve) bracket their blocking call with an
  enter/exit-blocked pair that publishes the Values they hold. The collector
  arms a request, waits (bounded by a 250 ms timeout — it **aborts** rather than
  hang if a goroutine is stuck in an un-instrumented blocking primitive),
  traces+sweeps the frozen heap, then releases.
- **Opt-in, zero default cost.** Disabled unless `EnableStringGC()` is called or
  `MAGGIE_GC=1` is set. When disabled the safepoint is a single local-bool
  branch; the interpreter hot path is unchanged (benchmarked: tight integer
  loop identical to baseline). When enabled it is driven by `RegistryGC` growth
  pressure on the string registry.
- **Precondition.** One interpreter per mutator goroutine (Maggie's
  forked-process / serialized-dispatcher model). Driving Maggie execution with
  concurrent `vm.Send` from multiple goroutines that share the main interpreter
  is not supported under the collector.

Validated with per-root regression tests, barrier tests (stop-the-world,
timeout-abort, blocked-mutator, concurrent-churn-no-corruption), the full vm
suite GC-on and GC-off both under `-race`, and a live `pp serve` run where RSS
went from unbounded growth to a flat steady state with correct output.

## 2026-05-05 — petermattis/goid arm64 fast path

Upgraded `github.com/petermattis/goid` from the 2018 pin
(`b0b1615b78e5`) to `v0.0.0-20260330135022-df67b199bc81`. The old version
lacked an `arm64` build tag, so on Apple Silicon every
`currentInterpreter()` call fell into `getSlow()` →
`runtime.Stack(buf, false)` — roughly 10 µs per call plus a
runtime-internal lock that effectively serialised goroutine dispatch.

In long-running fork-heavy hosts (notably `procyon-park` `pp serve`)
this dominated idle CPU: the dispatcher, SSE drainer, notification hub,
and per-request HTTP handlers each register an interpreter, so the
`interpreterCount == 0` fast path is never hit and `goid.Get()` runs
on the hot path of every `Mutex critical:`, `[block] fork`,
`ExecuteBlockDetached`, exception handler, and channel op. A 4-minute
profile showed call stacks dominated by `vm.currentInterpreter →
goid.getSlow → runtime.Stack → runtime.traceback`.

The upgraded package selects an arm64 ASM trampoline (`getg().goid` via
one instruction). On the survey host pp serve idle CPU dropped from
~200% to ~0% and macOS top-mem from 32 G of committed pages to 1.5 G
once paired with downstream procyon-park fixes.

This effectively re-lands the work reverted in `0d9b60e` ("Revert
perf(vm): use petermattis/goid"), with the dependency upgrade that
makes it actually fast on arm64.

## 2026-05-04 — Block Registry: Slot Recycling + Generation Tags

Bounded the block registry's growth so long-running fork-heavy workloads
(notably `procyon-park`) no longer exhaust the block ID space and panic.

- **Fork goroutines release their slot on exit** — every `[block] fork`,
  `forkWith:`, `forkWithContext:`, `Process fork:`, `forkRestricted:`,
  `forkWithout:do:`, and `Sandbox run:` now calls `ReleaseBlock` in the
  goroutine's `defer`. Previously each fork permanently consumed a slot.
- **Generation-tagged slot recycling** — block `Value`s now encode a
  16-bit generation alongside the 32-bit slot id (bits 32-47 of the
  `tagBlock` payload). `ReleaseBlock` bumps the slot's generation and
  pushes it onto a free list; `RegisterBlock` reuses free slots before
  growing. Stale `Value`s pointing at the old `(slot, gen)` resolve to
  nil instead of silently aliasing onto whatever block now occupies
  that slot — same failure mode as if the block had been GC'd.
- **API change:** `RegisterBlock(*BlockValue)` now returns `Value` (not
  `int`); `GetBlock`, `HasBlock`, and `ReleaseBlock` take `Value` (not
  `int`). All in-tree callers updated.
- **Slot ceiling raised** — block slot id space is now 2^32 - 1 (was
  2^24 - 1). With recycling the practical bound is peak-live blocks,
  not cumulative allocations.
- **Known residual:** frame-bound blocks (every `[...]` literal that
  isn't forked) still leak — `popFrame` does not call
  `ReleaseBlocksForFrame`, and the registry GC explicitly skips the
  block sweep. Eliminating that requires either changing `popFrame` to
  release (and accepting that callbacks stored in long-lived
  containers may break) or full reachability tracing. Not addressed
  here. The generation tag added in this change makes the eventual
  fix safer (over-eager release fails to nil rather than aliasing).

## 2026-04-01 — ArrayList: Go-Backed Growable Collection

Added `ArrayList`, a first-class VM type backed by a Go `[]Value` slice,
with amortized O(1) `add:`, O(1) indexed access, and efficient `select:`,
`reject:`, `collect:` — eliminating the O(n²) copying penalty of building
Arrays incrementally with `copyWith:` or concatenation.

- **New primitive type** — NaN-boxed marker `56 << 24`, registered in
  `ConcurrencyRegistry`. Go struct in `vm/arraylist.go`, 30+ primitive
  methods in `vm/arraylist_primitives.go`, Maggie wrapper in
  `lib/ArrayList.mag` with 40 passing doctests.
- **Full collection protocol** — `new`, `new:`, `withAll:`, `add:`,
  `addAll:`, `at:`, `at:put:`, `size`, `capacity`, `removeLast`,
  `removeAt:`, `clear`, `first`, `last`, `isEmpty`, `notEmpty`,
  `includes:`, `indexOf:`, `asArray`, `do:`, `collect:`, `select:`,
  `reject:`, `inject:into:`, `detect:`, `detect:ifNone:`, `copy`,
  `sort:`, `printString`.
- **Eliminated O(n²) patterns across 11 files:**
  - `Array>>select:` / `Array>>reject:` — now O(n)
  - `Set>>collect:` / `Set>>printString` — now O(n)
  - `BytecodeGenerator` — all 6 accumulators (bytecode, literals,
    selectors, temps, captures, blockMethods) + 14 emit methods
  - `Lexer>>allTokens` — token accumulation
  - `Parser` — all 7 collection sites (cascades, keyword args, params,
    temps, arrays, statements, class bodies)
  - `Compiler` — method/class/trait accumulation
  - `Supervisor` / `DynamicSupervisor` — restartTimes, runningChildren
  - `Cluster` — failedSeeds, members, deadAddrs
  - `HashRing` — nodes, positions, nodesFor:count:
  - `SqliteRows>>toArray` — row accumulation
- **Documentation** — Guide chapter 5 (Collections) updated with 3 new
  sections. USER_GUIDE.md API reference section added. CLAUDE.md section
  added. HTML API docs regenerated.

Test count: 1102 → 1113 (+11 new guide doctests).

## 2026-03-31 — Fix Concurrent Map Writes Race Condition (#2)

Fixed `fatal error: concurrent map writes` crash when HTTP handlers run
Maggie code in parallel goroutines.

- **Bare keepAlive map writes** — 8 call sites across `array_primitives.go`,
  `object_primitives.go`, `set_primitives.go`, `message.go`, and
  `interpreter.go` were writing to `vm.keepAlive` without holding the
  existing `keepAliveMu` mutex. Replaced with `vm.KeepAlive()`.
- **VM dispatch queue** (`vm/dispatch.go`) — HTTP handlers now serialize
  Maggie execution through a dedicated VM goroutine via `vm.Dispatch()`.
  The calling HTTP goroutine blocks until the result is available. This
  prevents concurrent access to VTable, Globals, and other non-thread-safe
  VM internals. The dispatcher starts automatically when an HTTP server
  starts; single-threaded code falls back to inline execution.

## 2026-03-31 — Primitive Method Docstrings

Added `<primitive>` stubs with docstrings for ~136 Go-registered primitive
methods across 14 core library files, making them visible via `mag help`.
Bootstrap now generates `cmd/mag/prim_docstrings_gen.go` to apply `.mag`
docstrings onto Go primitives at startup (primitive methods are not
persisted in the image format).

Also fixed `mag help` to find primitive and class-side methods (was only
searching CompiledMethods), and to filter `prim*` internals from listings.

## 2026-03-30 — Fix 34 Silently Skipped Doctests

Tests in `<primitive>` method docstrings were never executed — the
Go-registered primitive overwrites the compiled method's docstring at
load time, so the doctest runner never sees them. Moved all affected
tests to class-level docstrings where they are discovered and run.

- **DateTime.mag** — 19 tests. Fixed 4 arithmetic tests that used `.`
  (statement separator) instead of parentheses for message chaining.
- **Float.mag** — 12 trig/log/exp tests.
- **Regex.mag** — 19 tests covering compile, match, find, replace, split.

Test count: 1019 → 1062 (+43 previously silent tests now running).

## 2026-03-30 — Dictionary Literal Syntax

Added `#{key -> value}` dictionary literal syntax, following GNU Smalltalk
precedent. Keys and values are arbitrary expressions; pairs are separated
by periods.

```smalltalk
d := #{#name -> 'Alice'. #age -> 30. #active -> true}.
d at: #name   "=> 'Alice'"
d size         "=> 3"
```

Full-stack implementation across 17 files: lexer (`#{` token), parser
(primary-only keys so `->` isn't consumed as binary message), AST
(`DictionaryLiteral`), codegen (`OpCreateDict` opcode 0x92), VM
interpreter, AOT compiler, semantic analysis, content hash system
(`TagDictLiteral` 0x1E), and `mag fmt` formatter support.

## 2026-03-30 — Type Annotations for Standard Library

Added type annotations, effect declarations, and typed examples across all 58
`lib/*.mag` files. Annotations are gradual (zero runtime cost, checked by
`mag typecheck`) and follow the Strongtalk model.

### New file
- `lib/protocols.mag` — structural protocol definitions for `Sizeable`,
  `Indexable`, and `Comparable`

### Annotations added to all library files
- **Return types** (`^<Integer>`, `^<String>`, `^<Boolean>`, `^<Self>`,
  `^<Array>`, `^<Result>`, `^<Process>`, `^<Future>`, etc.)
- **Parameter types** (`<Integer>`, `<String>`, `<Symbol>`, `<Array>`,
  `<Node>`, `<CueValue>`, etc.)
- **Typed instance variables** (`instanceVars: name <String> age <Integer>`)
- **Typed temporaries** in method bodies (`| result <Array> |`)
- **Effect annotations** (`! <IO>`, `! <Network>`, `! <Process>`,
  `! <IO, Network>`, `! <Process, Network>`)
- **Typed examples** — `example` blocks use typed temporaries to showcase
  idiomatic usage (e.g., `| db <SqliteDatabase> |`)

### Files annotated by category
- **Core types (15):** Object, Array, String, SmallInteger, Float, BigInteger,
  Boolean, True, False, Character, Symbol, UndefinedObject, Block, Printable,
  protocols
- **Collections & utilities (11):** Dictionary, Set, Json/JsonReader/JsonWriter,
  DateTime, Regex, Result, Success, Failure, Random, Message, Toml
- **Concurrency (10):** Process, Channel, Mutex, Semaphore, WaitGroup, Future,
  MailboxMessage, RemoteProcess, Node
- **I/O & networking (14):** File, HttpClient, HttpServer, HttpRequest,
  HttpResponse, SqliteDatabase, SqliteRows, SqliteStatement, ExternalProcess,
  SocketConnection, UnixSocketClient, UnixSocketServer, DuckDatabase,
  DuckAppender
- **Distribution & specialty (9):** Supervisor/ChildSpec, DynamicSupervisor,
  Cluster, HashRing, TupleSpace, CueValue, CueContext, ConstraintStore,
  DocServer

All 1015 doctests pass. All Go tests pass.

## 2026-03-30 — Distributed Computing Phase A: Remote Messaging

Complete implementation of distributed messaging between Maggie VMs.
Two VMs can exchange serialized values over HTTP/2 with Ed25519-signed
message envelopes, process mailboxes, and registered process names.

### Value Serialization (`vm/serial.go`)
- CBOR-based serialization for all Maggie value types (SmallInt, BigInteger,
  Float, Boolean, Nil, String, Symbol, Character, Array, Dictionary, Object,
  CueValue)
- Circular object reference handling via backreference tags
- Private CBOR tag range 27001-27012 for Maggie-specific types
- GC safety: deserialized objects registered with `vm.KeepAlive()`
- 21 round-trip tests including nested objects and cycles

### Node Identity (`vm/dist/identity.go`)
- Ed25519 keypair generation and persistence (`.maggie/node.key`)
- 32-byte public key as node ID, displayable as proquint
- Sign/verify for message authentication
- 10 tests including key persistence and corruption detection

### Message Envelope + DeliverMessage RPC
- `MessageEnvelope` with sender, target (ID or name), reply-to, selector,
  payload, class hints, nonce, Ed25519 signature
- Signature covers `payload || nonce || targetProcess` (prevents replay,
  redirection, and tampering)
- `DeliverMessage` gRPC handler: decode, verify, check reputation, deliver
- Bad signatures count toward peer ban threshold
- 8 envelope tests + 3 E2E integration tests

### Process Mailboxes (`vm/mailbox.go`)
- Bounded ring buffer (default 1024) with `sync.Cond` for blocking receive
- `TrySend`, `Receive`, `ReceiveTimeout`, `TryReceive`
- Snapshot + version for selective receive (`receiveMatching:`)
- Every `ProcessObject` gets a mailbox, closed on process death
- `MailboxMessage` class with sender/selector/payload accessors
- `Process current` now returns the actual current process
- Registered process names with lazy dead-process cleanup
- 16 mailbox unit tests + 8 integration tests

### Remote Messaging API
- **Node**: `Node connect: 'host:port'`, `ping`, `processNamed:`
  (NaN-boxed with marker 43)
- **RemoteProcess**: `cast:with:` (fire-and-forget), `asyncSend:with:`
  (returns Future) — regular 2-slot Object
- **Future**: write-once container backed by `chan Value` capacity 1,
  `await`, `await:`, `isResolved`, `error` (NaN-boxed with marker 44)
- NodeRefFactory injected from `cmd/mag` for gRPC client wiring
- `--serve` + `-m` now starts HTTP server before entry point
- 14 unit tests + 3 E2E integration tests (including distributed demo)

### Dual-Hash Distribution Updates
- `ContentStore` indexes by both semantic and typed hash
- `ClassToChunk` propagates `TypedHash` and `TypedMethodHashes`
- `VerifyChunkMethod` verifies typed hash when present
- `CompileResult` replaces bare `[32]byte` in compile function signatures
- 6 new tests for dual-hash indexing and verification

### Documentation
- CLAUDE.md: process mailboxes, registered names, remote messaging sections
- README.md: distributed messaging section with code examples
- Guide09Concurrency: mailbox and name registration sections with examples
- Guide15Distribution: dual-hash, node identity, message delivery, remote
  messaging API, updated security model
- New lib files: Process.mag (8 new methods), MailboxMessage.mag, Node.mag,
  RemoteProcess.mag, Future.mag
- Example app: `examples/distributed-counter/` (server + client, verified working)

### Test Summary
- 72 new tests across 8 test files
- 3 end-to-end integration tests with real HTTP transport
- Distributed counter demo validated: client sends 5 messages, server
  accumulates totals correctly

## 2026-03-26 — VM Performance: Remaining Allocation Hot Paths

Full audit of the 2026-03-03 VM improvement plan. Every P1 correctness
and P2 performance item is now resolved. Remaining: P3 (architecture
refactors needing design input) and P4 TODOs 14/15 (metaclass hierarchy,
exception resume/retry).

### P1 Correctness — All Done (pre-existing)

- **TODO 1 (sendBinaryFallback NLR):** Uses the `unwinding` flag, same as
  `send()` and `Execute()`. No defer/recover in the NLR path.

- **TODO 2 (channel TOCTOU):** `safeSend()` holds the mutex for the
  close-check + non-blocking send, falls back to `safeSendBlocking()` with
  `defer/recover` for the blocking case. Race-free.

- **TODO 3 (integer overflow):** `TryFromSmallInt` + BigInt promotion is wired
  into `primitivePlus`, `primitiveMinus`, `primitiveTimes`. Full BigInt
  implementation in `vm/bigint.go` with `bigint_primitives.go`.

- **TODO 4 (Globals sync):** `globalsMu sync.RWMutex` on the VM struct,
  used in all interpreter read/write paths and image writer.

### P2 Performance — Already Done (pre-existing)

- **TODO 5 (defer/recover elimination):** `send()`, `sendBinaryFallback()`,
  `Execute()` all use the `unwinding` flag mechanism.

- **TODO 6 (popN → peekN in send):** `send()` already uses `peekN`/`dropN`
  with a stack-local `argBuf[16]` for primitives.

- **TODO 7 (VTable flattening):** `flat`/`dirty` lazy rebuild — `Lookup()` is
  O(1) after first access, with automatic invalidation on
  `AddMethod`/`SetParent`/`RemoveMethod`.

### New Optimizations

- **OpCreateArray: `popN` → `peekN`/`dropN`** — Array literal creation
  (`#(1 2 3)`) no longer allocates a temporary `[]Value` slice.
  `NewObjectWithSlots` copies elements individually from the stack view.

- **sendBinaryFallback: `[]Value{arg}` → `argBuf[1]`** — When optimized binary
  opcodes (OpSendPlus, OpSendLT, etc.) fall through to a compiled Maggie method,
  the single-argument slice is now stack-allocated via `[1]Value` array.
  Eliminates 1 heap allocation (8 bytes) per fallback dispatch.

### Investigated and Rejected

- **String registry `sync.Map`:** Replacing `TypedRegistry` (RWMutex) with
  `sync.Map` for lock-free reads. Rejected because `sync.Map` boxes `uint32`
  keys as `interface{}`, adding 2 allocations per operation and ~60% regression
  on StringConcat. The RWMutex approach is faster for single-threaded hot paths
  where there's no lock contention.

## 2026-03-15 — CUE Integration & Tuplespace

A single session that took Maggie from "CUE as a library" to a full
concurrent constraint programming substrate with linear logic semantics.

### CUE Layer 1: Object Projection & Template Matching

- **`Object>>asCueValue`** — any Maggie object can now be projected into
  the CUE value lattice. Objects with named instance variables become CUE
  structs (field names match ivar names); scalars (numbers, strings,
  booleans) become CUE scalars. Handles inherited ivars, nested objects,
  and nil slots.

- **`CueValue>>matchesObject:`** — unify a CUE template against any
  Maggie object's projection. Returns true if unification succeeds (no
  bottom). This is the foundation for all tuplespace matching.

- **`CueValue>>subsumes:` / `subsumedBy:`** — entailment checking. "Is A
  more general than B?" Uses CUE's `Subsume()` with `cue.Final()`. This
  is the primitive the constraint store's `ask` operation is built on.

- **Fixed `cueExportValue`** — objects with named ivars now export as
  `map[string]interface{}` (named fields) instead of `[]interface{}`
  (anonymous slots). Arrays still export as slices.

- **Fixed CUE primitive naming** — all Go CUE primitives renamed from
  public selectors (`kind`, `validate`, etc.) to `prim*` names so the
  `.mag` wrapper methods (with docstrings and doctests) work correctly.
  This was a pre-existing bug where Go primitives shadowed the `.mag`
  methods, making docstrings and doctests invisible.

### Local TupleSpace (Linda Semantics)

- **`TupleSpace`** class with Linda-style coordination:
  - `out:` — non-blocking publish
  - `in:` — blocking destructive take (linear consumption)
  - `read:` — blocking non-destructive read
  - `tryIn:` / `tryRead:` — non-blocking variants
  - Templates are CueValues; matching uses CUE unification

- **Blocking** via goroutine parking — same mechanism as Channel. When
  `in:` or `read:` finds no match, the goroutine suspends until a
  matching `out:` wakes it.

### Linear Logic Extensions

- **Tuple modes** controlling consumption semantics:
  - **Linear** (default `out:`) — consumed exactly once
  - **Persistent** (`outPersistent:`) — never consumed; `in:` returns a
    copy but the tuple stays. Models shared facts / blackboard knowledge.
    This is `!A` (the exponential) from linear logic.
  - **Affine** (`outAffine:ttl:`) — consumed at most once, auto-removed
    after TTL in milliseconds. Expired tuples lazily swept during scans.

- **`out:withContext:`** — tuple auto-removed when a CancellationContext
  is cancelled.

- **`inAll:`** (tensor product) — atomically take ALL tuples matching an
  array of templates, or block until all are simultaneously satisfiable.
  Each template must match a different tuple. Prevents the coordination
  bug where an agent grabs a task but the required resource was taken
  between two separate `in:` calls.

- **`inAny:`** (additive disjunction) — take whichever tuple matches
  first from an array of templates. Like `Channel select:` but for
  tuple templates.

### Constraint Store (Concurrent Constraint Programming)

- **`ConstraintStore`** class — a monotonic shared store backed by a
  single CUE value that starts as top and narrows via unification:
  - `tell:` — unify a constraint into the store. Returns Failure if the
    constraint conflicts (store unchanged on failure).
  - `ask:` — block until the store entails (subsumes) the query.
  - `tryAsk:` — non-blocking entailment check.
  - `watch:do:` — register a callback for when a constraint becomes
    entailed.
  - `value` — snapshot the current store as a CueValue.

- Convenience methods `tellString:`, `askString:`, `tryAskString:` accept
  raw CUE source strings.

### Documentation

- **Guide17CueIntegration** — 8 sections: contexts/values, compiling,
  unification, schema validation, object projection, template matching,
  subsumption, fillPath. 28 doctests.

- **Guide18TupleSpace** — 7 sections: basics, tuple modes, template
  matching, atomic multi-take, choice, constraint store, combining both.
  13 doctests.

- **README** updated with CUE Integration section, TupleSpace &
  Constraint Store section, and guide chapter count (16).

- **ROADMAP.md** — full roadmap covering CUE layers 1-3, distribution
  gaps, node protocol, tuplespace phases 1-6, and agent orchestration.

- **Implementation plan** at
  `docs/plans/2026-03-15-tuplespace-implementation-plan.md` — detailed
  plan for all six phases with code sketches, test plans, and dependency
  graph.

### Test Coverage

- **51 Go unit tests** across tuplespace (25), constraint store (11),
  subsumption (5), and object projection / matching (10)
- **977 doctests** all passing (up from 906 at session start)

### Files Added

- `vm/tuplespace_primitives.go` — TupleSpace implementation
- `vm/tuplespace_test.go` — TupleSpace tests
- `vm/constraint_store.go` — ConstraintStore implementation
- `vm/constraint_store_test.go` — ConstraintStore tests
- `lib/TupleSpace.mag` — Maggie wrapper with docstrings
- `lib/ConstraintStore.mag` — Maggie wrapper with docstrings
- `lib/guide/Guide17CueIntegration.mag` — CUE guide chapter
- `lib/guide/Guide18TupleSpace.mag` — TupleSpace/CCP guide chapter
- `ROADMAP.md` — project roadmap
- `docs/constraint-programming-maggie-cue.md` — design conversation
- `docs/plans/2026-03-15-tuplespace-implementation-plan.md` — impl plan

### Files Modified

- `vm/cue_primitives.go` — asCueValue, matchesObject:, subsumes:,
  prim* rename
- `vm/cue_primitives_test.go` — new tests
- `vm/object_primitives.go` — primAsCueValue on Object
- `vm/markers.go` — tupleSpaceMarker (53), constraintStoreMarker (54)
- `vm/object_registry.go` — TupleSpace + ConstraintStore registries
- `vm/vm.go` — register new primitives
- `lib/Object.mag` — asCueValue method + doctests
- `lib/CueValue.mag` — matchesObject:, subsumes:, subsumedBy: + doctests
- `README.md` — CUE + TupleSpace sections, guide count
