# Maggie Conventions Doctrine

This document is the ruling on how Maggie's language surface behaves. It
exists because inconsistency is a tax on every user: when one class answers a
Result, the next answers nil and a third signals, nobody can predict the
failure mode of an API without reading its source.

Where this document says nothing, Maggie behaves like Smalltalk-80 (the Blue
Book, and Pharo where the Blue Book is silent). `test/st80/` is the test.

Where current code violates a ruling, the ruling wins: the code is the bug.
CI enforcement lives in `cmd/bootstrap/conventions_test.go`.

## 1. Failure doctrine

- **Expected failures return a Result** (`Success`/`Failure`). "Expected"
  means the caller can reasonably anticipate it: file not found, network
  error, parse failure, no rows.
- **Programmer errors signal exceptions** (catchable with `on:do:`):
  subscript out of bounds, type errors, message-not-understood, assigning
  garbage.
- **nil is never a failure signal.** An API that returns nil on error
  discards the reason and moves the crash to a distant nil-DNU.
- **The wrong kind of argument is a programmer error.** A primitive checks all of
  its arguments before it does anything, and signals `TypeError`; it neither
  answers nil nor makes do with a default. Go code uses the helpers in
  `vm/arguments.go`. An argument that is a block may be anything that understands
  `value`.
- `Failure>>value` signals an Error with the reason, so `value` is how a caller
  says that a failure would be a surprise after all.
- An exception never hides what it is about: a text that is not a String shows by
  its `displayString`.
- Conversions vs parsing: an `as*` conversion asserts
  its receiver is well-formed and signals when it is not
  (`'oops' asInteger`, `asFloat`); parsing untrusted text is an expected
  failure and answers a Result (`parseInteger`, `parseFloat`).

## 2. nil semantics

nil is a value, not a signal. What is there or not as a matter of course answers
nil if it is not: `Regex>>findIn:`, `HttpRequest>>header:`,
`CancellationContext>>deadline`, `Dictionary>>keyAtValue:` (as in the Blue Book).
Otherwise absence, closure, and timeout get explicit variants or exceptions:

- absence: `at:ifAbsent:`, `detect:ifNone:`, `remove:ifAbsent:`,
  `removeKey:ifAbsent:`. The plain forms signal: `remove:`, `detect:`, `max`
  and `removeFirst` raise `NotFound`, `Dictionary>>at:` and `removeKey:`
  raise `KeyNotFound` (a `NotFound`), as do `System env:` and
  `Compiler getGlobal:`, and `at:` on a sequence raises
  `SubscriptOutOfBounds`.
- channels: `receiveIfClosed:`, `tryReceiveIfEmpty:` (plain `receive`/`tryReceive` still answer nil for closed/empty, so use
  the variants whenever a legitimately-sent nil must be distinguishable)
- futures: signal on error; `await:ifTimeout:` for deadlines

**Sanctioned rule, no exceptions:** restricted globals (`forkRestricted:`)
signal a catchable `RestrictedGlobal` error instead of silently resolving
to nil (Guide09 documents the pattern). `PermissionDenied` follows the same
rule, also where a method answers a Result: what is denied has not failed, and
`File exists:` must not say false. A primitive that reaches outside the program
asks first, with `mayRead` and the like in `vm/permissions.go`.

## 3. Naming

- **One blessed selector per concept.** Aliases teach users the library has
  no doctrine. Deprecated aliases are removed after one release.
- Conversions are `as*`: `asArray`, `asString`, `asFloat`.
- A class prints itself by overriding `printOn:`, not `printString`.
- A class that defines `=` defines `hash`: equal objects have equal hashes,
  and that is all a Set or a Dictionary goes by. `identityHash` goes with `==`.
- Go primitives use the `prim` prefix when a lib `.mag` wrapper exists,
  else the wrapper overwrites the primitive on image load.

## 4. Selector honesty

Every selector in `lib/` must be backed by a real implementation; every
VM-registered selector on a lib class must be declared in that class's
`.mag` file (as a `<primitive>` stub or a wrapper). Selectors that start with
`prim` or `set` plus a capital are the private parts of other methods and are
exempt from documentation. An honest surface beats a familiar one: there is no
`priority:`, because goroutines have no priorities.

Enforcement (`cmd/bootstrap/conventions_test.go`):
- **Hard gate:** every `<primitive>` stub in `lib/` resolves to a
  Go-registered method on that class.
- **Hard gate:** every selector and class that Go registers is declared in lib.
- **Hard gate:** a primitive whose declaration gives an argument a type signals
  when it gets something else. The test (`arguments_test.go`) calls them all.
- **Ratchet:** the count of lib methods without a doctest
  (a ```test or ```example block) may only shrink
  (`testdata/doctest_ratchet.txt`). New code ships with doctests.

## Amending this document

Rulings change by editing this file in the same commit as the code that
implements the change, with the reasoning captured here. A ruling nobody enforces is a suggestion; keep the CI
checks in lockstep.
