# Smalltalk-80 conformance suite

Ordinary Smalltalk, checked against what a Smalltalk programmer expects. The
runner is `cmd/mag/st80_test.go`.

An entry is one or more lines of code ending in `==>` and the `printString` of
the result. `!ZeroDivide` means the code must signal that exception (or a
subclass). Lines that start with `"` are comments. Classes used by the tests
live in `fixtures.mag`.

    3 + 4 ==> 7
    | c |
    c := OrderedCollection new.
    c add: 1; add: 2.
    c ==> an OrderedCollection(1 2)
    1 / 0 ==> !ZeroDivide

If behaviour here differs from the Blue Book on purpose, a comment says so.
