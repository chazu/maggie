# Compatibility

Until 1.0, a version may change anything; the [changelog](../CHANGELOG.md) says what.
This is the promise from 1.0 on.

**A program that works with 1.0 works with every 1.x.** That covers

- the language: what a source file means, as in [CONVENTIONS](CONVENTIONS.md) and
  [the conformance suite](../test/st80/);
- the library: the classes and messages in [protocol.txt](protocol.txt), with what
  their comments say. `TestProtocolIsKept` fails if one goes away;
- `maggie.toml` and the layout of a project;
- the commands and flags of `mag`, whether they succeed, and what `--json` and
  `--audit` write. These may gain fields.

New versions may

- add classes, messages, warnings and flags. A class or trait of yours with the name of
  a new one still means yours;
- change the wording of errors and warnings, and what `printString` answers, except
  where the conformance suite has it;
- close a hole in what [SECURITY](../SECURITY.md) promises, even if a program relied
  on it;
- fix what plainly goes against the documentation.

Not covered are image files, which work with the version that wrote them; messages
whose names begin with `prim`; the Go packages in this repository; the protocol of
`mag --serve`; and how fast something is.

What is to go is marked in its comment and in the changelog first, and goes in 2.0.
