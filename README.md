<p align="center">
  <img src="https://github.com/chazu/procyon/blob/main/img/logo.png">
</p>

# Maggie

A Smalltalk for programs that live in files and do many things at once. Named for
[Margaret Hamilton](https://en.wikipedia.org/wiki/Margaret_Hamilton_\(software_engineer\)).

```smalltalk
"Four workers share twenty jobs."
| jobs results sum |
jobs := Channel new.
results := Channel new.
4 timesRepeat: [
    [| job | [(job := jobs receive) notNil] whileTrue: [results send: job * job]] fork
].
[1 to: 20 do: [:n | jobs send: n]. jobs close] fork.
sum := 0.
20 timesRepeat: [sum := sum + results receive].
sum println                                              "2870"
```

- **It is Smalltalk.** Expressions, collections, streams, exceptions and numbers
  behave as in Smalltalk-80; [CONVENTIONS](docs/CONVENTIONS.md) lists where they
  do not, and a [suite](test/st80/) of expressions checks both.
- **Processes are cheap and real.** They run on all cores, and talk over channels
  with `select`, or send each other messages. Supervisors start them again when
  they fail.
- **Code you do not trust runs in a sandbox.** `Sandbox new evaluate: source` can
  compute and nothing else, with limits on memory, time, processes and output.
  Blocks that come out of it stay restricted. `evaluateIsolated:` does it in a
  process that Linux lets do nothing else, for code that means harm.
- **Programs ask first.** They can use no files, network, other programs or
  environment variables unless you say so: `mag report.mag --allow-read=data`.
- **It spans machines.** `[...] forkOn: node` runs a block on another machine,
  with the classes it uses, in a sandbox there. Channels, messages and monitors
  work across the connection.
- **It works like any other language.** Source is text in git. One program, `mag`,
  runs, formats, checks, tests and documents it, serves editors, and builds
  executables that need nothing else installed. Examples in comments are tests.

## Start

You need Go 1.26 or later.

```bash
git clone https://github.com/chazu/maggie && cd maggie
make install                        # puts mag in ~/go/bin, or where GOBIN says
mag examples/scripts/hello.mag      # run a script
mag                                 # evaluate expressions as you type
mag doc --serve                     # read the guide
```

A script is a file of statements, after the classes that it needs, if any:

```smalltalk
Greeter subclass: Object
  instanceVars: greeting

  "`new` sends initialize."
  method: initialize [ greeting := 'Hello' ]

  method: greet: name [ (greeting, ', ', name, '!') println ]

System args do: [:name | Greeter new greet: name]
```

```bash
mag greet.mag -- Ann Bob
```

## Examples

- [`examples/scripts`](examples/scripts): one short program for each part of the
  language
- [`examples/jobqueue`](examples/jobqueue): an HTTP service that evaluates jobs in
  sandboxes, with a supervised pool of workers, retries and time limits
- [`examples/code-on-demand`](examples/code-on-demand) and
  [`distributed-counter`](examples/distributed-counter): a computation on several
  nodes, and a service that others use
- [`examples/project`](examples/project), [`testing`](examples/testing),
  [`multi-target`](examples/multi-target), [`cli`](examples/cli) and
  [`gowrap`](examples/gowrap): how to lay out a project, test it, build several
  programs, parse a command line and call Go

## Projects

`mag new my-app` makes one. Its `maggie.toml` names the source directories, the
entry point, dependencies and tests; the guide's chapter on projects has it all.

| Command | |
| --- | --- |
| `mag -m Main.start` | run a class method |
| `mag test`, `mag doctest` | run the tests, and the examples in comments |
| `mag check` | check formatting, names, types, effects, examples and tests; `--json` for programs |
| `mag fmt` | format |
| `mag build` | make an executable |
| `mag node :7400` | run blocks for other machines |
| `mag api OrderedCollection` | list the messages of a class |
| `mag lsp` | serve an [editor](docs/lsp.md); [`emacs/`](emacs) has a mode |

Programs that use files or the network need permission, from flags such as
`--allow-read=data` or from `[permissions]` in `maggie.toml`. An error says which one
is missing, and `-A` allows everything.

`mag -h` lists all the commands, and the guide's chapter on tooling explains them.
[docs/gowrap.md](docs/gowrap.md) shows how to use Go packages, and
[docs/cli.md](docs/cli.md) how to write command-line programs.

## State

The language and its library are what version 1.0 is to be: from here on, bugs get
fixed and nothing else changes. Running on several machines, chapter 15 of the
guide, is new and has yet to prove itself in use, so it may still change.

## Work on Maggie

`make test` runs everything. After a change to `lib/`, the class library in
Maggie, run `make` to compile it into the image that `mag` embeds.

- `compiler/`, `types/`, `format/`: from source text to bytecode, and its checks
- `vm/`: values, interpreter, processes and primitives
- `lib/`: the class library and, in `lib/guide/`, the guide
- `cmd/mag/`: the program; `server/` the language server

## License

[MIT](LICENSE)
