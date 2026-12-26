# Security

## Reporting a hole

Use "Report a vulnerability" under the
[Security tab](https://github.com/chazu/maggie/security) of the repository, which only
the maintainers can read. If it is not there, open an issue that asks how to get in
touch, and leave out what you have found. Say which version (`mag --version`) and give
the smallest program that shows it.

Fixes go into the latest version. The changelog says what was wrong, so that you can
tell whether it concerns you.

## What is promised

Each of these is a promise. A program that breaks one has found a hole.

| | |
|---|---|
| **Permissions** | A program reads, writes, connects, runs programs and sees environment variables only as `--allow-…` flags and its `maggie.toml` allow. |
| **`Sandbox evaluate:`, `forkSandboxed`** | The code computes, and uses what it was given with `give:as:` or allowed with `allow:`. It changes nothing in the program around it other than objects it was given. It ends when it goes over a limit, and it does not crash the program. |
| **`Sandbox evaluateIsolated:`** | The same, for code that means harm. On Linux a process of its own runs it, which the kernel lets do nothing else. |
| **Directories, `HttpClient only:`, gates** | Whoever holds one can do with it what its messages say and no more, until `revoke`. |
| **Dependencies** | One names only classes that compute, its own, and those that `uses` lists in your `maggie.toml`. None replaces a class or a trait of the library. |
| **Audit log** | With `--audit`, each use of the outside is in the log before it happens. |

## What is not

- **Limits are approximate.** Memory is an estimate, and a program can take several
  times as much for a moment, as Go collects garbage late. A single message to a
  built-in class is not interrupted when time runs out: whoever asked gets the answer
  that it took too long, but the processor stays busy until it is done.
- **`evaluate:` is not for code that means harm.** It shares its memory and its Go
  runtime with your program. Use `evaluateIsolated:`.
- **`evaluateIsolated:` works on Linux only**, with a kernel that has seccomp.
  Elsewhere it refuses, rather than do less than it says.
- **Dependencies share your program.** They can waste its time and memory, and replace
  methods of the library's classes, about which you get a warning. Go packages that a
  dependency wraps can do anything, hence `uses = ["Go"]`.
- **Programs that may run other programs can do anything** those can. The same goes
  for writing to a place that something else runs programs from.
- **`mag --serve` evaluates what it is sent**, without asking who sent it. It listens on
  your own machine only, unless you tell it otherwise.
- **How long code takes tells something about it.** Nothing here prevents that.

`sandbox_test.go`, `handles_test.go`, `permissions_test.go`, `dependencies_test.go` and
`audit_test.go` in `cmd/mag/` attack all of this, and a test fails when a new primitive
reaches outside the process without saying so. Nobody from outside the project has
reviewed it yet.
