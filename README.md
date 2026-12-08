# bottleneck

Find the slow parts of an R package, and hand them to a coding agent to port
to compiled code, with every port checked against the original.

bottleneck does the measuring and checking. The agent (Claude Code or any
other) writes the C, C++ or Rust. Inspired by
[fast-anything](https://github.com/EL4CTEO/fast-anything), rebuilt around
how R packages work.

## The loop

```r
bn_scan(".")                       # profile the workload, rank candidates
bn_port(".")                       # plan: the candidates the scan recommends (changes nothing)
bn_port(".", "running_mean")       # record calls, scaffold, write the brief + test
# ... agent implements the port ...
bn_verify(".", "running_mean")     # replay recorded calls, write verify.json
bn_bench(".", "running_mean")      # old vs new, write bench.json
bn_verdict(".")                    # keep / review / revert / not ready, with reasons (advice only)
bn_report(".")                     # summary for the PR, with end-to-end timing
bn_unport(".", "running_mean")     # undo a port: the original function and every file change reversed
```

Everything lands in `.bottleneck/` (added to `.Rbuildignore`):

```
.bottleneck/
  scan.json                ranked candidates, both timings, blockers, call edges
  SCAN.md                  the same, as a short table for people and agents
  history/                 timestamped copies of earlier scans
  CONTEXT.md               package-wide rules for the agent
  workload.R               optional: your own realistic workload
  report.md
  candidates/<fn>/
    TASK.md                the brief, with a Status: line
    signature.json         types inferred from recorded calls
    calls/ edge/ scale/    recorded, derived and scaled cases
    verify.json            agent-readable failures with diffs
    bench.json
```

## How it finds bottlenecks

* **Two passes over the workload.** `Rprof()` first, untouched, for where
  time goes; then call counting injected into every package function, which
  catches fast functions called millions of times and records who calls them.
  The cost of the counting hook is measured and subtracted.
  Samples spent loading or byte-compiling code in the first run are dropped,
  since no port removes them.
* **Port the caller, not the tiny function.** When a function is hot because
  a portable caller loops over it, the caller becomes the target, so R crosses
  into compiled code once instead of millions of times.
* **Loops in `apply()` and friends count as removable**, however long one call
  takes. Other base R calls count when they are short (under 50 us each); calls
  of 50 us to 1 ms can make a function `consider`, not `port`.
* **Static blockers.** Functions that use the network (curl, httr, httr2,
  sockets), file or console I/O, side effects (`<<-`, `options()`), randomness
  or time, non-standard evaluation, environments, or method dispatch get a
  portability of 0, including when a helper they call does. A function passed to
  `lapply()` and the like is checked like a direct call.
* **The data itself.** The scan keeps the arguments of the functions it picks and
  looks at what they are made of. An environment (an R6 object), S4 object, external
  pointer or connection anywhere inside an argument gives a portability of 0, with the
  path to it (`x$config$env`). An S3 class is plain data unless it defines methods for
  the operations the function, and what it calls, performs (`names`, `length`, `[[`,
  `[[<-`, `$`, anything that calls `UseMethod`): then portability drops by 0.3 and the
  note names the class and the generics, because compiled code has to call back into R
  for those objects. Which operation is applied to which object is not tracked, so this
  can over-warn.
* **No type hints needed.** Types come from recorded calls: `typeof()`,
  class, length range, NAs and attributes per argument, and how the output
  length relates to the inputs.

The workload is `.bottleneck/workload.R` if present, otherwise the package's
tests (bottleneck's own generated tests are excluded), or `workload =
"examples"`, a script path or an expression.

### Packages that make HTTP calls

Network code is never a port target, and recording it would be meaningless.
What bottleneck finds in packages like paws.common is the CPU-bound work
around the network: parsing responses, building and signing requests,
serialising. Those paths run in tests that mock the HTTP layer, so the tests
make a good workload. If yours don't, write a `.bottleneck/workload.R` that
calls the parsing and building functions on saved responses.

## Choosing a backend

1. `bn_port(..., backend = "savvy")`
2. `Config/bottleneck/backend: extendr` in `DESCRIPTION`
3. detection: `src/rust/Cargo.toml` with extendr-api or savvy, `LinkingTo:
   Rcpp` or `cpp11`, or `.c` files in `src/`
4. otherwise bottleneck stops and asks; it never adds a toolchain silently.

## What `bn_port()` scaffolds

`bn_scaffold()` (called by `bn_port()`) does the plumbing so the agent only
writes the algorithm:

| backend | what is generated |
|---|---|
| c | `src/<fn>.c` stub, `src/init.c` registering every `C_<fn>`, `useDynLib(.fixes = "C_")` |
| rcpp | `src/<fn>.cpp` stub, `Imports`/`LinkingTo: Rcpp`, `compileAttributes()` |
| cpp11 | `src/<fn>.cpp` stub, `LinkingTo: cpp11`, `cpp_register()` (needs `decor`) |
| extendr | crate via `rextendr::use_extendr()` if missing, `src/rust/src/<fn>.rs`, module wired into `lib.rs` |
| savvy | the same module wiring; uses `savvy::savvy_init()` / `savvy_update()` (or `savvy-cli` if the R package isn't installed) |

Common to all: the original becomes `.<fn>_r` (an untouched copy of the file
is kept in `.bottleneck/candidates/<fn>/orig/`), the wrapper keeps the roxygen
block and formals, argument types in the stub come from recorded
calls, and the build is checked so the agent starts from code that compiles.
DESCRIPTION edits are surgical, existing entries are left alone, and an
existing stub is never overwritten, so it is safe to re-run. If the package
already has its own file named after the function, the stub is `bn_<fn>`.

## Functions with side effects

To derive edge, scaled and random cases, bottleneck runs the original with
arguments nobody passed. It does not do that for a function it sees reading or
writing files, using the network or changing state: only the calls the workload
made are replayed, and the evidence is weaker. Cases run from a scratch folder.
This is a check of the R source, not a sandbox: a write made from compiled code,
or to an absolute path, is not stopped. Read the function before porting it.

## The port convention

The original stays in the package as `.<fn>_r`, and the new `<fn>` keeps the
same formals and calls the compiled code. There is no run-time switch back to R:
to undo a port, use `bn_unport()`. The preserved original gives `bn_verify()` and
`bn_bench()` a reference, and `bn_record()` and `bn_report()` swap it in
temporarily to record behaviour and time the baseline. `bn_port()` also
writes `tests/testthat/test-bottleneck-<fn>.R` and a fixture (or the tinytest
or plain `tests/*.R` equivalent, whichever the package runs), so the two
versions keep being compared in CI after bottleneck is gone.

## Using it with Claude Code

`inst/skill/SKILL.md` is a Claude Code skill describing the loop. Copy it to
`.claude/skills/bottleneck/SKILL.md` in your package, or to
`~/.claude/skills/bottleneck/`. There's also a CLI at `inst/bin/bottleneck`
(`bottleneck scan`, `bottleneck verify <fn>`, `bottleneck unport <fn>`, ...); `bottleneck verify` exits
non-zero on failure, so it works in CI.

`bn_verify()` and `bn_bench()` run in a fresh R process by default, so the
package's compiled code is rebuilt and reloaded cleanly after every change.

## Status

Early prototype. Known gaps: S3 methods registered via `S3method()` aren't
counted when called through dispatch; recording forces every supplied argument
at entry; the savvy and cpp11 backends have not been tried on a real package; stubs use the widest type seen, so inputs like data frames and matrices arrive as plain `SEXP`/`Robj`; the Rust round trip test is opt-in (`BN_TEST_RUST=true`).
