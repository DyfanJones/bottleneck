# bottleneck

Find the slow parts of an R package and hand them to a coding agent to port to
compiled code, with every port checked against the original.

bottleneck does the measuring, scaffolding and checking. The agent (Claude Code
or any other) writes the C, C++ or Rust. It is inspired by
[fast-anything](https://github.com/EL4CTEO/fast-anything), rebuilt around how R
packages work.

> **Status:** early prototype. See [known gaps](#known-gaps).

## Installation

```r
# install.packages("pak")
pak::pak("DyfanJones/bottleneck")
```

You need R >= 4.1 and the toolchain for the backend you port to: a C or C++
compiler, plus cargo for extendr or savvy. The cpp11 backend also needs the
`decor` package.

## Quick start

From the root of the package you want to speed up:

```r
bottleneck::bn_init()
```

Then ask your coding agent to speed up the package. `bn_init()` tells it how:

* `.claude/skills/bottleneck/SKILL.md` for Claude Code,
* a marked block in `AGENTS.md` for other agents,
* `.Rbuildignore` entries so neither ends up in the built package.

The first `bn_scan()` in a package does this for you, so calling `bn_init()`
yourself is optional. Use `bn_init(agents = character())` first if you don't want
the agent files.

## The loop

```r
library(bottleneck)

bn_scan(".")                       # profile the workload, rank candidates
bn_port(".")                       # plan for the recommended candidates (changes nothing)
bn_port(".", "running_mean")       # record calls, scaffold, write the brief and a test
# ... the agent implements the port ...
bn_verify(".", "running_mean")     # compare the port with the original
bn_bench(".", "running_mean")      # time old against new
bn_verdict(".")                    # keep / review / revert / not ready, with reasons
bn_report(".")                     # summary for the pull request, with end-to-end timing
bn_unport(".", "running_mean")     # undo a port: function and file changes reversed
```

Other functions you may need:

| function | what it does |
|---|---|
| `bn_workload()` | draft a bigger workload from the package's examples |
| `bn_record()` | record calls to one function, without porting it |
| `bn_scaffold()` | redo the plumbing after adding a function or changing a signature |
| `bn_backend()` | show which backend would be used, and why |
| `bn_status()` | mark a port, for example as `abandoned`, with a reason |

## The workload

What bottleneck finds depends on what it profiles. It uses, in order:

1. `.bottleneck/workload.R`, if you have written one,
2. the package's testthat tests, tinytest tests or `tests/*.R` scripts.

You can also pass `workload = "examples"`, a script path or an expression.

Tests are often too small to be representative, because they check answers rather
than speed. `bn_workload()` drafts a larger script from the examples in `man/`.
Read it and resize it to match how people use the package.

## How it finds bottlenecks

* **Two passes over the workload.** `Rprof()` runs first, on untouched code, to
  see where time goes. Then call counting is injected into every package
  function, which catches fast functions called millions of times and records who
  calls them. The cost of counting is measured and subtracted, as is time spent
  loading and byte-compiling.
* **Port the caller, not the tiny function.** When a function is hot because a
  portable caller loops over it, the caller becomes the target, so R crosses into
  compiled code once instead of millions of times.
* **Loops count.** Loops written with `apply()` and friends count as time a port
  can remove. Other base R calls count when each one is short (under 50 us); calls
  of 50 us to 1 ms can make a function `consider`, not `port`.
* **Static blockers.** A function gets a portability of 0 if it, or a helper it
  calls, uses the network, file or console I/O, side effects (`<<-`,
  `options()`), randomness or time, non-standard evaluation, environments or
  method dispatch.
* **The data itself.** An environment (an R6 object), S4 object, external pointer
  or connection anywhere inside an argument also gives a portability of 0, with
  the path to it (`x$config$env`). An S3 class counts as plain data unless it has
  methods for operations the function performs, in which case portability drops
  and the note names them. This can over-warn.
* **No type hints needed.** Types come from recorded calls: `typeof()`, class,
  length range, `NA`s and attributes per argument, and how the output length
  relates to the inputs.

### Packages that make HTTP calls

Network code is never a port target. What bottleneck can find in packages like
paws.common is the CPU-bound work around the network: parsing responses, building
and signing requests, serialising. Tests that mock the HTTP layer make a good
workload. If yours don't, write a `.bottleneck/workload.R` that calls the parsing
and building functions on saved responses.

## Choosing a backend

bottleneck supports C, Rcpp, cpp11, extendr and savvy. It picks one from:

1. the argument: `bn_port(..., backend = "savvy")`,
2. `Config/bottleneck/backend: extendr` in `DESCRIPTION`,
3. what the package already uses: a Rust crate in `src/rust`, `LinkingTo: Rcpp`
   or `cpp11`, or C code in `src/`. A package that registers its routines by hand
   gets C.

Otherwise it stops and asks. It never adds a toolchain silently.

## What a port looks like

The original stays in the package as `.<fn>_r`. The new `<fn>` keeps the same
formals and roxygen block, and calls the compiled code. `bn_port()` does the
plumbing, so the agent only writes the algorithm:

| backend | what is generated |
|---|---|
| `c` | `src/<fn>.c` stub, routine registration (`src/init.c` or the package's own table), `useDynLib()` |
| `rcpp` | `src/<fn>.cpp` stub, `Imports`/`LinkingTo: Rcpp`, `compileAttributes()` |
| `cpp11` | `src/<fn>.cpp` stub, `LinkingTo: cpp11`, `cpp_register()` |
| `extendr` | a crate via `rextendr::use_extendr()` if missing, `src/rust/src/<fn>.rs` wired into `lib.rs` |
| `savvy` | a crate via `savvy::savvy_init()` if missing, `src/rust/src/<fn>.rs`, bindings from `savvy_update()` or `savvy-cli` |

Stub argument types come from the recorded calls, and the build is checked so the
agent starts from code that compiles. Existing `DESCRIPTION` entries and stubs are
never overwritten, so it is safe to re-run.

`bn_port()` also writes a test (testthat, tinytest or a plain `tests/*.R` script,
whichever the package runs) so the two versions keep being compared in CI after
bottleneck is gone.

There is no run-time switch back to R. To undo a port, use `bn_unport()`.

## How a port is checked

`bn_verify()` rebuilds the package in a fresh R process and compares the port
with the original on:

* the calls the workload made,
* edge and scaled cases derived from them,
* up to 20,000 made-up calls (recorded arguments changed at random). A difference
  found this way is shrunk, saved and replayed on every later run.

Values must match within a tolerance, along with type, class and attributes, and
an error must stay an error. The status is `inconclusive`, not `pass`, when
nothing shows the port is right. If the port returns a value on made-up input
where the original raises an error, it is flagged as a **quiet divergence** for
you to judge.

A different error message is only noted. Losing the original's error class (such
as `rlang_error` from `cli::cli_abort()`) is reported too, because a `tryCatch()`
on that class stops working.

`bn_bench()` then times both, on large and tiny inputs. `bn_verdict()` weighs the
two results: a port that is barely faster, slower on small inputs, weakly tested,
quietly divergent or missing an error class is not marked `keep`. It is advice and changes nothing.

### Functions with side effects

To derive edge, scaled and random cases, bottleneck runs the original with
arguments nobody passed. It does not do that for a function it sees reading or
writing files, using the network or changing state: only the calls the workload
made are replayed, and the evidence is weaker.

> This is a check of the R source, not a sandbox. A write made from compiled
> code, or to an absolute path, is not stopped. Read the function before porting
> it.

## Output files

Everything lands in `.bottleneck/`, which is added to `.Rbuildignore`:

```
.bottleneck/
  scan.json                ranked candidates, both timings, blockers, call edges
  SCAN.md                  the same, as a short table for people and agents
  history/                 timestamped copies of earlier scans
  CONTEXT.md               package-wide rules for the agent
  workload.R               optional: your own workload
  report.md                summary for the pull request
  candidates/<fn>/
    TASK.md                the brief, with a Status: line
    signature.json         types inferred from recorded calls
    calls/ edge/ scale/    recorded, derived and scaled cases
    verify.json            failures with diffs
    bench.json             timings
```

## Command line

The package includes a CLI for the same steps. To put it on your `PATH`:

```sh
ln -s "$(Rscript -e 'cat(system.file("bin/bottleneck", package = "bottleneck"))')" ~/.local/bin/bottleneck
```

```sh
bottleneck scan
bottleneck port running_mean --backend c
bottleneck verify running_mean     # exits non-zero on failure, so it works in CI
```

## Examples

[examples/](examples/) holds small packages with a known bottleneck, run end to
end with a reference port in C:

| example | function speedup | whole workload speedup |
|---|---|---|
| sieve | 48x | 1.2x |
| editdist | 168x | 1.3x |
| bilinear | 129x | 1.3x |
| rolling | 22x | 3.2x |

A very fast function does not mean a very fast package: the gain overall depends
on how much of the workload the function was. Full figures are in
[examples/RESULTS.md](examples/RESULTS.md).

## Known gaps

* S3 methods registered with `S3method()` aren't counted when called through
  dispatch.
* Recording evaluates every supplied argument as the function is entered.
* Stubs use the widest type seen, so inputs like data frames and matrices arrive
  as plain `SEXP` or `Robj`.

## License

MIT
