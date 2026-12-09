---
name: bottleneck
description: Find slow functions in an R package and port them to compiled code (C, Rcpp, cpp11, savvy, extendr) with the bottleneck R package, verifying against recorded calls. Use when asked to speed up, profile or port an R package.
---

# Porting slow R functions with bottleneck

bottleneck does the measuring and checking; you write the compiled code.
Always run commands from the package root, each in a fresh `Rscript`
process, so compiled code is rebuilt and reloaded cleanly.

## 1. Find candidates

```sh
Rscript -e 'bottleneck::bn_scan(".")'
```

Read `.bottleneck/SCAN.md` first: a ranked table with each candidate's share of
the workload, the most porting it could gain end to end (`ceiling`), and a
`recommendation` (`port`, `consider`, `skip`) with the reason. Heed its
warnings: a short or lightly sampled workload cannot rank anything. To prepare
what it recommends, run `bn_port(".")` for a plan (it changes nothing), then
`bn_port(".", confirm = TRUE)` or name one function.

`.bottleneck/scan.json` has the full detail. Candidates are sorted by `score`
(time x portability). Skip anything with `portability: 0`; its `blockers`
say why (network, file I/O, side effects, NSE, randomness, dispatch, or `data_type`: an
argument contains an environment, S4 object, external pointer or connection). A candidate
note saying a class "has methods for ..." means compiled code must call back into R for
that class (or reimplement the methods); a note saying a class is "treated as plain data"
means none of the operations used dispatch for it.
`hot_functions` lists the functions a target covers: when a small function
is hot only because a caller loops over it, the caller is the target.
Confirm the choice with the user before porting more than one function.

If the package's tests are too small to be representative, ask the user for
a realistic workload and save it as `.bottleneck/workload.R`. Give each call that
might fail its own top-level expression or its own `local()`: an error stops the
rest of a loop, and the scan reports which iteration it stopped at, but the time
of the iterations that never ran is missing from the profile.

## 2. Prepare the port

```sh
Rscript -e 'bottleneck::bn_port(".", "<fn>")'
```

If this errors because no backend can be resolved, ask the user which one
to use (or suggest one) and pass `backend = "..."`. Never pick one silently.

This also scaffolds the port, so the plumbing is already done: the original
is renamed `.<fn>_r`, the wrapper `<fn>` that calls the compiled code is
written, package files and registration are in place, and a stub
with typed arguments exists in `src/` (or `src/rust/src/`) and builds. The
output lists each file touched and the stub to implement. If the build check
says `failed` or `skipped`, fix that (install the named package or tool)
before writing any algorithm code.

Then read `.bottleneck/CONTEXT.md` (package rules, layout, wrapper
convention) and `.bottleneck/candidates/<fn>/TASK.md` (source, inferred
signature, examples, edge cases).

Before porting a function that touches files, the network or global state, tell
the user: recording and verification run it. bottleneck derives no made-up cases
when it can see the side effect in the R source, but cannot see inside compiled
code.

## 3. Implement, verify, repeat

1. Implement the body of the stub named in TASK.md. Don't touch the
   wrapper, the renamed original `.<fn>_r`, or generated registration files.
   If you add a function or change a signature, re-run
   `Rscript -e 'bottleneck::bn_scaffold(".", "<fn>")'` to regenerate bindings.
2. Run:

```sh
Rscript -e 'bottleneck::bn_verify(".", "<fn>")'
```

3. Read `.bottleneck/candidates/<fn>/verify.json`. For each failure, use
   `reason`, `args`, `expected`, `actual` and `diff` to fix the code. Common
   causes: integer vs double results, dropped names or attributes, NA
   handling, empty input, missing errors.
4. Repeat until `status` is `pass`. Don't weaken the comparison or edit
   recordings to make it pass.

Read the notes on a pass too. "error class lost" means a caller's `tryCatch()`
on that class no longer works: keep those checks in R if you can, or tell the
user. "differ on an argument of a kind no recorded call passed" can be a wrong
value (a factor where a string was expected): check which it is.

A status of `inconclusive` means the original failed on every recorded call,
so nothing shows a port is right. Record calls where the function works on its
own, or leave it in R. Differences found by random calls are kept in `found/`
and replayed on every later run.

Once the fixed cases pass, `bn_verify` also compares the port with the original
on made-up calls (recorded arguments changed at random). A `random` failure
names a file with the smallest differing arguments: `readRDS(file)$args`. These
are real differences even when the input looks odd, because the original
returned a value for it. Never turn this off (`random = 0`) to get a pass; if
a difference is acceptable, say so to the user. For a port that walks nested
data, also run a second seed: `bn_verify(".", "<fn>", seed = 2)`.

## 4. Measure

```sh
Rscript -e 'bottleneck::bn_bench(".", "<fn>")'
```

`bench` also times the smallest recorded calls ("small input" rows, and the
"tiny inputs" figure). Read it: a port can win on big inputs and lose on tiny
ones, and anything that calls the function in a loop then gets slower. If it
prints a WARNING about tiny inputs, either port the loop caller instead, or make
the wrapper use the R original below a size threshold.

If the port isn't faster on the scaled cases, say so and either improve it
or mark it abandoned:

```sh
Rscript -e 'bottleneck::bn_status(".", "<fn>", "abandoned", reason = "...")'
```

## 5. Finish

Run the package's tests (the generated `test-bottleneck-<fn>.R`, or
`inst/tinytest/test_bottleneck_<fn>.R` for tinytest packages, must pass),
then:

```sh
Rscript -e 'bottleneck::bn_report(".")'
```

Use `.bottleneck/report.md` in the pull request description.

Before finishing, run `bottleneck::bn_verdict(".")`. It says `keep`, `review`,
`revert` or `not ready` for each port, with reasons (too little speedup, slower
on tiny inputs, weak evidence). It is advice and changes nothing. If a port
should be dropped, run `bottleneck::bn_unport(".", "<fn>")`: it restores the
original function and reverses every file change the scaffold made, keeping a
copy of your native code in `.bottleneck/candidates/<fn>/unported/`. Ports made
before bn_unport existed have no record and must be undone by hand.
