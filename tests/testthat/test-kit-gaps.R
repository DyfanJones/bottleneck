# Found while preparing to run bottleneck on kit: tinytest packages, forced
# symbols, an answer when nothing qualifies, and verdicts and benchmarks that
# look at the whole workload and at inputs that really grow.

tinytest_fixture <- function(env = parent.frame()) {
  path <- local_fixture(env)
  unlink(file.path(path, "tests"), recursive = TRUE)
  dir.create(file.path(path, "tests"))
  writeLines('if (requireNamespace("tinytest", quietly = TRUE)) tinytest::test_package("slowpkg")',
             file.path(path, "tests", "tinytest.R"))
  dir.create(file.path(path, "inst", "tinytest"), recursive = TRUE)
  writeLines("k <- 5L", file.path(path, "inst", "tinytest", "helper.R"))
  writeLines(c("source('helper.R', local = TRUE)",
               "expect_equal(length(running_mean(as.numeric(1:2000), k)), 2000L)",
               "setClass('kitTestClass', slots = list(x = 'numeric'))",
               "obj <- new('kitTestClass', x = 1)",
               "stop('one broken line')",
               "for (i in 1:20) running_mean(as.numeric(1:500), 3L)",
               "if (TRUE) exit_file('enough')",
               "stop('never reached')"),
             file.path(path, "inst", "tinytest", "test_mean.R"))
  path
}

test_that("a tinytest package's own tests are the workload, run on the source", {
  skip_on_cran()
  skip_if_not_installed("tinytest")
  path <- tinytest_fixture()
  wl <- bottleneck:::resolve_workload(path)
  expect_equal(wl$type, "tinytest")
  ns <- bottleneck:::load_pkg(path)
  before <- getwd()
  errs <- bottleneck:::run_workload(path, ns, wl)
  expect_false("package:tinytest" %in% search())
  expect_length(errs, 1)
  expect_match(errs, "one broken line")     # and exit_file() stopped the rest
  expect_equal(getwd(), before)
  capture.output(res <- suppressMessages(bn_scan(path)))
  cand <- Filter(function(c) c$fn == "running_mean", res$candidates)[[1]]
  expect_equal(cand$calls, 21)
})

test_that("a tinytest package gets a tinytest equivalence test that fails a wrong port", {
  skip_on_cran()
  skip_if_not_installed("tinytest")
  path <- tinytest_fixture()
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  suppressMessages(bn_port(path, "running_mean", backend = "c", scaffold = FALSE))
  test <- file.path(path, "inst", "tinytest", "test_bottleneck_running_mean.R")
  expect_true(file.exists(test))
  expect_false(dir.exists(file.path(path, "tests", "testthat")))
  expect_length(bottleneck:::tinytest_files(path), 1)     # not part of the workload
  run <- function() {
    ns <- bottleneck:::load_pkg(path)
    res <- tinytest::run_test_file(test, verbose = 0)
    as.data.frame(res)$result
  }
  rfile <- file.path(path, "R", "numeric.R")
  original <- readLines(rfile)
  renamed <- sub("^running_mean <- function", ".running_mean_r <- function", original)
  writeLines(c(renamed, "running_mean <- function(x, k = 3L) .running_mean_r(x, k)"), rfile)
  good <- run()
  expect_gt(length(good), 0)
  expect_true(all(good))
  writeLines(c(renamed, "running_mean <- function(x, k = 3L) .running_mean_r(x, k) * 2"), rfile)
  expect_false(all(run()))
})

test_that("a workload that calls nothing is reported", {
  w <- bottleneck:::workload_warnings(5, list(in_pkg = 0L, total = 100L), list(), 0.01, called = 0)
  expect_match(w[1], "called no function of this package")
})

test_that("when nothing qualifies, the scan says where the time went", {
  cand <- function(fn, share, port, rec, reason) list(fn = fn, share = share, portability = port,
                                                      recommendation = rec, reason = reason)
  res <- list(compiled_time_share = 0.62, provisional = FALSE,
              candidates = list(cand("summarise", 0.6, 0, "skip", "not portable: dispatch"),
                                cand("small", 0.018, 1, "skip", "too small to matter")))
  out <- paste(bottleneck:::nothing_to_port(res), collapse = "\n")
  expect_match(out, "62% of the run is inside compiled code", fixed = TRUE)
  expect_match(out, "`summarise` (60% of the run, not portable: dispatch)", fixed = TRUE)
  expect_match(out, "`small`: 1.8% of the run", fixed = TRUE)
  expect_match(out, "large enough to judge")
  res$provisional <- TRUE
  expect_match(paste(bottleneck:::nothing_to_port(res), collapse = "\n"), "too small to be sure")
})

test_that("a port works where symbols are forced, and is removed byte for byte", {
  skip_on_cran()
  skip_if_not_installed("pkgbuild")
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  path <- local_fixture()
  unlink(file.path(path, "tests"), recursive = TRUE)
  dir.create(file.path(path, "src"), showWarnings = FALSE)
  writeLines(c("#include <R.h>", "#include <Rinternals.h>", "#include <R_ext/Rdynload.h>",
               "static const R_CallMethodDef CallEntries[] = {", "  {NULL, NULL, 0}", "};",
               "void R_init_slowpkg(DllInfo *info) {",
               "  R_registerRoutines(info, NULL, CallEntries, NULL, NULL);",
               "  R_useDynamicSymbols(info, FALSE);",
               "  R_forceSymbols(info, TRUE);",
               "}"), file.path(path, "src", "init.c"))
  cat("useDynLib(slowpkg, .registration = TRUE)\n", file = file.path(path, "NAMESPACE"), append = TRUE)
  dir.create(file.path(path, ".bottleneck"))
  writeLines("running_mean(as.numeric(1:500), 3L)", file.path(path, ".bottleneck", "workload.R"))
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  init <- readLines(file.path(path, "src", "init.c"))
  capture.output(suppressMessages(bn_port(path, "running_mean", backend = "c")))
  expect_true(any(grepl(".Call(C_running_mean, x, k)", readLines(file.path(path, "R", "numeric.R")), fixed = TRUE)))
  capture.output(v <- bn_verify(path, "running_mean", fresh = FALSE))
  expect_match(v$failures[[1]]$actual, "not implemented")      # the routine is reachable
  expect_true(dir.exists(file.path(path, "tests", "testthat", "fixtures")))
  suppressMessages(bn_unport(path, "running_mean"))
  expect_identical(readLines(file.path(path, "src", "init.c")), init)
  expect_false(dir.exists(file.path(path, "tests")))           # created by the port
})

test_that("a port the whole workload doesn't notice is not a keep", {
  verify <- list(status = "pass", evidence = list(level = "strong"))
  bench <- list(median_speedup = 2.1, small_call_speedup = 2)
  expect_equal(bottleneck:::port_verdict(verify, bench)$verdict, "keep")
  v <- bottleneck:::port_verdict(verify, bench, list(speedup = 1.008, how = "estimated", share = 0.015))
  expect_equal(v$verdict, "review")
  expect_match(v$reasons, "only runs 1.01x faster")
  expect_equal(bottleneck:::port_verdict(verify, bench, list(speedup = 1.8, how = "measured"))$verdict, "keep")
  path <- local_fixture()
  cdir <- file.path(path, ".bottleneck", "candidates", "f")
  dir.create(cdir, recursive = TRUE)
  writeLines('{"share": 0.02}', file.path(cdir, "before.json"))
  est <- bottleneck:::end_to_end_gain(path, "f", bench)
  expect_equal(round(est$speedup, 3), 1.011)
  writeLines('{"speedup": 1.9, "ports": ["f"]}', file.path(path, ".bottleneck", "end_to_end.json"))
  expect_equal(bottleneck:::end_to_end_gain(path, "f", bench)$how, "measured")
  writeLines('{"speedup": 1.9, "ports": ["f", "g"]}', file.path(path, ".bottleneck", "end_to_end.json"))
  expect_equal(bottleneck:::end_to_end_gain(path, "f", bench)$how, "estimated")
})

test_that("a count that was a vector's length grows with it", {
  args <- list(x = runif(100), n = 1L, size = 100L, other = 7)
  big <- bottleneck:::scale_args(args, 10, 1e6)
  expect_length(big$x, 1000)
  expect_identical(big$size, 1000L)
  expect_identical(big$n, 1L)
  expect_identical(big$other, 7)
})

test_that("scaled cases that add no work, and skipped calls, are reported", {
  skip_on_cran()
  path <- local_fixture()
  writeLines(c("head_sum <- function(x) {", "  s <- 0", "  for (i in 1:2000) s <- s + x[[i %% 3 + 1]]", "  s", "}"),
             file.path(path, "R", "head.R"))
  dir.create(file.path(path, ".bottleneck"), showWarnings = FALSE)
  writeLines("head_sum(runif(50))", file.path(path, ".bottleneck", "workload.R"))
  expect_message(bn_record(path, "head_sum"), "take the original no longer")
  expect_match(bottleneck:::recorded_summary("f", 1, 1, 0, 912), "At least 912 more call\\(s\\) were too large")
})

test_that("functions that make foreign calls are left uncompiled so the profiler sees them", {
  a <- bottleneck:::analyse_function(function(x) .Call(sym, x), "f", character())
  expect_true(a$uses_foreign)
  expect_false(bottleneck:::analyse_function(function(x) sum(x), "g", character())$uses_foreign)
  skip_on_cran()
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  skip_if_not_installed("pkgbuild")
  path <- local_fixture()
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  invisible(capture.output(sc <- bn_scaffold(path, "running_mean", backend = "c")))
  writeLines(c("#include <R.h>", "#include <Rinternals.h>",
               "SEXP C_running_mean(SEXP x, SEXP k) {",
               "  double s = 0; const double *p = REAL(x);",
               "  for (int r = 0; r < 3000; r++) for (R_xlen_t i = 0; i < XLENGTH(x); i++) s += p[i] * r;",
               "  return Rf_ScalarReal(s);", "}"), file.path(path, sc$stub))
  # an R function with a branch, whose time is all in C
  writeLines(c("branchy <- function(x, k = 1L) {", "  if (k > 0L) .Call(C_running_mean, x, k) else NULL", "}"),
             file.path(path, "R", "branchy.R"))
  dir.create(file.path(path, ".bottleneck"), showWarnings = FALSE)
  writeLines("x <- as.numeric(1:1e5); for (i in 1:6) branchy(x)", file.path(path, ".bottleneck", "workload.R"))
  capture.output(res <- suppressMessages(bn_scan(path)))
  expect_gt(res$compiled_time_share, 0.5)
  cand <- Filter(function(c) c$fn == "branchy", res$candidates)[[1]]
  expect_gt(cand$compiled_fraction, 0.5)
  expect_equal(cand$recommendation, "skip")
})

test_that("random comparison says when it ran compiled code", {
  env <- new.env()
  env$wrapper <- function(x) { helper(x) }
  env$helper <- function(x) .Call(some_symbol, x)
  env$pure <- function(x) x + 1
  expect_true(bottleneck:::calls_compiled_code(env, "wrapper"))
  expect_false(bottleneck:::calls_compiled_code(env, "pure"))
})
