# Compiled code is recognised, not offered for porting, and not counted as time a
# port would remove. Also the smaller report and recording fixes.

test_that("bindings are recognised in the forms the backends generate", {
  is_binding <- function(f) bottleneck:::is_binding(f, "helper")
  expect_true(is_binding(function(x) .Call("sym", x, PACKAGE = "p")))
  expect_true(is_binding(function(x) { .Call(C_sym, as.double(x)) }))
  expect_true(is_binding(function(x) invisible(.Call(sym, x))))
  expect_false(is_binding(function(x) .Call(sym, helper(x))))
  expect_false(is_binding(function(x) { y <- x + 1; .Call(sym, y) }))
  expect_false(is_binding(function(x) sum(x)))
})

test_that("a hot binding is listed as compiled, not offered for porting", {
  skip_on_cran()
  skip_if_not_installed("pkgbuild")
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  path <- local_fixture()
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  invisible(capture.output(sc <- bn_scaffold(path, "running_mean", backend = "c")))
  # real work in C, so the binding is hot
  writeLines(c(
    "#include <R.h>", "#include <Rinternals.h>",
    "SEXP C_running_mean(SEXP x, SEXP k) {",
    "  double s = 0; const double *p = REAL(x);",
    "  for (int r = 0; r < 4000; r++) for (R_xlen_t i = 0; i < XLENGTH(x); i++) s += p[i] * r;",
    "  return Rf_ScalarReal(s);",
    "}"), file.path(path, sc$stub))
  # a second, hand-written binding to the same symbol: compiled, but not a port
  ns <- bottleneck:::load_pkg(path)
  writeLines(c("spin <- function(x, k = 1L)", paste(deparse(body(ns$running_mean)), collapse = "\n")),
             file.path(path, "R", "spin.R"))
  dir.create(file.path(path, ".bottleneck"), showWarnings = FALSE)
  writeLines("x <- as.numeric(1:1e5); for (i in 1:3) spin(x)", file.path(path, ".bottleneck", "workload.R"))
  capture.output(res <- suppressMessages(bn_scan(path)))
  expect_true("spin" %in% vapply(res$compiled, `[[`, "", "fn"))
  expect_false("spin" %in% vapply(res$candidates, `[[`, "", "fn"))
  expect_true(any(grepl("## Already compiled", readLines(file.path(path, ".bottleneck", "SCAN.md")), fixed = TRUE)))
  expect_error(bn_port(path, "spin", backend = "c"), "only calls compiled code")
})

test_that("time in foreign calls made by package code is counted as compiled", {
  f <- tempfile()
  writeLines(c("sample.interval=10000",
               '".Call" "mixed" "main" ', '".Call" "mixed" "main" ',
               '"paste0" "mixed" "main" ', '".Call" "fft" "mixed" "main" '), f)
  r <- bottleneck:::rprof_reducible(f, c("mixed", "main"), base_fns = c("paste0", ".Call", "fft"))
  m <- r[r$fn == "mixed", ]
  expect_equal(m$compiled, 2L)
  expect_equal(m$base, 2L)    # paste0, and the .Call a base function makes
  cand <- list(fn = "mixed", share = 0.5, samples = 40, portability = 1, status = "new",
               blockers = list(), calls = 10, own_fraction = 0, base_fraction = 0.1,
               compiled_fraction = 0.9)
  res <- bottleneck:::add_recommendations(list(cand), NULL)$candidates[[1]]
  expect_equal(res$recommendation, "consider")
  expect_match(res$reason, "already in compiled code")
})

test_that("a ported function is done whatever its wrapper looks like", {
  cand <- list(fn = "f", share = 0.5, samples = 40, portability = 0, status = "verified",
               blockers = list(), calls = 10)
  expect_equal(bottleneck:::add_recommendations(list(cand), NULL)$candidates[[1]]$recommendation, "done")
})

test_that("the report skips folders that hold no port", {
  skip_on_cran()
  path <- local_fixture()
  dir.create(file.path(path, ".bottleneck", "candidates", "leftover", "calls"), recursive = TRUE)
  capture.output(out <- bn_report(path, end_to_end = FALSE))
  expect_false(any(grepl("leftover", readLines(out))))
})

test_that("the report names a workload inside the package by its relative path", {
  skip_on_cran()
  path <- local_fixture()
  dir.create(file.path(path, ".bottleneck", "candidates", "running_mean"), recursive = TRUE)
  writeLines("running_mean(1:10)", file.path(path, ".bottleneck", "workload.R"))
  write(jsonlite::toJSON(list(ported = TRUE, status = "pass", passed = 1, total = 1), auto_unbox = TRUE),
        file.path(path, ".bottleneck", "candidates", "running_mean", "verify.json"))
  capture.output(out <- bn_report(path, reps = 1))
  text <- paste(readLines(out), collapse = "\n")
  expect_match(text, "Workload (.bottleneck/workload.R)", fixed = TRUE)
  expect_false(grepl(normalizePath(path), text, fixed = TRUE))
})

test_that("recorded calls are reported with counts that add up", {
  expect_match(bottleneck:::recorded_summary("f", 4, 4, 0), "4 distinct calls to f \\(4 seen\\)")
  msg <- bottleneck:::recorded_summary("f", 19, 3, 16)
  expect_match(msg, "recorded 19 calls to f: 3 from outside \\(of 3 distinct seen\\) and 16")
})

test_that("a noisy slowdown does not inflate the hook cost", {
  overhead <- bottleneck:::hook_overhead
  expect_equal(overhead(3e-6, 0.06, 600), 3e-6)       # short run: noise
  expect_equal(overhead(3e-6, 2, 4e5), 5e-6)          # long run: believed
  expect_equal(overhead(3e-6, 2, 5000), 3e-6)         # few calls: the slowdown is not theirs
  expect_equal(overhead(3e-6, 10, 1e5), 12e-6)        # but only so far
  expect_equal(overhead(3e-6, -1, 100), 3e-6)
})

test_that("a hooked function is charged only what falls inside its own timing", {
  # 600 leaf calls of 30us each, 2us of hook inside the timing out of 25us
  expect_equal(bottleneck:::remove_hook_time(600 * 32e-6, 600, 600, 25e-6, 2e-6), 600 * 30e-6)
  # a caller of 100 hooked calls pays all of theirs
  expect_equal(bottleneck:::remove_hook_time(0.01, 101, 1, 25e-6, 2e-6), 0.01 - 100 * 25e-6 - 2e-6)
  cost <- bottleneck:::calibrate_overhead()
  expect_lt(cost$inner, cost$full / 2)
})
