# Gaps found by the trial run on real packages (plans/trial-findings.md).

record_quietly <- function(path, fn) {
  suppressMessages(bn_record(path, fn, scale_factors = 2, max_elements = 2e4))
}

hashes <- function(path) {
  fs <- list.files(path, recursive = TRUE, all.files = TRUE)
  fs <- fs[!grepl("^\\.bottleneck/|\\.(o|so|dll|dylib)$", fs)]
  stats::setNames(unname(tools::md5sum(file.path(path, fs))), fs)
}

test_that("a DESCRIPTION ending in a blank line stays one record, and unport restores it", {
  skip_on_cran()
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  skip_if_not_installed("pkgbuild")
  path <- local_fixture()
  desc <- file.path(path, "DESCRIPTION")
  cat("\n", file = desc, append = TRUE)
  record_quietly(path, "running_mean")
  before <- hashes(path)

  suppressMessages(capture.output(bn_port(path, "running_mean", backend = "c")))
  expect_equal(nrow(read.dcf(desc)), 1L)
  suppressMessages(bn_unport(path, "running_mean"))
  expect_identical(hashes(path)[names(before)], before)
})

test_that("desc_add() also writes before trailing blank lines", {
  path <- local_fixture()
  desc <- file.path(path, "DESCRIPTION")
  cat("\n\n", file = desc, append = TRUE)
  desc_add(path, "LinkingTo", "Rcpp")
  expect_equal(nrow(read.dcf(desc)), 1L)
})

test_that("a scaffold that stops halfway can still be undone", {
  skip_on_cran()
  path <- local_fixture()
  record_quietly(path, "running_mean")
  before <- hashes(path)
  testthat::local_mocked_bindings(write_stub = function(...) stop("boom"))
  expect_error(suppressMessages(capture.output(bn_scaffold(path, "running_mean", backend = "c"))), "boom")
  suppressMessages(bn_unport(path, "running_mean"))
  expect_identical(hashes(path)[names(before)], before)
})

test_that("a source file of the package's own is not taken for the stub", {
  skip_on_cran()
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  skip_if_not_installed("pkgbuild")
  path <- local_fixture()
  dir.create(file.path(path, "src"))
  own <- c("#include <Rinternals.h>", "SEXP running_meanR(SEXP x) { return x; }")
  writeLines(own, file.path(path, "src", "running_mean.c"))
  record_quietly(path, "running_mean")
  before <- hashes(path)

  res <- NULL
  suppressMessages(capture.output(res <- bn_scaffold(path, "running_mean", backend = "c")))
  expect_equal(res$stub, "src/bn_running_mean.c")
  expect_equal(res$build, "ok")
  expect_identical(readLines(file.path(path, "src", "running_mean.c")), own)
  # running it again keeps to the same stub
  suppressMessages(capture.output(res <- bn_scaffold(path, "running_mean", backend = "c")))
  expect_equal(res$stub, "src/bn_running_mean.c")

  suppressMessages(bn_unport(path, "running_mean"))
  expect_identical(hashes(path)[names(before)], before)
})

test_that("stub names avoid a shared object file and the generated files", {
  path <- local_fixture()
  dir.create(file.path(path, "src"))
  file.create(file.path(path, "src", "topn.c"))
  expect_equal(basename(stub_path(path, "topn", "rcpp")), "bn_topn.cpp")
  expect_equal(basename(stub_path(path, "init", "c")), "bn_init.c")
})

test_that("a package routine with the wrapper's name stops the scaffold before any change", {
  path <- local_fixture()
  dir.create(file.path(path, "src"))
  writeLines(c("#include <Rinternals.h>", "SEXP C_running_mean(SEXP x) { return x; }"),
             file.path(path, "src", "other.c"))
  record_quietly(path, "running_mean")
  before <- hashes(path)
  expect_error(bn_scaffold(path, "running_mean", backend = "c"), "src/other.c already defines")
  expect_identical(hashes(path), before)
})

test_that("looping inside apply() counts as removable time", {
  prof <- tempfile()
  writeLines(c("sample.interval=10000",
               '"apply" "entropy" ', '"FUN" "apply" "entropy" ', '"sort" "FUN" "apply" "entropy" ',
               '"unlist" "apply" "entropy" '), prof)
  r <- rprof_reducible(prof, "entropy")
  expect_equal(c(r$on_stack, r$loop, r$loop_fun), c(4L, 1L, 1L))
  # the loop itself is not also listed as a base call to be judged by its length
  expect_setequal(attr(r, "base_leaves")$leaf, c("sort", "apply"))  # unlist is part of the apply call
})

test_that("base calls of middling length give 'consider', not 'too small'", {
  cand <- list(fn = "f", share = 0.9, calls = 1, portability = 1, blockers = list(), status = "new",
               samples = 100, own_fraction = 0, base_fraction = 1, base_small_fraction = 0,
               base_maybe_fraction = 0.9, compiled_fraction = 0)
  out <- add_recommendations(list(cand), NULL)$candidates[[1]]
  expect_equal(out$recommendation, "consider")
  expect_gt(out$ceiling, 2)
  cand$base_maybe_fraction <- 0
  expect_equal(add_recommendations(list(cand), NULL)$candidates[[1]]$recommendation, "skip")
})

test_that("functions passed to apply() and friends are checked like calls", {
  blocked <- function(f) vapply(analyse_function(f, "g", "g")$blockers, `[[`, "", "category")
  expect_true("dispatch" %in% blocked(function(l) unlist(lapply(l[-1], all.equal, l[[1]]))))
  expect_true("io" %in% blocked(function(paths) sapply(paths, readLines)))
  expect_length(blocked(function(x) sapply(x, length)), 0)
  # a formal that shares a blocked function's name is the caller's own
  expect_equal(blocked(function(x, file) sapply(x, file)), character())
})

test_that("end-to-end timing does not charge warm-up to the originals", {
  path <- local_fixture()
  ns <- suppressMessages(load_pkg(path))
  calls <- 0
  run <- function() { calls <<- calls + 1; if (calls <= 2) Sys.sleep(0.3) }
  t <- time_before_after(ns, run, reps = 3)
  expect_equal(calls, 8)
  expect_lt(t$before, 0.1)
})

test_that("a hand-written registration means a C port, even with LinkingTo: Rcpp", {
  path <- local_fixture()
  cat("LinkingTo: Rcpp\n", file = file.path(path, "DESCRIPTION"), append = TRUE)
  expect_equal(detect_backend(path), "rcpp")
  dir.create(file.path(path, "src"))
  writeLines("void R_init_slowpkg(DllInfo *dll) {}", file.path(path, "src", "ExportSymbols.c"))
  expect_equal(detect_backend(path), "c")
})

test_that("a difference below printing precision is shown in full", {
  d <- value_diff(-4.005605e-08, -4.005596e-08)
  expect_match(d[1], "expected -4.005605.*, actual -4.00559.*relative difference")
})

test_that("an argument no recorded call passed says so in the stub", {
  expect_equal(arg_comment(list(name = "r", types = list(), default = "0.2 * sd(ts)"), "other"),
               "r: not passed by any recorded call, default 0.2 * sd(ts)")
})

test_that("a package with plain test scripts gets a plain equivalence script", {
  skip_on_cran()
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  skip_if_not_installed("pkgbuild")
  path <- local_fixture()
  unlink(file.path(path, "tests", "testthat"), recursive = TRUE)
  writeLines("library(slowpkg); running_mean(c(1, 2, 3, 4, 5), 2L)", file.path(path, "tests", "mean.R"))
  record_quietly(path, "running_mean")
  before <- hashes(path)

  suppressMessages(capture.output(bn_port(path, "running_mean", backend = "c")))
  script <- file.path(path, "tests", "test-bottleneck-running_mean.R")
  expect_true(file.exists(script))
  expect_false(dir.exists(file.path(path, "tests", "testthat")))
  expect_false(any(grepl("expect_", readLines(script))))
  expect_equal(basename(test_scripts(path)), "mean.R")          # not part of the workload

  # installed, it fails on the unimplemented stub, as R CMD check would
  lib <- tempfile("lib")
  dir.create(lib)
  withr::defer(unlink(lib, recursive = TRUE))
  system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-test-load", "-l", lib, shQuote(path)),
          stdout = FALSE, stderr = FALSE)
  withr::local_envvar(R_LIBS = paste(c(lib, .libPaths()), collapse = .Platform$path.sep))
  withr::local_dir(file.path(path, "tests"))
  status <- system2(file.path(R.home("bin"), "Rscript"), "test-bottleneck-running_mean.R",
                    stdout = FALSE, stderr = FALSE)
  expect_false(status == 0)

  suppressMessages(bn_unport(path, "running_mean"))
  unlink(file.path(path, "src"), recursive = TRUE)
  expect_identical(hashes(path)[names(before)], before)
  expect_false(dir.exists(file.path(path, "tests", "bottleneck")))
})

test_that("a detected backend is not written to DESCRIPTION", {
  skip_on_cran()
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  skip_if_not_installed("pkgbuild")
  path <- local_fixture()
  dir.create(file.path(path, "src"))
  writeLines("static int unused_in_slowpkg = 0;", file.path(path, "src", "util.c"))
  record_quietly(path, "running_mean")
  suppressMessages(capture.output(bn_port(path, "running_mean")))
  expect_equal(desc_get(path, "Config/bottleneck/backend"), "")
})
