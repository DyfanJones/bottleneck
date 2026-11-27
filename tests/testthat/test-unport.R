# Files that a scaffold may change, by content, ignoring build products.
tree_hashes <- function(path) {
  fs <- list.files(path, recursive = TRUE, all.files = TRUE, full.names = FALSE)
  fs <- fs[!grepl("^\\.bottleneck/|\\.(o|so|dll|dylib)$|(^|/)target/|(^|/)Cargo\\.lock$|^tests/testthat/_snaps/", fs)]
  stats::setNames(unname(tools::md5sum(file.path(path, fs))), fs)
}

skip_unless_compiler <- function(backend) {
  skip_on_cran()
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  skip_if_not_installed("pkgbuild")
  if (backend == "cpp11") { skip_if_not_installed("cpp11"); skip_if_not_installed("decor") }
  if (backend == "rcpp") skip_if_not_installed("Rcpp")
}

for (backend in c("c", "rcpp", "cpp11")) {
  local({
    b <- backend
    test_that(paste0("bn_unport puts the package back exactly as it was (", b, ")"), {
      skip_unless_compiler(b)
      path <- local_fixture()
      suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
      before <- tree_hashes(path)
      suppressMessages(capture.output(bn_port(path, "running_mean", backend = b)))
      expect_false(identical(tree_hashes(path), before))                       # the port changed things
      expect_true(file.exists(file.path(path, "tests", "testthat", "test-bottleneck-running_mean.R")))

      suppressMessages(bn_unport(path, "running_mean"))
      after <- tree_hashes(path)
      expect_identical(after, before)
      expect_equal(candidate_status(path, "running_mean"), "pending")
      expect_true(dir.exists(file.path(path, ".bottleneck", "candidates", "running_mean", "calls")))  # recordings kept
      # and the original function works again, with no wrapper left
      ns <- suppressMessages(load_pkg(path))
      expect_false(exists(".running_mean_r", envir = ns, inherits = FALSE))
      expect_equal(ns$running_mean(c(1, 2, 3, 4), 2L), c(NA, 1.5, 2.5, 3.5))
    })
  })
}

test_that("bn_unport keeps what a later port shares, and removes it with the last one", {
  skip_unless_compiler("c")
  path <- local_fixture()
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  suppressMessages(bn_record(path, "count_words", scale_factors = 2, max_elements = 2e4))
  before <- tree_hashes(path)
  suppressMessages(capture.output(bn_port(path, "running_mean", backend = "c")))
  suppressMessages(capture.output(bn_port(path, "count_words", backend = "c")))

  # undo the FIRST port while the second is in place
  suppressMessages(bn_unport(path, "running_mean"))
  expect_true(any(grepl("useDynLib", readLines(file.path(path, "NAMESPACE")))))   # still needed by count_words
  init <- readLines(file.path(path, "src", "init.c"))
  expect_true(any(grepl("C_count_words", init)))
  expect_false(any(grepl("C_running_mean", init)))
  ns <- suppressMessages(load_pkg(path))
  expect_true(exists(".count_words_r", envir = ns, inherits = FALSE))               # second port intact
  expect_false(exists(".running_mean_r", envir = ns, inherits = FALSE))

  suppressMessages(bn_unport(path, "count_words"))
  expect_identical(tree_hashes(path), before)                                       # nothing left behind
})

test_that("bn_unport keeps the native code you wrote and refuses a hand-edited wrapper", {
  skip_unless_compiler("c")
  path <- local_fixture()
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  suppressMessages(capture.output(bn_port(path, "running_mean", backend = "c")))
  stub <- file.path(path, "src", "running_mean.c")
  writeLines(c(readLines(stub), "// my implementation notes"), stub)

  rfile <- file.path(path, "R", "numeric.R")
  good <- readLines(rfile)
  writeLines(good[!grepl("^# Original R implementation", good)], rfile)
  expect_error(suppressMessages(bn_unport(path, "running_mean")), "wrapper")
  expect_true(file.exists(stub))                                                    # nothing was touched

  writeLines(good, rfile)
  suppressMessages(bn_unport(path, "running_mean"))
  saved <- file.path(path, ".bottleneck", "candidates", "running_mean", "unported", "running_mean.c")
  expect_true(any(grepl("my implementation notes", readLines(saved))))
  expect_false(file.exists(stub))
})

test_that("bn_unport on something never scaffolded says so", {
  path <- local_fixture()
  expect_error(bn_unport(path, "running_mean"), "nothing to undo")
})

test_that("bn_unport removes only its own entries from a package's own init.c", {
  skip_unless_compiler("c")
  path <- local_fixture()
  dir.create(file.path(path, "src"))
  writeLines(c("#include <R.h>", "#include <Rinternals.h>",
               "SEXP existing_double(SEXP x) { return Rf_ScalarReal(2 * Rf_asReal(x)); }"),
             file.path(path, "src", "existing.c"))
  writeLines(c("#include <R.h>", "#include <Rinternals.h>", "#include <R_ext/Rdynload.h>",
               "extern SEXP existing_double(SEXP);", "",
               "static const", "R_CallMethodDef callMethods[] = {",
               "  {\"existing_double\", (DL_FUNC) &existing_double, 1},",
               "  {NULL, NULL, 0}", "};", "",
               "void R_init_slowpkg(DllInfo *info) {",
               "  R_registerRoutines(info, NULL, callMethods, NULL, NULL);",
               "  R_useDynamicSymbols(info, FALSE);", "}"),
             file.path(path, "src", "init.c"))
  writeLines(c(readLines(file.path(path, "NAMESPACE")), "useDynLib(slowpkg)"), file.path(path, "NAMESPACE"))
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  before <- tree_hashes(path)
  suppressMessages(capture.output(bn_port(path, "running_mean", backend = "c")))
  expect_true(any(grepl("C_running_mean", readLines(file.path(path, "src", "init.c")))))
  suppressMessages(bn_unport(path, "running_mean"))
  expect_identical(tree_hashes(path), before)          # their init.c is byte for byte what it was
})

for (backend in c("extendr", "savvy")) {
  local({
    b <- backend
    test_that(paste0("bn_unport restores the R source and removes the module (", b, ")"), {
      skip_unless_compiler("c")
      skip_if_not(identical(Sys.getenv("BN_TEST_RUST"), "true"), "set BN_TEST_RUST=true (needs cargo and network)")
      skip_if_not(nzchar(Sys.which("cargo")), "no cargo")
      skip_if_not_installed(if (b == "extendr") "rextendr" else "savvy")
      path <- local_fixture()
      suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
      rsrc <- readLines(file.path(path, "R", "numeric.R"))
      suppressMessages(capture.output(bn_port(path, "running_mean", backend = b)))
      lib <- file.path(path, "src", "rust", "src", "lib.rs")
      expect_true(any(grepl("mod running_mean;", readLines(lib), fixed = TRUE)))
      suppressMessages(capture.output(bn_unport(path, "running_mean")))
      expect_identical(readLines(file.path(path, "R", "numeric.R")), rsrc)
      expect_false(file.exists(file.path(path, "src", "rust", "src", "running_mean.rs")))
      expect_false(any(grepl("running_mean", readLines(lib), fixed = TRUE)))
      expect_true(dir.exists(file.path(path, "src", "rust")))        # the crate stays
      ns <- suppressMessages(load_pkg(path))
      expect_equal(ns$running_mean(c(1, 2, 3, 4), 2L), c(NA, 1.5, 2.5, 3.5))
    })
  })
}

test_that("the verdict says keep, review, revert or not ready, with reasons", {
  ok <- list(status = "pass", failed = 0, total = 50, evidence = list(level = "strong"))
  fast <- list(median_speedup = 20, small_call_speedup = 3)
  expect_equal(port_verdict(ok, fast)$verdict, "keep")
  expect_equal(port_verdict(NULL, fast)$verdict, "not ready")
  expect_equal(port_verdict(list(status = "fail", failed = 2, total = 50), fast)$verdict, "not ready")
  expect_equal(port_verdict(ok, list(median_speedup = 1.03, small_call_speedup = 1))$verdict, "revert")
  expect_equal(port_verdict(ok, list(median_speedup = 1.3, small_call_speedup = 1))$verdict, "review")
  slow_tiny <- port_verdict(ok, list(median_speedup = 20, small_call_speedup = 0.4))
  expect_equal(slow_tiny$verdict, "review"); expect_match(slow_tiny$reasons[1], "tiny inputs")
  weak <- ok; weak$evidence$level <- "weak"
  expect_equal(port_verdict(weak, fast)$verdict, "review")
})

test_that("bn_verdict reads the saved results of ported functions only", {
  skip_unless_compiler("c")
  path <- local_fixture()
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  expect_output(bn_verdict(path), "No ports in place")
  suppressMessages(capture.output(bn_port(path, "running_mean", backend = "c")))
  expect_output(bn_verdict(path), "not ready")
  suppressMessages(bn_unport(path, "running_mean"))
  expect_output(bn_verdict(path), "No ports in place")
})

test_that("a recursive original recurses into itself, and unport points it back", {
  x <- c("f <- function(n) {", "  # f is recursive", "  if (n < 2) return(n) # f(1)",
         "  \"f(\" ; f(n - 1) + sapply(1, f)", "}", "g <- function() f(2)")
  y <- bottleneck:::swap_symbol(c(".f_r <- function(n) {", x[-1]), "f", ".f_r")
  expect_equal(y[4], "  \"f(\" ; .f_r(n - 1) + sapply(1, .f_r)")   # code only: strings and comments stay
  expect_equal(y[2:3], x[2:3])
  expect_equal(y[6], x[6])                                         # the second expression is not touched
  # whole round trip through the wrapper
  wrapped <- c("f <- function(n) {", "  .Call(C_f, n)", "}", "",
               "# Original R implementation. bottleneck uses it as the reference for",
               "# bn_verify() and bn_bench().",
               "# Keep it unchanged.", y[1:5], "", y[6])
  back <- bottleneck:::reverse_wrapper(wrapped, "f")
  expect_equal(back, c(x[1:5], "", x[6]))
})
