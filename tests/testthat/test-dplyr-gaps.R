# Found while running bottleneck on dplyr: results that cannot be judged,
# recordings that explode in size, other packages' time, hand-written
# registration, and differences that were forgotten between runs.

test_that("a port is inconclusive when the original never succeeded", {
  skip_on_cran()
  path <- local_fixture()
  writeLines(c("current <- function(x) get('value', envir = .state)", ".state <- new.env()"),
             file.path(path, "R", "state.R"))
  dir.create(file.path(path, ".bottleneck"), showWarnings = FALSE)
  # works inside the workload, fails when replayed on its own
  writeLines(c(".state$value <- 1", "current(1)", "rm('value', envir = .state)"),
             file.path(path, ".bottleneck", "workload.R"))
  expect_message(bn_record(path, "current"), "fails on every recorded call")
  writeLines(c(".current_r <- function(x) get('value', envir = .state)",
               "current <- function(x) stop('not implemented')", ".state <- new.env()"),
             file.path(path, "R", "state.R"))
  capture.output(res <- bn_verify(path, "current", fresh = FALSE, random = 0))
  expect_equal(res$status, "inconclusive")
  expect_equal(res$evidence$level, "weak")
  expect_equal(bottleneck:::port_verdict(res, NULL)$verdict, "not ready")
})

test_that("capturing a function does not drag the counter along with it", {
  counter <- bottleneck:::new_counter()
  on.exit(bottleneck:::release_counter(counter))
  plain <- function(x) x
  environment(plain) <- baseenv()                  # nothing else of ours to carry
  hooked <- bottleneck:::counting_version(plain, "hooked", counter)
  counter$captured$big <- stats::runif(1e6)        # 8 MB held by the counter
  expect_lt(length(serialize(hooked, NULL)), 1e5)
  counter$on <- TRUE
  hooked(1)
  expect_equal(counter$calls$hooked, 1)
  # restored from disk after the counter is gone: runs, records nothing
  saved <- unserialize(serialize(hooked, NULL))
  bottleneck:::release_counter(counter)
  expect_equal(saved(2), 2)
  expect_equal(counter$calls$hooked, 1)
})

test_that("the size of a closure counts what it carries", {
  make <- function() { big <- stats::runif(1e5); function() big }
  f <- make()
  expect_lt(as.numeric(utils::object.size(list(f))), 1e5)
  expect_gt(bottleneck:::captured_size(list(f)), 7e5)
  q <- y ~ x
  expect_true(bottleneck:::carries_environment(list(a = list(q))))
  expect_false(bottleneck:::carries_environment(list(a = 1:3, b = list("x"))))
})

test_that("calls carrying large environments are not captured, and recordings are ignored by git", {
  skip_on_cran()
  path <- local_fixture()
  writeLines("apply_it <- function(f, x) f(x)", file.path(path, "R", "apply.R"))
  dir.create(file.path(path, ".bottleneck"), showWarnings = FALSE)
  writeLines(c("local({ big <- runif(5e6); for (i in 1:6) apply_it(function(v) v + length(big), i) })"),
             file.path(path, ".bottleneck", "workload.R"))
  expect_error(suppressMessages(bn_record(path, "apply_it")), "too large to record")
  ignore <- readLines(file.path(path, ".bottleneck", ".gitignore"))
  expect_true("candidates/*/calls/" %in% ignore)
})

test_that("profiler frames of other packages' functions are not counted", {
  f <- tempfile()
  writeLines(c("sample.interval=10000",
               '"inner" "outer" ',            # the package's own call
               '"inner" "elsewhere" ',        # same name, never seen from here
               '"other::inner" "outer" ',     # written with another package's prefix
               '"shared" "x" '), f)
  edges <- data.frame(caller = c("<workload>", "outer"), callee = c("outer", "inner"))
  bottleneck:::own_frames(f, "mypkg", shared = c("inner", "shared"), fns = c("inner", "outer", "shared"), edges)
  out <- readLines(f)
  expect_equal(out[2], '"inner" "outer" ')
  expect_match(out[3], '"foreign:inner"', fixed = TRUE)
  expect_match(out[4], '"foreign:inner" "outer"', fixed = TRUE)
  expect_match(out[5], '"foreign:shared"', fixed = TRUE)
})

cpp_registration <- function(path, force_symbols = FALSE) {
  dir.create(file.path(path, "src"), showWarnings = FALSE)
  writeLines(c("#include <R.h>", "#include <Rinternals.h>", "#include <R_ext/Rdynload.h>",
               "static const R_CallMethodDef CallEntries[] = {", "  {NULL, NULL, 0}", "};",
               "extern \"C\" void R_init_slowpkg(DllInfo *info) {",
               "  R_registerRoutines(info, NULL, CallEntries, NULL, NULL);",
               "}"), file.path(path, "src", "init.cpp"))
  cat("useDynLib(slowpkg, .registration = TRUE)\n", file = file.path(path, "NAMESPACE"), append = TRUE)
}

test_that("a routine is added to hand-written registration in a C++ file, and removed again", {
  skip_on_cran()
  skip_if_not_installed("pkgbuild")
  skip_if_not(nzchar(Sys.which("g++")), "no C++ compiler")
  path <- local_fixture()
  cpp_registration(path)
  expect_equal(bn_backend(path)$backend, "c")
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  before <- readLines(file.path(path, "src", "init.cpp"))
  capture.output(sc <- bn_scaffold(path, "running_mean"))
  expect_equal(sc$build, "ok")
  expect_false(file.exists(file.path(path, "src", "init.c")))
  expect_true(any(grepl("extern \"C\" SEXP C_running_mean", readLines(file.path(path, "src", "init.cpp")), fixed = TRUE)))
  capture.output(v <- bn_verify(path, "running_mean", fresh = FALSE))
  expect_match(v$failures[[1]]$actual, "not implemented")     # the routine is reachable
  suppressMessages(bn_unport(path, "running_mean"))
  expect_identical(readLines(file.path(path, "src", "init.cpp")), before)
})

test_that("backends that would add a second registration change nothing", {
  skip_on_cran()
  path <- local_fixture()
  cpp_registration(path)
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  desc <- readLines(file.path(path, "DESCRIPTION"))
  src <- readLines(file.path(path, "R", "numeric.R"))
  for (b in c("cpp11", "rcpp")) {
    expect_error(bn_scaffold(path, "running_mean", backend = b), "by hand")
  }
  expect_identical(readLines(file.path(path, "DESCRIPTION")), desc)
  expect_identical(readLines(file.path(path, "R", "numeric.R")), src)
})

test_that("arguments too big to save still block a function that takes environments", {
  skip_on_cran()
  path <- local_fixture()
  writeLines(c("walk_env <- function(state, n) {",
               "  s <- 0",
               "  for (i in seq_len(n)) s <- s + length(state$big)",
               "  s",
               "}"), file.path(path, "R", "walkenv.R"))
  dir.create(file.path(path, ".bottleneck"), showWarnings = FALSE)
  # the first big calls are plain data; an environment only shows later
  writeLines(c("local({ state <- new.env(); state$big <- runif(5e5)",
               "  for (i in 1:5) walk_env(list(big = runif(5e5 + i)), 3e6)",
               "  for (i in 1:5) walk_env(state, 3e6) })"), file.path(path, ".bottleneck", "workload.R"))
  capture.output(res <- suppressMessages(bn_scan(path)))
  cand <- Filter(function(c) c$fn == "walk_env", res$candidates)[[1]]
  expect_equal(cand$portability, 0)
  expect_equal(cand$recommendation, "skip")
  expect_false(file.exists(file.path(path, ".bottleneck", "captured", "walk_env.rds")))
})

test_that("boundary values keep an argument's type", {
  case <- list(id = "call-0001", args = list(x = c(1.5, 2), n = 1L))
  variants <- bottleneck:::edge_variants(case)
  boundary <- Filter(function(v) grepl("n set to", v$label), variants)
  expect_length(boundary, 2)
  for (v in boundary) expect_type(v$args$n, "integer")
  set.seed(1)
  drawn <- vapply(1:200, function(i) {
    v <- bottleneck:::random_number(1L)
    stopifnot(is.integer(v))
    v
  }, 0L)
  expect_true(all(c(0L, -1L) %in% drawn))
  expect_gt(max(drawn), 50L)
})
