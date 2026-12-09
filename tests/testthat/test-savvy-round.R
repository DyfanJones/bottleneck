# testthat tidies _snaps as it goes; running a package's tests as the workload
# must not.
test_that("running the tests as the workload leaves the snapshots alone", {
  skip_on_cran()
  path <- local_fixture()
  tests <- file.path(path, "tests", "testthat")
  snaps <- file.path(tests, "_snaps", "kept")
  dir.create(snaps, recursive = TRUE)
  writeLines("<svg/>", file.path(snaps, "picture.svg"))
  writeLines(c(
    "test_that(\"skipped before its snapshot\", {",
    "  skip(\"not here\")",
    "  expect_snapshot_file(\"nowhere\", \"picture.svg\")",
    "})",
    "test_that(\"writes a new snapshot\", {",
    "  local_edition(3)",
    "  expect_snapshot(cat(\"new\"))",
    "})"
  ), file.path(tests, "test-kept.R"))
  all_files <- function() list.files(file.path(tests, "_snaps"), recursive = TRUE)
  withr::local_envvar(CI = "false")

  bottleneck:::run_tests(path, new.env(parent = globalenv()))

  expect_identical(all_files(), "kept/picture.svg")
  expect_identical(readLines(file.path(snaps, "picture.svg")), "<svg/>")
})

# Found on the same package (string2path): the savvy R wrapper returns normally
# when savvy-cli fails, so a failed update looked like a successful one.
test_that("a failing savvy-cli stops with its output", {
  skip_if(!nzchar(Sys.which("savvy-cli")), "needs savvy-cli")
  dir <- withr::local_tempdir()
  writeLines("Package: bad", file.path(dir, "DESCRIPTION"))
  expect_error(bottleneck:::run_savvy("update", dir), "savvy-cli update failed")
})

test_that("losing a custom error class is reported and caps the verdict", {
  err <- function(class) list(error = list(message = "no", class = c(class, "error", "condition")))
  cmp <- bottleneck:::compare_outcome(err("rlang_error"), err("simpleError"), 1e-9)
  expect_true(cmp$ok)
  expect_identical(cmp$lost_class, "rlang_error")
  # a compiled error with its own classes loses nothing a plain stop() had
  expect_length(bottleneck:::compare_outcome(err("simpleError"), err("Rcpp::exception"), 1e-9)$lost_class, 0)

  verdict <- bottleneck:::port_verdict(
    list(status = "pass", evidence = list(level = "strong"),
         lost_error_class = list(count = 4L, classes = list("rlang_error"))),
    list(median_speedup = 10, small_call_speedup = 5), NULL)
  expect_identical(verdict$verdict, "review")
  expect_match(paste(verdict$reasons, collapse = " "), "rlang_error")
})

test_that("random testing passes factors where strings were recorded", {
  pool <- bottleneck:::random_pool(list(list("bold")))
  set.seed(1)
  made <- replicate(300, bottleneck:::random_change("bold", pool), simplify = FALSE)
  expect_true(any(vapply(made, is.factor, logical(1))))
})

test_that("the brief shows the package constants a function reads", {
  ns <- new.env()
  ns$WEIGHTS <- c("thin", "bold")
  ns$helper <- identity
  f <- function(x) helper(match(x, WEIGHTS))
  out <- bottleneck:::package_values_section(ns, list(f))
  expect_true('WEIGHTS <- c("thin", "bold")' %in% out)
  expect_false(any(grepl("^helper <-", out)))
  expect_null(bottleneck:::package_values_section(ns, list(function(x) x)))
})

test_that("editing a package file keeps its line endings", {
  f <- withr::local_tempfile()
  bytes <- function() readChar(f, file.size(f), useBytes = TRUE)
  writeBin(charToRaw("a\r\nb\r\n"), f)
  bottleneck:::write_lines(c(readLines(f), "c"), f)
  expect_identical(bytes(), "a\r\nb\r\nc\r\n")
  writeBin(charToRaw("a\nb"), f)          # no newline at the end
  bottleneck:::write_lines(readLines(f, warn = FALSE), f)
  expect_identical(bytes(), "a\nb")
  unlink(f)
  bottleneck:::write_lines("new", f)
  expect_identical(bytes(), "new\n")
})

test_that("porting and unporting a CRLF package changes no line endings", {
  skip_on_cran()
  skip_if(!nzchar(Sys.which("gcc")), "needs a C compiler")
  path <- local_fixture()
  files <- c("DESCRIPTION", "NAMESPACE", list.files(file.path(path, "R"), full.names = FALSE))
  files <- c(files[1:2], file.path("R", files[-(1:2)]))
  writeLines(c(".Rhistory"), file.path(path, ".gitignore"))
  files <- c(files, ".gitignore")
  for (f in file.path(path, files)) writeBin(charToRaw(paste0(readLines(f), "\r\n", collapse = "")), f)
  read <- function() lapply(file.path(path, files), function(f) readBin(f, "raw", file.size(f)))
  before <- read()
  suppressMessages({
    bn_port(path, "running_mean", backend = "c", workload = quote(running_mean(c(1, 2, 3, 4), 2L)))
    bn_unport(path, "running_mean")
  })
  expect_identical(read(), before)
  expect_false(dir.exists(file.path(path, "tests", "testthat", "fixtures")))
})
