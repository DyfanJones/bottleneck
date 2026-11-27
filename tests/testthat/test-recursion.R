# Recursive functions: the R original must never reach the port, and the evidence
# has to come from the inner calls as much as from the outer ones.

recursive_fixture <- function(env = parent.frame()) {
  path <- local_fixture(env)
  writeLines(c(
    "total <- function(node) {",
    "  if (is.list(node)) total_list(node) else sum(node)",
    "}",
    "total_list <- function(node) {",
    "  out <- 0",
    "  for (x in node) out <- out + total(x)",
    "  out",
    "}"
  ), file.path(path, "R", "tree.R"))
  dir.create(file.path(path, ".bottleneck"), showWarnings = FALSE)
  writeLines("total(list(a = 1, b = list(c = 2:4, d = list(5, list()))))",
             file.path(path, ".bottleneck", "workload.R"))
  path
}

# A "port" that is wrong everywhere, written in R so no compiler is needed.
break_port <- function(path) {
  rfile <- file.path(path, "R", "tree.R")
  src <- sub("^total <- function", ".total_r <- function", readLines(rfile))
  writeLines(c(src, "total <- function(node) -1"), rfile)
}

test_that("nested calls are recorded and list inputs get edge cases", {
  skip_on_cran()
  path <- recursive_fixture()
  suppressMessages(bn_record(path, "total"))
  cdir <- file.path(path, ".bottleneck", "candidates", "total")
  expect_gt(length(list.files(file.path(cdir, "calls"))), 3)
  labels <- vapply(bottleneck:::load_cases(file.path(cdir, "edge")), `[[`, "", "label")
  expect_true(any(grepl("first element NULL", labels)))
  expect_true(any(grepl("element 2, ", labels)))
})

test_that("originals run without the port, in benchmarks and generated tests", {
  skip_on_cran()
  path <- recursive_fixture()
  suppressMessages(bn_record(path, "total"))
  suppressMessages(bn_port(path, "total", backend = "c", scaffold = FALSE))
  break_port(path)
  ns <- bottleneck:::load_pkg(path)
  node <- list(1, list(2, 3))
  expect_equal(ns$.total_r(node), -2)    # in the namespace it reaches the port
  originals <- bottleneck:::isolated_originals(ns)
  expect_equal(originals$.total_r(node), 6)
  expect_equal(ns$total(node), -1)       # and the namespace is left alone

  test <- file.path(path, "tests", "testthat", "test-bottleneck-total.R")
  env <- new.env(parent = ns)
  old <- setwd(dirname(test)); on.exit(setwd(old))
  res <- as.data.frame(testthat::test_file(test, env = env, reporter = "silent",
                                           load_package = "none", stop_on_failure = FALSE))
  expect_gt(sum(res$failed) + sum(res$error), 0)
})

test_that("recursion counts as looping", {
  env <- new.env()
  env$total <- function(node) if (is.list(node)) helper(node) else node
  env$helper <- function(node) total(node[[1]])
  a <- bottleneck:::analyse_all(env, c("total", "helper"))
  expect_false(any(grepl("no R-level loops", bottleneck:::portability(a$total)$notes)))
})

test_that("time spent evaluating an argument is not charged to the receiver", {
  env <- new.env()
  env$outer_fn <- function(x) x
  env$inner_fn <- function(x) x
  env$main <- function(x) outer_fn(inner_fn(x))
  fns <- c("outer_fn", "inner_fn", "main")
  a <- bottleneck:::analyse_all(env, fns)
  edges <- data.frame(caller = "outer_fn", callee = "inner_fn", n = 5, time_s = 0.2, hooks = 5)
  lazy <- bottleneck:::lazy_argument_time(env, fns, a, edges)
  expect_equal(lazy$outer, "outer_fn")
  expect_equal(lazy$time_s, 0.2)
})

test_that("a helper called through a variable is judged on counted time", {
  env <- new.env()
  env$pick <- function(x) { f <- helper; f(x) }
  env$helper <- function(x) x
  a <- bottleneck:::analyse_all(env, c("pick", "helper"))
  expect_equal(a$pick$value_refs, "helper")
  cand <- list(fn = "helper", share = 0.4, calls = 100, portability = 1, status = "new",
               blockers = list(), samples = 0L, indirect = TRUE, time_counted_ms = 400)
  r <- bottleneck:::add_recommendations(list(cand), NULL)
  expect_equal(r$candidates[[1]]$recommendation, "port")
})

test_that("a failing part of a workload script is reported, not hidden", {
  skip_on_cran()
  path <- local_fixture()
  dir.create(file.path(path, ".bottleneck"), showWarnings = FALSE)
  writeLines(c("stop('broken block')", "ok <- running_mean(1:10)", "stopifnot(length(ok) == 10)"),
             file.path(path, ".bottleneck", "workload.R"))
  ns <- bottleneck:::load_pkg(path)
  errs <- bottleneck:::run_workload(path, ns, bottleneck:::resolve_workload(path))
  expect_length(errs, 1)
  expect_match(errs, "broken block")
})

test_that("mutually recursive functions are one target, entered from outside", {
  env <- new.env()
  env$parse <- function(x) if (is.list(x)) parse_list(x) else x
  env$parse_list <- function(x) lapply(x, parse)
  env$main <- function(x) parse(x)
  a <- bottleneck:::analyse_all(env, c("parse", "parse_list", "main"))
  group <- bottleneck:::recursion_group("parse_list", a)
  expect_setequal(group, c("parse", "parse_list"))
  expect_equal(bottleneck:::recursion_group("main", a), "main")
  edges <- data.frame(caller = c("main", "parse", "parse_list", "parse_list"),
                      callee = c("parse", "parse_list", "parse", "leaf"),
                      n = c(1, 4, 9, 2), time_s = 0.1, hooks = 1)
  timing <- data.frame(fn = c("parse", "parse_list"), share = c(0.5, 0.5))
  expect_equal(bottleneck:::group_entry(group, edges, timing), "parse")
  merged <- bottleneck:::merge_group_edges(edges, c(parse = "parse", parse_list = "parse"))
  expect_setequal(paste(merged$caller, merged$callee), c("main parse", "parse leaf"))
})
