# Lazy arguments, quiet divergences, loops cut short, stub argument names.

test_that("an argument is evaluated before the receiver's clock starts", {
  env <- new.env()
  env$inner_fn <- function(x) { Sys.sleep(0.05); x }
  env$outer_fn <- function(x, y) if (missing(y)) deparse(substitute(x)) else x + y
  env$main <- function() list(outer_fn(inner_fn(1)), outer_fn(inner_fn(1), 2), outer_fn(stop("late"), 1L))
  counter <- bottleneck:::new_counter()
  on.exit(bottleneck:::release_counter(counter))
  for (n in c("inner_fn", "outer_fn")) {
    f <- bottleneck:::counting_version(get(n, envir = env), n, counter)
    environment(f) <- env
    assign(n, f, envir = env)
  }
  counter$on <- TRUE
  environment(env$main) <- env
  res <- suppressWarnings(try(env$main(), silent = TRUE))
  expect_s3_class(res, "try-error")      # the failing argument still fails, in the function
  expect_match(conditionMessage(attr(res, "condition")), "late")
  res <- eval(quote(list(outer_fn(inner_fn(1)), outer_fn(inner_fn(1), 2))), env)
  expect_equal(res[[1]], "inner_fn(1)")  # substitute() and missing() see what they always did
  expect_equal(res[[2]], 3)
  for (i in 1:5) eval(quote(outer_fn(inner_fn(1))), env)     # past first-use costs
  tab <- bottleneck:::counter_table(counter)
  edges <- bottleneck:::counter_edges(counter)
  expect_lt(tab$incl_s[tab$fn == "outer_fn"], 0.5 * tab$incl_s[tab$fn == "inner_fn"])
  forced <- bottleneck:::counter_forced(counter, 0)
  expect_gt(forced[["outer_fn"]], 0.1)
  expect_false(any(edges$caller == "outer_fn" & edges$callee == "inner_fn"))
})

test_that("a workload loop that fails part way says where and how far", {
  f <- tempfile(fileext = ".R")
  writeLines(c("x <- 1", "for (i in 1:20) if (i == 3) stop('boom at three') else x <- x + i", "y <- 2"), f)
  env <- new.env()
  out <- bottleneck:::eval_each(f, env, label = "wl.R", shared = TRUE)
  expect_match(out, "wl.R: 1 error(s), first: boom at three", fixed = TRUE)
  expect_match(out, "expression 2 of 3", fixed = TRUE)
  expect_match(out, "stopped at iteration 3 of 20", fixed = TRUE)
  expect_match(out, "17 iteration(s) never ran", fixed = TRUE)
  expect_match(out, "own top-level expression")
  expect_equal(env$y, 2)           # the rest of the script still ran
})

test_that("a stub names the dots argument dots", {
  expect_equal(bottleneck:::safe_arg("...", "c"), "dots")
  expect_equal(bottleneck:::safe_arg("x", "c"), "x")
})

quiet_fixture <- function(env = parent.frame()) {
  path <- local_fixture(env)
  writeLines(c(
    ".scale_r <- function(x, k) {",
    "  if (any(x < 0)) stop('x must not be negative')",
    "  x * k",
    "}",
    "scale <- function(x, k) x * k"), file.path(path, "R", "scale.R"))
  dir.create(file.path(path, ".bottleneck"), showWarnings = FALSE)
  writeLines(c("scale(c(1, 2, 3), 2)", "scale(c(4, 5), 3)", "scale(c(0.5, 7, 9, 2), 1.5)"),
             file.path(path, ".bottleneck", "workload.R"))
  path
}

test_that("a port that accepts what the original rejects passes but is flagged", {
  skip_on_cran()
  path <- quiet_fixture()
  suppressMessages(bn_record(path, "scale", max_edge = 0))
  out <- capture.output(res <- bn_verify(path, "scale", fresh = FALSE, random = 500))
  expect_equal(res$status, "pass")
  expect_gt(res$quiet$count, 0)
  expect_lte(length(res$quiet$examples), 3)
  expect_true(nzchar(res$quiet$examples[[1]]$original_error))
  expect_true(file.exists(file.path(path, res$quiet$examples[[1]]$file)))
  expect_match(paste(out, collapse = "\n"), "QUIET DIVERGENCE")
  saved <- jsonlite::read_json(file.path(path, ".bottleneck", "candidates", "scale", "verify.json"))
  expect_gt(saved$quiet$count, 0)
  v <- bottleneck:::port_verdict(saved, list(median_speedup = 3, small_call_speedup = 2))
  expect_equal(v$verdict, "review")
  expect_match(paste(v$reasons, collapse = " "), "quiet divergence")
  # without it the same port would be a keep
  saved$quiet <- NULL
  saved$evidence$level <- "strong"
  expect_equal(bottleneck:::port_verdict(saved, list(median_speedup = 3, small_call_speedup = 2))$verdict, "keep")
})

test_that("unport removes a src/ that holds only build leftovers", {
  path <- local_fixture()
  unlink(file.path(path, "src"), recursive = TRUE)
  dir.create(file.path(path, "src"))
  file.create(file.path(path, "src", c("a.o", "slowpkg.so")))
  bottleneck:::remove_created_dirs(path, "f")
  expect_false(dir.exists(file.path(path, "src")))
  dir.create(file.path(path, "src"))
  file.create(file.path(path, "src", c("a.o", "a.c")))
  bottleneck:::remove_created_dirs(path, "f")
  expect_true(dir.exists(file.path(path, "src")))
})

test_that("a package's datasets changed in place by one run are put back for the next", {
  skip_on_cran()
  path <- local_fixture()
  ns <- bottleneck:::load_pkg(path)
  ld <- getNamespaceInfo(ns, "lazydata")
  assign("tbl", c(1, 2, 3), envir = ld)
  rm(list = intersect("slowpkg", ls(bottleneck:::data_snapshots)), envir = bottleneck:::data_snapshots)
  bottleneck:::restore_package_data(ns)      # first call: takes the copy
  ld$tbl[1] <- 99
  expect_equal(ld$tbl[1], 99)
  bottleneck:::restore_package_data(ns)
  expect_equal(ld$tbl, c(1, 2, 3))
})
