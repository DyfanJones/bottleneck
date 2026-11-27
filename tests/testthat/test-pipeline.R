test_that("scan finds the loop caller and excludes unportable functions", {
  skip_on_cran()
  path <- local_fixture()
  res <- suppressMessages(bn_scan(path))
  fns <- vapply(res$candidates, `[[`, "", "fn")
  expect_true(all(c("running_mean", "count_words") %in% fns))
  expect_false("tokenize_line" %in% fns)
  cw <- res$candidates[[which(fns == "count_words")]]
  expect_true("tokenize_line" %in% cw$hot_functions)
  expect_true(file.exists(file.path(path, ".bottleneck", "scan.json")))
})

test_that("record, port and verify produce agent-readable output", {
  skip_on_cran()
  path <- local_fixture()
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 5e4))
  suppressMessages(bn_port(path, "running_mean", backend = "c", scaffold = FALSE))
  cdir <- file.path(path, ".bottleneck", "candidates", "running_mean")
  for (f in c("TASK.md", "signature.json", "calls", "edge", "scale")) {
    expect_true(file.exists(file.path(cdir, f)), label = f)
  }
  expect_true(file.exists(file.path(path, ".bottleneck", "CONTEXT.md")))
  expect_true(file.exists(file.path(path, "tests", "testthat", "test-bottleneck-running_mean.R")))
  sig <- jsonlite::read_json(file.path(cdir, "signature.json"))
  expect_equal(sig$returns$length_relation, "same length as x")

  # Not ported yet: compares the original with itself.
  v <- suppressMessages(capture.output(res <- bn_verify(path, "running_mean", fresh = FALSE)))
  expect_equal(res$status, "not_ported")

  # A wrong "port" (pure R, to avoid needing a compiler) must fail with a diff.
  rfile <- file.path(path, "R", "numeric.R")
  src <- readLines(rfile)
  src <- sub("^running_mean <- function", ".running_mean_r <- function", src)
  writeLines(c(src, "running_mean <- function(x, k = 3L) {",
               "  as.numeric(stats::filter(x, rep(1 / k, k), sides = 1)) * 1.001",
               "}"), rfile)
  capture.output(res <- bn_verify(path, "running_mean", fresh = FALSE))
  expect_equal(res$status, "fail")
  expect_true(length(res$failures[[1]]$diff) > 0)
})

test_that("generated tests don't hide a package's plain tests/*.R scripts", {
  path <- local_fixture()
  unlink(file.path(path, "tests"), recursive = TRUE)
  dir.create(file.path(path, "tests"))
  writeLines("running_mean(1:10)", file.path(path, "tests", "basic.R"))
  expect_equal(bottleneck:::resolve_workload(path)$type, "test_scripts")
  dir.create(file.path(path, "tests", "testthat"))
  writeLines("test_that('x', expect_true(TRUE))",
             file.path(path, "tests", "testthat", "test-bottleneck-running_mean.R"))
  expect_equal(bottleneck:::resolve_workload(path)$type, "test_scripts")
  writeLines("test_that('x', expect_true(TRUE))", file.path(path, "tests", "testthat", "test-real.R"))
  expect_equal(bottleneck:::resolve_workload(path)$type, "tests")
})

test_that("native code is built in release mode and rebuilt if built elsewhere", {
  skip_on_cran()
  skip_if_not_installed("pkgbuild")
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  path <- local_fixture()
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  invisible(capture.output(bn_scaffold(path, "running_mean", backend = "c")))
  marker <- file.path(path, ".bottleneck", "build-mode")
  expect_true(file.exists(marker))
  expect_match(readLines(marker), "^release:")
  # a library rebuilt elsewhere (here: touched) is rebuilt on the next load
  so <- list.files(file.path(path, "src"), pattern = "\\.so$", full.names = TRUE)
  Sys.setFileTime(so, Sys.time() + 5)
  before <- readLines(marker)
  bottleneck:::load_pkg(path)
  expect_false(identical(readLines(marker), before))
})

test_that("TASK.md says who calls the function, from the workload and from the source", {
  skip_on_cran()
  path <- local_fixture()
  suppressMessages(bn_scan(path))
  suppressMessages(bn_port(path, "tokenize_line", backend = "c", scaffold = FALSE))
  task <- paste(readLines(file.path(path, ".bottleneck", "candidates", "tokenize_line", "TASK.md")), collapse = "\n")
  expect_match(task, "## Called by", fixed = TRUE)
  expect_match(task, "`count_words`", fixed = TRUE)
  expect_match(task, "it loops over `tokenize_line`", fixed = TRUE)
  expect_match(task, "better port target", fixed = TRUE)
})

test_that("tiny-input benchmark cases are only genuinely tiny recorded calls", {
  skip_on_cran()
  path <- local_fixture()
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  # A working pure-R "port", so no compiler is needed.
  rfile <- file.path(path, "R", "numeric.R")
  src <- sub("^running_mean <- function", ".running_mean_r <- function", readLines(rfile))
  writeLines(c(src, "running_mean <- function(x, k = 3L) {",
               "  as.numeric(stats::filter(x, rep(1 / k, k), sides = 1))",
               "}"), rfile)
  capture.output(res <- suppressWarnings(bn_bench(path, "running_mean", fresh = FALSE, min_time = 0.05)))
  kinds <- vapply(res$cases, `[[`, "", "kind")
  small <- res$cases[kinds == "small"]
  expect_true(length(small) >= 1)
  # every case labelled small is really small (a few elements), never a 20,000-element input
  for (r in small) expect_false(grepl("20,000", r$input, fixed = TRUE))
  expect_true("small_call_speedup" %in% names(res))
})

test_that("recommendations rank by share, skip blocked and noisy rows, and remove overlap", {
  mk <- function(fn, share, samples = 20, port = 1, calls = 100, status = "new", blockers = list()) {
    list(fn = fn, share = share, samples = samples, portability = port, calls = calls,
         status = status, blockers = blockers)
  }
  cands <- list(mk("primes", 0.50, calls = 200), mk("isprime", 0.06, calls = 1),
                mk("tiny", 0.01), mk("noisy", 0.08, samples = 1),
                mk("blocked", 0.10, port = 0, blockers = list(list(category = "io", reason = "cat"))),
                mk("small", 0.03), mk("done", 0.20, status = "verified"))
  # isprime calls primes 100 of primes' 200 calls
  edges <- data.frame(caller = "isprime", callee = "primes", n = 100)
  r <- bottleneck:::add_recommendations(cands, edges)
  rec <- stats::setNames(vapply(r$candidates, `[[`, "", "recommendation"),
                         vapply(r$candidates, `[[`, "", "fn"))
  expect_equal(rec[["primes"]], "port")
  expect_equal(rec[["blocked"]], "skip")
  expect_equal(rec[["noisy"]], "skip")
  expect_equal(rec[["tiny"]], "skip")
  expect_equal(rec[["small"]], "consider")
  expect_equal(rec[["done"]], "done")
  # isprime's 6% includes half of primes' 50%: after removing it, nothing is left
  expect_equal(rec[["isprime"]], "skip")
  expect_equal(r$selected, "primes")
  expect_equal(r$ceiling, 2)    # 1 / (1 - 0.5)
  reasons <- vapply(r$candidates, `[[`, "", "reason")
  expect_match(reasons[rec == "skip" & names(rec) == "blocked"], "io")
})

test_that("scan writes SCAN.md, timing sources, history, and bn_port() plans without acting", {
  skip_on_cran()
  path <- local_fixture()
  res <- suppressMessages(capture.output(sc <- bn_scan(path)))
  expect_true(file.exists(file.path(path, ".bottleneck", "SCAN.md")))
  expect_length(list.files(file.path(path, ".bottleneck", "history"), pattern = "^scan-"), 1)
  c1 <- sc$candidates[[1]]
  for (f in c("time_profiler_ms", "time_counted_ms", "time_source", "adjusted_share",
              "removable_share", "recommendation", "reason", "rank")) expect_true(f %in% names(c1), info = f)
  # blocked or noisy rows have no ceiling; at least the others do
  has_ceiling <- vapply(sc$candidates, function(c) !is.null(c$ceiling), logical(1))
  blocked <- vapply(sc$candidates, function(c) c$portability == 0 || (c$samples %||% 0) < 3, logical(1))
  expect_true(all(has_ceiling[!blocked]))
  expect_true(!any(has_ceiling[blocked & vapply(sc$candidates, function(c) c$portability == 0, logical(1))]))
  expect_match(paste(readLines(file.path(path, ".bottleneck", "SCAN.md")), collapse = "\n"),
               "How these numbers are calculated", fixed = TRUE)

  # force a recommendation so the plan has something to show
  js <- jsonlite::read_json(file.path(path, ".bottleneck", "scan.json"))
  js$candidates[[1]]$recommendation <- "port"
  jsonlite::write_json(js, file.path(path, ".bottleneck", "scan.json"), auto_unbox = TRUE)
  before <- readLines(file.path(path, "R", "numeric.R"))
  out <- capture.output(chosen <- bn_port(path, backend = "c"))
  expect_true(length(chosen) >= 1)
  expect_match(paste(out, collapse = "\n"), "Nothing was changed")
  expect_identical(readLines(file.path(path, "R", "numeric.R")), before)
  expect_false(dir.exists(file.path(path, ".bottleneck", "candidates")))
  expect_error(bn_port(tempdir(), backend = "c"), "No scan to choose from")
})

test_that("overlap uses time spent inside a callee, not how many calls it got", {
  mk <- function(fn, share, ms, calls) list(fn = fn, share = share, samples = 20, portability = 1,
                                          calls = calls, status = "new", blockers = list(),
                                          time_counted_ms = ms)
  # `caller` makes 1 of the callee's 100 calls, but that one call is almost all
  # of the callee's time: counting calls would barely subtract anything.
  cands <- list(mk("callee", 0.50, 500, 100), mk("caller", 0.30, 300, 1))
  edges <- data.frame(caller = "caller", callee = "callee", n = 1, time_s = 0.45)
  r <- bottleneck:::add_recommendations(cands, edges)
  adj <- stats::setNames(vapply(r$candidates, `[[`, 0, "adjusted_share"), c("callee", "caller"))
  # caller's 30% contains 0.5 * (0.45 / 0.5) = 45% of callee's time: nothing left
  expect_equal(adj[["caller"]], 0)
  # and with call counts alone (no time column) it would have kept almost all of it
  r2 <- bottleneck:::add_recommendations(cands, edges[, c("caller", "callee", "n")])
  expect_gt(r2$candidates[[2]]$adjusted_share, 0.25)
})

test_that("the counter records inclusive time per caller -> callee edge", {
  counter <- bottleneck:::new_counter()
  inner <- bottleneck:::counting_version(function() { Sys.sleep(0.02); invisible() }, "inner", counter)
  outer <- bottleneck:::counting_version(function() { inner(); inner(); invisible() }, "outer", counter)
  environment(outer) <- list2env(list(inner = inner), parent = baseenv())
  outer()
  e <- bottleneck:::counter_edges(counter)
  row <- e[e$caller == "outer" & e$callee == "inner", ]
  expect_equal(row$n, 2)
  expect_gt(row$time_s, 0.03)
})

test_that("a function that mostly waits on a user callback is skipped, one with its own loop is not", {
  mk <- function(fn, own, base = 0) list(fn = fn, share = 0.3, samples = 30, portability = 0.5, calls = 5,
                              status = "new", own_fraction = own, base_fraction = base,
                              blockers = list(list(category = "callback", reason = "f")))
  r <- bottleneck:::add_recommendations(list(mk("waits", 0.05), mk("loops", 0.9)), NULL)
  rec <- stats::setNames(vapply(r$candidates, `[[`, "", "recommendation"), c("waits", "loops"))
  expect_equal(rec[["waits"]], "skip")
  expect_equal(rec[["loops"]], "port")
  expect_null(r$candidates[[1]]$ceiling)                 # no misleading 1.00x for a skipped row
  # a function that calls user code is scaled by its own + base share: 0.3 * 0.9
  expect_equal(r$candidates[[2]]$removable_share, 0.27)
  expect_match(r$candidates[[1]]$reason, "user-supplied function")
})

test_that("a function that spends its time inside base R gets a range, not false precision", {
  cand <- list(fn = "wrap", share = 0.4, samples = 40, portability = 1, calls = 5, status = "new",
               own_fraction = 0.04, base_fraction = 0.9, blockers = list())
  r <- bottleneck:::add_recommendations(list(cand), NULL)
  c1 <- r$candidates[[1]]
  expect_equal(c1$recommendation, "port")                 # judged on its share ...
  expect_lt(c1$ceiling_low, 1.05)                          # ... but the low end is own code only
  expect_gt(c1$ceiling, 1.6)
  expect_match(c1$reason, "inside base R functions")
})

test_that("helpers named with a leading dot are counted", {
  counter <- bottleneck:::new_counter()
  dot <- bottleneck:::counting_version(function() invisible(1), ".helper", counter)
  top <- bottleneck:::counting_version(function() { dot(); dot(); invisible() }, "top", counter)
  environment(top) <- list2env(list(dot = dot), parent = baseenv())
  top()
  tab <- bottleneck:::counter_table(counter)
  expect_equal(tab$calls[tab$fn == ".helper"], 2)
  e <- bottleneck:::counter_edges(counter)
  expect_equal(e$n[e$caller == "top" & e$callee == ".helper"], 2)
})

test_that("an implausibly large combined share is reported as such", {
  mk <- function(fn, share) list(fn = fn, share = share, samples = 30, portability = 1, calls = 5,
                               status = "new", blockers = list())
  r <- bottleneck:::add_recommendations(list(mk("a", 0.6), mk("b", 0.5)), NULL)
  expect_true(r$overlap_suspected)
  expect_true(is.na(r$ceiling))
})

test_that("recording uses the R originals of ported functions, then restores the ports", {
  path <- local_fixture()
  rfile <- file.path(path, "R", "numeric.R")
  src <- sub("^running_mean <- function", ".running_mean_r <- function", readLines(rfile))
  # A "port" that cannot run: recording must never call it.
  writeLines(c(src, "running_mean <- function(x, k = 3L) stop('port called')"), rfile)
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4,
                             use_scan = FALSE))
  cases <- bottleneck:::load_cases(file.path(bottleneck:::candidate_dir(path, "running_mean"), "calls"))
  expect_true(any(vapply(cases, function(c) is.null(c$expected$error), logical(1))))
  expect_false(any(vapply(cases, function(c) grepl("port called", paste(c$expected$error, collapse = "")), logical(1))))
  ns <- bottleneck:::load_pkg(path)
  expect_error(ns$running_mean(1:10), "port called")
})
