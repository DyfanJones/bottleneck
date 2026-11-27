test_that("evidence rating says when a pass proves little", {
  ev <- bottleneck:::evidence_rating(list(recorded = list(total = 1L), edge = list(total = 0L)))
  expect_equal(ev$level, "weak")
  expect_true(any(grepl("only 1 recorded", ev$reasons)))
  ok <- bottleneck:::evidence_rating(list(recorded = list(total = 10L), edge = list(total = 8L)))
  expect_equal(ok$level, "ok")
  strong <- bottleneck:::evidence_rating(list(recorded = list(total = 30L), edge = list(total = 40L),
                                              scale = list(total = 2L)))
  expect_equal(strong$level, "strong")
})

test_that("edge cases cover matrices, scalars, special values, types and names", {
  m <- matrix(as.numeric(1:6), 2, 3)
  c1 <- list(id = "call-0001", args = list(x = m, k = 3, v = c(1, 2, 3)))
  labels <- vapply(bottleneck:::edge_variants(c1), `[[`, "", "label")
  for (what in c("x with 0 rows", "x with 1 row", "x with 1 column", "dimnames added to x",
                 "NA injected into k", "NaN injected into k", "Inf injected into v",
                 "k set to 0", "k set to -1", "k as integer", "names added to v",
                 "k replaced by a string")) {
    expect_true(any(grepl(what, labels, fixed = TRUE)), info = what)
  }
})

test_that("wrong-type inputs the original accepts are advisory, not failures", {
  f <- function(x, k) if (k < 1) stop("bad") else x      # accepts k = "a"
  rec <- list(list(id = "call-0001", kind = "recorded", args = list(x = c(1, 2), k = 3),
                   expected = bottleneck:::run_capture(f, list(x = c(1, 2), k = 3))))
  edge <- bottleneck:::derive_edge_cases(rec, f, max_edge = 100)
  adv <- Filter(function(e) isTRUE(e$advisory), edge)
  expect_true(length(adv) >= 1)
  expect_true(all(grepl("replaced by a", vapply(adv, `[[`, "", "label"))))
})

test_that("the checklist names the pitfalls a function's source triggers", {
  f <- function(x, method = c("a", "b")) {
    method <- match.arg(method)
    stopifnot(is.numeric(x))
    for (i in 1:length(x)) if (is.na(x[i]) || x[i] > 1) x[i] <- sum(x)
    x
  }
  p <- paste(bottleneck:::semantic_pitfalls(list(f)), collapse = "\n")
  for (what in c("match.arg", "stopifnot", "`a:b` counts down", "short-circuit", "long double")) {
    expect_match(p, what, fixed = TRUE)
  }
  expect_length(bottleneck:::semantic_pitfalls(list(function(x) x)), 0)
})

test_that("workload warnings flag a short or under-sampled profile", {
  none <- list(total = 5L, in_pkg = 3L)
  w <- bottleneck:::workload_warnings(0.2, none, list(), 0.01)
  expect_length(w, 2)
  expect_match(w[1], "only runs for 0.20s")
  expect_length(bottleneck:::workload_warnings(5, list(total = 500L, in_pkg = 400L), list(), 0.01), 0)
  low <- lapply(1:5, function(i) list(samples = 1))
  expect_match(bottleneck:::workload_warnings(5, list(total = 500L, in_pkg = 400L), low, 0.01), "noise")
})

test_that("a crash is reported with the case that caused it", {
  path <- local_fixture()
  dir.create(file.path(path, ".bottleneck", "candidates", "running_mean"), recursive = TRUE)
  prog <- tempfile(); writeLines(c("edge-0007", "k replaced by a string"), prog)
  res <- bottleneck:::crash_result(path, "running_mean", prog, "status 134")
  expect_equal(res$status, "crash")
  expect_equal(res$failures[[1]]$case, "edge-0007")
  expect_match(res$failures[[1]]$label, "string")
})

test_that("classed arguments (Dates, factors) don't get numeric variants or crash derivation", {
  d <- as.Date("2020-01-01") + 0:4
  f <- factor(c("a", "b", "a"))
  c1 <- list(id = "call-0001", args = list(x = d, g = f, k = 2))
  v <- bottleneck:::edge_variants(c1)
  labels <- vapply(v, `[[`, "", "label")
  expect_false(any(grepl("(NaN|Inf) injected into x|x as integer|x replaced|g as integer", labels)))
  expect_true(any(grepl("NA injected into x", labels)))
})

test_that("a port slower on tiny inputs is called out", {
  expect_null(bottleneck:::small_call_warning(NULL))
  expect_null(bottleneck:::small_call_warning(NA_real_))
  expect_null(bottleneck:::small_call_warning(8))
  expect_match(bottleneck:::small_call_warning(1.2), "marginally")
  slow <- bottleneck:::small_call_warning(0.4)
  expect_match(slow, "SLOWER")
  expect_match(slow, "loop caller")
})

test_that("base R time is split into small calls (removed by a port) and heavy ones", {
  red <- data.frame(fn = c("f", "g"), on_stack = c(10L, 10L), own = c(2L, 2L), base = c(8L, 8L))
  attr(red, "base_leaves") <- data.frame(fn = c("f", "g"), leaf = c("stopifnot", "sort"), n = c(8L, 8L))
  calls <- data.frame(fn = c("f", "g"), leaf = c("stopifnot", "sort"), n = c(100000, 2))
  s <- bottleneck:::base_call_summary(red, calls, interval = 0.01)
  expect_equal(s$f$small_fraction, 0.8)     # 80 ms over 100,000 calls: <1 us each
  expect_equal(s$g$small_fraction, 0)       # 80 ms over 2 calls: real work
  expect_lt(s$f$top[[1]]$mean_us, 5)
})

test_that("calls to watched base functions are counted from package code, not by the workload", {
  ns <- new.env()
  ns$inner <- function(x) pmax(x, 0)
  ns$outer <- function(x) { inner(x); inner(x) }
  counter <- bottleneck:::new_counter()
  env <- bottleneck:::base_counting_env(ns, "pmax", counter)
  expect_true(exists("pmax", envir = env, inherits = FALSE))
  for (n in c("inner", "outer")) {
    f <- bottleneck:::counting_version(ns[[n]], n, counter)
    environment(f) <- env
    assign(n, f, envir = env)
  }
  env$outer(1:3)
  b <- bottleneck:::counter_base_calls(counter)
  expect_equal(b$n[b$fn == "outer" & b$leaf == "pmax"], 2)
  expect_equal(b$n[b$fn == "inner" & b$leaf == "pmax"], 2)
})

test_that("a function whose time is all heavy base R calls is not recommended", {
  cand <- list(fn = "eig", share = 0.3, samples = 30, portability = 0.7, calls = 4, status = "new",
               own_fraction = 0, base_fraction = 1, base_small_fraction = 0, blockers = list())
  r <- bottleneck:::add_recommendations(list(cand), NULL)
  expect_equal(r$candidates[[1]]$recommendation, "skip")
})

test_that("scale_literals multiplies whole numbers of 10 or more and leaves the rest", {
  e <- quote(f(x = 100, y = 3, z = 2.5, set.seed(42), g(20L)))
  s <- bottleneck:::scale_literals(e, 10)
  expect_equal(deparse(s), "f(x = 1000, y = 3, z = 2.5, set.seed(42), g(200L))")
})

test_that("bn_workload drafts a runnable workload from examples and skips plots and failures", {
  skip_on_cran()
  path <- local_fixture()
  dir.create(file.path(path, "man"))
  fn <- "running_mean"
  writeLines(c("\\name{ex}", "\\alias{ex}", "\\title{ex}", "\\description{x}",
               "\\examples{", sprintf("x <- %s(as.numeric(seq_len(100)), 3L)", fn), "plot(1:10)", "stop('broken example')", "}"),
             file.path(path, "man", "ex.Rd"))
  out <- suppressMessages(bn_workload(path, target_s = 0.2))
  txt <- readLines(out)
  expect_true(any(grepl(fn, txt, fixed = TRUE)))
  expect_false(any(grepl("plot", txt)))
  expect_false(any(grepl("broken", txt)))
  expect_true(any(grepl("seq_len(1000)", txt, fixed = TRUE)))   # scaled x10
  expect_error(suppressMessages(bn_workload(path)), "already exists")
  res <- suppressMessages(bn_scan(path))                        # and it is picked up by the scan
  expect_match(res$workload, "workload.R", fixed = TRUE)
})

test_that("hooks can be switched off, so one compiled copy serves every pass", {
  counter <- bottleneck:::new_counter()
  f <- bottleneck:::compile_fn(bottleneck:::counting_version(function(x) x + 1, "f", counter))
  counter$on <- FALSE
  for (i in 1:5) f(i)
  expect_equal(nrow(bottleneck:::counter_table(counter)), 0)      # nothing recorded while off
  counter$on <- TRUE
  for (i in 1:5) f(i)
  tab <- bottleneck:::counter_table(counter)
  expect_equal(tab$calls[tab$fn == "f"], 5)
  expect_equal(f(1), 2)                                             # behaviour unchanged
})

test_that("only functions the workload can reach are compiled", {
  ns <- new.env()
  analysis <- list(a = list(internal_calls = "b"), b = list(internal_calls = character()),
                   c = list(internal_calls = character()))
  wl <- list(type = "expr", expr = quote(a(1)))
  expect_setequal(bottleneck:::reachable_functions(tempdir(), wl, c("a", "b", "c"), analysis), c("a", "b"))
  # nothing named: everything counts as reachable
  expect_setequal(bottleneck:::reachable_functions(tempdir(), list(type = "expr", expr = quote(x)),
                                                    c("a", "b", "c"), analysis), c("a", "b", "c"))
})

test_that("coverage lists what the workload never called and flags the ones that look heavy", {
  analysis <- list(
    hot = list(internal_calls = character(), has_loops = TRUE, recursive = FALSE, n_lines = 20, blockers = list(), all_blockers = list()),
    cold_loop = list(internal_calls = character(), has_loops = TRUE, recursive = FALSE, n_lines = 12, blockers = list(), all_blockers = list()),
    cold_tiny = list(internal_calls = character(), has_loops = FALSE, recursive = FALSE, n_lines = 3, blockers = list(), all_blockers = list()),
    cold_net = list(internal_calls = character(), has_loops = TRUE, recursive = FALSE, n_lines = 30,
                    blockers = list(list(category = "network", reason = "curl")),
                    all_blockers = list(list(category = "network", reason = "curl"))))
  counts <- data.frame(fn = "hot", calls = 10)
  cov <- bottleneck:::coverage_summary(tempdir(), names(analysis), analysis, counts)
  expect_equal(cov$exercised, 1)
  heavy <- vapply(cov$unexercised_heavy, `[[`, "", "fn")
  expect_equal(heavy, "cold_loop")                    # not the tiny one, not the unportable one
  expect_match(paste(bottleneck:::coverage_lines(cov), collapse = "\n"), "cold_loop")
})

test_that("a callee absorbed by a recommended caller names that caller", {
  mk <- function(fn, share, calls) list(fn = fn, share = share, samples = 30, portability = 1, calls = calls,
                                        status = "new", blockers = list(), time_counted_ms = share * 1000)
  edges <- data.frame(caller = "outer", callee = "inner", n = 1, time_s = 0.19)
  r <- bottleneck:::add_recommendations(list(mk("outer", 0.33, 1), mk("inner", 0.19, 1)), edges)
  inner <- r$candidates[[2]]
  expect_equal(inner$recommendation, "skip")
  expect_match(inner$reason, "inside `outer`")
})

test_that("the hook captures arguments for chosen functions, once, skipping oversized calls", {
  counter <- bottleneck:::new_counter()
  f <- bottleneck:::counting_version(function(x, k = 2) sum(x) * k, "f", counter)
  g <- bottleneck:::counting_version(function(x) x, "g", counter)
  counter$capture_fns <- "f"
  f(1:3); f(1:3); f(4:6, k = 3); g(1)
  cp <- bottleneck:::counter_captured(counter)
  expect_named(cp, "f")                       # g was not chosen
  expect_equal(length(cp$f$args), 2)          # the repeated call is stored once
  expect_equal(cp$f$args[[2]]$k, 3)
  f(numeric(2e5))                             # 1.6 MB: over the cap
  expect_equal(bottleneck:::counter_captured(counter)$f$too_big, 1)
})

test_that("bn_record reuses the calls the scan captured instead of running the workload again", {
  skip_on_cran()
  path <- local_fixture()
  suppressMessages(bn_scan(path))
  expect_true(file.exists(file.path(path, ".bottleneck", "captured", "running_mean.rds")))
  expect_message(sig <- bn_record(path, "running_mean"), "captured by the scan")
  expect_gt(sig$cases$recorded, 0)
  expect_message(bn_record(path, "running_mean", use_scan = FALSE), "recorded .* distinct calls")
  # editing the function invalidates the captured calls
  rfile <- file.path(path, "R", "numeric.R")
  writeLines(sub("running_mean <- function", "# edited\nrunning_mean <- function", readLines(rfile)), rfile)
  expect_message(bn_record(path, "running_mean"), "recorded .* distinct calls")
})

test_that("the scan runs each pass once: its call counts match an independent count", {
  skip_on_cran()
  path <- local_fixture()
  res <- suppressMessages(bn_scan(path))
  scanned <- res$candidates[[which(vapply(res$candidates, `[[`, "", "fn") == "running_mean")]]$calls
  ns <- bottleneck:::load_pkg(path)
  counter <- bottleneck:::new_counter()
  restore <- bottleneck:::replace_functions(ns, list(
    running_mean = bottleneck:::counting_version(get("running_mean", envir = ns), "running_mean", counter)))
  bottleneck:::run_workload(path, ns, list(type = "tests"))
  restore()
  tab <- bottleneck:::counter_table(counter)
  expect_equal(scanned, tab$calls[tab$fn == "running_mean"])
})

test_that("edge cases and the determinism check come from cheap calls, not slow ones", {
  mk <- function(id, t) list(id = id, args = list(n = 1), expected = list(value = 1), time_s = t)
  recorded <- c(list(mk("slow", 3)), lapply(1:5, function(i) mk(paste0("fast", i), 0.01)))
  src <- bottleneck:::edge_sources(recorded, from = 20)
  expect_false("slow" %in% vapply(src, `[[`, "", "id"))
  # with only slow calls the cheapest few are still used
  only_slow <- lapply(1:5, function(i) mk(paste0("s", i), 1 + i))
  expect_lte(length(bottleneck:::edge_sources(only_slow, from = 20)), 3L)

  calls <- 0
  f <- function(n) { calls <<- calls + 1; Sys.sleep(0.02); n }
  cases <- lapply(1:10, function(i) { x <- mk(paste0("c", i), 0.5 + i); x$args <- list(n = i); x$expected$value <- i; x })
  expect_false(bottleneck:::check_determinism(f, cases, budget = 0.03))
  expect_lt(calls, 10)   # stopped on the time budget
  expect_true(bottleneck:::check_determinism(function(n) runif(1), cases))
})

test_that("a function's hash ignores where it was read from", {
  f <- function(x) x + 1
  g <- eval(parse(text = "function(x) x + 1", keep.source = TRUE))
  expect_identical(bottleneck:::fn_source_hash(f), bottleneck:::fn_source_hash(g))
  expect_false(identical(bottleneck:::fn_source_hash(f), bottleneck:::fn_source_hash(function(x) x + 2)))
})

test_that("load_pkg reuses the loaded package until its files change", {
  path <- local_fixture()
  ns1 <- bottleneck:::load_pkg(path)
  ns2 <- bottleneck:::load_pkg(path)
  expect_identical(ns1, ns2)
  expect_true(exists("running_mean", ns1))
  Sys.sleep(1.1)
  cat("brand_new <- function(x) x * 2\n", file = file.path(path, "R", "extra.R"))
  ns3 <- bottleneck:::load_pkg(path)
  expect_true(exists("brand_new", ns3))
})

test_that("the counter records how many hooked calls each activation contained", {
  counter <- bottleneck:::new_counter()
  env <- new.env()
  hook <- function(f, id) { f <- bottleneck:::counting_version(f, id, counter); environment(f) <- env; f }
  env$a <- hook(function() for (i in 1:10) b(1), "a")
  env$b <- hook(function(d) if (d > 0) b(d - 1) else NULL, "b")   # recursion
  env$a()
  tab <- bottleneck:::counter_table(counter)
  expect_equal(tab$hooks[tab$fn == "a"], 21)   # itself, 10 calls of b, 10 recursive ones
  expect_equal(tab$hooks[tab$fn == "b"], 20)
  e <- bottleneck:::counter_edges(counter)
  expect_equal(e$hooks[e$caller == "a" & e$callee == "b"], 20)
})

test_that("argument capture stops once a function has used its time budget", {
  counter <- bottleneck:::new_counter()
  f <- bottleneck:::counting_version(function(x) x, "f", counter)
  counter$capture_fns <- "f"
  old <- bottleneck:::capture_budget_s
  ns <- asNamespace("bottleneck")
  unlockBinding("capture_budget_s", ns); assign("capture_budget_s", 0, ns)
  on.exit({ assign("capture_budget_s", old, ns) })
  for (i in 1:50) f(i)
  expect_lt(bottleneck:::counter_captured(counter)$f$seen, 50)
})

test_that("the counting hook leaves nothing in the function's frame", {
  counter <- bottleneck:::new_counter()
  f <- bottleneck:::counting_version(function(a, b = 2) ls(all.names = TRUE), "f", counter)
  expect_setequal(f(1), c("a", "b"))
  g <- bottleneck:::counting_version(function(a) names(as.list(environment())), "g", counter)
  expect_equal(g(1), "a")
  expect_equal(counter$calls[["f"]], 1)
})
