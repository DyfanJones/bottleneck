test_that("blockers are found, including through helpers", {
  path <- local_fixture()
  ns <- bottleneck:::load_pkg(path)
  a <- bottleneck:::analyse_all(ns, bottleneck:::ns_functions(ns))
  score <- function(n) bottleneck:::portability(a[[n]])$score
  cats <- function(n) vapply(a[[n]]$all_blockers, `[[`, "", "category")

  expect_equal(cats("fetch_json"), "network")
  expect_equal(cats("log_summary"), "io")
  expect_equal(cats("describe"), "dispatch")
  expect_equal(score("fetch_json"), 0)
  expect_equal(score("running_mean"), 1)
  expect_equal(score("count_words"), 1)
})

test_that("call_heads handles empty arguments and pkg::fn", {
  heads <- bottleneck:::call_heads(quote({ x[, 1]; curl::curl(u); function(a, b) a }))
  expect_true(all(c("[", "curl::curl", "function") %in% heads))
})

test_that("injection keeps formals, NSE and user on.exit", {
  hits <- 0
  f <- function(x, y = 2) {
    on.exit(NULL)
    paste(deparse(substitute(x)), missing(y))
  }
  g <- bottleneck:::inject(f, quote(NULL), call("(", quote(hits <<- hits + 1)))
  expect_equal(g(a + b), "a + b TRUE")
  expect_equal(formals(g), formals(f))
  expect_equal(hits, 1)
})

test_that("calling a function argument is detected and lowers portability without blocking", {
  integrate_f <- function(f, a, b) { s <- 0; for (i in 1:10) s <- s + f(a + i); s }
  via_match <- function(g, x) { h <- match.fun(g); h(x) }
  plain <- function(x, n) { for (i in seq_len(n)) x <- x + i; x }
  expect_equal(bottleneck:::callback_formals(integrate_f), "f")
  expect_equal(bottleneck:::callback_formals(via_match), "g")
  expect_equal(bottleneck:::callback_formals(plain), character())

  env <- new.env()
  env$integrate_f <- integrate_f
  env$outer <- function(f) integrate_f(f, 0, 1)
  a <- bottleneck:::analyse_all(env, c("integrate_f", "outer"))
  p1 <- bottleneck:::portability(a$integrate_f)
  p2 <- bottleneck:::portability(a$outer)
  # a penalty, not a hard block: the profile decides how much is removable
  expect_gt(p1$score, 0); expect_lt(p1$score, 1)
  expect_gt(p2$score, 0)                                  # inherited through the caller
  expect_match(paste(p1$notes, collapse = " "), "user-supplied function")
})

test_that("time is split by the innermost frame of each profiler sample", {
  f <- tempfile()
  writeLines(c("sample.interval=10000",
               '"mine" "caller"',                 # package code
               '"mine" "caller"',
               '"solve.default" "mine" "caller"', # base R called from mine
               '"FUN" "mine" "caller"',           # user callback / other
               '"helper" "mine" "caller"'),       # package helper: still package code
             f)
  r <- bottleneck:::rprof_reducible(f, c("mine", "helper", "caller"),
                                    base_fns = c("solve.default", "sort"))
  mine <- r[r$fn == "mine", ]
  expect_equal(c(mine$on_stack, mine$own, mine$base), c(5, 3, 1))   # 1 sample is "other"
  expect_equal(r$own[r$fn == "helper"], 1)
})

test_that("inclusive time isn't multiplied by recursion depth", {
  counter <- bottleneck:::new_counter()
  rec <- function(n) { if (n > 0) { Sys.sleep(0.002); rec(n - 1) }; invisible() }
  hooked <- bottleneck:::counting_version(rec, "rec", counter)
  environment(hooked) <- environment()
  rec <- hooked
  elapsed <- system.time(rec(5))[["elapsed"]]
  tab <- bottleneck:::counter_table(counter)
  expect_equal(tab$calls, 6)
  expect_lt(tab$incl_s, elapsed * 1.2)
})

test_that("functions passed as values count as references, with their blockers", {
  env <- new.env()
  env$child <- function(x) x + 1
  env$reader <- function(p) readLines(p)
  env$by_value <- function(xs) sapply(xs, child)
  env$io_by_value <- function(xs) vapply(xs, reader, "")
  env$shadowed <- function(child) child + 1        # a formal named like a package function
  a <- bottleneck:::analyse_all(env, c("child", "reader", "by_value", "io_by_value", "shadowed"))
  expect_equal(a$by_value$internal_calls, "child")
  expect_equal(a$io_by_value$internal_calls, "reader")
  expect_equal(bottleneck:::portability(a$io_by_value)$score, 0)   # inherits the io blocker
  expect_equal(a$shadowed$internal_calls, character())              # local scope respected
})
