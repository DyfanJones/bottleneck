test_that("survey finds the arguments compiled code cannot take", {
  e <- new.env()
  r6like <- structure(new.env(), class = c("Thing", "R6"))
  setClass("BnPoint", representation(x = "numeric"))
  con <- textConnection("a")
  on.exit({ close(con); removeClass("BnPoint") })
  s <- bottleneck:::survey_arguments(list(
    list(a = 1:3, b = list(x = 1, y = "a"), c = e, d = r6like, f = new("BnPoint", x = 1),
         g = con, h = list(deep = list(env = e)))))
  expect_length(s$a$hard, 0)
  expect_length(s$b$hard, 0)
  expect_match(s$c$hard, "environment")
  expect_match(s$d$hard, "R6")
  expect_match(s$f$hard, "S4")
  expect_match(s$g$hard, "connection")
  expect_match(s$h$where, "h\\$deep\\$env")
})

test_that("the generics a function uses include those of what it calls", {
  ns <- new.env()
  ns$inner <- function(x) { x[[1]] <- 0; x }
  ns$outer <- function(x) { for (i in seq_along(x)) x <- inner(x); names(x) }
  ns$summ <- function(x) summary(x)
  analysis <- list(outer = list(internal_calls = "inner"), inner = list(internal_calls = character()),
                   summ = list(internal_calls = character()))
  g <- bottleneck:::generics_used("outer", analysis, ns)
  expect_true(all(c("names", "[[", "[[<-") %in% g))
  expect_false("summary" %in% g)
  expect_true("summary" %in% bottleneck:::generics_used("summ", analysis, ns))   # UseMethod in base
})

test_that("an S3 class is plain only if it has no methods for what the function does", {
  ns <- new.env()
  ns$`[<-.thing` <- function(x, i, value) stop("custom")
  ns$sees <- function(x) length(x)
  ns$edits <- function(x) { x[1] <- 0; x }
  analysis <- list(sees = list(internal_calls = character()), edits = list(internal_calls = character()))
  args <- list(list(x = structure(list(1, 2), class = "thing")))
  ok <- bottleneck:::data_blockers("sees", args, analysis, ns)
  expect_length(ok$blockers, 0)
  expect_match(ok$notes, "treated as plain data")
  bad <- bottleneck:::data_blockers("edits", args, analysis, ns)
  expect_equal(bad$blockers[[1]]$category, "dispatch_data")
  expect_match(bad$blockers[[1]]$reason, "`\\[<-`")
  # and it lowers portability without making it zero
  p <- bottleneck:::portability(list(all_blockers = bad$blockers, has_loops = TRUE, n_lines = 5, external_calls = character(), recursive = FALSE))
  expect_gt(p$score, 0); expect_lt(p$score, 1)
})

test_that("the scan blocks a function taking an environment and keeps one taking vectors", {
  skip_on_cran()
  path <- local_fixture()
  writeLines(c(
    "total_env <- function(e, n) { s <- 0; for (i in seq_len(n)) s <- s + (e$a + e$b) * i; s }",
    "total_vec <- function(v, n) { s <- 0; for (i in seq_len(n)) s <- s + sum(v) * i; s }"),
    file.path(path, "R", "dataeligibility.R"))
  writeLines(c("e <- new.env(); assign('a', 1, e); assign('b', 2, e)",
               "for (k in 1:40) { total_env(e, 100000); total_vec(as.numeric(1:50), 20000) }"),
             file.path(path, ".bottleneck-wl.R"))
  bn_dir <- file.path(path, ".bottleneck"); dir.create(bn_dir, showWarnings = FALSE)
  file.copy(file.path(path, ".bottleneck-wl.R"), file.path(bn_dir, "workload.R"))
  suppressMessages(utils::capture.output(res <- bn_scan(path)))
  by <- function(fn) Filter(function(c) c$fn == fn, res$candidates)
  e <- by("total_env"); v <- by("total_vec")
  expect_length(e, 1)
  expect_equal(e[[1]]$recommendation, "skip")
  expect_match(e[[1]]$reason, "contains environment")
  expect_length(v, 1)
  expect_equal(v[[1]]$recommendation, "port")
})
