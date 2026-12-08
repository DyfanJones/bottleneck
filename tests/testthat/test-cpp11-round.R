# Gaps found by the trial run on the cpp11 packages (plans/trial-findings.md).

# A package function that writes the file it is given.
writer_fixture <- function(env = parent.frame()) {
  path <- local_fixture(env)
  writeLines(c("save_numbers <- function(x, file) {",
               "  writeLines(as.character(x), file)",
               "  length(x)",
               "}"), file.path(path, "R", "writer.R"))
  cat("export(save_numbers)\n", file = file.path(path, "NAMESPACE"), append = TRUE)
  writeLines("save_numbers(1:3, tempfile())", file.path(path, "workload.R"))
  path
}

test_that("a function that writes files gets no made-up calls", {
  path <- writer_fixture()
  start <- tempfile("start-")
  dir.create(start)
  withr::local_dir(start)
  expect_message(bn_record(path, "save_numbers", workload = file.path(path, "workload.R")),
                 "no edge or scaled cases")
  cdir <- file.path(path, ".bottleneck", "candidates", "save_numbers")
  expect_length(list.files(file.path(cdir, "edge")), 0)
  expect_length(list.files(file.path(cdir, "scale")), 0)
  expect_length(list.files(start), 0)
})

test_that("running a case does not write into the current folder", {
  start <- tempfile("start-")
  dir.create(start)
  withr::local_dir(start)
  run_capture(function(file) writeLines("a", file), list(file = "NA"))
  expect_length(list.files(start), 0)
  expect_equal(normalizePath(getwd()), normalizePath(start))
})

test_that("a plotting workload leaves no Rplots.pdf behind", {
  path <- local_fixture()
  ns <- suppressMessages(load_pkg(path))
  start <- tempfile("start-")
  dir.create(start)
  withr::local_dir(start)
  devices <- grDevices::dev.list()
  run_workload(path, ns, list(type = "expr", expr = quote(plot(1:3))))
  expect_length(list.files(start), 0)
  expect_identical(grDevices::dev.list(), devices)
})

test_that("time spent loading code is not counted", {
  prof <- tempfile()
  writeLines(c("sample.interval=10000", '"lazyLoadDBfetch" "check" ', '"inherits" "check" ',
               '"compiler:::tryCmpfun" "check" ', '"loadNamespace" "check" '), prof)
  expect_equal(drop_cold_samples(prof), 3L)
  expect_equal(readLines(prof), c("sample.interval=10000", '"inherits" "check" '))
})

test_that("a base call made inside an unnamed function is attributed to that call", {
  prof <- tempfile()
  writeLines(c("sample.interval=10000",
               '"deparse" "paste" "data.frame" "<Anonymous>" "mapply" "placer" '), prof)
  expect_equal(attr(rprof_reducible(prof, "placer"), "base_leaves")$leaf, "data.frame")
})

test_that("the user's function is only blamed for time that is in it", {
  cand <- list(fn = "f", share = 0.5, calls = 1, portability = 0.5, status = "new", samples = 100,
               blockers = list(list(category = "callback", reason = "g")), own_fraction = 0,
               base_fraction = 0.98, base_small_fraction = 0.16, base_maybe_fraction = 0, compiled_fraction = 0)
  rate <- function(c) add_recommendations(list(c), NULL)$candidates[[1]]
  expect_match(rate(cand)$reason, "long or uncounted base R calls")
  cand$base_maybe_fraction <- 0.7
  expect_true(rate(cand)$recommendation %in% c("port", "consider"))
  cand$base_fraction <- 0.1; cand$base_small_fraction <- 0.1; cand$base_maybe_fraction <- 0
  expect_match(rate(cand)$reason, "user-supplied function")
})

test_that("end-to-end timing notices a port the workload never calls", {
  path <- local_fixture()
  ns <- suppressMessages(load_pkg(path))
  t <- time_before_after(ns, function() ns$running_mean(1:10, 2L), reps = 2,
                         watch = c("running_mean", "count_words"))
  expect_equal(t$called, "running_mean")
  expect_length(t$before_range, 2)
  expect_false(any(grepl("assign", deparse(ns$running_mean))))   # hook removed
})

test_that("the types inside list arguments are recorded", {
  s <- summarise_values(list(list(x = 1, id = 1L), list(x = 2, id = 2)))
  expect_equal(unclass(s$elements), c("x: double", "id: integer/double"))
  expect_match(arg_comment(c(list(name = "data"), s), "other"), "holds x: double, id: integer/double")
})

test_that("a crash dump is cut to what crashed", {
  f <- tempfile()
  writeLines(c("a message", " *** caught segfault ***", "address 0x1, cause 'memory not mapped'",
               "Traceback:", " 1: lots of source"), f)
  out <- capture.output(show_child_messages(f), type = "message")
  expect_length(out, 3)
  expect_false(any(grepl("Traceback", out)))
})

test_that("the scan's own hooks are not mistaken for the function using `$`", {
  path <- local_fixture()
  writeLines(c("tag_total <- function(x) {",
               "  total <- 0",
               "  for (i in seq_len(5e4)) total <- total + i",
               "  total",
               "}"), file.path(path, "R", "tag.R"))
  cat("export(tag_total)\n", file = file.path(path, "NAMESPACE"), append = TRUE)
  wl <- quote(for (i in 1:40) tag_total(data.frame(a = 1)))
  res <- NULL
  suppressMessages(capture.output(res <- bn_scan(path, workload = wl)))
  cand <- Filter(function(c) c$fn == "tag_total", res$candidates)[[1]]
  expect_false(any(grepl("`\\$", c(unlist(cand$notes), vapply(cand$blockers, `[[`, "", "reason")))))
})

test_that("compile_commands.json is left as it was", {
  path <- local_fixture()
  db <- file.path(path, "compile_commands.json")
  restore <- keep_build_database(path)
  writeLines("[]", db)
  restore()
  expect_false(file.exists(db))
  writeLines("[1]", db)
  restore <- keep_build_database(path)
  writeLines("[2]", db)
  restore()
  expect_equal(readLines(db), "[1]")
})
