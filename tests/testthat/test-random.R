# The random comparison has to find what single changes to one argument don't,
# say what it found in a small reproducible form, and stay away from side effects.

# A walker whose "port" is wrong only for a NULL inside a node described as a map.
map_fixture <- function(env = parent.frame(), port_body) {
  path <- local_fixture(env)
  writeLines(c(
    ".walk_r <- function(node, shape) {",
    "  if (is.null(node)) return(NULL)",
    "  if (identical(attr(shape, 'type'), 'map')) {",
    "    out <- list()",
    "    for (name in names(node)) out[[name]] <- walk(node[[name]], shape[[1]])",
    "    return(out)",
    "  }",
    "  if (identical(attr(shape, 'type'), 'list')) return(lapply(node, walk, shape[[1]]))",
    "  paste0('<', node, '>')",
    "}",
    "walk <- function(node, shape) {",
    port_body,
    "}"
  ), file.path(path, "R", "walk.R"))
  dir.create(file.path(path, ".bottleneck"), showWarnings = FALSE)
  writeLines(c(
    "s <- structure(list(), type = 'string')",
    "m <- structure(list(s), type = 'map')",
    "l <- structure(list(m), type = 'list')",
    "walk(list(list(a = 'x', b = 'y'), list(c = 'z')), l)",
    "walk(list(d = 'w'), m)"
  ), file.path(path, ".bottleneck", "workload.R"))
  path
}

# Correct except that map entries that come back NULL are kept.
keeps_null <- c(
  "  if (is.null(node)) return(NULL)",
  "  if (identical(attr(shape, 'type'), 'map')) {",
  "    nm <- names(node)",
  "    if (is.null(nm)) return(list())",
  "    out <- lapply(nm, function(n) walk(node[[n]], shape[[1]]))",
  "    names(out) <- nm",
  "    return(out)",
  "  }",
  "  if (identical(attr(shape, 'type'), 'list')) return(lapply(node, walk, shape[[1]]))",
  "  paste0('<', node, '>')")

verify_walk <- function(path, ...) {
  res <- NULL
  capture.output(res <- bn_verify(path, "walk", fresh = FALSE, ...))
  res
}

test_that("random cases find a nested difference and shrink it", {
  skip_on_cran()
  path <- map_fixture(port_body = keeps_null)
  suppressMessages(bn_record(path, "walk", max_edge = 0))
  expect_equal(verify_walk(path, random = 0)$status, "pass")
  res <- verify_walk(path, random = 1500)
  expect_equal(res$status, "fail")
  expect_gt(res$by_kind$random$total, res$by_kind$random$passed)
  saved <- file.path(path, res$failures[[1]]$file)
  expect_true(file.exists(saved))
  case <- readRDS(saved)
  expect_lt(as.numeric(utils::object.size(case$args)), 5000)
  # the same seed finds the same thing
  again <- verify_walk(path, random = 1500)
  expect_equal(readRDS(file.path(path, again$failures[[1]]$file))$args, case$args)
})

test_that("a correct port passes the random comparison", {
  skip_on_cran()
  path <- map_fixture(port_body = "  .walk_r(node, shape)")
  suppressMessages(bn_record(path, "walk"))
  set.seed(42); before <- .Random.seed
  res <- verify_walk(path, random = 500)
  expect_equal(res$status, "pass")
  expect_gt(res$evidence$random, 50)
  expect_identical(.Random.seed, before)   # the caller's random numbers are left alone
})

test_that("random cases never reach functions with side effects", {
  skip_on_cran()
  path <- local_fixture()
  writeLines(c(".note_r <- function(x) { cat('', file = x[[1]]); x }",
               "note <- function(x) .note_r(x)"), file.path(path, "R", "note.R"))
  ns <- bottleneck:::load_pkg(path)
  originals <- bottleneck:::isolated_originals(ns)
  expect_match(bottleneck:::random_skip_reason(path, originals, "note"), "io")
})

test_that("strings the code looks for are tried even if no recording has them", {
  env <- new.env()
  env$walk <- function(x) switch(attr(x, "tags")[["type"]], map = 1, blob = 2, helper(x))
  env$helper <- function(x) if (is.null(attr(x, "tags")[["payload"]])) stop("no payload here") else 3
  words <- bottleneck:::source_words(env, "walk")
  expect_true(all(c("type", "map", "blob", "payload") %in% words))
  expect_false("no payload here" %in% words)
})
