# Running a package's workload ---------------------------------------------
#
# The workload is what bottleneck profiles. In order of preference:
#   * a user-supplied script at .bottleneck/workload.R (or `workload =`),
#   * the package's testthat tests, tinytest tests (inst/tinytest) or plain
#     tests/*.R scripts,
#   * the package's Rd examples (opt in with workload = "examples").

resolve_workload <- function(path, workload = NULL) {
  if (is.null(workload)) {
    user <- bn_dir(path, "workload.R")
    if (file.exists(user)) return(list(type = "script", file = user))
    if (length(testthat_files(path))) return(list(type = "tests"))
    # ahead of tests/*.R: for these packages the script there only runs the
    # tests of the installed copy
    if (length(tinytest_files(path))) return(list(type = "tinytest"))
    if (length(test_scripts(path))) return(list(type = "test_scripts"))
    stop("No workload found: add tests/testthat, inst/tinytest, tests/*.R scripts, a ",
         ".bottleneck/workload.R script, or pass `workload =`.", call. = FALSE)
  }
  if (is.character(workload) && length(workload) == 1) {
    if (workload == "tests" && !length(testthat_files(path))) {
      if (length(tinytest_files(path))) return(list(type = "tinytest"))
      if (length(test_scripts(path))) return(list(type = "test_scripts"))
    }
    if (workload %in% c("tests", "examples")) return(list(type = workload))
    if (file.exists(workload)) {
      return(list(type = "script", file = normalizePath(workload)))
    }
    stop("`workload` must be 'tests', 'examples', a script path or an expression.",
         call. = FALSE)
  }
  if (is.language(workload) || is.expression(workload)) {
    return(list(type = "expr", expr = workload))
  }
  stop("Unsupported `workload`.", call. = FALSE)
}

describe_workload <- function(wl) {
  switch(wl$type,
    tests = "tests/testthat",
    tinytest = "inst/tinytest",
    test_scripts = "tests/*.R scripts",
    examples = "Rd examples",
    script = wl$file,
    expr = paste(deparse(wl$expr), collapse = " ")
  )
}

# Run the workload once in an environment whose parent is the namespace.
run_workload <- function(path, ns, wl) {
  restore_package_data(ns)
  # plots go nowhere: without a device R would write Rplots.pdf where it was started
  grDevices::pdf(NULL)
  device <- grDevices::dev.cur()
  on.exit(if (device %in% grDevices::dev.list()) grDevices::dev.off(device))
  env <- new.env(parent = ns)
  errors <- switch(wl$type,
    tests = run_tests(path, env),
    tinytest = run_tinytest(path, env),
    test_scripts = run_test_scripts(path, env),
    examples = run_examples(path, env),
    # one top-level expression at a time: a failing part is reported, and the
    # rest of the workload still runs
    script = eval_each(wl$file, env, shared = TRUE),
    expr = { utils::capture.output(eval(wl$expr, envir = env)); NULL }
  )
  # Messages about parts of the workload that failed (test scripts only).
  invisible(if (is.character(errors)) errors else character())
}

# Tests that change the package's own datasets in place (setv(), set_names()...)
# leave them changed for the next run of the workload, and bottleneck runs it
# several times in one session: a later run then sees data the first never did
# (on collapse, a second run of the tests crashed R). The datasets are copied
# before the first run and put back before each later one.
data_snapshots <- new.env(parent = emptyenv())
snapshot_limit <- 200e6

restore_package_data <- function(ns) {
  ld <- tryCatch(getNamespaceInfo(ns, "lazydata"), error = function(e) NULL)
  if (is.null(ld) || !length(ls(ld, all.names = TRUE))) return(invisible())
  key <- environmentName(ns)
  snap <- data_snapshots[[key]]
  if (is.null(snap) || !identical(snap$env, ns)) {
    blobs <- list(); total <- 0
    for (n in ls(ld, all.names = TRUE)) {
      b <- serialize(get(n, envir = ld), NULL)
      total <- total + length(b)
      if (total > snapshot_limit) { blobs <- list(); break }
      blobs[[n]] <- b
    }
    data_snapshots[[key]] <- list(env = ns, blobs = blobs)
    return(invisible())      # the first run starts from what is there
  }
  for (n in names(snap$blobs)) {
    tryCatch({
      if (bindingIsLocked(n, ld)) unlockBinding(n, ld)
      assign(n, unserialize(snap$blobs[[n]]), envir = ld)
    }, error = function(e) NULL)
  }
  invisible()
}

run_tests <- function(path, env) {
  if (!requireNamespace("testthat", quietly = TRUE)) {
    stop("testthat is needed to use tests as the workload.", call. = FALSE)
  }
  if (!"package:testthat" %in% search()) {
    suppressPackageStartupMessages(
      attachNamespace(asNamespace("testthat"))
    )
  }
  # Tests may legitimately fail or skip (e.g. network tests); we only want
  # the code paths they exercise. bottleneck's own generated equivalence tests
  # are excluded: they would skew the profile and the end-to-end timings.
  restore_snapshots <- keep_snapshots(path)
  on.exit(restore_snapshots())
  suppressMessages(suppressWarnings(
    testthat::test_dir(
      file.path(path, "tests", "testthat"),
      env = env, reporter = "silent", stop_on_failure = FALSE,
      stop_on_warning = FALSE, load_package = "none",
      filter = "^bottleneck-", invert = TRUE
    )
  ))
  invisible()
}

# The package's own testthat files: bottleneck's generated equivalence tests
# (test-bottleneck-*.R) don't count, or porting one function would make a
# package with plain tests/*.R scripts look like it uses testthat.
testthat_files <- function(path) {
  f <- list.files(file.path(path, "tests", "testthat"), pattern = "^test.*\\.[Rr]$")
  f[!grepl("^test-?bottleneck-", f)]
}

# tinytest files of the package, without bottleneck's own generated ones.
tinytest_files <- function(path) {
  f <- list.files(file.path(path, "inst", "tinytest"), pattern = "^test.*\\.[Rr]$", full.names = TRUE)
  f[!grepl("^test_bottleneck_", basename(f))]
}

# Each file against the package under development (tinytest's own runners test
# the installed copy), one top-level expression at a time. Expectations that
# fail are ignored, as for testthat: only the code paths matter.
run_tinytest <- function(path, env) {
  if (!requireNamespace("tinytest", quietly = TRUE)) {
    stop("tinytest is needed to use inst/tinytest as the workload. Install it, or write ",
         ".bottleneck/workload.R.", call. = FALSE)
  }
  # the expectations, for these files only: attaching tinytest would shadow
  # testthat's functions of the same names in the caller's session
  tt <- asNamespace("tinytest")
  env <- list2env(mget(getNamespaceExports(tt), envir = tt, inherits = TRUE), parent = env)
  dir <- file.path(path, "inst", "tinytest")
  old <- setwd(dir)
  oopt <- options()
  oenv <- Sys.getenv()
  on.exit({
    setwd(old)
    # tests change options and environment variables and expect a fresh session
    options(oopt)
    new <- setdiff(names(Sys.getenv()), names(oenv))
    if (length(new)) Sys.unsetenv(new)
  })
  errors <- character()
  for (f in tinytest_files(path)) {
    fenv <- new.env(parent = env)
    # a top-level environment of its own: setClass() and the like assign into
    # topenv(), which would otherwise be the package's locked namespace
    fenv$.packageName <- pkg_name(path)
    fenv$exit_file <- function(...) stop(structure(class = c("bn_exit_file", "condition"),
                                                   list(message = "exit_file", call = NULL)))
    errors <- c(errors, eval_each(f, fenv, label = basename(f), shared = TRUE))
  }
  errors
}

# Plain R CMD check style tests: tests/*.R, each sourced on its own. A script
# that fails (or calls quit()) shouldn't stop the others; we only want the code
# paths they exercise.
test_scripts <- function(path) {
  f <- list.files(file.path(path, "tests"), pattern = "\\.[Rr]$", full.names = TRUE)
  f[!grepl("^test-bottleneck-", basename(f))]
}

run_test_scripts <- function(path, env) {
  errors <- character()
  for (f in test_scripts(path)) {
    errors <- c(errors, eval_each(f, env, label = basename(f), package = pkg_name(path)))
  }
  errors
}

# Evaluate a script one top-level expression at a time, so an error (a missing
# optional package, say) only loses that expression rather than the rest of
# the file. Returns the error messages.
eval_each <- function(file, env, label = basename(file), shared = FALSE, package = NULL) {
  exprs <- tryCatch(parse(file, keep.source = FALSE), error = function(e) {
    return(structure(list(), msg = conditionMessage(e)))
  })
  if (!is.null(attr(exprs, "msg"))) return(sprintf("%s: could not parse (%s)", label, attr(exprs, "msg")))
  fenv <- if (shared) env else new.env(parent = env)
  if (!is.null(package)) fenv$.packageName <- package   # see run_tinytest()
  errs <- character()
  first <- NULL
  for (i in seq_along(exprs)) {
    e <- exprs[[i]]
    stopped <- tryCatch({
      suppressMessages(suppressWarnings(utils::capture.output(eval(e, fenv))))
      FALSE
    }, error = function(err) {
      errs <<- c(errs, conditionMessage(err))
      if (is.null(first)) first <<- failure_detail(e, i, length(exprs), err, fenv)
      FALSE
    }, bn_exit_file = function(c) TRUE)
    if (stopped) break
  }
  if (length(errs)) {
    sprintf("%s: %d error(s), first: %s%s", label, length(errs), substr(errs[1], 1, 120), first)
  } else character()
}

# Where in a script the first error struck: which top-level expression, the call
# that failed, and for a `for` loop how far it got (the rest of the loop did not
# run, so its time is missing from the profile).
failure_detail <- function(expr, index, total, err, env) {
  call <- conditionCall(err)
  where <- sprintf("expression %d of %d", index, total)
  if (!is.null(call)) where <- sprintf("%s, in `%s`", where, substr(paste(deparse(call), collapse = " "), 1, 60))
  loop <- ""
  if (is.call(expr) && identical(expr[[1]], as.name("for")) && is.name(expr[[2]])) {
    along <- tryCatch(eval(expr[[3]], env), error = function(e) NULL)
    cur <- tryCatch(get(as.character(expr[[2]]), envir = env), error = function(e) NULL)
    if (length(along) && !is.null(cur)) {
      k <- if (is.atomic(along)) match(cur[1], along) else
        Position(function(v) identical(v, cur), as.list(along))
      if (!is.na(k) && !is.null(k)) {
        loop <- sprintf("; its loop stopped at iteration %d of %d, so %d iteration(s) never ran. Give each call its own top-level expression, or wrap it in local(), so one failure loses one call",
                        k, length(along), length(along) - k)
      }
    }
  }
  sprintf(" (%s%s)", where, loop)
}

run_examples <- function(path, env) {
  # examples write files freely: R CMD check runs them in a scratch folder too
  old_wd <- setwd(sandbox_dir())
  on.exit(setwd(old_wd))
  rd_files <- list.files(file.path(path, "man"), pattern = "\\.Rd$", full.names = TRUE)
  for (rd in rd_files) {
    out <- tempfile(fileext = ".R")
    ok <- tryCatch({ tools::Rd2ex(rd, out, commentDontrun = TRUE); TRUE },
                   error = function(e) FALSE)
    if (ok && file.exists(out)) {
      try(suppressMessages(suppressWarnings(
        sys.source(out, envir = new.env(parent = env), keep.source = FALSE)
      )), silent = TRUE)
    }
  }
  invisible()
}

# Which package functions can the workload reach? Used to decide what is worth
# compiling up front. Starts from every name and string the workload's code
# mentions (scripts, tests, examples) and follows the static call graph
# (including functions passed as values). If the workload names none of the
# package's functions (it may reach them in ways code can't show), everything
# counts as reachable.
reachable_functions <- function(path, wl, fns, analysis) {
  syms <- tryCatch(workload_symbols(path, wl), error = function(e) character())
  roots <- intersect(fns, syms)
  if (!length(roots)) return(fns)
  seen <- roots
  todo <- roots
  while (length(todo)) {
    f <- todo[[1]]; todo <- todo[-1]
    nxt <- setdiff(intersect(analysis[[f]]$internal_calls, fns), seen)
    seen <- c(seen, nxt); todo <- c(todo, nxt)
  }
  seen
}

# Every name and string constant in the code a workload runs.
workload_symbols <- function(path, wl) {
  exprs <- switch(wl$type,
    script = parse(wl$file, keep.source = FALSE),
    expr = list(wl$expr),
    tests = unlist(lapply(file.path(path, "tests", "testthat", testthat_files(path)),
                          function(f) as.list(parse(f, keep.source = FALSE))), recursive = FALSE),
    tinytest = unlist(lapply(tinytest_files(path),
                             function(f) as.list(parse(f, keep.source = FALSE))), recursive = FALSE),
    test_scripts = unlist(lapply(test_scripts(path),
                                 function(f) as.list(parse(f, keep.source = FALSE))), recursive = FALSE),
    examples = unlist(lapply(list.files(file.path(path, "man"), pattern = "\\.Rd$", full.names = TRUE), function(rd) {
      out <- tempfile(fileext = ".R")
      tryCatch({ tools::Rd2ex(rd, out, commentDontrun = TRUE); as.list(parse(out, keep.source = FALSE)) },
               error = function(e) list())
    }), recursive = FALSE),
    list())
  collect <- function(e) {
    if (is.character(e)) return(e)
    if (is.name(e)) return(as.character(e))
    if (is.call(e) || is.expression(e) || is.pairlist(e) || is.list(e)) {
      return(unlist(lapply(as.list(e), function(x) if (identical(x, quote(expr = ))) character() else collect(x))))
    }
    character()
  }
  unique(unlist(lapply(exprs, collect)))
}
