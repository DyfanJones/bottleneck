# Drafting a workload -----------------------------------------------------------
#
# A scan is only as good as the workload it profiles. The package's tests are
# small (they check answers, not speed). `bn_workload()` drafts a bigger one
# from the package's own documented examples: it runs them, drops what fails or
# only draws plots, tries each one with its numbers scaled up, and repeats the
# lot until the workload runs for a few seconds. The result is a plain script
# in .bottleneck/workload.R for a person to read and edit; it knows nothing about
# how big the real inputs are, so it says so.

#' Draft a workload from a package's examples
#'
#' Writes `.bottleneck/workload.R`, which [bn_scan()] then uses. The draft is
#' built from the `\examples{}` in `man/`: examples that fail are dropped,
#' plotting calls are removed, and each example is tried again with every
#' whole number of 10 or more multiplied by `size` (kept only if it still runs
#' and doesn't take too long). The whole set is repeated until it runs for about
#' `target_s` seconds. Read the file afterwards and replace anything that
#' doesn't look like how people use the package: the draft can't know your real
#' input sizes.
#'
#' @param path Path to the package source.
#' @param target_s Aim for a workload of about this many seconds.
#' @param size Factor to multiply whole numbers of 10 or more by (1 = leave
#'   the examples as they are).
#' @param max_example_s Longest a single scaled example may take; slower ones
#'   keep their original size.
#' @param overwrite Replace an existing `.bottleneck/workload.R`.
#' @return The path of the script, invisibly.
#' @export
bn_workload <- function(path = ".", target_s = 3, size = 10, max_example_s = 1,
                        overwrite = FALSE) {
  path <- normalizePath(path, mustWork = TRUE)
  out <- bn_dir(path, "workload.R")
  if (file.exists(out) && !overwrite) {
    stop("A workload already exists at ", out, ". Use overwrite = TRUE to replace it.",
         call. = FALSE)
  }
  ns <- load_pkg(path)
  pkg <- environmentName(ns)
  msg("drafting a workload for %s from its examples", pkg)
  # time the examples the way the scan will see them: byte-compiled
  fns <- ns_functions(ns)
  restore <- replace_functions(ns, stats::setNames(lapply(fns, function(n) compile_fn(get(n, envir = ns))), fns))
  on.exit(restore(), add = TRUE)

  rds <- list.files(file.path(path, "man"), pattern = "\\.Rd$", full.names = TRUE)
  if (!length(rds)) {
    stop("No man/*.Rd files, so there are no examples to build a workload from. ",
         "Write .bottleneck/workload.R by hand, or use the tests (bn_scan() does by default).",
         call. = FALSE)
  }
  plotting <- c(ls(asNamespace("graphics")), ls(asNamespace("grDevices")), "plot")
  blocks <- list()
  for (rd in rds) {
    ex <- tempfile(fileext = ".R")
    ok <- tryCatch({ tools::Rd2ex(rd, ex, commentDontrun = TRUE); TRUE }, error = function(e) FALSE)
    if (!ok || !file.exists(ex)) next
    exprs <- tryCatch(as.list(parse(ex, keep.source = FALSE)), error = function(e) list())
    exprs <- Filter(function(e) !uses_functions(e, c(plotting, "library", "require", "data", "demo", "readline", "browser")),
                    exprs)
    # one run filters the examples and times the ones that work
    kept <- keep_working(exprs, ns, cap = max(5, max_example_s * 5))
    exprs <- kept$exprs
    t0 <- kept$time
    if (!length(exprs) || is.na(t0)) next
    block <- list(exprs = exprs, t = t0, scaled = FALSE, orig = exprs, t_orig = t0)
    if (size > 1) {
      cand <- lapply(exprs, scale_literals, k = size)
      if (!identical(cand, exprs)) {
        t <- run_timed(cand, ns, cap = max_example_s)
        if (!is.na(t)) { block$exprs <- cand; block$t <- t; block$scaled <- TRUE }
      }
    }
    blocks[[basename(rd)]] <- block
  }
  # Scaling can make a few examples dominate. Undo it on the slowest first
  # until one pass fits in about 1.5x the target.
  total <- function() sum(vapply(blocks, `[[`, 0, "t"))
  for (nm in names(sort(vapply(blocks, `[[`, 0, "t"), decreasing = TRUE))) {
    if (total() <= 1.5 * target_s) break
    if (blocks[[nm]]$scaled) {
      blocks[[nm]]$exprs <- blocks[[nm]]$orig; blocks[[nm]]$t <- blocks[[nm]]$t_orig
      blocks[[nm]]$scaled <- FALSE
    }
  }
  # Still too long: drop the slowest examples (a draft that takes minutes is no use).
  dropped <- character()
  for (nm in names(sort(vapply(blocks, `[[`, 0, "t"), decreasing = TRUE))) {
    if (total() <= 1.5 * target_s || length(blocks) <= 1) break
    blocks[[nm]] <- NULL; dropped <- c(dropped, nm)
  }
  if (!length(blocks)) {
    stop("None of the examples ran cleanly, so there is nothing to draft a workload from. ",
         "Write .bottleneck/workload.R by hand.", call. = FALSE)
  }
  one_pass <- sum(vapply(blocks, `[[`, 0, "t"))
  reps <- as.integer(min(200, max(1, ceiling(target_s / max(one_pass, 1e-3)))))
  header <- c(
    sprintf("# Draft workload for %s, written by bottleneck::bn_workload().", pkg),
    "# Built from the examples in man/*.Rd. It does not know how big your real inputs",
    "# are: read it, and replace or resize anything that isn't how people use the package.",
    "# A call that fails stops the rest of its loop: keep risky calls in their own local().",
    sprintf("# One pass takes about %.2fs; it is repeated %d times to reach roughly %.1fs.",
            one_pass, reps, one_pass * reps),
    sprintf("# Whole numbers of 10 or more were multiplied by %g where the example still ran and fit the time budget.", size),
    if (length(dropped)) sprintf("# Left out because they were too slow for the budget: %s.", paste(dropped, collapse = ", ")),
    "",
    sprintf(".bn_reps <- %d", reps), "")
  body <- unlist(lapply(names(blocks), function(nm) {
    b <- blocks[[nm]]
    code <- vapply(b$exprs, function(e) paste(deparse(e, width.cutoff = 100L), collapse = "\n"), "")
    c(sprintf("# %s (%s)", nm, if (b$scaled) sprintf("numbers x%g", size) else "as written"),
      "for (.i in seq_len(.bn_reps)) local({", code, "})", "")
  }), use.names = FALSE)
  bn_ensure_dir(dirname(out))
  writeLines(c(header, body), out)
  msg("wrote %s: %d example file(s), %d scaled, about %.1fs per run (x%d repeats)",
      out, length(blocks), sum(vapply(blocks, `[[`, TRUE, "scaled")), one_pass * reps, reps)
  msg("read it before relying on it: it is a draft built from documentation, not from real usage")
  invisible(out)
}

# Does an expression call any of these functions?
uses_functions <- function(e, fns) {
  if (!is.call(e)) return(FALSE)
  h <- e[[1]]
  if (is.name(h) && as.character(h) %in% fns) return(TRUE)
  if (is.call(h) && any(as.character(h[[1]]) %in% c("::", ":::")) && as.character(h[[3]]) %in% fns) return(TRUE)
  any(vapply(as.list(e)[-1], function(a) !identical(a, quote(expr = )) && uses_functions(a, fns), logical(1)))
}

# Multiply whole numbers of 10 or more by k (set.seed() is left alone).
scale_literals <- function(e, k) {
  if (is.numeric(e) && length(e) == 1 && !is.na(e) && e >= 10 && e == round(e)) {
    return(if (is.integer(e)) as.integer(e * k) else e * k)
  }
  if (!is.call(e)) return(e)
  if (is.name(e[[1]]) && as.character(e[[1]]) %in% c("set.seed", "function")) return(e)
  for (i in seq_along(e)[-1]) {
    if (!empty_at(e, i) && !is.null(e[[i]])) e[[i]] <- scale_literals(e[[i]], k)
  }
  e
}

# Evaluate expressions in order in one environment and keep the ones that ran;
# later expressions often depend on earlier ones, so a failure only drops itself.
# Returns the kept expressions and the seconds they took (NA if the time cap was
# hit), so the examples need not be run again just to be timed.
keep_working <- function(exprs, ns, cap = 5) {
  env <- new.env(parent = ns)
  kept <- list(); total <- 0; t_start <- hires_time(); capped <- FALSE
  for (e in exprs) {
    if (hires_time() - t_start > cap) { capped <- TRUE; break }
    t0 <- hires_time()
    ok <- tryCatch({
      setTimeLimit(elapsed = max(0.1, cap - (t0 - t_start)), transient = TRUE)
      suppressMessages(suppressWarnings(utils::capture.output(eval(e, env))))
      TRUE
    }, error = function(err) {
      if (grepl("time limit", conditionMessage(err), fixed = TRUE)) capped <<- TRUE
      FALSE
    })
    setTimeLimit(elapsed = Inf)
    if (capped) break
    if (ok) { kept[[length(kept) + 1L]] <- e; total <- total + (hires_time() - t0) }
  }
  list(exprs = kept, time = if (capped) NA_real_ else total)
}

# Seconds to run the expressions in a fresh environment, NA if any fails or the
# time cap is hit.
run_timed <- function(exprs, ns, cap = 5) {
  env <- new.env(parent = ns)
  t0 <- hires_time()
  ok <- tryCatch({
    setTimeLimit(elapsed = cap, transient = TRUE)
    on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
    for (e in exprs) suppressMessages(suppressWarnings(utils::capture.output(eval(e, env))))
    TRUE
  }, error = function(err) FALSE)
  setTimeLimit(elapsed = Inf)
  if (ok) hires_time() - t0 else NA_real_
}
