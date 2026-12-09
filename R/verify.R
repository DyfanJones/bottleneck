#' Verify a port against recorded calls
#'
#' Reloads the package (rebuilding compiled code), replays every recorded,
#' edge and scaled case through the current `fn`, and compares with what the
#' original R implementation returned. It then makes up further calls by
#' changing recorded arguments at random (several changes at once, at any depth,
#' attributes included) and compares the two on those, which finds mistakes that
#' only show for unusual combinations. Writes `verify.json`, designed for a
#' coding agent to act on: each failure gives the case, a short description of
#' the inputs, expected vs actual and a diff.
#'
#' Rules for "the same":
#' * if the original errored, the port must error (messages may differ),
#' * otherwise the port must not error, `typeof()` and `class()` must match,
#'   and values must be equal within `tolerance` with attributes checked,
#' * a different number of warnings is reported as a note, not a failure,
#' * if the original failed on every recorded call, the result is
#'   `inconclusive` rather than `pass`.
#'
#' Random cases are judged more loosely, because made-up input is often
#' nonsense: only calls where the original **returned a value** can fail, and
#' not when a whole argument is a kind of value no recorded call passed there (a
#' string for a number, say). The other differences become notes. Differing calls
#' are shrunk and saved in `candidates/<fn>/random/`, and kept in
#' `candidates/<fn>/found/` to be replayed by every later run while the original
#' is unchanged. The comparison is skipped
#' when the original is random or does file, network or other side effects.
#'
#' @inheritParams bn_record
#' @param tolerance Numeric tolerance passed to [all.equal()].
#' @param max_failures How many failures to describe in full.
#' @param random How many random cases to try (0 turns the comparison off).
#'   It stops early after `random_budget` seconds or 25 differing cases.
#' @param seed Seed for the random cases: the same seed and recordings give the
#'   same cases. Try other seeds for more coverage.
#' @param random_budget Longest time to spend on random cases, in seconds.
#' @param fresh Run in a fresh R process (recommended: compiled code is
#'   rebuilt and reloaded cleanly). Falls back to the current session if
#'   bottleneck isn't installed.
#' @return The verify result (invisibly).
#' @export
bn_verify <- function(path = ".", fn, tolerance = 1e-9, max_failures = 5,
                      fresh = TRUE, random = 20000, seed = 1, random_budget = 30) {
  path <- normalizePath(path, mustWork = TRUE)
  if (!dir.exists(file.path(candidate_dir(path, fn), "calls"))) {
    stop("No recordings for '", fn, "'. Run bn_record() or bn_port() first.", call. = FALSE)
  }
  res <- if (fresh && can_run_fresh()) {
    progress <- tempfile("bn-progress-")
    tryCatch(
      run_fresh("verify_impl", list(path = path, fn = fn, tolerance = tolerance,
                                    max_failures = max_failures, progress = progress,
                                    random = random, seed = seed,
                                    random_budget = random_budget)),
      error = function(e) {
        # Exit status >= 128 means the process was killed by a signal
        # (segfault, abort); anything else is an ordinary R error.
        if (inherits(e, "bn_fresh_failed") && e$status >= 128) {
          crash_result(path, fn, progress, conditionMessage(e))
        } else {
          stop(e)
        }
      })
  } else {
    verify_impl(path, fn, tolerance, max_failures, random = random, seed = seed,
                random_budget = random_budget)
  }
  print_verify(res)
  invisible(res)
}

verify_impl <- function(path, fn, tolerance = 1e-9, max_failures = 5, progress = NULL,
                        random = 20000, seed = 1, random_budget = 30) {
  ns <- load_pkg(path)
  cdir <- candidate_dir(path, fn)
  f <- ns[[fn]]
  ported <- exists(orig_name(fn), envir = ns, inherits = FALSE)

  recorded <- load_cases(file.path(cdir, "calls"))
  # Calls on which the original itself returned something: without any, there is
  # nothing a port could be shown to get right.
  succeeded <- sum(vapply(recorded, function(c) is.null(c$expected$error), logical(1)))
  original <- get0(orig_name(fn), envir = ns, inherits = FALSE)
  cases <- c(recorded,
             load_cases(file.path(cdir, "edge")),
             load_cases(file.path(cdir, "scale")),
             if (ported) found_cases(cdir, original))

  failures <- list()
  notes <- character()
  counts <- list()
  n_fail <- 0L
  advisory <- character(); quiet <- NULL
  warn_mismatch <- 0L
  lost_class <- character(); n_lost <- 0L
  for (case in cases) {
    # If the compiled code takes the process down, this says which case did.
    if (!is.null(progress)) writeLines(c(case$id, case$label %||% ""), progress)
    k <- case$kind
    counts[[k]] <- counts[[k]] %||% list(total = 0L, passed = 0L)
    counts[[k]]$total <- counts[[k]]$total + 1L
    actual <- run_capture(f, case$args)
    cmp <- compare_outcome(case$expected, actual, tolerance)
    if (length(case$expected$warnings) != length(actual$warnings)) {
      warn_mismatch <- warn_mismatch + 1L
    }
    if (length(cmp$lost_class)) {
      lost_class <- union(lost_class, cmp$lost_class); n_lost <- n_lost + 1L
    }
    if (cmp$ok) {
      counts[[k]]$passed <- counts[[k]]$passed + 1L
      if (!is.null(cmp$note)) notes <- c(notes, sprintf("%s: %s", case$id, cmp$note))
    } else if (isTRUE(case$advisory)) {
      counts[[k]]$passed <- counts[[k]]$passed + 1L
      advisory <- c(advisory, sprintf("%s (%s): the original accepts this input, the port does not", case$id, case$label))
    } else {
      n_fail <- n_fail + 1L
      if (length(failures) < max_failures) {
        failures[[length(failures) + 1L]] <- list(
          case = case$id, kind = k, label = case$label %||% NULL,
          reason = cmp$reason,
          args = lapply(case$args, describe_obj),
          expected = outcome_text(case$expected),
          actual = outcome_text(actual),
          diff = cmp$diff
        )
      }
    }
  }
  total <- length(cases)
  # Only worth it once the fixed cases pass: those failures are simpler to fix.
  if (ported && random > 0) {
    if (n_fail > 0) {
      notes <- c(notes, "random comparison not run: fix the failures above first")
    } else {
      r <- random_compare(path, ns, fn, f, tolerance, random, seed, random_budget, progress)
      counts$random <- list(total = r$compared, passed = r$compared - r$differed)
      total <- total + r$compared
      n_fail <- n_fail + r$differed
      failures <- c(failures, utils::head(r$failures, max_failures - length(failures)))
      notes <- c(r$note, notes)
      quiet <- r$quiet
    }
  }

  if (!is.null(quiet)) {
    notes <- c(notes, sprintf("quiet divergence: %d random case(s) the original rejects with an error and the port accepts", quiet$count))
  }
  if (n_lost) {
    notes <- c(notes, sprintf("error class lost on %d case(s): the original raises %s, the port does not",
                              n_lost, paste(lost_class, collapse = ", ")))
  }
  if (length(advisory)) {
    notes <- c(notes, sprintf("advisory (not a failure): %d wrong-type input(s) accepted by the original but not by the port, e.g. %s",
                              length(advisory), advisory[1]))
  }
  if (warn_mismatch) {
    notes <- c(notes, sprintf("%d cases raised a different number of warnings than the original", warn_mismatch))
  }

  if (!ported) {
    notes <- c(notes, sprintf("not ported yet: no %s() found, so this compared the R original with itself", orig_name(fn)))
  }

  evidence <- evidence_rating(counts, succeeded)
  status <- if (n_fail > 0) "fail" else if (!ported) "not_ported"
            else if (!succeeded) "inconclusive" else "pass"
  if (status == "inconclusive") {
    notes <- c(sprintf(paste0("the original failed on all %d recorded call(s), so a port that only errors would look the ",
                              "same: record calls where %s() works on its own, or don't port it"), length(recorded), fn), notes)
  }
  res <- list(
    fn = fn, status = status, ported = ported,
    created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    total = total, passed = total - n_fail, failed = n_fail, seed = seed,
    by_kind = counts, evidence = evidence,
    failures = failures, quiet = quiet,
    lost_error_class = if (n_lost) list(count = n_lost, classes = as.list(lost_class)),
    notes = utils::head(unique(notes), 20)
  )
  write_json(res, file.path(cdir, "verify.json"))
  if (status == "pass") {
    try(bn_status(path, fn, "verified"), silent = TRUE)
  } else if (status == "fail" && candidate_status(path, fn) %in% c("pending", "verified")) {
    try(bn_status(path, fn, "in_progress"), silent = TRUE)
  }
  res
}

# The verification process died (segfault, abort from an uncaught C++ or Rust
# panic). Say which case was running, so the agent can fix that input.
crash_result <- function(path, fn, progress, why) {
  last <- if (file.exists(progress)) readLines(progress, warn = FALSE) else character()
  id <- if (length(last)) last[1] else NA_character_
  label <- if (length(last) > 1) last[2] else ""
  res <- list(
    fn = fn, status = "crash", ported = TRUE,
    created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    total = 0L, passed = 0L, failed = 1L, by_kind = list(),
    evidence = list(level = "weak", recorded = 0L, edge = 0L, scale = 0L, reasons = character()),
    failures = list(list(
      case = id, kind = "crash", label = label,
      reason = "the R process crashed while running this case",
      args = list(), expected = "", actual = "process crash",
      diff = c("Likely an uncaught C++ exception, a Rust panic across the FFI boundary, or an out-of-bounds access.",
               "Check argument types and lengths before using them, and turn failures into R errors (Rcpp::stop, cpp11::stop, Rf_error, savvy_err!).",
               why))),
    notes = character())
  write_json(res, file.path(candidate_dir(path, fn), "verify.json"))
  res
}

# How much a pass is worth. A port that passes 1 case has proved little, and
# the tool should say so instead of printing PASS.
evidence_rating <- function(counts, succeeded = counts$recorded$total %||% 0L) {
  n <- function(k) counts[[k]]$total %||% 0L
  # only recorded calls the original completed say what a port should return
  rec <- succeeded; edge <- n("edge"); scale <- n("scale"); random <- n("random")
  reasons <- character()
  if (rec < 5) reasons <- c(reasons, sprintf("only %d recorded call(s) that the original completes; record a workload that calls it with more varied inputs", rec))
  if (edge < 5) reasons <- c(reasons, sprintf("only %d derived edge case(s)", edge))
  if (scale == 0) reasons <- c(reasons, "no scaled cases, so large-input behaviour is untested")
  level <- if (rec < 5 || edge < 5) "weak"
           else if (rec >= 20 && edge >= 20 && scale >= 1) "strong"
           else "ok"
  list(level = level, recorded = rec, edge = edge, scale = scale, random = random,
       reasons = reasons)
}

compare_outcome <- function(expected, actual, tolerance) {
  if (!is.null(expected$error)) {
    if (is.null(actual$error)) {
      return(list(ok = FALSE, reason = "expected an error, got a value",
                  diff = paste("original error:", expected$error$message)))
    }
    note <- if (!identical(expected$error$message, actual$error$message)) "error message differs" else NULL
    # a caller's tryCatch() matches on class. The plain stop() classes are not
    # counted: compiled errors carry their own, and nothing is lost by that.
    lost <- setdiff(unlist(expected$error$class),
                    c(unlist(actual$error$class), "simpleError", "error", "condition"))
    return(list(ok = TRUE, note = note, lost_class = lost))
  }
  if (!is.null(actual$error)) {
    return(list(ok = FALSE, reason = "unexpected error",
                diff = paste("error:", actual$error$message)))
  }
  e <- expected$value; a <- actual$value
  if (identical(e, a)) return(list(ok = TRUE))
  if (!identical(typeof(e), typeof(a))) {
    return(list(ok = FALSE, reason = sprintf("type differs: expected %s, got %s", typeof(e), typeof(a)),
                diff = value_diff(e, a, tolerance = tolerance)))
  }
  if (!identical(class(e), class(a))) {
    return(list(ok = FALSE, reason = sprintf("class differs: expected %s, got %s",
                                             paste(class(e), collapse = "/"), paste(class(a), collapse = "/")),
                diff = value_diff(e, a, tolerance = tolerance)))
  }
  ae <- all.equal(e, a, tolerance = tolerance, check.attributes = TRUE)
  if (isTRUE(ae)) return(list(ok = TRUE))
  list(ok = FALSE, reason = "values differ", diff = value_diff(e, a, ae, tolerance = tolerance))
}

value_diff <- function(e, a, ae = NULL, tolerance = 1e-9) {
  if (requireNamespace("waldo", quietly = TRUE)) {
    d <- waldo::compare(e, a, x_arg = "expected", y_arg = "actual", max_diffs = 5,
                        tolerance = tolerance)
    out <- unlist(strsplit(paste(as.character(d), collapse = "\n"), "\n"))
  } else {
    out <- if (is.null(ae)) as.character(all.equal(e, a)) else as.character(ae)
  }
  out <- gsub("\033\\[[0-9;]*m", "", out)  # strip ANSI colour
  utils::head(c(precise_diff(e, a, tolerance), out), 15)
}

# Numbers that differ past the printed digits look identical (and waldo gives up
# on them): show the first few at full precision.
precise_diff <- function(e, a, tolerance) {
  if (!is.numeric(e) || !is.numeric(a) || length(e) != length(a)) return(character())
  rel <- abs(a - e) / pmax(abs(e), .Machine$double.xmin)
  i <- utils::head(which(is.finite(rel) & rel > tolerance), 3)
  if (!length(i)) return(character())
  sprintf("element %d: expected %.17g, actual %.17g (relative difference %.2g)", i, e[i], a[i], rel[i])
}

outcome_text <- function(o) {
  if (!is.null(o$error)) return(paste("error:", o$error$message))
  describe_obj(o$value)
}

print_verify <- function(res) {
  cat(sprintf("\nbottleneck verify: %s -> %s (%d/%d passed)\n", res$fn,
              toupper(res$status), res$passed, res$total))
  if (!is.null(res$quiet) && length(res$quiet$count)) {
    cat(sprintf(paste0("  QUIET DIVERGENCE: on %d random input(s) of a kind the recorded calls passed, the original\n",
                       "  raises an error and the port returns a value. Callers that rely on the error will behave\n",
                       "  differently. Examples (the verdict is capped at 'review' until this is settled):\n"),
                res$quiet$count))
    for (e in res$quiet$examples) {
      cat(sprintf("    %s\n      original: error: %s\n      port:     %s\n      saved:    %s\n",
                  paste(sprintf("%s = %s", names(e$args), unlist(e$args)), collapse = ", "),
                  e$original_error, e$port_returned, e$file))
    }
  }
  for (f in res$failures) {
    cat(sprintf("  %s [%s]: %s\n", f$case, f$kind, f$reason))
    if (identical(f$kind, "crash") && length(f$label) && nzchar(f$label)) cat("     ", f$label, "\n")
    if (!is.null(f$file)) cat(sprintf("      smallest differing arguments: %s\n", f$file))
  }
  ev <- res$evidence
  if (!is.null(ev)) {
    cat(sprintf("  evidence: %s (%d recorded, %d edge, %d scaled, %d random)\n", ev$level,
                ev$recorded, ev$edge, ev$scale, ev$random %||% 0L))
    if (identical(ev$level, "weak") && identical(res$status, "pass")) {
      cat("  WEAK: passing is not strong evidence of equivalence.\n")
      for (r in ev$reasons) cat("    -", r, "\n")
    }
  }
  for (n in utils::head(res$notes, 5)) cat("  note:", n, "\n")
  cat("Details in .bottleneck/candidates/", res$fn, "/verify.json\n", sep = "")
  invisible()
}

# Fresh-process execution ------------------------------------------------------

can_run_fresh <- function() {
  # A development session (load_all) would start the *installed* copy, which
  # may be an older version of this code.
  !isTRUE(tryCatch(pkgload::is_dev_package("bottleneck"), error = function(e) FALSE)) &&
    nzchar(system.file(package = "bottleneck")) &&
    nzchar(Sys.which("Rscript")) &&
    !isTRUE(getOption("bottleneck.in_fresh"))
}

run_fresh <- function(fun, args) {
  in_file <- tempfile(fileext = ".rds")
  out_file <- tempfile(fileext = ".rds")
  saveRDS(list(fun = fun, args = args), in_file)
  script <- sprintf(paste0(
    "options(bottleneck.in_fresh = TRUE); job <- readRDS('%s'); ",
    "res <- do.call(getFromNamespace(job$fun, 'bottleneck'), job$args); ",
    "saveRDS(res, '%s')"), in_file, out_file)
  err_file <- tempfile(fileext = ".err")
  status <- system2("Rscript", c("-e", shQuote(script)), stderr = err_file)
  show_child_messages(err_file)
  if (status != 0 || !file.exists(out_file)) {
    stop(structure(class = c("bn_fresh_failed", "error", "condition"), list(
      message = paste0("Fresh R process failed (status ", status,
                       "). Re-run with fresh = FALSE to debug."),
      call = NULL, status = status)))
  }
  readRDS(out_file)
}

# What the fresh process wrote to stderr. After a crash R dumps the whole call
# stack, source of bottleneck's functions included: keep only what crashed.
show_child_messages <- function(file) {
  if (!file.exists(file)) return(invisible())
  lines <- readLines(file, warn = FALSE)
  at <- grep("*** caught ", lines, fixed = TRUE)[1]
  if (!is.na(at)) lines <- lines[seq_len(min(length(lines), at + 1L))]
  if (length(lines)) cat(lines, file = stderr(), sep = "\n")
  invisible()
}
