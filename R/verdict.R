# Is a finished port worth keeping? -----------------------------------------------
#
# Advice only: nothing here changes what the package does. A port that passes
# verification can still be a bad idea (barely faster, slower on small inputs,
# checked against too few calls). The verdict says so in words and, when the
# answer is "revert", points at bn_unport(). Whoever or whatever is driving
# decides; the numbers are in `verify.json` and `bench.json`.

keep_speedup <- 1.5     # at least this much faster on large inputs to keep
revert_below <- 1.1     # under this, the port is not worth its complexity
keep_end_to_end <- 1.05 # the whole workload should gain at least this

# What the port does for the whole workload: measured, when bn_report() timed
# exactly this port, or else bounded by the share the function had in the scan.
end_to_end_gain <- function(path, fn, bench) {
  f <- bn_dir(path, "end_to_end.json")
  if (file.exists(f)) {
    e <- jsonlite::read_json(f, simplifyVector = TRUE)
    if (identical(as.character(unlist(e$ports)), fn)) return(list(speedup = e$speedup, how = "measured"))
  }
  before <- file.path(candidate_dir(path, fn), "before.json")
  if (!file.exists(before) || !isTRUE(bench$median_speedup > 0)) return(NULL)
  share <- jsonlite::read_json(before)$share
  list(speedup = 1 / (1 - min(0.99, share) * (1 - 1 / bench$median_speedup)), how = "estimated", share = share)
}

port_verdict <- function(verify, bench, whole = NULL) {
  if (is.null(verify)) {
    return(list(verdict = "not ready", reasons = "it has not been verified: run bn_verify()"))
  }
  if (identical(verify$status, "not_ported")) {
    return(list(verdict = "not ready", reasons = "nothing has been implemented yet"))
  }
  if (identical(verify$status, "inconclusive")) {
    return(list(verdict = "not ready",
                reasons = "verification is inconclusive: the original failed on every recorded call"))
  }
  if (!identical(verify$status, "pass")) {
    return(list(verdict = "not ready",
                reasons = sprintf("verification fails on %d of %d cases", verify$failed %||% NA, verify$total %||% NA)))
  }
  if (is.null(bench) || is.null(bench$median_speedup) || is.na(bench$median_speedup)) {
    return(list(verdict = "not ready", reasons = "it has not been timed: run bn_bench()"))
  }
  big <- bench$median_speedup
  tiny <- bench$small_call_speedup
  level <- verify$evidence$level %||% "unknown"
  reasons <- character(); verdict <- "keep"
  if (big < revert_below) {
    verdict <- "revert"
    reasons <- c(reasons, sprintf("only %.2gx faster on large inputs, not worth the compiled code", big))
  } else if (big < keep_speedup) {
    verdict <- "review"
    reasons <- c(reasons, sprintf("%.2gx faster on large inputs: modest (keeping needs %.1fx)", big, keep_speedup))
  }
  if (!is.null(tiny) && !is.na(tiny) && tiny < 1) {
    if (verdict == "keep") verdict <- "review"
    reasons <- c(reasons, sprintf("%.2gx on tiny inputs: callers that loop over it will get slower (port the caller instead, or use the R original below a size)", tiny))
  }
  if (identical(level, "weak")) {
    if (verdict == "keep") verdict <- "review"
    reasons <- c(reasons, "the evidence is weak (few recorded calls): a pass is not strong proof of equivalence")
  }
  q <- verify$quiet
  if (!is.null(q) && length(q$count) && isTRUE(q$count > 0)) {
    if (verdict == "keep") verdict <- "review"
    reasons <- c(reasons, sprintf("quiet divergence: on %d made-up input(s) the original errors and the port returns a value (see verify.json): decide whether callers rely on the error",
                                  as.integer(q$count)))
  }
  lost <- verify$lost_error_class
  if (!is.null(lost)) {
    if (verdict == "keep") verdict <- "review"
    reasons <- c(reasons, sprintf(paste("errors no longer have class %s: tryCatch() on it stops working, and skipping",
                                        "the original's message formatting can look like a speedup"),
                                  paste(unlist(lost$classes), collapse = ", ")))
  }
  if (!is.null(whole) && isTRUE(whole$speedup < keep_end_to_end)) {
    if (verdict == "keep") verdict <- "review"
    reasons <- c(reasons, sprintf("the whole workload only runs %.2fx faster (%s%s): probably not worth the compiled code",
                                  whole$speedup, whole$how,
                                  if (!is.null(whole$share)) sprintf(", the function was %.1f%% of it", 100 * whole$share) else ""))
  }
  if (!length(reasons)) reasons <- sprintf("%.2gx faster on large inputs, verified with %s evidence", big, level)
  list(verdict = verdict, reasons = reasons)
}

#' Is each port worth keeping?
#'
#' Reads the latest `verify.json` and `bench.json` of each candidate and says
#' `keep`, `review`, `revert` or `not ready`, with the reasons. It is advice: it
#' changes nothing. For `revert`, undo the port with [bn_unport()].
#'
#' @param path Path to the package source.
#' @param fn A function name, or `NULL` for every candidate.
#' @return A data frame of function, verdict and reasons (invisibly).
#' @export
bn_verdict <- function(path = ".", fn = NULL) {
  path <- normalizePath(path, mustWork = TRUE)
  fns <- fn %||% (if (dir.exists(bn_dir(path, "candidates"))) list.files(bn_dir(path, "candidates")) else character())
  rows <- lapply(fns, function(f) {
    cdir <- candidate_dir(path, f)
    if (!file.exists(file.path(cdir, "scaffold.json"))) return(NULL)      # not ported (any more)
    v <- if (file.exists(file.path(cdir, "verify.json"))) read_json(file.path(cdir, "verify.json")) else NULL
    b <- if (file.exists(file.path(cdir, "bench.json"))) jsonlite::read_json(file.path(cdir, "bench.json")) else NULL
    r <- port_verdict(v, b, end_to_end_gain(path, f, b))
    data.frame(fn = f, verdict = r$verdict, reasons = paste(r$reasons, collapse = "; "), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(out)) { cat("No ports in place.\n"); return(invisible(data.frame())) }
  for (i in seq_len(nrow(out))) {
    cat(sprintf("%-20s %-9s %s\n", out$fn[i], out$verdict[i], out$reasons[i]))
    if (out$verdict[i] == "revert") cat(sprintf("%-20s %-9s bn_unport(\"%s\") puts the original back\n", "", "", out$fn[i]))
  }
  invisible(out)
}
