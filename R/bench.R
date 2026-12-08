#' Benchmark a port against its R original
#'
#' Runs [bench::mark()] on the largest recorded inputs and on the scaled-up
#' inputs, timing the preserved original (`.<fn>_r`) against the current
#' `fn`. Run [bn_verify()] first: benchmarking a port that gives wrong answers
#' is pointless. Writes `bench.json`.
#'
#' @inheritParams bn_verify
#' @param n_recorded Number of the largest recorded cases to include.
#' @param n_small Number of the smallest recorded cases to include as
#'   "small input" cases. They measure the cost of calling the port many
#'   times on tiny inputs (a caller looping over it, say), where the price of
#'   crossing into compiled code can exceed the work saved.
#' @param min_time Minimum time per expression passed to [bench::mark()].
#' @return The benchmark result (invisibly).
#' @export
bn_bench <- function(path = ".", fn, n_recorded = 2, min_time = 0.5, fresh = TRUE,
                     n_small = 2) {
  path <- normalizePath(path, mustWork = TRUE)
  res <- if (fresh && can_run_fresh()) {
    run_fresh("bench_impl", list(path = path, fn = fn, n_recorded = n_recorded,
                                 min_time = min_time, n_small = n_small))
  } else {
    bench_impl(path, fn, n_recorded, min_time, n_small)
  }
  print_bench(res)
  invisible(res)
}

bench_impl <- function(path, fn, n_recorded = 2, min_time = 0.5, n_small = 2) {
  old_wd <- setwd(sandbox_dir())
  on.exit(setwd(old_wd), add = TRUE)
  ns <- load_pkg(path)
  cdir <- candidate_dir(path, fn)
  oname <- orig_name(fn)
  if (!exists(oname, envir = ns, inherits = FALSE)) {
    stop(sprintf("No %s() found: keep the original R implementation under that name (see CONTEXT.md).", oname),
         call. = FALSE)
  }
  verify_file <- file.path(cdir, "verify.json")
  if (!file.exists(verify_file) || read_json(verify_file)$status != "pass") {
    warning("verify.json is missing or not passing; benchmark results may be meaningless.", call. = FALSE)
  }
  # In its own copy of the package, so that recursion and helpers reach the
  # original and not the port.
  old_fn <- get(oname, envir = isolated_originals(ns))
  new_fn <- ns[[fn]]

  recorded <- load_cases(file.path(cdir, "calls"))
  sizes <- vapply(recorded, function(c) as.numeric(utils::object.size(c$args)), 0)
  big <- utils::head(order(-sizes), n_recorded)
  ok <- vapply(recorded, function(c) is.null(c$expected$error), logical(1))
  # Tiny inputs: what a caller that loops over the function pays per call.
  # Only genuinely tiny inputs count: at most 2 KB, or 5% of the largest call.
  tiny <- sizes <= max(2048, 0.05 * max(sizes))
  candidates <- setdiff(order(sizes), big)
  small <- utils::head(candidates[ok[candidates] & tiny[candidates]], n_small)
  small_cases <- lapply(recorded[small], function(c) { c$kind <- "small"; c })
  cases <- c(recorded[big], load_cases(file.path(cdir, "scale")), small_cases)
  cases <- Filter(function(c) is.null(c$expected$error), cases)

  rows <- lapply(cases, function(case) {
    args <- case$args
    # A case the original needs over a second for is timed a few times, without
    # the extra memory-profiling run: repeating it until min_time is met (and
    # then once more for memory) is minutes for nothing.
    slow <- (case$time_s %||% case$original_time_s %||% 0) > 1
    bm <- bench::mark(
      exprs = list(old = quote(do.call(old_fn, args)), new = quote(do.call(new_fn, args))),
      env = environment(), check = FALSE, min_time = if (slow) 0 else min_time,
      min_iterations = if (slow) 2L else 1L,
      max_iterations = if (slow) 3L else 10000L, filter_gc = FALSE,
      memory = capabilities("profmem") && !slow
    )
    med <- as.numeric(bm$median)
    mem <- as.numeric(bm$mem_alloc)
    list(
      case = case$id, kind = case$kind, label = case$label %||% case$id,
      input = largest_input(args),
      old_median_s = med[1], new_median_s = med[2],
      speedup = round(med[1] / med[2], 2),
      old_mem_bytes = mem[1], new_mem_bytes = mem[2],
      old_n_gc = sum(bm$n_gc[1]), new_n_gc = sum(bm$n_gc[2])
    )
  })
  is_small <- vapply(rows, function(r) identical(r$kind, "small"), logical(1))
  med <- function(r) if (length(r)) round(stats::median(vapply(r, `[[`, 0, "speedup")), 2) else NA
  small_speedup <- med(rows[is_small])
  res <- list(
    fn = fn, created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    r_version = R.version.string, cases = rows,
    median_speedup = med(rows[!is_small]),
    flat_scaled = sum(vapply(cases, function(c) isTRUE(c$flat), logical(1))),
    small_call_speedup = small_speedup,
    small_call_warning = small_call_warning(small_speedup)
  )
  write_json(res, file.path(cdir, "bench.json"))
  res
}

# What to tell the user when the port is not clearly faster on tiny inputs.
small_call_warning <- function(speedup) {
  if (is.null(speedup) || is.na(speedup)) return(NULL)
  if (speedup < 1) {
    return(paste("The port is SLOWER than the R original on tiny inputs: the cost of crossing into compiled code",
                 "is larger than the work. Anything that calls this function many times on small inputs (a loop in the",
                 "package or in user code) will get slower. Options: port the loop caller instead, or have the wrapper",
                 "use the R original below a size threshold."))
  }
  if (speedup < 1.5) {
    return("The port is only marginally faster on tiny inputs; callers that loop over it will see little benefit.")
  }
  NULL
}

largest_input <- function(args) {
  if (!length(args)) return("no arguments")
  lens <- vapply(args, function(a) as.numeric(NROW(a)), 0)
  i <- which.max(lens)
  nm <- names(args)[i] %||% ""
  sprintf("%s length %s", if (nzchar(nm)) nm else paste0("arg ", i), format(lens[i], big.mark = ",", scientific = FALSE))
}

fmt_time <- function(s) {
  if (is.na(s)) return("NA")
  if (s < 1e-6) sprintf("%.0fns", s * 1e9)
  else if (s < 1e-3) sprintf("%.1fus", s * 1e6)
  else if (s < 1) sprintf("%.1fms", s * 1e3)
  else sprintf("%.2fs", s)
}

print_bench <- function(res) {
  cat(sprintf("\nbottleneck bench: %s (median speedup %sx%s)\n", res$fn, res$median_speedup,
              if (!is.null(res$small_call_speedup) && !is.na(res$small_call_speedup))
                sprintf(", tiny inputs %sx", res$small_call_speedup) else ""))
  cat(sprintf("  %-22s %-24s %10s %10s %8s\n", "case", "input", "old", "new", "speedup"))
  for (r in res$cases) {
    cat(sprintf("  %-22s %-24s %10s %10s %7.1fx%s\n", r$label, r$input,
                fmt_time(r$old_median_s), fmt_time(r$new_median_s), r$speedup,
                if (identical(r$kind, "small")) "  (small input)" else ""))
  }
  if (!is.null(res$small_call_warning)) cat("  WARNING:", res$small_call_warning, "\n")
  if (isTRUE(res$flat_scaled > 0)) {
    cat(sprintf("  NOTE: %d scaled case(s) take the original no longer than smaller ones, so they don't show behaviour on large inputs.\n",
                res$flat_scaled))
  }
  invisible()
}
