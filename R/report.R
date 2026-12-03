#' Summarise all ports in a report for a pull request
#'
#' Collects each candidate's status, `verify.json` and `bench.json`, and
#' (optionally) runs the whole workload twice, with the preserved R originals
#' and with the ports, to measure the speedup users will actually see. Writes `.bottleneck/report.md`.
#'
#' @inheritParams bn_scan
#' @param end_to_end Time the full workload with and without the ports.
#' @param reps Number of end-to-end repetitions (median is reported).
#' @return Path to `report.md` (invisibly).
#' @export
bn_report <- function(path = ".", workload = NULL, end_to_end = TRUE, reps = 3) {
  path <- normalizePath(path, mustWork = TRUE)
  cands_dir <- bn_dir(path, "candidates")
  fns <- if (dir.exists(cands_dir)) list.files(cands_dir) else character()
  # Folders left behind (recordings only, or emptied by hand) are not ports.
  fns <- Filter(function(fn) any(file.exists(file.path(candidate_dir(path, fn),
    c("TASK.md", "verify.json", "bench.json")))), fns)
  pkg <- pkg_name(path)

  rows <- lapply(fns, function(fn) {
    cdir <- candidate_dir(path, fn)
    v <- if (file.exists(file.path(cdir, "verify.json"))) read_json(file.path(cdir, "verify.json")) else NULL
    b <- if (file.exists(file.path(cdir, "bench.json"))) jsonlite::read_json(file.path(cdir, "bench.json")) else NULL
    task <- file.path(cdir, "TASK.md")
    reason <- if (file.exists(task)) {
      r <- grep("^> abandoned: ", readLines(task, warn = FALSE), value = TRUE)
      if (length(r)) sub("^> abandoned: ", "", r[length(r)]) else NULL
    }
    list(fn = fn, status = candidate_status(path, fn), verify = v, bench = b,
         reason = reason, backend = tryCatch(bn_backend(path)$backend, error = function(e) "?"))
  })

  e2e <- NULL
  any_ported <- any(vapply(rows, function(r) isTRUE(r$verify$ported), logical(1)))
  if (end_to_end && any_ported) {
    wl <- resolve_workload(path, workload)
    ns <- load_pkg(path)
    time_it <- function(originals) {
      if (originals) {
        restore_ports <- use_originals(ns)
        on.exit(restore_ports())
      }
      vapply(seq_len(reps), function(i) {
        t0 <- hires_time(); run_workload(path, ns, wl); hires_time() - t0
      }, 0)
    }
    before <- stats::median(time_it(TRUE))
    after <- stats::median(time_it(FALSE))
    # the report is pasted into pull requests: no local paths for files in the package
    shown <- sub(paste0(path, "/"), "", describe_workload(wl), fixed = TRUE)
    ported <- vapply(Filter(function(r) isTRUE(r$verify$ported), rows), `[[`, "", "fn")
    e2e <- list(workload = shown, ports = I(ported), before_s = before, after_s = after,
                speedup = round(before / after, 2))
    write_json(e2e, bn_dir(path, "end_to_end.json"))
  }

  lines <- c(
    sprintf("# bottleneck report: %s", pkg), "",
    sprintf("Generated %s with %s.", format(Sys.time(), "%Y-%m-%d %H:%M"), R.version.string), "",
    if (!is.null(e2e)) c(
      "## End to end", "",
      sprintf("Workload (%s): **%s -> %s (%.2fx)**, median of %d runs, with the original R functions as the baseline.",
              e2e$workload, fmt_time(e2e$before_s), fmt_time(e2e$after_s), e2e$speedup, reps),
      if (grepl("workload\\.R$", e2e$workload)) c("",
        "The workload is a user-written script (`.bottleneck/workload.R`), so this speedup applies to that workload, not to every use of the package."),
      ""
    ),
    "## Ports", "",
    "| function | status | verified | median speedup | tiny inputs | largest input: old -> new | memory: old -> new | verdict |",
    "|---|---|---|---|---|---|---|---|",
    vapply(rows, report_row, "", path = path),
    ""
  )
  vd <- lapply(rows, function(r) if (r$status == "abandoned") NULL
               else c(r$fn, unlist(port_verdict(r$verify, r$bench, end_to_end_gain(path, r$fn, r$bench)))))
  vd <- Filter(function(x) !is.null(x) && x[2] != "not ready", vd)
  if (length(vd)) {
    lines <- c(lines, "## Verdicts", "",
      "Advice from the numbers above; nothing is switched off automatically. To undo a port: `bn_unport(path, \"fn\")`.", "",
      vapply(vd, function(x) sprintf("- `%s`: **%s**, %s", x[1], x[2], paste(x[-(1:2)], collapse = "; ")), ""), "")
  }
  abandoned <- Filter(function(r) r$status == "abandoned", rows)
  if (length(abandoned)) {
    lines <- c(lines, "## Abandoned", "",
               vapply(abandoned, function(r) sprintf("- `%s`: %s", r$fn, r$reason %||% "no reason given"), ""), "")
  }
  lines <- c(lines,
    "Equivalence with the R originals is also checked by the generated bottleneck tests in the package's test folder.")

  out <- bn_dir(path, "report.md")
  writeLines(unlist(lines), out)
  cat(paste(unlist(lines), collapse = "\n"), "\n")
  invisible(out)
}

report_row <- function(r, path) {
  verdict <- function(v, b) port_verdict(v, b, end_to_end_gain(path, r$fn, b))$verdict
  v <- r$verify
  verified <- if (is.null(v)) "not run" else sprintf("%s (%d/%d, evidence: %s)", v$status, v$passed,
                                                    v$total, v$evidence$level %||% "unknown")
  b <- r$bench
  if (is.null(b) || !length(b$cases)) {
    return(sprintf("| `%s` | %s | %s | - | - | - | - | %s |", r$fn, r$status, verified, verdict(v, b)))
  }
  cs <- b$cases
  # the case that takes longest in the original is the "largest input"
  last <- cs[[which.max(vapply(cs, function(c) c$old_median_s %||% 0, 0))]]
  mem <- function(x) if (is.null(x) || is.na(x)) "NA" else format(structure(x, class = "object_size"), units = "auto")
  tiny <- if (is.null(b$small_call_speedup) || is.na(b$small_call_speedup)) "-" else
    sprintf("%sx%s", b$small_call_speedup, if (!is.null(b$small_call_warning)) " (!)" else "")
  sprintf("| `%s` | %s | %s | %sx | %s | %s: %s -> %s | %s -> %s | %s |", r$fn, r$status, verified,
          b$median_speedup, tiny, last$input, fmt_time(last$old_median_s), fmt_time(last$new_median_s),
          mem(last$old_mem_bytes), mem(last$new_mem_bytes), verdict(v, b))
}
