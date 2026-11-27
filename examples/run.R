# Run the examples corpus: for each package with a known bottleneck, draft a
# workload, scan, check the scan picks the known function, port it with the
# reference implementation, verify, benchmark, and compare the scan's predicted
# ceiling with what was measured. Writes examples/RESULTS.md.
#
#   Rscript examples/run.R            # all examples
#   Rscript examples/run.R sieve      # one
#
# The reference implementations (examples/*/reference) stand in for the coding
# agent: bottleneck itself never reads them.

args <- commandArgs(TRUE)
root <- normalizePath(if (file.exists("examples/run.R")) "examples" else dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
suppressMessages(if (file.exists(file.path(root, "..", "DESCRIPTION"))) devtools::load_all(file.path(root, ".."), quiet = TRUE) else library(bottleneck))

expected <- list(
  sieve = "sieve", editdist = "edit_distance", bilinear = "bilinear", rolling = "rolling_sd")
if (length(args)) expected <- expected[args]

quiet <- function(expr) { r <- NULL; utils::capture.output(suppressMessages(r <- force(expr))); r }

run_one <- function(name, fn) {
  work <- file.path(tempdir(), name)
  unlink(work, recursive = TRUE)
  file.copy(file.path(root, name, "pkg"), tempdir(), recursive = TRUE)
  file.rename(file.path(tempdir(), "pkg"), work)
  t0 <- Sys.time()
  quiet(bn_workload(work, target_s = 3))
  quiet(bn_scan(work))
  sc <- jsonlite::read_json(file.path(work, ".bottleneck", "scan.json"), simplifyVector = FALSE)
  cand <- Filter(function(c) identical(c$fn, fn), sc$candidates)
  cand <- if (length(cand)) cand[[1]] else NULL
  rank <- match(fn, vapply(sc$candidates, `[[`, "", "fn"))
  picked <- !is.null(cand) && identical(cand$recommendation, "port")
  out <- list(example = name, fn = fn, rank = rank, recommendation = cand$recommendation %||% "absent",
              share = cand$share %||% NA, ceiling_low = cand$ceiling_low %||% NA, ceiling = cand$ceiling %||% NA,
              workload_s = sc$total_time_s %||% NA, picked = picked, verified = NA, fn_speedup = NA,
              e2e_speedup = NA, e2e_ok = NA)
  if (is.null(cand)) return(out)
  quiet(bn_port(work, fn, backend = "c"))
  ref <- file.path(root, name, "reference", paste0(fn, ".c"))
  file.copy(ref, file.path(work, "src", paste0(fn, ".c")), overwrite = TRUE)
  v <- quiet(bn_verify(work, fn))
  out$verified <- identical(v$status, "pass")
  b <- quiet(bn_bench(work, fn))
  out$fn_speedup <- b$median_speedup %||% NA
  quiet(bn_report(work, reps = 3))
  e2e <- jsonlite::read_json(file.path(work, ".bottleneck", "end_to_end.json"))
  out$e2e_speedup <- e2e$speedup
  # the measured end-to-end gain must not beat the scan's upper ceiling (10% slack: the share is a sampled estimate, about 3 points of noise)
  out$e2e_ok <- is.na(out$ceiling) || out$e2e_speedup <= out$ceiling * 1.10
  out$seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  out
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
res <- lapply(names(expected), function(n) tryCatch(run_one(n, expected[[n]]),
  error = function(e) list(example = n, fn = expected[[n]], error = conditionMessage(e))))
for (r in res) if (!is.null(r$error)) cat("ERROR in", r$example, ":", r$error, "\n")

fmt <- function(x, d = 2) if (is.null(x) || is.na(x)) "-" else format(round(x, d), nsmall = d)
rows <- vapply(Filter(function(r) is.null(r$error), res), function(r) sprintf(
  "| %s | `%s` | %s | %s | %s%% | %s-%sx | %sx | %sx | %s | %ss |", r$example, r$fn,
  r$recommendation, r$rank %||% "-", fmt(100 * (r$share %||% NA), 0), fmt(r$ceiling_low), fmt(r$ceiling),
  fmt(r$fn_speedup, 1), fmt(r$e2e_speedup), if (isTRUE(r$verified)) "pass" else "FAIL", fmt(r$seconds %||% NA, 0)), "")
lines <- c("# Examples results", "",
  sprintf("Generated %s, %s. Each example is a small package with a known bottleneck;", format(Sys.time(), "%Y-%m-%d"), R.version.string),
  "the workload is drafted by `bn_workload()` from the package's own examples, the port is the reference",
  "implementation in `examples/<name>/reference/`.", "",
  "| example | known bottleneck | scan says | rank | share | predicted ceiling | function speedup | end-to-end speedup | verify | run time |",
  "|---|---|---|---|---|---|---|---|---|---|", rows, "",
  "Checks: the scan recommends the known function (`port`); verification passes; measured end-to-end speedup",
  "does not exceed the scan's upper ceiling by more than 10% (the share is a sampled estimate; run to run it moves about 3 points,",
  "which at a 20-25% share is 0.05-0.1x on the ceiling).")
writeLines(lines, file.path(root, "RESULTS.md"))
cat(paste(lines, collapse = "\n"), "\n")
ok <- all(vapply(res, function(r) is.null(r$error) && isTRUE(r$picked) && isTRUE(r$verified) && isTRUE(r$e2e_ok), NA))
cat(if (ok) "\nALL CHECKS PASSED\n" else "\nSOME CHECKS FAILED\n")
if (!ok) quit(status = 1)
