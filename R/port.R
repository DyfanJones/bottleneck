#' Prepare a function for porting to compiled code
#'
#' Resolves the backend (argument, then `Config/bottleneck/backend` in
#' `DESCRIPTION`, then detection, then asks), records calls if that hasn't
#' been done, scaffolds the compiled-code plumbing with [bn_scaffold()], and
#' writes:
#'
#' * `.bottleneck/CONTEXT.md`: package-wide rules for the coding agent,
#' * `.bottleneck/candidates/<fn>/TASK.md`: the brief for this port,
#' * `tests/testthat/test-bottleneck-<fn>.R` plus a fixture, comparing the
#'   ported function against the preserved R original, so equivalence stays
#'   tested in CI after bottleneck is gone.
#'
#' bottleneck does not write the algorithm; that is the agent's job.
#'
#' @inheritParams bn_record
#' @param backend Optional backend override: one of `"extendr"`, `"savvy"`,
#'   `"rcpp"`, `"cpp11"`, `"c"`.
#' @param n_fixture Number of recorded cases to include in the test fixture.
#' @param fn Function to port. If omitted, the candidates [bn_scan()]
#'   recommended are used (see `n` and `confirm`).
#' @param n When `fn` is omitted, the most functions to prepare.
#' @param confirm When `fn` is omitted, `FALSE` (the default) only prints the
#'   plan. Porting rewrites source files, so nothing is changed until you pass
#'   `TRUE`.
#' @param scaffold Run [bn_scaffold()] to do the plumbing (wrapper, stub,
#'   registration, build check). `FALSE` writes only the briefs.
#' @return Path to `TASK.md` (invisibly).
#' @export
bn_port <- function(path = ".", fn = NULL, backend = NULL, workload = NULL,
                    n_fixture = 50, scaffold = TRUE, n = 3, confirm = FALSE) {
  path <- normalizePath(path, mustWork = TRUE)
  rb <- bn_backend(path, backend)
  if (is.null(fn)) {
    return(port_recommended(path, backend, workload, n_fixture, scaffold, n, confirm))
  }
  cdir <- candidate_dir(path, fn)
  loaded <- load_pkg(path)
  if (exists(fn, envir = loaded, inherits = FALSE) && is.function(loaded[[fn]]) &&
      !exists(orig_name(fn), envir = loaded, inherits = FALSE) &&
      is_binding(loaded[[fn]], ns_functions(loaded))) {
    stop("'", fn, "' only calls compiled code, so there is no R function to port.", call. = FALSE)
  }
  if (!file.exists(file.path(cdir, "signature.json"))) {
    bn_record(path, fn, workload = workload)
  }
  ns <- load_pkg(path)
  pkg <- environmentName(ns)

  note_scan_share(path, fn)

  # The brief is written from the original, so build it before the scaffold
  # renames the function.
  scaf <- NULL
  task_ns <- ns
  if (scaffold) {
    # as given: a detected backend must not be written to DESCRIPTION as a choice
    scaf <- bn_scaffold(path, fn, backend = backend, build = TRUE)
  }
  write_context(path, pkg, rb, scaffolded = scaffold)
  task <- write_task(path, task_ns, fn, rb, scaf)
  write_equivalence_test(path, pkg, fn, n_fixture)
  ensure_buildignore(path)
  msg("brief written to %s (backend: %s, from %s)",
      sub(paste0(path, "/"), "", task, fixed = TRUE), rb$backend, rb$source)
  invisible(task)
}

# The part of the workload the function had before it was ported: what bounds
# the end-to-end gain, and later scans no longer show it.
note_scan_share <- function(path, fn) {
  scan_file <- bn_dir(path, "scan.json")
  out <- file.path(candidate_dir(path, fn), "before.json")
  if (!file.exists(scan_file)) return(invisible())
  sc <- tryCatch(jsonlite::read_json(scan_file, simplifyVector = FALSE), error = function(e) NULL)
  c <- Filter(function(c) identical(c$fn, fn) && !identical(c$recommendation, "done"), sc$candidates)
  if (length(c)) write_json(list(share = c[[1]]$share), out)
  invisible()
}

# bn_port() without a function: prepare what the last scan recommended.
port_recommended <- function(path, backend, workload, n_fixture, scaffold, n, confirm) {
  scan_file <- bn_dir(path, "scan.json")
  if (!file.exists(scan_file)) {
    stop("No scan to choose from. Run bn_scan() first, or name a function: bn_port(path, \"fn\").",
         call. = FALSE)
  }
  sc <- jsonlite::read_json(scan_file, simplifyVector = FALSE)
  cands <- sc$candidates
  pick <- Filter(function(c) identical(c$recommendation, "port") &&
                   candidate_status(path, c$fn) %in% c("new", "pending"), cands)
  chosen <- utils::head(vapply(pick, `[[`, "", "fn"), n)
  skipped <- Filter(function(c) !(c$fn %in% chosen), cands)

  cat(sprintf("\nbottleneck port plan (%s, from the scan of %s):\n",
              backend_label(bn_backend(path, backend)$backend), sc$created))
  if (!length(chosen)) {
    cat("  Nothing is recommended. See .bottleneck/SCAN.md for why (workload size, blockers, shares).\n")
    return(invisible(character()))
  }
  for (c in pick[seq_along(chosen)]) {
    cat(sprintf("  port  %-22s %5.1f%% of the workload removable, ceiling %.2fx\n", c$fn,
                100 * (c$removable_share %||% c$adjusted_share %||% c$share), c$ceiling %||% NA))
  }
  for (c in utils::head(skipped, 8)) {
    later <- identical(c$recommendation, "port")
    cat(sprintf("  %-5s %-22s %s\n", if (later) "later" else "skip", c$fn,
                if (later) sprintf("recommended, but beyond n = %d: %s", n, c$reason) else (c$reason %||% c$recommendation)))
  }
  if (!confirm) {
    cat("\nNothing was changed. Porting rewrites source files and adds native code.\n",
        "Run bn_port(path, confirm = TRUE) to prepare these, or name one function.\n", sep = "")
    return(invisible(chosen))
  }
  for (f in chosen) bn_port(path, f, backend = backend, workload = workload,
                            n_fixture = n_fixture, scaffold = scaffold)
  invisible(chosen)
}

backend_label <- function(b) {
  c(extendr = "Rust (extendr)", savvy = "Rust (savvy)", rcpp = "C++ (Rcpp)",
    cpp11 = "C++ (cpp11)", c = "C")[[b]]
}

# Status ------------------------------------------------------------------------

statuses <- c("pending", "in_progress", "verified", "merged", "abandoned")

candidate_status <- function(path, fn) {
  task <- file.path(candidate_dir(path, fn), "TASK.md")
  if (!file.exists(task)) return("new")
  ln <- grep("^Status: ", readLines(task, n = 10, warn = FALSE), value = TRUE)
  if (length(ln)) sub("^Status: ", "", ln[1]) else "pending"
}

#' Set the status of a port
#'
#' @inheritParams bn_port
#' @param status One of `"pending"`, `"in_progress"`, `"verified"`,
#'   `"merged"`, `"abandoned"`.
#' @param reason Optional reason, recorded in `TASK.md` (useful for
#'   `"abandoned"`).
#' @export
bn_status <- function(path = ".", fn, status, reason = NULL) {
  status <- match.arg(status, statuses)
  task <- file.path(candidate_dir(path, fn), "TASK.md")
  if (!file.exists(task)) stop("No TASK.md for '", fn, "'. Run bn_port() first.", call. = FALSE)
  lines <- readLines(task, warn = FALSE)
  i <- grep("^Status: ", lines)[1]
  if (is.na(i)) lines <- c(paste0("Status: ", status), lines) else lines[i] <- paste0("Status: ", status)
  if (!is.null(reason)) {
    lines <- c(lines, "", sprintf("> %s: %s (%s)", status, reason, format(Sys.Date())))
  }
  writeLines(lines, task)
  invisible(status)
}

# CONTEXT.md --------------------------------------------------------------------

backend_guide <- function(backend, pkg) {
  switch(backend,
    extendr = c(
      "- Code lives in one crate at `src/rust/`. Put each port in its own module: `src/rust/src/<fn>.rs`, declared in `lib.rs`.",
      "- Mark the function `#[extendr]` and add it to the `extendr_module!` block in `lib.rs`.",
      "- Regenerate wrappers with `rextendr::document()`. The generated R function is called from the wrapper below.",
      "- If the package has no Rust yet, scaffold with `rextendr::use_extendr()` first.",
      "- No new crate dependencies without stating why in the PR; CRAN needs them vendored (`rextendr::vendor_pkgs()`)."
    ),
    savvy = c(
      "- Code lives in one crate at `src/rust/`. Put each port in its own module: `src/rust/src/<fn>.rs`, declared in `lib.rs`.",
      "- Mark the function `#[savvy]`; savvy registers it automatically. Regenerate bindings with `savvy::savvy_update()`, then `devtools::document()`.",
      "- If the package has no Rust yet, scaffold with `savvy::savvy_init()`.",
      "- Don't run `cargo build` by hand in `src/rust`: it can leave a stale library that fails to load. Build through `bn_verify()`, or `pkgbuild::compile_dll(force = TRUE)`.",
      "- Build errors: use `savvy::savvy_err!(\"msg\")` to create errors (`\"msg\".into()` doesn't compile).",
      "- Conversions are explicit in savvy: handle NA (`NA_REAL`, `NA_INTEGER`, `NA_CHARACTER`) yourself.",
      "- No new crate dependencies without stating why in the PR; CRAN needs them vendored."
    ),
    rcpp = c(
      "- One file per port: `src/<fn>.cpp` (`bn_<fn>` if the package already uses that name; TASK.md names it), with a `// [[Rcpp::export]]` function named `<fn>_cpp`.",
      "- Run `Rcpp::compileAttributes()` to regenerate `R/RcppExports.R` and `src/RcppExports.cpp`.",
      "- Use `Rcpp::NumericVector::is_na()` etc. to keep NA semantics; R's NA_real_ is a NaN payload."
    ),
    cpp11 = c(
      "- One file per port: `src/<fn>.cpp` (`bn_<fn>` if the package already uses that name; TASK.md names it), with a `[[cpp11::register]]` function named `<fn>_cpp`.",
      "- Run `cpp11::cpp_register()` to regenerate `R/cpp11.R` and `src/cpp11.cpp`.",
      "- Use `cpp11::is_na()` and `NA_REAL`/`NA_INTEGER`/`NA_STRING` to keep NA semantics."
    ),
    c = c(
      "- One file per port: `src/<fn>.c` (`bn_<fn>` if the package already uses that name; TASK.md names it), exporting `SEXP C_<fn>(SEXP ...)`.",
      sprintf("- Registration is done for you: bottleneck generates `src/init.c`, or, if the package already registers routines by hand (in `init.c`, `init.cpp`, ...), adds the routine to that `R_CallMethodDef` table. Don't edit it. (The package is `%s`.)", pkg),
      "- PROTECT every allocation; check `ISNA()`/`ISNAN()` and `NA_INTEGER` to keep NA semantics.",
      "- Use only R's public C API: no `ATTRIB()`, `LDOUBLE` or `USE_RINTERNALS`. Use `long double`, `Rf_getAttrib()`, or evaluate an R function with `Rf_eval()` (e.g. `is.vector`) to match R semantics exactly.",
      "- Match integer vs double result types: R's `return(0)` is double, integer arithmetic stays integer."
    )
  )
}

# How the R wrapper reaches compiled code. For C, `style = "string"` calls the
# routine by its registered name, which is how packages that already register
# their own routines (zoo, for instance) do it and needs no NAMESPACE change.
backend_call <- function(backend, fn, args, style = "symbol", pkg = NULL) {
  fn <- safe_name(fn)
  a <- paste(args, collapse = ", ")
  switch(backend,
    extendr = sprintf("%s_rs(%s)  # generated by rextendr", fn, a),
    savvy = sprintf("%s_rs(%s)  # generated by savvy", fn, a),
    rcpp = sprintf("%s_cpp(%s)", fn, a),
    cpp11 = sprintf("%s_cpp(%s)", fn, a),
    c = if (identical(style, "string")) {
      sprintf(".Call(\"C_%s\", %s, PACKAGE = \"%s\")", fn, a, pkg)
    } else {
      sprintf(".Call(C_%s, %s)", fn, a)
    }
  )
}

write_context <- function(path, pkg, rb, scaffolded = FALSE) {
  lines <- c(
    sprintf("# bottleneck context: %s", pkg),
    "",
    "Package-wide rules for porting R functions to compiled code. Read this before any TASK.md.",
    "",
    "## Backend",
    "",
    sprintf("**%s** (resolved from: %s). Do not introduce a second backend.", rb$backend, rb$source),
    "",
    backend_guide(rb$backend, pkg),
    "",
    "## Wrapper convention",
    "",
    if (scaffolded) c(
      "`bn_scaffold()` has already done this for each ported function: the original is `.<fn>_r`,",
      "the wrapper `<fn>` calls the compiled code, and the package plumbing and registration are in place.",
      "**Don't redo or restructure it.** Only implement the stub named in TASK.md. The convention is:",
      ""
    ),
    "1. Rename the original R function to `.<fn>_r` and keep it, unchanged, in the same file. It is the reference implementation.",
    "2. Define `<fn>` with the same formals, calling the compiled code:",
    "",
    "```r",
    "fn <- function(x, k = 3) {",
    sprintf("  %s", backend_call(rb$backend, "fn", c("x", "k"))),
    "}",
    "```",
    "",
    "3. Do argument checking (types, lengths) in the R wrapper where it's simpler, and pass clean inputs to compiled code.",
    "",
    "## R semantics to preserve",
    "",
    general_semantics(),
    "",
    "## Rules",
    "",
    "- Match the original exactly: types (integer vs double), names and other attributes, NA and NaN handling, empty inputs, and error conditions.",
    "- Errors must happen where the original errors. Messages may differ but should stay informative.",
    "- No global state, no I/O, no printing from compiled code.",
    "- Keep the exported API unchanged. Don't edit generated binding files by hand.",
    "",
    "## Commands",
    "",
    "Each command runs in a fresh R process so compiled code is rebuilt and reloaded cleanly.",
    "",
    "```sh",
    "Rscript -e 'bottleneck::bn_verify(\".\", \"<fn>\")'   # replay recorded calls; see verify.json",
    "Rscript -e 'bottleneck::bn_bench(\".\", \"<fn>\")'    # old vs new; see bench.json",
    "Rscript -e 'bottleneck::bn_report(\".\")'          # when all ports are done",
    "```",
    "",
    "Loop: implement, `bn_verify`, read `verify.json`, fix, repeat until it passes, then `bn_bench`. If a port can't beat the original, run `bottleneck::bn_status(\".\", \"<fn>\", \"abandoned\", reason = \"...\")`."
  )
  bn_ensure_dir(bn_dir(path))
  writeLines(lines, bn_dir(path, "CONTEXT.md"))
  invisible()
}

# TASK.md -----------------------------------------------------------------------

fn_source <- function(f, name) {
  sr <- attr(f, "srcref")
  src <- if (!is.null(sr)) as.character(sr) else deparse(f)
  c(paste0(name, " <- ", src[1]), src[-1])
}

# Constants the R code reads from the package: compiled code needs their values,
# and the source shown in the brief only has their names.
package_values_section <- function(ns, funs, max_lines = 12L) {
  used <- unique(unlist(lapply(funs, function(f) setdiff(all.vars(body(f)), names(formals(f))))))
  used <- Filter(function(n) exists(n, envir = ns, inherits = FALSE) && !is.function(get(n, envir = ns)), used)
  if (!length(used)) return(NULL)
  shown <- unlist(lapply(used, function(n) {
    d <- deparse(get(n, envir = ns), width.cutoff = 80L)
    if (length(d) > max_lines) d <- c(utils::head(d, max_lines), "# ... cut short")
    c(paste(n, "<-", d[1]), d[-1])
  }))
  c("", "Package values it reads:", "", "```r", shown, "```")
}

write_task <- function(path, ns, fn, rb, scaf = NULL) {
  cdir <- candidate_dir(path, fn)
  sig <- read_json(file.path(cdir, "signature.json"))
  original <- if (exists(orig_name(fn), envir = ns, inherits = FALSE)) ns[[orig_name(fn)]] else ns[[fn]]
  fns <- ns_functions(ns)
  analysis <- analyse_function(original, fn, fns)

  helpers <- character()
  queue <- analysis$internal_calls
  while (length(queue)) {
    h <- queue[1]; queue <- queue[-1]
    if (h %in% helpers || h == fn) next
    helpers <- c(helpers, h)
    queue <- c(queue, analyse_function(ns[[h]], h, fns)$internal_calls)
  }

  pitfalls <- semantic_pitfalls(c(list(original), lapply(helpers, function(h) ns[[h]])),
                                recursive = isTRUE(analysis$recursive))

  scan_file <- bn_dir(path, "scan.json")
  scan_info <- NULL
  if (file.exists(scan_file)) {
    sc <- jsonlite::read_json(scan_file)
    for (c in sc$candidates) if (identical(c$fn, fn)) scan_info <- c
  }

  cases <- load_cases(file.path(cdir, "calls"))
  edge <- load_cases(file.path(cdir, "edge"))
  ex <- utils::head(cases, 3)

  arg_rows <- vapply(sig$args$name, function(nm) {
    i <- which(sig$args$name == nm)
    g <- function(field) {
      v <- sig$args[[field]]
      if (is.null(v)) return("")
      v <- if (is.list(v)) v[[i]] else v[i]
      if (is.null(v) || (length(v) == 1 && is.na(v))) "" else paste(v, collapse = ", ")
    }
    sprintf("| `%s` | %s | %s | %s-%s | %s | %s | %s |", nm, g("types"), g("classes"),
            g("length_min"), g("length_max"), g("has_na"), g("default"),
            paste(c(if (as.numeric(g("missing_in") %||% 0) > 0) paste0("missing in ", g("missing_in")),
                    if (nzchar(g("elements"))) paste0("holds ", g("elements"))), collapse = "; "))
  }, "")

  ret <- sig$returns
  pl <- function(x) paste(unlist(x), collapse = ", ")

  edge_lines <- vapply(utils::head(edge, 12), function(e) {
    outcome <- if (!is.null(e$expected$error)) paste0("error: ", e$expected$error$message)
               else describe_obj(e$expected$value, 100)
    sprintf("- %s -> %s", e$label, outcome)
  }, "")

  ex_lines <- unlist(lapply(ex, function(e) {
    nms <- names(e$args) %||% rep("", length(e$args))
    nms[!nzchar(nms)] <- "(dots)"
    out <- if (!is.null(e$expected$error)) paste("error:", e$expected$error$message)
           else describe_obj(e$expected$value, 120)
    c(sprintf("**%s**", e$id),
      paste0("- ", nms, ": `", vapply(e$args, describe_obj, "", max_chars = 120), "`"),
      paste0("- returns: `", out, "`"),
      "")
  }))

  lines <- c(
    "Status: pending",
    "",
    sprintf("# Port `%s` to %s", fn, backend_label(rb$backend)),
    "",
    "Read `.bottleneck/CONTEXT.md` first for the backend layout, wrapper convention and rules.",
    "",
    if (!is.null(scaf)) scaffold_section(fn, scaf),
    "## Why",
    "",
    if (!is.null(scan_info)) c(
      sprintf("- %.1f ms of the workload (%.1f%%), %s calls.", scan_info$total_time_ms,
              100 * (scan_info$share %||% 0), format(scan_info$calls, big.mark = ",")),
      sprintf("- Hot functions covered by this port: %s.", pl(scan_info$hot_functions)),
      if (length(unlist(scan_info$notes))) paste0("- ", unlist(scan_info$notes))
    ) else "- No scan.json entry; ported on request.",
    "",
    "## R source",
    "",
    "```r",
    fn_source(original, fn),
    unlist(lapply(helpers, function(h) c("", fn_source(ns[[h]], h)))),
    "```",
    package_values_section(ns, c(list(original), lapply(helpers, function(h) ns[[h]]))),
    if (length(helpers)) c("", sprintf("Helpers above (%s) are called by `%s`; port them inside the same compiled function rather than calling back into R.", pl(helpers), fn)),
    "",
    called_by_section(path, ns, fn, fns, scan_file),
    if (length(pitfalls)) c("## Watch for (from the source)", "",
                            paste0("- ", pitfalls), ""),
    "## Signature (inferred from recorded calls)",
    "",
    "| arg | type | class | length | NA seen | default | notes |",
    "|---|---|---|---|---|---|---|",
    arg_rows,
    "",
    sprintf("Returns: %s `%s`, length %s-%s%s. %s.",
            pl(ret$types), pl(ret$classes), pl(ret$length_min), pl(ret$length_max),
            if (isTRUE(ret$has_na)) ", may contain NA" else "",
            ret$length_relation %||% ""),
    if (length(unlist(ret$attributes))) sprintf("Return attributes to preserve: %s.", pl(ret$attributes)),
    if (sig$errors_in > 0) sprintf("Errors in %d recorded calls: %s", sig$errors_in, pl(sig$error_messages)),
    if (isTRUE(sig$nondeterministic)) "**Warning:** replaying the original gave different results; check for hidden randomness or state before porting.",
    "",
    "## Examples",
    "",
    ex_lines,
    "## Edge cases (derived, expected from the original)",
    "",
    if (length(edge_lines)) edge_lines else "- none derived",
    "",
    "## Done when",
    "",
    sprintf("1. `Rscript -e 'bottleneck::bn_verify(\".\", \"%s\")'` passes (%d recorded, %d edge, %d scaled cases).",
            fn, sig$cases$recorded, sig$cases$edge, sig$cases$scale),
    sprintf("2. `Rscript -e 'bottleneck::bn_bench(\".\", \"%s\")'` shows a speedup on the scaled cases.", fn),
    if (equivalence_files(path, fn)$framework == "tinytest") {
      sprintf("3. `inst/tinytest/test_bottleneck_%s.R` passes under tinytest (install the package, then `tinytest::test_package()`).", safe_name(fn))
    } else if (equivalence_files(path, fn)$framework == "script") {
      sprintf("3. `tests/test-bottleneck-%s.R` passes (install the package, then run it from `tests/` with `Rscript`).", fn)
    } else sprintf("3. `tests/testthat/test-bottleneck-%s.R` passes under `devtools::test()`.", fn)
  )
  lines <- lines[!is.null(lines)]
  task <- file.path(cdir, "TASK.md")
  writeLines(unlist(lines), task)
  task
}

# Who uses this function, from the source (static) and from the workload
# (dynamic). Tells the agent when the caller is the better thing to port, and
# what is invisible to the analysis.
called_by_section <- function(path, ns, fn, fns, scan_file) {
  sc <- if (file.exists(scan_file)) tryCatch(jsonlite::read_json(scan_file, simplifyVector = TRUE), error = function(e) NULL)
  static <- character()
  if (!is.null(sc$static_calls)) {
    # the scan already analysed every function: read its call graph
    static <- setdiff(names(sc$static_calls)[vapply(sc$static_calls, function(v) fn %in% v, logical(1))],
                      c(fn, orig_name(fn)))
  } else {
    for (g in setdiff(fns, c(fn, orig_name(fn)))) {
      f <- ns[[g]]
      if (is.function(f) && fn %in% intersect(c(call_heads(body(f)), global_refs(f)), fn)) {
        static <- c(static, g)
      }
    }
  }
  dyn <- NULL
  if (!is.null(sc)) {
    e <- sc$call_edges
    if (is.data.frame(e) && nrow(e)) dyn <- e[e$callee == fn, , drop = FALSE]
  }
  nsfile <- file.path(path, "NAMESPACE")
  nslines <- if (file.exists(nsfile)) readLines(nsfile, warn = FALSE) else character()
  exported <- any(grepl(sprintf("^export\\((.*[(,\\s\"`])?%s([),\\s\"`].*)?\\)", re_escape(fn)), nslines)) ||
    any(grepl("^exportPattern", nslines))
  if (!length(static) && (is.null(dyn) || !nrow(dyn)) && !exported) return(NULL)

  rows <- character()
  if (!is.null(dyn) && nrow(dyn)) {
    dyn <- dyn[order(-dyn$n), , drop = FALSE]
    for (i in seq_len(min(nrow(dyn), 8L))) {
      per <- if (!is.na(dyn$caller_calls[i]) && dyn$caller_calls[i] > 0) dyn$n[i] / dyn$caller_calls[i] else NA
      rows <- c(rows, sprintf("- `%s`: %s %s in the workload%s", dyn$caller[i],
                              format(dyn$n[i], big.mark = ","),
                              if (dyn$n[i] == 1) "call" else "calls",
                              if (!is.na(per) && per >= 10) sprintf(" (about %.0f per call of `%s`: it loops over `%s`)", per, dyn$caller[i], fn) else ""))
    }
  }
  unseen <- setdiff(static, if (!is.null(dyn)) dyn$caller else character())
  c("## Called by", "",
    rows,
    if (length(unseen)) sprintf("- Also referenced in the source, but not called by the workload: %s.",
                                paste0("`", utils::head(unseen, 10), "`", collapse = ", ")),
    if (exported) "- Exported, so code outside this package may call it directly. Keep its interface unchanged.",
    if (any(grepl("loops over", rows, fixed = TRUE)))
      "- A caller that loops over this function is usually the better port target: R would cross into compiled code once instead of once per element. Check whether it is portable.",
    "- Not visible here: callers outside the package, and calls through `do.call()`, `get()` or `match.fun()` with a computed name.",
    "")
}

scaffold_section <- function(fn, scaf) {
  built <- if (identical(scaf$build, "ok")) "The scaffold builds."
           else sprintf("Build check: %s", scaf$build)
  c("## Already done by bottleneck",
    "",
    sprintf("- The original is kept as `%s`; `%s` is a wrapper that calls `%s`.",
            orig_name(fn), fn, scaf$call),
    "- Package plumbing, registration and wrappers are generated. Don't edit them.",
    paste0("- ", built),
    "",
    "## Your job",
    "",
    sprintf("Implement the body of the stub in `%s`. It currently raises \"not implemented\". Its argument types come from recorded calls; widen them if verify shows other inputs.", scaf$stub),
    "Change nothing else unless verify shows you must.",
    "")
}

# Equivalence test ---------------------------------------------------------------

write_equivalence_test <- function(path, pkg, fn, n_fixture) {
  cdir <- candidate_dir(path, fn)
  cases <- c(load_cases(file.path(cdir, "calls")), load_cases(file.path(cdir, "edge")))
  cases <- utils::head(cases, n_fixture)
  fixture <- lapply(cases, function(c) list(id = c$id, args = c$args))
  files <- equivalence_files(path, fn)
  note_new_dirs(path, fn, dirname(c(files$test, files$fixture)))
  bn_ensure_dir(dirname(files$fixture))
  saveRDS(fixture, files$fixture, version = 3)
  if (files$framework != "testthat") {
    writeLines(if (files$framework == "tinytest") tinytest_equivalence(pkg, fn)
               else script_equivalence(pkg, fn), files$test)
    return(invisible())
  }

  test <- c(
    "# Generated by bottleneck: the ported function must agree with the",
    "# original R implementation on recorded and edge-case inputs.",
    sprintf("test_that(\"%s matches its R original\", {", fn),
    sprintf("  skip_if_not(exists(\".%s_r\", mode = \"function\"), \"not ported yet\")", fn),
    sprintf("  cases <- readRDS(test_path(\"fixtures\", \"bottleneck\", \"%s.rds\"))", fn),
    "  old_wd <- setwd(tempdir())  # a case that writes a file must not write it here",
    "  on.exit(setwd(old_wd))",
    "  # The originals run in a copy of the package without any ports, so that",
    "  # recursion and helpers don't reach the compiled code being tested.",
    sprintf("  ns <- environment(.%s_r)", fn),
    "  r <- new.env(parent = ns)",
    "  for (n in ls(ns, all.names = TRUE)) {",
    "    f <- get(n, envir = ns)",
    "    if (is.function(f) && identical(environment(f), ns)) {",
    "      environment(f) <- r",
    "      assign(n, f, envir = r)",
    "    }",
    "  }",
    "  for (n in grep(\"^[.].+_r$\", ls(r, all.names = TRUE), value = TRUE)) {",
    "    assign(sub(\"^[.](.*)_r$\", \"\\\\1\", n), get(n, envir = r), envir = r)",
    "  }",
    "  for (case in cases) {",
    sprintf("    expected <- tryCatch(suppressWarnings(do.call(r$.%s_r, case$args)), error = function(e) e)", fn),
    sprintf("    actual <- tryCatch(suppressWarnings(do.call(%s, case$args)), error = function(e) e)", fn),
    "    if (inherits(expected, \"error\")) {",
    "      expect_s3_class(actual, \"error\")",
    "    } else {",
    "      expect_identical(typeof(actual), typeof(expected), label = case$id)",
    "      expect_equal(actual, expected, tolerance = 1e-9, label = case$id)",
    "    }",
    "  }",
    "})"
  )
  writeLines(test, files$test)
  invisible()
}

# Where a port's test and fixture go. A package that tests with tinytest never
# runs anything under tests/testthat.
equivalence_files <- function(path, fn) {
  if (length(tinytest_files(path)) && !length(testthat_files(path))) {
    dir <- file.path(path, "inst", "tinytest")
    return(list(framework = "tinytest", test = file.path(dir, paste0("test_bottleneck_", safe_name(fn), ".R")),
                fixture = file.path(dir, "bottleneck", paste0(fn, ".rds"))))
  }
  if (!length(testthat_files(path)) && length(test_scripts(path))) {
    dir <- file.path(path, "tests")
    return(list(framework = "script", test = file.path(dir, paste0("test-bottleneck-", fn, ".R")),
                fixture = file.path(dir, "bottleneck", paste0(fn, ".rds"))))
  }
  dir <- file.path(path, "tests", "testthat")
  list(framework = "testthat", test = file.path(dir, paste0("test-bottleneck-", fn, ".R")),
       fixture = file.path(dir, "fixtures", "bottleneck", paste0(fn, ".rds")))
}

# For R CMD check's plain tests/*.R: the same comparison, failing with stop().
script_equivalence <- function(pkg, fn) {
  x <- tinytest_equivalence(pkg, fn)
  x <- sub("expect_true(inherits(actual, \"error\"), info = case$id)",
           "if (!inherits(actual, \"error\")) stop(case$id, \": the original fails, the port does not\")", x, fixed = TRUE)
  x <- sub("expect_identical(typeof(actual), typeof(expected), info = case$id)",
           "if (!identical(typeof(actual), typeof(expected))) stop(case$id, \": result types differ\")", x, fixed = TRUE)
  x <- sub("expect_equal(actual, expected, tolerance = 1e-9, info = case$id)",
           "if (!isTRUE(all.equal(actual, expected, tolerance = 1e-9))) stop(case$id, \": results differ\")", x, fixed = TRUE)
  append(x, sprintf("library(%s)", pkg), after = 2L)
}

tinytest_equivalence <- function(pkg, fn) {
  c("# Generated by bottleneck: the ported function must agree with the",
    "# original R implementation on recorded and edge-case inputs.",
    sprintf("ns <- asNamespace(\"%s\")", pkg),
    sprintf("if (exists(\".%s_r\", envir = ns, inherits = FALSE)) {", fn),
    sprintf("  cases <- readRDS(file.path(\"bottleneck\", \"%s.rds\"))", fn),
    "  old_wd <- setwd(tempdir())  # a case that writes a file must not write it here",
    "  # The originals run in a copy of the package without any ports, so that",
    "  # recursion and helpers don't reach the compiled code being tested.",
    "  r <- new.env(parent = ns)",
    "  for (n in ls(ns, all.names = TRUE)) {",
    "    f <- get(n, envir = ns)",
    "    if (is.function(f) && identical(environment(f), ns)) {",
    "      environment(f) <- r",
    "      assign(n, f, envir = r)",
    "    }",
    "  }",
    "  for (n in grep(\"^[.].+_r$\", ls(r, all.names = TRUE), value = TRUE)) {",
    "    assign(sub(\"^[.](.*)_r$\", \"\\\\1\", n), get(n, envir = r), envir = r)",
    "  }",
    sprintf("  original <- get(\".%s_r\", envir = r)", fn),
    sprintf("  port <- get(\"%s\", envir = ns)", fn),
    "  for (case in cases) {",
    "    expected <- tryCatch(suppressWarnings(do.call(original, case$args)), error = function(e) e)",
    "    actual <- tryCatch(suppressWarnings(do.call(port, case$args)), error = function(e) e)",
    "    if (inherits(expected, \"error\")) {",
    "      expect_true(inherits(actual, \"error\"), info = case$id)",
    "    } else {",
    "      expect_identical(typeof(actual), typeof(expected), info = case$id)",
    "      expect_equal(actual, expected, tolerance = 1e-9, info = case$id)",
    "    }",
    "  }",
    "  setwd(old_wd)",
    "}")
}

# Folders a port creates in the package are remembered, so bn_unport() can
# remove them again when they are empty.
note_new_dirs <- function(path, fn, dirs) {
  new <- character()
  for (d in dirs) {
    while (!dir.exists(d) && nchar(d) > nchar(path)) {
      new <- c(new, sub(paste0(path, "/"), "", d, fixed = TRUE))
      d <- dirname(d)
    }
  }
  if (!length(new)) return(invisible())
  f <- file.path(candidate_dir(path, fn), "created_dirs.txt")
  bn_ensure_dir(dirname(f))
  writeLines(unique(c(if (file.exists(f)) readLines(f), new)), f)
}
