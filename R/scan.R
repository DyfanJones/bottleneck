#' Find the functions in a package worth porting to compiled code
#'
#' Runs the package's workload twice: once under [Rprof()] for an unbiased
#' picture of where time goes, and once with call counting injected into every
#' package function, which catches fast functions called many times and
#' records which caller drives them. Each hot function is then checked
#' statically for things that make a port impractical (network or file I/O,
#' side effects, non-standard evaluation, randomness, method dispatch), and if a
#' function is only hot because a portable caller loops over it, the caller
#' becomes the port target.
#'
#' Results are written to `.bottleneck/scan.json`.
#'
#' @param path Path to the package source.
#' @param workload `NULL` (use `.bottleneck/workload.R` if present, otherwise
#'   the tests), `"tests"`, `"examples"`, a path to an R script, or an
#'   expression.
#' @param top_n Maximum number of candidates to report.
#' @param interval Rprof sampling interval in seconds.
#' @param min_share Ignore functions below this share of total workload time.
#' @param loop_ratio A caller becomes the target when it calls a hot function
#'   at least this many times per call of its own.
#' @return The scan result (invisibly), as written to `scan.json`.
#' @export
bn_scan <- function(path = ".", workload = NULL, top_n = 20, interval = 0.01,
                    min_share = 0.01, loop_ratio = 10) {
  path <- normalizePath(path, mustWork = TRUE)
  ensure_init(path)
  wl <- resolve_workload(path, workload)
  ns <- load_pkg(path)
  pkg <- environmentName(ns)
  fns <- ns_functions(ns)
  originals_kept <- fns[grepl("^\\..+_r$", fns)]  # preserved originals of ported fns
  fns <- setdiff(fns, originals_kept)
  ported <- intersect(sub("^\\.(.*)_r$", "\\1", originals_kept), fns)
  msg("scanning %s (%d functions), workload: %s", pkg, length(fns),
      describe_workload(wl))

  locations <- lapply(fns, function(n) fn_location(get(n, envir = ns), n, path))
  names(locations) <- fns

  analysis <- analyse_all(ns, fns)
  # Already compiled: never a port target. A ported function is "done", not this.
  compiled <- setdiff(Filter(function(n) is_binding(get(n, envir = ns), fns), fns), ported)

  # One set of hooked functions serves every pass. The hook is injected once and
  # compiled once, and the counter's switch turns it off for the profile and on
  # for the counting passes, so nothing is rebuilt between passes. Installed
  # packages are byte-compiled but load_all() is not, so without compiling the
  # first calls would pay for R's JIT and a small workload would be ranked by
  # compile time. Only functions the workload can reach are compiled eagerly
  # (compiling every function of a large package costs more than running it).
  reach <- reachable_functions(path, wl, fns, analysis)
  originals <- stats::setNames(lapply(fns, function(n) get(n, envir = ns)), fns)
  counter <- new_counter()
  on.exit(release_counter(counter), add = TRUE)
  counter$on <- FALSE
  # A function compiled by hand hides its foreign calls from the profiler, so
  # the time inside compiled code would be counted as the function's own R code.
  # Those few are left as they are.
  foreign <- Filter(function(n) isTRUE(analysis[[n]]$uses_foreign), fns)
  repl <- lapply(fns, function(n) {
    f <- counting_version(get(n, envir = ns), n, counter)
    if (n %in% reach && !n %in% foreign) compile_fn(f) else f
  })
  names(repl) <- fns
  restore_hooks <- replace_functions(ns, repl)
  on.exit(restore_hooks(), add = TRUE)

  # Pass 1: sampling profiler, hooks off.
  prof_file <- tempfile(fileext = ".Rprof")
  t_start <- hires_time()
  suppressWarnings(utils::Rprof(prof_file, interval = interval))
  on.exit(utils::Rprof(NULL), add = TRUE)
  wl_errors <- run_workload(path, ns, wl)
  utils::Rprof(NULL)
  total_s <- hires_time() - t_start
  # a session's first run also loads and byte-compiles code: no port removes that
  total_s <- max(interval, total_s - interval * drop_cold_samples(prof_file))
  # Pass 2: call counting, hooks on.
  counter$on <- TRUE
  t_count <- hires_time()
  ok <- tryCatch({ run_workload(path, ns, wl); TRUE },
                 error = function(e) { msg("counting pass failed: %s", conditionMessage(e)); FALSE })
  t_count <- hires_time() - t_count
  counts <- counter_table(counter)
  edges <- counter_edges(counter)

  # The profiler names functions without their package: drop the frames that
  # belong to another package's function of the same name.
  if (ok) own_frames(prof_file, pkg, shared_names(pkg, fns), fns, edges)
  prof <- read_rprof(prof_file, fns)
  samples <- rprof_samples(prof_file, fns)
  reducible <- rprof_reducible(prof_file, fns)
  # base R functions worth counting in pass 3: the ones that were innermost
  bl <- attr(reducible, "base_leaves")
  watch <- if (NROW(bl)) names(utils::head(sort(tapply(bl$n, bl$leaf, sum), decreasing = TRUE), 40)) else character()

  cost <- calibrate_overhead()
  overhead <- hook_overhead(cost$full, if (ok) t_count - total_s else 0, sum(counts$calls))
  if (nrow(counts)) {
    direct <- vapply(counts$fn, function(f) sum(edges$n[edges$caller == f]), 0)
    counts$self_s <- remove_hook_self_time(counts$self_s, counts$calls, direct, overhead, cost$inner)
    counts$incl_s <- pmin(total_s, remove_hook_time(counts$incl_s, counts$hooks, counts$acts,
                                                    overhead, cost$inner))
  }
  if (nrow(edges)) {
    edges$time_s <- pmin(total_s, remove_hook_time(edges$time_s, edges$hooks, edges$acts,
                                                   overhead, cost$inner))
  }

  timing <- merge(
    data.frame(fn = fns, stringsAsFactors = FALSE),
    prof, by = "fn", all.x = TRUE
  )
  timing <- merge(timing, counts, by = "fn", all.x = TRUE)
  timing[is.na(timing)] <- 0

  # Hot = meaningful share of time by either measure.
  denom <- max(total_s, 1e-9)
  # The profiler's time for a function still holds the evaluation of its
  # arguments; the counted time does not (the hook did that first).
  forced <- counter_forced(counter, overhead)
  fi <- match(names(forced), timing$fn)
  rprof_own <- timing$rprof_total_s
  rprof_own[fi[!is.na(fi)]] <- pmax(0, rprof_own[fi[!is.na(fi)]] - forced[!is.na(fi)])
  timing$time_s <- pmax(rprof_own, timing$incl_s)
  # R evaluates an argument where it is first used, so in outer(inner(x)) the
  # time of inner() is counted inside outer(). Porting outer() would not remove it.
  lazy <- lazy_argument_time(ns, fns, analysis, edges)
  for (f in unique(lazy$outer)) {
    i <- timing$fn == f
    timing$time_s[i] <- max(0, timing$time_s[i] - sum(lazy$time_s[lazy$outer == f]))
  }
  timing$share <- pmin(1, timing$time_s / denom)
  hot <- timing[timing$share >= min_share &
                  (timing$calls > 0 | timing$rprof_total_s > 0), , drop = FALSE]
  hot <- hot[order(-hot$share), , drop = FALSE]

  # Map each hot function to the function worth porting.
  targets <- list()
  entry_of <- character()   # member of a recursive group -> the function to port
  for (i in seq_len(nrow(hot))) {
    f <- hot$fn[i]
    chain <- climb_to_target(f, edges, timing, analysis, loop_ratio,
                             closed = c(compiled, ported))
    tgt <- chain[length(chain)]
    group <- recursion_group(tgt, analysis)
    if (length(group) > 1L) {
      entry <- group_entry(group, edges, timing)
      entry_of[group] <- entry
      tgt <- entry
    }
    if (is.null(targets[[tgt]])) {
      targets[[tgt]] <- list(fn = tgt, hot = character(), chain = list())
    }
    targets[[tgt]]$hot <- unique(c(targets[[tgt]]$hot, f))
    if (length(chain) > 1) targets[[tgt]]$chain[[f]] <- chain
  }

  targets <- targets[setdiff(names(targets), compiled)]
  # Compiled code worth knowing about. The binding behind a port is part of that
  # port's own row, so it isn't listed again.
  behind_ports <- unlist(lapply(analysis[ported], `[[`, "internal_calls"))
  native <- timing[timing$fn %in% setdiff(compiled, behind_ports) &
                     timing$share >= min_share, , drop = FALSE]
  native <- native[order(-native$share), , drop = FALSE]
  native <- lapply(seq_len(nrow(native)), function(i) {
    list(fn = native$fn[i], total_time_ms = round(1000 * native$time_s[i], 2),
         share = round(native$share[i], 4), calls = native$calls[i])
  })

  # Pass 3 (hooks on again): how many times package code calls the base R
  # functions that showed up in the profile, and, for the functions that will
  # be port targets, the arguments they were called with, so that bn_record()
  # does not have to run the workload again. Separate from pass 2 because
  # counting costs time and would inflate the timings. The same compiled
  # functions are reused; only their enclosing environment changes, to one that
  # holds the counting copies of the base functions.
  base_info <- list()
  captured <- list()
  capture_fns <- Filter(function(f) !is.null(analysis[[f]]) && portability(analysis[[f]])$score > 0,
                        names(targets))
  if ((length(watch) || length(capture_fns)) && ok) {
    base_env <- base_counting_env(ns, watch, counter)
    repl3 <- lapply(repl, function(f) { if (identical(environment(f), ns)) environment(f) <- base_env; f })
    restore3 <- replace_functions(ns, repl3)
    counter$capture_fns <- capture_fns
    counter$on <- TRUE
    ok3 <- tryCatch({ run_workload(path, ns, wl); TRUE },
                    error = function(e) { msg("counting pass 3 failed: %s", conditionMessage(e)); FALSE },
                    finally = restore3())
    counter$on <- FALSE
    if (ok3) {
      base_info <- base_call_summary(reducible, counter_base_calls(counter), interval)
      captured <- counter_captured(counter)
    }
  }
  save_captured(path, captured, wl, originals)

  # What the captured arguments are made of: environments, S4 objects and the
  # like block a port; S3 classes with methods for what the function does to
  # them lower its portability (see data_eligibility.R).
  for (f in names(captured)) {
    # oversized calls first: only so many are surveyed
    seen_args <- c(captured[[f]]$inspect, captured[[f]]$args)
    if (is.null(analysis[[f]]) || !length(seen_args)) next
    # the functions as written: the counting hooks themselves use `$`
    d <- tryCatch(data_blockers(f, seen_args, analysis, list2env(originals, parent = ns)),
                  error = function(e) NULL)
    if (is.null(d)) next
    analysis[[f]]$all_blockers <- c(analysis[[f]]$all_blockers, d$blockers)
    analysis[[f]]$data_notes <- d$notes
    analysis[[f]]$data_types <- d$types
  }

  value_refs <- unique(unlist(lapply(analysis[fns], `[[`, "value_refs")))
  cands <- lapply(targets, function(t) {
    row <- timing[timing$fn == t$fn, , drop = FALSE]
    a <- analysis[[t$fn]]
    p <- portability(a)
    notes <- c(p$notes, a$data_notes)
    for (h in names(t$chain)) {
      ch <- t$chain[[h]]
      notes <- c(notes, sprintf("%s is hot because %s calls it in a loop",
                                h, paste(rev(ch[-1]), collapse = " -> ")))
    }
    others <- setdiff(names(entry_of)[entry_of == t$fn], t$fn)
    if (length(others)) {
      notes <- c(notes, sprintf("calls itself through %s: ported together", paste(others, collapse = ", ")))
    }
    if (t$fn %in% ported) {
      # what the static checks say about the wrapper is of no use to anyone
      notes <- sprintf("ported: runs compiled code (the R original is kept as %s)", orig_name(t$fn))
    }
    loc <- locations[[t$fn]]
    total_ms <- 1000 * row$time_s
    for (i in which(lazy$outer == t$fn)) {
      notes <- c(notes, sprintf("its time excludes %s(), which R only evaluates inside it (%s(%s(...)))",
                                lazy$inner[i], t$fn, lazy$inner[i]))
    }
    # Called only through a variable (`parse_fn(x)`): the profiler records the
    # variable's name, so only the counting pass sees the function.
    indirect <- row$calls > 0 && row$rprof_total_s == 0 && t$fn %in% value_refs
    if (indirect) notes <- c(notes, "called through a variable, so the profiler can't see it: time is from call counting")
    n_samp <- round(row$rprof_total_s / interval)
    if (n_samp < noise_samples) {
      notes <- c(notes, sprintf("noise: only %d profiler sample(s), so its rank is unreliable", n_samp))
    }
    rr <- reducible[reducible$fn == t$fn, , drop = FALSE]
    enough <- nrow(rr) && rr$on_stack >= noise_samples
    # The applied function counts as removable unless it is the user's own.
    calls_back <- any(vapply(a$all_blockers, function(b) identical(b$category, "callback"), NA))
    loop_fun <- if (enough && !calls_back) rr$loop_fun else 0
    small <- if (enough) base_info[[t$fn]]$small_fraction
    if (!is.null(small)) small <- round(min(1, small + (rr$loop + loop_fun) / rr$on_stack), 3)
    list(
      fn = t$fn,
      own_fraction = if (enough) round(rr$own / rr$on_stack, 3) else NULL,
      base_fraction = if (enough) round((rr$base + loop_fun) / rr$on_stack, 3) else NULL,
      base_small_fraction = small,
      base_maybe_fraction = if (enough) base_info[[t$fn]]$maybe_fraction else NULL,
      base_top = if (enough) base_info[[t$fn]]$top else NULL,
      compiled_fraction = if (enough) round(rr$compiled / rr$on_stack, 3) else NULL,
      file = loc$file, line = loc$line,
      total_time_ms = round(total_ms, 2),
      time_profiler_ms = round(1000 * row$rprof_total_s, 2),
      time_counted_ms = round(1000 * row$incl_s, 2),
      time_source = if (row$incl_s > row$rprof_total_s) "counting" else "profiler",
      self_time_ms = round(1000 * max(row$rprof_self_s, row$self_s), 2),
      share = round(row$share, 4),
      samples = n_samp,
      indirect = indirect,
      calls = row$calls,
      hot_functions = I(t$hot),
      port_target = t$fn,
      portability = p$score,
      score = round(total_ms * p$score, 2),
      blockers = lapply(a$all_blockers, function(b) b),
      data_types = if (length(a$data_types)) a$data_types else NULL,
      notes = I(notes),
      status = candidate_status(path, t$fn)
    )
  })
  cands <- unname(cands)
  if (length(cands)) {
    ord <- order(-vapply(cands, `[[`, 0, "score"),
                 -vapply(cands, `[[`, 0, "total_time_ms"))
    cands <- cands[ord]
    cands <- utils::head(cands, top_n)
  }

  coverage <- if (ok) coverage_summary(path, fns, analysis, counts) else NULL
  recs <- add_recommendations(cands, merge_group_edges(edges, entry_of))
  cands <- recs$candidates

  provisional <- total_s < 0.5 || samples$in_pkg < 50
  wl_file <- if (identical(wl$type, "script")) wl$file else NULL
  result <- list(
    package = pkg,
    compiled_time_share = compiled_time_share(prof_file, fns),
    created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    workload = describe_workload(wl),
    workload_hash = if (!is.null(wl_file) && file.exists(wl_file)) unname(tools::md5sum(wl_file)) else NULL,
    workload_ok = ok,
    total_time_s = round(total_s, 4),
    rprof_interval_s = interval,
    hook_overhead_us = round(overhead * 1e6, 3),
    call_edges = edge_table(edges, timing),
    profiler_samples = samples$total,
    profiler_samples_in_package = samples$in_pkg,
    warnings = I(workload_warnings(total_s, samples, cands, interval, wl_errors,
                                   called = if (ok) sum(counts$calls) else NA)),
    workload_errors = I(wl_errors),
    provisional = provisional,
    recommended = I(recs$selected),
    ceiling_if_recommended = recs$ceiling,
    coverage = coverage,
    static_calls = Filter(length, lapply(analysis[fns], `[[`, "internal_calls")),
    captured = vapply(captured, function(cp) length(cp$args), 0L),
    compiled = native,
    candidates = cands
  )
  write_json(result, bn_dir(path, "scan.json"))
  save_scan_history(path)
  write_scan_md(path, result)
  ensure_buildignore(path)
  print_scan(result)
  invisible(result)
}

# The functions that reach `f` and are reached by it: mutual recursion, which
# can only be ported as a whole. Just `f` when there is none.
recursion_group <- function(f, analysis) {
  reach <- function(from) {
    seen <- character(); todo <- analysis[[from]]$internal_calls
    while (length(todo)) {
      g <- todo[[1]]; todo <- todo[-1]
      if (g %in% seen || is.null(analysis[[g]])) next
      seen <- c(seen, g); todo <- c(todo, analysis[[g]]$internal_calls)
    }
    seen
  }
  down <- reach(f)
  unique(c(f, down[vapply(down, function(g) f %in% reach(g), logical(1))]))
}

# Where a recursive group is entered: the member called most from outside it,
# the one taking the most time when none is.
group_entry <- function(group, edges, timing) {
  outside <- vapply(group, function(g) {
    sum(edges$n[edges$callee == g & !edges$caller %in% c(group, "<workload>")]) +
      sum(edges$n[edges$callee == g & edges$caller == "<workload>"])
  }, 0)
  share <- timing$share[match(group, timing$fn)]
  group[order(-outside, -share)][1]
}

# Calls made by or to any member of a recursive group count as the entry point's.
merge_group_edges <- function(edges, entry_of) {
  if (!length(entry_of) || !nrow(edges)) return(edges)
  rename <- function(x) ifelse(x %in% names(entry_of), unname(entry_of[x]), x)
  edges$caller <- rename(edges$caller)
  edges$callee <- rename(edges$callee)
  edges <- edges[edges$caller != edges$callee, , drop = FALSE]
  if (!nrow(edges)) return(edges)
  stats::aggregate(edges[, setdiff(names(edges), c("caller", "callee")), drop = FALSE],
                   edges[c("caller", "callee")], sum)
}

# For each package function that is passed the result of another without calling
# it itself, the time of that inner call as measured on the caller -> callee edge.
lazy_argument_time <- function(ns, fns, analysis, edges) {
  out <- data.frame(outer = character(), inner = character(), time_s = numeric())
  if (!nrow(edges)) return(out)
  pairs <- unique(do.call(rbind, c(list(out[, 1:2]), lapply(fns, function(n) {
    nested_calls(body(get(n, envir = ns)), fns)
  }))))
  for (i in seq_len(nrow(pairs))) {
    outer <- pairs$outer[i]; inner <- pairs$inner[i]
    if (outer == inner || inner %in% analysis[[outer]]$internal_calls) next
    e <- edges$caller == outer & edges$callee == inner
    if (any(e) && sum(edges$time_s[e]) > 0) {
      out[nrow(out) + 1L, ] <- list(outer, inner, sum(edges$time_s[e]))
    }
  }
  out
}

# Walk up from a hot function while a portable caller calls it in a loop.
climb_to_target <- function(f, edges, timing, analysis, loop_ratio, max_depth = 5,
                            closed = character()) {
  chain <- f
  cur <- f
  for (i in seq_len(max_depth)) {
    e <- edges[edges$callee == cur & edges$caller != "<workload>" &
                 edges$caller != cur, , drop = FALSE]
    if (!nrow(e)) break
    e <- e[order(-e$n), , drop = FALSE]
    caller <- e$caller[1]
    # compiled code calling back into R: the R function it calls stays the target
    if (caller %in% closed) break
    caller_calls <- timing$calls[timing$fn == caller]
    if (!length(caller_calls) || caller_calls == 0) break
    ratio <- e$n[1] / caller_calls
    if (ratio < loop_ratio) break
    if (is.null(analysis[[caller]]) || portability(analysis[[caller]])$score == 0) break
    chain <- c(chain, caller)
    cur <- caller
  }
  chain
}

noise_samples <- 3L

# What one counting hook cost, in seconds. The calibrated figure comes from a
# shallow call; deeper stacks cost more, which the slowdown of the counting pass
# over the profiled one shows. That difference of two timings is mostly noise on
# a short run (and an overestimate erases the time of small functions), so it is
# only used when it is large, and never beyond a few times the calibration.
hook_overhead <- function(calibrated, slowdown_s, calls, min_signal_s = 0.5,
                          max_factor = 4, min_calls = 20000) {
  if (calls < min_calls || slowdown_s < min_signal_s) return(calibrated)
  min(max_factor * calibrated, max(calibrated, slowdown_s / calls))
}

# Caller -> callee call counts seen while the workload ran, for the briefs.
# `caller_calls` lets a reader see how many times the callee runs per call of
# the caller (a loop shows as a large ratio).
edge_table <- function(edges, timing, max_rows = 3000L) {
  if (!nrow(edges)) return(list())
  edges <- edges[edges$caller != "<workload>", , drop = FALSE]
  if (!nrow(edges)) return(list())
  edges$caller_calls <- timing$calls[match(edges$caller, timing$fn)]
  edges <- edges[order(-edges$n), , drop = FALSE]
  utils::head(edges, max_rows)
}

# The package's function names that other loaded packages also use.
shared_names <- function(pkg, fns) {
  others <- setdiff(loadedNamespaces(), pkg)
  intersect(fns, unlist(lapply(others, function(p) ls(asNamespace(p), all.names = TRUE))))
}

# Rewrite a profile so that only the package's own frames carry its function
# names. A frame written "other::name" is not ours. A name other packages use
# too counts only where the counting pass saw that function called with the same
# nearest package function below it on the stack (the hooks sit in this
# package's functions only, so they cannot see anyone else's).
own_frames <- function(file, pkg, shared, fns, edges) {
  if (!file.exists(file) || file.info(file)$size == 0) return(invisible())
  lines <- readLines(file, warn = FALSE)
  seen_calls <- paste(edges$caller, edges$callee, sep = "\r")
  counted <- unique(edges$callee)
  fix <- function(line) {
    m <- gregexpr('"[^"]+"', line)
    tok <- regmatches(line, m)[[1]]
    if (!length(tok)) return(line)
    full <- substr(tok, 2L, nchar(tok) - 1L)
    name <- sub("^.*:::?", "", full)
    ours <- name %in% fns
    if (!any(ours)) return(line)
    qualified <- grepl("::", full, fixed = TRUE)
    foreign <- ours & qualified & sub(":::?.*$", "", full) != pkg
    parent <- "<workload>"
    for (i in rev(which(ours & !foreign))) {   # outermost first
      if (name[i] %in% shared && !qualified[i] &&
          !paste(parent, name[i], sep = "\r") %in% seen_calls) {
        foreign[i] <- TRUE
      } else if (name[i] %in% counted) {
        parent <- name[i]
      }
    }
    if (any(foreign)) {
      tok[foreign] <- sprintf('"foreign:%s"', name[foreign])
      regmatches(line, m) <- list(tok)
    }
    line
  }
  body <- !startsWith(lines, "sample.interval") & !startsWith(lines, "#") & nzchar(lines)
  distinct <- unique(lines[body])   # stacks repeat a lot
  lines[body] <- vapply(distinct, fix, "", USE.NAMES = FALSE)[match(lines[body], distinct)]
  writeLines(lines, file)
  invisible()
}

# The share of all samples spent inside compiled code the package itself calls.
compiled_time_share <- function(file, fns) {
  if (!file.exists(file) || file.info(file)$size == 0) return(0)
  lines <- readLines(file, warn = FALSE)
  lines <- lines[nzchar(lines) & !startsWith(lines, "sample.interval") & !startsWith(lines, "#")]
  if (!length(lines)) return(0)
  clean <- function(x) sub("^.*:::?", "", gsub('"', "", x))
  inside <- vapply(regmatches(lines, gregexpr('"[^"]+"', lines)), function(tok) {
    tok <- clean(tok)
    # innermost first: some frame is a foreign call made by a package function
    at <- which(tok %in% foreign_calls)
    any(at < length(tok) & tok[pmin(at + 1L, length(tok))] %in% fns)
  }, logical(1))
  round(mean(inside), 4)
}

# Number of profiler samples, and how many had package code on the stack.
rprof_samples <- function(file, fns) {
  none <- list(total = 0L, in_pkg = 0L)
  if (!file.exists(file) || file.info(file)$size == 0) return(none)
  lines <- readLines(file, warn = FALSE)
  lines <- lines[nzchar(lines) & !startsWith(lines, "sample.interval") & !startsWith(lines, "#")]
  if (!length(lines)) return(none)
  lines <- utils::head(lines, 50000L)
  clean <- function(x) sub("^.*:::?", "", gsub('"', "", x))
  in_pkg <- vapply(regmatches(lines, gregexpr('"[^"]+"', lines)),
                   function(tok) any(clean(tok) %in% fns), logical(1))
  list(total = length(lines), in_pkg = sum(in_pkg))
}

# Where each function's time goes, from the innermost frame of every profiler
# sample (Rprof lists each stack innermost first):
#   own   - package code: interpreted loops and arithmetic a port removes;
#   base  - a base/stats/utils function: ambiguous. Heavy work (sort of a
#           million values) stays; tiny calls made many times (a 4x4 solve per
#           element, stopifnot() per call) disappear into the port;
#   other - user callbacks and other packages: stays as it is.
base_like_functions <- function() {
  cached_in_session("base_like", {
    pk <- c("base", "stats", "utils", "methods", "tools", "graphics", "grDevices")
    unique(unlist(lapply(pk, function(p) ls(asNamespace(p), all.names = TRUE))))
  })
}

# Removes the profiler samples spent loading or byte-compiling code, and
# returns how many there were.
drop_cold_samples <- function(file) {
  if (!file.exists(file) || file.info(file)$size == 0) return(0L)
  lines <- readLines(file, warn = FALSE)
  cold <- grepl('"lazyLoadDBfetch"|"loadNamespace"|tryCmpfun"|"cmpfun"', lines)
  if (any(cold)) writeLines(lines[!cold], file)
  sum(cold)
}

rprof_reducible <- function(file, fns, base_fns = base_like_functions()) {
  none <- data.frame(fn = character(), on_stack = integer(), own = integer(),
                     base = integer(), compiled = integer(), loop = integer(), loop_fun = integer(),
                     stringsAsFactors = FALSE)
  attr(none, "base_leaves") <- data.frame(fn = character(), leaf = character(), n = integer(), stringsAsFactors = FALSE)
  if (!file.exists(file) || file.info(file)$size == 0) return(none)
  lines <- readLines(file, warn = FALSE)
  lines <- lines[nzchar(lines) & !startsWith(lines, "sample.interval") & !startsWith(lines, "#")]
  if (!length(lines)) return(none)
  clean <- function(x) sub("^.*:::?", "", gsub('"', "", x))
  toks <- lapply(regmatches(lines, gregexpr('"[^"]+"', lines)), clean)
  toks <- toks[lengths(toks) > 0]
  if (!length(toks)) return(none)
  leaf <- vapply(toks, `[`, "", 1)
  kind <- ifelse(leaf %in% fns, "own", ifelse(leaf %in% base_fns, "base", "other"))
  # A foreign call made by package code is time already in compiled code: a port
  # cannot remove it. (Base functions that use .Call themselves stay "base".)
  caller <- vapply(toks, function(tk) if (length(tk) > 1L) tk[2L] else "", "")
  kind[leaf %in% foreign_calls & caller %in% fns] <- "compiled"
  # Time spent in apply() and friends themselves, or in the body of the function
  # they apply, is an R loop: a port removes it however long one apply() takes.
  loop <- vapply(toks, function(tk) {
    pp <- which(tk %in% fns)[1]
    if (is.na(pp) || pp < 2L || !tk[pp - 1L] %in% loop_functions) return("")
    if (tk[1] %in% loop_functions) return("loop")
    if (tk[1] %in% c("FUN", "f", "<Anonymous>") && tk[2] %in% loop_functions) return("loop_fun")
    ""
  }, "")
  kind[loop == "loop"] <- "base"
  d <- unique(data.frame(id = rep(seq_along(toks), lengths(toks)), fn = unlist(toks),
                         stringsAsFactors = FALSE))
  d <- d[d$fn %in% fns, , drop = FALSE]
  if (!nrow(d)) return(none)
  count <- function(k) as.integer(table(factor(d$fn[kind[d$id] == k], levels = unique(d$fn)))[unique(d$fn)])
  out <- data.frame(fn = unique(d$fn), stringsAsFactors = FALSE)
  out$on_stack <- as.integer(table(d$fn)[out$fn])
  out$own <- count("own")
  out$base <- count("base")
  out$compiled <- count("compiled")
  tally <- function(k) as.integer(table(factor(d$fn[loop[d$id] == k], levels = out$fn)))
  out$loop <- tally("loop")
  out$loop_fun <- tally("loop_fun")
  # Which base function took the time, per package function on the stack. A base
  # function that calls others (sd -> var -> is.data.frame) is one call from the
  # package's point of view, and that is the call the counting pass counts, so
  # the sample is attributed to the base function the package code called, when
  # only base functions lie between it and the leaf.
  entry <- vapply(toks, function(tk) {
    # the outermost of the base frames around the leaf: what was called by a
    # package function, or by an unnamed function inside one
    stop_at <- which(tk %in% fns | !tk %in% base_fns)[1]
    if (is.na(stop_at) || stop_at < 2L || !any(tk %in% fns)) return(tk[1])
    tk[stop_at - 1L]
  }, "")
  leaf <- ifelse(kind == "base", entry, leaf)
  bi <- which(kind == "base" & loop != "loop")
  leaves <- data.frame(fn = character(), leaf = character(), n = integer(), stringsAsFactors = FALSE)
  if (length(bi)) {
    m <- merge(d, data.frame(id = bi, leaf = leaf[bi], stringsAsFactors = FALSE), by = "id")
    if (nrow(m)) {
      leaves <- as.data.frame(table(fn = m$fn, leaf = m$leaf), stringsAsFactors = FALSE)
      names(leaves)[3] <- "n"
      leaves <- leaves[leaves$n > 0, , drop = FALSE]
    }
  }
  attr(out, "base_leaves") <- leaves
  out
}

# R functions that loop over their input by calling another function.
loop_functions <- c("apply", "lapply", "sapply", "vapply", "mapply", "Map", "tapply",
                    "Reduce", "Filter", "Position", "Find")

# Mean time per call at or below which a base R call is dominated by the
# interpreter's own overhead (dispatch, argument matching) rather than real
# work, so a compiled port removes it.
small_call_us <- 50
# Up to this, a base call may or may not be mostly overhead (median() of a short
# window is about 50 us): not enough to recommend a port, enough to look.
maybe_call_us <- 1000

# Splits each function's base-R time into small calls (made many times, cheap
# each: a port removes them) and heavy ones (real work that stays), using the
# call counts from the counting pass. Returns per function the fraction of its
# profiler samples that were small base calls, and the biggest base functions.
base_call_summary <- function(reducible, base_calls, interval, small_us = small_call_us) {
  leaves <- attr(reducible, "base_leaves")
  if (is.null(leaves) || !nrow(leaves)) return(list())
  m <- merge(leaves, base_calls, by = c("fn", "leaf"), all.x = TRUE, suffixes = c("", "_calls"))
  names(m)[names(m) == "n_calls"] <- "calls"
  m$calls[is.na(m$calls)] <- 0
  m$mean_us <- ifelse(m$calls > 0, 1e6 * m$n * interval / m$calls, NA_real_)
  # builtins (%%, c, abs, [) can't be counted; they cost nanoseconds and a port removes them
  prim <- vapply(m$leaf, function(l) {
    f <- tryCatch(get(l, envir = baseenv(), mode = "function"), error = function(e) NULL)
    !is.null(f) && is.primitive(f)
  }, logical(1))
  m$mean_us[prim] <- NA_real_
  m$small <- prim | (!is.na(m$mean_us) & m$mean_us <= small_us)
  out <- list()
  for (f in unique(m$fn)) {
    r <- m[m$fn == f, , drop = FALSE]
    r <- r[order(-r$n), , drop = FALSE]
    on_stack <- reducible$on_stack[reducible$fn == f]
    if (!length(on_stack) || on_stack == 0) next
    top <- utils::head(r, 3)
    maybe <- !r$small & !is.na(r$mean_us) & r$mean_us <= maybe_call_us
    out[[f]] <- list(
      small_fraction = round(sum(r$n[r$small]) / on_stack, 3),
      maybe_fraction = round(sum(r$n[maybe]) / on_stack, 3),
      top = lapply(seq_len(nrow(top)), function(i) list(
        fn = top$leaf[i], samples = top$n[i], calls = top$calls[i],
        mean_us = if (is.na(top$mean_us[i])) NULL else round(top$mean_us[i], 1),
        small = top$small[i])))
  }
  out
}

# Plain-language warnings when the workload can't support a trustworthy ranking.
workload_warnings <- function(total_s, samples, cands, interval, errors = character(),
                              called = NA) {
  w <- character()
  if (isTRUE(called == 0)) {
    w <- c(w, paste("The workload called no function of this package, so nothing was measured. Check that it runs",
                    "the code under development (a script that loads the installed package does not)."))
  }
  if (length(errors)) {
    w <- c(w, sprintf("%d part(s) of the workload hit errors and were cut short, so less code was profiled (missing optional packages are the usual cause). First: %s",
                      length(errors), errors[1]))
  }
  fix <- paste("Write a realistic workload (inputs of the size people really use)",
               "to .bottleneck/workload.R (bn_workload() drafts one from the examples), or lower `interval`.")
  if (total_s < 0.5) {
    w <- c(w, sprintf("The workload only runs for %.2fs, so timings are noisy. %s", total_s, fix))
  }
  if (samples$in_pkg < 50) {
    w <- c(w, sprintf("Only %d profiler samples landed in package code (about 50 are needed for a stable ranking). %s",
                      samples$in_pkg, fix))
  }
  if (length(cands)) {
    top <- utils::head(cands, 5)
    low <- vapply(top, function(c) (c$samples %||% 0) < noise_samples, logical(1))
    if (sum(low) >= 3) {
      w <- c(w, "Most of the top candidates have under 3 profiler samples: their order is noise.")
    }
  }
  w
}

read_rprof <- function(file, fns) {
  empty <- data.frame(fn = character(), rprof_total_s = numeric(),
                      rprof_self_s = numeric(), stringsAsFactors = FALSE)
  if (!file.exists(file) || file.info(file)$size == 0) return(empty)
  s <- tryCatch(utils::summaryRprof(file), error = function(e) NULL)
  if (is.null(s) || !nrow(s$by.total)) return(empty)
  clean <- function(x) sub("^.*:::?", "", gsub('"', "", x))
  tot <- data.frame(fn = clean(rownames(s$by.total)),
                    rprof_total_s = s$by.total$total.time,
                    stringsAsFactors = FALSE)
  slf <- data.frame(fn = clean(rownames(s$by.self)),
                    rprof_self_s = s$by.self$self.time,
                    stringsAsFactors = FALSE)
  tot <- stats::aggregate(rprof_total_s ~ fn, tot, max)
  slf <- stats::aggregate(rprof_self_s ~ fn, slf, sum)
  out <- merge(tot, slf, by = "fn", all = TRUE)
  out[is.na(out)] <- 0
  out[out$fn %in% fns, , drop = FALSE]
}

fn_location <- function(f, name, path) {
  sr <- attr(f, "srcref")
  if (!is.null(sr)) {
    file <- utils::getSrcFilename(f, full.names = TRUE)
    if (length(file) && nzchar(file)) {
      rel <- sub(paste0("^", normalizePath(path), "/?"), "",
                 normalizePath(file, mustWork = FALSE))
      return(list(file = rel, line = utils::getSrcLocation(f, "line")))
    }
  }
  # Fallback: grep the R/ directory for the definition.
  rfiles <- list.files(file.path(path, "R"), pattern = "\\.[Rr]$", full.names = TRUE)
  pat <- sprintf("^\\s*`?%s`?\\s*(<-|=)\\s*function", gsub(".", "\\.", name, fixed = TRUE))
  for (rf in rfiles) {
    ln <- grep(pat, readLines(rf, warn = FALSE))
    if (length(ln)) return(list(file = file.path("R", basename(rf)), line = ln[1]))
  }
  list(file = NA_character_, line = NA_integer_)
}

print_scan <- function(result) {
  cands <- result$candidates
  cat(sprintf("\nbottleneck scan: %s (workload %.2fs, hook overhead %.2fus/call)\n",
              result$package, result$total_time_s, result$hook_overhead_us))
  if (!length(cands)) {
    cat("No hot functions found.\n")
    for (l in nothing_to_port(result)) cat(l, "\n")
    for (w in result$warnings) cat("WARNING:", w, "\n")
    return(invisible())
  }
  cat(sprintf("%-24s %9s %6s %6s %7s %8s %5s %-9s %s\n", "port target", "time(ms)", "share",
              "own", "samples", "calls", "port", "advice", "notes"))
  for (c in cands) {
    note <- if (length(c$notes)) c$notes[[1]] else ""
    own <- if (is.null(c$own_fraction)) "-" else sprintf("%.0f%%", 100 * c$own_fraction)
    cat(sprintf("%-24s %9.1f %5.1f%% %6s %7d %8.0f %5.2f %-9s %s\n", c$fn, c$total_time_ms,
                100 * c$share, own, as.integer(c$samples %||% 0), c$calls, c$portability,
                c$recommendation %||% "", note))
  }
  if (length(result$recommended)) {
    cat(sprintf("\nRecommended%s: %s (%s)\n",
                if (isTRUE(result$provisional)) " (PROVISIONAL: the workload is too small to trust this)" else "",
                paste(result$recommended, collapse = ", "),
                if (is.na(result$ceiling_if_recommended)) "combined share implausibly large: they probably overlap, port the first and re-scan"
                else sprintf("together at most %.1fx end to end", result$ceiling_if_recommended)))
  } else {
    cat("\nNo candidate is recommended.\n")
    for (l in nothing_to_port(result)) cat(l, "\n")
  }
  if (length(result$compiled)) {
    cat(sprintf("\nAlready compiled (not candidates): %s\n",
                paste(vapply(result$compiled, function(c) sprintf("%s %.1f%%", c$fn, 100 * c$share), ""),
                      collapse = ", ")))
  }
  if (!is.null(result$coverage)) {
    cv <- result$coverage
    cat(sprintf("\nCoverage: the workload called %d of %d functions (%d of %d exported); %d never-called ones look heavy (see SCAN.md).\n",
                cv$exercised, cv$functions, cv$exported_exercised, cv$exported, length(cv$unexercised_heavy)))
  }
  for (w in result$warnings) cat("\nWARNING:", w, "\n")
  cat("\nWritten to .bottleneck/scan.json and .bottleneck/SCAN.md\n")
  invisible()
}

# Recordings can be large and hold whatever the workload passed around: they
# stay out of git without touching the package's own .gitignore.
ensure_recordings_ignored <- function(path) {
  d <- bn_dir(path)
  f <- file.path(d, ".gitignore")
  if (!dir.exists(d) || file.exists(f)) return(invisible())
  writeLines(c("# Written by bottleneck: recorded calls and scan data.",
               "captured/", "history/", "candidates/*/calls/", "candidates/*/edge/",
               "candidates/*/scale/", "candidates/*/random/", "candidates/*/found/"), f)
  invisible()
}

ensure_buildignore <- function(path, extra = character()) {
  ensure_recordings_ignored(path)
  f <- file.path(path, ".Rbuildignore")
  lines <- c("^\\.bottleneck$", extra)
  cur <- if (file.exists(f)) readLines(f, warn = FALSE) else character()
  add <- setdiff(lines, cur)
  if (length(add)) writeLines(c(cur, add), f)
  invisible()
}
