#' Record real calls to a function
#'
#' Runs the workload with a recorder injected into `fn`, keeping a sample of
#' distinct argument sets (reservoir sampling, de-duplicated by hash). The
#' original function is then replayed on each argument set to capture the
#' expected value, error and warnings. Extra cases are derived from the
#' recordings: empty and length-one slices and NA-injected vectors (edge
#' cases), and inputs scaled up 10x and 100x (for benchmarking and for catching
#' size-dependent bugs).
#'
#' Writes `calls/`, `edge/`, `scale/` and `signature.json` under
#' `.bottleneck/candidates/<fn>/`.
#'
#' @inheritParams bn_scan
#' @param fn Name of the function to record.
#' @param max_calls Maximum number of distinct calls to keep.
#' @param max_edge Maximum number of edge cases to derive.
#' @param scale_factors Factors to scale vector inputs by.
#' @param max_elements Cap on the length of any scaled vector.
#' @param use_scan Reuse the calls `bn_scan()` captured for this function, when
#'   they are still valid, instead of running the workload again.
#' @param format `"rds"` or `"qs2"` (faster for large inputs; needs qs2).
#' @return The inferred signature (invisibly).
#' @export
bn_record <- function(path = ".", fn, workload = NULL, max_calls = 500,
                      max_edge = 200, scale_factors = c(10, 100),
                      max_elements = 1e6, format = c("rds", "qs2"), use_scan = TRUE) {
  format <- match.arg(format)
  path <- normalizePath(path, mustWork = TRUE)
  wl <- resolve_workload(path, workload)
  ns <- load_pkg(path)
  if (!exists(fn, envir = ns, inherits = FALSE) || !is.function(ns[[fn]])) {
    stop(sprintf("'%s' is not a function in this package.", fn), call. = FALSE)
  }
  original <- if (exists(orig_name(fn), envir = ns, inherits = FALSE)) {
    get(orig_name(fn), envir = ns)
  } else {
    get(fn, envir = ns)
  }

  # Replay the original the way an installed package runs it: byte-compiled.
  # Otherwise the first replays run interpreted (about 10x slower) until R's
  # JIT notices the function.
  original <- compile_fn(original)
  bn_ensure_dir(bn_dir(path))
  ensure_recordings_ignored(path)

  # Record the original R behaviour: functions that are already ported (or are
  # half-done stubs) must not change the expected values or break the workload.
  restore_ports <- use_originals(ns)
  on.exit(restore_ports(), add = TRUE)

  # The scan already saw these calls (its third pass captures arguments for
  # the functions it picks as targets); reuse them unless asked not to, the
  # function has changed, or the workload is different.
  from_scan <- if (use_scan) captured_calls(path, fn, original, wl) else NULL
  if (!is.null(from_scan)) {
    arg_sets <- utils::head(from_scan$args, max_calls)
    msg("using the calls captured by the scan on %s; the workload is not run again",
        from_scan$created)
    # recursive calls come last, so a lower max_calls cuts them first
    outer <- length(from_scan$args) - (from_scan$recursive %||% 0L)
    kept_recursive <- max(0L, length(arg_sets) - outer)
    rec <- list(seen = function() from_scan$seen,
                recursive = function() kept_recursive,
                skipped = function() from_scan$too_big %||% 0L)
  } else {
  rec <- new_recorder(max_calls)
  hooked <- inject(original, as.call(list(rec$capture, quote(environment()))),
                   as.call(list(rec$leave)))
  restore <- replace_functions(ns, stats::setNames(list(hooked), fn))
  tryCatch(run_workload(path, ns, wl),
           error = function(e) msg("workload error while recording: %s",
                                   conditionMessage(e)),
           finally = restore())

  arg_sets <- rec$results()
  if (!length(arg_sets) && rec$too_big()) {
    stop(sprintf(paste0("The arguments of '%s' are too large to record: they carry functions or environments ",
                        "holding more than %.0f MB. It is unlikely to be a good port target."),
                 fn, capture_max_bytes / 1e6), call. = FALSE)
  }
  }
  if (!length(arg_sets)) {
    stop(sprintf("The workload never called '%s'. Add a .bottleneck/workload.R that does.",
                 fn), call. = FALSE)
  }
  msg("%s", recorded_summary(fn, length(arg_sets), rec$seen(), rec$recursive(), rec$skipped()))

  cdir <- candidate_dir(path, fn)
  for (sub in c("calls", "edge", "scale")) {
    d <- file.path(cdir, sub)
    if (dir.exists(d)) unlink(d, recursive = TRUE)
    bn_ensure_dir(d)
  }

  # Expected outputs come from replaying the untouched original.
  # The time each replay takes is kept: edge cases and the determinism check
  # are derived from the cheap calls, because a variant of a call that takes a
  # second takes a second too.
  recorded <- lapply(seq_along(arg_sets), function(i) {
    t0 <- hires_time()
    expected <- run_capture(original, arg_sets[[i]])
    list(id = sprintf("call-%04d", i), kind = "recorded",
         args = arg_sets[[i]], expected = expected, time_s = hires_time() - t0)
  })
  nondet <- check_determinism(original, recorded)
  if (all(vapply(recorded, function(c) !is.null(c$expected$error), logical(1)))) {
    msg(paste0("WARNING: %s fails on every recorded call when replayed on its own (first error: %s). It probably ",
               "depends on state at the time of the call, so bn_verify() cannot judge a port of it."),
        fn, recorded[[1]]$expected$error$message)
  }

  # a preserved original is judged under the function's own name
  judged <- list2env(stats::setNames(list(original), fn), parent = ns)
  for (n in setdiff(ns_functions(ns), fn)) assign(n, get(n, envir = ns), envir = judged)
  unsafe <- unsafe_reason(judged, fn)
  if (!is.null(unsafe)) {
    msg("NOTE: no edge or scaled cases for %s: %s. Only the calls the workload made are replayed.", fn, unsafe)
  }
  edge <- if (is.null(unsafe)) derive_edge_cases(recorded, original, max_edge) else list()
  scaled <- if (is.null(unsafe)) derive_scaled_cases(recorded, original, scale_factors, max_elements) else list()

  write_cases(recorded, file.path(cdir, "calls"), format)
  write_cases(edge, file.path(cdir, "edge"), format)
  write_cases(scaled, file.path(cdir, "scale"), format)
  flat <- Filter(function(c) isTRUE(c$flat), scaled)
  if (length(flat)) {
    msg("NOTE: %d scaled case(s) take the original no longer than the call they came from (e.g. %s): timings on them say nothing about large inputs",
        length(flat), flat[[1]]$label)
  }

  sig <- infer_signature(original, recorded)
  sig$fn <- fn
  sig$calls_seen <- rec$seen()
  sig$calls_recursive <- rec$recursive()
  sig$cases <- list(recorded = length(recorded), edge = length(edge),
                    scale = length(scaled))
  sig$nondeterministic <- nondet
  write_json(sig, file.path(cdir, "signature.json"))
  ensure_buildignore(path)
  msg("%d recorded, %d edge, %d scaled cases written to %s", length(recorded),
      length(edge), length(scaled), sub(paste0(path, "/"), "", cdir, fixed = TRUE))
  invisible(sig)
}

new_recorder <- function(max_calls) {
  st <- new.env(parent = emptyenv())
  st$keep <- list()
  st$hashes <- character()
  st$seen <- 0
  st$depth <- 0L
  st$too_big <- 0L
  st$env_bytes <- 0    # saved size of the kept calls that carry environments
  st$skipped <- 0L     # calls not kept because of their size
  nested <- new_nested_calls()

  st$capture <- function(env) {
    st$depth <- st$depth + 1L
    if (st$depth > 1L) {  # recursive calls: one per distinct shape of input
      nested$add(env, sys.function(sys.parent()))
      return(invisible())
    }
    # enough proof that this function's arguments are too big to record
    if (st$too_big >= capture_max_oversized && !st$seen) {
      st$skipped <- st$skipped + 1L
      return(invisible())
    }
    args <- capture_args(env, sys.function(sys.parent()))
    # plain data is kept whatever its size (benchmarks want the big calls); what
    # carries environments is held to the scan's limits, per call and in total
    env_size <- if (carries_environment(args)) captured_size(args) else 0
    if (env_size > capture_max_bytes) {
      st$too_big <- st$too_big + 1L
      st$skipped <- st$skipped + 1L
      return(invisible())
    }
    h <- digest::digest(args)
    if (h %in% st$hashes) return(invisible())
    if (env_size > 0) {
      if (st$env_bytes + env_size > capture_total_bytes) {
        st$skipped <- st$skipped + 1L
        return(invisible())
      }
      st$env_bytes <- st$env_bytes + env_size
    }
    st$seen <- st$seen + 1
    n <- length(st$keep)
    if (n < max_calls) {
      st$keep[[n + 1L]] <- args
      st$hashes[n + 1L] <- h
    } else {
      j <- sample.int(st$seen, 1L)
      if (j <= max_calls) {
        st$keep[[j]] <- args
        st$hashes[j] <- h
      }
    }
    invisible()
  }
  st$leave <- function() {
    st$depth <- max(0L, st$depth - 1L)
    invisible()
  }
  list(capture = st$capture, leave = st$leave,
       results = function() unique_args(c(st$keep, nested$results())),
       seen = function() st$seen,
       too_big = function() st$too_big,
       skipped = function() st$skipped,
       recursive = function() length(unique_args(c(st$keep, nested$results()))) -
         length(unique_args(st$keep)))
}

# "kept" counts every recorded call; "seen" only counts distinct calls from
# outside, since the function's calls to itself are sampled by shape.
recorded_summary <- function(fn, kept, seen, recursive, skipped = 0) {
  out <- if (!recursive) sprintf("recorded %d distinct calls to %s (%d seen)", kept, fn, seen)
  else sprintf("recorded %d calls to %s: %d from outside (of %d distinct seen) and %d it made to itself, one per shape of input",
               kept, fn, kept - recursive, seen, recursive)
  if (skipped > 0) {
    out <- sprintf("%s. At least %.0f more call(s) were too large to record (they carry functions or environments)",
                   out, skipped)
  }
  out
}

# Calls a recursive function makes to itself see far more varied inputs than the
# outermost ones. Keep the first call of each distinct shape.
nested_max_calls <- 100L
nested_max_looked <- 20000L

new_nested_calls <- function() {
  keep <- list()
  looked <- 0L
  add <- function(env, f) {
    if (length(keep) >= nested_max_calls || looked >= nested_max_looked) return(invisible())
    looked <<- looked + 1L
    # Reading an argument early must never break the workload.
    args <- tryCatch(capture_args(env, f), error = function(e) NULL)
    if (is.null(args)) return(invisible())
    key <- digest::digest(lapply(args, value_shape))
    if (is.null(keep[[key]]) && captured_size(args) <= capture_max_bytes) keep[[key]] <<- args
    invisible()
  }
  list(add = add, results = function() unname(keep))
}

# What kind of value this is, ignoring the particular values: types, classes,
# names and lengths (0, 1 or more), a few levels into lists.
value_shape <- function(x, depth = 3L) {
  list(typeof(x), oldClass(x), min(length(x), 2L), names(attributes(x)),
       if (is.list(x) && depth > 0L) lapply(unname(utils::head(unclass(x), 5L)), value_shape, depth - 1L),
       if (is.list(x)) utils::head(names(x), 20L))
}

unique_args <- function(arg_sets) {
  if (length(arg_sets) < 2L) return(arg_sets)
  arg_sets[!duplicated(vapply(arg_sets, digest::digest, ""))]
}

# Evaluate the supplied arguments in a function frame into a list suitable for
# do.call(). Missing arguments are left out so defaults apply on replay.
capture_args <- function(env, f) {
  fmls <- names(formals(f))
  out <- list()
  for (nm in fmls) {
    if (nm == "...") {
      dots <- eval(quote(list(...)), env)
      out <- c(out, dots)
      next
    }
    is_missing <- eval(call("missing", as.name(nm)), env)
    if (!is_missing) out[nm] <- list(get(nm, envir = env))
  }
  out
}

# Run fn(args), capturing value, error and warnings. The call gets its own copy
# of the arguments: code that changes them in place (compiled routines,
# environments) must not change what is recorded, or what the next run sees.
run_capture <- function(f, args, copy = TRUE) {
  # files written under a relative name land in a scratch folder, not wherever
  # R happens to have been started
  old <- setwd(sandbox_dir())
  on.exit(setwd(old))
  if (copy) args <- fresh_copy(args)
  warnings <- character()
  res <- tryCatch(
    withCallingHandlers(
      list(value = do.call(f, args), error = NULL),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    ),
    error = function(e) list(value = NULL,
                             error = list(message = conditionMessage(e),
                                          class = class(e)))
  )
  res$warnings <- warnings
  res
}

# Run a few of the cheapest calls again and compare. A function that is random
# or reads the clock shows it on any call; this is not worth a second pass over
# calls that took seconds, so it stops after `budget` seconds (one call at least).
check_determinism <- function(f, cases, n = 20, budget = 1) {
  cost <- vapply(cases, function(c) c$time_s %||% 0, 0)
  t0 <- hires_time()
  for (k in seq_along(utils::head(order(cost), n))) {
    if (k > 1L && hires_time() - t0 > budget) break
    c <- cases[[order(cost)[k]]]
    again <- run_capture(f, c$args)
    if (!identical(again$value, c$expected$value)) return(TRUE)
  }
  FALSE
}

vector_args <- function(args) {
  names_or_idx <- seq_along(args)
  names_or_idx[vapply(args, function(a) is.atomic(a) && length(a) > 1 &&
                        is.null(dim(a)), logical(1))]
}

basic_types <- c("double", "integer", "character", "logical")

is_plain_atomic <- function(a) is.atomic(a) && typeof(a) %in% basic_types

# Candidate edge inputs derived from one recorded call: a list of
# list(args, label). Cheap to build; only the ones selected get run.
edge_variants <- function(c) {
  args <- c$args
  out <- list()
  add <- function(a, what) {
    out[[length(out) + 1L]] <<- list(args = a, label = sprintf("%s, %s", c$id, what))
  }
  nm <- function(i) {
    n <- names(args)
    if (!is.null(n) && nzchar(n[i])) n[i] else paste0("..", i)
  }
  with_arg <- function(i, value) { a <- args; a[i] <- list(value); a }

  vec <- vector_args(args)
  mat <- which(vapply(args, function(a) is_plain_atomic(a) && length(dim(a)) == 2L, logical(1)))
  dfs <- which(vapply(args, is.data.frame, logical(1)))
  scal <- which(vapply(args, function(a) is_plain_atomic(a) && is.null(dim(a)) && length(a) == 1L, logical(1)))

  # Vectors: empty and length 1 (all together, so equal-length invariants hold).
  if (length(vec)) {
    empty <- args; one <- args
    for (i in vec) { empty[[i]] <- args[[i]][0]; one[[i]] <- args[[i]][1] }
    lab <- paste(vapply(vec, nm, ""), collapse = ", ")
    add(empty, sprintf("empty: %s", lab))
    add(one, sprintf("length 1: %s", lab))
  }
  # Matrices: no rows, one row, one column, dimnames added or removed.
  for (i in mat) {
    m <- args[[i]]
    add(with_arg(i, m[0, , drop = FALSE]), sprintf("%s with 0 rows", nm(i)))
    add(with_arg(i, m[1, , drop = FALSE]), sprintf("%s with 1 row", nm(i)))
    add(with_arg(i, m[, 1, drop = FALSE]), sprintf("%s with 1 column", nm(i)))
    if (is.null(dimnames(m))) {
      m2 <- m; dimnames(m2) <- list(paste0("r", seq_len(nrow(m))), paste0("c", seq_len(ncol(m))))
      add(with_arg(i, m2), sprintf("dimnames added to %s", nm(i)))
    } else {
      m2 <- m; dimnames(m2) <- NULL
      add(with_arg(i, m2), sprintf("dimnames removed from %s", nm(i)))
    }
  }
  # Data frames: no rows, one row.
  for (i in dfs) {
    add(with_arg(i, args[[i]][0, , drop = FALSE]), sprintf("%s with 0 rows", nm(i)))
    add(with_arg(i, args[[i]][1, , drop = FALSE]), sprintf("%s with 1 row", nm(i)))
  }
  # Missing and special values, one argument at a time.
  for (i in unique(c(vec, mat, scal))) {
    x <- args[[i]]
    if (!is_plain_atomic(x) || !length(x)) next
    na <- x; na[1] <- NA
    add(with_arg(i, na), sprintf("NA injected into %s", nm(i)))
    if (typeof(x) == "double" && !is.object(x)) {
      for (v in list(NaN, Inf, -Inf)) {
        y <- x; y[1] <- v
        add(with_arg(i, y), sprintf("%s injected into %s", format(v), nm(i)))
      }
    }
  }
  # Scalars: boundary values.
  for (i in scal) {
    x <- args[[i]]
    if (is.numeric(x) && !is.object(x)) {
      for (v in c(0, -1)) {
        y <- x; y[] <- v
        storage.mode(y) <- storage.mode(x)   # compiled code branches on the type
        add(with_arg(i, y), sprintf("%s set to %g", nm(i), v))
      }
    }
  }
  # Integer <-> double variants: results and error behaviour often differ.
  for (i in unique(c(vec, mat, scal))) {
    x <- args[[i]]
    if (is.object(x)) next   # factors, Dates, ...: numeric variants make no sense
    if (typeof(x) == "double" && all(is.finite(x)) && all(x == round(x)) &&
        all(abs(x) < .Machine$integer.max)) {
      y <- x; storage.mode(y) <- "integer"
      add(with_arg(i, y), sprintf("%s as integer", nm(i)))
    } else if (typeof(x) == "integer") {
      y <- x; storage.mode(y) <- "double"
      add(with_arg(i, y), sprintf("%s as double", nm(i)))
    }
  }
  # Names on vectors must survive (or not) exactly as the original does.
  for (i in vec) {
    x <- args[[i]]
    if (is.null(names(x))) {
      y <- x; names(y) <- paste0("n", seq_along(y))
      add(with_arg(i, y), sprintf("names added to %s", nm(i)))
    }
  }
  # Lists (nested data such as parsed JSON, or its description): the same
  # changes at the top and one level down.
  for (i in which(vapply(args, function(a) is.list(a) && !is.object(a), logical(1)))) {
    for (v in list_variants(args[[i]])) {
      add(with_arg(i, v$value), sprintf("%s: %s", nm(i), v$what))
    }
  }
  # Wrong type: the port must error where the original does.
  for (i in seq_along(args)) {
    x <- args[[i]]
    if (is.numeric(x) && !is.object(x)) add(with_arg(i, "a"), sprintf("%s replaced by a string", nm(i)))
    else if (is.character(x)) add(with_arg(i, 1), sprintf("%s replaced by a number", nm(i)))
  }
  out
}

# Changed copies of a list: list(value, what). Attributes are kept except where
# removing them is the point.
list_variants <- function(x, depth = 1L) {
  out <- list()
  add <- function(value, what) out[[length(out) + 1L]] <<- list(value = value, what = what)
  set <- function(i, value) { y <- x; y[i] <- list(value); y }
  if (depth == 1L) {
    add(NULL, "NULL")
    empty <- x[0L]
    for (a in setdiff(names(attributes(x)), "names")) attr(empty, a) <- attr(x, a, exact = TRUE)
    add(empty, "empty list")
    add("a", "replaced by a string")
  }
  if (!length(x)) return(out)
  add(set(1L, NULL), "first element NULL")
  add(set(length(x), list()), "last element an empty list")
  add(set(1L, "a"), "first element replaced by a string")
  if (!is.null(names(x))) {
    y <- x; names(y) <- NULL
    add(y, "names removed")
  }
  if (depth > 0L) {
    for (i in unique(c(1L, length(x)))) {
      if (!is.list(x[[i]]) || is.object(x[[i]])) next
      for (v in list_variants(x[[i]], depth - 1L)) {
        add(set(i, v$value), sprintf("element %d, %s", i, v$what))
      }
    }
  }
  out
}

# Choose which recorded calls to derive from: the smallest ones (cheap to run
# and they exercise the logic), plus a spread of larger ones for variety.
edge_sources <- function(recorded, from, slow_s = 0.5) {
  # Time is the better cost when it is known (a scalar argument can be a
  # one-second call); calls over `slow_s` are used only if few others exist.
  time <- vapply(recorded, function(c) c$time_s %||% NA_real_, 0)
  if (!anyNA(time) && length(time)) {
    fast <- which(time <= slow_s)
    recorded <- if (length(fast) >= 3L) recorded[fast] else recorded[order(time)][seq_len(min(3L, length(recorded)))]
  }
  if (length(recorded) <= from) return(recorded)
  sizes <- vapply(recorded, function(c) as.numeric(utils::object.size(c$args)), 0)
  ord <- order(sizes)
  small <- utils::head(ord, ceiling(from * 0.75))
  rest <- setdiff(ord, small)
  spread <- if (length(rest)) rest[unique(round(seq(1, length(rest), length.out = from - length(small))))] else integer()
  recorded[unique(c(small, spread))]
}

derive_edge_cases <- function(recorded, f, max_edge, from = 20, time_budget = 5) {
  out <- list()
  hashes <- character()
  sources <- edge_sources(recorded, from)
  # When even the cheapest calls are slow, every variant costs as much as the call.
  src_time <- vapply(sources, function(c) c$time_s %||% 0, 0)
  if (length(src_time) && all(src_time > 0.5)) time_budget <- min(time_budget, 2)
  # Interleave variants across recorded calls so a cap on max_edge doesn't
  # drop later calls entirely.
  cands <- lapply(sources, edge_variants)
  longest <- max(0L, vapply(cands, length, 0L))
  t0 <- hires_time()
  for (k in seq_len(longest)) {
    for (cl in cands) {
      if (k > length(cl)) next
      if (length(out) >= max_edge || hires_time() - t0 > time_budget) return(out)
      v <- cl[[k]]
      h <- digest::digest(v$args)
      if (h %in% hashes) next
      hashes[length(hashes) + 1L] <- h
      expected <- run_capture(f, v$args)
      out[[length(out) + 1L]] <- list(
        id = sprintf("edge-%04d", length(out) + 1L), kind = "edge",
        label = v$label, args = v$args, expected = expected,
        # A wrong-type input the original happens to accept is accidental
        # behaviour; a port that rejects it is reported, not failed.
        advisory = grepl("replaced by a", v$label, fixed = TRUE) && is.null(expected$error)
      )
    }
  }
  out
}

scale_value <- function(x, k, max_elements, depth = 2L) {
  if (is.data.frame(x)) {
    n <- min(nrow(x) * k, max_elements)
    idx <- rep_len(seq_len(nrow(x)), n)
    out <- x[idx, , drop = FALSE]
    rownames(out) <- NULL
    return(out)
  }
  if (is.atomic(x) && is.null(dim(x)) && length(x) > 1) {
    n <- min(length(x) * k, max_elements)
    at <- attributes(x)
    out <- rep_len(x, n)
    keep <- setdiff(names(at), "names")
    for (a in keep) attr(out, a) <- at[[a]]
    return(out)
  }
  if (is.list(x) && !is.object(x) && length(x)) {
    if (is.null(names(x))) {
      if (length(x) > 1) return(rep_len(x, min(length(x) * k, max_elements)))
    } else if (depth > 0L) {
      # a record such as list(Items = ..., Count = 1): scale the lists inside it
      for (i in seq_along(x)) {
        if (is.list(x[[i]])) x[i] <- list(scale_value(x[[i]], k, max_elements, depth - 1L))
      }
    }
  }
  x
}

# Scale the vectors of a call, and with them any single number that was the
# length of one (`size = length(x)`): left behind, it keeps the work the same.
scale_args <- function(args, k, max_elements) {
  scaled <- lapply(args, scale_value, k = k, max_elements = max_elements)
  grown <- which(vapply(seq_along(args), function(i) !identical(scaled[[i]], args[[i]]), logical(1)))
  if (!length(grown)) return(scaled)
  before <- vapply(args[grown], NROW, 0)
  after <- vapply(scaled[grown], NROW, 0)
  for (i in seq_along(args)) {
    v <- args[[i]]
    if (!is.numeric(v) || is.object(v) || length(v) != 1L || !is.null(dim(v)) || is.na(v)) next
    hit <- match(v, before[before > 1])
    if (is.na(hit)) next
    new <- after[before > 1][[hit]]
    storage.mode(new) <- storage.mode(v)
    scaled[[i]][] <- new
  }
  scaled
}

# Longest a scaled case may be predicted to take the original (seconds).
max_scaled_s <- 20

derive_scaled_cases <- function(recorded, f, factors, max_elements,
                                n_base = 3, time_budget = 5) {
  sizes <- vapply(recorded, function(c) as.numeric(utils::object.size(c$args)), 0)
  base <- recorded[utils::head(order(-sizes), n_base)]
  out <- list()
  for (c in base) {
    for (k in sort(factors)) {
      # at least linear in the input: skip a factor that would take minutes
      if ((c$time_s %||% 0) * k > max_scaled_s) break
      args <- scale_args(c$args, k, max_elements)
      if (identical(args, c$args)) next
      t0 <- hires_time()
      exp <- run_capture(f, args)
      el <- hires_time() - t0
      # Scaling can break invariants of the input; drop cases that newly error.
      if (!is.null(exp$error) && is.null(c$expected$error)) next
      out[[length(out) + 1L]] <- list(
        id = sprintf("scale-%04d", length(out) + 1L), kind = "scale",
        label = sprintf("%s x%g", c$id, k), factor = k, base = c$id,
        args = args, expected = exp, original_time_s = el,
        # ten times the input in about the same time: the work didn't grow
        flat = k >= 10 && el < 2 * max(c$time_s %||% 0, 2e-5)
      )
      if (el > time_budget) break
    }
  }
  out
}

write_cases <- function(cases, dir, format) {
  for (c in cases) save_case(c, file.path(dir, paste0(c$id, ".rds")), format)
  invisible()
}

# Signatures ------------------------------------------------------------------

infer_signature <- function(f, cases) {
  fmls <- formals(f)
  arg_names <- names(fmls)
  args <- lapply(arg_names, function(nm) {
    present <- vapply(cases, function(c) nm %in% names(c$args), logical(1))
    vals <- lapply(cases[present], function(c) c$args[[nm]])
    default <- if (empty_at(fmls, nm)) NULL else paste(deparse(fmls[[nm]]), collapse = " ")
    c(list(name = nm, supplied_in = sum(present), missing_in = sum(!present),
           default = default),
      summarise_values(vals))
  })
  outs <- lapply(cases, function(c) c$expected$value)
  errs <- vapply(cases, function(c) !is.null(c$expected$error), logical(1))
  ret <- summarise_values(outs[!errs])
  ret$length_relation <- length_relation(cases[!errs])
  list(
    args = args,
    returns = ret,
    errors_in = sum(errs),
    error_messages = unique(utils::head(unlist(lapply(cases[errs], function(c) c$expected$error$message)), 5)),
    warnings_in = sum(vapply(cases, function(c) length(c$expected$warnings) > 0, logical(1)))
  )
}

summarise_values <- function(vals) {
  if (!length(vals)) return(list(types = character(), classes = character()))
  lens <- vapply(vals, function(v) as.numeric(NROW(v)), 0)
  atomic <- vapply(vals, is.atomic, logical(1))
  list(
    types = unique(vapply(vals, typeof, "")),
    classes = unique(vapply(vals, function(v) paste(class(v), collapse = "/"), "")),
    length_min = min(lens), length_max = max(lens),
    has_na = any(vapply(vals[atomic], function(v) length(v) > 0 && anyNA(v), logical(1))),
    attributes = unique(unlist(lapply(vals, function(v) setdiff(names(attributes(v)), c("class"))))),
    elements = element_types(vals),
    example = describe_obj(vals[[1]])
  )
}

# The types found under each name of list and data frame values, as
# "x: double", "id: integer/double". Compiled code has to cope with all of them.
element_types <- function(vals, max_names = 20L) {
  lists <- Filter(function(v) is.list(v) && !is.null(names(v)), vals)
  if (!length(lists)) return(NULL)
  nms <- utils::head(setdiff(unique(unlist(lapply(lists, names))), ""), max_names)
  I(vapply(nms, function(n) {
    types <- unique(unlist(lapply(lists, function(v) {
      if (!n %in% names(v)) return("absent")
      x <- .subset2(v, n)
      if (is.object(x)) class(x)[1] else typeof(x)
    })))
    paste0(n, ": ", paste(types, collapse = "/"))
  }, "", USE.NAMES = FALSE))
}

length_relation <- function(cases) {
  if (!length(cases)) return(NULL)
  out_len <- vapply(cases, function(c) as.numeric(NROW(c$expected$value)), 0)
  if (all(out_len == 1)) return("always length 1")
  nms <- unique(unlist(lapply(cases, function(c) names(c$args))))
  for (nm in nms[nzchar(nms)]) {
    in_len <- vapply(cases, function(c) if (nm %in% names(c$args)) as.numeric(NROW(c$args[[nm]])) else NA_real_, 0)
    if (all(!is.na(in_len)) && all(in_len == out_len)) return(paste("same length as", nm))
  }
  sprintf("varies (%g to %g)", min(out_len), max(out_len))
}


# Calls captured by bn_scan() ------------------------------------------------------

# Hash of what the function does, not of where it was read from: srcrefs carry the
# file's modification time, so touching a file would otherwise invalidate it.
fn_source_hash <- function(f) {
  digest::digest(list(deparse(formals(f), control = "digits17"),
                      deparse(body(f), control = "digits17")))
}

workload_id <- function(wl) {
  if (identical(wl$type, "script") && file.exists(wl$file)) return(unname(tools::md5sum(wl$file)))
  describe_workload(wl)
}

save_captured <- function(path, captured, wl, originals) {
  d <- bn_dir(path, "captured")
  unlink(d, recursive = TRUE)
  if (!length(captured)) return(invisible())
  bn_ensure_dir(d)
  for (fn in names(captured)) {
    cp <- captured[[fn]]
    if (!length(cp$args) || is.null(originals[[fn]])) next
    saveRDS(list(fn = fn, args = cp$args, seen = cp$seen, too_big = cp$too_big,
                 recursive = cp$recursive %||% 0L,
                 created = format(Sys.time(), "%Y-%m-%d %H:%M"),
                 fn_hash = fn_source_hash(originals[[fn]]), workload = workload_id(wl)),
            file.path(d, paste0(safe_name(fn), ".rds")))
  }
  invisible()
}

# The captured calls for fn, or NULL when there are none or they no longer apply
# (the function was edited, or the workload is not the one the scan used).
captured_calls <- function(path, fn, original, wl) {
  f <- file.path(bn_dir(path, "captured"), paste0(safe_name(fn), ".rds"))
  if (!file.exists(f)) return(NULL)
  cp <- tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(cp) || !length(cp$args)) return(NULL)
  if (!identical(cp$fn_hash, fn_source_hash(original)) || !identical(cp$workload, workload_id(wl))) return(NULL)
  cp
}
