# Random comparison ------------------------------------------------------------
#
# Recorded calls show how a function is used, and edge cases change one thing at
# a time. Ports of functions that walk nested data break on combinations: a NULL
# three levels down, but only under one kind of description. So bn_verify() also
# makes up calls: it takes recorded arguments, applies a few random changes at
# random depths (borrowing values and attributes seen elsewhere in the
# recordings), and compares the port with the R original on each.
#
# Made-up input is often nonsense, so the rule is lopsided: where the original
# returned a value, the port must return the same one. Two things are reported
# but are not failures: the original failing where the port does not, and any
# difference when a whole argument is a kind of value no recorded call passed
# there (a string for a number: what R does then is accidental, as with the
# "replaced by a string" edge cases).

random_max_failures <- 25L   # differing cases to collect before stopping
random_time_limit_s <- 1     # one original call may take this long
random_base_bytes <- 5e4     # recorded calls this small are used as starting points

# Attributes that describe an object's structure; the rest (shape tags and the
# like) are data the function may branch on, and get mutated.
structural_attrs <- c("names", "dim", "dimnames", "class", "row.names", "srcref", "levels", "tsp")

# The short strings written in a function and the package functions it uses: the
# tags, type names and keys it looks for. Recordings often exercise only some of
# them, and a branch nobody's data reaches is where ports go wrong unnoticed.
source_words <- function(env, fn, max_words = 200L) {
  words <- character()
  walk <- function(e) {
    if (is.character(e)) {
      words <<- c(words, e)
    } else if (is.call(e) || is.pairlist(e)) {
      for (i in seq_along(e)) if (!empty_at(e, i)) walk(e[[i]])
    }
  }
  seen <- character(); todo <- fn
  while (length(todo)) {
    f <- todo[[1L]]; todo <- todo[-1L]
    if (f %in% seen) next
    g <- get0(f, envir = env, mode = "function", inherits = FALSE)
    if (is.null(g) || is.primitive(g)) next
    seen <- c(seen, f)
    walk(body(g))
    # names listed by switch() are strings the function compares against too
    for (call in switch_calls(body(g))) words <- c(words, names(call)[-(1:2)])
    todo <- c(todo, global_refs(g))
  }
  words <- unique(words[!is.na(words)])
  utils::head(words[nchar(words) <= 30L & !grepl("[[:space:]%]", words)], max_words)
}

switch_calls <- function(expr) {
  if (!is.call(expr)) return(list())
  here <- if (identical(expr[[1L]], as.name("switch"))) list(expr) else list()
  for (i in seq_along(expr)) {
    if (!empty_at(expr, i)) here <- c(here, switch_calls(expr[[i]]))
  }
  here
}

# Values, attributes and names seen anywhere in the recorded arguments.
random_pool <- function(arg_sets, words = character(), max_nodes = 20000L, per_shape = 3L,
                        max_values = 300L) {
  values <- new.env(parent = emptyenv())
  attrs <- new.env(parent = emptyenv())
  names_seen <- character()
  nodes <- 0L
  n_values <- 0L
  keep <- function(env, key, v, limit) {
    cur <- env[[key]] %||% list()
    if (length(cur) >= limit) return(FALSE)
    if (any(vapply(cur, identical, logical(1), v))) return(FALSE)
    env[[key]] <- c(cur, list(v))
    TRUE
  }
  visit <- function(x, depth) {
    nodes <<- nodes + 1L
    if (nodes > max_nodes || depth > 12L) return(invisible())
    if (n_values < max_values && !is.environment(x) && utils::object.size(x) <= 5000) {
      if (keep(values, digest::digest(value_shape(x)), x, per_shape)) n_values <<- n_values + 1L
    }
    for (a in setdiff(names(attributes(x)), structural_attrs)) {
      v <- attr(x, a, exact = TRUE)
      keep(attrs, a, v, 40L)
      if (is.list(v)) {
        for (s in names(v)[nzchar(names(v))]) keep(attrs, paste0(a, "$", s), v[[s]], 20L)
      }
    }
    if (typeof(x) == "list") {
      names_seen <<- union(names_seen, utils::head(names(x), 50L))
      for (el in unclass(x)) visit(el, depth + 1L)
    }
  }
  for (args in arg_sets) for (a in args) visit(a, 0L)
  list(values = unname(unlist(mget(ls(values, all.names = TRUE), envir = values), recursive = FALSE)),
       attrs = mget(ls(attrs, all.names = TRUE), envir = attrs),
       names = names_seen[nzchar(names_seen)],
       words = words[nzchar(words)])
}

pick <- function(x) x[[sample.int(length(x), 1L)]]

random_atoms <- list(NULL, list(), "a", "", "1", 1, 0, -1, 1L, TRUE, NA, NA_character_,
                     character(0), numeric(0), logical(0), c("a", "b"), list(NULL), list("a"))

# `value`, wearing the descriptive attributes of `like`.
with_attrs_of <- function(value, like) {
  if (is.null(value)) return(value)
  for (a in setdiff(names(attributes(like)), structural_attrs)) {
    attr(value, a) <- attr(like, a, exact = TRUE)
  }
  value
}

# Change one thing about x itself.
random_change <- function(x, pool) {
  ops <- c("atom", "pool", "pool_attrs")
  if (typeof(x) == "list" && !is.data.frame(x)) {
    ops <- c(ops, if (length(x)) c("drop", "repeat", "unname", "rename"), "append", "empty")
  } else if (is.atomic(x) && !is.null(x) && is.null(dim(x)) && !is.object(x)) {
    ops <- c(ops, "empty", "append", if (length(x)) c("first", "na", "retype", "repeat"))
    # R code often accepts a factor where it expects strings; compiled code rarely does
    if (is.character(x) && length(x)) ops <- c(ops, "factor")
    # counts and positions break at their limits: as likely as all the rest
    if (is.numeric(x) && length(x)) ops <- c(ops, rep("number", length(ops)))
  }
  op <- pick(ops)
  if (op == "atom") {
    v <- if (length(pool$words) && stats::runif(1) < 0.25) pick(pool$words) else pick(random_atoms)
    return(if (stats::runif(1) < 0.5) v else with_attrs_of(v, x))
  }
  if (op == "pool") return(pick(pool$values))
  if (op == "pool_attrs") return(with_attrs_of(pick(pool$values), x))
  if (op == "number") return(random_number(x))
  if (op == "factor") return(factor(x))
  cl <- oldClass(x)
  y <- x
  oldClass(y) <- NULL
  n <- length(y)
  y <- switch(op,
    drop = keep_attrs(y[-sample.int(n, 1L)], y),
    `repeat` = keep_attrs(y[c(seq_len(n), sample.int(n, 1L))], y),
    unname = { names(y) <- NULL; y },
    rename = {
      nm <- names(y) %||% rep("", n)
      keys <- c(pool$names, pool$words)
      nm[sample.int(n, 1L)] <- if (length(keys)) pick(keys) else "a"
      names(y) <- nm
      y
    },
    append = {
      v <- if (typeof(y) == "list") list(pick(pool$values)) else pick(list("a", 1, NA))
      keys <- c(pool$names, pool$words)
      if (!is.null(names(y)) && length(keys)) names(v) <- pick(keys)
      keep_attrs(c(y, v), y)
    },
    empty = keep_attrs(y[0L], y),
    first = keep_attrs(y[1L], y),
    na = { y[sample.int(n, 1L)] <- NA; y },
    retype = with_attrs_of(if (is.character(y)) suppressWarnings(as.numeric(y)) else as.character(y), y))
  oldClass(y) <- cl
  y
}

# One element of a numeric vector moved to or past a boundary, keeping the type
# (compiled code takes different paths for integers and doubles). Large values
# stay modest: a count of a billion would only test the memory limit.
random_number <- function(x) {
  i <- sample.int(length(x), 1L)
  v <- x[[i]]
  near <- if (is.finite(v) && abs(v) < 1e6) c(v + 1, v - 1, -v, min(abs(v) * 100, 1e4))
  new <- pick(as.list(c(0, 1, -1, 2, 10, 1000, near)))
  if (is.integer(x)) new <- as.integer(new)
  x[i] <- new
  x
}

# Subsetting drops every attribute but names: put the others back.
keep_attrs <- function(new, old) {
  for (a in setdiff(names(attributes(old)), c("names", "dim", "dimnames"))) {
    attr(new, a) <- attr(old, a, exact = TRUE)
  }
  new
}

# Change one descriptive attribute of x: remove it, swap it for one seen
# elsewhere, or change one entry inside it.
random_attr_change <- function(x, pool) {
  have <- setdiff(names(attributes(x)), structural_attrs)
  a <- pick(have)
  value <- attr(x, a, exact = TRUE)
  op <- pick(c("remove", "swap", if (is.list(value)) c("entry", "entry", "entry")))
  if (op == "remove") {
    value <- NULL
  } else if (op == "swap") {
    value <- pick(pool$attrs[[a]])
  } else {
    keys <- names(pool$attrs)[startsWith(names(pool$attrs), paste0(a, "$"))]
    # an entry seen in the recordings, or one the code might look for
    entry <- if (length(pool$words) && (!length(keys) || stats::runif(1) < 0.3)) {
      pick(pool$words)
    } else if (length(keys)) {
      substring(pick(keys), nchar(a) + 2L)
    } else return(x)
    seen <- pool$attrs[[paste0(a, "$", entry)]]
    new <- if (length(pool$words) && (!length(seen) || stats::runif(1) < 0.3)) {
      # the empty string is the boundary most code tests for
      pick(list("", pick(pool$words), if (length(pool$names)) pick(pool$names) else "a"))
    } else if (length(seen)) pick(seen) else ""
    value[entry] <- if (stats::runif(1) < 0.25) NULL else list(new)
  }
  attr(x, a) <- value
  x
}

# Walk to a random place in x and change it there.
random_mutate <- function(x, pool, depth = 0L) {
  if (typeof(x) == "list" && !is.data.frame(x) && length(x) && depth < 10L &&
      stats::runif(1) < 0.65) {
    cl <- oldClass(x)
    y <- x
    oldClass(y) <- NULL
    i <- sample.int(length(y), 1L)
    y[i] <- list(random_mutate(y[[i]], pool, depth + 1L))
    oldClass(y) <- cl
    return(y)
  }
  if (is.environment(x) || is.function(x)) return(x)
  if (length(setdiff(names(attributes(x)), structural_attrs)) && stats::runif(1) < 0.35) {
    return(random_attr_change(x, pool))
  }
  random_change(x, pool)
}

# The broad kind of a value, for telling a wrong-type argument from an unusual one.
value_kind <- function(x) {
  if (is.numeric(x) && !is.object(x)) return("number")
  paste(c(typeof(x), oldClass(x)), collapse = "/")
}

argument_kinds <- function(arg_sets) {
  out <- list()
  for (args in arg_sets) {
    for (i in seq_along(args)) {
      key <- arg_key(args, i)
      out[[key]] <- union(out[[key]], value_kind(args[[i]]))
    }
  }
  out
}

arg_key <- function(args, i) {
  nm <- names(args)[i]
  if (length(nm) && !is.na(nm) && nzchar(nm)) nm else paste0("..", i)
}

foreign_argument <- function(args, kinds) {
  any(vapply(seq_along(args), function(i) !value_kind(args[[i]]) %in% kinds[[arg_key(args, i)]], logical(1)))
}

random_args <- function(bases, pool) {
  args <- pick(bases)
  if (!length(args)) return(NULL)
  # an argument from another call: combinations the workload never made
  if (length(args) > 1L && stats::runif(1) < 0.15) {
    other <- pick(bases)
    i <- sample.int(length(args), 1L)
    nm <- names(args)[i]
    if (!is.null(nm) && nm %in% names(other)) args[nm] <- other[nm]
  }
  for (k in seq_len(sample.int(3L, 1L, prob = c(0.5, 0.3, 0.2)))) {
    i <- sample.int(length(args), 1L)
    args[i] <- list(random_mutate(args[[i]], pool))
  }
  args
}

# An independent copy of a call's arguments (see run_capture()).
fresh_copy <- function(args) unserialize(serialize(args, NULL))

# Run the original with a time limit; NULL when the case can't be judged (too
# slow, or runaway recursion, which says nothing about the port).
run_original <- function(f, args) {
  setTimeLimit(elapsed = random_time_limit_s, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf))
  out <- run_capture(f, args)
  msg <- out$error$message %||% ""
  if (grepl("time limit|nested too deeply|C stack usage|cannot allocate", msg)) return(NULL)
  out
}

# Make a differing call smaller while it still differs, so there is something a
# person can read: drop list elements and shorten vectors, depth first.
shrink_args <- function(args, differs, max_tries = 400L, time_budget = 5) {
  tries <- 0L
  t0 <- hires_time()
  spent <- function() tries >= max_tries || hires_time() - t0 > time_budget
  get_at <- function(path) {
    x <- args[[path[1]]]
    for (i in path[-1]) x <- unclass(x)[[i]]
    x
  }
  set_in <- function(x, path, value) {
    if (!length(path)) return(value)
    cl <- oldClass(x)
    oldClass(x) <- NULL
    x[path[1]] <- list(set_in(x[[path[1]]], path[-1], value))
    oldClass(x) <- cl
    x
  }
  attempt <- function(path, value) {
    tries <<- tries + 1L
    cand <- args
    cand[path[1]] <- list(set_in(args[[path[1]]], path[-1], value))
    if (!isTRUE(differs(cand))) return(FALSE)
    args <<- cand
    TRUE
  }
  shrink_at <- function(path) {
    x <- get_at(path)
    if (!(typeof(x) == "list" || is.atomic(x)) || is.object(x) && typeof(x) != "list" ||
        is.data.frame(x) || !is.null(dim(x))) return(invisible())
    i <- length(x)
    while (i >= 1L && length(x) > 1L && !spent()) {
      cl <- oldClass(x)
      y <- x
      oldClass(y) <- NULL
      # first try keeping only this element, then dropping it
      one <- keep_attrs(y[i], y)
      oldClass(one) <- cl
      if (attempt(path, one)) { x <- one; break }
      less <- keep_attrs(y[-i], y)
      oldClass(less) <- cl
      if (attempt(path, less)) x <- less
      i <- i - 1L
    }
    if (typeof(x) == "list") {
      for (j in seq_along(x)) {
        if (spent()) break
        shrink_at(c(path, j))
      }
    }
    invisible()
  }
  for (i in seq_along(args)) shrink_at(i)
  args
}

# Does the function, or anything it calls in the package, make a foreign call?
# Compiled code can change things bottleneck can't see (files, shared memory).
calls_compiled_code <- function(analysis, fn) {
  seen <- character(); todo <- fn
  while (length(todo)) {
    f <- todo[[1]]; todo <- todo[-1]
    if (f %in% seen || is.null(analysis[[f]])) next
    seen <- c(seen, f)
    if (isTRUE(analysis[[f]]$uses_foreign)) return(TRUE)
    todo <- c(todo, analysis[[f]]$internal_calls)
  }
  FALSE
}

# Does the function, or anything it calls in the package, make a foreign call?
# Compiled code can change things bottleneck can't see (files, shared memory).
calls_compiled_code <- function(originals, fn) {
  fns <- ns_functions(originals)
  fns <- fns[!grepl("^\\..+_r$", fns)]
  analysis <- analyse_all(originals, fns)
  seen <- character(); todo <- fn
  while (length(todo)) {
    f <- todo[[1]]; todo <- todo[-1]
    if (f %in% seen || is.null(analysis[[f]])) next
    seen <- c(seen, f)
    if (isTRUE(analysis[[f]]$uses_foreign)) return(TRUE)
    todo <- c(todo, analysis[[f]]$internal_calls)
  }
  FALSE
}

# Why random comparison must not run for this function, or NULL when it may.
random_skip_reason <- function(path, originals, fn) {
  sig_file <- file.path(candidate_dir(path, fn), "signature.json")
  if (file.exists(sig_file) && isTRUE(read_json(sig_file)$nondeterministic)) {
    return("the original gives different results for the same input")
  }
  unsafe_reason(originals, fn, c("io", "side_effect", "network", "nondeterministic"))
}

# Why `fn` must not be run on arguments nobody passed to it, or NULL when it may.
# With a changed path or name it could overwrite or delete something real.
unsafe_reason <- function(ns, fn, categories = c("io", "side_effect", "network")) {
  fns <- ns_functions(ns)
  fns <- fns[!grepl("^\\..+_r$", fns)]
  if (!fn %in% fns) return(NULL)
  analysis <- analyse_all(ns, fns)
  unsafe <- Filter(function(b) {
    b$category %in% categories ||
      grepl("^(eval|evalq|eval\\.parent)( |$)", b$reason)   # data run as code
  }, analysis[[fn]]$all_blockers)
  if (!length(unsafe)) return(NULL)
  sprintf("made-up arguments must not reach code with %s (%s)",
          paste(unique(vapply(unsafe, `[[`, "", "category")), collapse = ", "),
          unsafe[[1]]$reason)
}

found_max <- 200L

# Calls on which a port differed once. They are tied to the original's source:
# editing it makes the stored results stale.
save_found <- function(cdir, original, args, expected) {
  if (is.null(expected)) return(invisible())
  d <- file.path(cdir, "found")
  bn_ensure_dir(d)
  id <- paste0("found-", substr(digest::digest(args), 1L, 12L))
  file <- file.path(d, paste0(id, ".rds"))
  if (file.exists(file) || length(list.files(d)) >= found_max) return(invisible())
  saveRDS(list(id = id, kind = "found", label = "differed in an earlier run", args = args,
               expected = expected, fn_hash = fn_source_hash(original)), file)
}

found_cases <- function(cdir, original) {
  if (is.null(original)) return(list())
  hash <- fn_source_hash(original)
  Filter(function(c) identical(c$fn_hash, hash), load_cases(file.path(cdir, "found")))
}

# Compare the port `f` with the original on `n` made-up calls (fewer if
# `time_budget` runs out). Differing cases are shrunk and saved under
# candidates/<fn>/random/. The same seed and recordings give the same cases.
random_compare <- function(path, ns, fn, f, tolerance, n, seed, time_budget = 30,
                           progress = NULL) {
  cdir <- candidate_dir(path, fn)
  rdir <- file.path(cdir, "random")
  unlink(rdir, recursive = TRUE)
  none <- function(why) list(compared = 0L, differed = 0L, failures = list(),
                             note = paste("no random comparison:", why))
  originals <- isolated_originals(ns)
  why <- random_skip_reason(path, originals, fn)
  if (!is.null(why)) return(none(why))
  original <- get(fn, envir = originals)
  original_kept <- get(orig_name(fn), envir = ns)
  recorded <- load_cases(file.path(cdir, "calls"))
  arg_sets <- lapply(recorded, `[[`, "args")
  arg_sets <- arg_sets[lengths(arg_sets) > 0]
  if (!length(arg_sets)) return(none("the recorded calls have no arguments"))
  sizes <- vapply(arg_sets, function(a) as.numeric(utils::object.size(a)), 0)
  bases <- arg_sets[sizes <= random_base_bytes]
  if (!length(bases)) bases <- arg_sets[utils::head(order(sizes), 3L)]

  # Reproducible, without disturbing the caller's random numbers.
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_seed <- if (had) get(".Random.seed", envir = globalenv())
  on.exit(if (had) assign(".Random.seed", old_seed, envir = globalenv())
          else suppressWarnings(rm(".Random.seed", envir = globalenv())), add = TRUE)
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")

  pool <- random_pool(utils::head(arg_sets[order(sizes)], 200L), source_words(originals, fn))
  kinds_seen <- argument_kinds(arg_sets)
  bn_ensure_dir(rdir)
  current <- file.path(rdir, "current.rds")
  hashes <- new.env(parent = emptyenv())
  compared <- 0L; lenient <- 0L; lenient_example <- NULL
  wrong_type <- 0L; wrong_type_example <- NULL
  quiet <- list(); quiet_n <- 0L
  differing <- list()
  t0 <- hires_time()
  for (i in seq_len(n)) {
    if (hires_time() - t0 > time_budget || length(differing) >= random_max_failures) break
    # a change that can't be applied to this value just loses the case
    args <- tryCatch(random_args(bases, pool), error = function(e) NULL)
    if (is.null(args)) next
    h <- digest::digest(args)
    if (!is.null(hashes[[h]])) next
    hashes[[h]] <- TRUE
    expected <- run_original(original, args)
    if (is.null(expected)) next
    # saved first: if the compiled code takes the process down, this is the input
    saveRDS(args, current, compress = FALSE)
    if (!is.null(progress)) {
      writeLines(c(sprintf("random case %d (seed %d)", i, as.integer(seed)),
                   paste("arguments saved in", current)), progress)
    }
    actual <- run_capture(f, args)
    cmp <- compare_outcome(expected, actual, tolerance)
    if (!is.null(expected$error)) {
      if (!cmp$ok && !foreign_argument(args, kinds_seen)) {
        # the original refuses input of a kind it normally gets, the port doesn't
        quiet_n <- quiet_n + 1L
        if (length(quiet) < 50L) quiet[[length(quiet) + 1L]] <- args
      } else if (!cmp$ok) {
        lenient <- lenient + 1L
        lenient_example <- lenient_example %||% expected$error$message
      }
      next
    }
    if (!cmp$ok && foreign_argument(args, kinds_seen)) {
      wrong_type <- wrong_type + 1L
      wrong_type_example <- wrong_type_example %||%
        paste(vapply(args, describe_obj, "", max_chars = 60), collapse = "; ")
      next
    }
    compared <- compared + 1L
    if (!cmp$ok) differing[[length(differing) + 1L]] <- list(i = i, args = args, reason = cmp$reason)
  }
  unlink(current)

  # One example per kind of difference first, so a fix can address each.
  if (length(differing)) {
    kinds <- vapply(differing, `[[`, "", "reason")
    differing <- differing[order(duplicated(kinds))]
  }
  differs <- function(args) {
    e <- run_original(original, args)
    if (is.null(e) || !is.null(e$error) || foreign_argument(args, kinds_seen)) return(FALSE)
    !compare_outcome(e, run_capture(f, args), tolerance)$ok
  }
  # Every difference is kept and replayed by later runs, whatever their seed.
  for (d in differing[-seq_len(min(5L, length(differing)))]) {
    save_found(cdir, original_kept, d$args, run_original(original, d$args))
  }
  failures <- lapply(seq_along(utils::head(differing, 5L)), function(k) {
    d <- differing[[k]]
    args <- tryCatch(shrink_args(d$args, differs), error = function(e) d$args)
    if (!differs(args)) args <- d$args
    expected <- run_original(original, args) %||% run_capture(original, args)
    id <- sprintf("random-%04d", k)
    case <- list(id = id, kind = "random", label = sprintf("random case %d, seed %d", d$i, as.integer(seed)),
                 args = args, expected = expected)
    saveRDS(case, file.path(rdir, paste0(id, ".rds")))
    save_found(cdir, original_kept, args, expected)
    actual <- run_capture(f, args)
    cmp <- compare_outcome(expected, actual, tolerance)
    list(case = id, kind = "random", label = case$label, reason = cmp$reason,
         args = lapply(args, describe_obj),
         expected = outcome_text(expected), actual = outcome_text(actual), diff = cmp$diff,
         file = sub(paste0(path, "/"), "", file.path(rdir, paste0(id, ".rds")), fixed = TRUE))
  })
  quiet_res <- quiet_divergences(quiet, quiet_n, original, f, kinds_seen, rdir, path)
  note <- c(
    if (calls_compiled_code(originals, fn)) {
      paste("random cases ran compiled code, whose effects outside its arguments (files, shared memory) bottleneck",
            "cannot see: if it has any, use random = 0")
    },
    if (lenient) sprintf("advisory: %d random case(s) where the original failed and the port did not, e.g. original error: %s",
                         lenient, lenient_example),
    if (wrong_type) sprintf("advisory: %d random case(s) differ on an argument of a kind no recorded call passed, e.g. %s",
                            wrong_type, wrong_type_example),
    if (length(differing) >= random_max_failures)
      sprintf("random comparison stopped after %d differing cases", random_max_failures))
  list(compared = compared, differed = length(differing), failures = failures, note = note,
       quiet = quiet_res)
}

# Inputs of a kind the recorded calls passed, which the original rejects with an
# error and the port accepts. Not a failure (the port is more lenient), but a
# caller relying on the error would behave differently. Up to three small
# examples are kept in random/quiet/.
quiet_divergences <- function(cases, count, original, f, kinds_seen, rdir, path) {
  if (!count) return(NULL)
  is_quiet <- function(args) {
    e <- run_original(original, args)
    !is.null(e) && !is.null(e$error) && !foreign_argument(args, kinds_seen) &&
      is.null(run_capture(f, args)$error)
  }
  sizes <- vapply(cases, function(a) as.numeric(utils::object.size(a)), 0)
  chosen <- cases[utils::head(order(sizes), 3L)]
  qdir <- file.path(rdir, "quiet")
  bn_ensure_dir(qdir)
  examples <- list(); k <- 0L
  for (args in chosen) {
    small <- tryCatch(shrink_args(args, is_quiet), error = function(e) args)
    if (!is_quiet(small)) small <- args
    expected <- run_original(original, small)
    if (is.null(expected) || is.null(expected$error)) next
    k <- k + 1L
    id <- sprintf("quiet-%04d", k)
    file <- file.path(qdir, paste0(id, ".rds"))
    saveRDS(list(id = id, kind = "quiet", label = "the original errors, the port returns a value",
                 args = small, expected = expected), file)
    examples[[k]] <- list(args = lapply(small, describe_obj), original_error = expected$error$message,
                          port_returned = outcome_text(run_capture(f, small)),
                          file = sub(paste0(path, "/"), "", file, fixed = TRUE))
  }
  list(count = count, examples = examples)
}
