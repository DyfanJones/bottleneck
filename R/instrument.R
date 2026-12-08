# Instrumenting functions in place -------------------------------------------
#
# Rather than wrapping functions in `function(...)` (which breaks
# substitute(), missing() defaults and match.call()), bottleneck injects code
# at the start of the function's own body, so formals, the enclosing
# environment and the call frame are unchanged. The hook functions are
# embedded as objects in the injected call, so no lookup is needed at run time.

# Make any `on.exit()` in the original body additive so it can't remove ours.
# Nested function definitions are left alone: their on.exit belongs to them.
make_on_exit_additive <- function(expr) {
  if (!is.call(expr)) return(expr)
  head <- expr[[1]]
  if (identical(head, as.name("function"))) return(expr)
  if (identical(head, as.name("on.exit"))) {
    if (is.null(names(expr)) || !"add" %in% names(expr)) {
      expr[["add"]] <- TRUE
    }
  }
  for (i in seq_along(expr)[-1]) {
    if (!empty_at(expr, i) && !is.null(expr[[i]])) {
      expr[[i]] <- make_on_exit_additive(expr[[i]])
    }
  }
  expr
}

missing_arg <- function(x) identical(x, quote(expr = ))

# Is element i of a call/pairlist the empty symbol (e.g. x[, 1] or function(x) )?
empty_at <- function(x, i) identical(x[[i]], quote(expr = ))

# Return a copy of `f` whose body runs `enter_call` first and `exit_call` on
# exit. `enter_call`/`exit_call` are language objects evaluated in f's frame.
inject <- function(f, enter_call, exit_call = NULL) {
  original <- body(f)
  original <- make_on_exit_additive(original)
  new_body <- if (is.null(exit_call)) {
    call("{", enter_call, original)
  } else {
    call("{", enter_call,
         as.call(list(as.name("on.exit"), exit_call, add = TRUE)),
         original)
  }
  attrs <- attributes(f)
  body(f) <- new_body
  # keep class etc, but drop the now-wrong srcref
  attrs$srcref <- NULL
  for (a in setdiff(names(attrs), names(attributes(f)))) attr(f, a) <- attrs[[a]]
  f
}

# Byte-compile a function the way R CMD INSTALL would. Falls back to the
# original if compiling fails (e.g. unusual bodies).
compile_fn <- function(f) {
  tryCatch(compiler::cmpfun(f), error = function(e) f)
}

# Replace functions in the namespace (and the attached package env, if any).
# Returns a restore() function.
replace_functions <- function(ns, replacements) {
  pkg <- environmentName(ns)
  attached <- paste0("package:", pkg)
  pkg_env <- if (attached %in% search()) as.environment(attached) else NULL

  originals <- lapply(names(replacements), function(n) get(n, envir = ns))
  names(originals) <- names(replacements)

  for (n in names(replacements)) {
    force_assign(n, replacements[[n]], ns)
    if (!is.null(pkg_env) && exists(n, envir = pkg_env, inherits = FALSE)) {
      force_assign(n, replacements[[n]], pkg_env)
    }
  }
  function() {
    for (n in names(originals)) {
      force_assign(n, originals[[n]], ns)
      if (!is.null(pkg_env) && exists(n, envir = pkg_env, inherits = FALSE)) {
        force_assign(n, originals[[n]], pkg_env)
      }
    }
    invisible()
  }
}

# Put the preserved R originals (`.<fn>_r`) back under their public names, so
# the package behaves as it did before any port. Returns a function that
# restores the ports.
use_originals <- function(ns) {
  all <- ls(ns, all.names = TRUE)
  fns <- sub("^\\.(.*)_r$", "\\1", grep("^\\..+_r$", all, value = TRUE))
  fns <- fns[fns %in% all]
  replace_functions(ns, sapply(fns, function(f) get(orig_name(f), envir = ns), simplify = FALSE))
}

# A private copy of the package where every ported function is its R original
# again. use_originals() swaps the namespace itself, which cannot be used when
# the port and the original are needed side by side (benchmarks): without a copy,
# a recursive original, or one whose helpers call it, runs the port. Returns an
# environment holding the copies. S3 methods registered by the package still
# dispatch to the namespace.
isolated_originals <- function(ns) {
  env <- new.env(parent = ns)
  for (n in ls(ns, all.names = TRUE)) {
    f <- get(n, envir = ns)
    if (is.function(f) && !is.primitive(f) && identical(environment(f), ns)) {
      environment(f) <- env
      assign(n, compile_fn(f), envir = env)
    }
  }
  for (r in grep("^\\..+_r$", ls(env, all.names = TRUE), value = TRUE)) {
    assign(sub("^\\.(.*)_r$", "\\1", r), get(r, envir = env), envir = env)
  }
  env
}

# Call counting ---------------------------------------------------------------
#
# Records, per function: number of calls, inclusive time and self time, plus
# caller -> callee edge counts, so scan() can tell when a function is hot only
# because a caller loops over it.

# Counters in use, by key. Instrumented functions hold only a small switch that
# looks its counter up here: a namespace is serialised by reference, so saving a
# function the scan captured doesn't drag the counter (and everything captured so
# far) along with it.
counter_registry <- new.env(parent = emptyenv())

# What is embedded in an instrumented body. A switch restored from disk, or one
# whose counter was released, does nothing.
hook_switch <- function(key) {
  # a plain value: a forced argument still holds the caller's code, which would
  # be saved along with the switch
  key <- key
  sw <- new.env(parent = emptyenv())
  sw$on <- TRUE         # package functions record calls and time
  sw$base_on <- TRUE    # base functions record calls
  sw$enter <- function(id) {
    st <- counter_registry[[key]]
    if (!is.null(st)) st$enter(id, parent.frame(), sys.function(sys.parent()))
    invisible()
  }
  sw$exit <- function(id) {
    st <- counter_registry[[key]]
    if (!is.null(st)) st$exit(id)
    invisible()
  }
  sw$base_enter <- function(name) {
    st <- counter_registry[[key]]
    if (!is.null(st)) st$base_enter(name)
    invisible()
  }
  # source references (kept when loaded from source) would be saved with them
  for (name in c("enter", "exit", "base_enter")) sw[[name]] <- utils::removeSource(sw[[name]])
  sw
}

release_counter <- function(counter) {
  counter$on <- FALSE
  suppressWarnings(rm(list = counter$key, envir = counter_registry))
  invisible()
}

new_counter <- function() {
  st <- new.env(parent = emptyenv())
  st$key <- basename(tempfile("counter-"))   # does not touch R's random numbers
  st$sw <- hook_switch(st$key)
  counter_registry[[st$key]] <- st
  st$calls <- new.env(parent = emptyenv())
  st$incl <- new.env(parent = emptyenv())
  st$self <- new.env(parent = emptyenv())
  st$edges <- new.env(parent = emptyenv())
  st$depth <- new.env(parent = emptyenv())  # active calls per function (recursion)
  st$edge_time <- new.env(parent = emptyenv())  # inclusive time per caller -> callee
  st$stack <- character()
  st$child <- numeric()
  st$t0 <- numeric()    # start time of each active call, parallel to `stack`
  st$ticks <- 0         # hooked calls so far
  st$tick0 <- numeric() # `ticks` when each active call began, parallel to `stack`
  st$nested <- new.env(parent = emptyenv())  # hooked calls made inside `incl`
  st$edge_hooks <- new.env(parent = emptyenv())  # hooked calls inside `edge_time`
  st$acts <- new.env(parent = emptyenv())        # timed activations behind `incl`
  st$edge_acts <- new.env(parent = emptyenv())   # and behind `edge_time`
  # The hooks are injected and compiled once and switched on and off, so the
  # same compiled code serves the profiling pass (off) and the counting passes.
  for (flag in c("on", "base_on")) local({
    name <- flag
    makeActiveBinding(name, function(value) {
      if (!missing(value)) assign(name, value, envir = st$sw)
      get(name, envir = st$sw)
    }, st)
  })
  st$base <- new.env(parent = emptyenv())  # package function \r base function -> calls

  # Argument capture for chosen functions, done by the same hook (no second
  # injection). Keeps up to `capture_max_calls` distinct calls per function,
  # skipping any call whose arguments are over `capture_max_bytes`.
  st$capture_fns <- character()
  st$captured <- new.env(parent = emptyenv())
  st$capture_call <- function(id, env, f) {
    cp <- st$captured[[id]]
    if (is.null(cp)) {
      cp <- new.env(parent = emptyenv())
      cp$keep <- list(); cp$hashes <- character(); cp$seen <- 0; cp$big <- 0; cp$bytes <- 0
      cp$inspect <- list()
      cp$spent <- 0
      cp$nested <- new_nested_calls()
      st$captured[[id]] <- cp
    }
    if (cp$seen + cp$big >= capture_seen_cap || cp$spent > capture_budget_s ||
        cp$big >= capture_max_oversized && !cp$seen) {
      return(invisible())
    }
    t_start <- hires_time()
    on.exit(cp$spent <- cp$spent + (hires_time() - t_start), add = TRUE)
    args <- capture_args(env, f)
    size <- captured_size(args)
    if (size > capture_max_bytes) {
      cp$big <- cp$big + 1
      # not saved, but still looked at: what makes a value big (an environment,
      # an object holding one) is often what makes the function impossible to port
      if (length(cp$inspect) < capture_max_oversized) cp$inspect[[length(cp$inspect) + 1L]] <- args
      return(invisible())
    }
    h <- digest::digest(args)
    if (h %in% cp$hashes) return(invisible())
    cp$seen <- cp$seen + 1
    n <- length(cp$keep)
    if (n < capture_max_calls && cp$bytes + size <= capture_total_bytes) {
      cp$keep[[n + 1L]] <- args; cp$hashes[n + 1L] <- h; cp$bytes <- cp$bytes + size
    } else if (n > 0L) {
      j <- sample.int(cp$seen, 1L)
      if (j <= n) { cp$keep[[j]] <- args; cp$hashes[j] <- h }
    }
    invisible()
  }

  # A call to a watched base function, counted against every package function
  # currently running (inclusive, like the profiler's "on the stack").
  st$base_enter <- function(name) {
    for (fn in unique(st$stack)) {
      key <- paste0(fn, "\r", name)
      st$base[[key]] <- (st$base[[key]] %||% 0) + 1
    }
    invisible()
  }

  # Arguments are evaluated before the function's clock starts (see
  # force_arguments), and the time that took is kept apart.
  st$forced <- new.env(parent = emptyenv())
  st$forced_hooks <- new.env(parent = emptyenv())
  st$formal_names <- new.env(parent = emptyenv())
  st$enter <- function(id, env, f) {
    nms <- st$formal_names[[id]]
    if (is.null(nms)) {
      nms <- setdiff(names(formals(f)), "...")
      st$formal_names[[id]] <- if (length(nms)) nms else ""
    }
    if (!identical(nms, "")) {
      t_force <- hires_time()
      ticks <- st$ticks
      force_arguments(env, nms)
      st$forced[[id]] <- (st$forced[[id]] %||% 0) + (hires_time() - t_force)
      st$forced_hooks[[id]] <- (st$forced_hooks[[id]] %||% 0) + (st$ticks - ticks)
    }
    n <- length(st$stack)
    caller <- if (n) st$stack[[n]] else "<workload>"
    key <- paste0(caller, "\r", id)
    st$edges[[key]] <- (st$edges[[key]] %||% 0) + 1
    st$calls[[id]] <- (st$calls[[id]] %||% 0) + 1
    st$depth[[id]] <- (st$depth[[id]] %||% 0L) + 1L
    if (length(st$capture_fns) && id %in% st$capture_fns) {
      if (st$depth[[id]] == 1L) {
        st$capture_call(id, env, f)
      } else if (!is.null(cp <- st$captured[[id]])) {
        cp$nested$add(env, f)
      }
    }
    st$stack[n + 1L] <- id
    st$child[n + 1L] <- 0
    st$ticks <- st$ticks + 1
    st$tick0[n + 1L] <- st$ticks
    st$t0[n + 1L] <- hires_time()
    invisible()
  }
  st$exit <- function(id) {
    n <- length(st$stack)
    if (n == 0L) return(invisible())
    el <- hires_time() - st$t0[[n]]
    ch <- st$child[[n]]
    caller <- if (n > 1L) st$stack[[n - 1L]] else "<workload>"
    st$stack <- st$stack[-n]
    st$child <- st$child[-n]
    st$t0 <- st$t0[-n]
    inside <- st$ticks - st$tick0[[n]]
    st$tick0 <- st$tick0[-n]
    # Inclusive time counts the outermost activation only, so recursion
    # isn't added up once per level.
    st$depth[[id]] <- st$depth[[id]] - 1L
    if (st$depth[[id]] == 0L) {
      st$incl[[id]] <- (st$incl[[id]] %||% 0) + el
      st$nested[[id]] <- (st$nested[[id]] %||% 0) + inside + 1
      st$acts[[id]] <- (st$acts[[id]] %||% 0) + 1
      if (!identical(caller, id)) {
        key <- paste0(caller, "\r", id)
        st$edge_time[[key]] <- (st$edge_time[[key]] %||% 0) + el
        st$edge_hooks[[key]] <- (st$edge_hooks[[key]] %||% 0) + inside + 1
        st$edge_acts[[key]] <- (st$edge_acts[[key]] %||% 0) + 1
      }
    }
    st$self[[id]] <- (st$self[[id]] %||% 0) + (el - ch)
    if (n > 1L) st$child[[n - 1L]] <- st$child[[n - 1L]] + el
    invisible()
  }
  st
}

# R evaluates an argument where the function first uses it, so the time of
# outer(inner(x)) lands inside outer() even though outer() did none of the work.
# The counting hook evaluates the supplied arguments first, before the function's
# clock starts and with the caller still on the stack. A failing argument is left
# for the function to meet as it would have; defaults are not touched (they may
# refer to variables the body defines).
force_arguments <- function(env, names) {
  for (nm in names) {
    if (eval(call("missing", as.name(nm)), env)) next
    tryCatch(get(nm, envir = env, inherits = FALSE), error = function(e) NULL)
  }
  invisible()
}

# `if (sw$on) ...`, with the counter's switch embedded in the call so no
# lookup is needed. When the switch is off the cost is one `$` on an environment.
when_on <- function(counter, flag, call) {
  as.call(list(as.name("if"), as.call(list(as.name("$"), counter, as.name(flag))), call))
}

counting_version <- function(f, id, counter) {
  # No local variable: code that lists its own frame (as.list(environment()),
  # ls(), mget()) would see it, and the scan would record that as data. The start
  # time is kept on the counter's stack instead.
  sw <- counter$sw
  enter <- when_on(sw, "on", as.call(list(sw$enter, id)))
  exit <- when_on(sw, "on", as.call(list(sw$exit, id)))
  inject(f, enter, exit)
}

# Count calls that package code makes to base-R closures (solve, sort, pmax...).
# A namespace can't take new bindings, so the counting copies of the package's
# functions get a small environment in front of it, holding a copy of each
# watched base function with a counting call at the top. Returns that
# environment (parent: the namespace). Builtins (`+`, `%%`, `c`) can't be
# wrapped and aren't counted.
base_counting_env <- function(ns, names, counter) {
  env <- new.env(parent = ns)
  for (n in names) {
    if (exists(n, envir = ns, inherits = FALSE)) next
    f <- tryCatch(get(n, envir = ns, mode = "function"), error = function(e) NULL)
    if (is.null(f) || is.primitive(f)) next
    sw <- counter$sw
    wrapped <- tryCatch(compile_fn(inject(f, when_on(sw, "base_on", as.call(list(sw$base_enter, n))))),
                        error = function(e) NULL)
    if (!is.null(wrapped)) assign(n, wrapped, envir = env)
  }
  env
}

# Limits on what the scan stores for later recording: distinct calls per
# function, size of one call's arguments, total per function.
capture_max_calls <- 500L
capture_max_bytes <- 1e6
capture_total_bytes <- 20e6
# A function whose calls keep being too big is given up on: measuring a value
# that carries environments means serialising it. Until then they are inspected
# (a function's first big calls need not be the ones that show what it takes).
capture_max_oversized <- 25L

# Does a value hold a function or an environment (a formula, a quosure, a
# closure)? object.size() does not count what those carry.
carries_environment <- function(x, max_nodes = 2000L) {
  nodes <- 0L
  visit <- function(v, depth) {
    nodes <<- nodes + 1L
    if (nodes > max_nodes || depth > 20L) return(TRUE)   # unknown: measure it
    t <- typeof(v)
    if (t == "closure" || t == "environment") return(TRUE)
    for (a in attributes(v)) if (visit(a, depth + 1L)) return(TRUE)
    if (t == "list") for (el in unclass(v)) if (visit(el, depth + 1L)) return(TRUE)
    FALSE
  }
  visit(x, 0L)
}

# The bytes saving a value would take.
captured_size <- function(x) {
  size <- as.numeric(utils::object.size(x))
  if (size <= capture_total_bytes && carries_environment(x)) {
    size <- max(size, length(serialize(x, NULL)))
  }
  size
}
capture_seen_cap <- 5000L
# Time one function's capturing may take in total (hashing every call of a
# function called thousands of times costs more than the run itself).
capture_budget_s <- 2

counter_captured <- function(counter) {
  ids <- ls(counter$captured, all.names = TRUE)
  stats::setNames(lapply(ids, function(i) {
    cp <- counter$captured[[i]]
    args <- unique_args(c(cp$keep, cp$nested$results()))
    list(args = args, seen = cp$seen, too_big = cp$big, inspect = cp$inspect,
         recursive = length(args) - length(unique_args(cp$keep)))
  }), ids)
}

counter_base_calls <- function(counter) {
  keys <- ls(counter$base, all.names = TRUE)
  if (!length(keys)) return(data.frame(fn = character(), leaf = character(), n = numeric()))
  parts <- strsplit(keys, "\r", fixed = TRUE)
  data.frame(fn = vapply(parts, `[[`, "", 1), leaf = vapply(parts, `[[`, "", 2),
             n = vapply(keys, function(k) counter$base[[k]], numeric(1)),
             row.names = NULL, stringsAsFactors = FALSE)
}

counter_table <- function(counter) {
  ids <- ls(counter$calls, all.names = TRUE)   # all.names: helpers named ".foo" count too
  if (!length(ids)) {
    return(data.frame(fn = character(), calls = numeric(), incl_s = numeric(),
                      self_s = numeric(), hooks = numeric(), acts = numeric()))
  }
  data.frame(
    fn = ids,
    calls = vapply(ids, function(i) counter$calls[[i]], numeric(1)),
    incl_s = vapply(ids, function(i) counter$incl[[i]] %||% 0, numeric(1)),
    self_s = vapply(ids, function(i) counter$self[[i]] %||% 0, numeric(1)),
    hooks = vapply(ids, function(i) counter$nested[[i]] %||% 0, numeric(1)),
    acts = vapply(ids, function(i) counter$acts[[i]] %||% 0, numeric(1)),
    row.names = NULL, stringsAsFactors = FALSE
  )
}

# Time spent evaluating each function's arguments, with the hooks inside removed.
counter_forced <- function(counter, full) {
  ids <- ls(counter$forced, all.names = TRUE)
  out <- vapply(ids, function(i) max(0, counter$forced[[i]] - (counter$forced_hooks[[i]] %||% 0) * full), 0)
  stats::setNames(out, ids)
}

counter_edges <- function(counter) {
  keys <- ls(counter$edges, all.names = TRUE)
  if (!length(keys)) {
    return(data.frame(caller = character(), callee = character(), n = numeric(), time_s = numeric(),
                      hooks = numeric(), acts = numeric()))
  }
  parts <- strsplit(keys, "\r", fixed = TRUE)
  data.frame(
    caller = vapply(parts, `[[`, "", 1),
    callee = vapply(parts, `[[`, "", 2),
    n = vapply(keys, function(k) counter$edges[[k]], numeric(1)),
    time_s = vapply(keys, function(k) counter$edge_time[[k]] %||% 0, numeric(1)),
    hooks = vapply(keys, function(k) counter$edge_hooks[[k]] %||% 0, numeric(1)),
    acts = vapply(keys, function(k) counter$edge_acts[[k]] %||% 0, numeric(1)),
    row.names = NULL, stringsAsFactors = FALSE
  )
}

# Per-call cost of the counting hooks themselves, so it can be subtracted.
# `full` is what a hooked call adds to its caller; only `inner` of it falls
# inside the hooked function's own timed interval.
calibrate_overhead <- function(n = 20000L) {
  cached_in_session(paste0("overhead", n), calibrate_overhead_once(n))
}

calibrate_overhead_once <- function(n) {
  plain <- compile_fn(function(x) x)
  counter <- new_counter()
  on.exit(release_counter(counter))
  hooked <- compile_fn(counting_version(plain, "calib", counter))
  t_plain <- system.time(for (i in seq_len(n)) plain(i))[["elapsed"]]
  t_hook <- system.time(for (i in seq_len(n)) hooked(i))[["elapsed"]]
  full <- max(0, (t_hook - t_plain) / n)
  list(full = full, inner = min(full, counter$incl[["calib"]] / n))
}

# Counted times with the cost of the hooks taken out. An inclusive time holds
# the full cost of every hooked call made inside it, and the inner part of its
# own hook; a self time holds the inner part of its own and, for each function
# it called directly, what that hook adds around the callee's timed interval.
remove_hook_time <- function(time_s, hooks, acts, full, inner) {
  pmax(0, time_s - (hooks - acts) * full - acts * inner)
}

remove_hook_self_time <- function(self_s, calls, direct_calls, full, inner) {
  pmax(0, self_s - calls * inner - direct_calls * (full - inner))
}
