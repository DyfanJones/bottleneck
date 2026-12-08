# Static checks: what makes a function hard or impossible to port ------------

blocker_rules <- function() {
  list(
    network = list(
      pkgs = c("curl", "httr", "httr2", "RCurl", "crul", "websocket",
               "request", "aws.signature", "paws.common"),
      fns = c("url", "download.file", "socketConnection", "curlGetHeaders",
              "make.socket", "read.socket", "write.socket", "socketSelect",
              "serverSocket", "socketAccept", "nsl")
    ),
    io = list(
      fns = c("file", "readLines", "writeLines", "readRDS", "saveRDS", "load",
              "save", "cat", "print", "sink", "readline", "scan", "read.csv",
              "write.csv", "read.table", "write.table", "readBin", "writeBin",
              "readChar", "writeChar", "file.create", "file.remove",
              "file.rename", "file.copy", "file.exists", "unlink", "dir.create",
              "list.files", "system", "system2", "shell", "Sys.sleep",
              "gzfile", "bzfile", "xzfile", "pipe", "fifo", "close", "open",
              "flush", "dput", "dget", "source", "sys.source", "browseURL")
    ),
    side_effect = list(
      fns = c("<<-", "assign", "options", "Sys.setenv", "Sys.unsetenv",
              "Sys.setlocale", "setwd", "attach", "detach", "library",
              "require", "loadNamespace", "rm",
              "lockBinding", "unlockBinding", "makeActiveBinding",
              "environment<-", "reg.finalizer", "set.seed", "RNGkind",
              "registerS3method", "setHook", "trace", "untrace")
    ),
    nondeterministic = list(
      fns = c("Sys.time", "proc.time", "date", "Sys.getpid", "tempfile",
              "runif", "rnorm", "rbinom", "rpois", "rexp", "rgamma", "rbeta",
              "rt", "rchisq", "rcauchy", "rweibull", "rlogis", "rgeom",
              "rhyper", "rnbinom", "rmultinom", "sample", "sample.int",
              "stats::runif", "stats::rnorm")
    ),
    nse = list(
      fns = c("substitute", "match.call", "sys.call", "eval", "evalq",
              "eval.parent", "parse", "deparse", "bquote", "quote",
              "as.name", "as.symbol", "sys.calls", "match.arg"),
      pkgs_fns = c("rlang::enquo", "rlang::enquos", "rlang::ensym",
                   "rlang::ensyms", "rlang::eval_tidy", "rlang::enexpr",
                   "rlang::quo", "rlang::expr", "tidyselect::eval_select")
    ),
    environment = list(
      fns = c("new.env", "environment", "parent.frame", "parent.env",
              "sys.function", "sys.frame", "sys.frames", "get", "get0", "mget",
              "exists", "as.environment", "globalenv", "topenv",
              "environmentName", "list2env", "as.list.environment")
    ),
    dispatch = list(
      fns = c("all.equal", "UseMethod", "NextMethod", "standardGeneric", "setMethod",
              "setGeneric", "setClass", "setRefClass", "new", "callNextMethod",
              "R6Class", "R6::R6Class", "S7::new_class", "S7::new_generic")
    )
  )
}

# `match.arg` and `deparse` are common in otherwise-portable code (argument
# checking, error messages). Treat them as soft rather than hard NSE.
soft_nse <- c("match.arg", "deparse", "quote", "as.name", "as.symbol")

loop_heads <- c("for", "while", "repeat", "lapply", "sapply", "vapply",
                "mapply", "Map", "Reduce", "Filter", "apply", "outer",
                "purrr::map", "purrr::map_dbl", "purrr::map_chr", "purrr::map_int",
                "purrr::map_lgl", "purrr::reduce")

base_like <- c("base", "stats", "utils", "methods", "tools")

# Collect every call head in an expression. `pkg::fn` and `pkg:::fn` are kept
# as "pkg::fn". `x$fn(...)` heads are reported as "$".
call_heads <- function(expr) {
  out <- character()
  walk <- function(e) {
    if (is.call(e)) {
      h <- e[[1]]
      if (is.name(h)) {
        out[length(out) + 1L] <<- as.character(h)
      } else if (is.call(h) && (identical(h[[1]], as.name("::")) ||
                                identical(h[[1]], as.name(":::")))) {
        out[length(out) + 1L] <<- paste0(as.character(h[[2]]), "::",
                                         as.character(h[[3]]))
      } else if (is.call(h)) {
        walk(h)
      }
      if (length(e) > 1) for (i in 2:length(e)) {
        if (!empty_at(e, i)) walk(e[[i]])
      }
    } else if (is.pairlist(e)) {
      for (i in seq_along(e)) if (!empty_at(e, i)) walk(e[[i]])
    }
  }
  walk(expr)
  out
}

# Pairs outer(inner(...)) of package functions written in an expression.
nested_calls <- function(expr, fns) {
  out <- list()
  name_of <- function(e) if (is.call(e) && is.name(e[[1]])) as.character(e[[1]]) else ""
  walk <- function(e) {
    if (!is.call(e)) return(invisible())
    h <- name_of(e)
    for (i in seq_along(e)) {
      if (empty_at(e, i)) next
      if (i > 1L && h %in% fns && name_of(e[[i]]) %in% fns) {
        out[[length(out) + 1L]] <<- data.frame(outer = h, inner = name_of(e[[i]]))
      }
      walk(e[[i]])
    }
  }
  walk(expr)
  do.call(rbind, out)
}

# Names an expression uses as values rather than calling them.
value_names <- function(expr) {
  out <- character()
  walk <- function(e) {
    if (is.name(e)) {
      out[length(out) + 1L] <<- as.character(e)
    } else if (is.call(e) || is.pairlist(e)) {
      parts <- as.list(e)
      if (is.call(e) && is.name(parts[[1]])) parts <- parts[-1]
      for (i in seq_along(parts)) if (!identical(parts[[i]], quote(expr = ))) walk(parts[[i]])
    }
  }
  walk(expr)
  unique(out)
}

# R's ways of calling into compiled code.
foreign_calls <- c(".Call", ".External", ".External2", ".Fortran", ".C")

# A function that does nothing but call compiled code (what Rcpp, cpp11, savvy,
# extendr and hand-written registrations generate). Arguments may be coerced on
# the way in. There is no R code in it to port.
is_binding <- function(f, pkg_fns = character()) {
  b <- body(f)
  while (is.call(b) && length(b) == 2L &&
         (identical(b[[1]], as.name("{")) || identical(b[[1]], as.name("invisible")))) {
    b <- b[[2]]
  }
  is.call(b) && is.name(b[[1]]) && as.character(b[[1]]) %in% foreign_calls &&
    !any(call_heads(b) %in% pkg_fns)
}

# Functions handed to apply() and friends: `lapply(files, readLines)` reads
# files just as a call would, so they are checked against the same rules.
applied_functions <- function(expr) {
  takes <- c(lapply = "FUN", sapply = "FUN", vapply = "FUN", apply = "FUN", mapply = "FUN",
             tapply = "FUN", outer = "FUN", Map = "f", Reduce = "f", Filter = "f", do.call = "what")
  out <- character()
  walk <- function(e) {
    if (is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% names(takes)) {
      h <- as.character(e[[1]])
      m <- tryCatch(match.call(get(h, envir = baseenv()), e), error = function(err) NULL)
      v <- m[[takes[[h]]]]
      if (is.name(v) || is.character(v)) out[length(out) + 1L] <<- as.character(v)[1]
    }
    if (is.call(e) || is.pairlist(e)) for (i in seq_along(e)) if (!empty_at(e, i)) walk(e[[i]])
  }
  walk(expr)
  unique(out)
}

# Static profile for one function: its own blockers and what it calls.
analyse_function <- function(f, name, pkg_fns) {
  heads <- unique(c(call_heads(body(f)), call_heads(formals(f))))
  # a formal passed on as FUN is the user's function, whatever it is called
  used <- unique(c(heads, setdiff(applied_functions(body(f)), names(formals(f)))))
  rules <- blocker_rules()
  blockers <- list()
  add <- function(cat, what) {
    blockers[[length(blockers) + 1L]] <<- list(category = cat, reason = what)
  }

  ns_pkg <- sub("::.*$", "", heads[grepl("::", heads, fixed = TRUE)])
  ns_calls <- heads[grepl("::", heads, fixed = TRUE)]

  for (h in intersect(used, rules$network$fns)) add("network", h)
  for (h in ns_calls[ns_pkg %in% rules$network$pkgs]) add("network", h)
  for (h in intersect(used, rules$io$fns)) add("io", h)
  for (h in intersect(used, rules$side_effect$fns)) add("side_effect", h)
  for (h in intersect(used, rules$nondeterministic$fns)) add("nondeterministic", h)
  for (h in setdiff(intersect(used, rules$nse$fns), soft_nse)) add("nse", h)
  for (h in intersect(used, rules$nse$pkgs_fns)) add("nse", h)
  for (h in intersect(used, rules$environment$fns)) add("environment", h)
  for (h in intersect(used, rules$dispatch$fns)) add("dispatch", h)

  # Calling a function-valued argument (`f(x)` where f is a formal) means
  # compiled code would have to call back into R on every evaluation, and the
  # time is usually spent inside that callback, so a port gains little.
  for (h in callback_formals(f)) add("callback", h)

  external <- unique(ns_calls[!ns_pkg %in% c(base_like, rules$network$pkgs)])
  # Package functions used as calls, or as values (`sapply(xs, helper)`,
  # `Map(helper, a, b)`), which call heads alone would miss.
  internal <- setdiff(intersect(c(heads, global_refs(f)), pkg_fns), name)

  src <- deparse(f)
  list(
    name = name,
    blockers = blockers,
    internal_calls = internal,
    external_calls = external,
    has_loops = any(heads %in% loop_heads),
    uses_foreign = any(heads %in% foreign_calls),
    n_lines = length(src),
    recursive = name %in% heads,
    value_refs = setdiff(intersect(value_names(body(f)), pkg_fns), name)
  )
}

# Free names a function uses, as calls or as values. codetools understands
# local scope, so a formal or local variable that shares a package function's
# name is not counted.
global_refs <- function(f) {
  g <- tryCatch(codetools::findGlobals(f, merge = FALSE), error = function(e) NULL)
  if (is.null(g)) return(character())
  unique(c(g$functions, g$variables))
}

# Formals that the body calls like a function: `f(x)`, or handed to
# match.fun() / do.call().
callback_formals <- function(f) {
  fm <- setdiff(names(formals(f)), "...")
  if (!length(fm)) return(character())
  found <- character()
  walk <- function(e) {
    if (!is.call(e)) return(invisible())
    h <- e[[1]]
    if (is.name(h)) {
      nm <- as.character(h)
      if (nm %in% fm) found <<- c(found, nm)
      if (nm %in% c("match.fun", "do.call") && length(e) > 1 && is.name(e[[2]]) &&
          as.character(e[[2]]) %in% fm) {
        found <<- c(found, as.character(e[[2]]))
      }
    } else {
      walk(h)
    }
    if (length(e) > 1) for (i in 2:length(e)) if (!empty_at(e, i)) walk(e[[i]])
  }
  walk(body(f))
  unique(found)
}

# Blockers including those inherited from internal helpers (transitively).
analyse_all <- function(ns, fns) {
  cache <- lapply(fns, function(n) analyse_function(get(n, envir = ns), n, fns))
  names(cache) <- fns

  resolved <- new.env(parent = emptyenv())
  resolve <- function(n, seen = character()) {
    if (!is.null(resolved[[n]])) return(resolved[[n]])
    a <- cache[[n]]
    b <- a$blockers
    for (callee in a$internal_calls) {
      if (callee %in% seen || is.null(cache[[callee]])) next
      inner <- resolve(callee, c(seen, n))
      for (ib in inner) {
        reason <- if (grepl(" via ", ib$reason, fixed = TRUE)) ib$reason
                  else paste0(ib$reason, " via ", callee)
        b[[length(b) + 1L]] <- list(category = ib$category, reason = reason)
      }
    }
    # de-duplicate
    key <- vapply(b, function(x) paste(x$category, x$reason), "")
    b <- b[!duplicated(key)]
    resolved[[n]] <- b
    b
  }
  for (n in fns) cache[[n]]$all_blockers <- resolve(n)
  # Loops can be spread over helpers, or take the form of recursion (a function
  # that reaches itself again through what it calls).
  for (n in fns) {
    seen <- character(); todo <- cache[[n]]$internal_calls
    loops <- cache[[n]]$has_loops || cache[[n]]$recursive
    while (length(todo)) {
      f <- todo[[1]]; todo <- todo[-1]
      if (f == n) { loops <- TRUE; next }
      if (f %in% seen || is.null(cache[[f]])) next
      seen <- c(seen, f)
      loops <- loops || cache[[f]]$has_loops || cache[[f]]$recursive
      todo <- c(todo, cache[[f]]$internal_calls)
    }
    cache[[n]]$any_loops <- loops
  }
  cache
}

hard_categories <- c("data_type", "network", "io", "side_effect", "nondeterministic", "nse",
                     "environment", "dispatch")

# Score 0-1: how practical a port is, plus human-readable notes.
portability <- function(a) {
  notes <- character()
  hard <- Filter(function(b) b$category %in% hard_categories, a$all_blockers)
  if (length(hard)) {
    cats <- unique(vapply(hard, `[[`, "", "category"))
    why <- vapply(Filter(function(b) b$category == "data_type", hard), `[[`, "", "reason")
    return(list(score = 0, notes = c(paste0("not portable: ", paste(cats, collapse = ", ")),
                                     utils::head(why, 2))))
  }
  s <- 1
  # Calling a user-supplied function means compiled code has to call back into
  # R, so only the function's own time can be saved. Not a hard block: how much
  # that leaves is measured from the profile (`own_fraction` and `base_fraction`).
  cb <- Filter(function(b) b$category == "callback", a$all_blockers)
  if (length(cb)) {
    s <- s - 0.5
    notes <- c(notes, paste0("calls a user-supplied function (", paste(unique(vapply(cb, `[[`, "", "reason")), collapse = ", "),
                             "): compiled code must call back into R, so only the function's own code can be sped up"))
  }
  # S3 classes whose methods compiled code would skip: it has to call back into R
  dd <- Filter(function(b) b$category == "dispatch_data", a$all_blockers)
  if (length(dd)) {
    s <- s - 0.3
    notes <- c(notes, vapply(dd, `[[`, "", "reason"))
  }
  if (length(a$external_calls)) {
    s <- s - min(0.45, 0.15 * length(a$external_calls))
    notes <- c(notes, paste0("uses other packages (reimplement or find a ",
                             "native library): ",
                             paste(a$external_calls, collapse = ", ")))
  }
  if (!(a$any_loops %||% a$has_loops)) {
    s <- s - 0.3
    notes <- c(notes, "no R-level loops: may already be vectorised, gains may be small")
  }
  if (a$n_lines > 150) {
    s <- s - 0.2
    notes <- c(notes, sprintf("large function (%d lines)", a$n_lines))
  }
  if (length(a$internal_calls)) {
    notes <- c(notes, paste0("calls package helpers (port together): ",
                             paste(a$internal_calls, collapse = ", ")))
  }
  if (a$recursive) notes <- c(notes, "recursive")
  list(score = round(max(0.05, s), 2), notes = notes)
}
