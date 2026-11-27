# Is the data a function is called with plain data? -----------------------------
#
# Compiled code can work on vectors, matrices and lists. It cannot reasonably
# take an environment (an R6 object), an external pointer, a connection or an S4
# object, and an S3 class is only safe when the class defines no methods for the
# operations the function (and what it calls) performs on it: `names()` on a
# data frame, `[[<-` on a custom list class and so on dispatch to R code that
# compiled code would skip. The scan's third pass keeps the arguments of the
# functions it picks; this looks at them.

# Operations that dispatch on the class of their first argument without a
# UseMethod() in R code.
internal_generics <- c(
  "length", "names", "dim", "dimnames", "levels", "[", "[[", "$", "[<-", "[[<-", "$<-",
  "names<-", "dim<-", "dimnames<-", "length<-", "levels<-", "c", "rep", "rev", "unique",
  "as.character", "as.numeric", "as.integer", "as.double", "as.logical", "as.list", "as.vector",
  "is.na", "anyNA", "unlist", "seq_along", "xtfrm", "t", "print", "format",
  "+", "-", "*", "/", "^", "%%", "%/%", "==", "!=", "<", ">", "<=", ">=", "!", "&", "|",
  "abs", "sqrt", "exp", "log", "floor", "ceiling", "round", "sum", "prod", "max", "min", "range")

# Names of the generics a function uses on its data: internal ones it calls, and
# any function it calls whose body dispatches with UseMethod().
generics_used <- function(fn, analysis, ns, max_fns = 30L) {
  seen <- character(); todo <- fn; heads <- character()
  while (length(todo) && length(seen) < max_fns) {
    f <- todo[1]; todo <- todo[-1]
    if (f %in% seen || !exists(f, envir = ns, inherits = FALSE) || !is.function(ns[[f]])) next
    seen <- c(seen, f)
    heads <- c(heads, call_heads(body(ns[[f]])))
    todo <- c(todo, analysis[[f]]$internal_calls)
  }
  heads <- unique(heads)
  used <- intersect(heads, internal_generics)
  # assigning into x[i], x[[i]] or x$a uses the replacement generic
  for (g in c("[", "[[", "$")) if (g %in% used && any(heads %in% c("<-", "=", "<<-"))) used <- c(used, paste0(g, "<-"))
  extra <- Filter(function(h) {
    if (h %in% used || !nzchar(h)) return(FALSE)
    g <- tryCatch(get0(h, envir = ns, mode = "function"), error = function(e) NULL)
    is.function(g) && !is.primitive(g) && any(grepl("UseMethod", deparse(body(g)), fixed = TRUE))
  }, setdiff(heads, internal_generics))
  unique(c(used, extra))
}

# What kinds of value are in a list of captured argument sets. Walks lists to a
# limited depth and size. Returns, per argument name, the hard problems found
# (environment, R6, external pointer, connection, S4) and the S3 classes seen.
survey_arguments <- function(arg_sets, max_calls = 50L, max_nodes = 5000L, max_depth = 8L) {
  out <- list()
  note <- function(arg, kind = NULL, cls = NULL, where = NULL) {
    cur <- out[[arg]] %||% list(hard = character(), classes = character(), where = character())
    if (!is.null(kind)) { cur$hard <- unique(c(cur$hard, kind)); cur$where <- unique(c(cur$where, where)) }
    if (!is.null(cls)) cur$classes <- unique(c(cur$classes, cls))
    out[[arg]] <<- cur
  }
  for (args in utils::head(arg_sets, max_calls)) {
    nodes <- 0L
    for (nm in names(args) %||% character()) {
      visit <- function(v, path, depth) {
        nodes <<- nodes + 1L
        if (nodes > max_nodes) return(invisible())
        if (isS4(v) && !is.environment(v)) return(note(nm, "S4 object", where = path))
        if (is.environment(v)) {
          return(note(nm, if (is.object(v)) paste0("R6 or other classed environment (", class(v)[1], ")") else "environment", where = path))
        }
        if (typeof(v) == "externalptr") return(note(nm, "external pointer", where = path))
        if (inherits(v, "connection")) return(note(nm, "connection", where = path))
        if (typeof(v) %in% c("weakref", "promise", "bytecode")) return(note(nm, typeof(v), where = path))
        if (is.object(v)) note(nm, cls = class(v))
        if (is.list(v) && depth < max_depth) {
          nms <- names(v)
          for (i in seq_along(v)) {
            visit(v[[i]], paste0(path, if (!is.null(nms) && nzchar(nms[i])) paste0("$", nms[i]) else paste0("[[", i, "]]")), depth + 1L)
            if (nodes > max_nodes) break
          }
        }
        invisible()
      }
      visit(args[[nm]], nm, 0L)
    }
  }
  out
}

# Blockers for a function from the arguments it was seen with. `hard` ones
# (environments, S4, ...) make it not portable; S3 classes with methods for the
# generics in use lower portability and say what compiled code must handle.
data_blockers <- function(fn, arg_sets, analysis, ns) {
  survey <- survey_arguments(arg_sets)
  blockers <- list(); notes <- character(); types <- list()
  if (!length(survey)) return(list(blockers = blockers, notes = notes, types = types))
  used <- generics_used(fn, analysis, ns)
  for (arg in names(survey)) {
    s <- survey[[arg]]
    types[[arg]] <- list(hard = s$hard, classes = s$classes)
    if (length(s$hard)) {
      blockers[[length(blockers) + 1L]] <- list(category = "data_type", reason = sprintf(
        "argument `%s` contains %s (%s): compiled code cannot take it", arg, s$hard[1], s$where[1]))
    }
    for (cls in setdiff(s$classes, c("numeric", "integer", "character", "logical", "double"))) {
      meths <- Filter(function(g) !is.null(utils::getS3method(g, cls, optional = TRUE, envir = ns)), used)
      if (length(meths)) {
        blockers[[length(blockers) + 1L]] <- list(category = "dispatch_data", reason = sprintf(
          "class `%s` (in `%s`) has methods for %s, which this function uses: compiled code must call back into R for it",
          cls, arg, paste0("`", meths, "`", collapse = ", ")))
      } else {
        notes <- c(notes, sprintf("class `%s` (in `%s`) has no methods for the operations used (%s): treated as plain data",
                                  cls, arg, if (length(used)) paste(utils::head(used, 6), collapse = ", ") else "none"))
      }
    }
  }
  list(blockers = blockers, notes = unique(notes), types = types)
}
