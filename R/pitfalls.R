# R semantics that are easy to get wrong when porting ---------------------------
#
# Built from what actually went wrong in field tests: each rule fires when the
# function being ported (or a helper it calls) uses the matching R construct,
# and tells the agent what to reproduce.

pitfall_rules <- function() {
  list(
    list(heads = "match.arg",
         text = "`match.arg()`: an unset argument arrives as the whole choices vector (use the first choice); otherwise partial matching applies; no match is an error."),
    list(heads = "stopifnot",
         text = "`stopifnot()`: reproduce each condition. The port must error on the same inputs (messages may differ)."),
    list(heads = c("is.numeric", "is.character", "is.logical", "is.matrix", "is.vector", "is.data.frame", "is.function"),
         text = "Type predicates: `is.numeric()` is FALSE for factors; `is.vector()` is FALSE when an attribute other than names is present. To match exactly, ask R itself (`Rf_eval` of the R function) instead of re-deriving the rule."),
    list(heads = ":",
         text = "`a:b` counts down when b < a: `1:0` is `c(1, 0)`, not empty. If the source loops over `1:n`, `n == 0` runs the body twice."),
    list(heads = c("seq", "seq.int"),
         text = "`seq(a, b, by)` computes `a + (0:n) * by` (not repeated addition) and errors if `by` has the wrong sign."),
    list(heads = c("||", "&&"),
         text = "`||`/`&&` short-circuit and use three-valued logic (`TRUE || NA` is TRUE, `FALSE || NA` is NA). `if (NA)` is an error. Treat NA/NaN comparisons as unknown, not false."),
    list(heads = c("sum", "mean", "prod", "cumsum", "rowSums", "colSums", "var", "sd", "crossprod"),
         text = "`sum()`/`mean()` accumulate in `long double` in R. Use `long double` (C/C++) to match; elsewhere compare within a tolerance. Order of accumulation matters."),
    list(heads = c("%%", "%/%"),
         text = "`%%` and `%/%` floor: the result of `%%` takes the sign of the divisor. C's `%` truncates, and `fmod` differs for negatives."),
    list(heads = c("round", "signif", "ceiling", "floor", "trunc"),
         text = "`round()` follows R's rounding rules (including `digits` and representable halves), not C's `round()`."),
    list(heads = c("max", "min", "range", "which.max", "which.min", "pmax", "pmin"),
         text = "`max()`/`min()` of empty input give -Inf/Inf with a warning; NA/NaN propagate unless `na.rm = TRUE`."),
    list(heads = c("[", "[[", "[<-", "[[<-"),
         text = "Indexing is 1-based. Out-of-range `[` gives NA, `[[` errors; negative indices drop elements; zero is ignored; logical indices recycle; NA indices give NA."),
    list(heads = c("names<-", "attr<-", "attributes<-", "dim<-", "dimnames<-", "class<-", "structure", "attr", "attributes", "setNames", "unname"),
         text = "Attributes: keep `names`, `dim`, `dimnames` and `class` exactly as the original does; verify compares them."),
    list(heads = c("as.integer", "as.numeric", "as.double", "as.character", "storage.mode<-", "as.logical"),
         text = "Types: the result's type must match the original (integer vs double). `as.integer()` truncates toward zero; integer overflow gives NA with a warning."),
    list(heads = c("is.na", "is.nan", "is.finite", "is.infinite", "anyNA", "complete.cases"),
         text = "NA vs NaN: `is.na()` is TRUE for both, `is.nan()` only for NaN. In C use `ISNAN()` / `R_IsNA()`; an integer NA is `INT_MIN` (`NA_INTEGER`)."),
    list(heads = c("paste", "paste0", "sprintf", "format", "formatC", "prettyNum", "toupper", "tolower", "nchar", "substr", "substring", "trimws", "chartr", "casefold"),
         text = "Strings are UTF-8 or native-encoded `CHARSXP`s: build results with `mkCharCE`/`cpp11::strings` and keep encoding marks. `nchar`/`substr` count characters, not bytes. Number formatting (`format`, `sprintf`) is hard to match exactly."),
    list(heads = c("grepl", "grep", "sub", "gsub", "regexpr", "gregexpr", "regmatches", "regexec", "strsplit", "startsWith", "endsWith"),
         text = "Regular expressions: R uses TRE by default, PCRE with `perl = TRUE`, or literal matching with `fixed = TRUE`. Other regex engines differ in syntax and corner cases (consider keeping regex work in R, or restrict the port to the `fixed = TRUE` paths)."),
    list(heads = c("sort", "order", "rank", "rev", "unique", "duplicated", "match", "%in%", "table", "cut", "findInterval", "tabulate", "rle"),
         text = "`sort`/`order` are stable and put NA last; string order depends on the locale. `match`/`%in%` treat NA as a matchable value. `findInterval` errors on unsorted or NA breakpoints."),
    list(heads = c("solve", "qr", "chol", "svd", "eigen", "%*%", "t", "det", "diag", "outer", "crossprod", "kronecker"),
         text = "Matrices are column-major. LAPACK/BLAS results agree only within a tolerance, so don't expect identical bits; reproduce the algorithm's pivoting if you replace a library call."),
    list(heads = c("lapply", "sapply", "vapply", "Map", "mapply", "Filter", "Reduce", "apply", "tapply", "do.call"),
         text = "Apply family: `sapply` simplifies (to a vector or matrix) depending on the results, `vapply` fixes the type, `Map`/`mapply` recycle and name results. Port the whole loop rather than calling R per element."),
    list(heads = c("%o%", "rep", "rep_len", "rep.int", "append", "head", "tail"),
         text = "Recycling: shorter vectors recycle silently (with a warning only when lengths don't divide); `head`/`tail` accept negative counts.")
  )
}

# Constructs that aren't call heads.
has_integer_literal <- function(f) {
  found <- FALSE
  walk <- function(e) {
    if (found) return()
    if (is.integer(e)) { found <<- TRUE; return() }
    if (is.call(e)) for (i in seq_along(e)) if (!empty_at(e, i)) walk(e[[i]])
    else if (is.pairlist(e)) for (i in seq_along(e)) if (!empty_at(e, i)) walk(e[[i]])
  }
  walk(body(f)); walk(formals(f))
  found
}

# Pitfalls that apply to a set of functions (the one being ported plus its
# package helpers). Returns a character vector of bullet text.
semantic_pitfalls <- function(fns, recursive = FALSE) {
  heads <- unique(unlist(lapply(fns, function(f) c(call_heads(body(f)), call_heads(formals(f))))))
  out <- character()
  for (r in pitfall_rules()) {
    if (any(r$heads %in% heads)) out <- c(out, r$text)
  }
  if (any(vapply(fns, has_integer_literal, logical(1)))) {
    out <- c(out, "Integer literals (`1L`) in the source: integer arithmetic stays integer in R and overflows to NA; a result's type depends on the types of the inputs and branches (`return(0)` is double).")
  }
  if (recursive) {
    out <- c(out, "Recursive: implement the recursion inside the compiled function. Don't call back into R per level.")
  }
  unique(out)
}

# General rules for CONTEXT.md, independent of the function.
general_semantics <- function() {
  c(
    "- **NA vs NaN:** `NA_real_` is a NaN with a payload; `ISNAN()` catches both, `R_IsNA()` only NA. Propagate NA through arithmetic the way R does. Integer NA is `INT_MIN`.",
    "- **Result types:** match integer vs double exactly, including early `return(0)` branches. Check `typeof()` of every return path in the original.",
    "- **Errors:** the port must error exactly where the original errors (including `if (NA)` and failed `stopifnot()`); message text may differ.",
    "- **Coercion:** R accepts integer where double is expected. Coerce on entry (`Rf_coerceVector`) and keep the output type the original would produce.",
    "- **Sums:** R accumulates `sum()`/`mean()` in `long double`; use it where you replicate those.",
    "- **Empty and length-one inputs:** check `0`-length vectors, `0`-row matrices and `1:0` loops. These are the usual hidden divergences.",
    "- **Attributes:** keep `names`, `dim`, `dimnames` and `class` as the original does."
  )
}
