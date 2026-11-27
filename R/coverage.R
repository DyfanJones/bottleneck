# What the workload did not exercise ---------------------------------------------
#
# The scan only knows about code the workload runs. A function it never calls
# gets no time and no call count, which looks the same as "cheap". This reports
# what was never called, and lists the ones that look heavy from the source
# (loops, recursion, called from a loop elsewhere) so a person can decide
# whether the workload should cover them. These are pointers, not
# recommendations: nothing here is measured.

package_exports <- function(path, fns) {
  nsf <- file.path(path, "NAMESPACE")
  if (!file.exists(nsf)) return(fns[!startsWith(fns, ".")])
  p <- tryCatch(parseNamespaceFile(basename(path), dirname(path), mustExist = FALSE),
                error = function(e) NULL)
  if (is.null(p)) return(fns[!startsWith(fns, ".")])
  ex <- p$exports
  for (pat in p$exportPatterns) ex <- c(ex, grep(pat, fns, value = TRUE))
  intersect(fns, unique(ex))
}

coverage_summary <- function(path, fns, analysis, counts, max_list = 15L) {
  called <- counts$fn[counts$calls > 0]
  exported <- package_exports(path, fns)
  never <- setdiff(fns, called)
  # functions that a looping function mentions: they run once per iteration
  looped <- unique(unlist(lapply(analysis[fns], function(a)
    if (isTRUE(a$has_loops)) a$internal_calls else NULL)))
  info <- lapply(never, function(f) {
    a <- analysis[[f]]
    if (is.null(a) || portability(a)$score <= 0) return(NULL)
    why <- c(if (isTRUE(a$has_loops)) "has loops",
             if (isTRUE(a$recursive)) "recursive",
             if (f %in% looped) "called from a loop elsewhere")
    if (!length(why) || (a$n_lines %||% 0) < 5) return(NULL)
    cb <- any(vapply(a$all_blockers, function(b) identical(b$category, "callback"), logical(1)))
    list(fn = f, exported = f %in% exported, lines = a$n_lines,
         why = paste0(paste(why, collapse = ", "),
                      if (cb) "; calls a user-supplied function, so a port gains less" else ""))
  })
  info <- Filter(Negate(is.null), info)
  if (length(info)) {
    ord <- order(!vapply(info, `[[`, TRUE, "exported"), -vapply(info, `[[`, 0, "lines"))
    info <- utils::head(info[ord], max_list)
  }
  list(functions = length(fns), exercised = length(intersect(fns, called)),
       exported = length(exported), exported_exercised = length(intersect(exported, called)),
       exported_never_called = I(utils::head(setdiff(exported, called), 60L)),
       unexercised_heavy = info)
}

coverage_lines <- function(cov) {
  if (is.null(cov)) return(character())
  out <- c("## Coverage", "",
    sprintf("The workload called %d of %d package functions, and %d of %d exported ones. A function it never calls has no timing here: that is not the same as cheap.",
            cov$exercised, cov$functions, cov$exported_exercised, cov$exported), "")
  if (length(cov$unexercised_heavy)) {
    out <- c(out,
      "Never called, but they look heavy from the source and could be ported. If your users call them, add them to the workload (`.bottleneck/workload.R`) and scan again:", "",
      "| function | exported | lines | why |", "|---|---|---|---|",
      vapply(cov$unexercised_heavy, function(u)
        sprintf("| `%s` | %s | %d | %s |", u$fn, if (u$exported) "yes" else "no", as.integer(u$lines), u$why), ""),
      "", "These are pointers from the source, not measurements: nothing here is a recommendation.", "")
  }
  out
}
