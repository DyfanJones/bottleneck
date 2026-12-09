# Internal helpers -----------------------------------------------------------

`%||%` <- function(x, y) if (is.null(x)) y else x

bn_dir <- function(path, ...) {
  d <- file.path(normalizePath(path, mustWork = TRUE), ".bottleneck", ...)
  d
}

bn_ensure_dir <- function(d) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  invisible(d)
}

candidate_dir <- function(path, fn) bn_dir(path, "candidates", fn)

write_json <- function(x, file) {
  bn_ensure_dir(dirname(file))
  jsonlite::write_json(
    x, file,
    auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null",
    digits = NA
  )
  invisible(file)
}

read_json <- function(file) {
  jsonlite::read_json(file, simplifyVector = TRUE)
}

pkg_name <- function(path) {
  unname(read.dcf(file.path(path, "DESCRIPTION"), fields = "Package")[1, 1])
}

# Load the package under development and return its namespace. A port loads it
# several times in a row (record, scaffold, brief); the load is reused while the
# package's files are unchanged and the namespace is still the one we loaded.
load_cache <- new.env(parent = emptyenv())

pkg_fingerprint <- function(path) {
  files <- c(file.path(path, c("DESCRIPTION", "NAMESPACE")),
             list.files(file.path(path, c("R", "src")), full.names = TRUE, recursive = TRUE))
  files <- files[file.exists(files)]
  info <- file.info(files)
  paste(files, info$size, as.numeric(info$mtime), collapse = "|")
}

# Building or loading a package that asks for one writes compile_commands.json.
# Returns a function that puts back what was there.
keep_build_database <- function(path) {
  db <- file.path(path, "compile_commands.json")
  before <- if (file.exists(db)) readBin(db, "raw", file.size(db))
  function() if (!is.null(before)) writeBin(before, db) else unlink(db)
}

# writeLines() for files in the target package: an existing file keeps its line
# endings (CRLF, or no newline at the end), so editing one line changes one line.
write_lines <- function(lines, file) {
  eol <- "\n"; end <- TRUE
  if (file.exists(file) && file.size(file) > 0) {
    old <- readBin(file, "raw", file.size(file))
    nl <- which(old == as.raw(10L))
    if (length(nl) && nl[1] > 1L && old[nl[1] - 1L] == as.raw(13L)) eol <- "\r\n"
    end <- old[length(old)] == as.raw(10L)
  }
  text <- paste(sub("\r$", "", lines), collapse = eol)
  if (end && length(lines)) text <- paste0(text, eol)
  writeBin(charToRaw(text), file)
}

# testthat writes new snapshots, and deletes those of tests it did not get to
# (a skip is enough), so running the tests as a workload would edit the package.
# Returns a function that puts the folder back as it was.
keep_snapshots <- function(path) {
  dir <- file.path(path, "tests", "testthat", "_snaps")
  files <- function() list.files(dir, recursive = TRUE, all.files = TRUE)
  existed <- dir.exists(dir)
  before <- lapply(stats::setNames(nm = files()), function(f) {
    readBin(file.path(dir, f), "raw", file.size(file.path(dir, f)))
  })
  function() {
    unlink(file.path(dir, setdiff(files(), names(before))))
    for (f in names(before)) {
      to <- file.path(dir, f)
      if (file.exists(to) && identical(readBin(to, "raw", file.size(to)), before[[f]])) next
      dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
      writeBin(before[[f]], to)
    }
    if (!existed) unlink(dir, recursive = TRUE)
  }
}

load_pkg <- function(path, quiet = TRUE, fresh = FALSE) {
  key <- normalizePath(path, mustWork = FALSE)
  fp <- pkg_fingerprint(key)
  hit <- load_cache[[key]]
  if (!fresh && !is.null(hit) && identical(hit$fp, fp) && isNamespaceLoaded(hit$name) &&
      identical(asNamespace(hit$name), hit$env)) {
    return(hit$env)
  }
  restore_db <- keep_build_database(key)
  on.exit(restore_db(), add = TRUE)
  res <- tryCatch({
    build_release(path)
    pkgload::load_all(path, quiet = quiet, export_all = TRUE, compile = FALSE,
                      helpers = FALSE, attach_testthat = FALSE)
  }, error = function(e) {
    detail <- compile_errors(path)
    stop(conditionMessage(e),
         if (nzchar(detail)) paste0("\n\nCompiler output:\n", detail),
         call. = FALSE)
  })
  # Building can change files in src/ (the library), so fingerprint afterwards.
  load_cache[[key]] <- list(fp = pkg_fingerprint(key), env = res$env, name = environmentName(res$env))
  res$env
}

# Compile native code the way an installed package is built (optimised), not
# the way load_all() does (-O0 -g). Two reasons: benchmarks of unoptimised code
# understate every speedup, and in a debug build an exception thrown by Rcpp
# or cpp11 while converting an argument aborts the whole R process instead of
# becoming an R error. A marker records which library we built, so a library
# rebuilt elsewhere (e.g. by devtools::load_all()) is rebuilt in release mode.
build_release <- function(path, force = FALSE) {
  if (!dir.exists(file.path(path, "src")) || !requireNamespace("pkgbuild", quietly = TRUE)) {
    return(invisible())
  }
  libs <- function() list.files(file.path(path, "src"), pattern = "\\.(so|dll|dylib)$", full.names = TRUE)
  stamp <- function() {
    f <- libs()
    if (length(f)) format(max(file.mtime(f)), "%Y%m%d%H%M%OS3") else ""
  }
  marker <- file.path(path, ".bottleneck", "build-mode")
  prev <- if (file.exists(marker)) readLines(marker, n = 1, warn = FALSE) else ""
  need_force <- force || !identical(prev, paste0("release:", stamp()))
  restore_db <- keep_build_database(path)
  on.exit(restore_db())
  pkgbuild::compile_dll(path, force = need_force, debug = FALSE, quiet = TRUE)
  bn_ensure_dir(dirname(marker))
  writeLines(paste0("release:", stamp()), marker)
  invisible()
}

# When a package with compiled code fails to load, pkgbuild only says
# "System command 'R' failed". Rebuild verbosely and keep the lines that say why.
compile_errors <- function(path) {
  if (!dir.exists(file.path(path, "src")) || !requireNamespace("pkgbuild", quietly = TRUE)) {
    return("")
  }
  out <- tryCatch(
    utils::capture.output(
      try(pkgbuild::compile_dll(path, force = TRUE, debug = FALSE, quiet = FALSE), silent = TRUE),
      type = "output"),
    error = function(e) character())
  keep <- grepl("error|undefined|cannot find|No such file|fatal|Error ", out, ignore.case = FALSE)
  # include a line of context after each match (the offending source line)
  idx <- sort(unique(c(which(keep), which(keep) + 1L, which(keep) + 2L)))
  idx <- idx[idx <= length(out)]
  paste(utils::head(out[idx], 30), collapse = "\n")
}

# Name of the preserved original R implementation for a ported function.
orig_name <- function(fn) paste0(".", fn, "_r")

# Functions defined in a namespace (excluding bottleneck conventions).
ns_functions <- function(ns) {
  nms <- ls(ns, all.names = TRUE)
  nms <- nms[vapply(nms, function(n) is.function(get(n, envir = ns)), logical(1))]
  nms <- nms[!vapply(nms, function(n) is.primitive(get(n, envir = ns)), logical(1))]
  drop <- grepl("^\\.__", nms) | nms %in% c(".onLoad", ".onAttach", ".onUnload")
  nms[!drop]
}

# Set a binding in a (possibly locked) environment.
force_assign <- function(name, value, env) {
  locked <- bindingIsLocked(name, env)
  if (locked) unlockBinding(name, env)
  assign(name, value, envir = env)
  if (locked) lockBinding(name, env)
  invisible()
}

# Short human/agent readable description of an R object.
describe_obj <- function(x, max_chars = 200) {
  if (is.null(x)) return("NULL")
  cls <- paste(class(x), collapse = "/")
  out <- if (is.atomic(x)) {
    n <- length(x)
    nas <- if (n) sum(is.na(x)) else 0L
    head_vals <- paste(format(utils::head(unclass(x), 5), trim = TRUE, digits = 7),
                       collapse = ", ")
    sprintf("%s<%s>[%d]%s: %s%s", typeof(x), cls, n,
            if (nas) sprintf(" (%d NA)", nas) else "",
            head_vals, if (n > 5) ", ..." else "")
  } else if (is.data.frame(x)) {
    sprintf("data.frame[%d x %d]: %s", nrow(x), ncol(x),
            paste(names(x), collapse = ", "))
  } else if (is.list(x)) {
    sprintf("list[%d]%s", length(x),
            if (!is.null(names(x))) paste0(" names: ",
              paste(utils::head(names(x), 8), collapse = ", ")) else "")
  } else {
    sprintf("%s<%s>", typeof(x), cls)
  }
  if (nchar(out) > max_chars) out <- paste0(substr(out, 1, max_chars - 3), "...")
  out
}

hires_time <- function() as.numeric(bench::hires_time())

save_case <- function(x, file, format = c("rds", "qs2")) {
  format <- match.arg(format)
  if (format == "qs2" && requireNamespace("qs2", quietly = TRUE)) {
    qs2::qs_save(x, sub("\\.rds$", ".qs2", file))
  } else {
    saveRDS(x, file)
  }
}

load_cases <- function(dir) {
  files <- sort(list.files(dir, pattern = "\\.(rds|qs2)$", full.names = TRUE))
  lapply(files, function(f) {
    if (grepl("\\.qs2$", f)) qs2::qs_read(f) else readRDS(f)
  })
}

msg <- function(...) message("bottleneck: ", sprintf(...))

# Values that do not change within an R session (the hook cost, the list of base
# function names) are worked out once.
session_cache <- new.env(parent = emptyenv())
cached_in_session <- function(key, expr) {
  if (!exists(key, envir = session_cache, inherits = FALSE)) assign(key, expr, envir = session_cache)
  get(key, envir = session_cache)
}

# An empty folder in the session's temporary directory to run package code from.
sandbox_dir <- function() {
  d <- file.path(tempdir(), "bn-sandbox")
  bn_ensure_dir(d)
  d
}
