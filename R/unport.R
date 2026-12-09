# Undoing a port -----------------------------------------------------------------
#
# bn_scaffold() records every change it makes as an operation that can be
# reversed (a line added to NAMESPACE, a field added to DESCRIPTION, a file
# created, a block added to a package's own init.c, the rewrite of the R source).
# bn_unport() reverses them. Operations are reversed one by one rather than by
# restoring saved copies of files, so that edits made since (by you, by the
# agent, or by a later port in the same files) are kept.
#
# Changes that several ports share (useDynLib in NAMESPACE, the Rcpp import, the
# generated init.c) are marked `shared`. They are removed only with the last port
# still in place; until then they pass to one of the ports that remain.

manifest_path <- function(path, fn) file.path(candidate_dir(path, fn), "scaffold.json")

save_scaffold_manifest <- function(path, fn, backend, actions) {
  ops <- Filter(Negate(is.null), lapply(actions, `[[`, "op"))
  f <- manifest_path(path, fn)
  if (!length(ops)) return(invisible())
  # Running the scaffold again must not erase what earlier runs recorded.
  earlier <- read_scaffold_manifest(path, fn)
  if (!is.null(earlier)) ops <- c(earlier$ops, Filter(function(o) !list(o) %in% earlier$ops, ops))
  bn_ensure_dir(dirname(f))
  write_json(list(fn = fn, backend = backend, created = format(Sys.time(), "%Y-%m-%d %H:%M"),
                  ops = ops), f)
  invisible()
}

read_scaffold_manifest <- function(path, fn) {
  f <- manifest_path(path, fn)
  if (!file.exists(f)) return(NULL)
  jsonlite::read_json(f, simplifyVector = FALSE)
}

other_manifests <- function(path, fn) {
  fs <- Sys.glob(file.path(path, ".bottleneck", "candidates", "*", "scaffold.json"))
  fs <- fs[basename(dirname(fs)) != fn]
  Filter(Negate(is.null), lapply(fs, function(f) {
    m <- tryCatch(jsonlite::read_json(f, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(m)) m$.file <- f
    m
  }))
}

#' Undo a port
#'
#' Puts the package back as it was before [bn_scaffold()] / [bn_port()]: the
#' original R function is restored in place of the wrapper, the native stub (or
#' your implementation of it) is removed, and the registration, `NAMESPACE`,
#' `DESCRIPTION` and generated-binding changes made for it are reversed. Your
#' implementation is copied to `.bottleneck/candidates/<fn>/unported/` first. The
#' recorded calls are kept, so porting the function again is quick.
#'
#' Changes shared with other ports (for example `useDynLib()`) stay until the last
#' port is undone. A Rust crate that bottleneck created is left in place.
#'
#' @inheritParams bn_port
#' @param fn Name of the function to restore.
#' @param force Continue when the wrapper can no longer be found in the source
#'   (it was edited by hand), skipping that step.
#' @return The files that were changed, invisibly.
#' @export
bn_unport <- function(path = ".", fn, force = FALSE) {
  path <- normalizePath(path, mustWork = TRUE)
  restore_db <- keep_build_database(path)
  on.exit(restore_db(), add = TRUE)
  m <- read_scaffold_manifest(path, fn)
  if (is.null(m)) {
    stop(sprintf("'%s' has no scaffold record in .bottleneck/candidates/%s/, so there is nothing to undo.", fn, fn),
         call. = FALSE)
  }
  ops <- m$ops
  b <- m$backend
  pkg <- pkg_name(path)
  changed <- character()
  say <- function(file, what) { changed <<- c(changed, file); msg("%-32s %s", file, what) }

  # The R source first: if the wrapper can't be found, stop before anything changes.
  r_new <- list()
  for (op in Filter(function(o) identical(o$kind, "rewrite_r"), ops)) {
    file <- file.path(path, op$file)
    lines <- if (file.exists(file)) readLines(file, warn = FALSE) else NULL
    fixed <- if (!is.null(lines)) reverse_wrapper(lines, fn)
    if (is.null(fixed)) {
      if (!force) {
        stop(sprintf("Could not find bottleneck's wrapper for '%s' in %s (was it edited by hand?). ", fn, op$file),
             "Restore the original from .bottleneck/candidates/", fn, "/orig/ yourself, or use force = TRUE to skip this step.",
             call. = FALSE)
      }
      msg("skipping the R source: wrapper for '%s' not found in %s", fn, op$file)
    } else {
      r_new[[op$file]] <- fixed
    }
  }
  for (f in names(r_new)) {
    write_lines(r_new[[f]], file.path(path, f))
    say(f, sprintf("restored %s", fn))
  }

  backup <- file.path(candidate_dir(path, fn), "unported")
  # Your native implementation: keep a copy, then remove it.
  for (op in Filter(function(o) isTRUE(o$stub), ops)) {
    file <- file.path(path, op$file)
    if (file.exists(file)) {
      bn_ensure_dir(backup)
      file.copy(file, file.path(backup, basename(file)), overwrite = TRUE)
      unlink(file)
      say(op$file, sprintf("removed (copy kept in .bottleneck/candidates/%s/unported/)", fn))
    }
  }

  # Changes only this port made.
  for (op in Filter(function(o) !isTRUE(o$shared) && !isTRUE(o$stub) && !identical(o$kind, "rewrite_r"), ops)) {
    if (apply_unport_op(path, op)) say(op$file %||% "", paste("reversed", op$kind))
  }

  # Shared changes: hand them to a port that remains, or remove them.
  shared <- Filter(function(o) isTRUE(o$shared), ops)
  others <- other_manifests(path, fn)
  if (length(shared) && length(others)) {
    keep <- others[[1]]
    f <- keep$.file; keep$.file <- NULL
    keep$ops <- c(keep$ops, shared)
    write_json(keep, f)
    msg("shared setup (%s) stays: '%s' still uses it", paste(unique(vapply(shared, function(o) o$file %||% o$field %||% o$line %||% o$kind, "")), collapse = ", "), keep$fn)
  } else {
    for (op in shared) {
      if (apply_unport_op(path, op)) say(op$file %||% op$field %||% "", paste("reversed", op$kind))
    }
  }

  regenerate_bindings(path, pkg, b, ops)

  # What bn_port() added around the function.
  tt <- file.path(path, "inst", "tinytest")
  th <- file.path(path, "tests", "testthat")
  for (f in c(file.path(path, "tests", paste0("test-bottleneck-", fn, ".R")),
              file.path(path, "tests", "bottleneck", paste0(fn, ".rds")),
              file.path(th, paste0("test-bottleneck-", fn, ".R")),
              file.path(th, "fixtures", "bottleneck", paste0(fn, ".rds")),
              file.path(tt, paste0("test_bottleneck_", safe_name(fn), ".R")),
              file.path(tt, "bottleneck", paste0(fn, ".rds")))) {
    if (file.exists(f)) { unlink(f); say(sub(paste0(path, "/"), "", f, fixed = TRUE), "removed") }
  }
  remove_created_dirs(path, fn)

  cdir <- candidate_dir(path, fn)
  for (f in c("verify.json", "bench.json")) {
    if (file.exists(file.path(cdir, f))) {
      bn_ensure_dir(backup); file.copy(file.path(cdir, f), file.path(backup, f), overwrite = TRUE); unlink(file.path(cdir, f))
    }
  }
  unlink(file.path(cdir, "orig"), recursive = TRUE)
  unlink(manifest_path(path, fn))
  if (file.exists(file.path(cdir, "TASK.md"))) {
    bn_status(path, fn, "pending", "unported with bn_unport(); recorded calls kept")
  }
  crate <- Filter(function(o) identical(o$kind, "crate"), ops)
  if (length(crate)) msg("the Rust crate in src/rust/ stays (bottleneck created it, but it may now hold other code)")
  invisible(unique(changed))
}

# Remove the folders ports created, deepest first, once nothing is in them.
# Folders another port created are that port's to remove, or this one's if it
# is the last to leave them empty.
remove_created_dirs <- function(path, fn) {
  # the build check leaves object files and a shared library behind; a src/
  # holding nothing else is only those
  src <- file.path(path, "src")
  left <- list.files(src, all.files = TRUE, no.. = TRUE)
  if (length(left) && all(grepl("\\.(o|so|dll|dylib|a)$", left))) unlink(src, recursive = TRUE)
  files <- Sys.glob(file.path(path, ".bottleneck", "candidates", "*", "created_dirs.txt"))
  dirs <- unique(c(unlist(lapply(files, readLines)),
                   "tests/testthat/fixtures/bottleneck", "tests/testthat/fixtures",
                   "inst/tinytest/bottleneck", "tests/bottleneck"))
  for (d in dirs[order(-nchar(dirs))]) {
    full <- file.path(path, d)
    if (dir.exists(full) && !length(list.files(full, all.files = TRUE, no.. = TRUE))) unlink(full, recursive = TRUE)
  }
  unlink(file.path(candidate_dir(path, fn), "created_dirs.txt"))
}

# Put the original function back: remove the wrapper and the comment above the
# preserved copy, and give the copy its old name. Returns the new lines, or NULL
# if the wrapper isn't there.
reverse_wrapper <- function(lines, fn) {
  orig <- orig_name(fn)
  pat_orig <- paste0("^(\\s*)(`?)", re_escape(orig), "\\2(\\s*(<-|=))")
  pat_fn <- paste0("^(\\s*)(`?)", re_escape(fn), "\\2(\\s*(<-|=))")
  marker <- grep("^# Original R implementation. bottleneck uses it as the reference for", lines)
  for (m in marker) {
    r <- m + 3L                                         # the renamed original
    if (r > length(lines) || !grepl(pat_orig, lines[r], perl = TRUE)) next
    up <- which(grepl(pat_fn, lines[seq_len(m - 1L)], perl = TRUE))
    if (!length(up)) next
    w <- max(up)                                        # start of the wrapper
    restored <- sub(pat_orig, paste0("\\1", sym_text(fn), "\\3"), lines[r], perl = TRUE)
    tail <- c(restored, if (r < length(lines)) lines[(r + 1L):length(lines)])
    # the original's own recursive calls went to the renamed copy: point them back
    tail <- swap_symbol(tail, orig, fn)
    return(c(lines[seq_len(w - 1L)], tail))
  }
  NULL
}

apply_unport_op <- function(path, op) {
  file <- if (!is.null(op$file)) file.path(path, op$file)
  switch(op$kind,
    ns_add = remove_lines(file.path(path, "NAMESPACE"), op$line),
    lines = remove_lines(file, unlist(op$lines)),
    blocks = { any(vapply(op$blocks, function(b) remove_block(file, unlist(b)), logical(1))) },
    desc_add = desc_remove(path, op$field, op$value),
    desc_set = desc_restore(path, op$field, op$old),
    created_file = { had <- file.exists(file); unlink(file); had },
    FALSE)
}

remove_lines <- function(file, lines) {
  if (!file.exists(file)) return(FALSE)
  cur <- readLines(file, warn = FALSE)
  done <- FALSE
  for (l in lines) {
    i <- match(l, cur)
    if (!is.na(i)) { cur <- cur[-i]; done <- TRUE }
  }
  if (done) write_lines(cur, file)
  done
}

remove_block <- function(file, block) {
  if (!file.exists(file) || !length(block)) return(FALSE)
  cur <- readLines(file, warn = FALSE)
  n <- length(block)
  for (i in seq_len(max(0L, length(cur) - n + 1L))) {
    if (identical(cur[i:(i + n - 1L)], block)) {
      write_lines(cur[-(i:(i + n - 1L))], file)
      return(TRUE)
    }
  }
  FALSE
}

# Reverse desc_add(): drop the value; if it was the field's last line, the
# comma added to the line before it goes too.
desc_remove <- function(path, field, value) {
  f <- file.path(path, "DESCRIPTION")
  lines <- readLines(f, warn = FALSE)
  e <- desc_field_extent(lines, field)
  if (is.null(e)) return(FALSE)
  if (e[1] == e[2]) {                       # the field was created for this value
    if (!grepl(sprintf("^%s:\\s*%s\\s*$", re_escape(field), re_escape(value)), lines[e[1]])) return(FALSE)
    write_lines(lines[-e[1]], f)
    return(TRUE)
  }
  idx <- e[1]:e[2]
  hit <- idx[trimws(sub(",\\s*$", "", lines[idx])) == value]
  if (!length(hit)) return(FALSE)
  k <- max(hit)
  lines <- lines[-k]
  if (k == e[2] && k - 1L >= e[1]) lines[k - 1L] <- sub(",\\s*$", "", lines[k - 1L])
  write_lines(lines, f)
  TRUE
}

# Reverse desc_set(): put the old value back, or drop the field.
desc_restore <- function(path, field, old) {
  f <- file.path(path, "DESCRIPTION")
  lines <- readLines(f, warn = FALSE)
  e <- desc_field_extent(lines, field)
  if (is.null(e)) return(FALSE)
  rest <- lines[-(e[1]:e[2])]
  out <- if (nzchar(old %||% "")) append(rest, old, after = e[1] - 1L) else rest
  write_lines(out, f)
  TRUE
}

# Generated binding files list every ported function. Rebuild them from what
# remains, or delete them when nothing is left to bind.
regenerate_bindings <- function(path, pkg, b, ops) {
  quiet <- function(...) invisible(NULL)
  src <- function(...) file.path(path, ...)
  switch(b,
    c = {
      init <- src("src", "init.c")
      if (file.exists(init) && any(grepl("// Generated by bottleneck", readLines(init, n = 3, warn = FALSE), fixed = TRUE))) {
        if (length(c_routines(path))) write_c_init(path, pkg, quiet) else unlink(init)
      }
    },
    rcpp = {
      if (file.exists(src("src", "RcppExports.cpp")) && requireNamespace("Rcpp", quietly = TRUE)) {
        has <- any(vapply(setdiff(list.files(src("src"), "\\.cpp$", full.names = TRUE), src("src", "RcppExports.cpp")),
                          function(f) any(grepl("[[Rcpp::export", readLines(f, warn = FALSE), fixed = TRUE)), logical(1)))
        if (has) suppressMessages(Rcpp::compileAttributes(path))
        else { unlink(src("src", "RcppExports.cpp")); unlink(src("R", "RcppExports.R")) }
      }
    },
    cpp11 = {
      if (file.exists(src("src", "cpp11.cpp")) && requireNamespace("cpp11", quietly = TRUE) && requireNamespace("decor", quietly = TRUE)) {
        has <- any(vapply(setdiff(list.files(src("src"), "\\.cpp$", full.names = TRUE), src("src", "cpp11.cpp")),
                          function(f) any(grepl("[[cpp11::register]]", readLines(f, warn = FALSE), fixed = TRUE)), logical(1)))
        if (has) suppressMessages(cpp11::cpp_register(path))
        else { unlink(src("src", "cpp11.cpp")); unlink(src("R", "cpp11.R")) }
      }
    },
    extendr = {
      if (dir.exists(src("src", "rust")) && requireNamespace("pkgbuild", quietly = TRUE)) {
        tryCatch(build_release(path, force = TRUE), error = function(e) msg("could not rebuild to refresh the wrappers: %s", conditionMessage(e)))
      }
    },
    savvy = {
      if (dir.exists(src("src", "rust"))) try(run_savvy("update", path), silent = TRUE)
    })
  invisible()
}
