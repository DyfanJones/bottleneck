#' Resolve which compiled backend a port should use
#'
#' Resolution order:
#' 1. the `backend` argument,
#' 2. the `Config/bottleneck/backend` field in `DESCRIPTION`,
#' 3. detection from what the package already uses,
#' 4. otherwise an error asking the user to choose (bottleneck never silently
#'    adds a toolchain to a package).
#'
#' @param path Path to the package.
#' @param backend Optional explicit backend.
#' @return A list with `backend` and `source` (how it was resolved).
#' @export
bn_backend <- function(path = ".", backend = NULL) {
  valid <- backends()
  if (!is.null(backend)) {
    backend <- match.arg(backend, valid)
    return(list(backend = backend, source = "argument"))
  }

  desc <- read.dcf(file.path(path, "DESCRIPTION"))
  field <- "Config/bottleneck/backend"
  if (field %in% colnames(desc) && !is.na(desc[1, field])) {
    b <- trimws(desc[1, field])
    if (!b %in% valid) {
      stop(sprintf("DESCRIPTION %s is '%s'; must be one of: %s",
                   field, b, paste(valid, collapse = ", ")), call. = FALSE)
    }
    return(list(backend = b, source = "DESCRIPTION"))
  }

  detected <- detect_backend(path, desc)
  if (!is.null(detected)) return(list(backend = detected, source = "detected"))

  stop(paste0(
    "This package has no compiled code, so bottleneck won't pick a backend ",
    "for you. Choose one with `backend =` or set `Config/bottleneck/backend` ",
    "in DESCRIPTION. Options: ", paste(valid, collapse = ", "), ". ",
    "Suggestion: 'extendr' or 'savvy' if you are comfortable with Rust, ",
    "'cpp11' for C++, 'c' for no extra dependencies."
  ), call. = FALSE)
}

backends <- function() c("extendr", "savvy", "rcpp", "cpp11", "c")

detect_backend <- function(path, desc = read.dcf(file.path(path, "DESCRIPTION"))) {
  linking <- if ("LinkingTo" %in% colnames(desc)) desc[1, "LinkingTo"] else ""
  linking <- if (is.na(linking)) "" else linking
  has <- function(pkg) grepl(sprintf("(^|[,[:space:]])%s([[:space:](,]|$)", pkg), linking)

  cargo <- file.path(path, "src", "rust", "Cargo.toml")
  if (file.exists(cargo)) {
    txt <- paste(readLines(cargo, warn = FALSE), collapse = "\n")
    if (grepl("extendr-api", txt, fixed = TRUE)) return("extendr")
    if (grepl("savvy", txt, fixed = TRUE)) return("savvy")
  }
  # A package that registers its routines by hand (collapse links to Rcpp, but
  # does) cannot take generated registration: only a C port fits.
  by_hand <- !is.null(own_registration(path, pkg_name(path)))
  if (!by_hand && has("Rcpp")) return("rcpp")
  if (!by_hand && has("cpp11")) return("cpp11")

  src <- file.path(path, "src")
  # C++ that uses neither Rcpp nor cpp11 is written against R's C API
  if (dir.exists(src) && length(list.files(src, pattern = "\\.(c|cc|cpp)$"))) return("c")
  NULL
}
