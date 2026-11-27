# Network: must never be a port target.
fetch_json <- function(url) {
  resp <- curl::curl_fetch_memory(url)
  parse_body(rawToChar(resp$content))
}

parse_body <- function(txt) {
  n <- 0L
  for (ch in strsplit(txt, "")[[1]]) if (ch == "{") n <- n + 1L
  n
}

# I/O side effect.
log_summary <- function(x) {
  s <- 0
  for (v in x) s <- s + v
  cat("total:", s, "\n")
  invisible(s)
}

# S3 dispatch.
describe <- function(x, ...) UseMethod("describe")
describe.default <- function(x, ...) length(x)
