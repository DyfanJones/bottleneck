# Character-by-character tokeniser: fast per call, but called once per line.
tokenize_line <- function(line) {
  chars <- strsplit(line, "", fixed = TRUE)[[1]]
  words <- character()
  cur <- ""
  for (ch in chars) {
    if (ch == " ") {
      if (nzchar(cur)) words <- c(words, cur)
      cur <- ""
    } else {
      cur <- paste0(cur, ch)
    }
  }
  if (nzchar(cur)) words <- c(words, cur)
  words
}

# Hot only because it loops over tokenize_line().
count_words <- function(lines) {
  stopifnot(is.character(lines))
  out <- integer(length(lines))
  for (i in seq_along(lines)) {
    if (is.na(lines[i])) {
      out[i] <- NA_integer_
    } else {
      out[i] <- length(tokenize_line(lines[i]))
    }
  }
  names(out) <- names(lines)
  out
}
