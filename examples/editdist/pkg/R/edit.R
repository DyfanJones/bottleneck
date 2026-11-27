# Levenshtein distance with nested R loops: the bottleneck.
edit_distance <- function(a, b) {
  x <- utf8ToInt(a)
  y <- utf8ToInt(b)
  n <- length(x)
  m <- length(y)
  if (n == 0L) return(m)
  if (m == 0L) return(n)
  prev <- 0:m
  for (i in seq_len(n)) {
    cur <- integer(m + 1L)
    cur[1L] <- i
    for (j in seq_len(m)) {
      cost <- if (x[i] == y[j]) 0L else 1L
      cur[j + 1L] <- min(prev[j + 1L] + 1L, cur[j] + 1L, prev[j] + cost)
    }
    prev <- cur
  }
  prev[m + 1L]
}

closest_word <- function(word, dictionary) {
  d <- vapply(dictionary, function(w) edit_distance(word, w), numeric(1))
  dictionary[which.min(d)]
}
