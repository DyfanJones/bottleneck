# Sieve of Eratosthenes with explicit loops: the bottleneck.
sieve <- function(n) {
  n <- as.integer(n)
  if (n < 2L) return(integer())
  is_p <- rep(TRUE, n)
  is_p[1L] <- FALSE
  i <- 2L
  while (i * i <= n) {
    if (is_p[i]) {
      j <- i * i
      while (j <= n) {
        is_p[j] <- FALSE
        j <- j + i
      }
    }
    i <- i + 1L
  }
  which(is_p)
}

prime_gaps <- function(n) {
  p <- sieve(n)
  if (length(p) < 2L) numeric() else diff(p)
}

gap_summary <- function(n) {
  g <- prime_gaps(n)
  c(max = max(g), mean = mean(g))
}
