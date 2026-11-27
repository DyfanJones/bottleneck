# Trailing running mean with an explicit double loop.
running_mean <- function(x, k = 3L) {
  if (!is.numeric(x)) stop("`x` must be numeric")
  if (k < 1) stop("`k` must be >= 1")
  n <- length(x)
  out <- rep(NA_real_, n)
  if (n < k) return(out)
  for (i in k:n) {
    s <- 0
    for (j in (i - k + 1):i) s <- s + x[j]
    out[i] <- s / k
  }
  out
}
