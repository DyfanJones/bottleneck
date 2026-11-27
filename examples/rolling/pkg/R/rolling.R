# Rolling standard deviation: a loop calling sd() once per window.
rolling_sd <- function(x, k) {
  n <- length(x)
  out <- rep(NA_real_, n)
  if (k < 2 || k > n) return(out)
  for (i in k:n) out[i] <- sd(x[(i - k + 1):i])
  out
}

volatility <- function(x, k = 20) {
  s <- rolling_sd(x, k)
  mean(s, na.rm = TRUE)
}
