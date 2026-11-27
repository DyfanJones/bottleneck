# Work that is not the bottleneck: a vectorised sort that a port cannot speed up.
background <- function(n) {
  set.seed(n)
  sum(sort(runif(n)))
}
