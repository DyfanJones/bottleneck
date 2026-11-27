# Bilinear interpolation on a grid, one point at a time: the bottleneck.
bilinear <- function(x, y, z, xi, yi) {
  out <- numeric(length(xi))
  for (k in seq_along(xi)) {
    i <- findInterval(xi[k], x, all.inside = TRUE)
    j <- findInterval(yi[k], y, all.inside = TRUE)
    tx <- (xi[k] - x[i]) / (x[i + 1L] - x[i])
    ty <- (yi[k] - y[j]) / (y[j + 1L] - y[j])
    out[k] <- z[i, j] * (1 - tx) * (1 - ty) + z[i + 1L, j] * tx * (1 - ty) +
      z[i, j + 1L] * (1 - tx) * ty + z[i + 1L, j + 1L] * tx * ty
  }
  out
}

surface_mean <- function(n) {
  x <- seq(0, 1, length.out = 20)
  y <- seq(0, 1, length.out = 30)
  z <- outer(x, y, function(a, b) sin(3 * a) * cos(2 * b))
  xi <- seq(0, 1, length.out = n)
  mean(bilinear(x, y, z, xi, rev(xi)))
}
