\name{bilinear}
\alias{bilinear}
\title{Bilinear interpolation}
\usage{bilinear(x, y, z, xi, yi)}
\description{Bilinear interpolation}
\examples{
x <- 1:10
y <- 1:8
z <- outer(x, y)
bilinear(x, y, z, c(2.5, 3.5, 9.9), c(2.2, 4.4, 7.1))
}
