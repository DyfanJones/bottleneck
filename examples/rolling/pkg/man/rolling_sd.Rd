\name{rolling_sd}
\alias{rolling_sd}
\title{Rolling standard deviation}
\usage{rolling_sd(x, k)}
\description{Rolling standard deviation}
\examples{
set.seed(1)
rolling_sd(cumsum(rnorm(2000)), 20)
}
