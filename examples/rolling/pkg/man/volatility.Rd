\name{volatility}
\alias{volatility}
\title{Mean rolling volatility}
\usage{volatility(x, k = 20)}
\description{Mean rolling volatility}
\examples{
set.seed(2)
volatility(cumsum(rnorm(1000)), 30)
}
