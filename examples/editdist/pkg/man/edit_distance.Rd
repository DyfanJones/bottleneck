\name{edit_distance}
\alias{edit_distance}
\title{Edit distance}
\usage{edit_distance(a, b)}
\description{Edit distance}
\examples{
edit_distance("kitten", "sitting")
a <- strrep("distance between these words ", 3)
b <- strrep("distances between those words ", 3)
edit_distance(a, b)
}
