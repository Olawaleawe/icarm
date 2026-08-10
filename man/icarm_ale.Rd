\name{icarm_ale}
\alias{icarm_ale}
\alias{print.icarm_ale}
\title{Accumulated Local Effects profile}
\usage{
icarm_ale(object, data, feature, n_intervals = 20L, seed = 2025L)
}
\arguments{
\item{object}{An \code{icarm_model} from \code{\link{icarm_fit}}.}
\item{data}{Data frame for computation.}
\item{feature}{Character. Feature name to profile.}
\item{n_intervals}{Integer. Number of intervals (default 20).}
\item{seed}{Integer seed (default 2025).}
}
\value{An \code{icarm_ale} object with element \code{ale}.}
\description{
Computes Accumulated Local Effects (ALE) for one feature.
ALE is unbiased for correlated predictors, unlike PDPs.
PSI < 0.1 = no drift, 0.1-0.2 = moderate, > 0.2 = high.
}
\examples{
m   <- icarm_fit(Sepal.Length ~ ., iris, model = "linear")
ale <- icarm_ale(m, iris, feature = "Petal.Length")
print(ale)
}
