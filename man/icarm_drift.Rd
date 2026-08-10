\name{icarm_drift}
\alias{icarm_drift}
\alias{print.icarm_drift}
\title{Detect data drift between training and new data}
\usage{
icarm_drift(object, train_data, new_data, n_bins = 10L)
}
\arguments{
\item{object}{An \code{icarm_model} from \code{\link{icarm_fit}}.}
\item{train_data}{Training data frame (reference distribution).}
\item{new_data}{New data frame (deployment distribution).}
\item{n_bins}{Integer. Bins for Population Stability Index (default 10).}
}
\value{An \code{icarm_drift} object with element \code{drift}.}
\description{
Detects covariate drift using Population Stability Index (PSI) for
numeric features and chi-square tests for categorical features.
}
\examples{
sp    <- icarm_split(iris, seed = 2025)
m     <- icarm_fit(Sepal.Length ~ ., sp$train, model = "linear")
drift <- icarm_drift(m, sp$train, sp$test)
print(drift)
}
