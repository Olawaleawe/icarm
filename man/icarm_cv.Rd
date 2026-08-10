\name{icarm_cv}
\alias{icarm_cv}
\alias{print.icarm_cv}
\title{Stratified k-fold cross-validation}
\usage{
icarm_cv(formula, data, model = "auto", folds = 5L, seed = 2025L, ...)
}
\arguments{
\item{formula}{A model formula.}
\item{data}{A data frame.}
\item{model}{Character model type (default \code{"auto"}).}
\item{folds}{Integer. Number of folds (default 5).}
\item{seed}{Integer seed (default 2025).}
\item{...}{Forwarded to \code{\link{icarm_fit}}.}
}
\value{An \code{icarm_cv} object with \code{fold_metrics} and \code{summary}.}
\description{
Performs stratified k-fold cross-validation returning per-fold metrics
and mean +/- SD summary. Stratification preserves class proportions
across folds for classification tasks.
}
\examples{
cv <- icarm_cv(Species ~ ., iris, model = "cart", folds = 5L)
print(cv)
}
