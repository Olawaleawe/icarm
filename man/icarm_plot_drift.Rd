\name{icarm_plot_drift}
\alias{icarm_plot_drift}
\title{Plot data drift summary}
\usage{
icarm_plot_drift(drift, title = NULL)
}
\arguments{
\item{drift}{An \code{icarm_drift} from \code{\link{icarm_drift}}.}
\item{title}{Optional plot title.}
}
\value{A ggplot2 object.}
\description{
Plots per-feature drift statistics as a lollipop chart coloured by
severity: green (no drift), amber (moderate), red (high).
}
\examples{
sp    <- icarm_split(iris, seed = 2025)
m     <- icarm_fit(Sepal.Length ~ ., sp$train, model = "linear")
drift <- icarm_drift(m, sp$train, sp$test)
p     <- icarm_plot_drift(drift)
}
