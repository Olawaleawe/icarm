\name{icarm_plot_cv}
\alias{icarm_plot_cv}
\title{Plot cross-validation results}
\usage{
icarm_plot_cv(cv, title = NULL)
}
\arguments{
\item{cv}{An \code{icarm_cv} from \code{\link{icarm_cv}}.}
\item{title}{Optional plot title.}
}
\value{A ggplot2 object.}
\description{
Plots per-fold metric values as faceted bar charts with a dashed line
at the cross-validated mean.
}
\examples{
cv <- icarm_cv(Species ~ ., iris, model = "cart", folds = 5L)
p  <- icarm_plot_cv(cv)
}
