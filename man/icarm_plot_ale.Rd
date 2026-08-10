\name{icarm_plot_ale}
\alias{icarm_plot_ale}
\title{Plot Accumulated Local Effects profile}
\usage{
icarm_plot_ale(ale, title = NULL)
}
\arguments{
\item{ale}{An \code{icarm_ale} from \code{\link{icarm_ale}}.}
\item{title}{Optional plot title.}
}
\value{A ggplot2 object.}
\description{
Plots the Accumulated Local Effects profile for one feature.
For numeric features a centred area-ribbon plot is shown;
for categorical features a bar chart.
}
\examples{
m   <- icarm_fit(Sepal.Length ~ ., iris, model = "linear")
ale <- icarm_ale(m, iris, feature = "Petal.Length")
p   <- icarm_plot_ale(ale)
}
