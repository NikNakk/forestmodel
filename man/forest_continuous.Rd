% Generated from R/forest_continuous.R
\name{forest_continuous}
\alias{forest_continuous}
\title{Specify how to display a continuous predictor}
\usage{
forest_continuous(
  at = NULL,
  reference = NULL,
  display = c("contrasts", "curve"),
  label = NULL,
  conf.level = 0.95,
  n_points = 101L,
  condition = NULL,
  by = NULL
)
}
\arguments{
\item{at}{Numeric values for contrasts, or equally spaced tick values for a
curve. Defaults to five equally spaced values over the observed range.}
\item{reference}{Reference value (defaults to the observed median).}
\item{display}{Display individual contrasts or a continuous curve.}
\item{label}{Optional variable label.}
\item{conf.level}{Confidence level for pointwise Wald intervals.}
\item{n_points}{Number of prediction points for a curve.}
\item{condition}{Named list of scalar values for interacting predictors.}
\item{by}{Name of a categorical interacting predictor; show one block per observed level.}
}
\value{A specification for the continuous argument of forest_model.}
\description{Specify how to display a continuous predictor.}
\examples{
fit <- lm(mpg ~ splines::ns(wt, df = 3) + factor(am), data = mtcars)
forest_model(fit, continuous = list(
  wt = forest_continuous(at = 2:5, reference = 3)
))
forest_model(fit, continuous = list(
  wt = forest_continuous(at = 2:5, reference = 3, display = "curve")
))
}
