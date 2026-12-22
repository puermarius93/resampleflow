\name{resampleflow-methods}
\alias{print.resampleflow}
\alias{confint.resampleflow}
\title{Display bootstrap results and percentile intervals}
\description{Print attempt counts or compute percentile confidence intervals for a complete successful run.}
\usage{
\method{print}{resampleflow}(x, ...)
\method{confint}{resampleflow}(object, parm, level = .95, ...)
}
\arguments{
\item{x, object}{A resampleflow result.}
\item{parm}{Optional column names or indices.}
\item{level}{Confidence level.}
\item{...}{Unused arguments.}
}
\value{Print returns its input invisibly. Confint returns a matrix of percentile limits.}
