\name{resampleflow}
\alias{resampleflow}
\alias{resampleflow_resume}
\alias{resampleflow_status}
\alias{resampleflow_benchmark}
\title{Restartable parallel bootstrap}
\description{Run ordinary or stratified nonparametric bootstrap statistics using deterministic random streams and socket workers.}
\usage{
resampleflow(data, statistic, R = 1000L, workers = 1L, seed = 123L,
  strata = NULL, checkpoint = tempfile("resampleflow-"),
  packages = character(), exports = list())
resampleflow_resume(checkpoint, workers = 1L)
resampleflow_status(checkpoint)
resampleflow_benchmark(data, statistic, R = 20L, workers = c(1L, 2L),
  seed = 123L, ...)
}
\arguments{
\item{data}{Data object with observations in rows, or a vector.}
\item{statistic}{Function of data and sampled integer indices returning a fixed-length finite numeric vector.}
\item{R}{Number of attempts.}
\item{workers}{Positive worker count; vector of counts for benchmark.}
\item{seed}{Integer random seed.}
\item{strata}{Optional nonmissing stratum labels.}
\item{checkpoint}{Local checkpoint directory.}
\item{packages}{Packages to attach on workers.}
\item{exports}{Named list of additional worker globals.}
\item{...}{Additional arguments to resampleflow.}
}
\value{A resampleflow result containing replicates, errors and counts, or a benchmark data frame.}
\details{Failed attempts are retained, not replaced. Percentile intervals require all attempts to succeed. Checkpoints contain data and executable R objects; use only trusted local files.}
\examples{
\dontrun{
x <- resampleflow(mtcars, function(d,i) mean(d$mpg[i]), R=100)
print(x)
confint(x)
}
}

\seealso{\code{\link[stats]{confint}}}
