\name{resampleflow_plan}
\alias{resampleflow_plan}
\alias{resampleflow_validate}
\alias{resampleflow_recover}
\title{Plan, validate and recover bootstrap computations}
\description{Benchmark worker counts, compare paired numerical results and resume interrupted computations.}
\usage{
resampleflow_plan(data, statistic, R=1000L, candidates=c(1L,2L,4L),
  pilot=12L, seed=123L, memory_mb=NULL, reserve_mb=512,
  strata=NULL, packages=character(), exports=list())
resampleflow_validate(data, reference, candidate, R=20L, seed=123L,
  workers=1L, atol=1e-8, rtol=1e-6, strata=NULL,
  packages=character(), exports=list())
resampleflow_recover(checkpoint, workers=1L, unlock=FALSE)
}
\arguments{
\item{data}{Input observations.}
\item{statistic,reference,candidate}{Functions of data and sampled indices.}
\item{R}{Number of attempts.}
\item{candidates,workers}{Candidate or selected worker counts.}
\item{pilot}{Pilot attempts per configuration.}
\item{seed}{Random seed.}
\item{memory_mb,reserve_mb}{Available memory budget and reserved memory in MiB.}
\item{strata}{Optional stratum labels.}
\item{packages,exports}{Worker dependencies.}
\item{atol,rtol}{Absolute and relative numerical tolerances.}
\item{checkpoint}{Trusted local checkpoint directory.}
\item{unlock}{Remove stale lock only after independently verifying all original processes have stopped.}
}
\value{A planning list, numerical comparison list or resumed bootstrap result.}
\details{Memory estimates use sampled worker RSS, not peak memory or a hard limit. Pilot runtime extrapolation includes startup costs. Validation uses identical random streams and requires all attempts to succeed. Failed or corrupt checkpoints are not silently replaced.}
