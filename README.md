# resampleflow 0.1.0 (experimental)

Restartable, deterministic, parallel ordinary and stratified bootstrap for R.

Install from the source directory with `R CMD INSTALL resampleflow` (requires digest).

```r
library(resampleflow)
fit <- resampleflow(mtcars, function(d,i) coef(lm(mpg ~ wt, data=d[i,]))[2],
                R=1000, workers=2, checkpoint='my-run')
print(fit)
confint(fit)
# After interruption:
fit <- resampleflow_resume('my-run', workers=2)
```

Use explicit worker packages and named exports for external dependencies. Avoid mutable globals, external pointers, side effects and nested parallelism. Random streams are assigned by replicate, not worker. Failed attempts are retained. Warnings are recorded. Only percentile intervals are implemented. Stratified samples are concatenated by stratum, not shuffled. No automatic acceleration of arbitrary model code is claimed.

Checkpoints contain the full input data and serialized functions. Never publish them or read untrusted checkpoints. Use a local filesystem. A stale `.running` directory after a crash may be removed manually only after confirming all workers have stopped. Package and R versions are checked; external package versions and external files are not fully fingerprinted. Resume requires the original dependencies. No guarantee of cross-platform bitwise equality.

Before public release: verify name availability, run R CMD check on Windows/Linux/macOS, review security and reproducibility, benchmark against boot and future.apply. No R runtime was available in the creation environment; this release candidate is untested.
