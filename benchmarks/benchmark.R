library(resampleflow)
library(boot)
library(future.apply)

set.seed(2026)

n <- 5000L
B <- 100L

d <- data.frame(
  x1 = rnorm(n),
  x2 = rnorm(n),
  x3 = rnorm(n)
)

d$y <- rbinom(
  n, 1,
  plogis(-0.5 + d$x1 - 0.3*d$x2)
)

statistic <- function(d, i) {
  coef(glm(
    y ~ x1 + x2 + x3,
    data = d[i, ],
    family = binomial()
  ))
}

results <- list()

record <- function(engine, workers, elapsed, valid, trial) {
  data.frame(
    Engine = engine,
    Workers = workers,
    Seconds = unname(elapsed),
    Valid = valid,
    Replicates = B,
    Trial = trial
  )
}

for (trial in 1:3) {

  for (w in c(1L, 2L)) {

    # resampleflow

    path <- tempfile("rf-benchmark-")

    tm <- system.time({
      fit <- resampleflow(
        d, statistic,
        R = B,
        workers = w,
        seed = 123L,
        checkpoint = path
      )
    })

    results[[length(results) + 1L]] <- record(
      "resampleflow", w, tm["elapsed"],
      fit$valid, trial
    )

    unlink(path, recursive = TRUE)

    # boot

    set.seed(123)

    tm <- system.time({
      fit_boot <- boot::boot(
        d, statistic,
        R = B,
        parallel = if (w == 1L) "no" else "snow",
        ncpus = w
      )
    })

    results[[length(results) + 1L]] <- record(
      "boot", w, tm["elapsed"],
      sum(apply(is.finite(fit_boot$t), 1, all)),
      trial
    )

    # future.apply

    tm <- system.time({

      if (w == 1L) {
        future::plan(future::sequential)
      } else {
        future::plan(
          future::multisession,
          workers = w
        )
      }

      fit_future <- future.apply::future_lapply(
        seq_len(B),
        function(j) {
          i <- sample.int(n, n, replace = TRUE)
          statistic(d, i)
        },
        future.seed = 123L
      )

      future::plan(future::sequential)
    })

    results[[length(results) + 1L]] <- record(
      "future.apply", w, tm["elapsed"],
      sum(vapply(
        fit_future,
        function(x) all(is.finite(x)),
        logical(1)
      )),
      trial
    )
  }
}

results <- do.call(rbind, results)

results$Replicates_per_second <-
  results$Valid / results$Seconds

print(results)

summary <- aggregate(
  Seconds ~ Engine + Workers,
  data = results,
  FUN = median
)

print(summary)

write.csv(
  results,
  "benchmark-results.csv",
  row.names = FALSE
)
