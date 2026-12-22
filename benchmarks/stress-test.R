library(resampleflow)

cat("Installed version:",
    as.character(packageVersion("resampleflow")), "\n")

required <- c(
  "resampleflow",
  "resampleflow_resume",
  "resampleflow_status",
  "resampleflow_benchmark",
  "resampleflow_plan",
  "resampleflow_validate",
  "resampleflow_recover"
)

available <- getNamespaceExports("resampleflow")

print(data.frame(
  Function = required,
  Exported = required %in% available
))

stopifnot(all(required %in% available))

local({

  root <- tempfile("rf-stress-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE))

  results <- data.frame(
    Test = character(),
    Passed = logical(),
    Details = character()
  )

  test <- function(name, expr) {

    ans <- tryCatch(
      {
        details <- force(expr)
        list(passed = TRUE, details = as.character(details))
      },
      error = function(e) {
        list(passed = FALSE, details = conditionMessage(e))
      }
    )

    results <<- rbind(
      results,
      data.frame(
        Test = name,
        Passed = ans$passed,
        Details = ans$details
      )
    )

    write.csv(
      results,
      "stress-test-results.csv",
      row.names = FALSE
    )

    print(tail(results, 1))
  }

  set.seed(2026)

  n <- 10000L
  B <- 200L

  d <- data.frame(
    x = rnorm(n),
    z = rnorm(n)
  )

  d$y <- rbinom(
    n, 1,
    plogis(-0.5 + d$x - 0.3*d$z)
  )

  statistic <- function(d, i) {
    coef(glm(
      y ~ x + z,
      data = d[i, ],
      family = binomial()
    ))
  }

  # 1. Parallel reproducibility

  test("Parallel reproducibility", {

    a <- resampleflow(
      d, statistic, R = B,
      workers = 1L, seed = 42L,
      checkpoint = file.path(root, "a")
    )

    b <- resampleflow(
      d, statistic, R = B,
      workers = 2L, seed = 42L,
      checkpoint = file.path(root, "b")
    )

    stopifnot(
      a$valid == B,
      b$valid == B,
      identical(a$t, b$t)
    )

    "Identical bootstrap estimates"
  })

  # 2. Numerical equivalence

  test("Numerical equivalence", {

    v <- resampleflow_validate(
      1:1000,
      reference = function(d, i) mean(d[i]),
      candidate = function(d, i) {
        sum(d[i]) / length(i)
      },
      R = 50L,
      atol = 1e-10,
      rtol = 1e-8
    )

    stopifnot(isTRUE(v$passed))

    paste("Maximum difference:", max(v$max_difference))
  })

  # 3. Detect incompatible algorithms

  test("Numerical discrepancy detection", {

    v <- resampleflow_validate(
      1:1000,
      reference = function(d, i) mean(d[i]),
      candidate = function(d, i) mean(d[i]) + 0.1,
      R = 20L,
      atol = 1e-10,
      rtol = 1e-8
    )

    stopifnot(
      !v$passed,
      length(v$discordant_replicates) == 20L
    )

    "All deliberate discrepancies detected"
  })

  # 4. Autotuning

  test("Automatic worker selection", {

    plan <- resampleflow_plan(
      d, statistic,
      R = B,
      candidates = c(1L, 2L),
      pilot = 12L,
      reserve_mb = 256
    )

    stopifnot(
      plan$workers %in% c(1L, 2L),
      is.finite(plan$projected_seconds),
      plan$projected_seconds > 0
    )

    selected <- plan$benchmark[
      plan$benchmark$workers == plan$workers, ]

    stopifnot(isTRUE(selected$feasible))

    print(plan$benchmark)

    paste("Selected workers:", plan$workers)
  })

  # 5. Memory budget rejection

  test("Insufficient memory budget", {

    attempt <- try(
      resampleflow_plan(
        d, statistic,
        R = 20L,
        candidates = 1L,
        memory_mb = 100,
        reserve_mb = 99
      ),
      silent = TRUE
    )

    stopifnot(
      inherits(attempt, "try-error"),
      grepl("Memory budget excludes", as.character(attempt))
    )

    "Unsafe estimated configuration rejected"
  })

  # 6. Independent runtime prediction

  test("Runtime prediction", {

    plan <- resampleflow_plan(
      d, statistic,
      R = B,
      candidates = c(1L, 2L),
      pilot = 20L,
      reserve_mb = 256
    )

    elapsed <- system.time({

      fit <- resampleflow(
        d, statistic,
        R = B,
        workers = plan$workers,
        seed = 987L,
        checkpoint = file.path(root, "prediction")
      )

    })[["elapsed"]]

    predicted <- plan$projected_seconds

    error_pct <- 100 *
      abs(predicted - elapsed) / elapsed

    stopifnot(
      fit$valid == B,
      is.finite(error_pct),
      error_pct <= 30
    )

    sprintf(
      "Predicted %.2fs; observed %.2fs; error %.1f%%",
      predicted, elapsed, error_pct
    )
  })

  # 7. Checkpoint recovery

  test("Checkpoint recovery", {

    path <- file.path(root, "recovery")

    original <- resampleflow(
      d, statistic,
      R = 50L,
      workers = 2L,
      seed = 42L,
      checkpoint = path
    )

    missing <- c(3L, 12L, 25L, 49L)

    unlink(file.path(
      path,
      sprintf("rep_%08d.rds", missing)
    ))

    status <- resampleflow_status(path)

    stopifnot(status$completed == 46L)

    recovered <- resampleflow_recover(
      checkpoint = path,
      workers = 1L
    )

    stopifnot(
      recovered$valid == 50L,
      identical(original$t, recovered$t)
    )

    "Four missing replicates recovered exactly"
  })

  # 8. Corrupted checkpoint detection

  test("Corrupted checkpoint detection", {

    path <- file.path(root, "corruption")

    resampleflow(
      1:100,
      function(d, i) mean(d[i]),
      R = 10L,
      checkpoint = path
    )

    f <- file.path(path, "rep_00000003.rds")

    x <- readRDS(f)
    x$signature <- "invalid-signature"
    saveRDS(x, f)

    attempt <- try(
      resampleflow_recover(path),
      silent = TRUE
    )

    stopifnot(
      inherits(attempt, "try-error"),
      grepl("Invalid checkpoint", as.character(attempt))
    )

    "Invalid checkpoint correctly rejected"
  })

  print(results)

  if (!all(results$Passed)) {
    stop("One or more validation criteria failed")
  }

  cat("\nALL EXTENDED TESTS PASSED\n")

})
# Revalidate after complete source integration
