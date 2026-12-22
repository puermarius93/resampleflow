library(resampleflow)

local({

  root <- tempfile("validation-")
  dir.create(root)

  on.exit(unlink(root, recursive = TRUE))

  # 1. Reproducibility and RNG preservation

  set.seed(2026)
  original_seed <- .Random.seed
  original_kind <- RNGkind()

  f <- function(d, i) {
    c(mean = mean(d[i]), sd = sd(d[i]))
  }

  a <- resampleflow(
    1:30, f,
    R = 20L,
    workers = 1L,
    seed = 42L,
    checkpoint = file.path(root, "a")
  )

  stopifnot(
    identical(original_seed, .Random.seed),
    identical(original_kind, RNGkind()),
    a$valid == 20L
  )

  b <- resampleflow(
    1:30, f,
    R = 20L,
    workers = 2L,
    seed = 42L,
    checkpoint = file.path(root, "b")
  )

  stopifnot(identical(a$t, b$t))

  # 2. Stratified resampling

  d <- data.frame(
    value = 1:20,
    group = rep(c("A", "B"), c(8, 12))
  )

  stratified <- resampleflow(
    d,
    function(d, i) {
      c(
        A = sum(d$group[i] == "A"),
        B = sum(d$group[i] == "B")
      )
    },
    R = 10L,
    strata = d$group,
    checkpoint = file.path(root, "stratified")
  )

  stopifnot(
    stratified$valid == 10L,
    all(stratified$t[, "A"] == 8),
    all(stratified$t[, "B"] == 12)
  )

  # 3. Known deterministic statistic

  constant <- resampleflow(
    rep(5, 20),
    function(d, i) mean(d[i]),
    R = 10L,
    checkpoint = file.path(root, "constant")
  )

  stopifnot(
    all(constant$t == 5),
    all(confint(constant) == 5)
  )

  # 4. Percentile confidence intervals

  expected <- t(apply(
    a$t, 2, quantile,
    probs = c(0.025, 0.975)
  ))

  stopifnot(
    isTRUE(all.equal(
      confint(a),
      expected
    ))
  )

  # 5. Error handling

  failed <- resampleflow(
    1:10,
    function(d, i) stop("Intentional error"),
    R = 3L,
    checkpoint = file.path(root, "failed")
  )

  stopifnot(
    failed$completed == 3L,
    failed$failed == 3L,
    failed$valid == 0L,
    inherits(
      try(confint(failed), silent = TRUE),
      "try-error"
    )
  )

  # 6. Warning handling

  warned <- resampleflow(
    1:10,
    function(d, i) {
      warning("Intentional warning")
      mean(d[i])
    },
    R = 3L,
    checkpoint = file.path(root, "warned")
  )

  stopifnot(
    warned$valid == 3L,
    all(lengths(warned$warnings) == 1L)
  )

  # 7. Checkpoint recovery

  unlink(file.path(
    root, "a", "rep_00000005.rds"
  ))

  recovered <- resampleflow_resume(
    file.path(root, "a"),
    workers = 2L
  )

  stopifnot(
    identical(a$t, recovered$t),
    recovered$valid == 20L
  )

  # 8. Invalid statistic output

  invalid <- resampleflow(
    1:10,
    function(d, i) NA_real_,
    R = 3L,
    checkpoint = file.path(root, "invalid")
  )

  stopifnot(invalid$failed == 3L)

  cat("ALL VALIDATION TESTS PASSED\n")
})
