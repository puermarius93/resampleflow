
# Conservative, opt-in resource planning.
# Sampled RSS includes shared pages and is not a true peak.

resampleflow_plan <- function(
    data, statistic, R = 1000L,
    candidates = c(1L, 2L, 4L),
    pilot = 12L, seed = 123L,
    memory_mb = NULL, reserve_mb = 512,
    strata = NULL, packages = character(),
    exports = list()) {

  stopifnot(
    is.function(statistic),
    length(R) == 1L,
    is.finite(R),
    R >= 1,
    R == as.integer(R),
    length(pilot) == 1L,
    is.finite(pilot),
    pilot >= 2,
    pilot == as.integer(pilot),
    all(is.finite(candidates)),
    all(candidates >= 1),
    all(candidates == as.integer(candidates)),
    length(reserve_mb) == 1L,
    is.finite(reserve_mb),
    reserve_mb >= 0
  )

  cap <- as.integer(parallelly::availableCores())

  candidates <- sort(unique(
    candidates[
      candidates <= cap &
      candidates <= pilot &
      candidates <= R
    ]
  ))

  if (!length(candidates)) {
    stop("No eligible worker counts")
  }

  if (is.null(memory_mb)) {
    memory_mb <- as.numeric(
      ps::ps_system_memory()[["avail"]]
    ) / 1024^2

    if (length(memory_mb) != 1L ||
        !is.finite(memory_mb)) {
      stop("Cannot determine available system memory")
    }
  }

  stopifnot(
    length(memory_mb) == 1L,
    is.finite(memory_mb),
    memory_mb > reserve_mb
  )

  proxy <- as.numeric(
    utils::object.size(list(data, statistic, exports))
  ) / 1024^2

  budget <- memory_mb - reserve_mb
  rows <- list()

  for (w in candidates) {

    if (w * (proxy + 128) > budget) next

    p <- tempfile("rf-pilot-")
    on.exit(unlink(p, recursive = TRUE), add = TRUE)

    tm <- system.time(
      x <- resampleflow(
        data, statistic,
        R = pilot,
        workers = w,
        seed = seed,
        strata = strata,
        checkpoint = p,
        packages = packages,
        exports = exports
      )
    )

    rss <- x$worker_peak_mb
    rss <- rss[is.finite(rss)]

    peak <- if (length(rss)) max(rss) else NA_real_

    estimate <- w * peak * 1.5
    elapsed <- unname(tm["elapsed"])

    rows[[length(rows) + 1L]] <- data.frame(
      workers = w,
      seconds = elapsed,
      valid = x$valid,
      worker_peak_mb = peak,
      estimated_mb = estimate,
      feasible = x$valid == pilot &&
        is.finite(estimate) &&
        estimate <= budget,
      projected_seconds = elapsed * R / pilot
    )

    if (!is.finite(estimate) || estimate > budget) {
      break
    }
  }

  if (!length(rows)) {
    stop("Memory budget excludes all candidates")
  }

  tab <- do.call(rbind, rows)
  good <- which(tab$feasible)

  if (!length(good)) {
    stop("No successful configuration within estimated budget")
  }

  best <- good[which.min(tab$projected_seconds[good])]

  list(
    workers = tab$workers[best],
    projected_seconds = tab$projected_seconds[best],
    benchmark = tab,
    budget_mb = budget,
    pilot = pilot,
    R = R,
    caveat = paste(
      "Pilot extrapolation includes startup;",
      "sampled RSS is not a hard memory limit."
    )
  )
}


# Compare algorithms using identical bootstrap random streams.

resampleflow_validate <- function(
    data, reference, candidate,
    R = 20L, seed = 123L,
    workers = 1L,
    atol = 1e-8, rtol = 1e-6,
    strata = NULL,
    packages = character(),
    exports = list()) {

  stopifnot(
    is.function(reference),
    is.function(candidate),
    length(atol) == 1L,
    length(rtol) == 1L,
    is.finite(atol),
    is.finite(rtol),
    atol >= 0,
    rtol >= 0
  )

  a <- tempfile("rf-reference-")
  b <- tempfile("rf-candidate-")

  on.exit(unlink(c(a, b), recursive = TRUE))

  run <- function(f, p) {

    tm <- system.time(
      x <- resampleflow(
        data, f,
        R = R,
        seed = seed,
        workers = workers,
        strata = strata,
        packages = packages,
        exports = exports,
        checkpoint = p
      )
    )

    list(
      result = x,
      seconds = unname(tm["elapsed"])
    )
  }

  x <- run(reference, a)
  y <- run(candidate, b)

  u <- x$result$t
  v <- y$result$t

  comparable <-
    x$result$valid == R &&
    y$result$valid == R &&
    identical(dim(u), dim(v)) &&
    identical(colnames(u), colnames(v))

  delta <- NULL
  max_difference <- NULL
  discordant_replicates <- NULL
  discordant_statistics <- NULL
  n_discordant <- NA_integer_
  passed <- FALSE

  if (comparable) {

    delta <- abs(u - v)
    tolerance <- atol + rtol * abs(u)

    discordant <- !is.finite(delta) |
      delta > tolerance

    discordant_replicates <- which(
      rowSums(discordant) > 0L
    )

    discordant_statistics <- which(
      colSums(discordant) > 0L
    )

    n_discordant <- length(discordant_replicates)
    max_difference <- apply(delta, 2L, max)

    passed <- n_discordant == 0L
  }

  list(
    passed = passed,
    comparable = comparable,
    max_difference = max_difference,
    discordant_replicates = discordant_replicates,
    discordant_statistics = discordant_statistics,
    n_discordant = n_discordant,
    reference_valid = x$result$valid,
    candidate_valid = y$result$valid,
    reference_seconds = x$seconds,
    candidate_seconds = y$seconds,
    reference_warnings = x$result$warnings,
    candidate_warnings = y$result$warnings
  )
}

