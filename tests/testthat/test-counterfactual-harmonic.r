# Regression tests for Harmonic Counterfactual (nm_harmonic_fit / nm_harmonic_evaluate)

test_that("nm_harmonic_fit fits on finite observed rows only and refuses empty/all-NA", {
  set.seed(0)
  n_hours <- 24L * 180L
  idx <- as.POSIXct("2022-01-01 00:00:00", tz = "UTC") + seq(0, by = 3600, length.out = n_hours)
  hr <- as.POSIXlt(idx)$hour
  profile <- 15.0 * sin(2 * pi * (hr - 8) / 24)
  vals <- 40.0 + profile + stats::rnorm(n_hours, 0, 3.0)
  full_df <- data.frame(date = idx, value = vals)

  gappy_df <- full_df
  # Insert week-long gaps and 10% random missingness.
  for (start in c(24L * 20L, 24L * 80L, 24L * 130L)) {
    gappy_df$value[start:(start + 24L * 7L - 1L)] <- NA_real_
  }
  gappy_df$value[stats::runif(n_hours) < 0.10] <- NA_real_

  mod <- nm_harmonic_counterfactual(n_harmonics = 2L, alpha_ridge = 1.0)
  m_full <- nm_harmonic_fit(mod, full_df)
  m_gap <- nm_harmonic_fit(mod, gappy_df)

  # Training matrices contain strictly finite observations.
  expect_equal(length(m_gap$train_y), sum(is.finite(gappy_df$value)))
  expect_true(all(is.finite(m_gap$train_y)))

  week <- as.POSIXct("2022-07-04 00:00:00", tz = "UTC") + seq(0, by = 3600, length.out = 168L)
  half_range <- function(m) {
    p <- matrix(as.numeric(nm_harmonic_predict(m, week)), nrow = 24L, ncol = 7L)
    hr_mean <- rowMeans(p)
    (max(hr_mean) - min(hr_mean)) / 2.0
  }
  expect_equal(half_range(m_gap), half_range(m_full), tolerance = 0.03)
  expect_equal(m_gap$res_std, m_full$res_std, tolerance = 0.05)

  # All-NA and empty series are refused.
  all_na <- data.frame(date = idx[1:48], value = rep(NA_real_, 48))
  expect_error(nm_harmonic_fit(mod, all_na), "no observed value")
  empty_df <- data.frame(date = idx[0], value = numeric(0))
  expect_error(nm_harmonic_fit(mod, empty_df), "empty")
})

test_that("nm_harmonic_evaluate rejects empty or overlapping windows", {
  idx <- as.POSIXct("2019-01-01 00:00:00", tz = "UTC") + seq(0, by = 3600, length.out = 24L * 150L)
  full <- data.frame(date = idx, value = 20 + 2 * sin(seq_along(idx) / 12))
  mod <- nm_harmonic_counterfactual(n_harmonics = 1L, alpha_ridge = 1.0)

  expect_error(
    nm_harmonic_evaluate(mod, full[0, , drop = FALSE],
      train_end_date = "2019-02-01", intervention_start_date = "2019-03-01"),
    "empty"
  )
  expect_error(
    nm_harmonic_evaluate(mod, full,
      train_end_date = "2018-06-01", intervention_start_date = "2019-03-01"),
    "Empty baseline window"
  )
  boundary <- idx[24L * 60L]
  expect_error(
    nm_harmonic_evaluate(mod, full,
      train_end_date = boundary, intervention_start_date = boundary),
    "strictly after"
  )
  expect_error(
    nm_harmonic_evaluate(mod, full,
      train_end_date = idx[24L * 60L], intervention_start_date = "2025-01-01"),
    "Empty post-intervention window"
  )
})

test_that("nm_harmonic_evaluate clamps validation strictly out-of-sample with warning", {
  set.seed(5)
  idx <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC") + seq(0, by = 3600, length.out = 24L * 90L)
  lt <- as.POSIXlt(idx)
  vals <- 30 + 4 * sin(2 * pi * lt$hour / 24) + stats::rnorm(length(idx), 0, 0.5)
  # Inject a bias strictly in the held-out pre-intervention validation gap.
  train_end <- as.POSIXct("2020-02-15 23:00:00", tz = "UTC")
  interv_start <- as.POSIXct("2020-03-01 00:00:00", tz = "UTC")
  vals[idx > train_end & idx < interv_start] <- vals[idx > train_end & idx < interv_start] - 5.0
  full <- data.frame(date = idx, value = vals)
  mod <- nm_harmonic_counterfactual(n_harmonics = 1L, alpha_ridge = 1.0)

  # Passing val_start_date before train_end_date warns and uses only rows > train_end_date.
  expect_warning(
    ev_early <- nm_harmonic_evaluate(
      mod, full,
      train_end_date = train_end,
      intervention_start_date = interv_start,
      val_start_date = "2020-01-15 00:00:00"
    ),
    "not after train_end_date"
  )
  ev_clean <- nm_harmonic_evaluate(
    mod, full,
    train_end_date = train_end,
    intervention_start_date = interv_start,
    val_start_date = "2020-02-16 00:00:00"
  )
  expect_equal(ev_early$validation_bias_pct, ev_clean$validation_bias_pct, tolerance = 1e-12)
  # Validation bias should reflect the ~5/25 = +20% shift, not be diluted by training rows.
  expect_gt(ev_clean$validation_bias_pct, 15.0)
})

test_that("subunit series relative_impact_pct uses 1e-3 floor and matches net_impact_pct", {
  set.seed(1)
  n_hours <- 24L * 240L
  idx <- as.POSIXct("2019-01-01 00:00:00", tz = "UTC") + seq(0, by = 3600, length.out = n_hours)
  lt <- as.POSIXlt(idx)
  base <- 0.30 +
    0.08 * sin(2 * pi * lt$hour / 24) +
    0.04 * (lt$wday %in% 1:5) +
    stats::rnorm(n_hours, 0, 0.015)
  interv_ts <- as.POSIXct("2019-07-01 00:00:00", tz = "UTC")
  vals <- base * ifelse(idx >= interv_ts, 0.6, 1.0)
  full <- data.frame(date = idx, value = vals)

  mod <- nm_harmonic_counterfactual(n_harmonics = 1L, alpha_ridge = 1.0, include_trend = FALSE)
  res <- nm_harmonic_evaluate(
    mod, full,
    train_end_date = "2019-05-31 23:00:00",
    intervention_start_date = interv_ts,
    val_start_date = "2019-06-01 00:00:00"
  )
  post <- idx >= interv_ts
  mean_rel_pct <- mean(res$relative_impact_pct[post])
  expect_equal(res$summary_metrics$net_impact_pct, -40.0, tolerance = 3.0)
  expect_equal(mean_rel_pct, -40.0, tolerance = 3.0)
  expect_lt(abs(mean_rel_pct - res$summary_metrics$net_impact_pct), 1.5)
  expect_equal(as.data.frame(res)$impact_pct, res$relative_impact_pct)
})

test_that("residual_carryover carries persistent pre-intervention anomaly and reports pre-audit", {
  set.seed(11)
  n_hours <- 24L * 70L
  idx <- as.POSIXct("2021-01-01 00:00:00", tz = "UTC") + seq(0, by = 3600, length.out = n_hours)
  lt <- as.POSIXlt(idx)
  # Strong AR(1) residual anomaly that ends positive right before intervention.
  ar_err <- as.numeric(stats::filter(stats::rnorm(n_hours, 0, 1.0), 0.85, method = "recursive"))
  ar_err[!is.finite(ar_err)] <- 0
  train_end <- as.POSIXct("2021-02-20 23:00:00", tz = "UTC")
  interv_ts <- as.POSIXct("2021-03-01 00:00:00", tz = "UTC")
  # Shift trailing pre-intervention residual clearly upward so carryover_r0 > 0.
  pre_tail <- idx >= (interv_ts - 12 * 3600) & idx < interv_ts
  ar_err[pre_tail] <- abs(ar_err[pre_tail]) + 8.0
  vals <- 30.0 + 3.0 * sin(2 * pi * lt$hour / 24) + ar_err
  full <- data.frame(date = idx, value = vals)
  cov <- data.frame(
    date = idx,
    ws = 4.0 + stats::rnorm(n_hours, 0, 1.0),
    temp = 10.0 + 5.0 * sin(2 * pi * lt$hour / 24)
  )

  mod <- nm_harmonic_counterfactual(n_harmonics = 1L, alpha_ridge = 1.0)
  res_base <- nm_harmonic_evaluate(
    mod, full,
    train_end_date = train_end,
    intervention_start_date = interv_ts,
    covariates = cov,
    residual_carryover = FALSE
  )
  res_co <- nm_harmonic_evaluate(
    mod, full,
    train_end_date = train_end,
    intervention_start_date = interv_ts,
    covariates = cov,
    residual_carryover = TRUE,
    carryover_min_phi = 0.2,
    carryover_window = 6L
  )

  # Pre-audit metrics are populated when covariates are supplied.
  expect_true(is.finite(res_base$summary_metrics$pre_rc_score_linear))
  expect_true(is.finite(res_base$summary_metrics$pre_rho_lb_raw))

  # Carryover summary fields and BAU shift.
  expect_true(isTRUE(res_co$summary_metrics$residual_carryover_applied))
  expect_gt(res_co$summary_metrics$pre_residual_phi1, 0.2)
  expect_gt(res_co$summary_metrics$carryover_initial_residual, 0)
  post_idx <- which(idx >= interv_ts)
  expect_gt(res_co$counterfactual_bau[post_idx[1]], res_base$counterfactual_bau[post_idx[1]])
  # Carryover decays exponentially over post-intervention horizon.
  diff_start <- res_co$counterfactual_bau[post_idx[1]] - res_base$counterfactual_bau[post_idx[1]]
  diff_later <- res_co$counterfactual_bau[post_idx[25]] - res_base$counterfactual_bau[post_idx[25]]
  expect_gt(diff_start, diff_later)
})
