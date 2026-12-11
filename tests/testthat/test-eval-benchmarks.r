# Synthetic ground-truth benchmarks (F1-F6): nm_make_synthetic_benchmark,
# nm_benchmark_interaction_diagnostics and nm_evaluate_benchmark. The
# generators follow normet-py's eval/benchmarks.py. R's RNG is not numpy's,
# so random tests assert structure, exact-truth identities and
# reproducibility, while deterministic tests pin formulas to normet-py.

families <- c(
  "F1_additive", "F2_multiplicative", "F3_titration", "F4_nonstationary",
  "F5_transport", "F6_interaction_dial"
)

test_that("every family has the documented structure and perfect truth recovers", {
  for (fam in families) {
    bm <- nm_make_synthetic_benchmark(fam, n_days = 45, seed = 7)
    expect_s3_class(bm, "nm_synthetic_benchmark")
    expect_equal(nrow(bm$df), 45 * 24)
    expect_equal(nrow(bm$truth), 45 * 24)
    expect_identical(bm$family, fam)
    expect_identical(bm$target, if (fam == "F3_titration") "O3" else "value")
    expect_true("emission_true" %in% names(bm$truth))
    expect_true("weather_true" %in% names(bm$truth))
    expect_true(any(bm$truth$event_mask))
    expect_false(all(bm$truth$event_mask))
    # Defaults for 45 days: start on day 22, duration min(14, max(2, 7)) = 7.
    expect_equal(bm$event_start, as.POSIXct("2023-01-23", tz = "UTC"))
    expect_equal(bm$event_end, as.POSIXct("2023-01-30", tz = "UTC"))
    expect_equal(sum(bm$truth$event_mask), 7 * 24)
    expect_equal(bm$metadata$n_days, 45L)
    expect_equal(bm$metadata$seed, 7L)

    perfect <- data.frame(normalised = bm$truth$emission_true, date = bm$truth$date)
    scores <- nm_evaluate_benchmark(bm, perfect)
    expect_identical(
      names(scores),
      c("nrmse_pct", "bias_pct", "event_recovery_pct", "absorption_pct",
        "wrf_linear", "pearson_r", "cf_r2", "factual_copy_r2")
    )
    expect_lt(scores$nrmse_pct, 1e-8)
    expect_lt(abs(scores$bias_pct), 1e-8)
    expect_equal(scores$event_recovery_pct, 100, tolerance = 1e-6)
    expect_equal(scores$absorption_pct, 0, tolerance = 1e-6)
    expect_equal(scores$pearson_r, 1, tolerance = 1e-6)
    expect_equal(scores$cf_r2, 1, tolerance = 1e-6)
    expect_lt(scores$factual_copy_r2, 1)
    # The weather covariates explain the observation error, not the estimate's.
    expect_equal(scores$wrf_linear, 1, tolerance = 1e-8)
  }
})

test_that("a fixed seed reproduces the benchmark and the caller's RNG survives", {
  a <- nm_make_synthetic_benchmark("F1_additive", n_days = 30, seed = 11)
  b <- nm_make_synthetic_benchmark("F1_additive", n_days = 30, seed = 11)
  expect_identical(a$df, b$df)
  expect_identical(a$truth, b$truth)
  c <- nm_make_synthetic_benchmark("F1_additive", n_days = 30, seed = 12)
  expect_false(isTRUE(all.equal(a$df$value, c$df$value)))
  # The generator seeds itself and restores the global stream on exit.
  set.seed(99)
  before <- stats::runif(1)
  set.seed(99)
  invisible(nm_make_synthetic_benchmark("F1_additive", n_days = 7, seed = 3))
  after <- stats::runif(1)
  expect_equal(after, before)
})

test_that("F1 and F4 are emission plus a zero-mean additive weather anomaly", {
  for (fam in c("F1_additive", "F4_nonstationary")) {
    bm <- nm_make_synthetic_benchmark(fam, n_days = 20, seed = 3, noise_sd = 0)
    expect_equal(mean(bm$truth$weather_true), 0, tolerance = 1e-12)
    expect_equal(bm$df$value, pmax(0.5, bm$truth$emission_true + bm$truth$weather_true),
                 tolerance = 1e-12)
    expect_equal(bm$df$value, bm$truth$observed, tolerance = 1e-12)
    expect_equal(bm$truth$emission_true, bm$truth$baseline_true * ifelse(
      bm$truth$event_mask, 0.7, 1
    ), tolerance = 1e-12)
  }
})

test_that("F4's piecewise trend break follows the documented slopes", {
  n_days <- 200
  trend_pct <- -20
  bm <- nm_make_synthetic_benchmark("F4_nonstationary", n_days = n_days,
                                     trend_pct_per_year = trend_pct, seed = 8,
                                     noise_sd = 0)
  doy <- bm$df$day_julian
  hr <- bm$df$hour
  dw <- bm$df$weekday - 1
  t_yr <- as.numeric(difftime(bm$df$date, bm$df$date[1], units = "days")) / 365.25
  diurnal <- 5 * sin(2 * pi * (hr - 6) / 24) - 3 * cos(4 * pi * hr / 24)
  weekly <- ifelse(dw < 5, 2.5, -4.5)
  seasonal <- 4 * cos(2 * pi * (doy - 15) / 365.25)
  # slope 1 before the midpoint, then the slope is reversed and doubled.
  mid <- 0.5 * n_days / 365.25
  slope_1 <- trend_pct / 100
  trend_factor <- ifelse(
    t_yr <= mid, 1 + slope_1 * t_yr, 1 + slope_1 * mid - 2 * slope_1 * (t_yr - mid)
  )
  expected <- pmax(5, (42 + (1 + 0.35 * t_yr) * seasonal + diurnal + weekly) * trend_factor)
  expect_equal(bm$truth$baseline_true, expected, tolerance = 1e-12)
  # The reversed slope outlasts the decline: the trend factor rises above
  # its midpoint value by the end of the record.
  expect_gt(trend_factor[length(trend_factor)], trend_factor[max(which(t_yr <= mid))])
})

test_that("the meteorological block is shared across families for one seed", {
  # Every family draws the same synoptic meteorology first, so a fixed seed
  # gives identical weather columns and weather truth across mechanisms.
  f1 <- nm_make_synthetic_benchmark("F1_additive", n_days = 30, seed = 8)
  f4 <- nm_make_synthetic_benchmark("F4_nonstationary", n_days = 30, seed = 8)
  met_cols <- c("ws", "wd", "t2m", "rh", "blh", "ssrd", "sp", "tp")
  expect_identical(f1$df[, met_cols], f4$df[, met_cols])
  expect_identical(f1$truth$weather_true, f4$truth$weather_true)
})

test_that("F2 is a unit-mean multiplicative dilution of the emission", {
  bm <- nm_make_synthetic_benchmark("F2_multiplicative", n_days = 20, seed = 5, noise_sd = 0)
  expect_equal(mean(1 + bm$truth$weather_true / bm$truth$emission_true), 1,
               tolerance = 1e-12)
  # With no noise, observed = emission + weather_true exactly (the dilution
  # factor is folded into the weather term).
  expect_equal(bm$df$value, bm$truth$emission_true + bm$truth$weather_true,
               tolerance = 1e-12)
})

test_that("F3 conserves Ox/NOx and its truth is the noise-free pool expectation", {
  quiet <- nm_make_synthetic_benchmark("F3_titration", n_days = 20, noise_sd = 0, seed = 5)
  noisy <- nm_make_synthetic_benchmark("F3_titration", n_days = 20, noise_sd = 4, seed = 5)
  # `noise_sd` reaches F3 (the old Python branch hard-coded a 0.5 ppb noise)...
  expect_false(isTRUE(all.equal(quiet$df$O3, noisy$df$O3)))
  # ...but the truth is the estimator's estimand, unchanged by observation noise.
  expect_equal(quiet$truth$emission_true, noisy$truth$emission_true, tolerance = 1e-12)
  # The species truth columns are the estimator's own target set.
  expect_true(all(c(
    "O3_true_deweathered", "NO2_true_deweathered", "NO_true_deweathered",
    "Ox_true_deweathered", "NOx_true_deweathered"
  ) %in% names(quiet$truth)))
  for (bm in list(quiet, noisy)) {
    # Noise enters the conserved totals, so the species still add up exactly.
    ox_rebuilt <- bm$df$O3 / 48.0000 + bm$df$NO2 / 46.0055
    expect_equal(ox_rebuilt, bm$df$Ox / 48.0000, tolerance = 1e-9)
    nox_rebuilt <- bm$df$NO / 30.0061 + bm$df$NO2 / 46.0055
    expect_equal(nox_rebuilt, bm$df$NOx / 46.0055, tolerance = 1e-9)
    expect_true(all(bm$df$O3 >= 0) && all(bm$df$NO2 >= 0) && all(bm$df$NO >= 0))
    # The target column aliases the O3 series, as in Python.
    expect_equal(bm$df$value, bm$df$O3, tolerance = 0)
  }
  # A species-specific truth column can be scored directly.
  perfect <- data.frame(normalised = quiet$truth$O3_true_deweathered, date = quiet$truth$date)
  s <- nm_evaluate_benchmark(quiet, perfect, target_truth_col = "O3_true_deweathered")
  expect_lt(s$nrmse_pct, 1e-8)
  expect_equal(s$pearson_r, 1, tolerance = 1e-6)
})

test_that("F5 adds an intermittent, zero-mean upwind transport plume", {
  bm <- nm_make_synthetic_benchmark("F5_transport", n_days = 30, seed = 9, noise_sd = 0)
  expect_true("traj_footprint_upwind" %in% names(bm$df))
  expect_true("traj_footprint_upwind" %in% bm$met_covariates)
  expect_true("transport_true" %in% names(bm$truth))
  expect_equal(mean(bm$truth$transport_true), 0, tolerance = 1e-12)
  expect_true(all(bm$df$traj_footprint_upwind >= 0 & bm$df$traj_footprint_upwind <= 2.5))
  expect_gt(stats::sd(bm$df$traj_footprint_upwind), 0.1)
  # The plume is part of the weather truth: observed = emission + weather, no noise.
  expect_equal(bm$df$value, pmax(0.5, bm$truth$emission_true + bm$truth$weather_true),
               tolerance = 1e-12)
})

test_that("the step event defaults and the custom window are honoured", {
  bm <- nm_make_synthetic_benchmark("F1_additive", n_days = 180, seed = 1)
  expect_equal(sum(bm$truth$event_mask), 14 * 24)
  expect_equal(
    as.numeric(difftime(bm$event_start, as.POSIXct("2023-01-01", tz = "UTC"), units = "days")),
    90
  )
  moved <- nm_make_synthetic_benchmark(
    "F1_additive", n_days = 60, event_start_day = 10, event_duration_days = 5,
    event_reduction_pct = -50, seed = 1
  )
  expect_equal(sum(moved$truth$event_mask), 5 * 24)
  expect_equal(moved$event_start, as.POSIXct("2023-01-11", tz = "UTC"))
  inside <- moved$truth$event_mask
  expect_equal(moved$truth$emission_true[inside], 0.5 * moved$truth$baseline_true[inside],
               tolerance = 1e-12)
  expect_equal(moved$truth$emission_true[!inside], moved$truth$baseline_true[!inside],
               tolerance = 1e-12)
})

test_that("the frame carries the Python column set and calendar fields", {
  bm <- nm_make_synthetic_benchmark("F1_additive", n_days = 10, seed = 3)
  expect_true(all(c(
    "date", "ws", "wd", "t2m", "rh", "blh", "ssrd", "sp", "tp",
    "date_unix", "day_julian", "weekday", "hour", "value"
  ) %in% names(bm$df)))
  expect_identical(
    bm$covariates,
    c(bm$met_covariates, "date_unix", "day_julian", "weekday", "hour")
  )
  expect_equal(format(bm$df$date[1], "%Y-%m-%d %H:%M", tz = "UTC"), "2023-01-01 00:00")
  expect_equal(bm$df$hour[1:3], c(0L, 1L, 2L))
  # 2023-01-01 is a Sunday; Python's dayofweek is Monday = 0, so weekday = 7.
  expect_equal(bm$df$weekday[1], 7L)
  expect_equal(bm$df$day_julian[1], 1L)
  expect_equal(bm$df$date_unix[2] - bm$df$date_unix[1], 3600)
  # The meteorology stays inside its physical bounds.
  expect_true(all(bm$df$ws >= 0.4 & bm$df$ws <= 18))
  expect_true(all(bm$df$rh >= 18 & bm$df$rh <= 98))
  expect_true(all(bm$df$blh >= 80 & bm$df$blh <= 2400))
  expect_true(all(bm$df$ssrd >= 0 & bm$df$ssrd <= 950))
  expect_true(all(bm$df$tp >= 0))
  expect_true(all(bm$df$wd >= 0 & bm$df$wd < 360))
  expect_true(all(bm$truth$baseline_true >= 5))
  # The hourly grid is UTC, so it never skips or repeats a spring-forward hour.
  expect_equal(as.numeric(difftime(bm$df$date[12], bm$df$date[11], units = "hours")), 1)

  daily <- nm_make_synthetic_benchmark("F1_additive", n_days = 30, freq = "D", seed = 2)
  expect_equal(nrow(daily$df), 30)
  expect_true(all(daily$df$hour == 0L))
  expect_equal(as.numeric(difftime(daily$df$date[2], daily$df$date[1], units = "hours")), 24)
})

test_that("the scorer reports bias, event recovery and absorption", {
  bm <- nm_make_synthetic_benchmark("F1_additive", n_days = 60, seed = 4)
  doubled <- data.frame(normalised = 2 * bm$truth$emission_true, date = bm$truth$date)
  s <- nm_evaluate_benchmark(bm, doubled)
  expect_equal(s$bias_pct, 100, tolerance = 1e-8)
  expect_gt(s$nrmse_pct, 50)
  # A flat estimate carries none of the event: 0% recovered, 100% absorbed.
  flat <- data.frame(
    normalised = rep(mean(bm$truth$emission_true), nrow(bm$truth)),
    date = bm$truth$date
  )
  sf <- nm_evaluate_benchmark(bm, flat)
  expect_true(is.nan(sf$pearson_r))
  expect_equal(sf$event_recovery_pct, 0, tolerance = 1e-8)
  expect_equal(sf$absorption_pct, 100, tolerance = 1e-8)
  # No event in the record leaves the event scores unidentified.
  no_event <- nm_make_synthetic_benchmark("F1_additive", n_days = 30,
                                           event_start_day = 50, seed = 4)
  sn <- nm_evaluate_benchmark(
    no_event, data.frame(normalised = no_event$truth$emission_true, date = no_event$truth$date)
  )
  expect_true(is.nan(sn$event_recovery_pct))
  expect_true(is.nan(sn$absorption_pct))
})

test_that("the scorer aligns by date and rejects bad input", {
  bm <- nm_make_synthetic_benchmark("F1_additive", n_days = 20, seed = 6)
  # A row-aligned frame without a date column is accepted at the same length.
  perfect <- data.frame(normalised = bm$truth$emission_true)
  expect_lt(nm_evaluate_benchmark(bm, perfect)$nrmse_pct, 1e-8)
  # A numeric vector is row-aligned too.
  expect_lt(nm_evaluate_benchmark(bm, bm$truth$emission_true)$nrmse_pct, 1e-8)
  # A shortened result still scores its overlapping timestamps.
  half <- data.frame(normalised = bm$truth$emission_true[1:100], date = bm$truth$date[1:100])
  expect_lt(nm_evaluate_benchmark(bm, half)$nrmse_pct, 1e-8)
  # Character dates are parsed as UTC.
  chr <- data.frame(
    normalised = bm$truth$emission_true,
    date = format(bm$truth$date, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  )
  expect_lt(nm_evaluate_benchmark(bm, chr)$nrmse_pct, 1e-8)
  expect_error(nm_evaluate_benchmark(bm, data.frame(other = 1)), "Column 'normalised'")
  expect_error(nm_evaluate_benchmark(bm, perfect, target_truth_col = "nope"), "nope")
  expect_error(
    nm_evaluate_benchmark(bm, data.frame(normalised = 1, date = "2030-01-01 00:00:00")),
    "no overlapping timestamps"
  )
  expect_error(nm_make_synthetic_benchmark("nope"), "Unknown family")
  expect_error(nm_make_synthetic_benchmark("F1_additive", n_days = 6), ">= 7")
  expect_error(nm_make_synthetic_benchmark("F1_additive", freq = "monthly"), "freq")
})

test_that("the shorthand family names map onto the F1-F6 mechanisms", {
  aliases <- c(
    additive = "F1_additive", multiplicative = "F2_multiplicative",
    ox_nox = "F3_titration", trend_break = "F4_nonstationary",
    transport = "F5_transport", interaction_dial = "F6_interaction_dial"
  )
  for (alias in names(aliases)) {
    bm <- nm_make_synthetic_benchmark(alias, n_days = 7, seed = 1)
    expect_identical(bm$family, unname(aliases[alias]))
  }
})

test_that("general sub-daily freq strings honour t_end = t0 + n_days - step", {
  bm_6h <- nm_make_synthetic_benchmark("F1_additive", n_days = 10, freq = "6h", seed = 5)
  expect_equal(nrow(bm_6h$df), 40L)
  expect_equal(nrow(bm_6h$truth), 40L)
  expect_equal(format(bm_6h$df$date[1L], "%Y-%m-%d %H:%M", tz = "UTC"), "2023-01-01 00:00")
  expect_equal(format(bm_6h$df$date[40L], "%Y-%m-%d %H:%M", tz = "UTC"), "2023-01-10 18:00")
  expect_equal(as.numeric(difftime(bm_6h$df$date[2L], bm_6h$df$date[1L], units = "hours")), 6)

  bm_3h <- nm_make_synthetic_benchmark("F1_additive", n_days = 10, freq = "3h", seed = 5)
  expect_equal(nrow(bm_3h$df), 80L)
  expect_equal(format(bm_3h$df$date[80L], "%Y-%m-%d %H:%M", tz = "UTC"), "2023-01-10 21:00")

  bm_30m <- nm_make_synthetic_benchmark("F1_additive", n_days = 10, freq = "30min", seed = 5)
  expect_equal(nrow(bm_30m$df), 480L)
  expect_equal(format(bm_30m$df$date[480L], "%Y-%m-%d %H:%M", tz = "UTC"), "2023-01-10 23:30")

  bm_1h <- nm_make_synthetic_benchmark("F1_additive", n_days = 10, freq = "1h", seed = 5)
  expect_equal(nrow(bm_1h$df), 240L)

  expect_error(nm_make_synthetic_benchmark("F1_additive", n_days = 10, freq = "0h"), "freq")
  expect_error(nm_make_synthetic_benchmark("F1_additive", n_days = 10, freq = "bad"), "freq")
})

test_that("F6_interaction_dial varies interaction rho monotonically and supports floor clipping", {
  bm_0 <- nm_make_synthetic_benchmark(
    "F6_interaction_dial", n_days = 45, noise_sd = 0.8, seed = 21, interaction_lambda = 0.0
  )
  bm_half <- nm_make_synthetic_benchmark(
    "F6_interaction_dial", n_days = 45, noise_sd = 0.8, seed = 21, interaction_lambda = 0.5
  )
  bm_1 <- nm_make_synthetic_benchmark(
    "F6_interaction_dial", n_days = 45, noise_sd = 0.8, seed = 21, interaction_lambda = 1.0
  )
  bm_clip <- nm_make_synthetic_benchmark(
    "F6_interaction_dial", n_days = 45, noise_sd = 0.8, seed = 21,
    interaction_lambda = 1.0, floor_clip_quantile = 0.20
  )

  expect_equal(bm_0$metadata$interaction_lambda, 0.0)
  expect_equal(bm_clip$metadata$floor_clip_quantile, 0.20)
  expect_gt(bm_clip$metadata$floor_value, 0.5)
  expect_true(all(bm_clip$df$value >= bm_clip$metadata$floor_value - 1e-12))

  d_0 <- nm_benchmark_interaction_diagnostics(bm_0, n_draws = 128, seed = 0)
  d_half <- nm_benchmark_interaction_diagnostics(bm_half, n_draws = 128, seed = 0)
  d_1 <- nm_benchmark_interaction_diagnostics(bm_1, n_draws = 128, seed = 0)
  d_clip <- nm_benchmark_interaction_diagnostics(bm_clip, n_draws = 128, seed = 0)

  expected_diag_keys <- c(
    "family", "rho_raw", "rho_log", "oracle_no_outcome_r2", "factual_copy_r2",
    "ideal_residual_r2_raw", "ideal_residual_r2_log", "floor_saturation_rate"
  )
  expect_identical(names(d_0), expected_diag_keys)
  expect_lt(d_0$rho_raw, 0.01)
  expect_gt(d_half$rho_raw, d_0$rho_raw)
  expect_gt(d_1$rho_raw, d_half$rho_raw)
  expect_gt(d_1$rho_raw, d_0$rho_raw + 0.05)
  expect_gte(d_clip$floor_saturation_rate, 0.18)
  expect_gt(d_0$ideal_residual_r2_raw, d_0$factual_copy_r2)

  # F3 titration and F5 transport also run cleanly through interaction diagnostics.
  bm_f3 <- nm_make_synthetic_benchmark("F3_titration", n_days = 20, seed = 5)
  d_f3 <- nm_benchmark_interaction_diagnostics(bm_f3, n_draws = 64, seed = 0)
  expect_identical(d_f3$family, "F3_titration")
  expect_true(is.finite(d_f3$rho_raw) && d_f3$rho_raw >= 0)

  bm_f5 <- nm_make_synthetic_benchmark("F5_transport", n_days = 20, seed = 5)
  d_f5 <- nm_benchmark_interaction_diagnostics(bm_f5, n_draws = 64, seed = 0)
  expect_identical(d_f5$family, "F5_transport")
  expect_lt(d_f5$rho_raw, 0.01)

  expect_error(
    nm_make_synthetic_benchmark("F6_interaction_dial", interaction_lambda = 1.5),
    "interaction_lambda"
  )
  expect_error(
    nm_make_synthetic_benchmark("F6_interaction_dial", floor_clip_quantile = 1.0),
    "floor_clip_quantile"
  )
})

test_that("evaluate_benchmark pins cf_r2, factual_copy_r2 and shuffle_control against normet-py", {
  # Pin internal helpers against normet-py main reference outputs.
  y_true <- c(10, 20, 30, 40, 50, 60)
  y_est <- c(11, 19, 32, 38, 51, 59)
  y_obs <- c(15, 14, 37, 33, 58, 52)
  Z <- matrix(c(10, 20, 30, 12, 26, 41, 15, 34, 55), nrow = 3, ncol = 3)
  expect_equal(normet:::.nm_bench_r2_score(y_true, y_est), 0.9931428571428571, tolerance = 1e-12)
  expect_equal(normet:::.nm_bench_r2_score(y_true, y_obs), 0.836, tolerance = 1e-12)
  expect_equal(
    normet:::.nm_bench_anova_interaction_ratio(Z),
    0.07082551594746717,
    tolerance = 1e-12
  )
  expect_equal(
    normet:::.nm_bench_anova_interaction_ratio(log1p(pmax(Z, 0))),
    0.005980882722433595,
    tolerance = 1e-12
  )

  # Deterministic fixed benchmark pinned against normet-py main evaluate_benchmark.
  dates <- seq(from = as.POSIXct("2023-01-01 00:00:00", tz = "UTC"), by = 6 * 3600, length.out = 10)
  df_fixed <- data.frame(
    date = dates,
    ws = seq(2, 8, length.out = 10),
    wd = seq(100, 280, length.out = 10),
    t2m = seq(5, 20, length.out = 10),
    rh = seq(50, 80, length.out = 10),
    blh = seq(300, 1200, length.out = 10),
    ssrd = seq(0, 500, length.out = 10),
    sp = rep(1013.25, 10),
    tp = c(0, 0, 0.5, 1.0, 0, 0, 0.2, 0, 0, 0)
  )
  ch <- normet:::.nm_bench_weather_channels(df_fixed)
  base <- seq(35, 45, length.out = 10)
  ev_mask <- c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  emi <- ifelse(ev_mask, 0.7 * base, base)
  obs <- 0.5 * (emi + ch$weather_add) + 0.5 * (emi * ch$phi_dil)
  truth_fixed <- data.frame(
    date = dates,
    observed = obs,
    emission_true = emi,
    baseline_true = base,
    weather_true = 0.5 * ch$weather_add + 0.5 * emi * (ch$phi_dil - 1.0),
    event_mask = ev_mask
  )
  met_covs <- c("ws", "wd", "t2m", "rh", "blh", "ssrd", "sp", "tp")
  bm_fixed <- structure(
    list(
      family = "F6_interaction_dial",
      df = df_fixed,
      truth = truth_fixed,
      covariates = met_covs,
      met_covariates = met_covs,
      target = "value",
      event_start = dates[5L],
      event_end = dates[8L],
      metadata = list(interaction_lambda = 0.5, floor_value = 0.5, event_reduction_pct = -30.0)
    ),
    class = "nm_synthetic_benchmark"
  )
  res_fixed <- data.frame(date = dates, normalised = 0.9 * emi + 2.0)
  ev <- nm_evaluate_benchmark(bm_fixed, res_fixed)
  expect_equal(ev$nrmse_pct, 4.799837068907851, tolerance = 1e-10)
  expect_equal(ev$bias_pct, -4.49793672627235, tolerance = 1e-10)
  expect_equal(ev$event_recovery_pct, 90.0, tolerance = 1e-10)
  expect_equal(ev$absorption_pct, 10.0, tolerance = 1e-10)
  expect_equal(ev$wrf_linear, 0.9978989050932309, tolerance = 1e-10)
  expect_equal(ev$pearson_r, 1.0, tolerance = 1e-10)
  expect_equal(ev$cf_r2, 0.9179250911832478, tolerance = 1e-10)
  expect_equal(ev$factual_copy_r2, -1.2425938402470655, tolerance = 1e-10)
  expect_false("shuffle_control_r2" %in% names(ev))

  # shuffle_control = TRUE adds shuffle_control_r2, is seed-reproducible and preserves caller RNG.
  bm <- nm_make_synthetic_benchmark("F6_interaction_dial", n_days = 30, interaction_lambda = 0.0, seed = 21)
  truth_est <- data.frame(normalised = bm$truth$emission_true, date = bm$truth$date)
  set.seed(123)
  u_before <- stats::runif(1)
  set.seed(123)
  s1 <- nm_evaluate_benchmark(bm, truth_est, shuffle_control = TRUE, seed = 4)
  u_after <- stats::runif(1)
  s2 <- nm_evaluate_benchmark(bm, truth_est, shuffle_control = TRUE, seed = 4)
  expect_equal(u_after, u_before)
  expect_identical(s1$shuffle_control_r2, s2$shuffle_control_r2)
  expect_gt(s1$cf_r2, 0.99)
  expect_gt(s1$cf_r2, s1$factual_copy_r2)
  expect_gt(s1$cf_r2, s1$shuffle_control_r2)
})

test_that("print summarises the benchmark", {
  bm <- nm_make_synthetic_benchmark("F2_multiplicative", n_days = 7, seed = 1)
  out <- capture.output(print.nm_synthetic_benchmark(bm))
  expect_true(any(grepl("F2_multiplicative", out)))
  expect_true(any(grepl("target 'value'", out)))
  expect_true(any(grepl("truth: observed, emission_true", out)))
  vis <- NULL
  invisible(capture.output(vis <- withVisible(print.nm_synthetic_benchmark(bm))))
  expect_false(vis$visible)
})

test_that("a lightgbm normalise tightens the emission estimate against the truth", {
  skip_if_not_installed("lightgbm")
  bm <- nm_make_synthetic_benchmark(
    "F1_additive", n_days = 30, event_start_day = 15, event_duration_days = 7,
    noise_sd = 0.5, trend_pct_per_year = -8, seed = 11
  )
  build <- nm_build_model(
    bm$df,
    target = bm$target, backend = "lightgbm", covariates = bm$covariates,
    model_config = list(
      n_trials = 1, cv_folds = 2, nrounds = 60,
      num_leaves_min = 15, num_leaves_max = 31
    ),
    seed = 11, verbose = FALSE
  )
  norm <- nm_normalise(
    build$df_prep, build$model,
    resample_vars = bm$met_covariates, n_samples = 10, n_cores = 1, verbose = FALSE
  )
  score <- nm_evaluate_benchmark(bm, norm)
  raw <- nm_evaluate_benchmark(
    bm, data.frame(normalised = bm$truth$observed, date = bm$truth$date)
  )
  expect_lt(score$nrmse_pct, raw$nrmse_pct)
  expect_lt(score$nrmse_pct, 15)
  expect_gt(score$pearson_r, 0.75)
  expect_gt(score$wrf_linear, 0.5)
  expect_gt(score$event_recovery_pct, 50)
})
