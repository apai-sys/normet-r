# Synthetic ground-truth benchmarks (F1-F5): nm_make_synthetic_benchmark and
# nm_evaluate_benchmark. The generators follow normet-py's eval/benchmarks.py.
# R's RNG is not numpy's, so these tests assert structure, exact-truth
# identities and reproducibility rather than Python's draw values.

families <- c(
  "F1_additive", "F2_multiplicative", "F3_titration", "F4_nonstationary", "F5_transport"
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
        "wrf_linear", "pearson_r")
    )
    expect_lt(scores$nrmse_pct, 1e-8)
    expect_lt(abs(scores$bias_pct), 1e-8)
    expect_equal(scores$event_recovery_pct, 100, tolerance = 1e-6)
    expect_equal(scores$absorption_pct, 0, tolerance = 1e-6)
    expect_equal(scores$pearson_r, 1, tolerance = 1e-6)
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

test_that("the shorthand family names map onto the F1-F5 mechanisms", {
  aliases <- c(
    additive = "F1_additive", multiplicative = "F2_multiplicative",
    ox_nox = "F3_titration", trend_break = "F4_nonstationary",
    transport = "F5_transport"
  )
  for (alias in names(aliases)) {
    bm <- nm_make_synthetic_benchmark(alias, n_days = 7, seed = 1)
    expect_identical(bm$family, unname(aliases[alias]))
  }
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
