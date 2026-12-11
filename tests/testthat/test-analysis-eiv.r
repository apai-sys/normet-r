# First-principles synthetic ground-truth and unit tests for EIV calibration,
# SIMEX debiasing, diurnal EIV leakage auditing, and RTS Kalman BLH fusion.
#
# Ported from normet-py's tests/test_eiv.py.

call_s3 <- function(generic, cls, obj, ...) {
  fn <- utils::getS3method(generic, cls, optional = TRUE)
  if (is.null(fn)) {
    fn <- get(paste0(generic, ".", cls), envir = asNamespace("normet"))
  }
  fn(obj, ...)
}

make_nocturnal_eiv_data <- function(
    n_days = 240L,
    true_trend_per_year = -4.0,
    nocturnal_stagnation_drift = -0.35,
    night_log_noise_sd = 0.70,
    day_log_noise_sd = 0.10,
    seed = 101L) {
  .nm_with_local_seed(as.integer(seed), function() {
    n <- as.integer(n_days) * 24L
    dates <- seq.POSIXt(
      from = as.POSIXct("2022-01-01 00:00:00", tz = "UTC"),
      by = "hour",
      length.out = n
    )
    t_yr <- (seq_len(n) - 1.0) / (24.0 * 365.25)
    hour <- as.numeric(lubridate::hour(dates))
    doy <- as.numeric(lubridate::yday(dates))

    is_night <- as.integer(hour) %in% c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L)

    synoptic <- stats::rnorm(n_days, mean = 0.0, sd = 1.0)
    syn_h <- rep(synoptic, each = 24L)
    clear_sky <- pmin(pmax(0.5 + 0.35 * syn_h + 0.2 * t_yr, 0.0), 1.5)

    t_base <- 12.0 - 8.0 * cos(2.0 * pi * doy / 365.25)
    t_diurnal <- -(4.0 + 4.0 * clear_sky) * cos(2.0 * pi * (hour - 2.0) / 24.0)
    t2m <- t_base + t_diurnal + stats::rnorm(n, mean = 0.0, sd = 0.5)

    inv_strength <- ifelse(is_night, 1.2 + 2.8 * clear_sky, -0.8)
    t_100m <- t2m - 0.98 + inv_strength + stats::rnorm(n, mean = 0.0, sd = 0.2)

    ws <- pmin(pmax(
      3.5 - 1.2 * clear_sky * ifelse(is_night, 1.0, 0.3) + stats::rnorm(n, mean = 0.0, sd = 0.5),
      0.4
    ), 10.0)

    blh_day_base <- 1000.0 + 200.0 * sin(2.0 * pi * (hour - 8.0) / 24.0)
    blh_night_true <- 180.0 * exp(-0.55 * clear_sky + nocturnal_stagnation_drift * t_yr)
    blh_true <- ifelse(
      is_night,
      pmin(pmax(blh_night_true + stats::rnorm(n, mean = 0.0, sd = 12.0), 25.0), 600.0),
      pmin(pmax(blh_day_base - 120.0 * clear_sky + stats::rnorm(n, mean = 0.0, sd = 70.0), 150.0), 2200.0)
    )

    log_err <- ifelse(
      is_night,
      0.45 + stats::rnorm(n, mean = 0.0, sd = night_log_noise_sd),
      stats::rnorm(n, mean = 0.0, sd = day_log_noise_sd)
    )
    blh_era5 <- pmin(pmax(blh_true * exp(log_err), 25.0), 3000.0)

    log_err_2 <- ifelse(
      is_night,
      0.30 + stats::rnorm(n, mean = 0.0, sd = night_log_noise_sd),
      stats::rnorm(n, mean = 0.0, sd = day_log_noise_sd)
    )
    blh_merra2 <- pmin(pmax(blh_true * exp(log_err_2), 25.0), 3000.0)

    log_e_true <- log(40.0) + (true_trend_per_year / 40.0) * t_yr
    log_c <- log_e_true -
      0.65 * (log(blh_true) - log(400.0)) -
      0.25 * (log(ws) - log(3.0)) +
      stats::rnorm(n, mean = 0.0, sd = 0.08)
    conc <- exp(log_c)

    sonde <- rep(NA_real_, n)
    sonde_mask <- (as.integer(hour) %in% c(0L, 12L)) & (seq_len(n) <= min(180L, n_days) * 24L)
    sonde[sonde_mask] <- blh_true[sonde_mask] * exp(stats::rnorm(sum(sonde_mask), mean = 0.0, sd = 0.05))

    data.frame(
      date = dates,
      value = conc,
      blh = blh_era5,
      blh_merra2 = blh_merra2,
      blh_true = blh_true,
      blh_sonde = sonde,
      ws = ws,
      wd = (180.0 + 60.0 * sin(2.0 * pi * hour / 24.0)) %% 360.0,
      t2m = t2m,
      t_100m = t_100m,
      rh = pmin(pmax(60.0 - 1.5 * (t2m - 12.0), 20.0), 95.0),
      net_lw = ifelse(is_night, -65.0 * clear_sky, -25.0),
      u_star = pmax(0.05, 0.09 * ws),
      stringsAsFactors = FALSE
    )
  })
}

# ---------------------------------------------------------------------------
# 1. nm_calibrate_met_errors
# ---------------------------------------------------------------------------

test_that("nm_calibrate_met_errors improves nocturnal BLH, estimates diurnal/AR1 error structure, and supports reference_df + replace", {
  df <- make_nocturnal_eiv_data(n_days = 160L, seed = 41L)
  df_feat <- nm_add_met_physics_features(
    df,
    upper_temp_col = "t_100m",
    upper_height_m = 100.0,
    include_stability = TRUE
  )

  cal <- nm_calibrate_met_errors(
    df_feat,
    met_col = "blh",
    reference_col = "blh_sonde",
    conditioning_cols = c("ws", "t2m", "dtheta_dz", "diurnal_temp_range"),
    log_positive = TRUE,
    model_type = "ridge"
  )

  expect_s3_class(cal, "nm_met_error_spec")
  expect_equal(cal$output_col, "blh_calibrated")
  expect_equal(cal$noise_mode, "multiplicative")
  expect_gte(cal$n_validation, 300L)
  expect_gt(cal$reliability_day, cal$reliability_night)
  expect_lt(cal$night_rmse_after, cal$night_rmse_before * 0.75)
  expect_lt(abs(cal$night_bias_after), abs(cal$night_bias_before) * 0.5)
  expect_gt(cal$corr_after, cal$corr_before)
  expect_true(all(cal$df$blh_calibrated > 0.0))

  # Diurnal error variance structure: nocturnal error SD >> daytime error SD
  expect_gt(cal$error_sd_night, cal$error_sd_day * 2.0)
  expect_gt(cal$diurnal_night_multiplier, 2.0)
  expect_true(is.finite(cal$error_autocorr))
  expect_named(cal$noise_sd, "blh")

  # S3 print / summary / as.data.frame
  printed <- paste(utils::capture.output(call_s3("print", "nm_met_error_spec", cal)), collapse = "\n")
  expect_true(grepl("Meteorological Regression Calibration", printed, fixed = TRUE))
  sm <- call_s3("summary", "nm_met_error_spec", cal)
  expect_s3_class(sm, "data.frame")
  expect_equal(nrow(sm), 1L)
  expect_equal(sm$output_col, "blh_calibrated")
  expect_equal(nrow(call_s3("as.data.frame", "nm_met_error_spec", cal)), nrow(df_feat))

  # Separate reference_df nearest-timestamp merge + replace = TRUE
  ref_only <- df_feat[!is.na(df_feat$blh_sonde), c("date", "blh_sonde"), drop = FALSE]
  df_no_sonde <- df_feat[, setdiff(names(df_feat), "blh_sonde"), drop = FALSE]
  cal2 <- nm_calibrate_met_errors(
    df_no_sonde,
    met_col = "blh",
    reference_df = ref_only,
    reference_col = "blh_sonde",
    conditioning_cols = c("ws", "dtheta_dz"),
    replace = TRUE
  )
  expect_equal(cal2$output_col, "blh")
  expect_true("blh_raw" %in% names(cal2$df))

  # Additive mode with persistent AR(1) error recovers positive autocorrelation
  df_add <- .nm_with_local_seed(17L, function() {
    n <- 400L
    dts <- seq.POSIXt(as.POSIXct("2022-01-01 00:00:00", tz = "UTC"), by = "hour", length.out = n)
    true_t <- 15.0 + 6.0 * sin(2.0 * pi * seq_len(n) / 24.0)
    err <- 1.5 * .nm_eiv_generate_unit_ar1_noise(n, dt_hours = rep(1.0, n), error_autocorr = 0.80)
    data.frame(date = dts, t_obs = true_t + err, t_ref = true_t, stringsAsFactors = FALSE)
  })
  cal_add <- nm_calibrate_met_errors(
    df_add,
    met_col = "t_obs",
    reference_col = "t_ref",
    log_positive = FALSE
  )
  expect_equal(cal_add$noise_mode, "additive")
  expect_equal(cal_add$smearing_factor, 1.0)
  expect_gt(cal_add$error_autocorr, 0.60)
  expect_true(is.finite(cal_add$error_tau_hours) && cal_add$error_tau_hours > 0.0)

  # Validation error checks
  expect_error(
    nm_calibrate_met_errors(df_feat, met_col = "blh"),
    class = "nm_config_error"
  )
  expect_error(
    nm_calibrate_met_errors(df_feat, met_col = "missing_col", reference_col = "blh_sonde"),
    class = "nm_data_error"
  )
})

# ---------------------------------------------------------------------------
# 2. nm_simex_deweather
# ---------------------------------------------------------------------------

test_that("nm_simex_deweather recovers attenuated trend with linear, quadratic, rational, and world_model paths", {
  sim_data <- .nm_with_local_seed(101L, function() {
    n <- 600L
    dates <- seq.POSIXt(
      from = as.POSIXct("2021-01-01 00:00:00", tz = "UTC"),
      by = "2 days",
      length.out = n
    )
    t_yr <- (seq_len(n) - 1.0) * 2.0 / 365.25
    log_blh_true <- log(400.0) - 0.35 * t_yr + stats::rnorm(n, mean = 0.0, sd = 0.45)
    sigma_eta <- 0.45
    log_blh_obs <- log_blh_true + stats::rnorm(n, mean = 0.0, sd = sigma_eta)
    true_trend <- -4.0
    y <- 40.0 + true_trend * t_yr - 14.0 * (log_blh_true - log(400.0)) +
      stats::rnorm(n, mean = 0.0, sd = 1.0)
    df <- data.frame(
      date = dates,
      value = y,
      blh = exp(log_blh_obs),
      blh_rep2 = exp(log_blh_true + stats::rnorm(n, mean = 0.0, sd = sigma_eta)),
      ws = pmin(pmax(3.0 + stats::rnorm(n, mean = 0.0, sd = 0.7), 0.5), 8.0),
      stringsAsFactors = FALSE
    )
    list(df = df, dates = dates, sigma_eta = sigma_eta, true_trend = true_trend)
  })

  df <- sim_data$df
  dates <- sim_data$dates
  sigma_eta <- sim_data$sigma_eta
  true_trend <- sim_data$true_trend

  ols_deweather <- function(frame) {
    x <- log(pmax(as.numeric(frame$blh), 1.0))
    t_yr <- (as.numeric(as.POSIXct(frame$date, tz = "UTC")) -
               as.numeric(as.POSIXct(dates[1L], tz = "UTC"))) / (86400.0 * 365.25)
    X <- cbind(1.0, t_yr, x - mean(x))
    coef <- as.numeric(qr.solve(X, as.numeric(frame$value)))
    y_dw <- as.numeric(frame$value) - coef[3L] * (x - mean(x))
    data.frame(date = frame$date, normalised = y_dw, stringsAsFactors = FALSE)
  }

  # Verify caller's RNG state is untouched by nm_simex_deweather
  set.seed(999L)
  expected_next <- stats::rnorm(3L)
  set.seed(999L)
  res_quad <- nm_simex_deweather(
    df,
    target = "value",
    covariates = "blh",
    noise_sd = c(blh = sigma_eta),
    noise_mode = "multiplicative",
    lambdas = c(0.0, 0.5, 1.0, 1.5, 2.0),
    n_sim = 16L,
    extrapolant = "quadratic",
    trend_estimator = "ols",
    deweather_fn = ols_deweather,
    seed = 77L
  )
  expect_equal(stats::rnorm(3L), expected_next)

  expect_s3_class(res_quad, "nm_simex_result")
  expect_equal(res_quad$extrapolant, "quadratic")
  expect_gt(res_quad$trend_naive_per_year, true_trend + 0.8)
  expect_lt(
    abs(res_quad$trend_simex_per_year - true_trend),
    abs(res_quad$trend_naive_per_year - true_trend) * 0.60
  )
  expect_equal(nrow(res_quad$curve), 5L)

  # S3 print / summary / as.data.frame
  printed <- paste(utils::capture.output(call_s3("print", "nm_simex_result", res_quad)), collapse = "\n")
  expect_true(grepl("SIMEX EIV Debiasing", printed, fixed = TRUE))
  sm <- call_s3("summary", "nm_simex_result", res_quad)
  expect_s3_class(sm, "data.frame")
  expect_equal(nrow(sm), 1L)
  df_compact <- call_s3("as.data.frame", "nm_simex_result", res_quad, compact = TRUE)
  expect_equal(names(df_compact), c("date", "observed", "normalised", "naive_normalised"))

  # Linear extrapolant
  res_lin <- nm_simex_deweather(
    df,
    target = "value",
    covariates = "blh",
    noise_sd = c(blh = sigma_eta),
    noise_mode = "multiplicative",
    lambdas = c(0.0, 0.5, 1.0, 1.5, 2.0),
    n_sim = 8L,
    extrapolant = "linear",
    trend_estimator = "ols",
    deweather_fn = ols_deweather,
    seed = 77L
  )
  expect_equal(res_lin$extrapolant, "linear")
  expect_lt(
    abs(res_lin$trend_simex_per_year - true_trend),
    abs(res_lin$trend_naive_per_year - true_trend)
  )

  # Cook-Stefanski rational extrapolant via stats::optim
  res_rat <- nm_simex_deweather(
    df,
    target = "value",
    covariates = "blh",
    noise_sd = c(blh = sigma_eta),
    noise_mode = "multiplicative",
    lambdas = c(0.0, 0.5, 1.0, 1.5, 2.0),
    n_sim = 16L,
    extrapolant = "rational",
    trend_estimator = "ols",
    deweather_fn = ols_deweather,
    seed = 77L
  )
  expect_equal(res_rat$extrapolant, "rational")
  expect_lt(
    abs(res_rat$trend_simex_per_year - true_trend),
    abs(res_rat$trend_naive_per_year - true_trend) * 0.30
  )

  # Reanalysis ensemble spread + default method = "world_model"
  res_wm <- nm_simex_deweather(
    df,
    target = "value",
    covariates = c("blh", "ws"),
    reanalysis_cols = list(blh = c("blh", "blh_rep2")),
    noise_mode = "multiplicative",
    lambdas = c(0.0, 0.5, 1.0, 1.5),
    n_sim = 4L,
    method = "world_model",
    seed = 78L
  )
  expect_gt(res_wm$noise_sd[["blh"]], 0.25)
  expect_lt(res_wm$noise_sd[["blh"]], 0.70)
  expect_equal(nrow(res_wm$df), nrow(df))
  expect_true(all(c("observed", "normalised", "naive_normalised") %in% names(res_wm$df)))

  # Additive noise mode + diurnal_night_multiplier + passing nm_met_error_spec directly
  cal_spec <- nm_calibrate_met_errors(
    data.frame(date = df$date, blh = df$blh, blh_ref = df$blh_rep2, stringsAsFactors = FALSE),
    met_col = "blh",
    reference_col = "blh_ref",
    log_positive = FALSE
  )
  res_add <- nm_simex_deweather(
    df,
    target = "value",
    covariates = "blh",
    noise_sd = cal_spec,
    noise_mode = "additive",
    diurnal_night_multiplier = 2.0,
    lambdas = c(0.0, 0.5, 1.0),
    n_sim = 4L,
    extrapolant = "linear",
    trend_estimator = "ols",
    deweather_fn = ols_deweather,
    seed = 79L
  )
  expect_s3_class(res_add, "nm_simex_result")
  expect_equal(res_add$noise_mode, "additive")
  expect_true(is.finite(res_add$trend_simex_per_year))

  # Validation error checks
  expect_error(
    nm_simex_deweather(df, covariates = "blh"),
    class = "nm_config_error"
  )
  expect_error(
    nm_simex_deweather(df, covariates = "blh", noise_sd = c(blh = 0.2), lambdas = c(0.5, 1.0)),
    class = "nm_config_error"
  )
})

test_that("nm_simex_deweather supports AR(1)/OU autocorrelated pseudo-errors", {
  u <- .nm_with_local_seed(123L, function() {
    .nm_eiv_generate_unit_ar1_noise(4000L, dt_hours = rep(1.0, 4000L), error_tau_hours = 8.0)
  })
  expect_lt(abs(stats::var(u) - 1.0), 0.12)
  lag1 <- stats::cor(u[-length(u)], u[-1L])
  expect_lt(abs(lag1 - exp(-1.0 / 8.0)), 0.05)

  ar_data <- .nm_with_local_seed(88L, function() {
    n <- 1500L
    dates <- seq.POSIXt(
      from = as.POSIXct("2020-01-01 00:00:00", tz = "UTC"),
      by = "day",
      length.out = n
    )
    t_yr <- (seq_len(n) - 1.0) / 365.25
    log_blh_true <- log(400.0) - 0.35 * t_yr + stats::rnorm(n, mean = 0.0, sd = 0.45)
    sigma_eta <- 0.45
    eta_ar <- sigma_eta * .nm_eiv_generate_unit_ar1_noise(
      n, dt_hours = rep(24.0, n), error_autocorr = 0.75
    )
    log_blh_obs <- log_blh_true + eta_ar
    true_trend <- -4.0
    y <- 40.0 + true_trend * t_yr - 14.0 * (log_blh_true - log(400.0)) +
      stats::rnorm(n, mean = 0.0, sd = 1.0)
    list(
      df = data.frame(date = dates, value = y, blh = exp(log_blh_obs), stringsAsFactors = FALSE),
      dates = dates,
      sigma_eta = sigma_eta,
      true_trend = true_trend
    )
  })

  ols_dw <- function(frame) {
    x <- log(pmax(as.numeric(frame$blh), 1.0))
    t_yr <- (as.numeric(as.POSIXct(frame$date, tz = "UTC")) -
               as.numeric(as.POSIXct(ar_data$dates[1L], tz = "UTC"))) / (86400.0 * 365.25)
    X <- cbind(1.0, t_yr, x - mean(x))
    coef <- as.numeric(qr.solve(X, as.numeric(frame$value)))
    data.frame(
      date = frame$date,
      normalised = as.numeric(frame$value) - coef[3L] * (x - mean(x)),
      stringsAsFactors = FALSE
    )
  }

  res <- nm_simex_deweather(
    ar_data$df,
    target = "value",
    covariates = "blh",
    noise_sd = c(blh = ar_data$sigma_eta),
    noise_mode = "multiplicative",
    error_autocorr = 0.75,
    lambdas = c(0.0, 0.5, 1.0, 1.5, 2.0),
    n_sim = 16L,
    extrapolant = "rational",
    trend_estimator = "ols",
    deweather_fn = ols_dw,
    seed = 88L
  )
  expect_equal(res$error_autocorr, 0.75)
  expect_lt(
    abs(res$trend_simex_per_year - ar_data$true_trend),
    abs(res$trend_naive_per_year - ar_data$true_trend) * 0.45
  )
})

test_that("nm_simex_deweather supports method = 'standard' with LightGBM", {
  skip_if_not_installed("lightgbm")
  df_small <- .nm_with_local_seed(19L, function() {
    n <- 120L
    dates <- seq.POSIXt(
      from = as.POSIXct("2022-01-01 00:00:00", tz = "UTC"),
      by = "day",
      length.out = n
    )
    blh <- exp(log(400.0) + stats::rnorm(n, 0.0, 0.35))
    ws <- pmax(0.5, 3.0 + stats::rnorm(n, 0.0, 0.8))
    y <- pmax(5.0, 40.0 - 8.0 * (log(blh) - log(400.0)) - 2.0 * (ws - 3.0) + stats::rnorm(n, 0.0, 1.5))
    data.frame(date = dates, value = y, blh = blh, ws = ws, stringsAsFactors = FALSE)
  })

  # lightgbm's startup emits "RhpcBLASctl not found" once per booster
  res_std <- suppressWarnings(nm_simex_deweather(
    df_small,
    target = "value",
    covariates = c("blh", "ws"),
    noise_sd = c(blh = 0.25),
    noise_mode = "multiplicative",
    lambdas = c(0.0, 0.5, 1.0),
    n_sim = 2L,
    extrapolant = "linear",
    trend_estimator = "ols",
    method = "standard",
    backend = "lightgbm",
    model_config = list(n_trials = 1L, cv_folds = 2L, nrounds = 10L, num_leaves_min = 4L, num_leaves_max = 8L),
    n_samples = 15L,
    n_cores = 1L,
    seed = 19L
  ))
  expect_s3_class(res_std, "nm_simex_result")
  expect_equal(nrow(res_std$df), nrow(df_small))
  expect_true(is.finite(res_std$trend_simex_per_year))
})

# ---------------------------------------------------------------------------
# 3. nm_audit_diurnal_eiv
# ---------------------------------------------------------------------------

test_that("nm_audit_diurnal_eiv detects nocturnal BLH EIV leakage vs clean oracle and handles undated series", {
  df <- make_nocturnal_eiv_data(
    n_days = 150L,
    true_trend_per_year = -4.0,
    nocturnal_stagnation_drift = -0.50,
    night_log_noise_sd = 0.80,
    seed = 55L
  )
  df_feat <- nm_add_met_physics_features(
    df,
    upper_temp_col = "t_100m",
    upper_height_m = 100.0,
    include_stability = TRUE
  )

  # 1) Naive log-linear deweathering using noisy ERA5 BLH -> nocturnal leakage
  x_noisy <- log(df_feat$blh)
  x_ws <- log(df_feat$ws)
  y_log <- log(df_feat$value)
  X_n <- cbind(1.0, x_noisy - mean(x_noisy), x_ws - mean(x_ws))
  c_n <- as.numeric(qr.solve(X_n, y_log))
  y_norm_noisy <- exp(y_log - c_n[2L] * (x_noisy - mean(x_noisy)) - c_n[3L] * (x_ws - mean(x_ws)))
  df_norm_noisy <- data.frame(
    date = df_feat$date,
    observed = df_feat$value,
    normalised = y_norm_noisy,
    stringsAsFactors = FALSE
  )

  audit_bad <- nm_audit_diurnal_eiv(df_norm_noisy, df_feat)
  expect_s3_class(audit_bad, "nm_diurnal_eiv_audit")
  expect_true(audit_bad$severity %in% c("moderate", "high"))
  expect_gt(audit_bad$night_proxy_leakage_r2, audit_bad$day_proxy_leakage_r2 + 0.05)
  expect_lt(
    abs(audit_bad$trend_day_anchor_per_year - (-4.0)),
    abs(audit_bad$trend_night_per_year - (-4.0))
  )

  printed <- paste(utils::capture.output(call_s3("print", "nm_diurnal_eiv_audit", audit_bad)), collapse = "\n")
  expect_true(grepl("Diurnal Well-Mixed Layer EIV Audit", printed, fixed = TRUE))
  sm <- call_s3("summary", "nm_diurnal_eiv_audit", audit_bad)
  expect_s3_class(sm, "data.frame")
  expect_equal(nrow(sm), 1L)
  expect_equal(sm$severity, audit_bad$severity)

  # 2) Clean oracle deweathering using noiseless true BLH -> low leakage severity
  x_true <- log(df_feat$blh_true)
  X_t <- cbind(1.0, x_true - mean(x_true), x_ws - mean(x_ws))
  c_t <- as.numeric(qr.solve(X_t, y_log))
  y_norm_clean <- exp(y_log - c_t[2L] * (x_true - mean(x_true)) - c_t[3L] * (x_ws - mean(x_ws)))
  df_norm_clean <- data.frame(
    date = df_feat$date,
    observed = df_feat$value,
    normalised = y_norm_clean,
    stringsAsFactors = FALSE
  )
  audit_ok <- nm_audit_diurnal_eiv(df_norm_clean, df_feat)
  expect_lt(audit_ok$night_proxy_leakage_r2, audit_bad$night_proxy_leakage_r2 * 0.25)
  expect_equal(audit_ok$severity, "low")

  # 2b) Auto-enrichment via nm_add_met_physics_features(..., include_stability = TRUE)
  audit_auto <- nm_audit_diurnal_eiv(df_norm_noisy, df)
  expect_true(all(c("nocturnal_cooling_rate", "diurnal_temp_range") %in% audit_auto$proxy_correlations$proxy))

  # 3) Undated series: per-year trends MUST be NA_real_ (never per-step slope)
  y_lin <- as.numeric(seq_len(40L))
  d_40 <- seq.POSIXt(as.POSIXct("2020-01-01", tz = "UTC"), by = "day", length.out = 40L)
  expect_equal(.nm_eiv_trend_slope_per_year(y_lin, dates = d_40, estimator = "theil_sen"), 365.25, tolerance = 1e-6)
  expect_true(is.na(.nm_eiv_trend_slope_per_year(y_lin, dates = NULL, estimator = "theil_sen")))
  expect_true(is.na(.nm_eiv_trend_slope_per_year(y_lin, dates = NULL, estimator = "ols")))

  df_undated_norm <- data.frame(
    hour = as.integer(lubridate::hour(df_feat$date)),
    observed = df_feat$value,
    normalised = y_norm_noisy,
    stringsAsFactors = FALSE
  )
  df_undated_met <- df_feat[, setdiff(names(df_feat), "date"), drop = FALSE]
  df_undated_met$hour <- df_undated_norm$hour
  audit_undated <- nm_audit_diurnal_eiv(df_undated_norm, df_undated_met)
  expect_s3_class(audit_undated, "nm_diurnal_eiv_audit")
  expect_true(is.na(audit_undated$trend_full_per_year))
  expect_true(is.na(audit_undated$trend_day_anchor_per_year))
  expect_true(is.na(audit_undated$trend_night_per_year))
  expect_true(is.na(audit_undated$trend_night_minus_day_per_year))
  expect_gt(audit_undated$night_proxy_leakage_r2, audit_undated$day_proxy_leakage_r2 + 0.05)
})

# ---------------------------------------------------------------------------
# 4. nm_fuse_latent_blh (pure base R RTS Kalman smoother)
# ---------------------------------------------------------------------------

test_that("nm_fuse_latent_blh improves nocturnal BLH without soundings and cuts EIV leakage", {
  df <- make_nocturnal_eiv_data(
    n_days = 150L,
    true_trend_per_year = -4.0,
    nocturnal_stagnation_drift = -0.50,
    night_log_noise_sd = 0.80,
    day_log_noise_sd = 0.10,
    seed = 61L
  )
  df_no_sonde <- df[, setdiff(names(df), c("blh_sonde", "blh_merra2")), drop = FALSE]
  df_feat <- nm_add_met_physics_features(
    df_no_sonde,
    upper_temp_col = "t_100m",
    upper_height_m = 100.0,
    net_lw_col = "net_lw",
    include_stability = TRUE
  )

  fused <- nm_fuse_latent_blh(df_feat, blh_col = "blh")
  expect_s3_class(fused, "nm_latent_blh_result")
  expect_equal(fused$output_col, "blh_latent")
  expect_false("blh" %in% fused$proxy_cols)
  expect_false("ventilation_coef" %in% fused$proxy_cols)

  # Automatically discovers nocturnal noise >> daytime noise without soundings
  expect_gt(fused$estimated_night_noise_sd, fused$estimated_day_noise_sd * 2.0)
  expect_gt(fused$kalman_weight_day, fused$kalman_weight_night + 0.25)

  printed <- paste(utils::capture.output(call_s3("print", "nm_latent_blh_result", fused)), collapse = "\n")
  expect_true(grepl("Latent Multi-Proxy BLH Fusion", printed, fixed = TRUE))
  sm_f <- call_s3("summary", "nm_latent_blh_result", fused)
  expect_s3_class(sm_f, "data.frame")
  expect_equal(nrow(sm_f), 1L)
  expect_equal(sm_f$output_col, "blh_latent")
  fused_df <- call_s3("as.data.frame", "nm_latent_blh_result", fused)
  expect_equal(nrow(fused_df), nrow(df_feat))
  expect_true(all(c("blh_latent", "blh_proxy_iv", "blh_latent_sd") %in% names(fused_df)))

  # replace = TRUE stores original BLH in blh_raw
  fused_rep <- nm_fuse_latent_blh(df_feat[seq_len(720L), , drop = FALSE], blh_col = "blh", replace = TRUE)
  expect_equal(fused_rep$output_col, "blh")
  expect_true("blh_raw" %in% names(fused_rep$df))

  # Compare against unseen ground-truth blh_true on nocturnal SBL hours
  night_m <- as.integer(lubridate::hour(df_feat$date)) %in% c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L)
  log_true <- log(df_feat$blh_true)
  log_raw <- log(df_feat$blh)
  log_fused <- log(fused$df$blh_latent)

  corr_raw <- stats::cor(log_raw[night_m], log_true[night_m])
  corr_fused <- stats::cor(log_fused[night_m], log_true[night_m])
  expect_gt(corr_fused, corr_raw + 0.20)

  sd_raw <- stats::sd((log_raw - log_true)[night_m])
  sd_fused <- stats::sd((log_fused - log_true)[night_m])
  expect_lt(sd_fused, sd_raw * 0.65)

  # Downstream deweathering with blh_latent sharply reduces nocturnal EIV leakage
  y_log <- log(df_feat$value)
  x_ws <- log(df_feat$ws)
  dw_with <- function(blh_arr) {
    xb <- log(blh_arr)
    X <- cbind(1.0, xb - mean(xb), x_ws - mean(x_ws))
    coef <- as.numeric(qr.solve(X, y_log))
    y_n <- exp(y_log - coef[2L] * (xb - mean(xb)) - coef[3L] * (x_ws - mean(x_ws)))
    data.frame(date = df_feat$date, observed = df_feat$value, normalised = y_n, stringsAsFactors = FALSE)
  }

  aud_raw <- nm_audit_diurnal_eiv(dw_with(df_feat$blh), df_feat)
  aud_fused <- nm_audit_diurnal_eiv(dw_with(fused$df$blh_latent), df_feat)
  expect_lt(aud_fused$night_proxy_leakage_r2, aud_raw$night_proxy_leakage_r2 * 0.50)

  # Direct 1-D RTS Kalman smoother variance reduction check
  rts <- .nm_eiv_rts_kalman_smooth_1d(
    r_obs = rep(0.0, 24L),
    dt_hours = c(NA_real_, rep(1.0, 23L)),
    obs_var = rep(0.5, 24L),
    signal_var = 0.25,
    tau_hours = 4.0
  )
  # Interior smoothed posterior variance must be strictly smaller than steady-state prior
  expect_true(all(rts$p_smooth < 0.25))
  expect_lt(rts$p_smooth[12L], rts$p_smooth[1L])

  # Guardrail: BLH-dependent proxy columns must raise nm_config_error
  expect_error(
    nm_fuse_latent_blh(df_feat, blh_col = "blh", proxy_cols = c("ws", "ventilation_coef")),
    class = "nm_config_error"
  )
})
