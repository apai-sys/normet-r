call_s3 <- function(generic, cls, obj, ...) {
  fn <- utils::getS3method(generic, cls, optional = TRUE)
  if (is.null(fn)) {
    fn <- get(paste0(generic, ".", cls), envir = asNamespace("normet"))
  }
  fn(obj, ...)
}

make_heating_box_data <- function(n_days = 730L,
                                  heating_gamma = 1.8,
                                  heating_base_c = 16.0,
                                  direct_temp_slope = 0.20,
                                  trend_per_year = -3.0,
                                  switch_jump = 0.0,
                                  seed = 42L) {
  .nm_with_local_seed(seed, function() {
    dates <- seq(
      from = as.POSIXct("2022-01-01 00:00:00", tz = "UTC"),
      by = "1 day",
      length.out = n_days
    )
    t_yr <- (seq_len(n_days) - 1.0) / 365.25
    doy <- as.numeric(lubridate::yday(dates))

    t2m <- 14.0 - 12.0 * cos(2.0 * pi * (doy - 15.0) / 365.25) + stats::rnorm(n_days, 0.0, 3.2)
    ws <- pmin(12.0, pmax(0.5, 3.2 + 0.04 * (t2m - 14.0) + stats::rnorm(n_days, 0.0, 1.1)))
    blh <- pmin(1800.0, pmax(120.0, 520.0 + 14.0 * (t2m - 14.0) + stats::rnorm(n_days, 0.0, 140.0)))
    vent <- ws * blh
    vent_ref <- stats::median(vent)

    hdd <- pmax(0.0, heating_base_c - t2m)
    e_struct <- 30.0 + trend_per_year * t_yr
    e_heat <- heating_gamma * hdd

    lt <- as.POSIXlt(dates, tz = "UTC")
    mon <- lt$mon + 1L
    mday <- lt$mday
    heating_on <- ((mon == 11L) & (mday >= 15L)) |
      (mon == 12L) |
      (mon <= 2L) |
      ((mon == 3L) & (mday < 15L))
    e_policy <- ifelse(heating_on, switch_jump, 0.0)

    e_total <- e_struct + e_heat + e_policy
    conc <- 6.0 + e_total * (vent_ref / vent) +
      direct_temp_slope * (t2m - 14.0) +
      stats::rnorm(n_days, 0.0, 1.5)

    data.frame(
      date = dates,
      value = pmax(0.5, conc),
      t2m = t2m,
      ws = ws,
      blh = blh,
      activity_gas = e_heat + stats::rnorm(n_days, 0.0, 0.3),
      true_e_total = e_total,
      true_e_struct = e_struct,
      true_hdd = hdd,
      stringsAsFactors = FALSE
    )
  })
}

make_tracer_box_data <- function(n_hours = 24L * 120L, seed = 7L) {
  .nm_with_local_seed(seed, function() {
    dates <- seq(
      from = as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
      by = "1 hour",
      length.out = n_hours
    )
    t_yr <- (seq_len(n_hours) - 1.0) / (24.0 * 365.25)
    hr <- as.numeric(lubridate::hour(dates))

    blh_true <- pmin(
      2000.0,
      pmax(40.0, 450.0 - 300.0 * cos(2.0 * pi * (hr - 2.0) / 24.0) + stats::rnorm(n_hours, 0.0, 90.0))
    )
    ws_true <- pmin(
      10.0,
      pmax(0.3, 2.8 + 1.2 * sin(2.0 * pi * hr / 24.0) + stats::rnorm(n_hours, 0.0, 0.9))
    )
    vent_true <- ws_true * blh_true
    vent_ref <- stats::median(vent_true)

    blh_obs <- blh_true * exp(stats::rnorm(n_hours, 0.0, 0.65))
    e_target <- 25.0 + 15.0 * t_yr + 3.0 * sin(2.0 * pi * t_yr * 4.0)
    e_tracer <- rep(10.0, n_hours)

    c_target <- 5.0 + e_target * (vent_ref / vent_true) + stats::rnorm(n_hours, 0.0, 0.15)
    c_tracer <- 1.5 + e_tracer * (vent_ref / vent_true) + stats::rnorm(n_hours, 0.0, 0.05)

    data.frame(
      date = dates,
      value = pmax(0.1, c_target),
      CO = pmax(0.05, c_tracer),
      ws = ws_true,
      blh = blh_obs,
      ssrd = pmax(0.0, 400.0 * sin(pi * (hr - 6.0) / 12.0)),
      true_target_norm = 5.0 + e_target,
      stringsAsFactors = FALSE
    )
  })
}


test_that("nm_audit_thermal_mediation detects heating kink and recovers threshold", {
  df <- make_heating_box_data(heating_gamma = 2.0, heating_base_c = 16.0, seed = 10L)

  res <- nm_audit_thermal_mediation(
    df,
    target = "value",
    temp_col = "t2m",
    dispersion_vars = c("ws", "blh"),
    log_transform = TRUE
  )
  expect_s3_class(res, "nm_thermal_mediation_audit")
  expect_lte(abs(res$heating_base_c - 16.0), 2.5)
  expect_gt(res$heating_kink_slope, 0.02)
  expect_lt(res$heating_kink_p_value, 0.01)
  expect_gt(res$hdd_variance_share, 0.35)
  expect_equal(res$over_adjustment_risk, "high")
  expect_true(is.data.frame(res$hdd_contribution))
  expect_true(is.data.frame(res$profile_curve))

  out_txt <- paste(
    utils::capture.output(call_s3("print", "nm_thermal_mediation_audit", res)),
    collapse = "\n"
  )
  expect_true(grepl("Heating kink", out_txt, fixed = TRUE))
  sm <- call_s3("summary", "nm_thermal_mediation_audit", res)
  expect_s3_class(sm, "data.frame")
  expect_equal(sm$over_adjustment_risk, "high")

  res_raw <- nm_audit_thermal_mediation(
    df,
    target = "value",
    temp_col = "t2m",
    dispersion_vars = c("ws", "blh"),
    heating_base_c = 16.0
  )
  expect_gt(res_raw$heating_kink_slope, 1.0)
  expect_lt(res_raw$heating_kink_p_value, 0.01)
  expect_equal(res_raw$over_adjustment_risk, "high")
})


test_that("nm_audit_thermal_mediation reports low risk when temperature effect is smooth", {
  df <- make_heating_box_data(heating_gamma = 0.0, direct_temp_slope = 0.6, seed = 101L)
  res <- nm_audit_thermal_mediation(
    df,
    target = "value",
    temp_col = "t2m",
    dispersion_vars = c("ws", "blh"),
    heating_base_c = 16.0
  )
  expect_equal(res$over_adjustment_risk, "low")
  expect_gt(res$heating_kink_p_value, 0.05)
  expect_lt(abs(res$smooth_temp_slope - 0.6), 0.35)
})


test_that("nm_audit_thermal_mediation autodetects Kelvin and detects switch-date RDD", {
  df <- make_heating_box_data(heating_gamma = 0.8, switch_jump = 10.0, seed = 12L)
  df$t2m_k <- df$t2m + 273.15
  res <- nm_audit_thermal_mediation(
    df,
    target = "value",
    temp_col = "t2m_k",
    dispersion_vars = c("ws", "blh"),
    heating_base_c = 16.0,
    switch_dates = c("2022-11-15", "2023-11-15"),
    rdd_window_days = 21.0,
    include_warm_kink = TRUE,
    cooling_base_c = 24.0
  )
  expect_equal(res$temp_unit_detected, "K")
  expect_false(is.null(res$rdd_jump))
  expect_gt(res$rdd_jump, 4.0)
  expect_lt(res$rdd_p_value, 0.05)
  expect_equal(res$warm_base_c, 24.0)
  out_txt <- paste(
    utils::capture.output(call_s3("print", "nm_thermal_mediation_audit", res)),
    collapse = "\n"
  )
  expect_true(grepl("Heating-switch RDD jump", out_txt, fixed = TRUE))
  expect_true(grepl("Warm kink", out_txt, fixed = TRUE))
})


test_that("nm_audit_thermal_mediation validates inputs and matches Andrews HAC helpers", {
  df <- make_heating_box_data(n_days = 60L, seed = 13L)
  expect_error(
    nm_audit_thermal_mediation(df, smooth_degree = 3L),
    class = "nm_config_error"
  )
  expect_error(
    nm_audit_thermal_mediation(df, temp_col = "nonexistent"),
    class = "nm_data_error"
  )
  expect_error(
    nm_audit_thermal_mediation(df, hac_bandwidth = "invalid"),
    class = "nm_config_error"
  )

  # Cross-check multi-column HAC against nm_newey_west_se_mean / nm_newey_west_se_slope
  y <- .nm_with_local_seed(99L, function() {
    as.numeric(stats::arima.sim(model = list(ar = 0.6), n = 120L)) + 0.05 * seq_len(120L)
  })
  m_ref <- nm_newey_west_se_mean(y, bandwidth = "andrews")
  m_ols <- .nm_med_ols_hac_inference(matrix(1.0, nrow = length(y), ncol = 1L), y,
                                     ridge_alpha = 0.0, bandwidth = "andrews")
  expect_equal(m_ols$lags, m_ref$lags)
  expect_equal(m_ols$se[1L], m_ref$se, tolerance = 1e-10)

  s_ref <- nm_newey_west_se_slope(y, bandwidth = "andrews")
  X_s <- cbind(1.0, seq_along(y) - 1.0)
  s_ols <- .nm_med_ols_hac_inference(X_s, y, ridge_alpha = 0.0, bandwidth = "andrews",
                                     maxlags = s_ref$lags)
  expect_equal(s_ols$beta[2L], s_ref$slope, tolerance = 1e-10)
  expect_equal(s_ols$se[2L], s_ref$se, tolerance = 1e-10)
})


test_that("nm_normalise_path_conditional Estimand A preserves heating signal over Estimand B", {
  skip_if_not_installed("lightgbm")
  df <- make_heating_box_data(n_days = 730L, heating_gamma = 2.2, seed = 21L)

  res <- nm_normalise_path_conditional(
    df,
    target = "value",
    dispersion_vars = c("ws", "blh"),
    thermal_vars = "t2m",
    method = "standard",
    backend = "lightgbm",
    model_config = list(n_trials = 4L, cv_folds = 2L, nrounds = 80L),
    conditional_k = 45L,
    n_samples = 40L,
    log_transform = TRUE,
    compute_full_reference = TRUE,
    seed = 21L,
    n_cores = 1L
  )
  expect_s3_class(res, "nm_path_conditional_result")
  expect_true(all(c(
    "date", "observed", "normalised", "dispersion_normalised",
    "full_normalised", "thermal_divergence"
  ) %in% names(res$df)))

  m_idx <- match(res$df$date, df$date)
  expect_equal(res$df$observed, df$value[m_idx], tolerance = 1e-5)

  hdd <- df$true_hdd[m_idx]
  corr_a_hdd <- stats::cor(res$df$dispersion_normalised, hdd)
  corr_b_hdd <- stats::cor(res$df$full_normalised, hdd)
  corr_div_hdd <- stats::cor(res$df$thermal_divergence, hdd)
  expect_gt(corr_a_hdd, 0.65)
  expect_gt(corr_a_hdd, corr_b_hdd + 0.15)
  expect_gt(corr_div_hdd, 0.60)
  expect_equal(res$conditional_support$k, 45L)

  out_txt <- paste(
    utils::capture.output(call_s3("print", "nm_path_conditional_result", res)),
    collapse = "\n"
  )
  expect_true(grepl("Path-Conditional Deweathering", out_txt, fixed = TRUE))
  sm <- call_s3("summary", "nm_path_conditional_result", res)
  expect_s3_class(sm, "data.frame")
  expect_equal(sm$conditional_k, 45L)

  f_full <- call_s3("as.data.frame", "nm_path_conditional_result", res)
  expect_identical(names(f_full), names(res$df))
  f_a <- call_s3("as.data.frame", "nm_path_conditional_result", res, estimand = "dispersion")
  f_b <- call_s3("as.data.frame", "nm_path_conditional_result", res, estimand = "full")
  expect_equal(f_a$normalised, res$df$dispersion_normalised)
  expect_equal(f_b$normalised, res$df$full_normalised)
})


test_that("nm_normalise_path_conditional supports activity front-door mediator and DML", {
  skip_if_not_installed("lightgbm")
  df <- make_heating_box_data(n_days = 240L, heating_gamma = 1.5, seed = 22L)

  res <- nm_normalise_path_conditional(
    df,
    target = "value",
    dispersion_vars = c("ws", "blh"),
    thermal_vars = "t2m",
    activity_vars = "activity_gas",
    method = "dml",
    backend = "lightgbm",
    model_config = list(n_trials = 3L, cv_folds = 2L, nrounds = 60L),
    conditional_k = 30L,
    n_samples = 20L,
    n_splits = 3L,
    embargo = 2L,
    compute_full_reference = TRUE,
    seed = 22L,
    n_cores = 1L
  )
  expect_equal(res$activity_vars, "activity_gas")
  expect_false(is.null(res$trend_full_per_year))
  expect_true("full_normalised" %in% names(res$df))
  expect_equal(nrow(res$df), nrow(df))

  act <- df$activity_gas[match(res$df$date, df$date)]
  expect_gt(stats::cor(res$df$full_normalised, act), 0.50)
})


test_that("nm_normalise_path_conditional decouple_direct_thermal separates direct from kink emissions", {
  skip_if_not_installed("lightgbm")
  df <- make_heating_box_data(
    n_days = 730L,
    heating_gamma = 2.4,
    heating_base_c = 16.0,
    direct_temp_slope = 2.5,
    trend_per_year = -2.5,
    seed = 29L
  )

  res <- nm_normalise_path_conditional(
    df,
    target = "value",
    dispersion_vars = c("ws", "blh"),
    thermal_vars = "t2m",
    method = "standard",
    backend = "lightgbm",
    model_config = list(n_trials = 4L, cv_folds = 2L, nrounds = 80L),
    conditional_k = 45L,
    n_samples = 40L,
    log_transform = FALSE,
    compute_full_reference = TRUE,
    decouple_direct_thermal = TRUE,
    heating_base_c = 16.0,
    seed = 29L,
    n_cores = 1L
  )
  expect_true(all(c(
    "mediated_normalised", "direct_thermal_effect", "thermal_kink_effect"
  ) %in% names(res$df)))
  expect_false(is.null(res$trend_mediated_per_year))
  expect_s3_class(res$mediation_audit, "nm_thermal_mediation_audit")

  out_txt <- paste(
    utils::capture.output(call_s3("print", "nm_path_conditional_result", res)),
    collapse = "\n"
  )
  expect_true(grepl("Estimand C (mediated)", out_txt, fixed = TRUE))

  m_idx <- match(res$df$date, df$date)
  t_aligned <- df$t2m[m_idx]
  warm <- t_aligned >= 16.0
  slope_a_warm <- stats::coef(stats::lm(res$df$dispersion_normalised[warm] ~ t_aligned[warm]))[[2L]]
  slope_c_warm <- stats::coef(stats::lm(res$df$mediated_normalised[warm] ~ t_aligned[warm]))[[2L]]
  expect_gt(slope_a_warm, 1.0)
  expect_lt(abs(slope_c_warm), abs(slope_a_warm) * 0.25)

  true_e <- df$true_e_total[m_idx]
  corr_c <- stats::cor(res$df$mediated_normalised, true_e)
  corr_a <- stats::cor(res$df$dispersion_normalised, true_e)
  corr_b <- stats::cor(res$df$full_normalised, true_e)
  expect_gt(corr_c, 0.85)
  expect_gt(corr_c, corr_a + 0.05)
  expect_gt(corr_c, corr_b + 0.25)

  f_c <- call_s3("as.data.frame", "nm_path_conditional_result", res, estimand = "mediated")
  expect_equal(f_c$normalised, res$df$mediated_normalised)
})


test_that("nm_normalise_path_conditional validates overlap, missing columns, and kNN support", {
  df <- make_heating_box_data(n_days = 60L, seed = 23L)
  expect_error(
    nm_normalise_path_conditional(df, dispersion_vars = c("ws", "t2m"), thermal_vars = "t2m"),
    class = "nm_config_error"
  )
  expect_error(
    nm_normalise_path_conditional(
      df, dispersion_vars = "ws", thermal_vars = "t2m", activity_vars = "ws"
    ),
    class = "nm_config_error"
  )
  expect_error(
    nm_normalise_path_conditional(df, dispersion_vars = "missing", thermal_vars = "t2m"),
    class = "nm_data_error"
  )

  sup <- .nm_med_conditional_support_metrics(df, df, c("t2m", "ws"), k = 15L)
  expect_equal(sup$n_cond_cols, 2L)
  expect_equal(sup$k, 15L)
  expect_equal(sup$n_pool, 60L)
  expect_true(is.finite(sup$mean_knn_distance) && sup$mean_knn_distance > 0.0)
  expect_true(is.finite(sup$p95_knn_distance) && sup$p95_knn_distance >= sup$mean_knn_distance)
})


test_that("nm_normalise_tracer_ratio cancels dispersion and recovers trend", {
  df <- make_tracer_box_data(n_hours = 24L * 120L, seed = 31L)
  res <- nm_normalise_tracer_ratio(
    df,
    target = "value",
    tracer_col = "CO",
    target_bg = 5.0,
    tracer_bg = 1.5,
    min_tracer_excess = 0.5,
    reference_tracer_excess = 10.0,
    dispersion_vars = c("ws", "blh")
  )
  expect_s3_class(res, "nm_tracer_ratio_result")
  expect_lt(abs(res$trend_normalised_per_year - 15.0), 1.5)
  expect_false(is.null(res$dispersion_wrf))
  expect_gt(res$dispersion_wrf, 0.85)

  truth <- df$true_target_norm[match(res$df$date, df$date)]
  ok <- is.finite(res$df$normalised) & is.finite(truth)
  expect_gt(stats::cor(res$df$normalised[ok], truth[ok]), 0.98)

  out_txt <- paste(
    utils::capture.output(call_s3("print", "nm_tracer_ratio_result", res)),
    collapse = "\n"
  )
  expect_true(grepl("Tracer-Ratio", out_txt, fixed = TRUE))
  sm <- call_s3("summary", "nm_tracer_ratio_result", res)
  expect_s3_class(sm, "data.frame")
  expect_equal(sm$target_col, "value")
  expect_equal(sm$tracer_col, "CO")

  df_compact <- call_s3("as.data.frame", "nm_tracer_ratio_result", res, compact = TRUE)
  expect_identical(names(df_compact), c("date", "observed", "normalised", "ratio"))
})


test_that("nm_normalise_tracer_ratio handles rolling_quantile bg, chem_vars, and errors", {
  df <- make_tracer_box_data(n_hours = 24L * 60L, seed = 32L)
  res <- nm_normalise_tracer_ratio(
    df,
    target = "value",
    tracer_col = "CO",
    target_bg = "rolling_quantile",
    tracer_bg = "quantile",
    chem_vars = "ssrd",
    dispersion_vars = "ws"
  )
  expect_true(is.finite(res$target_bg_median))
  expect_true(is.finite(res$tracer_bg_median))
  expect_gte(res$masked_low_snr_fraction, 0.0)
  expect_lt(res$masked_low_snr_fraction, 0.5)

  expect_error(
    nm_normalise_tracer_ratio(df, target = "value", tracer_col = "value"),
    class = "nm_config_error"
  )
  expect_error(
    nm_normalise_tracer_ratio(df, target = "value", tracer_col = "CO", bg_quantile = 0.6),
    class = "nm_config_error"
  )
  expect_error(
    nm_normalise_tracer_ratio(df, target = "value", tracer_col = "missing_col"),
    class = "nm_data_error"
  )
})


test_that("per-year trend helper returns NA_real_ on undated series (fbb21d7)", {
  y <- seq(from = 0.0, to = 39.0, by = 1.0)
  dates <- seq(
    from = as.POSIXct("2020-01-01 00:00:00", tz = "UTC"),
    by = "1 day",
    length.out = length(y)
  )
  dated_df <- data.frame(date = dates, value = y, stringsAsFactors = FALSE)
  expect_equal(.nm_med_safe_theil_sen_per_year(dated_df), 365.25, tolerance = 1e-6)
  expect_equal(.nm_med_safe_theil_sen_per_year(y, dates = dates), 365.25, tolerance = 1e-6)

  # Undated numeric vector or non-calendar date column must return NA_real_
  undated_res <- .nm_med_safe_theil_sen_per_year(y)
  expect_true(is.numeric(undated_res) && length(undated_res) == 1L && is.na(undated_res))

  undated_df <- data.frame(date = seq_along(y), value = y, stringsAsFactors = FALSE)
  undated_df_res <- .nm_med_safe_theil_sen_per_year(undated_df)
  expect_true(is.numeric(undated_df_res) && length(undated_df_res) == 1L && is.na(undated_df_res))
})
