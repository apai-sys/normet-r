# Tests for the prep/model/pipeline v2 port (normet-py prep-model-eval-v2):
# dedup/strict covariates, split-local interpolation, tz-aware date features,
# gap-aware lag diagnostics, AQ screening and met physics, feature order and
# permutation importance, model metadata, LightGBM objectives/weights, and the
# pipeline's cross-fit and uncertainty modes.

T0 <- as.POSIXct("2023-01-01 00:00:00", tz = "UTC")

make_hourly <- function(n = 120, seed = 42) {
  set.seed(seed)
  idx <- seq_len(n) - 1L
  data.frame(
    date = T0 + 3600 * idx,
    ws = pmax(0.2, 3 + 1.5 * sin(idx / 12) + stats::rnorm(n, 0, 0.3)),
    wd = (idx * 15) %% 360,
    temp = 15 + 5 * sin(idx / 24) + stats::rnorm(n, 0, 0.5),
    noise = stats::rnorm(n)
  )
}

# ---------------------------------------------------------------- preparation

test_that("duplicate timestamps follow the deduplicate mode", {
  df <- make_hourly(12)
  dup <- df[3, , drop = FALSE]
  dup$ws <- df$ws[3] + 10
  df_dup <- rbind(df, dup)

  expect_error(
    nm_prepare_data(df_dup, "ws", c("temp"), deduplicate = "raise"),
    "duplicate"
  )
  log_lines <- utils::capture.output(
    kept <- nm_prepare_data(df_dup, "ws", "temp", deduplicate = NULL, verbose = FALSE)
  )
  expect_match(paste(log_lines, collapse = " "), "duplicate")
  expect_equal(nrow(kept), nrow(df_dup))

  first <- nm_prepare_data(df_dup, "ws", "temp", deduplicate = "first", verbose = FALSE)
  last <- nm_prepare_data(df_dup, "ws", "temp", deduplicate = "last", verbose = FALSE)
  mean_d <- nm_prepare_data(df_dup, "ws", "temp", deduplicate = "mean", verbose = FALSE)
  expect_equal(nrow(first), nrow(df))
  expect_equal(nrow(last), nrow(df))
  expect_equal(nrow(mean_d), nrow(df))

  ts <- df$date[3]
  expect_equal(first$value[first$date == ts], df$ws[3])
  expect_equal(last$value[last$date == ts], df$ws[3] + 10)
  expect_equal(mean_d$value[mean_d$date == ts], df$ws[3] + 5)
})

test_that("strict_covariates errors on a missing external covariate", {
  df <- make_hourly(10)
  df$temp <- NULL
  relaxed <- nm_check_data(df, c("ws", "temp"), "ws", strict_covariates = FALSE)
  expect_true("value" %in% names(relaxed))
  expect_equal(relaxed$value, df$ws)
  expect_false("temp" %in% names(relaxed))
  expect_error(
    nm_check_data(df, c("ws", "temp"), "ws", strict_covariates = TRUE),
    "temp"
  )
})

test_that("time_interp stays inside splits and falls back past max_gap", {
  n <- 20
  dates <- T0 + 3600 * (0:(n - 1))
  x <- (0:(n - 1)) * 10
  sets <- c(rep("training", 9), rep("testing", 11))
  x[1] <- NA # leading: training median
  x[4] <- NA # interior training gap: 30
  x[9] <- NA # cross-split gap: training median
  x[10] <- NA
  x[13:15] <- NA # testing gap len 3 > max_gap 2: training median
  x[17] <- NA # interior testing gap len 1: 160
  x[20] <- NA # trailing: training median

  out <- nm_impute_values(
    data.frame(date = dates, x = x, set = sets),
    dropna = FALSE, strategy = "time_interp", max_gap = 2
  )
  expect_equal(out$x[4], 30)
  expect_equal(out$x[17], 160)
  train_med <- stats::median(c(10, 20, 30, 40, 50, 60, 70))
  expect_equal(out$x[c(1, 9, 10, 13, 14, 15, 20)], rep(train_med, 7))

  # A testing-side value cannot move a training/cross-split fill.
  pert <- data.frame(date = dates, x = x, set = sets)
  pert$x[11] <- 9999
  out_pert <- nm_impute_values(pert, dropna = FALSE, strategy = "time_interp", max_gap = 2)
  expect_equal(out_pert$x[c(9, 10)], rep(train_med, 2))
})

test_that("random splits interpolate the whole series; time splits stay leak-free", {
  n <- 60
  dates <- T0 + 3600 * (0:(n - 1))
  x <- as.numeric(0:(n - 1))
  x[51:56] <- NA
  df <- data.frame(date = dates, value = seq(10, 20, length.out = n), x = x)

  out_random <- nm_prepare_data(
    df, "value", "x", split_method = "random", impute = "time_interp",
    max_gap = 6, seed = 5, verbose = FALSE
  )
  x_random <- out_random$x[order(out_random$date)]
  expect_equal(x_random[51:56], as.numeric(50:55))

  x_ts <- x
  x_ts[44:47] <- NA
  df_ts <- data.frame(date = dates, value = seq(10, 20, length.out = n), x = x_ts)
  out_ts <- nm_prepare_data(
    df_ts, "value", "x", split_method = "ts", impute = "time_interp",
    max_gap = 6, verbose = FALSE
  )
  out_ts <- out_ts[order(out_ts$date), , drop = FALSE]
  train_med <- stats::median(0:42)
  expect_equal(out_ts$x[44:47], rep(train_med, 4))
})

test_that("calendar features are UTC by default and local on request", {
  ts <- as.POSIXct("2023-06-15 01:00:00", tz = "Asia/Shanghai")
  df <- data.frame(date = ts)

  utc <- nm_add_date_variables(df)
  local <- nm_add_date_variables(df, local_time = TRUE)
  expect_equal(utc$date_unix, as.numeric(ts))
  expect_equal(local$date_unix, as.numeric(ts))
  expect_equal(utc$hour, 17L)
  expect_equal(utc$day_julian, 165)
  expect_equal(as.character(utc$weekday), "Wed")
  expect_equal(local$hour, 1L)
  expect_equal(local$day_julian, 166)
  expect_equal(as.character(local$weekday), "Thu")

  raw <- df
  raw$value <- 1
  raw$ws <- 2
  prep_local <- nm_prepare_data(
    raw, "value", "ws", split_method = "ts", impute = "none",
    local_time = TRUE, verbose = FALSE
  )
  prep_utc <- nm_prepare_data(
    raw, "value", "ws", split_method = "ts", impute = "none", verbose = FALSE
  )
  expect_equal(prep_local$hour, 1L)
  expect_equal(prep_utc$hour, 17L)
})

# ------------------------------------------------------------ feature engineering

test_that("freq-aware lag, rolling and lag diagnostics keep gap spacing", {
  df <- make_hourly(30)
  df_gap <- df[-6, , drop = FALSE]

  lag_df <- nm_add_lag_features(df_gap, "ws", 1, freq = "hour")
  expect_true(is.na(lag_df$ws_lag1[lag_df$date == df$date[7]]))
  expect_equal(lag_df$ws_lag1[lag_df$date == df$date[8]], df$ws[7])

  roll_default <- nm_add_rolling_features(
    df_gap, "ws", 3, "mean", causal = TRUE, freq = "hour"
  )
  expect_true(is.na(roll_default$ws_roll3_mean[roll_default$date == df$date[8]]))

  roll_mp2 <- nm_add_rolling_features(
    df_gap, "ws", 3, "mean", min_periods = 2, causal = TRUE, freq = "hour"
  )
  expect_equal(
    roll_mp2$ws_roll3_mean[roll_mp2$date == df$date[8]],
    mean(df$ws[c(7, 8)])
  )

  diag <- nm_analyze_lag(
    make_hourly(120)[-c(21, 22), , drop = FALSE],
    target = "ws", driver = "temp", max_lag = 12, freq = "hour"
  )
  expect_s3_class(diag, "nm_lag_diagnostics")
  expect_equal(nrow(diag$acf), 13)
  expect_true(all(is.finite(diag$acf$value)))
})

test_that("screening flags negatives, flatlines, bounds and IQR outliers", {
  df <- make_hourly(30)
  df$t2m <- 20
  df$d2m <- 10
  df$rh <- 60
  df$blh <- 500
  df$value <- df$ws
  df$value[1] <- -5
  df$value[6:13] <- 42.123
  df$rh[3] <- 150
  df$value[21] <- 5000

  expect_true("rh" %in% names(DEFAULT_MET_BOUNDS))

  screened <- nm_screen_aq_data(
    df, "value", negative_action = "nan", flatline_window = 6,
    bounds = list(rh = DEFAULT_MET_BOUNDS$rh), iqr_multiplier = 3,
    return_flags = TRUE
  )
  cleaned <- screened$data
  flags <- screened$flags
  expect_true(is.na(cleaned$value[1]))
  expect_true(all(is.na(cleaned$value[6:13])))
  expect_true(is.na(cleaned$rh[3]))
  expect_true(is.na(cleaned$value[21]))
  expect_true(flags$flag_negative[1])
  expect_true(all(flags$flag_flatline[6:13]))
  expect_true(flags$flag_met_bounds[3])
  expect_true(flags$flag_any[21])

  dropped <- nm_screen_aq_data(df, "value", negative_action = "drop")
  expect_false(any(dropped$value < 0, na.rm = TRUE))
  clipped <- nm_screen_aq_data(df, "value", negative_action = "clip")
  expect_equal(clipped$value[1], 0)
})

test_that("screening groups runs and IQR fences per station", {
  dates <- T0 + 3600 * (0:47)
  station <- rep(c("A", "B"), 24)
  a_rows <- station == "A"
  value <- ifelse(a_rows, 10, seq_len(48) + 100)
  df <- data.frame(date = dates, station = station, value = value)

  global <- nm_screen_aq_data(df, "value", flatline_window = 6, return_flags = TRUE)
  grouped <- nm_screen_aq_data(
    df, "value", flatline_window = 6, group_col = "station", return_flags = TRUE
  )
  expect_equal(sum(global$flags$flag_flatline[a_rows]), 0)
  expect_equal(sum(grouped$flags$flag_flatline[a_rows]), sum(a_rows))

  a_idx <- which(a_rows)
  b_idx <- which(!a_rows)
  value2 <- numeric(48)
  value2[a_idx] <- ifelse(seq_along(a_idx) %% 2 == 0, 9, 11)
  value2[b_idx] <- ifelse(seq_along(b_idx) %% 2 == 0, 4999, 5001)
  value2[a_idx[1]] <- 100
  df2 <- data.frame(date = dates, station = station, value = value2)
  iqr_global <- nm_screen_aq_data(df2, "value", iqr_multiplier = 3, return_flags = TRUE)
  iqr_grouped <- nm_screen_aq_data(
    df2, "value", iqr_multiplier = 3, group_col = "station", return_flags = TRUE
  )
  expect_false(iqr_global$flags$flag_iqr_outlier[a_idx[1]])
  expect_true(iqr_grouped$flags$flag_iqr_outlier[a_idx[1]])

  expect_error(nm_screen_aq_data(df, "value", group_col = "site"), "Group column")
})

test_that("met physics features are consistent across Celsius and Kelvin", {
  df <- make_hourly(30)
  df$t2m <- 20
  df$d2m <- 10
  df$rh <- 60
  df$blh <- 500

  with_rh <- nm_add_met_physics_features(
    df[, c("ws", "wd", "blh", "t2m", "d2m", "rh")], temp_unit = "auto"
  )
  expect_true(all(c("u_wind", "v_wind", "ventilation_coef", "vpd", "dewpoint_depression") %in%
    names(with_rh)))
  expect_equal(with_rh$ventilation_coef, df$ws * 500)

  phys_c <- nm_add_met_physics_features(df[, c("ws", "wd", "blh", "t2m", "d2m")])
  df_k <- df[, c("ws", "wd", "blh", "t2m", "d2m")]
  df_k$t2m <- df_k$t2m + 273.15
  df_k$d2m <- df_k$d2m + 273.15
  phys_k <- nm_add_met_physics_features(df_k)

  expect_true(all(c("vpd", "dewpoint_depression", "rh_derived") %in% names(phys_c)))
  expect_equal(phys_c$dewpoint_depression, rep(10, nrow(df)), tolerance = 1e-9)
  expect_equal(phys_k$dewpoint_depression, rep(10, nrow(df)), tolerance = 1e-9)
  expect_equal(phys_c$vpd, phys_k$vpd, tolerance = 1e-5)
  expect_equal(phys_c$rh_derived, phys_k$rh_derived, tolerance = 1e-4)
  expect_true(all(phys_c$rh_derived > 0 & phys_c$rh_derived <= 100))

  # The meteorological convention: wind from the east has u < 0.
  east <- nm_add_met_physics_features(data.frame(ws = 2, wd = 90))
  expect_equal(east$u_wind, -2, tolerance = 1e-12)
  expect_equal(east$v_wind, 0, tolerance = 1e-12)
})

# ------------------------------------------------------------- model evaluation

test_that("feature order, strict prediction and permutation importance", {
  skip_if_not_installed("lightgbm")
  df <- make_hourly(120)
  df$set <- c(rep("training", 80), rep("testing", 40))
  df$value <- 3 * df$ws + 0.5 * df$temp

  model <- stats::lm(value ~ ws + temp + noise, data = df[df$set == "training", ])
  attr(model, "feature_names") <- c("ws", "temp", "noise")

  expect_equal(nm_model_feature_names(model), c("ws", "temp", "noise"))
  expect_equal(length(nm_predict(model, df, strict_features = TRUE)), nrow(df))
  expect_error(
    nm_predict(model, df[, setdiff(names(df), "temp")], strict_features = TRUE),
    "temp"
  )

  imp <- nm_permutation_importance(
    df, model, target = "value", subset = "testing", metric = "RMSE",
    n_repeats = 5, block_size = 4, seed = 7
  )
  expect_equal(
    names(imp),
    c("variable", "importance_mean", "importance_std", "baseline_score", "metric")
  )
  ws_imp <- imp$importance_mean[imp$variable == "ws"]
  noise_imp <- imp$importance_mean[imp$variable == "noise"]
  expect_gt(ws_imp, noise_imp)
  expect_equal(noise_imp, 0, tolerance = 1e-9)

  df_log <- df
  df_log$value <- log1p(exp(0.02 * df$ws))
  model_log <- stats::lm(value ~ ws + temp + noise, data = df_log[df_log$set == "training", ])
  attr(model_log, "feature_names") <- c("ws", "temp", "noise")
  imp_r2 <- nm_permutation_importance(
    df_log, model_log, target = "value", metric = "R2",
    n_repeats = 3, log_transform = TRUE, seed = 7
  )
  expect_true(all(imp_r2$metric == "R2"))
})

test_that("LightGBM objectives, sample weights and native NaN are accepted", {
  skip_if_not_installed("lightgbm")
  df <- make_hourly(80)
  df$value <- pmax(40 - 2 * df$ws + 0.8 * df$temp, 0)
  prep <- nm_prepare_data(df, "value", c("ws", "temp"), verbose = FALSE)
  cfg <- list(n_trials = 1, cv_folds = 2, nrounds = 10, num_leaves_min = 5, num_leaves_max = 10)

  quant <- nm_train_lgb(
    prep, "value", c("ws", "temp"), model_config = c(cfg, list(objective = "quantile", alpha = 0.9)),
    verbose = FALSE
  )
  expect_equal(attr(quant, "objective"), "quantile")
  expect_true(all(nm_predict(quant, prep) >= 0))

  weighted <- nm_train_lgb(
    prep, "value", c("ws", "temp"), model_config = cfg, verbose = FALSE,
    sample_weight = rep(1, nrow(prep))
  )
  expect_equal(length(nm_predict(weighted, prep)), nrow(prep))

  native <- nm_train_lgb(
    prep, "value", c("ws", "temp"), model_config = cfg, verbose = FALSE, native_nan = TRUE
  )
  expect_true(isTRUE(attr(native, "native_nan")))
  expect_equal(length(nm_predict(native, prep)), nrow(prep))

  expect_error(
    nm_train_lgb(prep, "value", c("ws", "temp"), model_config = cfg,
      verbose = FALSE, sample_weight = rep(-1, nrow(prep))),
    "non-negative"
  )
  expect_error(
    nm_train_lgb(prep, "value", c("ws", "temp"),
      model_config = c(cfg, list(objective = "quantile", alpha = 1.5)), verbose = FALSE),
    "alpha"
  )
  log_lines <- utils::capture.output(
    nm_train_lgb(prep, "value", c("ws", "temp"),
      model_config = c(cfg, list(not_a_key = 1)), verbose = FALSE)
  )
  expect_match(paste(log_lines, collapse = " "), "unsupported model_config")
})

test_that("models carry a JSON metadata sidecar", {
  skip_if_not_installed("lightgbm")
  df <- make_hourly(60)
  df$value <- 40 - 2 * df$ws + 0.8 * df$temp
  prep <- nm_prepare_data(df, "value", c("ws", "temp"), verbose = FALSE)
  model <- nm_train_lgb(
    prep, "value", c("ws", "temp"),
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 5),
    verbose = FALSE
  )
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  path <- nm_save_model(
    model, path = tmp, filename = "model.rds", verbose = FALSE,
    metadata = list(log_transform = FALSE, smearing_factor = 1.2)
  )
  expect_true(file.exists(paste0(path, ".meta.json")))

  meta <- nm_load_model_metadata(path = tmp, filename = "model.rds")
  expect_equal(meta$backend, "lightgbm")
  expect_equal(meta$features, c("ws", "temp"))
  expect_equal(meta$metadata$smearing_factor, 1.2)
  expect_false(is.null(meta$saved_at))

  loaded <- nm_load_model(
    path = tmp, filename = "model.rds", backend = "lightgbm",
    return_metadata = TRUE, verbose = FALSE
  )
  expect_s3_class(loaded$model, "lgb.Booster")
  expect_equal(loaded$metadata$metadata$log_transform, FALSE)
  expect_null(nm_load_model_metadata(path = tmp, filename = "absent.rds"))
})

# ------------------------------------------------------------------- pipelines

test_that("do_all cross_fit returns an out-of-fold result", {
  skip_if_not_installed("lightgbm")
  df <- make_hourly(90)
  df$value <- pmax(40 - 2 * df$ws + 0.8 * df$temp, 0)
  out <- nm_do_all(
    df, target = "value", covariates = c("ws", "temp", "hour"),
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 5),
    n_samples = 2, seed = 42, verbose = FALSE,
    cross_fit = TRUE, cv_folds = 2, impute = "train_median"
  )
  expect_s3_class(out$model, "nm_crossfit_result")
  expect_true("normalised" %in% names(out$res))
  expect_true("observed" %in% names(out$res))
  expect_true(nrow(out$model$oof_metrics) >= 2)
})

test_that("do_all passes impute and embargo into the prepared frame", {
  skip_if_not_installed("lightgbm")
  df <- make_hourly(90)
  df$value <- pmax(40 - 2 * df$ws + 0.8 * df$temp, 0)
  df$ws[5] <- NA
  out <- nm_do_all(
    df, target = "value", covariates = c("ws", "temp"),
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 5),
    n_samples = 2, seed = 42, verbose = FALSE, impute = "train_median"
  )
  expect_false(anyNA(out$df_prep$ws))
  expect_equal(nrow(out$df_prep), nrow(df))
})

test_that("do_all_unc supports block bootstrap and both CI methods", {
  skip_if_not_installed("lightgbm")
  df <- make_hourly(80)
  df$value <- pmax(40 - 2 * df$ws + 0.8 * df$temp, 0)
  cfg <- list(n_trials = 1, cv_folds = 2, nrounds = 5)

  boot <- nm_do_all_unc(
    df, target = "value", covariates = c("ws", "temp"),
    model_config = cfg, n_models = 2, n_samples = 2, seed = 11,
    verbose = FALSE, unc_method = "block_bootstrap", block_length = 12,
    weighted_method = "uniform"
  )
  expect_true(all(c("observed", "mean", "weighted", "lower_bound", "upper_bound") %in%
    names(boot$res)))
  expect_equal(nrow(boot$res), nrow(df))
  expect_true(all(boot$res$weighted == boot$res$mean, na.rm = TRUE))

  boot_t <- nm_do_all_unc(
    df, target = "value", covariates = c("ws", "temp"),
    model_config = cfg, n_models = 3, n_samples = 2, seed = 11,
    verbose = FALSE, unc_method = "block_bootstrap", block_length = 12,
    ci_method = "student_t"
  )
  expect_true(all(boot_t$res$lower_bound <= boot_t$res$mean, na.rm = TRUE))
  expect_true(all(boot_t$res$mean <= boot_t$res$upper_bound, na.rm = TRUE))

  expect_error(
    nm_do_all_unc(df, target = "value", covariates = c("ws", "temp"),
      n_models = 1, verbose = FALSE, unc_method = "nope"),
    "unc_method"
  )
  expect_error(
    nm_do_all_unc(df, target = "value", covariates = c("ws", "temp"),
      n_models = 1, verbose = FALSE, ci_method = "nope"),
    "ci_method"
  )
  expect_error(
    nm_do_all_unc(df, target = "value", covariates = c("ws", "temp"),
      n_models = 1, verbose = FALSE, weighted_method = "nope"),
    "weighted_method"
  )
})

test_that("do_all_unc crossfit_ensemble pools OOF metrics", {
  skip_if_not_installed("lightgbm")
  df <- make_hourly(80)
  df$value <- pmax(40 - 2 * df$ws + 0.8 * df$temp, 0)
  out <- nm_do_all_unc(
    df, target = "value", covariates = c("ws", "temp"),
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 5),
    n_models = 2, n_samples = 2, seed = 13, verbose = FALSE,
    unc_method = "crossfit_ensemble", cv_folds = 2, weighted_method = "rmse"
  )
  expect_true("weight" %in% names(out$mod_stats))
  expect_true(all(c("observed", "mean", "weighted") %in% names(out$res)))
})

test_that("multisite runs use a pooled reference pool", {
  skip_if_not_installed("lightgbm")
  set.seed(3)
  n <- 60
  sites <- rep(c("A", "B"), each = n)
  df <- data.frame(
    date = rep(T0 + 3600 * (0:(n - 1)), 2),
    site = sites,
    ws = stats::runif(2 * n, 1, 8),
    temp = stats::rnorm(2 * n, 15, 2)
  )
  df$value <- pmax(40 - 2 * df$ws + 0.8 * df$temp + ifelse(df$site == "A", 5, -5), 0)

  out <- nm_do_all_multisite(
    df, "site", target = "value", covariates = c("ws", "temp"),
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 5),
    n_samples = 2, seed = 42, verbose = FALSE, n_cores = 2,
    reference_pool = "pooled"
  )
  expect_equal(sort(unique(out$site)), c("A", "B"))
  expect_true("normalised" %in% names(out))
  expect_error(
    nm_do_all_multisite(df, "site", target = "value", covariates = c("ws", "temp"),
      on_error = "explode"),
    "on_error"
  )
  expect_error(
    nm_do_all_multisite(df, "site", target = "value", covariates = c("ws", "temp"),
      reference_pool = 5),
    "reference_pool"
  )
})


test_that("nm_cv_score maps impute='median' to train-only median and forwards n_cores", {
  n <- 30L
  df <- data.frame(
    date = T0 + 3600 * (seq_len(n) - 1L),
    value = seq_len(n) * 1.0,
    x = c(rep(10, 20), rep(1e6, 10))
  )
  df$x[c(5, 25)] <- NA_real_

  seen_med <- list()
  seen_cores <- list()
  local_mocked_bindings(
    nm_train_model = function(df, target = "value", covariates = NULL,
                              model_config = NULL, backend = "lightgbm",
                              seed = 1, verbose = TRUE, cache_dir = NULL,
                              sample_weight = NULL, native_nan = FALSE,
                              n_cores = NULL) {
      seen_med[[length(seen_med) + 1L]] <<- df$x
      seen_cores[[length(seen_cores) + 1L]] <<- n_cores
      structure(list(mean_y = mean(df[[target]])), class = "mock_cv_model")
    },
    nm_predict = function(model, newdata, verbose = FALSE, ...) {
      rep(model$mean_y, nrow(newdata))
    }
  )

  nm_cv_score(
    df, target = "value", covariates = "x", strategy = "walk_forward",
    n_splits = 2, test_size = 5, impute = "median", n_cores = 2L
  )
  med_seen <- seen_med
  expect_true(length(seen_cores) == 2L)
  expect_true(all(vapply(seen_cores, identical, logical(1), 2L)))

  # Training fill in fold 1 (train rows 1:20, test rows 21:25 with x = 1e6)
  # must equal 10 (the training median), never pulled upward by validation rows.
  expect_equal(med_seen[[1L]][5L], 10)

  seen_med <- list()
  nm_cv_score(
    df, target = "value", covariates = "x", strategy = "walk_forward",
    n_splits = 2, test_size = 5, impute = "train_median", n_cores = 2L
  )
  expect_identical(med_seen, seen_med)
})


test_that("nm_load_model supports direct file path, directory discovery and ambiguity errors", {
  skip_if_not_installed("lightgbm")
  df <- make_hourly(60)
  df$value <- 40 - 2 * df$ws + 0.8 * df$temp
  prep <- nm_prepare_data(df, "value", c("ws", "temp"), verbose = FALSE)
  model <- nm_train_lgb(
    prep, "value", c("ws", "temp"),
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 5),
    verbose = FALSE
  )
  expected_preds <- nm_predict(model, prep)

  tmp <- tempfile("nmload_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  saved <- nm_save_model(
    model, path = tmp, filename = "custom.rds", verbose = FALSE,
    metadata = list(log_transform = FALSE)
  )

  # 1. Directory discovery with default filename ("automl" absent, unique .rds)
  loaded_dir <- nm_load_model(tmp, backend = "lightgbm", verbose = FALSE)
  expect_equal(nm_predict(loaded_dir, prep), expected_preds)

  # 2. Directory discovery with filename = NULL and metadata sidecar
  loaded_null <- nm_load_model(
    tmp, filename = NULL, backend = "lightgbm",
    return_metadata = TRUE, verbose = FALSE
  )
  expect_equal(nm_predict(loaded_null$model, prep), expected_preds)
  expect_equal(loaded_null$metadata$features, c("ws", "temp"))

  # 3. Direct file path (ignores default filename) + metadata
  loaded_file <- nm_load_model(
    saved, backend = "lightgbm", return_metadata = TRUE, verbose = FALSE
  )
  expect_equal(nm_predict(loaded_file$model, prep), expected_preds)
  expect_equal(loaded_file$metadata$metadata$log_transform, FALSE)

  # 4. Explicit missing filename does NOT silently fall back to custom.rds
  expect_error(
    nm_load_model(tmp, filename = "absent.rds", backend = "lightgbm", verbose = FALSE),
    "File not found"
  )

  # 5. Multiple model files in directory -> clear error unless filename given
  nm_save_model(model, path = tmp, filename = "second.rds", verbose = FALSE)
  expect_error(
    nm_load_model(tmp, backend = "lightgbm", verbose = FALSE),
    "Several model files.*custom\\.rds.*second\\.rds"
  )
  expect_error(
    nm_load_model(tmp, filename = NULL, backend = "lightgbm", verbose = FALSE),
    "Several model files"
  )
  chosen <- nm_load_model(tmp, filename = "second.rds", backend = "lightgbm", verbose = FALSE)
  expect_equal(nm_predict(chosen, prep), expected_preds)

  # 6. Backward compatibility with legacy "automl" filename
  legacy_dir <- file.path(tmp, "legacy")
  dir.create(legacy_dir)
  nm_save_model(model, path = legacy_dir, filename = "automl", verbose = FALSE)
  loaded_legacy <- nm_load_model(legacy_dir, backend = "lightgbm", verbose = FALSE)
  expect_equal(nm_predict(loaded_legacy, prep), expected_preds)

  # 7. Discovery also recognises a unique .txt model file
  txt_dir <- file.path(tmp, "txt_only")
  dir.create(txt_dir)
  txt_file <- file.path(txt_dir, "booster.txt")
  writeLines("dummy", txt_file)
  expect_equal(
    normalizePath(normet:::.nm_discover_model_file(txt_dir, NULL)),
    normalizePath(txt_file)
  )

  # 8. Empty directory errors cleanly
  empty_dir <- file.path(tmp, "empty")
  dir.create(empty_dir)
  expect_error(
    nm_load_model(empty_dir, backend = "lightgbm", verbose = FALSE),
    "File not found"
  )
})
