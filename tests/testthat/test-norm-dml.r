# Orthogonal partially linear Double-ML meteorological normalisation.
# Translates normet-py's tests/test_first_principles_methods.py (the DML
# tests) and its back-transform assertions to this package's R API.

dml_hour_dates <- function(n, start = "2023-01-01") {
  as.POSIXct(start, tz = "UTC") + 3600 * (seq_len(n) - 1L)
}

dml_fast_cfg <- list(
  n_trials = 1, cv_folds = 2, nrounds = 15,
  early_stopping_rounds = 5, deterministic = TRUE
)


test_that("nm_dml_normalise preserves an emission event out of fold", {
  skip_if_not_installed("lightgbm")
  set.seed(11)
  n <- 24 * 60
  dates <- dml_hour_dates(n)
  hour <- as.integer(format(dates, "%H", tz = "UTC"))
  ws <- 4 + 1.5 * sin(2 * pi * hour / 24) + rnorm(n, 0, 0.2)
  blh <- 800 + 300 * sin(2 * pi * hour / 24) + rnorm(n, 0, 20)
  t2m <- 12 + 5 * sin(2 * pi * (hour - 9) / 24) + rnorm(n, 0, 0.3)
  emission <- rep(20, n)
  event <- seq_len(n) > 24 * 35 & seq_len(n) <= 24 * 45
  emission[event] <- 20 * 0.65
  weather <- 1 + 0.08 * (ws - 4) / 1.5 - 0.0002 * (blh - 800) / 100 +
    0.01 * (t2m - 12) / 2
  observed <- emission * weather + rnorm(n, 0, 0.2)
  df <- data.frame(
    date = dates, value = observed, ws = ws, blh = blh, t2m = t2m, hour = hour,
    day_julian = as.integer(format(dates, "%j", tz = "UTC"))
  )

  fit <- function() {
    # lightgbm's startup emits "RhpcBLASctl not found" once per booster; it is
    # not a result of this call, so keep it out of the suite's warning count.
    suppressWarnings(nm_dml_normalise(
      df, target = "value",
      covariates = c("ws", "blh", "t2m", "hour", "day_julian"),
      variables_resample = c("ws", "blh", "t2m"),
      model_config = dml_fast_cfg, cutoff_days = 25, n_splits = 3, embargo = 12,
      n_samples = 30, paired = "additive", return_mc_se = TRUE,
      sampling = "balanced", seed = 11, n_cores = 1
    ))
  }
  res <- fit()

  expect_s3_class(res, "nm_dml_result")
  expect_equal(nrow(res$normalised), n)
  expect_equal(length(unique(res$normalised$date)), n)
  expect_true(all(c(
    "date", "observed", "normalised", "mc_se", "factual",
    "weather_effect", "paired", "fold"
  ) %in% colnames(res$normalised)))
  expect_false(anyNA(res$normalised$normalised))
  expect_setequal(as.character(res$oof_metrics$fold), c("0", "1", "2", "all"))
  expect_equal(nrow(res$oof_metrics), 4L)
  expect_equal(sum(res$oof_metrics$n_test[res$oof_metrics$fold != "all"]), n)
  expect_length(res$fold_models, 3)
  expect_equal(res$embargo, 12L)
  expect_equal(res$n_splits, 3)
  # 2 * 60 days / 25-day cutoff = 4.8 -> 5 harmonics.
  expect_equal(res$n_harmonics, 5)
  expect_equal(res$paired_mode, "additive")
  # The slow time covariates feed the nuisance baseline only, never the trees.
  features <- attr(res$fold_models[[1]], "feature_names")
  expect_false("day_julian" %in% features)
  expect_false("date_unix" %in% features)
  expect_true(all(c("ws", "blh", "t2m", "hour") %in% features))

  pre <- seq_len(n) < 24 * 35
  post <- seq_len(n) > 24 * 45
  observed_drop <- 1 - mean(observed[event]) / mean(observed[pre])
  expect_gt(observed_drop, 0.3)
  norm <- res$normalised$normalised
  # The level keeps a substantial share of the drop (the low-pass budget
  # smooths a ten-day event, so the paired series is the sharper check) ...
  expect_gt(1 - mean(norm[event]) / mean(norm[pre]), 0.5 * observed_drop)
  # ... the paired anomaly series preserves the event almost exactly and
  # returns to the pre-event level afterwards.
  paired <- res$normalised$paired
  expect_lt(mean(paired[event]) / mean(paired[pre]), 1 - 0.8 * observed_drop)
  expect_lt(abs(mean(paired[post]) / mean(paired[pre]) - 1), 0.05)

  expect_output(print(res), "nm_dml_result")

  # Same seed reproduces the whole out-of-fold series.
  res_again <- fit()
  expect_equal(res_again$normalised$normalised, norm, tolerance = 1e-12)
  expect_equal(res_again$oof_metrics$RMSE, res$oof_metrics$RMSE, tolerance = 1e-12)
})


test_that("nm_dml_normalise aggregates on the original scale and smears once", {
  skip_if_not_installed("lightgbm")
  set.seed(5)
  n <- 24 * 40
  dates <- dml_hour_dates(n)
  hour <- as.integer(format(dates, "%H", tz = "UTC"))
  ws <- 4 + 1.2 * sin(2 * pi * hour / 24) + rnorm(n, 0, 0.2)
  blh <- 900 + 250 * sin(2 * pi * hour / 24) + rnorm(n, 0, 20)
  t2m <- 14 + 4 * sin(2 * pi * (hour - 9) / 24) + rnorm(n, 0, 0.3)
  level <- 15 * (1 + 0.06 * (ws - 4) - 0.00015 * (blh - 900) + 0.008 * (t2m - 14))
  observed <- exp(log(level) + rnorm(n, 0, 0.05))
  df <- data.frame(
    date = dates, value = observed, ws = ws, blh = blh, t2m = t2m, hour = hour,
    day_julian = as.integer(format(dates, "%j", tz = "UTC")),
    date_unix = as.numeric(dates)
  )

  fit <- function(bt) {
    suppressWarnings(nm_dml_normalise(
      df, target = "value",
      covariates = c("ws", "blh", "t2m", "day_julian", "hour", "date_unix"),
      variables_resample = c("ws", "blh", "t2m"),
      model_config = dml_fast_cfg, cutoff_days = 20, n_splits = 2, embargo = 10,
      n_samples = 12, paired = "log_ratio", sampling = "balanced",
      return_mc_se = TRUE, return_quantiles = c(0.1, 0.9), seed = 5,
      n_cores = 1, log_transform = TRUE, back_transform = bt
    ))
  }
  geo <- fit("geometric")
  arith <- fit("arithmetic")

  # `day_julian` is a linear day counter and must stay out of the tree's
  # split space alongside `date_unix` and `year`.
  features <- attr(arith$fold_models[[1]], "feature_names")
  expect_false("day_julian" %in% features)
  expect_false("date_unix" %in% features)

  g <- geo$normalised$normalised
  a <- arith$normalised$normalised
  # Averaging expm1(m + z_i) is at least expm1(m + mean z_i) by Jensen; when
  # the fold returned the log-space mean for both, back_transform was a no-op.
  expect_false(isTRUE(all.equal(a, g, tolerance = 1e-9)))
  expect_true(all(a >= g - 1e-9))
  expect_gt(mean(a - g), 1e-6)

  expect_true(all(arith$normalised$q100 <= arith$normalised$q900))
  expect_true(all(is.finite(arith$normalised$mc_se)))
  expect_true(all(c("factual", "weather_effect", "paired") %in% colnames(arith$normalised)))

  # Smearing is the arithmetic level multiplied by the Duan factor exactly
  # once: (level + 1) scales by phi per fold, not phi squared.
  smear <- fit("smearing")
  expect_length(smear$smearing_factors, 2)
  phi_by_fold <- stats::setNames(smear$smearing_factors, c("0", "1"))
  phi_rows <- as.numeric(phi_by_fold[as.character(smear$normalised$fold)])
  smear_vals <- smear$normalised$normalised
  expect_equal(smear_vals + 1, phi_rows * (a + 1), tolerance = 1e-9)
})


# A small meteorologically driven frame for the option-forwarding tests: the
# resampling pool has real covariate variance, which is what lets the engine's
# control variate and Markov bridge act.
dml_weather_frame <- function(n = 24 * 24, seed = 42) {
  set.seed(seed)
  dates <- dml_hour_dates(n)
  hour <- as.integer(format(dates, "%H", tz = "UTC"))
  ws <- 4 + 1.2 * sin(2 * pi * hour / 24) + rnorm(n, 0, 0.5)
  blh <- 900 + 250 * sin(2 * pi * hour / 24) + rnorm(n, 0, 40)
  t2m <- 14 + 4 * sin(2 * pi * (hour - 9) / 24) + rnorm(n, 0, 0.8)
  level <- 15 * (1 + 0.06 * (ws - 4) - 0.00015 * (blh - 900) + 0.008 * (t2m - 14))
  data.frame(
    date = dates, value = level + rnorm(n, 0, 0.2),
    ws = ws, blh = blh, t2m = t2m, hour = hour
  )
}


test_that("nm_dml_normalise validates block_mode and max_gap like normet-py", {
  df <- data.frame(date = dml_hour_dates(3), value = c(1, 2, 3), x = c(1, 2, 3))

  # An invalid block_mode must raise, not silently degrade to iid blocks.
  expect_error(
    nm_dml_normalise(df, covariates = "x", block_mode = "iid"),
    "`block_mode` must be 'independent' or 'markov'"
  )
  expect_error(
    nm_dml_normalise(df, covariates = "x", block_mode = c("independent", "markov")),
    "`block_mode` must be 'independent' or 'markov'"
  )
  # The shared engine's impute_values() rejects a negative max_gap even on the
  # per-fold time_interp path.
  expect_error(
    nm_dml_normalise(df, covariates = "x", impute = "time_interp", max_gap = -1),
    "`max_gap` must be a non-negative number or NULL"
  )
})


test_that("nm_dml_normalise forwards control_variates to the fold engine", {
  skip_if_not_installed("lightgbm")
  df <- dml_weather_frame()
  fit <- function(cv) {
    suppressWarnings(nm_dml_normalise(
      df, covariates = c("ws", "blh", "t2m", "hour"),
      variables_resample = c("ws", "blh", "t2m"),
      model_config = dml_fast_cfg, cutoff_days = 20, n_splits = 2, embargo = 6,
      n_samples = 6, sampling = "balanced", seed = 7, n_cores = 1,
      paired = FALSE, control_variates = cv
    ))
  }
  off <- fit(FALSE)
  on <- fit(TRUE)

  # The engine subtracts a zero-mean control variate from every draw, so with
  # a fixed seed the Monte-Carlo result must move; dropping the option (the
  # old warning-and-ignore behaviour) leaves the two runs bit-identical.
  expect_equal(length(on$normalised$normalised), length(off$normalised$normalised))
  expect_false(anyNA(on$normalised$normalised))
  expect_false(isTRUE(all.equal(
    on$normalised$normalised, off$normalised$normalised
  )))
})


test_that("nm_dml_normalise forwards markov block_mode and keeps it deterministic", {
  skip_if_not_installed("lightgbm")
  df <- dml_weather_frame()
  fit <- function(bm) {
    suppressWarnings(nm_dml_normalise(
      df, covariates = c("ws", "blh", "t2m", "hour"),
      variables_resample = c("ws", "blh", "t2m"),
      model_config = dml_fast_cfg, cutoff_days = 20, n_splits = 2, embargo = 6,
      n_samples = 6, sampling = "balanced", seed = 7, n_cores = 1,
      paired = FALSE, block_hours = 6, block_mode = bm
    ))
  }
  indep <- fit("independent")
  markov_a <- fit("markov")
  markov_b <- fit("markov")

  # Markov bridging joins blocks along the pool's standardised weather states,
  # so it changes the draws versus independent block starts; ignoring the
  # option made the two runs identical.
  expect_false(isTRUE(all.equal(
    markov_a$normalised$normalised, indep$normalised$normalised
  )))
  # A fixed seed reproduces the markov run exactly.
  expect_equal(markov_b$normalised, markov_a$normalised, tolerance = 1e-12)

  # Python's enumerate is zero-based: fold 0's model uses `seed`, fold 1's
  # `seed + 1`. The lightgbm backend records the training seed it was given.
  model_seeds <- vapply(
    markov_a$fold_models,
    function(m) as.integer(m$params[["data_random_seed"]]), integer(1)
  )
  expect_equal(unname(model_seeds), c(7L, 8L))
})


test_that("nm_dml_normalise aligns duplicate timestamps per date", {
  skip_if_not_installed("lightgbm")
  df <- dml_weather_frame(n = 24 * 16, seed = 8)
  # Duplicate a run of timestamps well inside a fold (alternate fold edges
  # exclude them): the fold output is one row per unique date, the mean of
  # that date's rows, exactly as pandas' groupby(level=0).mean() gives.
  dup <- 30:60
  dup_rows <- df[dup, , drop = FALSE]
  dup_rows$value <- dup_rows$value + 1
  df_dup <- rbind(df, dup_rows)
  df_dup <- df_dup[order(df_dup$date, method = "radix"), , drop = FALSE]
  rownames(df_dup) <- NULL
  expect_gt(nrow(df_dup), length(unique(df_dup$date)))

  res <- suppressWarnings(nm_dml_normalise(
    df_dup, covariates = c("ws", "blh", "t2m", "hour"),
    variables_resample = c("ws", "blh", "t2m"),
    model_config = dml_fast_cfg, cutoff_days = 20, n_splits = 2, embargo = 6,
    n_samples = 4, seed = 8, n_cores = 1, paired = FALSE
  ))
  out <- res$normalised

  expect_equal(nrow(out), length(unique(df_dup$date)))
  expect_false(anyNA(out$normalised))
  # Every duplicated date must report the mean of its rows, not one of them.
  expected <- stats::aggregate(value ~ date, data = df_dup, FUN = mean)
  expect_equal(
    as.numeric(out$observed),
    as.numeric(expected$value[match(out$date, expected$date)]),
    tolerance = 1e-10
  )
  expect_equal(
    sum(res$oof_metrics$n_test[res$oof_metrics$fold != "all"]),
    nrow(df_dup)
  )
})


test_that("nm_dml_normalise returns the observed series when meteorology is flat", {
  skip_if_not_installed("lightgbm")
  set.seed(3)
  n <- 24 * 20
  dates <- dml_hour_dates(n)
  t_h <- seq_len(n) - 1L
  emission <- 20 + 4 * sin(2 * pi * t_h / (24 * 10))
  observed <- emission + rnorm(n, 0, 0.02)
  df <- data.frame(
    date = dates, value = observed,
    ws = rep(3, n), blh = rep(500, n), t2m = rep(10, n)
  )

  res <- suppressWarnings(nm_dml_normalise(
    df, covariates = c("ws", "blh", "t2m"), model_config = dml_fast_cfg,
    n_harmonics = 24, n_splits = 2, embargo = 6, n_samples = 5,
    seed = 1, n_cores = 1
  ))
  expect_equal(res$n_harmonics, 24)
  expect_equal(res$cutoff_days, 30)

  # With nothing to deweather, the normalised level is the emission
  # trajectory itself: the tree has no meteorological signal to remove and
  # the slow baseline carries the series.
  norm <- res$normalised$normalised
  expect_false(anyNA(norm))
  expect_gt(stats::cor(norm, observed), 0.98)
  expect_lt(max(abs(norm - observed)), 0.1 * diff(range(observed)))
})


test_that("nm_dml_normalise rejects colliding quantile column names upfront", {
  df <- data.frame(date = dml_hour_dates(10), value = seq_len(10), x = seq_len(10))
  expect_error(
    nm_dml_normalise(df, covariates = "x", return_quantiles = c(0.05, 0.0501)),
    "0\\.05.*0\\.0501.*q050"
  )
})
