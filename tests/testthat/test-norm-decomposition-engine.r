# Decomposition v2: exact base, calendar-aware strata, diagnostics,
# uncertainty, multiplicative LMDI closure, Shapley interactions, TreeSHAP,
# cross-fitting, ALE/PDP back-transforms, and rolling summaries.
# Translates normet-py's tests/test_decomposition_v2.py to this package's API.

N2 <- 24L
T2 <- 0:(N2 - 1L)
T0V2 <- as.POSIXct("2024-01-01", tz = "UTC")
FEATS2 <- c("a", "b", "c", "hour")
MAIN2 <- list(a = sin(T2 / 4), b = 0.5 * cos(T2 / 3), c = 0.1 * T2)
AB2 <- 0.3 + 0.2 * sin(T2 / 5)

game2 <- function(fixed, rows = seq_len(N2)) {
  out <- rep(10, length(rows))
  for (f in fixed) out <- out + MAIN2[[f]][rows]
  if (all(c("a", "b") %in% fixed)) out <- out + AB2[rows]
  out
}

frame2 <- function() {
  data.frame(
    date = T0V2 + 3600 * T2, value = rep(15, N2),
    a = 1, b = 2, c = 3, hour = T2 %% 24
  )
}

use_game2 <- function(order = FEATS2, draws = FALSE, env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  calls$args <- list()
  norm <- function(df, model, resample_vars = NULL, aggregate = TRUE, ...) {
    calls$args[[length(calls$args) + 1L]] <- c(
      list(resample = sort(resample_vars)), list(...)
    )
    fixed <- setdiff(names(MAIN2), resample_vars)
    rows <- as.integer(round(as.numeric(difftime(df$date, T0V2, units = "hours")))) + 1L
    vals <- game2(fixed, rows)
    offset <- 0.01 * seq_along(rows) / length(rows) * (length(fixed) + 1)
    if (!aggregate && isTRUE(draws)) {
      out <- data.frame(date = df$date, observed = df$value)
      for (s in 1:3) out[[as.character(s)]] <- vals + (s - 2) * offset
      return(out)
    }
    data.frame(date = df$date, observed = df$value, normalised = vals)
  }
  local_mocked_bindings(
    nm_normalise = norm,
    nm_extract_features = function(model, importance_ascending = FALSE, ...) {
      if (importance_ascending) rev(order) else order
    },
    .env = env
  )
  calls
}

decom2 <- function(...) {
  nm_decom_met(frame2(), model = list(), n_samples = 2, n_cores = 1, verbose = FALSE, ...)
}

test_that("suggest_met_groups groups physical predictors and drops QC columns", {
  feats <- c("ws", "blh", "t2m", "ssrd", "sp", "tp",
             "traj_footprint_sw", "traj_inflow_sin", "traj_n_endpoints",
             "traj_age_max_h_500m", "hour", "weekday", "traffic_flow")
  expect_equal(
    nm_suggest_met_groups(feats),
    list(
      dynamics = c("ws", "blh"),
      thermodynamics = c("t2m", "ssrd"),
      synoptic_removal = c("sp", "tp"),
      transport = c("traj_footprint_sw", "traj_inflow_sin"),
      other = "traffic_flow"
    )
  )
  custom <- nm_suggest_met_groups(feats, custom_groups = list(local = c("ws", "t2m")))
  expect_equal(custom$local, c("ws", "t2m"))
  expect_false(any(c("ws", "t2m") %in% unlist(custom[setdiff(names(custom), "local")])))
})

test_that("calendar strata activate only once their time variable is fixed", {
  calls <- use_game2(order = c("a", "b", "c", "date_unix", "day_julian", "hour"))
  df <- frame2()
  df$regime <- ifelse(seq_len(N2) %% 2 == 1, "A", "B")
  nm_decom_emi(df, model = list(), n_samples = 2, n_cores = 1, verbose = FALSE,
               stratify_by = c("season", "hour", "regime"))
  strata <- lapply(calls$args, function(a) a$stratify_by)
  expect_equal(strata[[1]], "regime")
  expect_equal(strata[[2]], "regime")
  expect_equal(strata[[3]], c("season", "regime"))
  expect_equal(strata[[4]], c("season", "hour", "regime"))
})

test_that("exact_base evaluates one analytic pool mean and removes base noise", {
  use_game2()
  local_mocked_bindings(
    nm_predict = function(model, newdata, verbose = FALSE, ...) rep(10, nrow(newdata)),
    .package = "normet"
  )
  res <- nm_decom_emi(frame2(), model = list(), n_samples = 4, n_cores = 1,
                      verbose = FALSE, exact_base = TRUE)
  expect_equal(res$emi_noise, rep(0, N2), tolerance = 1e-12)
  expect_equal(res$emi_base, rep(10, N2), tolerance = 1e-12)
  expect_equal(res$emi_base + res$hour + res$emi_noise, res$emi_total, tolerance = 1e-12)
})

test_that("include_diagnostics separates model residual from biased-pool noise", {
  use_game2()
  res <- decom2(include_diagnostics = TRUE)
  expect_true(all(c("predicted", "met_explained", "residual") %in% names(res)))
  everything <- game2(c("a", "b", "c"))
  expect_equal(res$predicted, everything, tolerance = 1e-12)
  expect_equal(res$met_explained, res$a + res$b + res$c, tolerance = 1e-12)
  expect_equal(res$observed, res$predicted + res$residual, tolerance = 1e-12)
  expect_equal(res$residual, res$observed - everything, tolerance = 1e-12)
  expect_equal(res$met_noise, res$residual - res$met_base, tolerance = 1e-12)
})

test_that("multiplicative LMDI closes in concentration units for met and emi", {
  use_game2()
  met <- decom2(scale = "multiplicative", include_diagnostics = TRUE)
  expect_equal(met$a + met$b + met$c, met$met_explained, tolerance = 1e-10)
  expect_equal(met$emi_total + met$met_explained, met$predicted, tolerance = 1e-10)
  expect_equal(
    met$a_factor * met$b_factor * met$c_factor,
    (1 + met$predicted) / (1 + met$emi_total),
    tolerance = 1e-10
  )

  local_mocked_bindings(
    nm_predict = function(model, newdata, verbose = FALSE, ...) rep(10, nrow(newdata)),
    .package = "normet"
  )
  emi <- nm_decom_emi(frame2(), model = list(), n_samples = 2, n_cores = 1,
                      verbose = FALSE, scale = "multiplicative", exact_base = TRUE)
  expect_true("hour_factor" %in% names(emi))
  expect_equal(emi$emi_base + emi$hour + emi$emi_noise, emi$emi_total, tolerance = 1e-8)
  expect_equal(emi$hour_factor, (1 + emi$emi_total) / (1 + emi$emi_base), tolerance = 1e-10)
})

test_that("return_uncertainty keeps the default point estimates and adds SEs", {
  calls <- use_game2(draws = TRUE)
  point <- decom2()
  wide <- decom2(return_uncertainty = TRUE)
  expect_true(all(c("emi_total_se", "a_se", "b_se", "c_se") %in% names(wide)))
  for (col in c("observed", "emi_total", "a", "b", "c", "met_total",
                "met_base", "met_noise")) {
    expect_equal(wide[[col]], point[[col]], tolerance = 1e-12, info = col)
  }
  expect_true(all(wide$emi_total_se >= 0))
  expect_true(any(wide$a_se > 0))

  sampled <- decom2(attribution = "shapley", n_permutations = 4,
                    return_uncertainty = TRUE)
  expect_true(all(sampled$a_se > 0))
  expect_equal(
    sampled$a + sampled$b + sampled$c,
    sampled$observed - sampled$emi_total - (sampled$met_noise + sampled$met_base),
    tolerance = 1e-10
  )
})

test_that("Shapley interactions recover exact main and pairwise effects", {
  use_game2()
  si <- nm_shapley_interactions(frame2(), model = list(), n_samples = 2,
                                n_cores = 1, verbose = FALSE)
  expect_s3_class(si, "nm_shapley_interactions")
  expect_equal(si$main_effects$a, MAIN2$a, tolerance = 1e-12)
  expect_equal(si$main_effects$b, MAIN2$b, tolerance = 1e-12)
  expect_equal(si$main_effects$c, MAIN2$c, tolerance = 1e-12)
  expect_equal(si$pairwise[["a:b"]], AB2, tolerance = 1e-12)
  expect_equal(si$pairwise[["a:c"]], rep(0, N2), tolerance = 1e-12)
  expect_equal(si$pairwise[["b:c"]], rep(0, N2), tolerance = 1e-12)
  closure <- rowSums(si$main_effects[-1]) + rowSums(si$pairwise[-1])
  expect_equal(closure, si$decomposition$met_explained, tolerance = 1e-12)
  expect_setequal(si$summary$term, c("a", "b", "c", "a:b", "a:c", "b:c"))
})

test_that("Shapley interactions accept a time-only model", {
  local_mocked_bindings(
    nm_extract_features = function(model, importance_ascending = FALSE, ...) {
      c("date_unix", "hour")
    },
    nm_normalise = function(df, model, resample_vars = NULL, ...) {
      data.frame(date = df$date, observed = df$value, normalised = rep(10, nrow(df)))
    },
    .package = "normet"
  )
  df <- data.frame(
    date = T0V2 + 3600 * T2, value = rep(15, N2),
    date_unix = as.numeric(T0V2 + 3600 * T2), hour = T2 %% 24
  )
  si <- nm_shapley_interactions(df, model = list(), n_samples = 2,
                                n_cores = 1, verbose = FALSE)
  expect_equal(names(si$summary), c("term", "kind", "mean", "std", "mean_abs", "max_abs"))
  expect_equal(nrow(si$summary), 0)
  expect_equal(ncol(si$main_effects), 1L)
  expect_equal(ncol(si$pairwise), 1L)
  expect_true(all(c("observed", "emi_total", "met_total", "met_base", "met_noise") %in%
                    names(si$decomposition)))
  expect_silent(capture.output(print(si)))
})

test_that("emission Shapley separates an event interaction from seasonality", {
  local_mocked_bindings(
    nm_extract_features = function(model, importance_ascending = FALSE, ...) {
      c("date_unix", "day_julian", "hour")
    },
    nm_normalise = function(df, model, resample_vars = NULL, ...) {
      fixed <- setdiff(c("date_unix", "day_julian", "hour"), resample_vars)
      rows <- seq_len(nrow(df))
      out <- rep(10, nrow(df))
      if ("date_unix" %in% fixed) out <- out + MAIN2$a[rows]
      if ("day_julian" %in% fixed) out <- out + MAIN2$b[rows]
      if ("hour" %in% fixed) out <- out + MAIN2$c[rows] * 0
      if (all(c("date_unix", "day_julian") %in% fixed)) out <- out + AB2[rows]
      data.frame(date = df$date, observed = df$value, normalised = out)
    },
    .package = "normet"
  )
  df <- data.frame(date = T0V2 + 3600 * T2, value = rep(15, N2),
                   date_unix = as.numeric(T0V2 + 3600 * T2),
                   day_julian = T2, hour = T2 %% 24)
  res <- nm_decom_emi_shapley(df, model = list(), n_samples = 2, n_cores = 1,
                               verbose = FALSE)
  expect_equal(
    res$emi_base + res$date_unix + res$day_julian + res$hour + res$emi_noise,
    res$emi_total, tolerance = 1e-10
  )
  expect_equal(
    res$emi_base + res$date_unix_main + res$day_julian_main + res$hour_main +
      res[["date_unix:day_julian"]] + res[["date_unix:hour"]] +
      res[["day_julian:hour"]] + res$emi_noise,
    res$emi_total, tolerance = 1e-10
  )
  expect_equal(res[["date_unix:day_julian"]], AB2, tolerance = 1e-10)
  expect_equal(res[["date_unix:hour"]], rep(0, N2), tolerance = 1e-10)
})

test_that("decom_emi keeps the historical column order", {
  use_game2()
  emi <- nm_decom_emi(frame2(), model = list(), n_samples = 2, n_cores = 1,
                      verbose = FALSE)
  expect_equal(names(emi), c("date", "observed", "hour", "emi_total",
                              "emi_noise", "emi_base"))
})

test_that("a zero-resample quantile table matches the per-seed long table", {
  skip_if_not_installed("lightgbm")
  set.seed(9)
  train <- data.frame(
    date = T0V2 + 0:99 * 3600,
    ws = seq(0, 1, length.out = 100),
    dummy = runif(100)
  )
  train$value <- 6 + train$ws
  b <- suppressWarnings(nm_build_model(
    train, target = "value", covariates = c("ws", "dummy"),
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 20,
                        num_leaves_min = 3, num_leaves_max = 6),
    seed = 1, verbose = FALSE
  ))
  df <- data.frame(date = c(T0V2, T0V2), value = c(5, 5), ws = c(0, 1), dummy = c(0, 1))
  fast <- nm_normalise(df, b$model, resample_vars = character(0), n_samples = 4,
                       return_quantiles = c(0.1, 0.9), verbose = FALSE, n_cores = 1)
  slow <- nm_normalise(df, b$model, resample_vars = "dummy", n_samples = 4,
                       return_quantiles = c(0.1, 0.9), verbose = FALSE,
                       n_cores = 1, batch_size = 0)
  expect_equal(fast[, c("observed", "normalised", "q100", "q900")],
               slow[, c("observed", "normalised", "q100", "q900")],
               tolerance = 1e-12)
})

test_that("TreeSHAP attribution agrees with the model and supports groups", {
  skip_if_not_installed("lightgbm")
  set.seed(123)
  n <- 120
  df <- data.frame(
    date = T0V2 + 0:(n - 1) * 3600,
    ws = runif(n, 1, 7), t2m = rnorm(n, 12, 3)
  )
  df$pm <- 35 - 2.5 * df$ws + 0.8 * df$t2m + rnorm(n, 0, 0.5)
  b <- suppressWarnings(nm_build_model(
    df, target = "pm", covariates = c("ws", "t2m", "hour"),
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 20,
                        num_leaves_min = 5, num_leaves_max = 12),
    seed = 1, verbose = FALSE
  ))
  shap <- nm_decom_met_treeshap(b$df_prep, b$model, target = "value")
  expect_equal(
    shap$predicted,
    nm_predict(b$model, b$df_prep[, c("ws", "t2m", "hour")], verbose = FALSE),
    tolerance = 1e-8
  )
  expect_equal(shap$emi_total + shap$ws + shap$t2m, shap$predicted, tolerance = 1e-8)
  grp <- nm_decom_met_treeshap(b$df_prep, b$model, target = "value",
                               groups = list(all = c("ws", "t2m")))
  expect_equal(grp$all, shap$ws + shap$t2m, tolerance = 1e-8)

  comp <- nm_compare_attributions(grp, grp, cols = "all")
  expect_equal(comp$component, "all")
  expect_true(is.finite(comp$rmse))
})

test_that("compare_attributions reports correlation and OOD discrepancy", {
  a <- data.frame(date = T0V2 + 3600 * T2, x = T2, y = -T2)
  b <- data.frame(date = T0V2 + 3600 * T2, x = T2 + 1, y = -T2)
  out <- nm_compare_attributions(a, b)
  expect_setequal(out$component, c("x", "y"))
  xrow <- out[out$component == "x", ]
  expect_equal(xrow$rmse, 1)
  expect_equal(xrow$mean_diff, -1)
  expect_equal(xrow$pearson_r, 1)
  expect_error(
    nm_compare_attributions(a, data.frame(date = T0V2 - 3600, x = 1), cols = "x"),
    "share no overlapping"
  )
})

test_that("cross_fit_decompose trains per fold and stitches the record", {
  skip_if_not_installed("lightgbm")
  set.seed(2)
  n <- 48
  df <- data.frame(
    date = T0V2 + 0:(n - 1) * 86400,
    ws = sin(seq_len(n) / 3) + 4
  )
  df$value <- 20 + 1.5 * df$ws + seq_len(n) / n
  out <- suppressWarnings(nm_cross_fit_decompose(
    df, covariates = c("ws", "date_unix"), method = "meteorology",
    n_folds = 4, embargo_hours = 48, n_samples = 3, seed = 3,
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 12,
                        num_leaves_min = 3, num_leaves_max = 6),
    n_cores = 1, verbose = FALSE, include_diagnostics = TRUE
  ))
  expect_equal(nrow(out), n)
  expect_true(all(c("predicted", "met_explained", "residual") %in% names(out)))
  expect_equal(out$met_base + out$ws + out$met_noise, out$met_total, tolerance = 1e-10)
  expect_equal(out$predicted, out$emi_total + out$met_explained, tolerance = 1e-10)

  emi <- suppressWarnings(nm_cross_fit_decompose(
    df, covariates = c("ws", "date_unix"), method = "emission",
    block_freq = "16D", n_samples = 3, seed = 3,
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 12,
                        num_leaves_min = 3, num_leaves_max = 6),
    n_cores = 1, verbose = FALSE
  ))
  expect_equal(nrow(emi), n)
  expect_equal(emi$emi_base + emi$date_unix + emi$emi_noise, emi$emi_total,
               tolerance = 1e-10)
})

test_that("cross_fit_decompose imputes from the training rows only", {
  train_frames <- list()
  test_frames <- list()
  fake <- structure(list(), class = "lgb.Booster")
  attr(fake, "backend") <- "lightgbm"
  attr(fake, "feature_names") <- "ws"

  real_met <- nm_decom_met
  local_mocked_bindings(
    nm_train_model = function(df, target = "value", ...) {
      train_frames[[length(train_frames) + 1L]] <<- df
      fake
    },
    nm_decom_met = function(df, model = NULL, ...) {
      test_frames[[length(test_frames) + 1L]] <<- df
      real_met(df, model = model, ...)
    },
    nm_predict_lgb = function(model, newdata, verbose = FALSE) {
      newdata$ws + 10
    },
    .package = "normet"
  )

  n <- 40
  ws <- c(rep(100, 19), NA, seq(1, 2, length.out = 19), NA)
  df <- data.frame(date = T0V2 + 0:(n - 1) * 86400, ws = ws,
                   value = 20 + seq(0, 5, length.out = n))
  out <- suppressWarnings(nm_cross_fit_decompose(
    df, covariates = "ws", method = "meteorology", n_folds = 2,
    n_samples = 2, n_cores = 1, verbose = FALSE
  ))
  expect_equal(nrow(out), n)
  expect_gte(length(train_frames), 2)
  expect_gte(length(test_frames), 2)
  expected_fill <- stats::median(ws[21:40], na.rm = TRUE)
  expect_gt(abs(stats::median(ws, na.rm = TRUE) - expected_fill), 10)
  for (tr in train_frames) expect_true(all(is.finite(tr$ws)))
  for (te in test_frames) expect_true(all(is.finite(te$ws)))
  fold0_train <- train_frames[[1]]
  fold0_test <- test_frames[[1]]
  expect_equal(fold0_train$ws[fold0_train$date == df$date[40]], expected_fill,
               tolerance = 1e-12)
  expect_equal(fold0_test$ws[fold0_test$date == df$date[20]], expected_fill,
               tolerance = 1e-12)
})

test_that("ALE integrates on-manifold differences and centres by bin count", {
  fake <- structure(list(), class = "lgb.Booster")
  attr(fake, "backend") <- "lightgbm"
  attr(fake, "feature_names") <- "x"
  local_mocked_bindings(
    nm_predict_lgb = function(model, newdata, verbose = FALSE) 2 * newdata$x,
    .package = "normet"
  )
  df <- data.frame(x = seq(0, 10, length.out = 50))
  out <- nm_ale(df, fake, var_list = "x", n_bins = 5, verbose = FALSE)
  expect_equal(names(out), c("variable", "value", "ale", "bin_low", "bin_high", "n_bin"))
  expect_equal(sum(out$n_bin * out$ale) / sum(out$n_bin), 0, tolerance = 1e-10)
  deltas <- 2 * (out$bin_high - out$bin_low)
  f_edge <- c(0, cumsum(deltas))
  ale_raw <- 0.5 * (f_edge[-length(f_edge)] + f_edge[-1L])
  expected <- ale_raw - sum(out$n_bin * ale_raw) / sum(out$n_bin)
  expect_equal(out$ale, expected, tolerance = 1e-10)
})

test_that("PDP back-transforms log-space predictions", {
  fake <- structure(list(), class = "lgb.Booster")
  attr(fake, "backend") <- "lightgbm"
  attr(fake, "feature_names") <- "x"
  local_mocked_bindings(
    nm_predict_lgb = function(model, newdata, verbose = FALSE) log1p(5 + 2 * newdata$x),
    .package = "normet"
  )
  df <- data.frame(x = seq(0, 4, length.out = 30))
  out <- nm_pdp(df, fake, var_list = "x", grid_points = 5, verbose = FALSE,
                log_transform = TRUE)
  z <- log1p(5 + 2 * out$value)
  expect_equal(out$pdp_mean, pmax(expm1(z), 0), tolerance = 1e-10)
  expect_equal(out$pdp_std, exp(z) * 0, tolerance = 1e-10)
})

test_that("rolling forwards v2 sampling options and reports a summary", {
  fake <- structure(list(), class = "lgb.Booster")
  attr(fake, "backend") <- "lightgbm"
  attr(fake, "feature_names") <- "ws"
  seen <- list()
  local_mocked_bindings(
    nm_normalise = function(df, model, resample_vars = NULL, ...) {
      dots <- list(...)
      seen[[length(seen) + 1L]] <<- dots
      data.frame(date = df$date, observed = df$value, normalised = df$ws)
    },
    .package = "normet"
  )
  df <- data.frame(date = T0V2 + 0:59 * 3600, value = 1, ws = seq(1, 6, length.out = 60))
  out <- nm_rolling(
    df, model = fake, covariates = "ws", resample_vars = "ws",
    window_days = 2, rolling_every = 1, n_samples = 2, n_cores = 1,
    verbose = FALSE, include_summary = TRUE, stratify_by = "hour",
    sampling = "balanced", block_hours = 3, paired = "log_ratio"
  )
  expect_true(all(c("rolling_mean", "rolling_std", "n_windows") %in% names(out)))
  expect_true(all(c("window_01", "window_02") %in% names(out)))
  expect_gte(length(seen), 1)
  expect_equal(seen[[1]]$stratify_by, "hour")
  expect_equal(seen[[1]]$sampling, "balanced")
  expect_equal(seen[[1]]$block_hours, 3)
  expect_equal(seen[[1]]$paired, "log_ratio")
})
