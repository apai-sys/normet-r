# Metrics, CV and probabilistic-verification v2
# Translates normet-py's tests/test_prep_model_eval_v2.py (Layer 3) to the
# R API: extended skill scores and effective_n, grouped/log-aware nm_modStats,
# exceedance contingency tables, block-bootstrap model comparison, blocked/
# embargoed CV with fold-local imputation and OOF output, and the sample-based
# CRPS/PIT/interval diagnostics.

test_that("extended skill scores and effective_n match their definitions", {
  set.seed(7)
  n <- 168
  obs <- 20 + 5 * sin(seq_len(n) / 6) + stats::rnorm(n, 0, 0.5)
  mod <- obs * 0.9 + 1.5
  df <- data.frame(date = as.POSIXct("2023-01-02", tz = "UTC") + 3600 * (seq_len(n) - 1),
                   value = obs, value_predict = mod)
  stats <- nm_Stats(
    df,
    statistic = c("RMSE", "NSE", "R2_oos", "KGE", "NRMSE", "FB", "FE",
                  "MG", "VG", "Spearman", "slope", "intercept", "r")
  )
  for (col in c("NSE", "R2_oos", "KGE", "NRMSE", "FB", "FE", "MG", "VG",
                "Spearman", "slope", "intercept")) {
    expect_true(is.finite(stats[[col]]), info = col)
  }
  expect_equal(stats$slope, 0.9, tolerance = 1e-6)
  expect_equal(stats$intercept, 1.5, tolerance = 1e-6)

  set.seed(123)
  n_ac <- 120
  x_ac <- numeric(n_ac)
  y_ac <- numeric(n_ac)
  for (t in 2:n_ac) {
    e1 <- stats::rnorm(1)
    e2 <- stats::rnorm(1)
    x_ac[t] <- 0.92 * x_ac[t - 1] + e1
    y_ac[t] <- 0.92 * y_ac[t - 1] + 0.35 * e1 + 0.94 * e2
  }
  df_ac <- data.frame(mod = x_ac, obs = y_ac)
  naive <- nm_Stats(df_ac, mod = "mod", obs = "obs", statistic = "r")
  eff <- nm_Stats(df_ac, mod = "mod", obs = "obs", statistic = "r",
                  effective_n = TRUE)
  rank <- stats::setNames(c(0, 1, 2, 3, 4), c("", "+", "*", "**", "***"))
  expect_lt(rank[[eff$p_level]], rank[[naive$p_level]])
})

test_that("modStats groups by weekday labels and inverts a log fit", {
  n <- 168
  obs <- 20 + 2 * sin(seq_len(n) / 8)
  df <- data.frame(
    date = as.POSIXct("2023-01-02", tz = "UTC") + 3600 * (seq_len(n) - 1),
    value = log1p(obs), ws = 1, set = "testing"
  )
  predictor <- function(model, x) rep(log1p(25), nrow(x))
  ms <- nm_modStats(
    df, list(), subset = "testing", by = "weekday",
    predictor = predictor, log_transform = TRUE,
    back_transform = "smearing", smearing_factor = 1.05,
    effective_n = TRUE, weekday_start = 1
  )
  expect_true(all(c("1", "2", "3", "4", "5", "6", "7") %in%
                    as.character(ms$weekday)))
  expect_true("all" %in% as.character(ms$weekday))
  expect_true(all(is.finite(ms$RMSE[ms$weekday != "all"])))
})

test_that("exceedance stats and compare_models agree with the linear fixture", {
  set.seed(12)
  n <- 120
  ws <- stats::runif(n, 1, 10)
  true_y <- 30 + 3 * ws
  df <- data.frame(
    date = as.POSIXct("2023-03-01", tz = "UTC") + 3600 * (seq_len(n) - 1),
    value = true_y, ws = ws, set = "testing"
  )
  pred_a <- 3 * ws + 30.1
  pred_b <- ws + 40

  ex <- nm_exceedance_stats(pred_a, true_y, threshold = 45)
  expect_equal(nrow(ex), 1L)
  expect_true(all(c("POD", "FAR", "CSI", "FBI", "HSS", "tail_RMSE") %in%
                    names(ex)))

  cmp <- nm_compare_models(
    df, list(), list(),
    predictor_a = function(m, d) d$ws * 3 + 30.1,
    predictor_b = function(m, d) d$ws + 40,
    target = "value", subset = "testing", metric = "RMSE",
    block_size = 12, n_bootstrap = 200, seed = 42
  )
  expect_true(all(c("metric", "n", "score_a", "score_b", "diff", "ci_low",
                    "ci_high", "dm_stat", "dm_pvalue", "summary") %in%
                    names(cmp)))
  expect_lt(cmp$score_a, cmp$score_b)
  expect_gt(cmp$diff, 0)
  expect_lt(cmp$dm_pvalue, 0.05)
})

test_that("compare_models honours the declared truth scale", {
  set.seed(21)
  n <- 60
  ws <- stats::runif(n, 1, 10)
  orig <- 20 + 3 * ws
  dates <- as.POSIXct("2023-05-01", tz = "UTC") + 3600 * (seq_len(n) - 1)
  log_predictor <- function(model, frame) log1p(orig)
  orig_predictor <- function(model, frame) orig
  common <- list(n_bootstrap = 20, block_size = 6, seed = 3)

  df_orig <- data.frame(date = dates, value = orig, ws = ws, set = "testing")
  res_orig <- do.call(nm_compare_models, c(
    list(df_orig, list(), list(), log_transform_a = TRUE,
         log_transform_b = TRUE, y_scale = "original",
         predictor_a = log_predictor, predictor_b = log_predictor),
    common
  ))
  expect_equal(res_orig$score_a, 0, tolerance = 1e-6)
  expect_equal(res_orig$score_b, 0, tolerance = 1e-6)

  df_log <- df_orig
  df_log$value <- log1p(orig)
  res_log <- do.call(nm_compare_models, c(
    list(df_log, list(), list(), log_transform_a = TRUE,
         log_transform_b = FALSE, y_scale = "log1p",
         predictor_a = log_predictor, predictor_b = orig_predictor),
    common
  ))
  expect_equal(res_log$score_a, 0, tolerance = 1e-6)
  expect_equal(res_log$score_b, 0, tolerance = 1e-6)

  res_wrong <- do.call(nm_compare_models, c(
    list(df_log, list(), list(), log_transform_a = TRUE,
         log_transform_b = FALSE, y_scale = "original",
         predictor_a = log_predictor, predictor_b = orig_predictor),
    common
  ))
  expect_gt(res_wrong$score_a, 1)

  expect_error(
    nm_compare_models(df_orig, list(), list(), y_scale = "raw",
                      predictor_a = log_predictor, predictor_b = log_predictor,
                      n_bootstrap = 10),
    "y_scale"
  )
})

test_that("cv_score runs blocked folds with fold-local imputation and OOF", {
  skip_if_not_installed("lightgbm")
  set.seed(9)
  n <- 90
  df <- data.frame(
    date = as.POSIXct("2023-01-01", tz = "UTC") + 3600 * (seq_len(n) - 1),
    ws = 2 + 3 * sin(seq_len(n) / 5),
    temp = 10 + stats::rnorm(n, 0, 0.2)
  )
  df$value <- pmax(20 + 2 * df$ws + 0.5 * df$temp + stats::rnorm(n, 0, 0.2), 1)
  df$ws[45] <- NA
  cfg <- list(n_trials = 1, cv_folds = 2, nrounds = 10,
              num_leaves_min = 3, num_leaves_max = 6)
  res <- nm_cv_score(
    df, target = "value", covariates = c("ws", "temp"),
    strategy = "blocked", n_splits = 3, embargo = 2,
    impute = "train_median", log_transform = TRUE,
    back_transform = "smearing", include_pooled = TRUE,
    return_oof = TRUE, statistic = c("n", "RMSE"),
    model_config = cfg, seed = 2
  )
  expect_true(is.list(res))
  expect_true(any(as.character(res$cv$fold) == "pooled"))
  expect_true(all(c("date", "observed", "predicted", "fold") %in%
                    names(res$oof)))
  expect_gt(nrow(res$oof), 0)
  expect_true(all(is.finite(res$oof$predicted)))
  expect_true(all(res$oof$predicted > 0))
})

test_that("cv_score leaves a validation-target gap as missing", {
  skip_if_not_installed("lightgbm")
  set.seed(13)
  n <- 72
  df <- data.frame(
    date = as.POSIXct("2023-01-01", tz = "UTC") + 3600 * (seq_len(n) - 1),
    ws = 2 + 3 * sin(seq_len(n) / 5)
  )
  df$value <- pmax(20 + 2 * df$ws + stats::rnorm(n, 0, 0.2), 1)
  gap <- df$date[(n - 7):n]
  df$value[(n - 7):n] <- NA
  cfg <- list(n_trials = 1, cv_folds = 2, nrounds = 10,
              num_leaves_min = 3, num_leaves_max = 6)
  res <- nm_cv_score(
    df, covariates = "ws", n_splits = 3, statistic = c("n", "RMSE"),
    impute = "time_interp", return_oof = TRUE,
    model_config = cfg, seed = 2
  )
  expect_true(any(is.na(res$oof$observed)))
  expect_setequal(res$oof$date[is.na(res$oof$observed)], gap)

  for (i in seq_len(nrow(res$cv))) {
    fold <- as.integer(res$cv$fold[i])
    obs <- res$oof$observed[res$oof$fold == fold]
    expect_equal(res$cv$n[i], sum(!is.na(obs)))
    expect_equal(res$cv$n_test[i], length(obs))
  }
})

test_that("the probabilistic verification suite separates calibration", {
  set.seed(101)
  n <- 300
  k <- 40
  mu <- stats::rnorm(n, 10, 1.5)
  sigma <- 1.3
  obs <- stats::rnorm(n, mu, sigma)
  samples_cal <- matrix(stats::rnorm(n * k, rep(mu, k), sigma), n, k)
  samples_bad <- matrix(stats::rnorm(n * k, rep(mu + 5, k), sigma * 0.2), n, k)

  crps_cal <- nm_fair_crps_from_samples(samples_cal, obs)
  crps_bad <- nm_fair_crps_from_samples(samples_bad, obs)
  expect_true(is.finite(crps_cal) && crps_cal > 0)
  expect_lt(crps_cal, crps_bad)
  expect_equal(nm_fair_crps_from_samples(matrix(0, 5, 3), rep(0, 5)), 0)

  ss <- nm_crps_skill_score(crps_cal, crps_bad)
  expect_true(ss > 0 && ss < 1)
  expect_equal(nm_crps_skill_score(0, crps_bad), 1)

  lower <- mu - 1.645 * sigma
  upper <- mu + 1.645 * sigma
  is_sharp <- nm_interval_score(lower, upper, obs, alpha = 0.1)
  is_miss <- nm_interval_score(lower + 10, upper + 10, obs, alpha = 0.1)
  expect_lt(is_sharp, is_miss)

  cov <- nm_interval_coverage(lower = lower, upper = upper, obs = obs, alpha = 0.1)
  expect_true("empirical_coverage" %in% names(cov))
  expect_gte(cov$empirical_coverage, 0.80)
  expect_lte(cov$empirical_coverage, 0.99)

  q_df <- data.frame(q050 = lower, q950 = upper)
  cov_pairs <- nm_interval_coverage(preds = q_df, obs = obs,
                                    pairs = list(c("q050", "q950", 0.10)))
  expect_equal(cov_pairs$nominal_coverage, 0.90, tolerance = 1e-12)
  cov_auto <- nm_interval_coverage(preds = q_df, obs = obs)
  expect_equal(cov_auto$nominal_coverage, 0.90, tolerance = 1e-12)
  expect_equal(cov_auto$empirical_coverage, cov_pairs$empirical_coverage)

  pit_good <- nm_pit_diagnostics(samples_cal, obs, n_bins = 10, seed = 42)
  pit_under <- nm_pit_diagnostics(samples_bad, obs, n_bins = 10, seed = 42)
  expect_gt(pit_good$ks_pvalue, 0.01)
  expect_lt(pit_under$ks_pvalue, 0.01)

  y_pred <- mu
  y_true <- mu + stats::rnorm(n, 0, 0.5)
  cal <- nm_calibration_curve(y_pred, y_true, n_bins = 8, strategy = "quantile")
  expect_equal(nrow(cal), 8L)
  expect_equal(cal$pred_mean, cal$obs_mean, tolerance = 0.6)
})
