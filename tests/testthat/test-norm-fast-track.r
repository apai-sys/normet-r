# Fast-track stratified-quadrature normalisation, nm_long_term_series(),
# nm_do_all(normalise_method = "dml"), and synced workflow configs.

ft_dates <- function(n, start = "2024-01-01") {
  as.POSIXct(start, tz = "UTC") + 3600 * (seq_len(n) - 1L)
}

ft_analytic_f <- function(w) {
  2.0 + 3.0 * sin(w) + 0.1 * (w^2)
}

ft_panel <- function(n = 1500L, seed = 2L, pool = "gamma") {
  ws <- normet:::.nm_with_local_seed(seed, function() {
    if (pool == "gamma") {
      stats::rgamma(n, shape = 2.0, scale = 1.5)
    } else if (pool == "lognormal") {
      stats::rlnorm(n, meanlog = 0.5, sdlog = 0.5)
    } else {
      stats::runif(n, min = 0.2, max = 10.0)
    }
  })
  df <- data.frame(
    date = ft_dates(n),
    value = ft_analytic_f(ws),
    ws = ws
  )
  truth <- mean(ft_analytic_f(ws))
  list(df = df, truth = truth)
}

ft_engine <- function(df, predict_fn, predictors, ...) {
  normet:::.nm_normalise_engine(
    df = df, model = NULL, predictors = predictors, predict_fn = predict_fn,
    verbose = FALSE, n_cores = 1L, memory_save = FALSE, ...
  )
}


test_that("tail-refined edges span [0, 1], refine monotonically, and keep a 3x tail ratio", {
  edges_fn <- normet:::.nm_tail_refined_edges
  for (k in c(2L, 3L, 10L, 40L, 160L, 400L)) {
    e <- edges_fn(k)
    expect_length(e, k + 1L)
    expect_identical(e[1L], 0.0)
    expect_identical(e[length(e)], 1.0)
    expect_true(all(diff(e) > 0.0))
  }

  # Refinement: every edge of k sits in the edge set of 2k
  for (k in c(20L, 40L, 80L, 160L)) {
    coarse <- edges_fn(k)
    fine <- edges_fn(2L * k)
    nearest <- vapply(coarse, function(x) min(abs(fine - x)), numeric(1L))
    expect_lt(max(nearest), 1e-12)
  }

  # Constant 3x tail density ratio independent of k
  ratios <- vapply(c(40L, 160L, 640L), function(k) {
    e <- edges_fn(k)
    d <- diff(e)
    tail_gap <- d[findInterval(0.05, e)]
    core_gap <- d[findInterval(0.50, e)]
    core_gap / tail_gap
  }, numeric(1L))
  expect_lt(max(ratios) - min(ratios), 1e-9)
  expect_equal(ratios[1L], 3.0, tolerance = 1e-9)
})


test_that("weighted quantiles and stratified band handle edge cases cleanly", {
  wq <- normet:::.nm_weighted_quantiles_interp
  sb <- normet:::.nm_stratified_band
  loso <- normet:::.nm_leave_one_stratum_out_se

  # K = 1 repeats the single row
  m1 <- matrix(c(5.0, 7.0), nrow = 1L)
  expect_equal(wq(m1, 1.0, c(0.1, 0.5, 0.9)), matrix(c(5.0, 5.0, 5.0, 7.0, 7.0, 7.0), nrow = 3L))
  expect_equal(sb(m1, 1.0), c(0.0, 0.0))

  # Empty matrix returns NA matrix of expected shape
  m0 <- matrix(numeric(0), nrow = 0L, ncol = 2L)
  expect_equal(dim(wq(m0, numeric(0), c(0.25, 0.75))), c(2L, 2L))
  expect_true(all(is.na(wq(m0, numeric(0), c(0.25, 0.75)))))

  # Non-finite entries are ignored per column
  vals <- matrix(c(1.0, NA_real_, 3.0, 10.0, 20.0, 30.0), nrow = 3L)
  w <- c(0.25, 0.50, 0.25)
  q_res <- wq(vals, w, c(0.5))
  expect_equal(q_res[1L, 1L], 2.0, tolerance = 1e-12)
  expect_equal(q_res[1L, 2L], 20.0, tolerance = 1e-12)

  # Weighted contributions agree with direct stratified band
  sm <- matrix(c(1.0, 2.0, 3.0, 4.0, 4.0, 4.0), nrow = 3L)
  expect_equal(loso(sm * w, w), sb(sm, w), tolerance = 1e-12)
  expect_equal(sb(sm, w)[2L], 0.0, tolerance = 1e-12)
  expect_gt(sb(sm, w)[1L], 0.0)
})


test_that("fast track meets accuracy fence, is deterministic, and matches auto/quantized", {
  pred <- function(nd) ft_analytic_f(nd$ws)

  for (pool in c("gamma", "lognormal", "uniform")) {
    p <- ft_panel(n = 1500L, seed = 2L, pool = pool)
    out40 <- ft_engine(p$df, pred, "ws", resample_vars = "ws",
                       method = "fast", n_strata = 40L, seed = 1L)
    err40 <- abs(mean(out40$normalised) - p$truth) / abs(p$truth) * 100.0
    expect_lt(err40, 0.2)

    out160 <- ft_engine(p$df, pred, "ws", resample_vars = "ws",
                        method = "fast", n_strata = 160L, seed = 1L)
    err160 <- abs(mean(out160$normalised) - p$truth) / abs(p$truth) * 100.0
    expect_lt(err160, 0.2)
    # Within-stratum correction makes single-covariate mean stratification-invariant
    expect_lt(abs(err160 - err40), 1e-6)
  }

  # method = "auto", "fast", and "quantized" are bit-identical and seed-invariant
  p <- ft_panel(n = 500L, seed = 5L, pool = "gamma")
  auto_res <- ft_engine(p$df, pred, "ws", resample_vars = "ws", seed = 1L)
  fast_res <- ft_engine(p$df, pred, "ws", resample_vars = "ws", method = "fast", seed = 1L)
  quant_res <- ft_engine(p$df, pred, "ws", resample_vars = "ws", method = "quantized", seed = 999L)
  expect_identical(auto_res$normalised, fast_res$normalised)
  expect_identical(fast_res$normalised, quant_res$normalised)

  # Fast track agrees closely with high-sample MC
  mc_res <- ft_engine(p$df, pred, "ws", resample_vars = "ws",
                      method = "mc", n_samples = 400L, seed = 7L)
  expect_lt(abs(mean(fast_res$normalised) - mean(mc_res$normalised)) / abs(p$truth), 0.02)
})


test_that("constant model normalises to that exact constant for every n_strata", {
  df <- data.frame(
    date = ft_dates(30L),
    value = seq_len(30L),
    ws = seq(0.5, 10.0, length.out = 30L),
    wd = seq(0.0, 350.0, length.out = 30L)
  )
  const_pred <- function(nd) rep(10.0, nrow(nd))

  for (k in c(2L, 5L, 9L, 30L, 40L, 160L)) {
    out <- ft_engine(df, const_pred, c("ws", "wd"),
                     resample_vars = c("ws", "wd"),
                     method = "fast", n_strata = k)
    expect_true(all(out$normalised == 10.0), info = sprintf("n_strata=%d", k))
  }
})


test_that("log-scale fast track applies concentration-scale within-stratum correction", {
  p <- ft_panel(n = 1200L, seed = 2L, pool = "gamma")
  # Shift target/predictions to moderate log1p scale so exp() stays well-behaved
  pred_log <- function(nd) 0.5 + 0.25 * sin(nd$ws) + 0.03 * nd$ws
  df <- p$df
  df$value <- pred_log(df)

  for (bt in c("arithmetic", "smearing")) {
    phi <- if (bt == "smearing") 1.05 else 1.0
    out <- ft_engine(
      df, pred_log, "ws", resample_vars = "ws", resample_df = df,
      method = "fast", n_strata = 40L,
      log_transform = TRUE, back_transform = bt,
      smearing_factor = if (bt == "smearing") phi else NULL
    )
    truth <- mean(pmax(phi * exp(pred_log(df)) - 1.0, 0.0))
    expect_equal(out$normalised, rep(truth, nrow(df)), tolerance = 1e-12)
  }

  # Geometric back-transform averages on log1p scale then inverts once
  out_geom <- ft_engine(
    df, pred_log, "ws", resample_vars = "ws", resample_df = df,
    method = "fast", n_strata = 40L,
    log_transform = TRUE, back_transform = "geometric"
  )
  truth_geom <- expm1(mean(pred_log(df)))
  expect_equal(out_geom$normalised, rep(truth_geom, nrow(df)), tolerance = 1e-12)
})


test_that("return_discretisation_band is opt-in, shrinks with strata, and handles log + dup dates", {
  p <- ft_panel(n = 800L, seed = 5L, pool = "gamma")
  pred <- function(nd) ft_analytic_f(nd$ws)

  plain <- ft_engine(p$df, pred, "ws", resample_vars = "ws",
                     method = "fast", n_strata = 40L)
  expect_identical(colnames(plain), c("date", "observed", "normalised"))

  b40 <- ft_engine(p$df, pred, "ws", resample_vars = "ws",
                   method = "fast", n_strata = 40L,
                   return_discretisation_band = TRUE)
  b160 <- ft_engine(p$df, pred, "ws", resample_vars = "ws",
                    method = "fast", n_strata = 160L,
                    return_discretisation_band = TRUE)
  expect_true("discretisation_band" %in% colnames(b40))
  expect_identical(plain$normalised, b40$normalised)
  expect_true(all(is.finite(b40$discretisation_band)))
  expect_true(all(b40$discretisation_band >= 0.0))
  expect_lt(mean(b160$discretisation_band), mean(b40$discretisation_band))
  expect_gt(mean(b160$discretisation_band), 0.0)

  # Pool no larger than n_strata => exact evaluation => zero band
  small <- ft_panel(n = 80L, seed = 5L, pool = "gamma")
  b_small <- ft_engine(small$df, pred, "ws", resample_vars = "ws",
                       method = "fast", n_strata = 160L,
                       return_discretisation_band = TRUE)
  expect_equal(b_small$discretisation_band, rep(0.0, nrow(small$df)))

  # Duplicate dates on log-scale geometric path use exp(mean_z) * band Jacobian
  pred_log <- function(nd) 0.5 + 0.25 * sin(nd$ws) + 0.03 * nd$ws
  df_log <- p$df
  df_log$value <- pred_log(df_log)
  uniq <- ft_engine(df_log, pred_log, "ws", resample_vars = "ws",
                    resample_df = df_log, method = "fast", n_strata = 40L,
                    log_transform = TRUE, back_transform = "geometric",
                    return_discretisation_band = TRUE,
                    return_quantiles = c(0.1, 0.5, 0.9))
  dup <- ft_engine(rbind(df_log, df_log), pred_log, "ws", resample_vars = "ws",
                   resample_df = df_log, method = "fast", n_strata = 40L,
                   log_transform = TRUE, back_transform = "geometric",
                   return_discretisation_band = TRUE,
                   return_quantiles = c(0.1, 0.5, 0.9))
  expect_equal(dup$normalised, uniq$normalised, tolerance = 1e-9)
  expect_equal(dup$discretisation_band, uniq$discretisation_band, tolerance = 1e-9)
  expect_equal(dup$q100, uniq$q100, tolerance = 1e-2)
  expect_equal(dup$q500, uniq$q500, tolerance = 1e-2)
  expect_equal(dup$q900, uniq$q900, tolerance = 1e-2)
  expect_true(all(uniq$q100 <= uniq$q500 + 1e-12))
  expect_true(all(uniq$q500 <= uniq$q900 + 1e-12))
  expect_true(all(dup$q100 <= dup$q500 + 1e-12))
  expect_true(all(dup$q500 <= dup$q900 + 1e-12))
})


test_that("fast-track eligibility validation and transparent fallback to MC work", {
  p <- ft_panel(n = 200L, seed = 3L, pool = "gamma")
  pred <- function(nd) ft_analytic_f(nd$ws)

  # Invalid method or n_strata refused with nm_config_error
  expect_error(
    ft_engine(p$df, pred, "ws", resample_vars = "ws", method = "bogus"),
    class = "nm_config_error"
  )
  expect_error(
    ft_engine(p$df, pred, "ws", resample_vars = "ws", n_strata = 1L),
    class = "nm_config_error"
  )

  # Explicit method = "fast" refuses MC-only options
  expect_error(
    ft_engine(p$df, pred, "ws", resample_vars = "ws",
              method = "fast", aggregate = FALSE),
    class = "nm_config_error"
  )
  expect_error(
    ft_engine(p$df, pred, "ws", resample_vars = "ws",
              method = "fast", return_mc_se = TRUE),
    class = "nm_config_error"
  )
  expect_error(
    ft_engine(p$df, pred, "ws", resample_vars = "ws",
              method = "quantized", block_hours = 4L),
    class = "nm_config_error"
  )
  expect_error(
    ft_engine(p$df, pred, "ws", resample_vars = "ws",
              method = "fast", stratify_by = "month"),
    class = "nm_config_error"
  )

  # method = "auto" falls back transparently to MC for incompatible options
  fast_res <- ft_engine(p$df, pred, "ws", resample_vars = "ws", n_samples = 20L, seed = 1L)
  bal_res <- ft_engine(p$df, pred, "ws", resample_vars = "ws",
                       sampling = "balanced", n_samples = 20L, seed = 1L)
  expect_false(identical(fast_res$normalised, bal_res$normalised))

  mc_se_res <- ft_engine(p$df, pred, "ws", resample_vars = "ws",
                         return_mc_se = TRUE, n_samples = 10L, seed = 1L)
  expect_true("mc_se" %in% colnames(mc_se_res))
})


test_that("nm_normalise cache key distinguishes return_discretisation_band, method, and n_strata", {
  skip_if_not_installed("lightgbm")
  p <- ft_panel(n = 250L, seed = 5L, pool = "gamma")
  model <- list()
  attr(model, "backend") <- "lightgbm"
  attr(model, "feature_names") <- "ws"

  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  local_mocked_bindings(nm_predict_lgb = function(model, newdata, verbose = FALSE, ...) {
    calls$n <- calls$n + 1L
    ft_analytic_f(newdata$ws)
  })

  cache_dir <- file.path(tempdir(), paste0("nmcache_ft_", as.integer(stats::runif(1, 1, 1e8))))
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)

  plain <- nm_normalise(
    p$df, model, resample_vars = "ws", n_samples = 5L, seed = 1L, n_cores = 1L,
    cache_dir = cache_dir, verbose = FALSE, method = "fast", n_strata = 40L
  )
  expect_false("discretisation_band" %in% colnames(plain))
  n1 <- calls$n
  expect_gt(n1, 0L)

  # Same call hits cache
  plain2 <- nm_normalise(
    p$df, model, resample_vars = "ws", n_samples = 5L, seed = 1L, n_cores = 1L,
    cache_dir = cache_dir, verbose = FALSE, method = "fast", n_strata = 40L
  )
  expect_identical(calls$n, n1)
  expect_identical(plain2, plain)

  # return_discretisation_band = TRUE must miss cache and return the column
  banded <- nm_normalise(
    p$df, model, resample_vars = "ws", n_samples = 5L, seed = 1L, n_cores = 1L,
    cache_dir = cache_dir, verbose = FALSE, method = "fast", n_strata = 40L,
    return_discretisation_band = TRUE
  )
  expect_gt(calls$n, n1)
  expect_true("discretisation_band" %in% colnames(banded))
  n2 <- calls$n

  # Different n_strata must miss cache
  s80 <- nm_normalise(
    p$df, model, resample_vars = "ws", n_samples = 5L, seed = 1L, n_cores = 1L,
    cache_dir = cache_dir, verbose = FALSE, method = "fast", n_strata = 80L
  )
  expect_gt(calls$n, n2)
  n3 <- calls$n

  # Different method must miss cache
  mc <- nm_normalise(
    p$df, model, resample_vars = "ws", n_samples = 5L, seed = 1L, n_cores = 1L,
    cache_dir = cache_dir, verbose = FALSE, method = "mc", n_strata = 40L
  )
  expect_gt(calls$n, n3)
  expect_s3_class(mc, "data.frame")
})


test_that("nm_long_term_series extracts date_unix + emi_base and validates columns", {
  dates <- ft_dates(10L)
  decom <- data.frame(
    date = dates,
    observed = seq(20, 29),
    date_unix = seq(-2, 2.5, length.out = 10L),
    day_julian = rep(0.5, 10L),
    emi_base = rep(25.0, 10L)
  )

  lt <- nm_long_term_series(decom)
  expect_s3_class(lt, "data.frame")
  expect_identical(colnames(lt), c("date", "long_term"))
  expect_equal(lt$long_term, decom$date_unix + decom$emi_base, tolerance = 1e-12)
  expect_identical(lt$date, dates)
  expect_identical(attr(lt, "series_name"), "long-term trend (separated)")

  # Positional frame without date column
  lt_pos <- nm_long_term_series(decom[, c("date_unix", "emi_base")])
  expect_identical(colnames(lt_pos), "long_term")
  expect_equal(lt_pos$long_term, decom$date_unix + decom$emi_base, tolerance = 1e-12)

  # Missing required columns raise nm_data_error
  expect_error(nm_long_term_series(decom[, c("date", "emi_base")]), class = "nm_data_error")
  expect_error(nm_long_term_series(decom[, c("date", "date_unix")]), class = "nm_data_error")
  expect_error(nm_long_term_series(list(date_unix = 1, emi_base = 2)), class = "nm_data_error")
})


test_that("nm_do_all supports normalise_method = 'dml' with impute/max_gap/log_transform parity", {
  skip_if_not_installed("lightgbm")
  n <- 24L * 16L
  dates <- ft_dates(n)
  df <- normet:::.nm_with_local_seed(17L, function() {
    hour <- as.integer(format(dates, "%H", tz = "UTC"))
    ws <- 4 + 1.2 * sin(2 * pi * hour / 24) + stats::rnorm(n, 0, 0.3)
    t2m <- 12 + 4 * sin(2 * pi * (hour - 9) / 24) + stats::rnorm(n, 0, 0.5)
    y <- 18 + 2.5 * (ws - 4) + 0.4 * (t2m - 12) + stats::rnorm(n, 0, 0.4)
    ws[c(10L, 50L, 120L)] <- NA_real_
    data.frame(date = dates, PM = pmax(y, 1.0), ws = ws, t2m = t2m, hour = hour)
  })
  fast_cfg <- list(n_trials = 1, cv_folds = 2, nrounds = 10, early_stopping_rounds = 5)

  expect_error(
    nm_do_all(df, target = "PM", covariates = c("ws", "t2m", "hour"),
              normalise_method = "bogus", verbose = FALSE),
    class = "nm_config_error"
  )
  expect_error(
    nm_do_all(df, target = "PM", covariates = c("ws", "t2m", "hour"),
              normalise_method = "dml", cross_fit = TRUE, verbose = FALSE),
    class = "nm_config_error"
  )

  out <- suppressWarnings(nm_do_all(
    df = df, target = "PM", backend = "lightgbm",
    covariates = c("ws", "t2m", "hour"),
    resample_vars = c("ws", "t2m"),
    model_config = fast_cfg,
    n_samples = 6L, seed = 17L, n_cores = 1L,
    cv_folds = 2L, embargo = 4L,
    impute = "median", max_gap = 6L,
    log_transform = TRUE,
    normalise_method = "dml",
    dml_cutoff_days = 30, dml_n_harmonics = 2L,
    method = "fast", n_strata = 32L,
    return_discretisation_band = TRUE,
    verbose = FALSE
  ))

  expect_s3_class(out$model, "nm_dml_result")
  expect_equal(out$model$n_harmonics, 2L)
  expect_equal(out$model$cutoff_days, 30)
  expect_true(all(c("date", "observed", "normalised", "discretisation_band", "fold") %in%
    colnames(out$res)))
  expect_equal(nrow(out$res), n)
  expect_true(all(out$res$normalised >= 0))
  # 0b8dddc parity: df_prep is imputed and on log1p scale
  expect_false(anyNA(out$df_prep$ws))
  expect_equal(out$df_prep$value, log1p(df$PM), tolerance = 1e-12)

  # nm_do_all_unc with normalise_method = "dml"
  expect_error(
    nm_do_all_unc(df, target = "PM", covariates = c("ws", "t2m", "hour"),
                  normalise_method = "dml", unc_method = "block_bootstrap",
                  n_models = 1L, verbose = FALSE),
    class = "nm_config_error"
  )
  unc_dml <- suppressWarnings(nm_do_all_unc(
    df = df, target = "PM", backend = "lightgbm",
    covariates = c("ws", "t2m", "hour"),
    resample_vars = c("ws", "t2m"),
    model_config = fast_cfg,
    n_samples = 5L, n_models = 2L, seed = 17L, n_cores = 1L,
    cv_folds = 2L, embargo = 4L,
    normalise_method = "dml", dml_cutoff_days = 30, dml_n_harmonics = 2L,
    method = "fast", n_strata = 32L, verbose = FALSE
  ))
  expect_true(all(c("observed", "mean", "weighted", "lower_bound", "upper_bound") %in%
    colnames(unc_dml$res)))
  expect_gt(nrow(unc_dml$mod_stats), 0L)
})


test_that("nm_config_single and nm_config_unc stay synced with nm_do_all and nm_do_all_unc", {
  cfg_s <- nm_config_single(
    target = "NO2", covariates = c("ws", "t2m"),
    log_transform = TRUE, impute = "train_median", max_gap = 4L,
    embargo = 12L, cross_fit = FALSE, paired = "log_ratio",
    normalise_method = "dml", dml_cutoff_days = 60, dml_n_harmonics = 3L,
    method = "fast", n_strata = 80L, return_discretisation_band = TRUE,
    n_cores = 1L
  )
  expect_true(all(c(
    "log_transform", "impute", "max_gap", "embargo", "cross_fit", "paired",
    "normalise_method", "dml_cutoff_days", "dml_n_harmonics",
    "method", "n_strata", "return_discretisation_band", "n_cores"
  ) %in% names(cfg_s)))
  # Every key except ...-forwarded block_mode/control_variates must be a formal of nm_do_all
  do_all_formals <- names(formals(nm_do_all))
  expect_true(all(setdiff(names(cfg_s), c("block_mode", "control_variates")) %in% do_all_formals))

  cfg_u <- nm_config_unc(
    target = "NO2", covariates = c("ws", "t2m"),
    n_models = 3L, unc_method = "block_bootstrap", ci_method = "student_t",
    block_length = 24L, method = "fast", n_strata = 64L,
    return_discretisation_band = TRUE, n_cores = 1L
  )
  expect_false("aggregate" %in% names(cfg_u))
  expect_false("cache_dir" %in% names(cfg_u))
  expect_true(all(names(cfg_u) %in% names(formals(nm_do_all_unc))))
  expect_identical(cfg_u$unc_method, "block_bootstrap")
  expect_identical(cfg_u$ci_method, "student_t")
  expect_identical(cfg_u$n_strata, 64L)
})


test_that("nm_rolling, nm_decom_emi, nm_decom_met, and nm_decompose forward fast-track options", {
  skip_if_not_installed("lightgbm")
  n <- 24L * 10L
  dates <- ft_dates(n)
  df <- normet:::.nm_with_local_seed(9L, function() {
    ws <- stats::runif(n, 1, 8)
    t2m <- stats::rnorm(n, 15, 3)
    data.frame(
      date = dates,
      value = 20 + 2 * ws + 0.5 * t2m + stats::rnorm(n, 0, 0.3),
      ws = ws, t2m = t2m,
      date_unix = as.numeric(dates),
      day_julian = as.integer(format(dates, "%j", tz = "UTC")),
      weekday = as.integer(format(dates, "%u", tz = "UTC")),
      hour = as.integer(format(dates, "%H", tz = "UTC"))
    )
  })
  model <- list()
  attr(model, "backend") <- "lightgbm"
  attr(model, "feature_names") <- c("ws", "t2m", "date_unix", "hour")
  local_mocked_bindings(
    nm_predict_lgb = function(model, newdata, verbose = FALSE, ...) {
      20 + 2 * newdata$ws + 0.5 * newdata$t2m +
        1e-6 * (newdata$date_unix - min(df$date_unix)) + 0.1 * newdata$hour
    },
    nm_extract_features = function(model, importance_ascending = FALSE, ...) {
      c("ws", "t2m", "date_unix", "hour")
    }
  )

  # nm_rolling with fast track is seed-invariant
  r1 <- nm_rolling(df, model = model, covariates = c("ws", "t2m", "date_unix", "hour"),
                   resample_vars = c("ws", "t2m"), window_days = 5, rolling_every = 5,
                   n_samples = 4L, seed = 1L, verbose = FALSE,
                   method = "fast", n_strata = 20L)
  r2 <- nm_rolling(df, model = model, covariates = c("ws", "t2m", "date_unix", "hour"),
                   resample_vars = c("ws", "t2m"), window_days = 5, rolling_every = 5,
                   n_samples = 4L, seed = 999L, verbose = FALSE,
                   method = "fast", n_strata = 20L)
  expect_identical(r1, r2)

  # nm_decompose / nm_decom_emi / nm_decom_met forward fast-track options
  emi <- nm_decompose(method = "emission", df = df, model = model,
                      n_samples = 4L, n_cores = 1L, verbose = FALSE,
                      normalise_method = "fast", n_strata = 20L)
  expect_true(all(c("date_unix", "emi_base") %in% colnames(emi)))
  lt <- nm_long_term_series(emi)
  expect_equal(nrow(lt), nrow(emi))

  met1 <- nm_decompose(method = "meteorology", df = df, model = model,
                       n_samples = 4L, seed = 1L, n_cores = 1L, verbose = FALSE,
                       normalise_method = "fast", n_strata = 20L)
  met2 <- nm_decompose(method = "meteorology", df = df, model = model,
                       n_samples = 4L, seed = 999L, n_cores = 1L, verbose = FALSE,
                       normalise_method = "fast", n_strata = 20L)
  expect_equal(met1$emi_total, met2$emi_total, tolerance = 1e-12)
  expect_equal(met1$ws, met2$ws, tolerance = 1e-12)
})
