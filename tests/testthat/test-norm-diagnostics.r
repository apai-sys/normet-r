# Counterfactual separability audit and normalisation diagnostics integration.
# Ported from normet-py's analysis/diagnostics.py and
# tests/test_counterfactual_world_model.py.

test_that("nm_counterfactual_separability_audit pins linear metrics to normet-py main", {
  n <- 120L
  t_idx <- seq.int(0L, n - 1L)
  w1 <- sin(2.0 * pi * t_idx / 17.0) + 0.5 * cos(2.0 * pi * t_idx / 7.0)
  w2 <- cos(2.0 * pi * t_idx / 23.0)
  X <- cbind(ws = w1, t2m = w2)
  u <- 0.25 * sin(2.0 * pi * t_idx / 5.0) + 0.15 * cos(2.0 * pi * t_idx / 3.0)
  y_obs <- exp(3.2 + 0.8 * w1 + u)
  y_fact <- exp(3.2 + 0.5 * w1)

  audit <- nm_counterfactual_separability_audit(
    y_obs, y_fact, X,
    nonlinear = FALSE, met_names = c("ws", "t2m"),
    n_boot = 50L, block_length = 12L, seed = 7L
  )

  expect_s3_class(audit, "nm_separability_audit")
  expect_identical(audit$n_obs, 120L)
  expect_equal(audit$rc_score_linear, 0.5214159617911267, tolerance = 1e-10)
  expect_true(is.na(audit$rc_score_nonlinear))
  expect_equal(audit$rc_score_last_block, 0.4835551468733516, tolerance = 1e-10)
  expect_equal(audit$interaction_rho_lb_raw, 0.8703493364275314, tolerance = 1e-10)
  expect_equal(audit$interaction_rho_lb_log, 0.14095500196595048, tolerance = 1e-10)
  expect_equal(audit$optimal_power_gamma, 0.0, tolerance = 1e-12)
  expect_equal(audit$interaction_rho_lb_optimal_power, 0.14095500196595048, tolerance = 1e-10)
  expect_equal(audit$spread_r2_raw, 0.22444726825162453, tolerance = 1e-10)
  expect_equal(audit$spread_r2_log, 0.08468904311720837, tolerance = 1e-10)
  expect_equal(audit$floor_saturation_rate, 0.0, tolerance = 1e-12)
  expect_equal(audit$ceiling_saturation_rate, 0.0, tolerance = 1e-12)
  expect_equal(audit$residual_fresh_share, 0.4991817468567654, tolerance = 1e-10)
  expect_identical(audit$top_rc_feature, "ws")
  expect_identical(audit$top_interaction_feature, "ws")
  expect_identical(audit$recommended_coordinate, "log1p")
  expect_equal(audit$rc_by_feature[["ws"]], 0.5214521580457951, tolerance = 1e-10)
  expect_equal(audit$rc_by_feature[["t2m"]], 0.05381809540046323, tolerance = 1e-10)
  expect_equal(audit$rho_lb_by_feature[["ws"]], 0.8781104544357864, tolerance = 1e-10)
  expect_equal(audit$rho_lb_by_feature[["t2m"]], 0.0, tolerance = 1e-10)
  expect_true(is.finite(audit$rc_score_linear_upper95))
  expect_gte(audit$rc_score_linear_upper95, audit$rc_score_linear - 1e-12)
})

test_that("separability audit distinguishes additive, multiplicative and misspecified DGPs", {
  set.seed(101)
  n <- 360L
  w <- stats::rnorm(n, mean = 0.0, sd = 1.0)
  X <- matrix(w, ncol = 1L)

  # 1. Pure additive homoscedastic DGP: low rho_lb and low RC-score
  y_add <- 40.0 + 6.0 * w + stats::rnorm(n, mean = 0.0, sd = 1.0)
  y_fact_add <- 40.0 + 6.0 * w
  audit_add <- nm_counterfactual_separability_audit(
    y_add, y_fact_add, X, nonlinear = TRUE, n_boot = 60L, seed = 1L
  )
  expect_lt(audit_add$interaction_rho_lb_raw, 0.05)
  expect_lt(audit_add$rc_score_linear, 0.05)
  expect_equal(audit_add$floor_saturation_rate, 0.0)
  expect_true(is.finite(audit_add$rc_score_nonlinear))

  # 2. Multiplicative heteroscedastic DGP: raw rho_lb high, log1p rho_lb low
  eps <- exp(stats::rnorm(n, mean = 0.0, sd = 0.35))
  y_mult <- exp(3.2 + 0.9 * w) * eps
  y_fact_mult <- exp(3.2 + 0.9 * w + 0.5 * 0.35^2)
  audit_mult <- nm_counterfactual_separability_audit(
    y_mult, y_fact_mult, X, nonlinear = TRUE, n_boot = 60L, seed = 2L
  )
  expect_gt(audit_mult$interaction_rho_lb_raw, 0.15)
  expect_lt(audit_mult$interaction_rho_lb_log, 0.05)
  expect_identical(audit_mult$recommended_coordinate, "log1p")
  expect_gt(audit_mult$interaction_w2_lb_raw, audit_mult$interaction_w2_lb_log)
  expect_lte(audit_mult$optimal_power_gamma, 0.5)
  expect_lte(audit_mult$interaction_rho_lb_optimal_power, audit_mult$interaction_rho_lb_raw + 1e-6)

  # 3. Misspecified factual predictor (wrong weather slope): RC-score > 0.25
  y_fact_bad <- 40.0 + 1.5 * w
  audit_bad <- nm_counterfactual_separability_audit(
    y_add, y_fact_bad, X, nonlinear = FALSE, n_boot = 60L, seed = 3L
  )
  expect_gt(audit_bad$rc_score_linear, 0.25)

  # 4. Strongly non-separable interaction in both raw and log coordinates
  #    (variance grows strongly with w on log scale too -> conserved_or_rank)
  sig_log <- 0.05 + 0.55 * pmax(w, 0.0)
  y_nonsep <- exp(3.0 + 0.2 * w + sig_log * stats::rnorm(n))
  y_fact_nonsep <- exp(3.0 + 0.2 * w)
  audit_nonsep <- nm_counterfactual_separability_audit(
    y_nonsep, y_fact_nonsep, X, nonlinear = TRUE, n_boot = 40L, seed = 4L
  )
  expect_gt(audit_nonsep$interaction_rho_lb_raw, 0.15)
  expect_gt(audit_nonsep$interaction_rho_lb_log, 0.15)
  expect_identical(audit_nonsep$recommended_coordinate, "conserved_or_rank")
})

test_that("separability audit detects floor saturation, ceiling clipping, persistence and drivers", {
  set.seed(77)
  n <- 320L
  ws <- stats::rnorm(n, mean = 0.0, sd = 1.0)
  noise_cov <- stats::rnorm(n, mean = 0.0, sd = 1.0)
  X <- data.frame(ws = ws, noise = noise_cov)

  # Floor-clamped DGP (> 20% zeros)
  y_floor <- pmax(0.0, 2.0 + 4.0 * ws + stats::rnorm(n, mean = 0.0, sd = 0.5))
  y_fact_floor <- pmax(0.0, 2.0 + 4.0 * ws)
  audit_floor <- nm_counterfactual_separability_audit(
    y_floor, y_fact_floor, X, nonlinear = FALSE, n_boot = 40L, seed = 4L
  )
  expect_gt(audit_floor$floor_saturation_rate, 0.15)

  # Ceiling-clamped DGP (~ 20% at cap)
  y_add <- 30.0 + 5.0 * ws + stats::rnorm(n, mean = 0.0, sd = 1.0)
  cap <- as.numeric(stats::quantile(y_add, probs = 0.80, names = FALSE))
  y_ceil <- pmin(y_add, cap)
  y_fact_ceil <- pmin(30.0 + 5.0 * ws, cap)
  audit_ceil <- nm_counterfactual_separability_audit(
    y_ceil, y_fact_ceil, X, nonlinear = FALSE, n_boot = 40L, seed = 8L
  )
  expect_gt(audit_ceil$ceiling_saturation_rate, 0.15)

  # Persistent AR(1) vs iid residual fresh share
  y_fact_good <- exp(3.4 + 0.6 * ws)
  u_pers <- numeric(n)
  cur <- 0.0
  for (i in seq_len(n)) {
    cur <- 0.85 * cur + stats::rnorm(1L, mean = 0.0, sd = 0.15)
    u_pers[i] <- cur
  }
  audit_pers <- nm_counterfactual_separability_audit(
    y_fact_good * exp(u_pers), y_fact_good, X, nonlinear = FALSE, n_boot = 20L, seed = 7L
  )
  audit_iid <- nm_counterfactual_separability_audit(
    y_fact_good + stats::rnorm(n, mean = 0.0, sd = 2.0),
    y_fact_good, X, nonlinear = FALSE, n_boot = 20L, seed = 7L
  )
  expect_lt(audit_pers$residual_fresh_share, 0.5)
  expect_gt(audit_iid$residual_fresh_share, 0.75)

  # Per-feature drivers detect ws over noise
  y_mult <- exp(3.4 + 0.6 * ws + u_pers)
  y_fact_biased <- exp(3.4 + 0.35 * ws)
  audit_drv <- nm_counterfactual_separability_audit(
    y_mult, y_fact_biased, X, nonlinear = FALSE, n_boot = 40L, block_length = 16L, seed = 7L
  )
  expect_identical(audit_drv$top_rc_feature, "ws")
  expect_identical(audit_drv$top_interaction_feature, "ws")
  expect_setequal(names(audit_drv$rc_by_feature), c("ws", "noise"))
  expect_setequal(names(audit_drv$rho_lb_by_feature), c("ws", "noise"))

  # Insufficient data (< 10 finite rows) degrades cleanly and print works
  small <- nm_counterfactual_separability_audit(1:5, 1:5, matrix(1:5, ncol = 1L))
  expect_s3_class(small, "nm_separability_audit")
  expect_identical(small$n_obs, 5L)
  expect_identical(small$recommended_coordinate, "insufficient_data")
  expect_true(is.nan(small$rc_score_linear))

  out <- utils::capture.output(vis <- withVisible(print.nm_separability_audit(audit_drv)))
  expect_false(vis$visible)
  expect_true(any(grepl("CounterfactualSeparabilityAudit", out)))
  expect_true(any(grepl("top drivers: rc=ws, interaction=ws", out)))

  # Caller RNG state is preserved
  set.seed(555)
  r_before <- stats::runif(1)
  set.seed(555)
  invisible(nm_counterfactual_separability_audit(
    y_mult, y_fact_biased, X, nonlinear = FALSE, n_boot = 30L, seed = 9L
  ))
  r_after <- stats::runif(1)
  expect_equal(r_after, r_before)
})

test_that("base spline/poly nonlinear OOF fallback captures nonlinear structure", {
  set.seed(42)
  n <- 180L
  x <- stats::rnorm(n)
  y <- 2.0 * x^2 - 1.0 + stats::rnorm(n, mean = 0.0, sd = 0.25)
  folds <- list(
    list(train = 61:180, test = 1:60),
    list(train = c(1:60, 121:180), test = 61:120),
    list(train = 1:120, test = 121:180)
  )
  oof_lin <- normet:::.nm_oof_ridge_predict(matrix(x, ncol = 1L), y, folds)
  oof_nl <- normet:::.nm_oof_poly_spline_predict(matrix(x, ncol = 1L), y, folds)
  r2_lin <- normet:::.nm_oof_r2_raw(y, oof_lin)
  r2_nl <- normet:::.nm_oof_r2_raw(y, oof_nl)
  expect_lt(r2_lin, 0.1)
  expect_gt(r2_nl, 0.85)
})

test_that("nm_diagnose_normalisation wires counterfactual_diagnostics, warnings and summary", {
  set.seed(202)
  n <- 300L
  dates <- seq(from = as.POSIXct("2024-01-01 00:00:00", tz = "UTC"), by = 3600, length.out = n)
  w <- stats::rnorm(n, mean = 0.0, sd = 1.0)
  met_df <- data.frame(date = dates, w = w)

  # Multiplicative heteroscedastic case triggers log_transform recommendation
  eps <- exp(stats::rnorm(n, mean = 0.0, sd = 0.35))
  y_mult <- exp(3.2 + 0.9 * w) * eps
  y_fact_mult <- exp(3.2 + 0.9 * w + 0.5 * 0.35^2)
  norm_mult <- data.frame(
    date = dates,
    observed = y_mult,
    normalised = mean(y_mult) + stats::rnorm(n, mean = 0.0, sd = 0.2),
    factual = y_fact_mult
  )
  diag_mult <- nm_diagnose_normalisation(
    norm_mult, met_df, met_cols = "w", nonlinear_wrf = TRUE, seed = 2L
  )
  expect_s3_class(diag_mult, "nm_normalisation_diagnostics")
  expect_s3_class(diag_mult$counterfactual_diagnostics, "nm_separability_audit")
  expect_null(diag_mult$thermal_mediation)
  expect_null(diag_mult$diurnal_eiv)
  expect_identical(diag_mult$counterfactual_diagnostics$recommended_coordinate, "log1p")
  expect_true(any(grepl("log_transform=TRUE", diag_mult$warnings, fixed = TRUE)))

  sm <- summary(diag_mult)
  expect_s3_class(sm, "data.frame")
  expect_true("cf_recommended_coordinate" %in% sm$metric)
  expect_false("cf_rc_by_feature" %in% sm$metric)
  expect_false("cf_rho_lb_by_feature" %in% sm$metric)
  expect_identical(
    sm$value[sm$metric == "cf_recommended_coordinate"],
    "log1p"
  )

  p_out <- utils::capture.output(print(diag_mult))
  expect_true(any(grepl("separability:", p_out)))

  # audit_separability = FALSE skips counterfactual_diagnostics and keeps numeric summary
  diag_off <- nm_diagnose_normalisation(
    norm_mult, met_df, met_cols = "w", nonlinear_wrf = FALSE,
    temp_col = "w", audit_separability = FALSE
  )
  expect_null(diag_off$counterfactual_diagnostics)
  sm_off <- summary(diag_off)
  expect_true(is.numeric(sm_off$value))
  expect_false("cf_recommended_coordinate" %in% sm_off$metric)

  # Floor saturation warning inside nm_diagnose_normalisation
  y_floor <- pmax(0.0, 2.0 + 4.0 * w + stats::rnorm(n, mean = 0.0, sd = 0.5))
  y_fact_floor <- pmax(0.0, 2.0 + 4.0 * w)
  norm_floor <- data.frame(
    date = dates,
    observed = y_floor,
    normalised = rep(2.0, n) + stats::rnorm(n, mean = 0.0, sd = 0.1),
    factual = y_fact_floor
  )
  diag_floor <- nm_diagnose_normalisation(
    norm_floor, met_df, met_cols = "w", nonlinear_wrf = FALSE, seed = 4L
  )
  expect_gt(diag_floor$counterfactual_diagnostics$floor_saturation_rate, 0.15)
  expect_true(any(grepl("saturation", tolower(diag_floor$warnings))))

  # Ceiling clipping warning inside nm_diagnose_normalisation
  y_add <- 30.0 + 5.0 * w + stats::rnorm(n, mean = 0.0, sd = 1.0)
  cap <- as.numeric(stats::quantile(y_add, probs = 0.80, names = FALSE))
  norm_ceil <- data.frame(
    date = dates,
    observed = pmin(y_add, cap),
    normalised = mean(pmin(y_add, cap)) + stats::rnorm(n, mean = 0.0, sd = 0.1),
    factual = pmin(30.0 + 5.0 * w, cap)
  )
  diag_ceil <- nm_diagnose_normalisation(
    norm_ceil, met_df, met_cols = "w", nonlinear_wrf = FALSE, seed = 8L
  )
  expect_gt(diag_ceil$counterfactual_diagnostics$ceiling_saturation_rate, 0.15)
  expect_true(any(grepl("ceiling clipping", tolower(diag_ceil$warnings))))
})
