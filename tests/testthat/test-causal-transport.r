# Transport/causal layer v2: donor screening, donut sensitivity, honest-DiD
# bounds, refitting conformal inference, the harmonic counterfactual and the
# plotting helpers that accompany them. Ported from normet-py's
# tests/test_transport.py, tests/test_causal_v2.py and
# tests/test_counterfactual_harmonic.py.

transport_screen_fixture <- function() {
  ts <- as.POSIXct("2023-06-01", tz = "UTC") + seq(0, by = 6 * 3600, length.out = 10)
  rows <- list()
  for (i in seq_along(ts)) {
    for (spec in list(
      list(unit = "D_down", lat = if (i <= 8) 51.52 else 54.0, h = 300),
      list(unit = "D_hi", lat = 51.52, h = 2500),
      list(unit = "D_far", lat = 55.0, h = 300)
    )) {
      for (age in c(0, -3, -6)) {
        rows[[length(rows) + 1L]] <- data.frame(
          receptor_date = ts[i], site = spec$unit, age_h = age,
          lat = spec$lat + 0.02 * abs(age), lon = 0.02 * abs(age),
          height = if (age != 0) spec$h else 200, blh = 800,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  do.call(rbind, rows)
}

donut_fixture <- function() {
  set.seed(11)
  dates <- as.POSIXct("2023-01-01", tz = "UTC") + seq(0, by = 86400, length.out = 60)
  coords <- list(
    T = c(51.5, 0.0), NEAR = c(51.6, 0.0), DW = c(51.5, 1.15),
    D1 = c(52.4, 0.0), D2 = c(50.6, 0.0), D3 = c(51.5, -1.4), D4 = c(52.2, -1.2)
  )
  common <- 20 + 3 * sin(seq(0, 6 * pi, length.out = 60))
  df <- do.call(rbind, lapply(names(coords), function(u) {
    v <- common + rnorm(60, 0, 0.2)
    if (u == "T") v[41:60] <- v[41:60] + 8
    if (u == "DW") v[41:60] <- v[41:60] + 5
    data.frame(date = dates, unit = u, value = v,
      lat = coords[[u]][1], lon = coords[[u]][2], stringsAsFactors = FALSE)
  }))
  ep_rows <- list()
  for (td in as.POSIXct("2023-01-05", tz = "UTC") + seq(0, by = 5 * 86400, length.out = 5)) {
    for (age in c(0, -6, -12)) {
      ep_rows[[length(ep_rows) + 1L]] <- data.frame(
        site = "DW", receptor_date = td, age_h = age,
        lat = 51.5, lon = if (age == 0) 1.15 else if (age == -6) 0.02 else -0.8,
        height = 300, blh = 1000, start_height = 100, traj_id = 1,
        stringsAsFactors = FALSE
      )
    }
    for (u in c("D1", "D2", "D3", "D4")) {
      la0 <- coords[[u]][1]
      lo0 <- coords[[u]][2]
      for (age in c(0, -6, -12)) {
        ep_rows[[length(ep_rows) + 1L]] <- data.frame(
          site = u, receptor_date = td, age_h = age,
          lat = la0 + 0.1 * abs(age), lon = lo0 - 0.1 * abs(age),
          height = 300, blh = 1000, start_height = 100, traj_id = 1,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  list(df = df, ep = do.call(rbind, ep_rows), donors = c("NEAR", "DW", "D1", "D2", "D3", "D4"))
}

test_that("trajectory QC columns are recognised by suffix and height", {
  expect_true(nm_is_trajectory_qc_column("traj_n_endpoints"))
  expect_true(nm_is_trajectory_qc_column("traj_age_max_h"))
  expect_true(nm_is_trajectory_qc_column("traj_n_endpoints_500m"))
  expect_true(nm_is_trajectory_qc_column("traj_age_max_h_1500m"))
  expect_false(nm_is_trajectory_qc_column("traj_resid_N"))
  expect_false(nm_is_trajectory_qc_column("resid_N"))
  expect_false(nm_is_trajectory_qc_column("traj_age_max_h_500"))
  expect_false(nm_is_trajectory_qc_column(NA_character_))
})

test_that("donor-back transport screening flags downwind spillover", {
  ep <- transport_screen_fixture()
  donors <- data.frame(unit = c("D_down", "D_hi", "D_far"),
    lat = c(52, 52, 55), lon = c(1, 1, 3), stringsAsFactors = FALSE)
  out <- nm_screen_donor_transport(ep, 51.5, 0, donors,
    mode = "donor_back", radius_km = 30)
  expect_equal(out$unit, c("D_down", "D_hi", "D_far"))
  expect_equal(out$hit_frac, c(0.8, 0, 0))
  expect_true(out$flagged[1])
  expect_false(out$flagged[2])
  expect_false(out$flagged[3])
  expect_equal(unique(out$role), "downwind_spillover")
  expect_true(all(is.finite(out$mean_footprint)))
  expect_error(nm_screen_donor_transport(ep, 51.5, 0, donors, mode = "x"),
    "mode must be")
  expect_error(nm_screen_donor_transport(ep, 51.5, 0, donors, radius_km = 0),
    "radius_km must be positive")
})

test_that("treated-back screening finds the upwind donor", {
  ep <- transport_screen_fixture()
  donors <- data.frame(unit = c("U_near", "U_far"),
    lat = c(51.6, 40), lon = c(0, -20), stringsAsFactors = FALSE)
  out <- nm_screen_donor_transport(ep, 51.5, 0, donors,
    mode = "treated_back", radius_km = 40)
  expect_gt(out$hit_frac[out$unit == "U_near"], 0.3)
  expect_equal(out$hit_frac[out$unit == "U_far"], 0)
  expect_equal(unique(out$role), "upwind_coupled")
})

test_that("screen_donors excludes the donut hole and the spillover donor", {
  fx <- donut_fixture()
  scr <- nm_screen_donors(fx$df, fx$donors, "T", min_distance_km = 25,
    endpoints = fx$ep, transport_mode = "donor_back",
    transport_radius_km = 40, max_exposure_frac = 0.10)
  expect_match(scr$reasons$NEAR, "within_donut")
  expect_match(scr$reasons$DW, "transport_spillover")
  expect_equal(scr$kept_donors, c("D1", "D2", "D3", "D4"))
  expect_equal(scr$dropped_donors, c("NEAR", "DW"))
  expect_true(all(scr$summary$kept[match(c("D1", "D2", "D3", "D4"), scr$summary$donor)]))
  expect_false(scr$summary$kept[match("DW", scr$summary$donor)])
  expect_error(nm_screen_donors(fx$df, fx$donors, "T", min_distance_km = -1),
    "min_distance_km must be >= 0")
  expect_error(nm_screen_donors(fx$df, fx$donors, "T",
    min_distance_km = 100, max_distance_km = 50), "cannot exceed")
})

test_that("donut-hole sensitivity reports every specification and its fits", {
  fx <- donut_fixture()
  sens <- nm_donut_hole_sensitivity(fx$df, date_col = "date", unit_col = "unit",
    outcome_col = "value", treated_unit = "T", cutoff_date = "2023-02-10",
    donors = fx$donors, radii_km = c(0, 25), endpoints = fx$ep,
    transport_radius_km = 40, scm_backend = "ascm")
  expect_equal(sens$spec, c("all", "donut>=25km", "transport_screened"))
  expect_equal(sens$n_donors, c(6L, 5L, 5L))
  expect_equal(sens$n_dropped, c(0L, 1L, 1L))
  expect_equal(sens$transport_screened, c(FALSE, FALSE, TRUE))
  expect_true(all(is.finite(sens$att)))
  expect_true(all(is.finite(sens$effective_n_donors)))
  expect_true(all(c("all", "donut>=25km", "transport_screened") %in% names(attr(sens, "fits"))))
  clean_att <- sens$att[sens$spec == "transport_screened"]
  expect_gt(clean_att, 6.5)
  expect_lt(clean_att, 9.5)
  expect_error(nm_donut_hole_sensitivity(fx$df, treated_unit = "T",
    cutoff_date = "2023-02-10", scm_backend = "nope"), "Unsupported scm_backend")
})

test_that("honest-DiD bounds are nested across methods and break down at zero effect", {
  set.seed(1)
  dates <- as.POSIXct("2023-01-01", tz = "UTC") + seq(0, by = 86400, length.out = 80)
  i <- seq_len(80) - 1
  syn <- data.frame(
    date = dates,
    observed = 10 + 0.7 * sin(i / 3) + 0.05 * sin(i / 1.3) +
      ifelse(i >= 50, 3, 0) + 0.2 * cos(i / 1.7),
    synthetic = 10 + 0.7 * sin(i / 3) + 0.2 * cos(i / 1.7)
  )
  for (method in c("relative_magnitude", "level_magnitude", "smoothness")) {
    hd <- nm_honest_did_bounds(syn, "2023-02-20", method = method)
    expect_s3_class(hd, "nm_honest_did_result")
    expect_true(all(diff(hd$table$ci_high - hd$table$ci_low) >= -1e-12))
    expect_true(all(hd$table$ci_low <= hd$table$id_low + 1e-12))
    expect_true(all(hd$table$ci_high >= hd$table$id_high - 1e-12))
    expect_true(is.finite(hd$breakdown_m))
    expect_gt(hd$breakdown_m, 0)
    expect_lte(hd$breakdown_m, hd$breakdown_m_id + 1e-9)
    expect_equal(hd$n_pre, 50L)
    expect_equal(hd$n_post, 30L)
  }
  syn_null <- syn
  syn_null$observed[syn_null$date >= as.POSIXct("2023-02-20", tz = "UTC")] <-
    syn_null$synthetic[syn_null$date >= as.POSIXct("2023-02-20", tz = "UTC")]
  hd_null <- nm_honest_did_bounds(syn_null, "2023-02-20")
  expect_equal(hd_null$breakdown_m, 0)
  expect_equal(hd_null$breakdown_m_id, 0)
  expect_error(nm_honest_did_bounds(syn, "2023-02-20", method = "nope"),
    "method must be")
  expect_error(nm_honest_did_bounds(syn, "2023-02-20", ci_level = 1),
    "ci_level must be")
  expect_output(print(hd_null), "honest DiD")
})

test_that("pre-trend test offers HAC standard errors", {
  set.seed(1)
  dates <- as.POSIXct("2023-01-01", tz = "UTC") + seq(0, by = 86400, length.out = 60)
  e <- as.numeric(stats::filter(rnorm(60, sd = 0.4), 0.7, method = "recursive"))
  syn <- data.frame(date = dates, observed = 10 + e, synthetic = 10)
  ols <- nm_pre_trend_test(syn, "2023-03-01")
  hac <- nm_pre_trend_test(syn, "2023-03-01", se_type = "hac")
  expect_equal(ols$se_type, "ols")
  expect_equal(hac$se_type, "hac")
  expect_equal(ols$slope, hac$slope, tolerance = 1e-12)
  expect_gt(hac$se_slope, 0)
  expect_gt(hac$hac_lags, 0)
  expect_error(nm_pre_trend_test(syn, "2023-03-01", se_type = "nope"),
    "se_type must be")
})

conformal_fixture <- function(shift = 5) {
  dates <- as.POSIXct("2023-01-01", tz = "UTC") + seq(0, by = 86400, length.out = 40)
  t <- seq_len(40) - 1
  base <- 20 + 2 * sin(t / 8) + 0.4 * sin(t / 1.7)
  df <- do.call(rbind, lapply(seq_along(c("T", "D1", "D2", "D3", "D4")), function(k) {
    u <- c("T", "D1", "D2", "D3", "D4")[k]
    v <- base + 0.2 * cos(t / (2 + k))
    if (u == "T") v[28:40] <- v[28:40] + shift
    data.frame(date = dates, unit = u, value = v, stringsAsFactors = FALSE)
  }))
  df
}

test_that("refitting conformal inference brackets the ATT and rejects the null", {
  df <- conformal_fixture(5)
  ci <- nm_conformal_inference(df, "date", "unit", "value", "T", "2023-01-29",
    scm_backend = "ascm", grid_points = 9, pointwise = TRUE)
  expect_gt(ci$att, 4)
  expect_lt(ci$att, 6)
  expect_lte(ci$low, ci$att)
  expect_gte(ci$high, ci$att)
  expect_lt(ci$p_value, 0.1)
  expect_true(ci$refit)
  expect_true("ci_connected" %in% names(ci))
  expect_true(is.logical(ci$ci_connected) && length(ci$ci_connected) == 1L)
  expect_equal(ci$n_pre, 28L)
  expect_equal(ci$n_post, 12L)
  expect_equal(ci$n_perm, 40L)
  expect_equal(ci$permutation, "circular")
  expect_true(all(c("tau", "p_value") %in% colnames(ci$grid)))
  expect_equal(nrow(ci$pointwise), 12L)
  expect_true(all(ci$pointwise$lower <= ci$pointwise$upper))
  expect_equal(ci$pointwise$lower, ci$pointwise$effect - (ci$pointwise$upper - ci$pointwise$effect),
    tolerance = 1e-12)
  null <- nm_conformal_inference(conformal_fixture(0), "date", "unit", "value",
    "T", "2023-01-29", scm_backend = "ascm", grid_points = 9, pointwise = FALSE)
  expect_gt(null$p_value, 0.2)
  expect_error(nm_conformal_inference(df, "date", "unit", "value", "T",
    "2023-01-29", statistic = "nope"), "statistic must be")
  expect_error(nm_conformal_inference(df, "date", "unit", "value", "T",
    "2023-01-29", permutation = "nope"), "permutation must be")
})

harmonic_fixture <- function(n_hours = 24 * 120) {
  idx <- as.POSIXct("2019-01-01", tz = "UTC") + seq(0, by = 3600, length.out = n_hours)
  lt <- as.POSIXlt(idx)
  season <- 10 + 6 * sin(2 * pi * (lt$yday + 1) / 365.25)
  base <- season + 2 * sin(2 * pi * lt$hour / 24)
  values <- base + 0.5 * sin(seq_along(idx) / 7)
  values[lt$yday >= 50] <- values[lt$yday >= 50] + 12
  data.frame(date = idx, value = values)
}

test_that("harmonic model recovers the injected step and its bands", {
  full <- harmonic_fixture()
  mod <- nm_harmonic_counterfactual(n_harmonics = 2, alpha_ridge = "auto")
  ev <- nm_harmonic_evaluate(mod, full,
    train_end_date = "2019-02-10 23:00:00",
    intervention_start_date = "2019-02-20 00:00:00",
    uncertainty = "parametric")
  expect_s3_class(ev, "nm_harmonic_result")
  expect_gt(ev$summary_metrics$net_impact_ugm3, 10)
  expect_lt(ev$summary_metrics$net_impact_ugm3, 14)
  expect_lt(abs(ev$validation_bias_pct), 5)
  expect_true(all(ev$counterfactual_p10 <= ev$counterfactual_bau + 1e-9))
  expect_true(all(ev$counterfactual_p90 >= ev$counterfactual_bau - 1e-9))
  expect_equal(ev$counterfactual_p90 - ev$counterfactual_bau,
    ev$counterfactual_bau - ev$counterfactual_p10, tolerance = 1e-8)
  df <- as.data.frame(ev)
  expect_equal(colnames(df), c("date", "observed", "counterfactual_bau",
    "counterfactual_p10", "counterfactual_p90", "impact", "impact_pct"))
  expect_equal(nrow(df), nrow(full))
  # The baseline is not told the post-period step: BAU stays near the
  # seasonal baseline rather than following the observed anomaly.
  post <- df$date >= as.POSIXct("2019-02-20", tz = "UTC")
  expect_lt(abs(mean(df$impact[post]) -
    mean(df$observed[post] - df$counterfactual_bau[post])), 1e-9)
  # The fit is a function of the baseline only: refitting on the baseline
  # alone predicts the same BAU.
  baseline <- full[full$date <= as.POSIXct("2019-02-10 23:00:00", tz = "UTC"), ]
  fitted <- nm_harmonic_fit(mod, baseline)
  bau2 <- nm_harmonic_predict(fitted, full$date)
  expect_equal(as.numeric(bau2), ev$counterfactual_bau, tolerance = 1e-8)
  expect_equal(ev$fitted$alpha_selected, fitted$alpha_selected, tolerance = 1e-12)
})

test_that("harmonic validation split and block bootstrap are reported", {
  full <- harmonic_fixture(24 * 90)
  mod <- nm_harmonic_counterfactual(n_harmonics = 1, alpha_ridge = 0.5)
  idx <- full$date <= as.POSIXct("2019-02-10 23:00:00", tz = "UTC")
  fitted <- nm_harmonic_fit(mod, full[idx, ], validation_split_date = "2019-01-20")
  expect_true(is.finite(fitted$validation_bias_pct))
  expect_true(is.finite(fitted$validation_rmse))
  ev <- nm_harmonic_evaluate(mod, full,
    train_end_date = "2019-02-10 23:00:00",
    intervention_start_date = "2019-02-20 00:00:00",
    uncertainty = "block_bootstrap", n_boot = 12, block_hours = 24)
  expect_equal(ev$summary_metrics$uncertainty_method, "block_bootstrap")
  expect_true(is.finite(ev$summary_metrics$net_impact_se))
  expect_lte(ev$summary_metrics$net_impact_p10, ev$summary_metrics$net_impact_p90)
  expect_true(all(ev$counterfactual_p10 <= ev$counterfactual_p90))
  expect_error(nm_harmonic_counterfactual(alpha_ridge = "bad"), "alpha_ridge must be")
  expect_error(nm_harmonic_counterfactual(cv_folds = 1), "cv_folds must be")
  expect_error(nm_harmonic_evaluate(mod, full,
    train_end_date = "2019-02-10 23:00:00",
    intervention_start_date = "2019-02-20 00:00:00",
    uncertainty = "nope"), "uncertainty must be")
  expect_error(nm_harmonic_predict(mod, full$date), "not fitted")
})

test_that("harmonic model standardises and uses covariates", {
  full <- harmonic_fixture(24 * 80)
  set.seed(2)
  cov <- data.frame(date = full$date,
    temp = 5 + 10 * sin(seq_len(nrow(full)) / 50) + rnorm(nrow(full), 0, 0.3))
  cov$temp[c(20, 40)] <- NA
  mod <- nm_harmonic_counterfactual(n_harmonics = 1, alpha_ridge = 0.5,
    quadratic_covariates = TRUE)
  fitted <- nm_harmonic_fit(mod, full, covariates = cov)
  expect_equal(fitted$covariate_names, "temp")
  expect_true(any(grepl("^cov_temp$", fitted$feature_names)))
  expect_true(any(grepl("^cov_sq_temp$", fitted$feature_names)))
  expect_equal(length(fitted$cov_mean), 1L)
  pred <- nm_harmonic_predict(fitted, full$date, covariates = cov)
  expect_equal(length(pred), nrow(full))
  expect_error(nm_harmonic_predict(fitted, full$date), "pass `covariates`")
  expect_error(nm_harmonic_predict(fitted, full$date,
    covariates = data.frame(date = full$date, other = 1)), "missing required column")
})

test_that("the Phase 5 plotting helpers return ggplot objects", {
  set.seed(1)
  dates <- as.POSIXct("2023-01-01", tz = "UTC") + seq(0, by = 86400, length.out = 80)
  i <- seq_len(80) - 1
  syn <- data.frame(date = dates,
    observed = 10 + 0.7 * sin(i / 3) + ifelse(i >= 50, 3, 0),
    synthetic = 10 + 0.7 * sin(i / 3))
  p1 <- nm_plot_honest_did(nm_honest_did_bounds(syn, "2023-02-20"))
  expect_s3_class(p1, "ggplot")
  expect_equal(p1$labels$y, "ATT bound")
  expect_match(p1$labels$title, "HonestDiD sensitivity")
  expect_s3_class(nm_plot_honest_did(nm_honest_did_bounds(syn, "2023-02-20")$table),
    "ggplot")

  ep <- transport_screen_fixture()
  grid <- nm_wcwt(ep, data.frame(date = unique(ep$receptor_date), value = 20),
    value_col = "value", grid_res = 1)
  p2 <- nm_plot_receptor_grid(grid)
  expect_s3_class(p2, "ggplot")
  expect_match(p2$labels$title, "WCWT transport source map")

  # Four straight trajectories: two northbound, two eastbound.
  ep2 <- do.call(rbind, lapply(seq_len(8), function(k) {
    north <- k <= 4
    data.frame(
      site = sprintf("S%d", k),
      receptor_date = as.POSIXct("2023-01-01", tz = "UTC") + k * 3600,
      age_h = c(0, -3, -6, -9),
      lat = 51.5 + if (north) 0.1 * c(0, 1, 2, 3) else 0,
      lon = if (north) 0 else 0.1 * c(0, 1, 2, 3),
      height = 300, blh = 800, start_height = 200, traj_id = 1,
      stringsAsFactors = FALSE
    )
  }))
  cl <- nm_cluster_trajectories(ep2, n_clusters = 2)
  p3 <- nm_plot_trajectory_clusters(cl, show_tsv = TRUE)
  expect_s3_class(p3, "patchwork")
  p4 <- nm_plot_trajectory_clusters(cl, show_tsv = FALSE)
  expect_s3_class(p4, "patchwork")

  fp <- data.frame(date = dates,
    north = abs(cos(seq_len(80) / 9)), east = abs(sin(seq_len(80) / 7)))
  inv <- nm_invert_source_footprints(fp,
    data.frame(date = dates, value = 10 + 3 * fp$north + 1.5 * fp$east),
    alpha = 0.01)
  p5 <- nm_plot_footprint_inversion(inv)
  expect_s3_class(p5, "patchwork")

  players <- c("ws", "temp", "rh")
  smat <- diag(1:3)
  dimnames(smat) <- list(players, players)
  smat[1, 2] <- smat[2, 1] <- 0.2
  mm <- smat / 3
  fake <- structure(list(std_matrix = smat, mean_matrix = mm),
    class = "nm_shapley_interactions")
  p6 <- nm_plot_shapley_interactions(fake, stat = "std")
  expect_s3_class(p6, "ggplot")
  expect_match(p6$labels$title, "Shapley interactions")
  expect_s3_class(nm_plot_shapley_interactions(fake, stat = "mean"), "ggplot")
  expect_error(nm_plot_shapley_interactions(fake, stat = "nope"), "`stat` must be")
})

test_that("transport_adjusted_scm handles missing exposure rows in long format cleanly", {
  set.seed(42L)
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 30L)
  is_post <- dates >= as.Date("2023-01-16")
  f_d1 <- ifelse(is_post, stats::runif(30L, 0.2, 1.8), 0.0)
  panel <- do.call(rbind, lapply(c("T", "D1", "D2"), function(u) {
    expo <- if (u == "D1") f_d1 else rep(0.0, 30L)
    y <- 30.0 + stats::rnorm(30L, 0.0, 0.1)
    if (u == "T") y <- y + ifelse(is_post, -6.0, 0.0)
    if (u == "D1") y <- y - 4.0 * expo
    data.frame(date = dates, unit = u, y = y, expo = expo, stringsAsFactors = FALSE)
  }))
  # Drop exposure observations on the last 5 post-period days for D1
  panel$expo[panel$unit == "D1" & panel$date >= as.Date("2023-01-26")] <- NA_real_

  res <- suppressMessages(nm_transport_adjusted_scm(
    panel, date_col = "date", unit_col = "unit", outcome_col = "y",
    treated_unit = "T", cutoff_date = "2023-01-16",
    donors = c("D1", "D2"), spillover_exposure = "expo", scm_backend = "ascm"
  ))
  expect_true(is.finite(res$gamma))
  expect_equal(res$gamma, -4.0, tolerance = 0.5)
  expect_true(is.finite(res$gamma_se) && res$gamma_se > 0)
  expect_true(all(is.finite(res$synthetic$synthetic)))
})
