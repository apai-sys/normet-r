# Tests for multi-site world model, diagnostic plots, and benchmark harness
# (R/nm_world_model_multisite.r, R/nm_world_model_plotting.r,
#  R/nm_world_model_benchmarks.r).

.make_multisite_plume_panel <- function(n_days = 35L, seed = 88L) {
  set.seed(seed)
  n <- 24L * as.integer(n_days)
  dates <- seq(as.POSIXct("2024-06-01 00:00:00", tz = "UTC"), by = "hour", length.out = n)
  t_h <- as.numeric(seq_len(n) - 1L)

  # Shared regional smoke plume affecting all 4 stations on days 16..18
  reg_plume <- numeric(n)
  reg_idx <- seq.int(24L * 15L + 1L, 24L * 18L)
  reg_plume[reg_idx] <- 28.0

  # Purely local emission leak only at Site_A on days 26..27
  local_leak <- numeric(n)
  loc_idx <- seq.int(24L * 25L + 1L, 24L * 27L)
  local_leak[loc_idx] <- 30.0

  sites <- c("Site_A", "Site_B", "Site_C", "Site_D")
  frames <- vector("list", length(sites))
  for (i in seq_along(sites)) {
    site <- sites[i]
    ws <- pmin(pmax(
      4.0 + 1.5 * sin(2.0 * pi * t_h / 72.0 + (i - 1L)) + stats::rnorm(n, 0.0, 0.3),
      0.5
    ), 12.0)
    base <- 25.0 + 3.0 * sin(2.0 * pi * t_h / 24.0) + 18.0 * exp(-ws / 2.5)
    y <- base + reg_plume + (if (identical(site, "Site_A")) local_leak else 0.0) +
      stats::rnorm(n, 0.0, 0.5)
    frames[[i]] <- data.frame(
      date = dates,
      ID = site,
      value = y,
      ws = ws,
      stringsAsFactors = FALSE
    )
  }
  list(
    panel = do.call(rbind, frames),
    dates = dates,
    reg_idx = reg_idx,
    loc_idx = loc_idx
  )
}


test_that("multisite world model separates regional plume from local spike and runs regional what-if", {
  sim <- .make_multisite_plume_panel(n_days = 35L, seed = 88L)
  ms <- nm_fit_multisite_world_model(
    sim$panel,
    met_cols = "ws",
    n_regional_factors = 1L,
    seed = 88L
  )
  expect_s3_class(ms, "nm_multisite_world_model")
  expect_identical(ms$sites, c("Site_A", "Site_B", "Site_C", "Site_D"))
  expect_length(ms$site_models, 4L)

  dec <- nm_wm_multisite_decompose(ms)
  expect_s3_class(dec, "nm_multisite_decomposition")
  expect_gt(dec$variance_explained$variance_ratio[1L], 0.50)
  expect_identical(dec$diagnostics$n_sites, 4L)
  expect_identical(dec$diagnostics$n_regional_factors, 1L)
  expect_identical(dec$diagnostics$n_timestamps, length(sim$dates))

  # Regional + local components reconstruct site-centred deweathered anomalies
  dew_mat <- as.matrix(dec$deweathered[, ms$sites, drop = FALSE])
  dew_centered <- sweep(dew_mat, MARGIN = 2L, STATS = colMeans(dew_mat), FUN = "-")
  recon <- as.matrix(dec$regional_component[, ms$sites, drop = FALSE]) +
    as.matrix(dec$local_component[, ms$sites, drop = FALSE])
  expect_equal(unname(recon), unname(dew_centered), tolerance = 1e-10)

  loc_z <- nm_wm_local_anomaly_scores(ms)
  expect_s3_class(loc_z, "data.frame")
  expect_true(all(c("date", ms$sites) %in% names(loc_z)))

  # Shared regional plume should NOT trigger high local z-scores on background sites
  bg_plume_z <- mean(as.matrix(loc_z[sim$reg_idx, c("Site_B", "Site_C", "Site_D"), drop = FALSE]))
  expect_lt(bg_plume_z, 2.5)

  # Site_A local leak stands out strongly above background stations
  expect_gt(mean(loc_z$Site_A[sim$loc_idx]), 4.0)
  expect_lt(mean(loc_z$Site_B[sim$loc_idx]), 2.5)

  # Ablating regional plume during regional event lowers Site_B counterfactual strongly
  wi <- nm_wm_regional_what_if(
    ms,
    site = "Site_B",
    start = sim$dates[sim$reg_idx[1L]],
    end = sim$dates[sim$reg_idx[length(sim$reg_idx)]],
    regional_scale = 0.0
  )
  expect_true(all(c(
    "date", "actual", "counterfactual", "difference",
    "regional_component", "local_component"
  ) %in% names(wi)))
  expect_lt(mean(wi$counterfactual), mean(wi$actual) - 15.0)

  # Scaling by 1.0 preserves actual observations identically
  wi_id <- nm_wm_regional_what_if(
    ms,
    site = "Site_B",
    start = sim$dates[sim$reg_idx[1L]],
    end = sim$dates[sim$reg_idx[length(sim$reg_idx)]],
    regional_scale = 1.0
  )
  expect_equal(wi_id$counterfactual, pmax(0.0, wi_id$actual), tolerance = 1e-10)
  expect_equal(wi_id$difference, rep(0.0, nrow(wi_id)), tolerance = 1e-10)

  # S3 print methods
  expect_output(print(ms), "nm_multisite_world_model")
  expect_output(print(dec), "nm_multisite_decomposition")
})


test_that("multisite world model handles custom column names, exact default, and error checks", {
  set.seed(704L)
  n <- 60L
  dates <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"), by = "day", length.out = n)
  biases <- c(S1 = 0.0, S2 = 2.0, S3 = -1.5)
  frames <- lapply(names(biases), function(uid) {
    ws <- stats::runif(n, 1.0, 8.0)
    temp <- 12.0 + stats::rnorm(n, 0.0, 2.0)
    y <- exp(2.8 - 0.1 * ws + 0.02 * temp + stats::rnorm(n, 0.0, 0.05)) + biases[[uid]]
    data.frame(
      ts = dates,
      station = uid,
      conc = y,
      ws = ws,
      temp = temp,
      stringsAsFactors = FALSE
    )
  })
  panel <- do.call(rbind, frames)

  ms <- nm_fit_multisite_world_model(
    panel,
    date_col = "ts",
    unit_col = "station",
    outcome_col = "conc",
    met_cols = c("ws", "temp"),
    n_regional_factors = 2L,
    config = nm_world_model_config(seed = 42L)
  )
  expect_s3_class(ms, "nm_multisite_world_model")
  expect_length(ms$site_models, 3L)
  expect_identical(ms$decomposition$diagnostics$n_regional_factors, 2L)
  expect_true(all(is.finite(as.matrix(ms$decomposition$deweathered[, ms$sites, drop = FALSE]))))

  # Validation error checks
  expect_error(
    nm_fit_multisite_world_model(panel[panel$station == "S1", , drop = FALSE],
                                 date_col = "ts", unit_col = "station", outcome_col = "conc",
                                 met_cols = "ws"),
    "at least 2 stations"
  )
  expect_error(
    nm_fit_multisite_world_model(panel, date_col = "missing_col", unit_col = "station",
                                 outcome_col = "conc", met_cols = "ws"),
    "not found"
  )
  expect_error(nm_wm_regional_what_if(ms, site = "NO_SUCH_SITE"), "not in fitted network")
  expect_error(
    nm_wm_regional_what_if(ms, site = "S1", start = "2030-01-01", end = "2030-01-10"),
    "No timestamps"
  )
  expect_error(nm_wm_multisite_decompose(list()), "nm_multisite_world_model")
})


test_that("world-model plotting functions return valid ggplot and patchwork objects", {
  bm <- nm_make_synthetic_benchmark("F2_multiplicative", n_days = 20L, noise_sd = 0.8, seed = 11L)
  wm <- nm_fit_world_model(
    bm$df,
    target_cols = bm$target,
    met_cols = bm$met_covariates,
    config = nm_world_model_config(met_head = "gam", seed = 11L)
  )

  # 1. Separability landscape
  p_sep <- nm_plot_separability_landscape(wm, bm$df, gammas = c(0.0, 0.25, 0.5, 0.75, 1.0))
  expect_s3_class(p_sep, "ggplot")
  expect_true(is.data.frame(attr(p_sep, "landscape_data")))
  expect_equal(nrow(attr(p_sep, "landscape_data")), 5L)
  built_sep <- ggplot2::ggplot_build(p_sep)
  expect_true(length(built_sep$data) >= 3L)
  expect_error(nm_plot_separability_landscape(wm, bm$df, species = "UNKNOWN"), "not in fitted model")

  # 2. Trajectory rollout (with and without bootstrap uncertainty band)
  roll_uq <- nm_wm_rollout(
    wm, bm$df, start = bm$event_start, end = bm$event_end,
    met_shifts = list(ws = list("*", 1.3)),
    n_boot = 15L, block_hours = 12L, seed = 11L
  )
  p_roll_uq <- nm_plot_rollout(roll_uq)
  expect_s3_class(p_roll_uq, "ggplot")
  built_roll_uq <- ggplot2::ggplot_build(p_roll_uq)
  expect_true(length(built_roll_uq$data) >= 2L)

  roll_no_uq <- nm_wm_rollout(wm, bm$df, start = bm$event_start, end = bm$event_end, n_boot = 0L)
  p_roll_plain <- nm_plot_rollout(roll_no_uq)
  expect_s3_class(p_roll_plain, "ggplot")
  expect_error(nm_plot_rollout(roll_no_uq, species = "UNKNOWN"), "not in rollout species")
  expect_error(nm_plot_rollout(list()), "nm_world_model_rollout")

  # 3. AC-JEPA anomaly diagnostic plot (vector scores, data.frame scores, events, and fallback)
  n_rows <- nrow(bm$df)
  sc_vec <- abs(stats::rnorm(n_rows, mean = 1.0, sd = 0.6))
  sc_vec[seq.int(50L, 65L)] <- 4.5
  ev_df <- data.frame(
    start = bm$df$date[50L],
    end = bm$df$date[65L],
    stringsAsFactors = FALSE
  )

  p_jepa <- nm_plot_jepa_anomalies(
    bm$df,
    scores = sc_vec,
    value_col = bm$target,
    events = ev_df,
    threshold = 3.0
  )
  expect_s3_class(p_jepa, "ggplot")
  if (requireNamespace("patchwork", quietly = TRUE)) {
    expect_s3_class(p_jepa, "patchwork")
  }

  # Data-frame scores with date alignment & no events
  sc_df <- data.frame(
    date = rev(bm$df$date),
    jepa_anomaly_score = rev(sc_vec),
    stringsAsFactors = FALSE
  )
  p_jepa_df <- nm_plot_jepa_anomalies(bm$df, scores = sc_df, value_col = bm$target, events = NULL)
  expect_s3_class(p_jepa_df, "ggplot")

  # Explicitly test pure-ggplot2 fallback when patchwork is unavailable
  p_jepa_fallback <- .nm_wm_build_jepa_plot(
    df_s = .nm_wm_ensure_datetime_frame(bm$df),
    value_col = bm$target,
    sc_vec = sc_vec,
    ev_df = .nm_wm_align_event_intervals(ev_df, bm$df$date),
    threshold = 3.0,
    title = NULL,
    use_patchwork = FALSE
  )
  expect_s3_class(p_jepa_fallback, "ggplot")
  expect_false(inherits(p_jepa_fallback, "patchwork"))
  built_fb <- ggplot2::ggplot_build(p_jepa_fallback)
  expect_equal(length(unique(built_fb$data[[1L]]$PANEL)), 2L)

  expect_error(
    nm_plot_jepa_anomalies(bm$df, scores = sc_vec, value_col = "MISSING_COL"),
    "not found"
  )
})


test_that("world-model benchmark harness and interaction sweep evaluate F1-F6 cleanly", {
  tbl <- nm_benchmark_world_models(
    families = c("F1_additive", "F2_multiplicative", "F3_titration", "F6_interaction_dial"),
    methods = c("raw_linear", "log1p_linear", "separable_wm"),
    n_days = 25L,
    n_samples = 32L,
    seed = 42L
  )
  expect_s3_class(tbl, "data.frame")
  expect_equal(nrow(tbl), 12L)
  expect_true(all(c(
    "family", "method", "met_head", "coordinate_order", "gammas", "optimal_gamma",
    "nrmse_pct", "bias_pct", "wrf_linear", "cf_r2", "factual_copy_r2",
    "shuffle_control_r2", "sim_rho_raw", "sim_rho_log",
    "mean_rho_lb_raw", "mean_rho_lb_latent", "rho_lb_reduction",
    "mean_rc_raw", "mean_rc_latent"
  ) %in% names(tbl)))
  expect_true(all(is.finite(tbl$cf_r2)))
  expect_true(all(is.finite(tbl$nrmse_pct)))

  # Separable WM achieves low latent rho_lb and beats raw_linear cf_r2 on F2_multiplicative
  f2_sep <- tbl[tbl$family == "F2_multiplicative" & tbl$method == "separable_wm", , drop = FALSE]
  f2_raw <- tbl[tbl$family == "F2_multiplicative" & tbl$method == "raw_linear", , drop = FALSE]
  expect_lte(f2_sep$mean_rho_lb_latent[1L], f2_raw$mean_rho_lb_raw[1L])
  expect_gt(f2_sep$cf_r2[1L], f2_raw$cf_r2[1L])

  # Multi-species O3+NO2 fit for separable_wm on F3_titration records two gammas
  f3_sep <- tbl[tbl$family == "F3_titration" & tbl$method == "separable_wm", , drop = FALSE]
  expect_true(grepl(",", f3_sep$gammas[1L], fixed = TRUE))

  # Interaction sweep across interaction_lambda on F6_interaction_dial
  sweep_df <- nm_benchmark_interaction_sweep(
    lambdas = c(0.0, 0.5, 1.0),
    methods = c("raw_linear", "log1p_linear", "separable_wm"),
    n_days = 18L,
    n_samples = 32L,
    seed = 42L
  )
  expect_s3_class(sweep_df, "data.frame")
  expect_equal(nrow(sweep_df), 9L)
  expect_identical(
    names(sweep_df)[1:4],
    c("interaction_lambda", "floor_clip_quantile", "family", "method")
  )
  sw_sep <- sweep_df[sweep_df$method == "separable_wm", , drop = FALSE]
  sw_sep <- sw_sep[order(sw_sep$interaction_lambda), , drop = FALSE]
  expect_gt(sw_sep$sim_rho_raw[nrow(sw_sep)], sw_sep$sim_rho_raw[1L])

  # Error & edge-case checks
  expect_error(
    nm_benchmark_world_models(families = "F1_additive", methods = "unknown_method", n_days = 10L),
    "Unknown method"
  )
  expect_error(
    nm_benchmark_world_models(families = "F1_additive", methods = "torch_wm", n_days = 10L),
    "separable"
  )
  expect_equal(nrow(nm_benchmark_world_models(families = character(0))), 0L)
  expect_equal(nrow(nm_benchmark_interaction_sweep(lambdas = numeric(0))), 0L)
})
