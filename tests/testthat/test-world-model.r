# Tests for the pure-R separable latent atmospheric world model
# (R/nm_world_model_utils.r and R/nm_world_model.r).

.make_wm_panel <- function(n = 120L, seed = 7L) {
  set.seed(seed)
  dates <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"), by = "hour", length.out = n)
  t_idx <- seq_len(n) - 1.0
  ws <- stats::rgamma(n, shape = 2.5, scale = 1.5)
  temp <- 10.0 + 8.0 * sin(2.0 * pi * t_idx / 24.0) + stats::rnorm(n, 0.0, 2.0)
  blh <- pmin(pmax(
    600.0 + 300.0 * sin(2.0 * pi * (t_idx - 6.0) / 24.0) + stats::rnorm(n, 0.0, 80.0),
    100.0
  ), 2000.0)
  pm25 <- exp(2.8 - 0.18 * ws - 0.0004 * blh + 0.02 * temp + stats::rnorm(n, 0.0, 0.15))
  no2 <- exp(3.1 - 0.22 * ws - 0.0003 * blh + 0.01 * temp + stats::rnorm(n, 0.0, 0.12))
  data.frame(
    date = dates,
    pm25 = pm25,
    no2 = no2,
    ws = ws,
    temp = temp,
    blh = blh,
    stringsAsFactors = FALSE
  )
}

.brute_force_full_pool_quantiles <- function(wm, df, qs, paired = TRUE) {
  df_s <- .nm_wm_ensure_datetime_frame(df)
  Y_arr <- .nm_wm_numeric_matrix(df_s, wm$species)
  X_cal <- .nm_wm_model_calendar_basis(wm, df_s$date)
  met_f <- .nm_wm_build_met_features(df_s, wm$met_cols, wm$config,
                                     fit_state = FALSE, state = wm$met_design_state)
  comp <- .nm_wm_predict_latent_components(wm, X_cal, met_f$X_des, met_f$X_raw)
  base_lat <- comp$base
  met_fact <- comp$met
  S_fact <- base_lat + met_fact
  S_obs <- .nm_wm_encode_matrix(wm, Y_arr)
  anchor <- if (isTRUE(paired)) base_lat + (S_obs - S_fact) else base_lat

  n <- nrow(anchor)
  m_dim <- ncol(anchor)
  n_pool <- nrow(met_fact)
  Y_all <- array(NA_real_, dim = c(n_pool, n, m_dim))
  for (i in seq_len(n_pool)) {
    S_i <- sweep(anchor, MARGIN = 2L, STATS = met_fact[i, ], FUN = "+")
    Y_all[i, , ] <- .nm_wm_decode_matrix(wm, S_i)$Y
  }
  out <- array(NA_real_, dim = c(length(qs), n, m_dim))
  for (j in seq_len(m_dim)) {
    mat_j <- matrix(Y_all[, , j], nrow = n_pool, ncol = n)
    for (qi in seq_along(qs)) {
      out[qi, , j] <- apply(mat_j, MARGIN = 2L, FUN = function(v) {
        as.numeric(stats::quantile(v, probs = qs[qi], names = FALSE, type = 7L))
      })
    }
  }
  out
}


test_that("nm_world_model_config validates defaults and rejects backend = 'torch'", {
  cfg <- nm_world_model_config()
  expect_s3_class(cfg, "nm_world_model_config")
  expect_identical(cfg$backend, "separable")
  expect_identical(cfg$met_head, "gam")
  expect_identical(cfg$n_knots, 6L)
  expect_identical(cfg$n_harmonics, 2L)
  expect_identical(cfg$coordinate_order, "auto")
  expect_true(is.null(cfg$background))
  expect_true(isTRUE(cfg$ar_persistence))
  expect_equal(cfg$carryover_min_phi, 0.15)
  expect_equal(cfg$alphas, c(0.5, 2.0, 10.0, 50.0, 200.0))

  expect_error(
    nm_world_model_config(backend = "torch"),
    "separable"
  )
  df <- .make_wm_panel(n = 48L, seed = 1L)
  expect_error(
    nm_fit_world_model(df, "pm25", c("ws", "temp"), backend = "torch"),
    "separable"
  )
  expect_error(nm_world_model_config(backend = "other"), "separable")
  expect_error(nm_world_model_config(met_head = "mlp"), "met_head")
  expect_error(nm_world_model_config(coordinate_order = "bad"), "coordinate_order")
  expect_error(nm_world_model_config(bg_quantile = 0.6), "bg_quantile")

  expect_output(print.nm_world_model_config(cfg), "nm_world_model_config")
})


test_that("single-species bijectivity and coordinate discovery on F1 and F2 benchmarks", {
  bm_add <- nm_make_synthetic_benchmark("F1_additive", n_days = 55L, noise_sd = 0.8, seed = 7L)
  wm_add <- nm_fit_world_model(
    bm_add$df, bm_add$target, bm_add$met_covariates,
    config = nm_world_model_config(backend = "separable", seed = 7L)
  )
  expect_s3_class(wm_add, "nm_world_model")
  z_add <- nm_wm_encode(wm_add, bm_add$df)
  y_rec_add <- nm_wm_decode(wm_add, z_add, bm_add$df)
  expect_equal(as.numeric(y_rec_add[, 1L]), as.numeric(bm_add$df[[bm_add$target]]), tolerance = 1e-8)
  expect_gte(wm_add$fit_metadata$gammas[1L], 0.6)

  bm_mult <- nm_make_synthetic_benchmark("F2_multiplicative", n_days = 45L, noise_sd = 0.8, seed = 7L)
  wm_mult <- nm_fit_world_model(
    bm_mult$df, bm_mult$target, bm_mult$met_covariates,
    config = nm_world_model_config(backend = "separable", seed = 7L)
  )
  z_mult <- nm_wm_encode(wm_mult, bm_mult$df)
  y_rec_mult <- nm_wm_decode(wm_mult, z_mult)
  expect_equal(as.numeric(y_rec_mult[, 1L]), as.numeric(bm_mult$df[[bm_mult$target]]), tolerance = 1e-8)
  expect_lte(wm_mult$fit_metadata$gammas[1L], 0.35)

  res_mult <- nm_wm_normalise(wm_mult, bm_mult$df, paired = TRUE, method = "exact")
  expect_s3_class(res_mult, "nm_world_model_normalise")
  expect_lt(
    res_mult$separability_gain$mean_rho_lb_latent,
    res_mult$separability_gain$mean_rho_lb_raw
  )

  # GAM head sharply beats linear head on F1 and recovers F2 cleanly via exact quadrature
  wm_lin <- nm_fit_world_model(
    bm_add$df, bm_add$target, bm_add$met_covariates,
    met_head = "linear", seed = 7L
  )
  s_lin <- nm_evaluate_benchmark(bm_add, nm_to_normet_frame(nm_wm_normalise(wm_lin, bm_add$df)))
  s_gam <- nm_evaluate_benchmark(bm_add, nm_to_normet_frame(nm_wm_normalise(wm_add, bm_add$df)))
  expect_gt(s_gam$wrf_linear, 0.78)
  expect_gt(s_gam$cf_r2, 0.75)
  expect_gt(s_gam$cf_r2, s_lin$cf_r2 + 0.20)
  expect_gt(s_gam$wrf_linear, s_lin$wrf_linear + 0.35)

  s_f2 <- nm_evaluate_benchmark(bm_mult, nm_to_normet_frame(res_mult))
  expect_gt(s_f2$wrf_linear, 0.90)
  expect_gt(s_f2$cf_r2, 0.62)
  expect_lt(s_f2$nrmse_pct, 11.0)

  # S3 print / summary / as.data.frame methods
  expect_output(print.nm_world_model(wm_add), "nm_world_model")
  sm <- summary.nm_world_model(wm_add)
  expect_s3_class(sm, "summary.nm_world_model")
  expect_output(print.summary.nm_world_model(sm), "Separable Latent Atmospheric World Model Summary")
  expect_output(print.nm_world_model_normalise(res_mult), "nm_world_model_normalise")
  df_norm <- as.data.frame.nm_world_model_normalise(res_mult)
  expect_true(is.data.frame(df_norm))
  expect_true(all(c("date", "observed", "normalised", "factual") %in% names(df_norm)))
})


test_that("exact quantile quadrature matches full-pool brute force to machine precision", {
  df <- .make_wm_panel(n = 84L, seed = 11L)
  qs <- c(0.01, 0.05, 0.10, 0.50, 0.90, 0.95, 0.99)
  wm <- nm_fit_world_model(df, "pm25", c("ws", "temp", "blh"), seed = 11L)

  res_exact <- nm_wm_normalise(wm, df, paired = TRUE, quantiles = qs, method = "exact", n_quad = 64L)
  bf_qs <- .brute_force_full_pool_quantiles(wm, df, qs, paired = TRUE)
  expect_identical(res_exact$metadata$method, "exact")
  for (qi in seq_along(qs)) {
    col <- sprintf("q%03d", as.integer(round(1000.0 * qs[qi])))
    expect_equal(res_exact$df[[col]], bf_qs[qi, , 1L], tolerance = 1e-10)
  }

  # Exact mode is strictly deterministic regardless of seed
  res_exact2 <- nm_wm_normalise(wm, df, paired = TRUE, quantiles = qs, method = "exact", seed = 999L)
  expect_identical(res_exact$df$normalised, res_exact2$df$normalised)
  expect_identical(res_exact$df$q990, res_exact2$df$q990)

  # Multi-species warp_then_mix exact quantiles also match brute force
  qs_m <- c(0.05, 0.50, 0.95)
  wm_multi <- nm_fit_world_model(
    df, c("pm25", "no2"), c("ws", "temp", "blh"),
    coordinate_order = "warp_then_mix", seed = 22L
  )
  res_m <- nm_wm_normalise(wm_multi, df, paired = FALSE, quantiles = qs_m, method = "exact")
  bf_m <- .brute_force_full_pool_quantiles(wm_multi, df, qs_m, paired = FALSE)
  for (j in seq_along(wm_multi$species)) {
    sp <- wm_multi$species[j]
    for (qi in seq_along(qs_m)) {
      col <- sprintf("%s_q%03d", sp, as.integer(round(1000.0 * qs_m[qi])))
      expect_equal(res_m$df[[col]], bf_m[qi, , j], tolerance = 1e-10)
    }
  }

  # Method validation errors
  expect_error(nm_wm_normalise(wm, df, method = "unknown"), "method")
  wm_mtw <- nm_fit_world_model(
    df, c("pm25", "no2"), c("ws", "temp"),
    coordinate_order = "mix_then_warp", seed = 33L
  )
  expect_error(nm_wm_normalise(wm_mtw, df, method = "exact"), "warp_then_mix")

  # MC paired & unpaired preserve caller RNG state
  set.seed(123L)
  expected_u <- stats::runif(3L)
  set.seed(123L)
  res_mc_p <- nm_wm_normalise(wm, df, n_samples = 20L, paired = TRUE, quantiles = c(0.1, 0.9), method = "mc", seed = 5L)
  res_mc_u <- nm_wm_normalise(wm, df, n_samples = 20L, paired = FALSE, method = "mc", seed = 5L)
  expect_equal(stats::runif(3L), expected_u)
  expect_true(all(is.finite(res_mc_p$df$normalised)))
  expect_true(all(is.finite(res_mc_u$df$normalised)))
  expect_true(all(res_mc_p$df$q900 >= res_mc_p$df$q100 - 1e-12))
})


test_that("multi-species joint fit on F3_titration, mix_then_warp, and nm_to_normet_frame", {
  bm3 <- nm_make_synthetic_benchmark(
    "F3_titration", n_days = 45L, event_reduction_pct = -40.0, noise_sd = 0.8, seed = 19L
  )
  wm_auto <- nm_fit_world_model(bm3$df, c("O3", "NO2"), bm3$met_covariates, seed = 19L)
  Y_pair <- as.matrix(bm3$df[, c("O3", "NO2")])
  expect_equal(unname(nm_wm_decode(wm_auto, nm_wm_encode(wm_auto, Y_pair))), unname(Y_pair), tolerance = 1e-7)

  res_auto <- nm_wm_normalise(wm_auto, bm3$df, n_samples = 40L, paired = TRUE, seed = 19L)
  wide <- nm_to_normet_frame(res_auto)
  expect_identical(
    names(wide),
    c("date", "O3_observed", "O3_normalised", "O3_factual",
      "NO2_observed", "NO2_normalised", "NO2_factual")
  )
  o3_frame <- nm_to_normet_frame(res_auto, "O3")
  expect_identical(names(o3_frame), c("date", "observed", "normalised", "factual"))
  expect_error(nm_to_normet_frame(res_auto, c("O3", "SO2")), "SO2")

  scores <- nm_evaluate_benchmark(bm3, o3_frame, shuffle_control = TRUE, seed = 19L)
  expect_gt(scores$wrf_linear, 0.70)
  expect_gt(scores$cf_r2, scores$shuffle_control_r2)

  # Explicit mix_then_warp keeps strict invertibility and high O3 WRF
  wm_mtw <- nm_fit_world_model(
    bm3$df, c("O3", "NO2"), bm3$met_covariates,
    coordinate_order = "mix_then_warp", seed = 19L
  )
  expect_identical(wm_mtw$fit_metadata$coordinate_order, "mix_then_warp")
  expect_equal(unname(nm_wm_decode(wm_mtw, nm_wm_encode(wm_mtw, Y_pair))), unname(Y_pair), tolerance = 1e-7)
  res_mtw <- nm_wm_normalise(wm_mtw, bm3$df, n_samples = 40L, paired = TRUE, seed = 19L)
  expect_identical(res_mtw$metadata$method, "mc")
  sc_mtw <- nm_evaluate_benchmark(bm3, nm_to_normet_frame(res_mtw, "O3"))
  expect_gt(sc_mtw$wrf_linear, 0.85)
  expect_lt(sc_mtw$nrmse_pct, 10.0)
})


test_that("What-If rollout handles identity, ablation, shifts, AR(1) carryover, and p10/p90 bands", {
  bm <- nm_make_synthetic_benchmark(
    "F2_multiplicative",
    n_days = 45L,
    event_start_day = 28L,
    event_duration_days = 5L,
    event_reduction_pct = 45.0,
    noise_sd = 0.8,
    seed = 23L
  )
  df <- bm$df
  wm <- nm_fit_world_model(df, bm$target, bm$met_covariates, seed = 23L)

  # 1. Exact identity check
  roll_id <- nm_wm_rollout(wm, df, start = bm$event_start, end = bm$event_end, disturbance_scale = 1.0)
  expect_s3_class(roll_id, "nm_world_model_rollout")
  expect_equal(roll_id$actual[[bm$target]], roll_id$counterfactual[[bm$target]], tolerance = 1e-6)
  expect_true("latent_rho_lb" %in% names(roll_id$separability_certificate))
  expect_output(print.nm_world_model_rollout(roll_id), "nm_world_model_rollout")

  # 2. Disturbance ablation drops counterfactual below positive burst actuals
  roll_ablate <- nm_wm_rollout(wm, df, start = bm$event_start, end = bm$event_end, disturbance_scale = 0.0)
  expect_lt(roll_ablate$summary_metrics$mean_counterfactual, roll_ablate$summary_metrics$mean_actual)

  # 3. Stronger wind dilution reduces counterfactual mean
  roll_windy <- nm_wm_rollout(
    wm, df, start = bm$event_start, end = bm$event_end,
    met_shifts = list(ws = list("*", 1.8))
  )
  expect_lt(roll_windy$summary_metrics$mean_counterfactual, roll_windy$summary_metrics$mean_actual)

  # 4. AR(1) residual carryover decays pre-episode latent anomaly
  set.seed(41L)
  n_ar <- 24L * 25L
  dates_ar <- seq(as.POSIXct("2024-01-01 00:00:00", tz = "UTC"), by = "hour", length.out = n_ar)
  t_ar <- seq_len(n_ar) - 1.0
  ws_ar <- pmin(pmax(4.0 + 1.5 * sin(2.0 * pi * t_ar / 24.0) + stats::rnorm(n_ar, 0.0, 0.3), 0.5), 12.0)
  eps_ar <- numeric(n_ar)
  for (i in 2:n_ar) {
    eps_ar[i] <- 0.85 * eps_ar[i - 1L] + stats::rnorm(1L, 0.0, 1.0)
  }
  # Inject positive pre-episode anomaly right before day 20
  ep_idx <- 24L * 20L + 1L
  eps_ar[(ep_idx - 10L):(ep_idx - 1L)] <- 14.0
  y_ar <- pmax(2.0, 30.0 + 12.0 * exp(-ws_ar / 2.5) + eps_ar)
  df_ar <- data.frame(date = dates_ar, value = y_ar, ws = ws_ar)
  wm_ar <- nm_fit_world_model(df_ar, "value", "ws", seed = 41L)
  expect_gt(wm_ar$phi[1L], 0.5)

  roll_ar_on <- nm_wm_rollout(
    wm_ar, df_ar, start = dates_ar[ep_idx], end = dates_ar[ep_idx + 47L],
    disturbance_scale = 0.0, ar_carryover = TRUE
  )
  roll_ar_off <- nm_wm_rollout(
    wm_ar, df_ar, start = dates_ar[ep_idx], end = dates_ar[ep_idx + 47L],
    disturbance_scale = 0.0, ar_carryover = FALSE
  )
  delta_ar <- roll_ar_on$counterfactual$value - roll_ar_off$counterfactual$value
  expect_gt(delta_ar[1L], 1.0)
  expect_gt(delta_ar[1L], delta_ar[length(delta_ar)])

  # 5. Block bootstrap p10 / p90 bands (leaving global RNG state untouched)
  set.seed(99L)
  exp_r <- stats::runif(3L)
  set.seed(99L)
  roll_boot <- nm_wm_rollout(
    wm, df, start = bm$event_start, end = bm$event_end,
    met_shifts = list(ws = list("*", 1.4)),
    n_boot = 30L, block_hours = 12L, seed = 11L
  )
  expect_equal(stats::runif(3L), exp_r)
  expect_false(is.null(roll_boot$counterfactual_p10))
  expect_false(is.null(roll_boot$counterfactual_p90))
  expect_true(all(
    roll_boot$counterfactual_p10[[bm$target]] <= roll_boot$counterfactual_p90[[bm$target]] + 1e-9
  ))

  # 6. Multi-species weather_scenario and species_scale
  bm3 <- nm_make_synthetic_benchmark("F3_titration", n_days = 35L, seed = 29L)
  df3 <- bm3$df
  wm3 <- nm_fit_world_model(df3, c("O3", "NO2"), bm3$met_covariates, seed = 29L)
  ep_rows <- df3$date >= bm3$event_start & df3$date <= bm3$event_end
  scen <- df3[ep_rows, c("date", bm3$met_covariates), drop = FALSE]
  scen$ws <- scen$ws * 1.3
  roll_sp <- nm_wm_rollout(
    wm3, df3, start = bm3$event_start, end = bm3$event_end,
    weather_scenario = scen, species_scale = c(NO2 = 0.65)
  )
  expect_lt(mean(roll_sp$counterfactual$NO2), mean(roll_sp$actual$NO2))
})


test_that("audit, operating_window, pinned calendar basis, and gzip-JSON persistence round-trip", {
  set.seed(3L)
  n <- 24L * 100L  # 100 days (>= 90d threshold -> 8 calendar columns)
  dates <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"), by = "hour", length.out = n)
  t_h <- seq_len(n) - 1.0
  ws <- pmin(pmax(4.0 + 2.0 * sin(2.0 * pi * t_h / 24.0) + stats::rnorm(n, 0.0, 0.4), 0.3), 12.0)
  blh <- pmin(pmax(500.0 + 200.0 * sin(2.0 * pi * (t_h - 6.0) / 24.0) + stats::rnorm(n, 0.0, 30.0), 80.0), 2000.0)
  a <- pmax(
    0.5,
    20.0 + 8.0 * sin(2.0 * pi * t_h / 24.0) + 15.0 * exp(-ws / 2.5) +
      3.0 * sin(2.0 * pi * t_h / (24.0 * 60.0)) + 0.002 * t_h + stats::rnorm(n, 0.0, 0.5)
  )
  df <- data.frame(date = dates, a = a, ws = ws, blh = blh)

  wm <- nm_fit_world_model(df, "a", c("ws", "blh"), seed = 1L)
  expect_identical(wm$n_cal, 8L)

  # 5-day subset (< 90d threshold -> would have 7 columns if unpinned)
  ep <- df[(24L * 40L + 1L):(24L * 45L), , drop = FALSE]
  norm_full <- nm_wm_normalise(wm, df, method = "exact")
  norm_ep <- nm_wm_normalise(wm, ep, method = "exact")
  expect_equal(
    norm_full$df$factual[(24L * 40L + 1L):(24L * 45L)],
    norm_ep$df$factual,
    tolerance = 1e-10
  )

  roll_full <- nm_wm_rollout(
    wm, df, start = ep$date[1L], end = ep$date[nrow(ep)],
    disturbance_scale = 0.0, ar_carryover = FALSE
  )
  roll_ep <- nm_wm_rollout(
    wm, ep, start = ep$date[1L], end = ep$date[nrow(ep)],
    disturbance_scale = 0.0, ar_carryover = FALSE
  )
  expect_equal(roll_full$counterfactual$a, roll_ep$counterfactual$a, tolerance = 1e-10)

  # Audit and operating window
  aud <- nm_wm_audit(wm, ep)
  expect_true(is.finite(aud$separability_gain$mean_rc_latent))
  ow <- nm_wm_operating_window(wm, ep, horizons = c(1L, 6L, 12L))
  expect_identical(ow$horizon, c(1L, 6L, 12L))
  expect_true(all(ow$rmse >= 0.0))
  expect_true(all(is.finite(ow$rc_score_linear)))

  # Gzip-JSON save/load round-trip preserves pinned calendar basis and exact predictions
  tmp_path <- tempfile(fileext = ".json.gz")
  on.exit(unlink(tmp_path), add = TRUE)
  nm_wm_save(wm, tmp_path)
  expect_true(file.exists(tmp_path))

  loaded <- nm_wm_load(tmp_path)
  expect_s3_class(loaded, "nm_world_model")
  expect_identical(loaded$n_cal, 8L)
  expect_identical(loaded$cal_basis$n_cols, 8L)
  expect_equal(nm_wm_encode(wm, ep), nm_wm_encode(loaded, ep), tolerance = 1e-12)
  expect_equal(
    nm_wm_normalise(wm, ep, method = "exact")$df$normalised,
    nm_wm_normalise(loaded, ep, method = "exact")$df$normalised,
    tolerance = 1e-12
  )

  # Legacy archive without "calendar_basis" falls back cleanly via n_cal
  con_r <- gzfile(tmp_path, open = "rt", encoding = "UTF-8")
  payload <- jsonlite::fromJSON(paste(readLines(con_r, warn = FALSE), collapse = "\n"), simplifyVector = FALSE)
  close(con_r)
  expect_true("calendar_basis" %in% names(payload))
  payload$calendar_basis <- NULL
  legacy_path <- tempfile(fileext = ".json.gz")
  on.exit(unlink(legacy_path), add = TRUE)
  con_w <- gzfile(legacy_path, open = "wt", encoding = "UTF-8")
  writeLines(jsonlite::toJSON(payload, auto_unbox = TRUE, digits = NA, null = "null"), con = con_w)
  close(con_w)

  legacy <- nm_wm_load(legacy_path)
  expect_true(is.null(legacy$cal_basis))
  expect_identical(nrow(nm_wm_normalise(legacy, ep, method = "exact")$df), nrow(ep))
  expect_identical(
    nrow(nm_wm_rollout(legacy, ep, start = ep$date[1L], end = ep$date[nrow(ep)])$counterfactual),
    nrow(ep)
  )
})


test_that("met_interactions, background offsets, poly head, and optional lightgbm tree head work", {
  df <- .make_wm_panel(n = 96L, seed = 77L)
  df$wd <- ((seq_len(nrow(df)) - 1.0) * 15.0) %% 360.0
  df$ssrd <- pmax(0.0, sin(2.0 * pi * (seq_len(nrow(df)) - 1.0) / 24.0)) * 500.0

  wm_int <- nm_fit_world_model(
    df, "pm25", c("ws", "wd", "temp", "blh", "ssrd"),
    met_head = "gam", met_interactions = TRUE, background = "quantile", seed = 77L
  )
  res_int <- nm_wm_normalise(wm_int, df, paired = TRUE, quantiles = c(0.05, 0.95), method = "exact")
  expect_true(all(is.finite(res_int$df$normalised)))
  expect_true(all(res_int$df$q950 >= res_int$df$q050 - 1e-12))
  expect_gt(wm_int$bg_offset[1L], 0.0)

  wm_poly <- nm_fit_world_model(
    df, "pm25", c("ws", "temp"),
    met_head = "poly", met_degree = 2L, background = "auto", seed = 77L
  )
  tmp_poly <- tempfile(fileext = ".json.gz")
  on.exit(unlink(tmp_poly), add = TRUE)
  nm_wm_save(wm_poly, tmp_poly)
  wm_poly_re <- nm_wm_load(tmp_poly)
  expect_equal(
    nm_wm_normalise(wm_poly, df, method = "exact")$df$normalised,
    nm_wm_normalise(wm_poly_re, df, method = "exact")$df$normalised,
    tolerance = 1e-12
  )

  testthat::skip_if_not_installed("lightgbm")
  wm_tree <- nm_fit_world_model(df, "pm25", c("ws", "temp", "blh"), met_head = "tree", seed = 77L)
  res_tree <- nm_wm_normalise(wm_tree, df, method = "exact")
  expect_gt(stats::sd(res_tree$df$normalised), 0.0)
  expect_error(nm_wm_save(wm_tree, tempfile(fileext = ".json.gz")), "tree")
})


test_that("day-interleaved embargoed folds and matrix conditioning helpers enforce invariants", {
  folds <- .nm_wm_day_interleaved_folds(24L * 12L, block_len = 24L, n_splits = 3L, embargo = 6L)
  expect_length(folds, 3L)
  for (fd in folds) {
    expect_length(intersect(fd$train, fd$test), 0L)
    # Every training index is at least 6 steps away from any test index
    min_gap <- min(vapply(fd$test, function(te_i) min(abs(fd$train - te_i)), numeric(1L)))
    expect_gt(min_gap, 6.0)
  }
  expect_equal(.nm_wm_matrix_cond(diag(2L)), 1.0, tolerance = 1e-12)
  expect_gt(.nm_wm_matrix_cond(matrix(c(1, 1, 1, 1), 2L, 2L)), 1e6)
})
