# Tests for Action-Conditioned JEPA (R/nm_world_model_jepa.r) and
# causal SCM integration hooks (R/nm_causal_scm.r, R/nm_causal_deweathered.r).

.make_jepa_series <- function(n_train = 24L * 35L, n_test = 24L * 25L, seed = 101L) {
  set.seed(seed)
  n_tot <- n_train + n_test
  dates <- seq(as.POSIXct("2024-01-01 00:00:00", tz = "UTC"), by = "hour", length.out = n_tot)
  t_h <- seq_len(n_tot) - 1.0

  ws <- pmin(pmax(4.0 + 1.2 * sin(2.0 * pi * t_h / 24.0) + stats::rnorm(n_tot, 0.0, 0.5), 0.4), 14.0)
  blh <- pmin(pmax(
    500.0 + 250.0 * sin(2.0 * pi * (t_h - 6.0) / 24.0) + stats::rnorm(n_tot, 0.0, 35.0),
    90.0
  ), 1800.0)
  t2m <- 12.0 + 5.0 * sin(2.0 * pi * t_h / (24.0 * 30.0)) + stats::rnorm(n_tot, 0.0, 1.0)

  # Meteorological stagnation window in test split (predictable weather spike)
  met_idx <- (n_train + 73L):(n_train + 108L)
  ws[met_idx] <- 1.4
  blh[met_idx] <- 180.0

  met_effect <- 22.0 * exp(-ws / 2.8) + 10.0 * (300.0 / blh) - 0.15 * t2m
  emi <- 30.0 + 5.0 * sin(2.0 * pi * (t_h - 6.0) / 24.0)
  emi_obs <- emi
  burst_idx <- (n_train + 261L):(n_train + 310L)
  emi_obs[burst_idx] <- emi_obs[burst_idx] + 38.0

  y <- pmax(1.0, emi_obs + met_effect + stats::rnorm(n_tot, 0.0, 0.6))
  df <- data.frame(
    date = dates,
    value = y,
    ws = ws,
    blh = blh,
    t2m = t2m,
    stringsAsFactors = FALSE
  )
  list(df = df, n_train = n_train, n_test = n_test)
}


test_that("AC-JEPA fit, predict, anomaly scores, and event detection ignore weather spikes and catch emission bursts", {
  sim <- .make_jepa_series()
  df_train <- sim$df[seq_len(sim$n_train), , drop = FALSE]
  df_test <- sim$df[seq.int(sim$n_train + 1L, nrow(sim$df)), , drop = FALSE]

  jepa <- nm_fit_latent_jepa(
    df_train,
    target_cols = "value",
    met_cols = c("ws", "blh", "t2m"),
    patch_length = 6L,
    stride = 6L,
    latent_dim = 6L,
    met_degree = 2L,
    seed = 7L
  )
  expect_s3_class(jepa, "nm_latent_jepa")
  expect_output(print.nm_latent_jepa(jepa), "<nm_latent_jepa: value \\(encoder='spectral_lag'")
  expect_true(is.finite(jepa$diagnostics$latent_r2))

  pred <- nm_jepa_predict_latents(jepa, df_test)
  expect_s3_class(pred, "nm_jepa_result")
  expect_output(print.nm_jepa_result(pred), "<nm_jepa_result:")
  expect_equal(nrow(pred$embeddings), nrow(pred$predicted_embeddings))
  expect_equal(nrow(pred$embeddings), nrow(pred$latent_residuals))
  expect_equal(length(pred$patch_index), nrow(pred$embeddings))

  scores <- nm_jepa_anomaly_scores(df_test, jepa = jepa)
  expect_equal(length(scores), nrow(df_test))
  expect_true(all(is.finite(scores)))
  expect_true(all(scores >= 0.0))

  met_spike_score <- mean(scores[73L:108L])
  burst_score <- mean(scores[261L:310L])
  expect_gt(burst_score, 3.5)
  expect_gt(burst_score, 2.0 * max(met_spike_score, 0.5))

  # Unsorted rows preserve original row alignment
  perm <- rev(seq_len(nrow(df_test)))
  scores_rev <- nm_jepa_anomaly_scores(df_test[perm, , drop = FALSE], jepa = jepa)
  expect_equal(scores_rev, rev(scores), tolerance = 1e-12)

  events <- nm_detect_jepa_events(
    df_test,
    target_cols = "value",
    met_cols = c("ws", "blh", "t2m"),
    jepa = jepa,
    threshold = 3.0,
    min_length = 6L
  )
  expect_true(is.data.frame(events))
  expect_gt(nrow(events), 0L)
  expect_true(all(c("start", "end", "n", "max_score", "mean_score") %in% names(events)))
  target_ts <- df_test$date[290L]
  expect_true(any(events$start <= target_ts & target_ts <= events$end))

  # Very high threshold returns clean empty schema
  empty_ev <- nm_detect_jepa_events(df_test, jepa = jepa, threshold = 1e6, min_length = 1L)
  expect_equal(nrow(empty_ev), 0L)
  expect_equal(names(empty_ev), c("start", "end", "n", "max_score", "mean_score"))

  # Custom R encoder function
  custom_enc <- function(series, context_length = 2048L) {
    arr <- as.numeric(series)
    if (length(arr) > context_length) {
      arr <- arr[seq.int(length(arr) - context_length + 1L, length(arr))]
    }
    n_p <- max(8L, length(arr) %/% 12L)
    edges <- as.integer(floor(seq(from = 0, to = length(arr), length.out = n_p + 1L)))
    out <- matrix(0.0, nrow = n_p, ncol = 3L)
    for (i in seq_len(n_p)) {
      seg <- arr[(edges[i] + 1L):edges[i + 1L]]
      mu <- mean(seg)
      out[i, ] <- c(mu, sqrt(mean((seg - mu)^2)), seg[length(seg)] - seg[1L])
    }
    out
  }
  jepa_custom <- nm_fit_latent_jepa(
    df_train,
    target_cols = "value",
    met_cols = c("ws", "blh", "t2m"),
    latent_dim = 3L,
    encoder = custom_enc,
    seed = 7L
  )
  expect_output(print.nm_latent_jepa(jepa_custom), "encoder='custom'")
  ext_scores <- nm_jepa_anomaly_scores(df_test, jepa = jepa_custom)
  expect_gt(mean(ext_scores[261L:310L]), mean(ext_scores[73L:108L]))

  # Duck-typed list encoder exposing $embed_patches
  jepa_duck <- nm_fit_latent_jepa(
    df_train,
    target_cols = "value",
    met_cols = c("ws", "blh", "t2m"),
    latent_dim = 3L,
    encoder = list(embed_patches = custom_enc),
    seed = 7L
  )
  expect_equal(
    nm_jepa_anomaly_scores(df_test, jepa = jepa_duck),
    ext_scores,
    tolerance = 1e-12
  )

  # Multi-species targets exercise cross-species log-ratio features
  df_multi <- df_train
  df_multi$aux <- pmax(1.0, 0.5 * df_multi$value + 5.0)
  jepa_multi <- nm_fit_latent_jepa(
    df_multi,
    target_cols = c("value", "aux"),
    met_cols = c("ws", "blh"),
    patch_length = 6L,
    stride = 6L,
    latent_dim = 4L
  )
  expect_equal(length(jepa_multi$target_cols), 2L)
  expect_equal(length(nm_jepa_anomaly_scores(df_multi, jepa = jepa_multi)), nrow(df_multi))
})


test_that("AC-JEPA scores tail remainder patches when record length is not a stride multiple and pins calendar basis", {
  set.seed(101L)
  n_train <- 24L * 100L # >= 90d threshold (8 calendar cols)
  n_tail <- 245L        # (245 - 6) %% 6 == 5 != 0 -> tail rows past stride grid
  n_tot <- n_train + n_tail
  dates <- seq(as.POSIXct("2024-01-01 00:00:00", tz = "UTC"), by = "hour", length.out = n_tot)
  t_h <- seq_len(n_tot) - 1.0
  ws <- pmin(pmax(4.0 + 1.2 * sin(2.0 * pi * t_h / 24.0) + stats::rnorm(n_tot, 0.0, 0.5), 0.4), 14.0)
  blh <- pmin(pmax(
    500.0 + 250.0 * sin(2.0 * pi * (t_h - 6.0) / 24.0) + stats::rnorm(n_tot, 0.0, 35.0),
    90.0
  ), 1800.0)
  y <- pmax(
    1.0,
    30.0 + 5.0 * sin(2.0 * pi * (t_h - 6.0) / 24.0) +
      22.0 * exp(-ws / 2.8) + 10.0 * (300.0 / blh) +
      stats::rnorm(n_tot, 0.0, 0.6)
  )
  df <- data.frame(date = dates, value = y, ws = ws, blh = blh, stringsAsFactors = FALSE)

  jepa <- nm_fit_latent_jepa(
    df[seq_len(n_train), , drop = FALSE],
    target_cols = "value",
    met_cols = c("ws", "blh"),
    patch_length = 6L,
    stride = 6L,
    latent_dim = 6L,
    met_degree = 2L,
    seed = 7L
  )
  expect_equal(jepa$n_cal_cols, 8L)

  # Evaluating on a ~10-day tail (< 90d) succeeds because calendar basis is pinned
  frame <- df[seq.int(n_train + 1L, n_tot), , drop = FALSE]
  pred_tail <- nm_jepa_predict_latents(jepa, frame)
  last_bound <- pred_tail$diagnostics$bounds[[length(pred_tail$diagnostics$bounds)]]
  expect_equal(last_bound[2L], nrow(frame))

  base_tail <- tail(nm_jepa_anomaly_scores(frame, jepa = jepa), 4L)
  burst <- frame
  burst$value[(nrow(burst) - 3L):nrow(burst)] <- burst$value[(nrow(burst) - 3L):nrow(burst)] + 45.0
  burst_scores <- nm_jepa_anomaly_scores(burst, jepa = jepa)
  expect_gt(min(tail(burst_scores, 4L)), max(10.0, max(base_tail) * 2.0))

  events <- nm_detect_jepa_events(
    burst,
    target_cols = "value",
    met_cols = c("ws", "blh"),
    jepa = jepa,
    threshold = 3.0,
    min_length = 4L
  )
  expect_gt(nrow(events), 0L)
  expect_equal(events$end[1L], frame$date[nrow(frame)])
})


test_that("nm_jepa_select_donors beats raw matching under weather confounding and handles misaligned calendars", {
  set.seed(202L)
  n_pre <- 24L * 30L
  n_post <- 24L * 10L
  n <- n_pre + n_post
  dates <- seq(as.POSIXct("2024-03-01 00:00:00", tz = "UTC"), by = "hour", length.out = n)
  t_h <- seq_len(n) - 1.0
  cutoff <- dates[n_pre + 1L]

  e_true <- 35.0 + 10.0 * sin(2.0 * pi * t_h / (24.0 * 7.0)) + 4.0 * sin(2.0 * pi * t_h / 24.0)
  e_decoy <- 35.0 - 12.0 * sin(2.0 * pi * t_h / (24.0 * 7.0)) + 5.0 * cos(2.0 * pi * t_h / 24.0)
  e_noise <- 35.0 + stats::rnorm(n, 0.0, 6.0)

  w_a <- 4.0 + 2.0 * sin(2.0 * pi * t_h / 60.0) + stats::rnorm(n, 0.0, 0.3)
  w_b <- 4.0 - 2.0 * sin(2.0 * pi * t_h / 60.0) + stats::rnorm(n, 0.0, 0.3)
  w_c <- w_a + stats::rnorm(n, 0.0, 0.1)

  obs_fn <- function(e, w) pmax(1.0, e + 28.0 * exp(-w / 2.4) + stats::rnorm(length(e), 0.0, 0.3))
  y_tr <- obs_fn(e_true, w_a)
  y_true_d <- obs_fn(e_true, w_b)
  y_decoy_d <- obs_fn(e_decoy, w_c)
  y_other_d <- obs_fn(e_noise, w_b)

  # Post-cutoff corruption must not leak into pre-cutoff donor selection
  post_idx <- seq.int(n_pre + 1L, n)
  y_tr[post_idx] <- y_tr[post_idx] - 20.0
  y_true_d[post_idx] <- y_true_d[post_idx] + 25.0

  panel <- rbind(
    data.frame(date = dates, ID = "Treated", value = y_tr, ws = w_a, stringsAsFactors = FALSE),
    data.frame(date = dates, ID = "TrueDonor", value = y_true_d, ws = w_b, stringsAsFactors = FALSE),
    data.frame(date = dates, ID = "DecoyDonor", value = y_decoy_d, ws = w_c, stringsAsFactors = FALSE),
    data.frame(date = dates, ID = "OtherDonor", value = y_other_d, ws = w_b, stringsAsFactors = FALSE)
  )

  ranked <- nm_jepa_select_donors(
    panel,
    date_col = "date",
    unit_col = "ID",
    outcome_col = "value",
    met_cols = "ws",
    treated_unit = "Treated",
    cutoff_date = cutoff,
    patch_length = 6L,
    stride = 6L,
    top_k = 2L,
    return_weights = TRUE
  )
  expect_equal(ranked$unit[1L], "TrueDonor")
  true_row <- ranked[ranked$unit == "TrueDonor", , drop = FALSE]
  decoy_row <- ranked[ranked$unit == "DecoyDonor", , drop = FALSE]
  expect_gt(true_row$similarity, decoy_row$similarity)
  expect_gt(true_row$similarity, true_row$raw_similarity)
  expect_equal(sum(ranked$weight), 1.0, tolerance = 1e-6)
  expect_gt(true_row$weight, 0.7)

  # Calendar-alignment fallback with disjoint donor calendars & unequal lengths
  set.seed(203L)
  dates_t <- seq(as.POSIXct("2024-03-01 00:00:00", tz = "UTC"), by = "hour", length.out = 100L)
  dates_d1 <- seq(as.POSIXct("2024-03-01 00:00:00", tz = "UTC"), by = "hour", length.out = 100L)
  dates_d2 <- seq(as.POSIXct("2023-03-01 00:00:00", tz = "UTC"), by = "hour", length.out = 84L)
  panel_mis <- rbind(
    data.frame(date = dates_t, ID = "T", y = stats::rnorm(100L, 30, 5), ws = stats::rnorm(100L, 3, 1), stringsAsFactors = FALSE),
    data.frame(date = dates_d1, ID = "D1", y = stats::rnorm(100L, 30, 5), ws = stats::rnorm(100L, 3, 1), stringsAsFactors = FALSE),
    data.frame(date = dates_d2, ID = "D2", y = stats::rnorm(84L, 30, 5), ws = stats::rnorm(84L, 3, 1), stringsAsFactors = FALSE)
  )
  ranked_mis <- nm_jepa_select_donors(
    panel_mis,
    date_col = "date",
    unit_col = "ID",
    outcome_col = "y",
    met_cols = "ws",
    treated_unit = "T",
    cutoff_date = "2024-03-04",
    patch_length = 6L,
    stride = 6L,
    return_weights = TRUE
  )
  expect_equal(nrow(ranked_mis), 2L)
  expect_setequal(ranked_mis$unit, c("D1", "D2"))
  expect_equal(sum(ranked_mis$weight), 1.0, tolerance = 1e-6)
  expect_true(all(ranked_mis$weight >= -1e-9))
})


test_that("nm_jepa_scm recovers policy ATT, handles 90d/180d calendar thresholds, and works via nm_run_scm", {
  set.seed(55L)
  n_pre <- 24L * 35L
  n_post <- 24L * 12L
  n <- n_pre + n_post
  dates <- seq(as.POSIXct("2024-05-01 00:00:00", tz = "UTC"), by = "hour", length.out = n)
  t_h <- seq_len(n) - 1.0
  cutoff <- dates[n_pre + 1L]

  e_shared <- 40.0 + 10.0 * sin(2.0 * pi * t_h / (24.0 * 7.0)) + 4.0 * sin(2.0 * pi * t_h / 24.0)
  e_decoy <- 40.0 - 11.0 * sin(2.0 * pi * t_h / (24.0 * 7.0))

  w_tr <- pmin(pmax(4.0 + 2.0 * sin(2.0 * pi * t_h / 60.0) + stats::rnorm(n, 0.0, 0.3), 0.6), 12.0)
  w_don <- pmin(pmax(4.0 - 2.0 * sin(2.0 * pi * t_h / 60.0) + stats::rnorm(n, 0.0, 0.3), 0.6), 12.0)
  w_dec <- w_tr + stats::rnorm(n, 0.0, 0.1)

  y_tr <- pmax(1.0, e_shared + 26.0 * exp(-w_tr / 2.4) + stats::rnorm(n, 0.0, 0.4))
  y_don <- pmax(1.0, e_shared + 26.0 * exp(-w_don / 2.4) + stats::rnorm(n, 0.0, 0.4))
  y_dec <- pmax(1.0, e_decoy + 26.0 * exp(-w_dec / 2.4) + stats::rnorm(n, 0.0, 0.4))
  y_tr[seq.int(n_pre + 1L, n)] <- pmax(1.0, y_tr[seq.int(n_pre + 1L, n)] - 12.0)

  panel <- rbind(
    data.frame(date = dates, ID = "Treated", value = y_tr, ws = w_tr, stringsAsFactors = FALSE),
    data.frame(date = dates, ID = "TrueDonor", value = y_don, ws = w_don, stringsAsFactors = FALSE),
    data.frame(date = dates, ID = "DecoyDonor", value = y_dec, ws = w_dec, stringsAsFactors = FALSE)
  )

  res <- nm_jepa_scm(
    panel,
    met_cols = "ws",
    treated_unit = "Treated",
    cutoff_date = cutoff,
    met_head = "gam",
    patch_length = 6L,
    top_k = 1L
  )
  expect_s3_class(res, "nm_jepa_scm_result")
  expect_output(print.nm_jepa_scm_result(res), "<nm_jepa_scm_result:")
  expect_equal(res$donor_table$unit[1L], "TrueDonor")
  expect_lt(res$pre_rmspe, 2.0)
  expect_gt(res$att, -14.5)
  expect_lt(res$att, -9.5)
  expect_true(is.finite(res$att_hac_se))
  expect_true(all(c("date", "observed", "deweathered", "synthetic", "effect") %in% names(res$synthetic)))

  # Dispatch via nm_run_scm(..., scm_backend = "jepa")
  syn_run <- nm_run_scm(
    df = panel,
    date_col = "date",
    unit_col = "ID",
    outcome_col = "value",
    treated_unit = "Treated",
    cutoff_date = cutoff,
    scm_backend = "jepa",
    met_cols = "ws",
    top_k = 1L,
    verbose = FALSE
  )
  expect_true(is.data.frame(syn_run))
  expect_equal(syn_run$synthetic, res$synthetic$synthetic, tolerance = 1e-10)
  expect_error(
    nm_run_scm(
      df = panel, date_col = "date", unit_col = "ID", outcome_col = "value",
      treated_unit = "Treated", cutoff_date = cutoff, scm_backend = "jepa", verbose = FALSE
    ),
    "met_cols"
  )
  expect_error(
    nm_run_scm(
      df = panel, date_col = "date", unit_col = "ID", outcome_col = "value",
      treated_unit = "Treated", cutoff_date = cutoff, scm_backend = "jepa",
      met_cols = "nonexistent", verbose = FALSE
    ),
    "met_cols not in df"
  )

  # Pre-cutoff (< 90d) vs full record (>= 180d) calendar threshold invariance
  set.seed(5L)
  n_pre_long <- 40L
  n_post_long <- 150L # 40d pre vs 190d full (daily for speed)
  n_long <- n_pre_long + n_post_long
  d_long <- seq(as.Date("2024-01-01"), by = "day", length.out = n_long)
  t_d <- seq_len(n_long) - 1.0
  e_l <- 40.0 + 10.0 * sin(2.0 * pi * t_d / 7.0) + 3.0 * cos(2.0 * pi * t_d / 30.0)
  w_tr_l <- pmin(pmax(4.0 + 2.0 * sin(2.0 * pi * t_d / 5.0) + stats::rnorm(n_long, 0.0, 0.3), 0.6), 12.0)
  w_don_l <- pmin(pmax(4.0 - 2.0 * sin(2.0 * pi * t_d / 5.0) + stats::rnorm(n_long, 0.0, 0.3), 0.6), 12.0)
  y_tr_l <- pmax(1.0, e_l + 26.0 * exp(-w_tr_l / 2.4) + stats::rnorm(n_long, 0.0, 0.3))
  y_don_l <- pmax(1.0, e_l + 26.0 * exp(-w_don_l / 2.4) + stats::rnorm(n_long, 0.0, 0.3))
  y_tr_l[seq.int(n_pre_long + 1L, n_long)] <- pmax(1.0, y_tr_l[seq.int(n_pre_long + 1L, n_long)] - 12.0)

  panel_long <- rbind(
    data.frame(date = d_long, ID = "Treated", value = y_tr_l, ws = w_tr_l, stringsAsFactors = FALSE),
    data.frame(date = d_long, ID = "Donor", value = y_don_l, ws = w_don_l, stringsAsFactors = FALSE)
  )
  cutoff_long <- d_long[n_pre_long + 1L]
  res_long <- nm_jepa_scm(
    panel_long,
    met_cols = "ws",
    treated_unit = "Treated",
    cutoff_date = cutoff_long,
    patch_length = 4L,
    top_k = 1L
  )
  expect_lt(res_long$pre_rmspe, 2.0)
  expect_gt(res_long$att, -14.0)
  expect_lt(res_long$att, -10.0)

  # Compatible with nm_scm_diagnostics()
  diag <- nm_scm_diagnostics(res_long, cutoff_date = cutoff_long)
  expect_true(all(c("pre_n", "pre_rmse", "att", "post_n") %in% names(diag)))
  expect_equal(diag$pre_n, n_pre_long)
  expect_equal(diag$post_n, n_post_long)
})


test_that("nm_deweathered_scm supports deweather_method = 'world_model' with exact uncertainty basis", {
  set.seed(703L)
  n <- 100L
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = n)
  t_idx <- seq_len(n) - 1.0
  specs <- list(
    list(uid = "T", shift = 0.0, effect = -5.0),
    list(uid = "D1", shift = 0.2, effect = 0.0),
    list(uid = "D2", shift = -0.2, effect = 0.0)
  )
  frames <- lapply(specs, function(sp) {
    ws <- stats::runif(n, 1.0, 8.0)
    temp <- 15.0 + stats::rnorm(n, 0.0, 2.0)
    treat_eff <- ifelse(t_idx >= 60.0, sp$effect, 0.0)
    y <- 30.0 + sp$shift - 1.5 * ws + 0.3 * temp + treat_eff + stats::rnorm(n, 0.0, 0.4)
    data.frame(date = dates, ID = sp$uid, value = y, ws = ws, temp = temp, stringsAsFactors = FALSE)
  })
  panel <- do.call(rbind, frames)

  res <- nm_deweathered_scm(
    panel,
    treated_unit = "T",
    cutoff_date = "2023-03-02",
    covariates = c("ws", "temp"),
    deweather_method = "world_model",
    n_scm_draws = 20L,
    seed = 42L
  )
  expect_s3_class(res, "nm_deweathered_scm_result")
  expect_identical(res$deweather_method, "world_model")
  expect_true(is.finite(res$att))
  expect_lt(res$att, -3.0)
  expect_gt(res$att, -7.0)
  expect_equal(res$att_se_met, 0.0, tolerance = 1e-12)
  expect_true(all(res$unit_diagnostics$uncertainty_basis == "world_model_exact"))

  # Holding out a meteorological predictor in variables_resample errors cleanly
  expect_error(
    nm_deweathered_scm(
      panel,
      treated_unit = "T",
      cutoff_date = "2023-03-02",
      covariates = c("ws", "temp"),
      variables_resample = "ws",
      deweather_method = "world_model",
      n_scm_draws = 10L,
      seed = 42L
    ),
    "world_model"
  )
})
