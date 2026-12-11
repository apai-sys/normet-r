# Errors-in-Variables (EIV) meteorological error calibration, SIMEX debiasing,
# diurnal well-mixed layer EIV leakage auditing, and zero-sonde latent RTS
# Kalman boundary-layer height (BLH) fusion.
#
# Ported from normet-py's analysis/eiv.py.

# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

.nm_eiv_or_na <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NA_real_)
  as.numeric(x)[1L]
}

.nm_eiv_fmt_num <- function(x) {
  val <- .nm_eiv_or_na(x)
  if (!is.finite(val)) return("NA")
  sprintf("%.4g", val)
}

.nm_eiv_fmt_signed <- function(x) {
  val <- .nm_eiv_or_na(x)
  if (!is.finite(val)) return("NA")
  sprintf("%+.4g", val)
}

.nm_eiv_day_night_masks <- function(hours, day_hours, night_hours) {
  day_tup <- sort(unique(as.integer(day_hours) %% 24L))
  night_tup <- sort(unique(as.integer(night_hours) %% 24L))
  h_int <- as.integer(floor(as.numeric(hours))) %% 24L
  list(
    is_day = !is.na(h_int) & (h_int %in% day_tup),
    is_night = !is.na(h_int) & (h_int %in% night_tup),
    day_hours = day_tup,
    night_hours = night_tup
  )
}

.nm_eiv_enrich_stability_proxies <- function(df, ws_col, blh_col, temp_col) {
  if (is.null(temp_col) || !nzchar(temp_col) || !temp_col %in% names(df)) {
    return(df)
  }
  if (all(c("nocturnal_cooling_rate", "diurnal_temp_range") %in% names(df))) {
    return(df)
  }
  ws_arg <- if (!is.null(ws_col) && nzchar(ws_col) && ws_col %in% names(df)) ws_col else NULL
  blh_arg <- if (!is.null(blh_col) && nzchar(blh_col) && blh_col %in% names(df)) blh_col else NULL
  enriched <- nm_add_met_physics_features(
    df,
    ws_col = ws_arg,
    wd_col = NULL,
    blh_col = blh_arg,
    temp_col = temp_col,
    rh_col = NULL,
    dewpoint_col = NULL,
    ssrd_col = NULL,
    precip_col = NULL,
    include_stability = TRUE
  )
  out <- as.data.frame(df, stringsAsFactors = FALSE)
  for (c_new in c("nocturnal_cooling_rate", "diurnal_temp_range", "shear_stability_proxy")) {
    if (c_new %in% names(enriched) && !c_new %in% names(out)) {
      out[[c_new]] <- enriched[[c_new]]
    }
  }
  out
}

.nm_eiv_write_calibrated_col <- function(work, src_col, values, replace, output_col, suffix) {
  out_df <- as.data.frame(work, stringsAsFactors = FALSE)
  if (isTRUE(replace)) {
    raw_backup <- paste0(src_col, "_raw")
    if (!raw_backup %in% names(out_df)) {
      out_df[[raw_backup]] <- out_df[[src_col]]
    }
    out_col <- src_col
  } else {
    out_col <- if (!is.null(output_col) && nzchar(as.character(output_col)[1L])) {
      as.character(output_col)[1L]
    } else {
      paste0(src_col, "_", suffix)
    }
  }
  out_df[[out_col]] <- as.numeric(values)
  list(df = out_df, output_col = out_col)
}

.nm_eiv_blocked_folds <- function(n, n_splits, min_block) {
  k <- min(max(2L, as.integer(n_splits)), max(2L, as.integer(n %/% min_block)))
  edges <- as.integer(floor(seq(from = 0, to = n, length.out = k + 1L)))
  all_idx <- seq_len(n)
  folds <- list()
  for (i in seq_len(k)) {
    s_i <- edges[i]
    e_i <- edges[i + 1L]
    if (e_i > s_i) {
      te <- (s_i + 1L):e_i
      tr <- all_idx[all_idx <= s_i | all_idx > e_i]
      folds[[length(folds) + 1L]] <- list(tr = tr, te = te)
    }
  }
  folds
}

.nm_eiv_fit_predict_ridge_cv <- function(X_tr, y_tr, X_te,
                                         alphas = c(0.01, 0.1, 1.0, 10.0, 100.0)) {
  X_tr <- as.matrix(X_tr)
  X_te <- as.matrix(X_te)
  y_tr <- as.numeric(y_tr)
  n <- length(y_tr)
  p <- ncol(X_tr)

  mu <- numeric(p)
  for (j in seq_len(p)) {
    fin <- X_tr[is.finite(X_tr[, j]), j]
    mu[j] <- if (length(fin) > 0L) mean(fin) else 0.0
  }
  X_tr_imp <- X_tr
  X_te_imp <- X_te
  for (j in seq_len(p)) {
    bad_tr <- !is.finite(X_tr_imp[, j])
    if (any(bad_tr)) X_tr_imp[bad_tr, j] <- mu[j]
    bad_te <- !is.finite(X_te_imp[, j])
    if (any(bad_te)) X_te_imp[bad_te, j] <- mu[j]
  }

  sd_v <- numeric(p)
  for (j in seq_len(p)) {
    s_j <- .nm_med_pop_sd(X_tr_imp[, j])
    sd_v[j] <- if (is.finite(s_j) && s_j > 1e-12) s_j else 1.0
  }
  Z_tr <- sweep(sweep(X_tr_imp, 2L, mu, "-"), 2L, sd_v, "/")
  Z_te <- sweep(sweep(X_te_imp, 2L, mu, "-"), 2L, sd_v, "/")

  solve_ridge <- function(Z, y, alpha) {
    Xd <- cbind(1.0, Z)
    xtx <- crossprod(Xd)
    if (p > 0L) {
      diag(xtx)[-1L] <- diag(xtx)[-1L] + as.numeric(alpha)
    }
    rhs <- crossprod(Xd, y)
    tryCatch(
      as.numeric(solve(xtx, rhs)),
      error = function(e) as.numeric(.nm_med_pinv(xtx) %*% rhs)
    )
  }

  best_alpha <- as.numeric(alphas[1L])
  if (n >= 15L) {
    folds <- .nm_eiv_blocked_folds(n, 3L, 5L)
    best_mse <- Inf
    for (a in alphas) {
      preds <- rep(NA_real_, n)
      for (fld in folds) {
        if (length(fld$tr) >= 3L) {
          coef_f <- solve_ridge(Z_tr[fld$tr, , drop = FALSE], y_tr[fld$tr], a)
          preds[fld$te] <- as.numeric(cbind(1.0, Z_tr[fld$te, , drop = FALSE]) %*% coef_f)
        }
      }
      ok_p <- is.finite(preds)
      if (any(ok_p)) {
        mse <- mean((y_tr[ok_p] - preds[ok_p])^2)
        if (is.finite(mse) && mse < best_mse) {
          best_mse <- mse
          best_alpha <- as.numeric(a)
        }
      }
    }
  }

  coef <- solve_ridge(Z_tr, y_tr, best_alpha)
  pred_tr <- as.numeric(cbind(1.0, Z_tr) %*% coef)
  pred_te <- as.numeric(cbind(1.0, Z_te) %*% coef)
  list(pred_tr = pred_tr, pred_te = pred_te)
}

.nm_eiv_fit_pred_tabular <- function(Xtr, ytr, Xte, model_type, seed, leaf_floor, leaf_div) {
  if (identical(model_type, "ridge")) {
    return(.nm_eiv_fit_predict_ridge_cv(Xtr, ytr, Xte))
  }
  if (!requireNamespace("lightgbm", quietly = TRUE)) {
    nm_error_config(
      "`model_type = 'lightgbm'` requires the optional 'lightgbm' package. Install it or use `model_type = 'ridge'`."
    )
  }
  Xtr_m <- as.matrix(Xtr)
  Xte_m <- as.matrix(Xte)
  ytr_v <- as.numeric(ytr)
  min_leaf <- max(as.integer(leaf_floor), as.integer(length(ytr_v) %/% as.integer(leaf_div)))
  .nm_with_local_seed(as.integer(seed), function() {
    dtrain <- lightgbm::lgb.Dataset(data = Xtr_m, label = ytr_v)
    params <- list(
      objective = "regression",
      learning_rate = 0.05,
      num_leaves = 15L,
      min_data_in_leaf = min_leaf,
      bagging_fraction = 0.8,
      bagging_freq = 1L,
      feature_fraction = 0.8,
      num_threads = 1L,
      seed = as.integer(seed),
      verbose = -1L
    )
    est <- lightgbm::lgb.train(
      params = params,
      data = dtrain,
      nrounds = 120L,
      verbose = -1L
    )
    list(
      pred_tr = as.numeric(stats::predict(est, Xtr_m)),
      pred_te = as.numeric(stats::predict(est, Xte_m))
    )
  })
}

.nm_eiv_reliability_ratio <- function(obs, ref) {
  ok <- is.finite(obs) & is.finite(ref)
  if (sum(ok) < 5L) return(NA_real_)
  x <- obs[ok]
  y <- ref[ok]
  vx <- .nm_med_pop_var(x)
  if (!is.finite(vx) || vx <= 1e-12) return(NA_real_)
  as.numeric(mean((x - mean(x)) * (y - mean(y))) / vx)
}

.nm_eiv_err_stats <- function(pred, ref) {
  ok <- is.finite(pred) & is.finite(ref)
  if (sum(ok) < 3L) {
    return(list(bias = NA_real_, rmse = NA_real_, corr = NA_real_))
  }
  p <- pred[ok]
  r <- ref[ok]
  diff_v <- p - r
  sp <- .nm_med_pop_sd(p)
  sr <- .nm_med_pop_sd(r)
  corr <- if (is.finite(sp) && is.finite(sr) && sp > 1e-12 && sr > 1e-12) {
    as.numeric(mean((p - mean(p)) * (r - mean(r))) / (sp * sr))
  } else {
    NA_real_
  }
  list(
    bias = as.numeric(mean(diff_v)),
    rmse = as.numeric(sqrt(mean(diff_v * diff_v))),
    corr = corr
  )
}

.nm_eiv_lag1_autocorr <- function(err, dates = NULL) {
  n <- length(err)
  if (n < 5L) {
    return(list(rho = NA_real_, tau_hours = NA_real_))
  }
  e1 <- err[seq_len(n - 1L)]
  e2 <- err[2L:n]
  ok <- is.finite(e1) & is.finite(e2)
  if (sum(ok) < 5L) {
    return(list(rho = NA_real_, tau_hours = NA_real_))
  }
  x <- e1[ok]
  y <- e2[ok]
  sx <- .nm_med_pop_sd(x)
  sy <- .nm_med_pop_sd(y)
  if (!is.finite(sx) || !is.finite(sy) || sx <= 1e-12 || sy <= 1e-12) {
    return(list(rho = NA_real_, tau_hours = NA_real_))
  }
  rho <- as.numeric(mean((x - mean(x)) * (y - mean(y))) / (sx * sy))
  rho <- max(-0.995, min(0.995, rho))
  tau_h <- NA_real_
  if (!is.null(dates) && length(dates) == n && is.finite(rho) && rho > 0.0 && rho < 1.0) {
    dt_h <- diff(as.numeric(as.POSIXct(dates, tz = "UTC"))) / 3600.0
    dt_ok <- dt_h[ok]
    dt_pos <- dt_ok[is.finite(dt_ok) & dt_ok > 0.0]
    if (length(dt_pos) > 0L) {
      tau_h <- as.numeric(-stats::median(dt_pos) / log(rho))
    }
  }
  list(rho = rho, tau_hours = tau_h)
}

.nm_eiv_spearman <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  n_ok <- sum(ok)
  if (n_ok < 3L) return(list(r = NA_real_, p = NA_real_))
  xv <- x[ok]
  yv <- y[ok]
  if (.nm_med_pop_sd(xv) <= 1e-12 || .nm_med_pop_sd(yv) <= 1e-12) {
    return(list(r = NA_real_, p = NA_real_))
  }
  ct <- suppressWarnings(stats::cor.test(xv, yv, method = "spearman", exact = FALSE))
  list(r = as.numeric(ct$estimate), p = as.numeric(ct$p.value))
}

.nm_eiv_build_calibration_features <- function(df, met_col, conditioning_cols,
                                               log_positive, floor,
                                               include_diurnal_seasonal) {
  m_raw <- .nm_med_as_numeric(df[[met_col]])
  m_t <- if (isTRUE(log_positive)) log(pmax(m_raw, floor)) else m_raw
  cols <- list(m_t, m_t * m_t)
  col_names <- c(met_col, paste0(met_col, "_sq"))
  for (c_name in conditioning_cols) {
    if (!identical(c_name, met_col) && c_name %in% names(df)) {
      cols[[length(cols) + 1L]] <- .nm_med_as_numeric(df[[c_name]])
      col_names <- c(col_names, c_name)
    }
  }
  if (isTRUE(include_diurnal_seasonal)) {
    dates <- df[["date"]]
    hr <- as.numeric(lubridate::hour(dates))
    doy <- as.numeric(lubridate::yday(dates))
    h_s <- sin(2.0 * pi * hr / 24.0)
    h_c <- cos(2.0 * pi * hr / 24.0)
    d_s <- sin(2.0 * pi * doy / 365.25)
    d_c <- cos(2.0 * pi * doy / 365.25)
    cols <- c(cols, list(h_s, h_c, d_s, d_c, m_t * h_s, m_t * h_c, m_t * d_s, m_t * d_c))
    col_names <- c(
      col_names,
      "hour_sin", "hour_cos", "doy_sin", "doy_cos",
      "m_x_hour_sin", "m_x_hour_cos", "m_x_doy_sin", "m_x_doy_cos"
    )
  }
  mat <- do.call(cbind, cols)
  colnames(mat) <- col_names
  list(X = mat, names = col_names)
}

# Nearest-timestamp merge within `tol_sec`, mirroring pandas.merge_asof(..., direction="nearest").
.nm_eiv_merge_asof_nearest <- function(work_dates, ref_dates, ref_vals, tol_sec) {
  t_w <- as.numeric(as.POSIXct(work_dates, tz = "UTC"))
  t_r <- as.numeric(as.POSIXct(ref_dates, tz = "UTC"))
  m <- length(t_r)
  out <- rep(NA_real_, length(t_w))
  if (m == 0L || length(t_w) == 0L) return(out)

  idx_l <- findInterval(t_w, t_r)
  idx_r <- idx_l + 1L
  d_l <- ifelse(idx_l >= 1L, abs(t_w - t_r[pmax(idx_l, 1L)]), Inf)
  d_r <- ifelse(idx_r <= m, abs(t_r[pmin(idx_r, m)] - t_w), Inf)
  use_l <- d_l <= d_r
  best_idx <- ifelse(use_l, idx_l, idx_r)
  best_d <- pmin(d_l, d_r)
  hit <- is.finite(best_d) & best_d <= tol_sec & best_idx >= 1L & best_idx <= m
  out[hit] <- ref_vals[best_idx[hit]]
  out
}

.nm_eiv_trend_slope_per_year <- function(series, dates = NULL, estimator = "theil_sen") {
  if (!is.character(estimator) || length(estimator) != 1L ||
      !estimator %in% c("theil_sen", "ols")) {
    nm_error_config(sprintf(
      "`trend_estimator` must be 'theil_sen' or 'ols', got '%s'.",
      paste(as.character(estimator), collapse = ", ")
    ))
  }
  if (is.null(dates) || !inherits(dates, c("POSIXct", "Date"))) {
    return(NA_real_)
  }
  vals <- .nm_med_as_numeric(series)
  if (length(vals) != length(dates)) return(NA_real_)
  ok <- is.finite(vals) & !is.na(dates)
  if (sum(ok) < 10L) return(NA_real_)
  if (identical(estimator, "theil_sen")) {
    return(.nm_med_safe_theil_sen_per_year(vals[ok], dates = dates[ok]))
  }
  t_sec <- as.numeric(as.POSIXct(dates[ok], tz = "UTC"))
  t_yr <- (t_sec - t_sec[1L]) / (86400.0 * 365.25)
  t_c <- t_yr - mean(t_yr)
  denom <- sum(t_c * t_c)
  if (!is.finite(denom) || denom <= 1e-12) return(NA_real_)
  y_ok <- vals[ok]
  as.numeric(sum(t_c * (y_ok - mean(y_ok))) / denom)
}

.nm_eiv_poly_extrapolate_weights <- function(lambdas, degree) {
  d_seq <- 0L:as.integer(degree)
  X <- sapply(d_seq, function(d) lambdas^d)
  if (is.null(dim(X))) X <- matrix(X, nrow = length(lambdas))
  eval_vec <- (-1.0)^d_seq
  as.numeric(eval_vec %*% .nm_med_pinv(X))
}

.nm_eiv_rational_extrapolate <- function(lambdas, values, ses) {
  lambdas <- as.numeric(lambdas)
  values <- as.numeric(values)
  ses <- as.numeric(ses)
  n_l <- length(lambdas)
  deg_q <- min(2L, n_l - 1L)
  w_q <- .nm_eiv_poly_extrapolate_weights(lambdas, deg_q)
  q_val <- as.numeric(sum(w_q * values))
  q_se <- as.numeric(sqrt(sum((w_q * ses)^2)))
  if (n_l < 4L || !all(is.finite(values))) {
    return(list(theta = q_val, se = q_se, used_rational = FALSE))
  }
  y0 <- values[1L]
  y_end <- values[n_l]
  span <- y_end - y0
  if (!is.finite(span) || abs(span) <= 1e-12) {
    return(list(theta = q_val, se = q_se, used_rational = FALSE))
  }

  obj_fn <- function(p) {
    r <- (p[1L] + p[2L] / (p[3L] + lambdas)) - values
    sum(r * r)
  }
  gr_fn <- function(p) {
    denom <- p[3L] + lambdas
    r <- (p[1L] + p[2L] / denom) - values
    c(
      2.0 * sum(r),
      2.0 * sum(r / denom),
      2.0 * sum(r * (-p[2L] / (denom * denom)))
    )
  }

  # Evaluate default Cook-Stefanski initial guess plus exact variable-projection
  # starts over c in (1.05, 50) so stats::optim converges reliably at any scale.
  p0 <- c(y_end + 0.5 * span, -1.5 * span, 2.0)
  best_p0 <- p0
  best_rss0 <- obj_fn(p0)
  for (c_try in c(1.15, 1.5, 2.0, 3.0, 5.0, 10.0, 25.0)) {
    inv_term <- 1.0 / (c_try + lambdas)
    Xd <- cbind(1.0, inv_term)
    ab <- as.numeric(.nm_med_pinv(Xd) %*% values)
    p_cand <- c(ab[1L], ab[2L], c_try)
    r_cand <- obj_fn(p_cand)
    if (is.finite(r_cand) && r_cand < best_rss0) {
      best_rss0 <- r_cand
      best_p0 <- p_cand
    }
  }

  opt <- tryCatch(
    stats::optim(
      par = best_p0,
      fn = obj_fn,
      gr = gr_fn,
      method = "L-BFGS-B",
      lower = c(-Inf, -Inf, 1.05),
      upper = c(Inf, Inf, 50.0),
      control = list(maxit = 400L, factr = 1e3)
    ),
    error = function(e) NULL
  )
  if (is.null(opt) || !is.finite(opt$value)) {
    return(list(theta = q_val, se = q_se, used_rational = FALSE))
  }
  a_hat <- as.numeric(opt$par[1L])
  b_hat <- as.numeric(opt$par[2L])
  c_hat <- as.numeric(opt$par[3L])

  X_q <- cbind(1.0, lambdas, lambdas * lambdas)
  rss_q <- sum((as.numeric(X_q %*% (.nm_med_pinv(X_q) %*% values)) - values)^2)
  rss_rat <- sum(((a_hat + b_hat / (c_hat + lambdas)) - values)^2)
  if (rss_rat > max(rss_q * 1.5, 1e-12) && rss_q > 0.0) {
    return(list(theta = q_val, se = q_se, used_rational = FALSE))
  }
  theta_rat <- a_hat + b_hat / (c_hat - 1.0)
  if (!is.finite(theta_rat) ||
      abs(theta_rat - y0) > 6.0 * max(abs(q_val - y0), abs(span))) {
    return(list(theta = q_val, se = q_se, used_rational = FALSE))
  }

  denom <- c_hat + lambdas
  J <- cbind(1.0, 1.0 / denom, -b_hat / (denom * denom))
  grad <- c(1.0, 1.0 / (c_hat - 1.0), -b_hat / ((c_hat - 1.0)^2))
  inv_jtj <- .nm_med_pinv(crossprod(J))
  W <- diag(ses * ses, nrow = n_l, ncol = n_l)
  cov_p <- inv_jtj %*% (t(J) %*% W %*% J) %*% inv_jtj
  se_rat <- sqrt(max(0.0, as.numeric(t(grad) %*% cov_p %*% grad)))
  list(theta = as.numeric(theta_rat), se = as.numeric(se_rat), used_rational = TRUE)
}

.nm_eiv_estimate_ensemble_noise_sd <- function(df, cols, noise_mode, floor = 10.0) {
  use <- as.character(cols)
  use <- use[use %in% names(df)]
  if (length(use) < 2L) {
    nm_error_config("`reanalysis_cols` needs at least 2 replicate columns to estimate noise.")
  }
  mat <- do.call(cbind, lapply(use, function(c_name) .nm_med_as_numeric(df[[c_name]])))
  ok <- rowSums(!is.finite(mat)) == 0L
  if (identical(noise_mode, "multiplicative")) {
    ok <- ok & (rowSums(mat <= 0.0) == 0L)
  }
  n_ok <- sum(ok)
  if (n_ok < 10L) {
    nm_error_data(
      "Need at least 10 complete rows across `reanalysis_cols` to estimate noise."
    )
  }
  mat_use <- mat[ok, , drop = FALSE]
  if (identical(noise_mode, "multiplicative")) {
    mat_use <- log(pmax(mat_use, floor))
  }
  rm_v <- rowMeans(mat_use)
  row_vars <- rowSums((mat_use - rm_v)^2) / (ncol(mat_use) - 1.0)
  as.numeric(sqrt(max(0.0, mean(row_vars))))
}

.nm_eiv_generate_unit_ar1_noise <- function(n, dt_hours = NULL,
                                            error_autocorr = 0.0,
                                            error_tau_hours = NULL) {
  n <- as.integer(n)
  z <- stats::rnorm(n)
  if (n <= 1L || (is.null(error_tau_hours) && error_autocorr <= 0.0)) {
    return(z)
  }
  if (!is.null(error_tau_hours)) {
    tau <- as.numeric(error_tau_hours)
    if (!is.null(dt_hours) && length(dt_hours) == n) {
      dt_pos <- ifelse(is.finite(dt_hours) & dt_hours > 0.0, dt_hours, Inf)
      phi <- ifelse(dt_pos <= 10.0 * tau, exp(-dt_pos / tau), 0.0)
    } else {
      phi <- rep(exp(-1.0 / tau), n)
    }
  } else {
    rho <- max(0.0, min(0.995, as.numeric(error_autocorr)))
    if (!is.null(dt_hours) && length(dt_hours) == n) {
      fin_dt <- dt_hours[is.finite(dt_hours) & dt_hours > 0.0]
      med_dt <- if (length(fin_dt) > 0L) stats::median(fin_dt) else 1.0
      ratio <- ifelse(
        is.finite(dt_hours) & dt_hours > 0.0,
        dt_hours / max(med_dt, 1e-6),
        Inf
      )
      phi <- ifelse(is.finite(ratio), rho^ratio, 0.0)
    } else {
      phi <- rep(rho, n)
    }
  }
  phi <- pmax(0.0, pmin(0.995, phi))
  scale_v <- sqrt(pmax(0.0, 1.0 - phi * phi))
  u <- numeric(n)
  u[1L] <- z[1L]
  for (i in 2L:n) {
    u[i] <- phi[i] * u[i - 1L] + scale_v[i] * z[i]
  }
  u
}

.nm_eiv_rts_kalman_smooth_1d <- function(r_obs, dt_hours, obs_var,
                                         signal_var, tau_hours) {
  n <- length(r_obs)
  sig_v <- max(as.numeric(signal_var), 1e-8)
  if (n == 0L) {
    return(list(a_smooth = numeric(0), p_smooth = numeric(0), gains = numeric(0)))
  }
  a_pred <- numeric(n)
  p_pred <- rep(sig_v, n)
  a_filt <- numeric(n)
  p_filt <- rep(sig_v, n)
  gains <- numeric(n)
  phis <- numeric(n)

  for (t in seq_len(n)) {
    if (t == 1L || tau_hours <= 0.0) {
      phi_t <- 0.0
      a_p <- 0.0
      p_p <- sig_v
    } else {
      dt <- as.numeric(dt_hours[t])
      phi_t <- if (is.finite(dt) && dt > 0.0 && dt <= 24.0) {
        exp(-dt / as.numeric(tau_hours))
      } else {
        0.0
      }
      a_p <- phi_t * a_filt[t - 1L]
      p_p <- (phi_t * phi_t) * p_filt[t - 1L] + max(0.0, (1.0 - phi_t * phi_t) * sig_v)
    }
    phis[t] <- phi_t
    a_pred[t] <- a_p
    p_pred[t] <- p_p

    if (is.finite(r_obs[t]) && is.finite(obs_var[t])) {
      k_t <- p_p / (p_p + max(as.numeric(obs_var[t]), 1e-8))
      gains[t] <- k_t
      a_filt[t] <- a_p + k_t * (as.numeric(r_obs[t]) - a_p)
      p_filt[t] <- max(1e-10, (1.0 - k_t) * p_p)
    } else {
      a_filt[t] <- a_p
      p_filt[t] <- p_p
    }
  }

  a_smooth <- a_filt
  p_smooth <- p_filt
  if (n >= 2L) {
    for (t in seq.int(from = n - 1L, to = 1L, by = -1L)) {
      if (phis[t + 1L] > 0.0 && p_pred[t + 1L] > 1e-12) {
        j_t <- (phis[t + 1L] * p_filt[t]) / p_pred[t + 1L]
        a_smooth[t] <- a_filt[t] + j_t * (a_smooth[t + 1L] - a_pred[t + 1L])
        p_smooth[t] <- max(
          1e-10,
          p_filt[t] + (j_t * j_t) * (p_smooth[t + 1L] - p_pred[t + 1L])
        )
      }
    }
  }
  list(a_smooth = a_smooth, p_smooth = p_smooth, gains = gains)
}

# ---------------------------------------------------------------------------
# 1. Collocated Meteorological Error Calibration (Regression Calibration)
# ---------------------------------------------------------------------------

#' Calibrate Meteorological Errors via Collocated Reference Validation
#'
#' Performs external-validation regression calibration of a noisy meteorological
#' covariate (such as reanalysis boundary-layer height \code{blh}) against a
#' collocated reference measurement (such as radiosonde, ceilometer, or tower
#' observations), while quantifying additive or multiplicative diurnal error
#' variance structure and lag-1 AR(1) error autocorrelation.
#'
#' @param df A data frame containing a \code{"date"} column and \code{met_col}.
#' @param met_col Character. Name of the noisy meteorological column to
#'   calibrate. Default \code{"blh"}.
#' @param reference_col Character or \code{NULL}. Name of the collocated
#'   reference column in \code{df} (or in \code{reference_df}).
#' @param reference_df Optional data frame with a \code{"date"} column and the
#'   reference measurement column, matched to \code{df} by nearest timestamp
#'   within \code{merge_tolerance_hours}.
#' @param conditioning_cols Optional character vector of additional conditioning
#'   covariate column names (e.g., stability proxies, wind speed, temperature).
#' @param log_positive Logical. When \code{TRUE} (default), calibrate on the
#'   log scale (multiplicative error model) with Duan smearing back-transform
#'   and floor \code{floor}. When \code{FALSE}, calibrate on the native additive
#'   scale.
#' @param floor Positive numeric floor applied to positive covariates when
#'   \code{log_positive = TRUE}. Default \code{10.0}.
#' @param include_diurnal_seasonal Logical. Include diurnal and seasonal Fourier
#'   harmonics and their interactions with \code{met_col}. Default \code{TRUE}.
#' @param model_type Character. Calibration model: \code{"ridge"} (default,
#'   blocked-CV ridge regression) or \code{"lightgbm"} (requires optional
#'   \pkg{lightgbm}).
#' @param output_col Optional character name for the calibrated column when
#'   \code{replace = FALSE}. Defaults to \code{paste0(met_col, "_calibrated")}.
#' @param replace Logical. If \code{TRUE}, replace \code{met_col} in-place after
#'   saving the original column as \code{paste0(met_col, "_raw")}. Default
#'   \code{FALSE}.
#' @param merge_tolerance_hours Positive numeric matching tolerance (in hours)
#'   when aligning \code{reference_df}. Default \code{1.0}.
#' @param n_cv_splits Integer number of temporal blocked CV folds for
#'   out-of-fold validation diagnostics. Default \code{5L}.
#' @param day_hours Integer vector of daytime hours (0 to 23). Default
#'   \code{c(11L, 12L, 13L, 14L, 15L, 16L)}.
#' @param night_hours Integer vector of nocturnal hours (0 to 23). Default
#'   \code{c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L)}.
#' @param seed Integer random seed for reproducibility. Default \code{7654321L}.
#'
#' @return An S3 object of class \code{"nm_met_error_spec"} (also inheriting
#'   \code{"nm_met_calibration_result"}) containing the calibrated data frame
#'   \code{df}, reliability ratios, out-of-fold RMSE/bias/correlation
#'   diagnostics, diurnal error variance estimates (\code{error_sd},
#'   \code{error_sd_day}, \code{error_sd_night},
#'   \code{diurnal_night_multiplier}), AR(1) error autocorrelation estimates
#'   (\code{error_autocorr}, \code{error_tau_hours}), a named \code{noise_sd}
#'   vector ready for \code{\link{nm_simex_deweather}}, and \code{warnings}.
#' @export
nm_calibrate_met_errors <- function(
    df,
    met_col = "blh",
    reference_col = NULL,
    reference_df = NULL,
    conditioning_cols = NULL,
    log_positive = TRUE,
    floor = 10.0,
    include_diurnal_seasonal = TRUE,
    model_type = "ridge",
    output_col = NULL,
    replace = FALSE,
    merge_tolerance_hours = 1.0,
    n_cv_splits = 5L,
    day_hours = c(11L, 12L, 13L, 14L, 15L, 16L),
    night_hours = c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L),
    seed = 7654321L) {
  if (!is.character(model_type) || length(model_type) != 1L ||
      !model_type %in% c("ridge", "lightgbm")) {
    nm_error_config(sprintf(
      "`model_type` must be 'ridge' or 'lightgbm', got '%s'.",
      paste(as.character(model_type), collapse = ", ")
    ))
  }
  floor <- as.numeric(floor)[1L]
  if (!is.finite(floor) || floor <= 0.0) {
    nm_error_config(sprintf("`floor` must be positive, got %s.", format(floor)))
  }
  merge_tolerance_hours <- as.numeric(merge_tolerance_hours)[1L]
  if (!is.finite(merge_tolerance_hours) || merge_tolerance_hours < 0.0) {
    nm_error_config("`merge_tolerance_hours` must be non-negative.")
  }

  work <- .nm_med_ensure_dated_frame(df)
  if (!is.character(met_col) || length(met_col) != 1L || !met_col %in% names(work)) {
    nm_error_data(sprintf("Column '%s' not found in DataFrame.", as.character(met_col)[1L]))
  }

  ref_col <- reference_col
  if (!is.null(reference_df)) {
    ref_frame <- .nm_med_ensure_dated_frame(reference_df)
    if (is.null(ref_col)) {
      cand <- setdiff(names(ref_frame), "date")
      if (length(cand) != 1L) {
        nm_error_config(
          "`reference_col` is required when `reference_df` has multiple non-date columns."
        )
      }
      ref_col <- cand[1L]
    }
    if (!ref_col %in% names(ref_frame)) {
      nm_error_data(sprintf("Reference column '%s' not found in `reference_df`.", ref_col))
    }
    ref_vals <- .nm_med_as_numeric(ref_frame[[ref_col]])
    keep_r <- is.finite(ref_vals) & !is.na(ref_frame$date)
    ref_dates <- ref_frame$date[keep_r]
    ref_vals <- ref_vals[keep_r]
    ord_r <- order(as.numeric(as.POSIXct(ref_dates, tz = "UTC")), method = "radix")
    ref_series <- .nm_eiv_merge_asof_nearest(
      work$date,
      ref_dates[ord_r],
      ref_vals[ord_r],
      tol_sec = merge_tolerance_hours * 3600.0
    )
  } else {
    if (is.null(ref_col)) {
      nm_error_config("Provide `reference_col` (and optionally `reference_df`).")
    }
    if (!ref_col %in% names(work)) {
      nm_error_data(sprintf("Reference column '%s' not found in DataFrame.", ref_col))
    }
    ref_series <- .nm_med_as_numeric(work[[ref_col]])
  }

  cond_list <- character(0)
  if (!is.null(conditioning_cols) && length(conditioning_cols) > 0L) {
    cond_list <- unique(as.character(conditioning_cols))
    cond_list <- cond_list[cond_list %in% names(work) & !(cond_list %in% c(met_col, ref_col))]
  }

  m_obs <- .nm_med_as_numeric(work[[met_col]])
  feat <- .nm_eiv_build_calibration_features(
    work,
    met_col = met_col,
    conditioning_cols = cond_list,
    log_positive = isTRUE(log_positive),
    floor = floor,
    include_diurnal_seasonal = isTRUE(include_diurnal_seasonal)
  )
  X_all <- feat$X

  val_mask <- is.finite(m_obs) & is.finite(ref_series)
  if (isTRUE(log_positive)) {
    val_mask <- val_mask & (m_obs > 0.0) & (ref_series > 0.0)
  }
  n_val <- as.integer(sum(val_mask))
  if (n_val < 15L) {
    nm_error_data(sprintf(
      "Need at least 15 matched finite validation rows for calibration, got %d.",
      n_val
    ))
  }

  X_val <- X_all[val_mask, , drop = FALSE]
  y_val_phys <- ref_series[val_mask]
  m_val_phys <- m_obs[val_mask]
  y_val_t <- if (isTRUE(log_positive)) log(pmax(y_val_phys, floor)) else y_val_phys

  oof_phys <- rep(NA_real_, n_val)
  for (fld in .nm_eiv_blocked_folds(n_val, as.integer(n_cv_splits), 5L)) {
    if (length(fld$tr) >= 5L) {
      fit_f <- .nm_eiv_fit_pred_tabular(
        X_val[fld$tr, , drop = FALSE],
        y_val_t[fld$tr],
        X_val[fld$te, , drop = FALSE],
        model_type = model_type,
        seed = seed,
        leaf_floor = 5L,
        leaf_div = 15L
      )
      if (isTRUE(log_positive)) {
        smear_f <- mean(exp(pmax(-5.0, pmin(5.0, y_val_t[fld$tr] - fit_f$pred_tr))))
        oof_phys[fld$te] <- pmax(floor, smear_f * exp(fit_f$pred_te))
      } else {
        oof_phys[fld$te] <- fit_f$pred_te
      }
    }
  }

  fit_full <- .nm_eiv_fit_pred_tabular(
    X_val,
    y_val_t,
    X_all,
    model_type = model_type,
    seed = seed,
    leaf_floor = 5L,
    leaf_div = 15L
  )
  if (isTRUE(log_positive)) {
    smearing <- as.numeric(mean(exp(pmax(-5.0, pmin(5.0, y_val_t - fit_full$pred_tr)))))
    cal_all <- ifelse(is.finite(m_obs), pmax(floor, smearing * exp(fit_full$pred_te)), NA_real_)
  } else {
    smearing <- 1.0
    cal_all <- ifelse(is.finite(m_obs), fit_full$pred_te, NA_real_)
  }

  val_dates <- work$date[val_mask]
  masks <- .nm_eiv_day_night_masks(lubridate::hour(val_dates), day_hours, night_hours)
  is_day <- masks$is_day
  is_night <- masks$is_night

  m_rel <- if (isTRUE(log_positive)) log(pmax(m_val_phys, floor)) else m_val_phys
  rel_all <- .nm_eiv_reliability_ratio(m_rel, y_val_t)
  rel_day <- .nm_eiv_reliability_ratio(m_rel[is_day], y_val_t[is_day])
  rel_night <- .nm_eiv_reliability_ratio(m_rel[is_night], y_val_t[is_night])

  # Collocated error structure on working scale (log for multiplicative, raw for additive).
  err_t <- m_rel - y_val_t
  error_sd <- .nm_med_pop_sd(err_t)
  error_sd_day <- if (sum(is_day) >= 3L) .nm_med_pop_sd(err_t[is_day]) else NA_real_
  error_sd_night <- if (sum(is_night) >= 3L) .nm_med_pop_sd(err_t[is_night]) else NA_real_
  diurnal_mult <- if (is.finite(error_sd_day) && error_sd_day > 1e-12 &&
                      is.finite(error_sd_night)) {
    as.numeric(error_sd_night / error_sd_day)
  } else {
    NA_real_
  }
  ar1_info <- .nm_eiv_lag1_autocorr(err_t, dates = val_dates)
  noise_mode <- if (isTRUE(log_positive)) "multiplicative" else "additive"

  st_b <- .nm_eiv_err_stats(m_val_phys, y_val_phys)
  st_a <- .nm_eiv_err_stats(oof_phys, y_val_phys)
  st_db <- .nm_eiv_err_stats(m_val_phys[is_day], y_val_phys[is_day])
  st_da <- .nm_eiv_err_stats(oof_phys[is_day], y_val_phys[is_day])
  st_nb <- .nm_eiv_err_stats(m_val_phys[is_night], y_val_phys[is_night])
  st_na <- .nm_eiv_err_stats(oof_phys[is_night], y_val_phys[is_night])

  wr <- .nm_eiv_write_calibrated_col(
    work,
    src_col = met_col,
    values = cal_all,
    replace = isTRUE(replace),
    output_col = output_col,
    suffix = "calibrated"
  )

  warn_list <- character(0)
  if (is.finite(rel_night) && rel_night < 0.65) {
    warn_list <- c(warn_list, sprintf(
      "Low nocturnal reliability ratio (lambda_night=%.2f < 0.65): uncalibrated nocturnal observations suffer severe EIV attenuation.",
      rel_night
    ))
  }
  if (is.finite(st_a$rmse) && is.finite(st_b$rmse) && st_a$rmse > st_b$rmse * 1.05) {
    warn_list <- c(warn_list, sprintf(
      "Out-of-fold RMSE did not improve after calibration (%.4g -> %.4g); check validation alignment or add stability conditioning covariates.",
      st_b$rmse, st_a$rmse
    ))
  }

  structure(
    list(
      df = wr$df,
      met_col = as.character(met_col),
      reference_col = as.character(ref_col),
      output_col = wr$output_col,
      conditioning_cols = cond_list,
      model_type = model_type,
      log_positive = isTRUE(log_positive),
      noise_mode = noise_mode,
      n_validation = n_val,
      reliability_overall = rel_all,
      reliability_day = rel_day,
      reliability_night = rel_night,
      error_sd = error_sd,
      error_sd_day = error_sd_day,
      error_sd_night = error_sd_night,
      diurnal_night_multiplier = diurnal_mult,
      error_autocorr = ar1_info$rho,
      error_tau_hours = ar1_info$tau_hours,
      noise_sd = stats::setNames(error_sd, as.character(met_col)),
      bias_before = st_b$bias,
      bias_after = st_a$bias,
      rmse_before = st_b$rmse,
      rmse_after = st_a$rmse,
      corr_before = st_b$corr,
      corr_after = st_a$corr,
      day_rmse_before = st_db$rmse,
      day_rmse_after = st_da$rmse,
      night_rmse_before = st_nb$rmse,
      night_rmse_after = st_na$rmse,
      night_bias_before = st_nb$bias,
      night_bias_after = st_na$bias,
      smearing_factor = smearing,
      warnings = warn_list
    ),
    class = c("nm_met_error_spec", "nm_met_calibration_result")
  )
}

#' Print a Meteorological Error Calibration Specification
#'
#' @param x An \code{nm_met_error_spec} object returned by
#'   \code{\link{nm_calibrate_met_errors}}.
#' @param ... Ignored.
#'
#' @return Invisibly returns \code{x}.
#' @export
print.nm_met_error_spec <- function(x, ...) {
  lines <- c(
    sprintf(
      "Meteorological Regression Calibration (%s -> %s, n_val=%d, model=%s, mode=%s)",
      x$met_col, x$output_col, as.integer(x$n_validation), x$model_type, x$noise_mode
    ),
    sprintf(
      "  Reliability ratio lambda: overall=%s, day=%s, night=%s",
      .nm_eiv_fmt_num(x$reliability_overall),
      .nm_eiv_fmt_num(x$reliability_day),
      .nm_eiv_fmt_num(x$reliability_night)
    ),
    sprintf(
      "  Error SD (scale)        : overall=%s, day=%s, night=%s (AR1 rho=%s)",
      .nm_eiv_fmt_num(x$error_sd),
      .nm_eiv_fmt_num(x$error_sd_day),
      .nm_eiv_fmt_num(x$error_sd_night),
      .nm_eiv_fmt_num(x$error_autocorr)
    ),
    sprintf(
      "  Overall OOF RMSE        : %s -> %s (corr %s -> %s)",
      .nm_eiv_fmt_num(x$rmse_before),
      .nm_eiv_fmt_num(x$rmse_after),
      .nm_eiv_fmt_num(x$corr_before),
      .nm_eiv_fmt_num(x$corr_after)
    ),
    sprintf(
      "  Overall bias (obs-ref)  : %s -> %s",
      .nm_eiv_fmt_signed(x$bias_before),
      .nm_eiv_fmt_signed(x$bias_after)
    ),
    sprintf(
      "  Daytime OOF RMSE        : %s -> %s",
      .nm_eiv_fmt_num(x$day_rmse_before),
      .nm_eiv_fmt_num(x$day_rmse_after)
    ),
    sprintf(
      "  Nocturnal OOF RMSE      : %s -> %s (bias %s -> %s)",
      .nm_eiv_fmt_num(x$night_rmse_before),
      .nm_eiv_fmt_num(x$night_rmse_after),
      .nm_eiv_fmt_signed(x$night_bias_before),
      .nm_eiv_fmt_signed(x$night_bias_after)
    )
  )
  if (length(x$warnings) > 0L) {
    lines <- c(lines, paste0("  Warnings: ", paste(x$warnings, collapse = "; ")))
  }
  cat(paste(lines, collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' Summarise a Meteorological Error Calibration Specification
#'
#' @param object An \code{nm_met_error_spec} object.
#' @param ... Ignored.
#'
#' @return A one-row data frame of scalar calibration and error-structure metrics.
#' @export
summary.nm_met_error_spec <- function(object, ...) {
  data.frame(
    met_col = as.character(object$met_col),
    reference_col = as.character(object$reference_col),
    output_col = as.character(object$output_col),
    model_type = as.character(object$model_type),
    noise_mode = as.character(object$noise_mode),
    log_positive = isTRUE(object$log_positive),
    n_validation = as.integer(object$n_validation),
    reliability_overall = .nm_eiv_or_na(object$reliability_overall),
    reliability_day = .nm_eiv_or_na(object$reliability_day),
    reliability_night = .nm_eiv_or_na(object$reliability_night),
    error_sd = .nm_eiv_or_na(object$error_sd),
    error_sd_day = .nm_eiv_or_na(object$error_sd_day),
    error_sd_night = .nm_eiv_or_na(object$error_sd_night),
    diurnal_night_multiplier = .nm_eiv_or_na(object$diurnal_night_multiplier),
    error_autocorr = .nm_eiv_or_na(object$error_autocorr),
    error_tau_hours = .nm_eiv_or_na(object$error_tau_hours),
    bias_before = .nm_eiv_or_na(object$bias_before),
    bias_after = .nm_eiv_or_na(object$bias_after),
    rmse_before = .nm_eiv_or_na(object$rmse_before),
    rmse_after = .nm_eiv_or_na(object$rmse_after),
    corr_before = .nm_eiv_or_na(object$corr_before),
    corr_after = .nm_eiv_or_na(object$corr_after),
    day_rmse_before = .nm_eiv_or_na(object$day_rmse_before),
    day_rmse_after = .nm_eiv_or_na(object$day_rmse_after),
    night_rmse_before = .nm_eiv_or_na(object$night_rmse_before),
    night_rmse_after = .nm_eiv_or_na(object$night_rmse_after),
    night_bias_before = .nm_eiv_or_na(object$night_bias_before),
    night_bias_after = .nm_eiv_or_na(object$night_bias_after),
    smearing_factor = .nm_eiv_or_na(object$smearing_factor),
    n_warnings = as.integer(length(object$warnings)),
    stringsAsFactors = FALSE
  )
}

#' Extract the Calibrated Data Frame from a Meteorological Error Specification
#'
#' @param x An \code{nm_met_error_spec} object.
#' @param row.names Optional row names passed to the returned data frame.
#' @param optional Ignored (included for generic compatibility).
#' @param ... Ignored.
#'
#' @return A data frame containing the calibrated meteorological series.
#' @export
as.data.frame.nm_met_error_spec <- function(x, row.names = NULL, optional = FALSE, ...) {
  out <- x$df
  if (!is.null(row.names)) row.names(out) <- row.names
  out
}

# ---------------------------------------------------------------------------
# 2. Model-agnostic SIMEX EIV Debiasing (with AR(1)/OU correlated errors)
# ---------------------------------------------------------------------------

#' Simulation-Extrapolation (SIMEX) EIV Debiasing for Meteorological Normalisation
#'
#' Model-agnostic Simulation-Extrapolation (SIMEX) estimator that corrects
#' errors-in-variables (EIV) attenuation in deweathered air-quality time series
#' and trends. Supports multiplicative or additive measurement errors, diurnal
#' noise inflation multipliers, AR(1) or Ornstein-Uhlenbeck (OU) autocorrelated
#' pseudo-errors, multi-reanalysis ensemble noise estimation, and linear,
#' quadratic, or Cook-Stefanski rational extrapolation.
#'
#' @param df A data frame with a \code{"date"} column, \code{target}, and
#'   \code{covariates}.
#' @param target Character. Target pollutant column name. Default \code{"value"}.
#' @param covariates Character vector of predictor column names.
#' @param noise_sd Optional named numeric vector (or named list, or
#'   \code{\link{nm_calibrate_met_errors}} result) giving the measurement-error
#'   standard deviation for one or more noisy covariates (log-SD when
#'   \code{noise_mode = "multiplicative"}, native-unit SD when
#'   \code{noise_mode = "additive"}).
#' @param reanalysis_cols Optional named list mapping noisy covariate names to
#'   character vectors of two or more replicate reanalysis columns used to
#'   estimate measurement-error SD automatically from ensemble spread.
#' @param noise_mode Character. \code{"multiplicative"} (default) or
#'   \code{"additive"}.
#' @param diurnal_night_multiplier Positive numeric multiplier inflating
#'   pseudo-error SD during \code{night_hours} relative to other hours (RMS-
#'   normalised across the record). Default \code{1.0}.
#' @param night_hours Integer vector of nocturnal hours (0 to 23). Default
#'   \code{c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L)}.
#' @param error_autocorr Numeric lag-1 autocorrelation in the half-open interval
#'   0 to 1 for AR(1) pseudo-errors. Default \code{0.0}.
#' @param error_tau_hours Optional positive numeric e-folding persistence scale
#'   (in hours) for continuous-time OU pseudo-errors. Overrides
#'   \code{error_autocorr} when supplied. Default \code{NULL}.
#' @param lambdas Numeric vector of non-negative variance-inflation multipliers
#'   containing \code{0} and at least two positive values. Default
#'   \code{c(0.0, 0.5, 1.0, 1.5, 2.0)}.
#' @param n_sim Integer number of antithetic Monte Carlo replicates per positive
#'   lambda (rounded up to an even number of antithetic pairs). Default
#'   \code{8L}.
#' @param extrapolant Character. Extrapolation curve to \code{lambda = -1}:
#'   \code{"quadratic"} (default), \code{"rational"} (Cook-Stefanski rational
#'   via \code{\link[stats]{optim}}), or \code{"linear"}.
#' @param trend_estimator Character. Annual trend estimator applied to each
#'   deweathered replicate: \code{"theil_sen"} (default) or \code{"ols"}.
#' @param method Character. Built-in deweathering engine when
#'   \code{deweather_fn} is \code{NULL}: \code{"world_model"} (default, fast
#'   exact quadrature via \code{\link{nm_fit_world_model}} and
#'   \code{\link{nm_wm_normalise}}), \code{"standard"}
#'   (\code{\link{nm_build_model}} + \code{\link{nm_normalise}}), or
#'   \code{"dml"} (\code{\link{nm_dml_normalise}}).
#' @param backend Character. ML backend for \code{method = "standard"} or
#'   \code{"dml"}. Default \code{"lightgbm"}.
#' @param model_config Optional named list of configuration overrides for the
#'   chosen \code{method}.
#' @param n_samples Integer Monte Carlo sample size for \code{method = "standard"}
#'   or \code{"dml"}. Default \code{100L}.
#' @param log_transform Logical. Apply log1p transform in \code{method = "standard"}
#'   or \code{"dml"}. Default \code{FALSE}.
#' @param paired Logical or character pairing specification forwarded to the
#'   deweathering engine. Default \code{FALSE}.
#' @param deweather_fn Optional custom deweathering function
#'   \code{function(df_in)} returning either a numeric vector aligned with
#'   \code{df_in} or a data frame containing a \code{"normalised"} column (and
#'   optionally \code{"date"}).
#' @param seed Integer random seed for local RNG isolation via
#'   \code{.nm_with_local_seed()}. Default \code{7654321L}.
#' @param n_cores Optional integer thread count forwarded to \code{"standard"}
#'   or \code{"dml"}. Default \code{NULL}.
#'
#' @return An S3 object of class \code{"nm_simex_result"} containing \code{df}
#'   (\code{date}, \code{observed}, \code{naive_normalised}, \code{normalised},
#'   \code{simex_correction}), \code{curve} (per-lambda trend/SE/WRF data frame),
#'   naive and SIMEX-debiased annual trends, SE, attenuation ratio, weather
#'   removal fraction (\code{wrf_naive}, \code{wrf_simex}), autocorrelation
#'   metadata, and \code{warnings}.
#' @export
nm_simex_deweather <- function(
    df,
    target = "value",
    covariates,
    noise_sd = NULL,
    reanalysis_cols = NULL,
    noise_mode = "multiplicative",
    diurnal_night_multiplier = 1.0,
    night_hours = c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L),
    error_autocorr = 0.0,
    error_tau_hours = NULL,
    lambdas = c(0.0, 0.5, 1.0, 1.5, 2.0),
    n_sim = 8L,
    extrapolant = "quadratic",
    trend_estimator = "theil_sen",
    method = "world_model",
    backend = "lightgbm",
    model_config = NULL,
    n_samples = 100L,
    log_transform = FALSE,
    paired = FALSE,
    deweather_fn = NULL,
    seed = 7654321L,
    n_cores = NULL) {
  if (!is.character(noise_mode) || length(noise_mode) != 1L ||
      !noise_mode %in% c("multiplicative", "additive")) {
    nm_error_config(sprintf(
      "`noise_mode` must be 'multiplicative' or 'additive', got '%s'.",
      paste(as.character(noise_mode), collapse = ", ")
    ))
  }
  if (!is.character(extrapolant) || length(extrapolant) != 1L ||
      !extrapolant %in% c("quadratic", "rational", "linear")) {
    nm_error_config(sprintf(
      "`extrapolant` must be 'quadratic', 'rational', or 'linear', got '%s'.",
      paste(as.character(extrapolant), collapse = ", ")
    ))
  }
  if (!is.character(trend_estimator) || length(trend_estimator) != 1L ||
      !trend_estimator %in% c("theil_sen", "ols")) {
    nm_error_config(sprintf(
      "`trend_estimator` must be 'theil_sen' or 'ols', got '%s'.",
      paste(as.character(trend_estimator), collapse = ", ")
    ))
  }
  if (!is.character(method) || length(method) != 1L ||
      !method %in% c("world_model", "standard", "dml")) {
    nm_error_config(sprintf(
      "`method` must be 'world_model', 'standard', or 'dml', got '%s'.",
      paste(as.character(method), collapse = ", ")
    ))
  }
  diurnal_night_multiplier <- as.numeric(diurnal_night_multiplier)[1L]
  if (!is.finite(diurnal_night_multiplier) || diurnal_night_multiplier <= 0.0) {
    nm_error_config("`diurnal_night_multiplier` must be positive.")
  }
  error_autocorr <- as.numeric(error_autocorr)[1L]
  if (!is.finite(error_autocorr) || error_autocorr < 0.0 || error_autocorr >= 1.0) {
    nm_error_config(sprintf(
      "`error_autocorr` must lie in [0.0, 1.0), got %s.",
      format(error_autocorr)
    ))
  }
  if (!is.null(error_tau_hours)) {
    error_tau_hours <- as.numeric(error_tau_hours)[1L]
    if (!is.finite(error_tau_hours) || error_tau_hours <= 0.0) {
      nm_error_config(sprintf(
        "`error_tau_hours` must be positive, got %s.",
        format(error_tau_hours)
      ))
    }
  }

  work <- .nm_med_ensure_dated_frame(df)
  if (!is.character(target) || length(target) != 1L || !target %in% names(work)) {
    nm_error_data(sprintf("Target column '%s' not found.", as.character(target)[1L]))
  }
  if (missing(covariates) || is.null(covariates) || length(covariates) == 0L) {
    nm_error_config("`covariates` must be a non-empty character vector.")
  }
  cov_list <- unique(as.character(covariates))
  missing_cov <- cov_list[!cov_list %in% names(work) &
                            !vapply(cov_list, .nm_is_time_feature, logical(1))]
  if (length(missing_cov) > 0L) {
    nm_error_data(sprintf(
      "Missing covariate columns: %s.",
      paste(missing_cov, collapse = ", ")
    ))
  }

  # Resolve noise_sd from named numeric vector, named list, or nm_met_error_spec.
  resolved_sd <- numeric(0)
  if (inherits(noise_sd, "nm_met_error_spec")) {
    noise_sd <- noise_sd$noise_sd
  }
  if (!is.null(noise_sd) && length(noise_sd) > 0L) {
    nsd_names <- names(noise_sd)
    if (is.null(nsd_names) || any(!nzchar(nsd_names))) {
      nm_error_config("`noise_sd` must be a named numeric vector or named list.")
    }
    for (k in nsd_names) {
      if (!k %in% names(work)) {
        nm_error_data(sprintf("Noisy covariate '%s' not found in DataFrame.", k))
      }
      v <- as.numeric(noise_sd[[k]])[1L]
      if (!is.finite(v) || v < 0.0) {
        nm_error_config(sprintf("`noise_sd[['%s']]` must be non-negative, got %s.", k, format(v)))
      }
      if (v > 0.0) {
        resolved_sd[k] <- v
      }
    }
  }
  if (!is.null(reanalysis_cols) && length(reanalysis_cols) > 0L) {
    rc_names <- names(reanalysis_cols)
    if (is.null(rc_names) || any(!nzchar(rc_names))) {
      nm_error_config("`reanalysis_cols` must be a named list mapping covariates to column vectors.")
    }
    for (v_name in rc_names) {
      if (!v_name %in% names(work)) {
        nm_error_data(sprintf("Target noisy column '%s' not found in DataFrame.", v_name))
      }
      if (!v_name %in% names(resolved_sd)) {
        est_sd <- .nm_eiv_estimate_ensemble_noise_sd(
          work, reanalysis_cols[[v_name]], noise_mode = noise_mode
        )
        if (is.finite(est_sd) && est_sd > 0.0) {
          resolved_sd[v_name] <- est_sd
        }
      }
    }
  }
  if (length(resolved_sd) == 0L) {
    nm_error_config(
      "Provide positive `noise_sd` or `reanalysis_cols` for at least one covariate."
    )
  }

  lam_arr <- sort(unique(as.numeric(lambdas)))
  if (length(lam_arr) < 3L || !is.finite(lam_arr[1L]) || lam_arr[1L] != 0.0 || any(lam_arr < 0.0)) {
    nm_error_config(
      "`lambdas` must include 0.0 and at least two positive values (e.g. c(0.0, 0.5, 1.0, 1.5, 2.0))."
    )
  }
  n_pairs <- max(1L, as.integer((as.integer(n_sim) + 1L) %/% 2L))
  n_sim_eff <- 2L * n_pairs

  dates <- work$date
  n_rows <- nrow(work)
  y_obs <- .nm_med_as_numeric(work[[target]])
  met_only <- cov_list[!vapply(cov_list, .nm_is_time_feature, logical(1)) &
                         cov_list %in% names(work)]
  X_met_obs <- if (length(met_only) > 0L) {
    do.call(cbind, lapply(met_only, function(c_name) .nm_med_as_numeric(work[[c_name]])))
  } else {
    matrix(numeric(0), nrow = n_rows, ncol = 0L)
  }
  ok_met <- if (length(met_only) > 0L) {
    (rowSums(!is.finite(X_met_obs)) == 0L) & is.finite(y_obs)
  } else {
    rep(FALSE, n_rows)
  }
  r2_obs <- if (sum(ok_met) >= 20L) {
    .nm_med_oof_linear_r2(X_met_obs[ok_met, , drop = FALSE], y_obs[ok_met])
  } else {
    NA_real_
  }

  night_set <- unique(as.integer(night_hours) %% 24L)
  raw_mult <- ifelse(as.integer(lubridate::hour(dates)) %in% night_set,
                     diurnal_night_multiplier, 1.0)
  diurnal_scale <- raw_mult / max(sqrt(mean(raw_mult * raw_mult)), 1e-12)

  align_series <- function(res_df, col_name) {
    if (nrow(res_df) == n_rows && "date" %in% names(res_df)) {
      t_ref <- as.numeric(as.POSIXct(dates, tz = "UTC"))
      t_res <- as.numeric(as.POSIXct(res_df$date, tz = "UTC"))
      if (all(t_ref == t_res)) {
        return(.nm_med_as_numeric(res_df[[col_name]]))
      }
    }
    if ("date" %in% names(res_df)) {
      idx <- match(
        as.numeric(as.POSIXct(dates, tz = "UTC")),
        as.numeric(as.POSIXct(res_df$date, tz = "UTC"))
      )
      return(.nm_med_as_numeric(res_df[[col_name]][idx]))
    }
    .nm_med_as_numeric(res_df[[col_name]])
  }

  paired_on <- !(is.null(paired) || identical(paired, FALSE))
  paired_arg <- if (paired_on) paired else FALSE

  run_one <- function(df_in, rep_seed) {
    if (!is.null(deweather_fn)) {
      s <- deweather_fn(df_in)
      if (is.data.frame(s)) {
        col_pick <- if ("normalised" %in% names(s)) {
          "normalised"
        } else {
          cand <- setdiff(names(s), "date")
          if (length(cand) > 0L) cand[1L] else names(s)[1L]
        }
        return(align_series(s, col_pick))
      }
      if (is.list(s) && !is.null(s$normalised) && is.data.frame(s$normalised)) {
        col_pick <- if ("normalised" %in% names(s$normalised)) "normalised" else names(s$normalised)[1L]
        return(align_series(s$normalised, col_pick))
      }
      return(.nm_med_as_numeric(s))
    }

    if (identical(method, "world_model")) {
      wm_cfg <- list(seed = as.integer(rep_seed), ar_persistence = FALSE)
      if (!is.null(model_config) && is.list(model_config)) {
        wm_cfg <- utils::modifyList(wm_cfg, model_config, keep.null = TRUE)
      }
      wm <- nm_fit_world_model(df_in, target_cols = target, met_cols = met_only, config = wm_cfg)
      wm_norm <- nm_wm_normalise(
        wm, df_in, paired = isTRUE(paired_on), method = "auto", seed = as.integer(rep_seed)
      )
      nf <- nm_to_normet_frame(wm_norm, species = target)
      return(align_series(nf, "normalised"))
    }

    if (identical(method, "dml")) {
      res_dml <- nm_dml_normalise(
        df = df_in,
        target = target,
        covariates = cov_list,
        variables_resample = met_only,
        backend = backend,
        model_config = model_config,
        paired = paired_arg,
        n_samples = as.integer(n_samples),
        log_transform = isTRUE(log_transform),
        method = "auto",
        seed = as.integer(rep_seed),
        n_cores = n_cores,
        verbose = FALSE
      )$normalised
      res_dml <- as.data.frame(res_dml, stringsAsFactors = FALSE)
      col_pick <- if (paired_on && "paired" %in% names(res_dml)) "paired" else "normalised"
      return(align_series(res_dml, col_pick))
    }

    # method == "standard"
    work_std <- as.data.frame(df_in, stringsAsFactors = FALSE)
    if (!all(c("date_unix", "day_julian", "weekday", "hour") %in% names(work_std))) {
      dt_tmp <- data.table::copy(data.table::as.data.table(work_std))
      work_std <- as.data.frame(nm_add_date_variables(dt_tmp), stringsAsFactors = FALSE)
    }
    full_covs <- unique(c(
      intersect(c("date_unix", "day_julian", "weekday", "hour"), names(work_std)),
      cov_list
    ))
    built <- nm_build_model(
      df = work_std,
      target = target,
      backend = backend,
      covariates = full_covs,
      model_config = model_config,
      seed = as.integer(rep_seed),
      n_cores = n_cores,
      verbose = FALSE,
      log_transform = isTRUE(log_transform)
    )
    proc <- nm_process_date(work_std, verbose = FALSE)
    raw_y_std <- .nm_med_as_numeric(proc[[target]])
    proc[["value"]] <- if (isTRUE(log_transform)) log1p(pmax(raw_y_std, 0.0)) else raw_y_std
    res_std <- as.data.frame(nm_normalise(
      df = proc,
      model = built$model,
      resample_vars = met_only,
      n_samples = as.integer(n_samples),
      log_transform = isTRUE(log_transform),
      paired = paired_arg,
      method = "auto",
      seed = as.integer(rep_seed),
      n_cores = n_cores,
      verbose = FALSE
    ), stringsAsFactors = FALSE)
    col_pick <- if (paired_on && "paired" %in% names(res_std)) "paired" else "normalised"
    align_series(res_std, col_pick)
  }

  wrf_of <- function(y_norm) {
    if (!is.finite(r2_obs) || r2_obs <= 1e-6 || length(met_only) == 0L) {
      return(NA_real_)
    }
    ok_n <- ok_met & is.finite(y_norm)
    if (sum(ok_n) < 20L) return(NA_real_)
    r2_n <- .nm_med_oof_linear_r2(X_met_obs[ok_n, , drop = FALSE], y_norm[ok_n])
    if (is.finite(r2_n)) as.numeric(1.0 - r2_n / r2_obs) else NA_real_
  }

  noisy_vars <- names(resolved_sd)
  base_vals <- stats::setNames(
    lapply(noisy_vars, function(v) .nm_med_as_numeric(work[[v]])),
    noisy_vars
  )
  dt_hours <- c(NA_real_, diff(as.numeric(as.POSIXct(dates, tz = "UTC"))) / 3600.0)
  use_ar1 <- !is.null(error_tau_hours) || error_autocorr > 0.0

  # Pre-draw all unit pseudo-errors under a salted local seed so caller RNG is
  # untouched and draws cannot collide with a caller's data-generation seed.
  n_lam <- length(lam_arr)
  sim_seed <- as.integer(((abs(as.numeric(seed)) + 1.0) * 1000003.0 + 7919.0) %% 2147483647.0)
  if (!is.finite(sim_seed) || sim_seed == 0L) sim_seed <- 7919L
  all_z_draws <- .nm_with_local_seed(sim_seed, function() {
    out_z <- vector("list", n_lam)
    for (idx_l in seq_len(n_lam)) {
      if (lam_arr[idx_l] == 0.0) next
      pair_list <- vector("list", n_pairs)
      for (p_i in seq_len(n_pairs)) {
        nv_list <- stats::setNames(vector("list", length(noisy_vars)), noisy_vars)
        for (nv in noisy_vars) {
          nv_list[[nv]] <- if (use_ar1) {
            .nm_eiv_generate_unit_ar1_noise(
              n_rows,
              dt_hours = dt_hours,
              error_autocorr = error_autocorr,
              error_tau_hours = error_tau_hours
            )
          } else {
            stats::rnorm(n_rows)
          }
        }
        pair_list[[p_i]] <- nv_list
      }
      out_z[[idx_l]] <- pair_list
    }
    out_z
  })

  mean_series_by_lam <- vector("list", n_lam)
  slopes_mean <- rep(NA_real_, n_lam)
  slopes_se <- rep(0.0, n_lam)
  wrf_mean <- rep(NA_real_, n_lam)
  curve_n_sim <- integer(n_lam)

  for (idx_l in seq_len(n_lam)) {
    lam <- lam_arr[idx_l]
    if (lam == 0.0) {
      y_base <- run_one(work, as.integer(seed))
      s0 <- .nm_eiv_trend_slope_per_year(y_base, dates = dates, estimator = trend_estimator)
      w0 <- wrf_of(y_base)
      mean_series_by_lam[[idx_l]] <- y_base
      slopes_mean[idx_l] <- s0
      slopes_se[idx_l] <- 0.0
      wrf_mean[idx_l] <- w0
      curve_n_sim[idx_l] <- 1L
      next
    }

    sqrt_lam <- sqrt(lam)
    rep_slopes <- numeric(n_sim_eff)
    rep_wrfs <- numeric(n_sim_eff)
    acc_s <- numeric(n_rows)
    acc_c <- numeric(n_rows)
    rep_pos <- 0L

    for (p_i in seq_len(n_pairs)) {
      z_draws <- all_z_draws[[idx_l]][[p_i]]
      signs <- c(1.0, -1.0)
      for (sign_i in seq_along(signs)) {
        sgn <- signs[sign_i]
        rep_pos <- rep_pos + 1L
        df_pert <- work
        for (nv in noisy_vars) {
          step <- sgn * sqrt_lam * resolved_sd[[nv]] * diurnal_scale * z_draws[[nv]]
          df_pert[[nv]] <- if (identical(noise_mode, "multiplicative")) {
            pmax(base_vals[[nv]], 1e-6) * exp(pmax(-4.0, pmin(4.0, step)))
          } else {
            base_vals[[nv]] + step
          }
        }
        rep_seed <- as.integer(seed) + 1000L * (idx_l - 1L) + 2L * (p_i - 1L) + sign_i
        y_rep <- run_one(df_pert, rep_seed)
        fin_r <- is.finite(y_rep)
        acc_s[fin_r] <- acc_s[fin_r] + y_rep[fin_r]
        acc_c[fin_r] <- acc_c[fin_r] + 1.0
        rep_slopes[rep_pos] <- .nm_eiv_trend_slope_per_year(
          y_rep, dates = dates, estimator = trend_estimator
        )
        rep_wrfs[rep_pos] <- wrf_of(y_rep)
      }
    }

    mean_series_by_lam[[idx_l]] <- ifelse(acc_c > 0.0, acc_s / pmax(acc_c, 1.0), NA_real_)
    sl_fin <- rep_slopes[is.finite(rep_slopes)]
    wrf_fin <- rep_wrfs[is.finite(rep_wrfs)]
    slopes_mean[idx_l] <- if (length(sl_fin) > 0L) mean(sl_fin) else NA_real_
    slopes_se[idx_l] <- if (length(sl_fin) >= 2L) {
      stats::sd(sl_fin) / sqrt(length(sl_fin))
    } else {
      0.0
    }
    wrf_mean[idx_l] <- if (length(wrf_fin) > 0L) mean(wrf_fin) else NA_real_
    curve_n_sim[idx_l] <- n_sim_eff
  }

  curve_df <- data.frame(
    lambda = lam_arr,
    n_sim = curve_n_sim,
    trend_per_year = slopes_mean,
    trend_se = slopes_se,
    wrf = wrf_mean,
    stringsAsFactors = FALSE
  )

  deg <- if (extrapolant %in% c("quadratic", "rational") && n_lam >= 4L) 2L else 1L
  w_quad <- .nm_eiv_poly_extrapolate_weights(lam_arr, deg)
  w_lin <- .nm_eiv_poly_extrapolate_weights(lam_arr, 1L)

  trend_naive <- as.numeric(slopes_mean[1L])
  trend_lin <- as.numeric(sum(w_lin * slopes_mean))
  if (identical(extrapolant, "rational")) {
    rat <- .nm_eiv_rational_extrapolate(lam_arr, slopes_mean, slopes_se)
    trend_simex <- rat$theta
    trend_se <- rat$se
    used_extrap <- if (isTRUE(rat$used_rational)) {
      "rational"
    } else if (deg == 2L) {
      "quadratic"
    } else {
      "linear"
    }
  } else {
    trend_simex <- as.numeric(sum(w_quad * slopes_mean))
    trend_se <- as.numeric(sqrt(sum((w_quad * slopes_se)^2)))
    used_extrap <- if (deg == 2L) "quadratic" else "linear"
  }

  trend_corr <- as.numeric(trend_simex - trend_naive)
  att_ratio <- if (is.finite(trend_simex) && abs(trend_simex) > 1e-12) {
    as.numeric(trend_naive / trend_simex)
  } else {
    NA_real_
  }
  wrf_naive <- as.numeric(wrf_mean[1L])
  wrf_simex <- if (all(is.finite(wrf_mean))) {
    max(-1.0, min(1.0, as.numeric(sum(w_quad * wrf_mean))))
  } else {
    NA_real_
  }

  series_mat <- do.call(rbind, mean_series_by_lam)
  y_simex <- as.numeric(w_quad %*% series_mat)
  y_obs_fin <- y_obs[is.finite(y_obs)]
  if (length(y_obs_fin) > 0L && all(y_obs_fin >= 0.0)) {
    y_simex <- ifelse(is.finite(y_simex), pmax(0.0, y_simex), NA_real_)
  }
  naive_series <- mean_series_by_lam[[1L]]
  out_df <- data.frame(
    date = dates,
    observed = y_obs,
    naive_normalised = naive_series,
    normalised = y_simex,
    simex_correction = y_simex - naive_series,
    stringsAsFactors = FALSE
  )

  warn_list <- character(0)
  if (is.finite(trend_corr) && is.finite(trend_naive) &&
      abs(trend_corr) > 0.25 * max(abs(trend_naive), 1e-6)) {
    warn_list <- c(warn_list, sprintf(
      "Substantial EIV trend correction (%+.4g/yr vs naive %+.4g/yr): measurement error noticeably biases the naive trend.",
      trend_corr, trend_naive
    ))
  }
  if (deg == 2L && is.finite(trend_simex) && is.finite(trend_lin) &&
      abs(trend_simex - trend_lin) > max(0.5 * abs(trend_corr), 2.0 * max(trend_se, 1e-6))) {
    warn_list <- c(
      warn_list,
      "Quadratic and linear SIMEX extrapolants diverge noticeably; verify `noise_sd` or increase `n_sim`."
    )
  }

  structure(
    list(
      df = out_df,
      curve = curve_df,
      noisy_vars = noisy_vars,
      noise_sd = resolved_sd,
      noise_mode = noise_mode,
      extrapolant = used_extrap,
      trend_estimator = trend_estimator,
      trend_naive_per_year = trend_naive,
      trend_simex_per_year = trend_simex,
      trend_simex_linear_per_year = trend_lin,
      trend_simex_se_per_year = trend_se,
      trend_correction_per_year = trend_corr,
      attenuation_ratio = att_ratio,
      wrf_naive = wrf_naive,
      wrf_simex = wrf_simex,
      error_autocorr = error_autocorr,
      error_tau_hours = if (is.null(error_tau_hours)) NA_real_ else as.numeric(error_tau_hours),
      warnings = warn_list
    ),
    class = "nm_simex_result"
  )
}

#' Print a SIMEX Deweathering Result
#'
#' @param x An \code{nm_simex_result} object returned by
#'   \code{\link{nm_simex_deweather}}.
#' @param ... Ignored.
#'
#' @return Invisibly returns \code{x}.
#' @export
print.nm_simex_result <- function(x, ...) {
  noise_desc <- paste(
    sprintf("%s=%.4g", names(x$noise_sd), as.numeric(x$noise_sd)),
    collapse = ", "
  )
  lines <- c(
    sprintf(
      "SIMEX EIV Debiasing (mode=%s, extrapolant=%s, trend=%s)",
      x$noise_mode, x$extrapolant, x$trend_estimator
    ),
    sprintf("  Perturbed covariates    : %s", noise_desc),
    sprintf("  Naive trend             : %s /yr", .nm_eiv_fmt_signed(x$trend_naive_per_year)),
    sprintf(
      "  SIMEX-debiased trend    : %s +/- %s /yr (linear extrapolant: %s /yr)",
      .nm_eiv_fmt_signed(x$trend_simex_per_year),
      .nm_eiv_fmt_num(x$trend_simex_se_per_year),
      .nm_eiv_fmt_signed(x$trend_simex_linear_per_year)
    ),
    sprintf(
      "  EIV bias correction     : %s /yr (attenuation ratio=%s)",
      .nm_eiv_fmt_signed(x$trend_correction_per_year),
      .nm_eiv_fmt_num(x$attenuation_ratio)
    ),
    sprintf(
      "  Weather removal (WRF)   : naive=%s%% -> SIMEX=%s%%",
      if (is.finite(x$wrf_naive)) sprintf("%.1f", 100.0 * x$wrf_naive) else "NA",
      if (is.finite(x$wrf_simex)) sprintf("%.1f", 100.0 * x$wrf_simex) else "NA"
    )
  )
  if (length(x$warnings) > 0L) {
    lines <- c(lines, paste0("  Warnings: ", paste(x$warnings, collapse = "; ")))
  }
  cat(paste(lines, collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' Summarise a SIMEX Deweathering Result
#'
#' @param object An \code{nm_simex_result} object.
#' @param ... Ignored.
#'
#' @return A one-row data frame containing scalar SIMEX trend, attenuation, and
#'   weather-removal metrics.
#' @export
summary.nm_simex_result <- function(object, ...) {
  data.frame(
    n_obs = as.integer(nrow(object$df)),
    noisy_vars = paste(object$noisy_vars, collapse = ","),
    noise_mode = as.character(object$noise_mode),
    extrapolant = as.character(object$extrapolant),
    trend_estimator = as.character(object$trend_estimator),
    trend_naive_per_year = .nm_eiv_or_na(object$trend_naive_per_year),
    trend_simex_per_year = .nm_eiv_or_na(object$trend_simex_per_year),
    trend_simex_linear_per_year = .nm_eiv_or_na(object$trend_simex_linear_per_year),
    trend_simex_se_per_year = .nm_eiv_or_na(object$trend_simex_se_per_year),
    trend_correction_per_year = .nm_eiv_or_na(object$trend_correction_per_year),
    attenuation_ratio = .nm_eiv_or_na(object$attenuation_ratio),
    wrf_naive = .nm_eiv_or_na(object$wrf_naive),
    wrf_simex = .nm_eiv_or_na(object$wrf_simex),
    error_autocorr = .nm_eiv_or_na(object$error_autocorr),
    error_tau_hours = .nm_eiv_or_na(object$error_tau_hours),
    n_warnings = as.integer(length(object$warnings)),
    stringsAsFactors = FALSE
  )
}

#' Extract a Data Frame from a SIMEX Deweathering Result
#'
#' @param x An \code{nm_simex_result} object.
#' @param row.names Optional row names passed to the returned data frame.
#' @param optional Ignored (included for generic compatibility).
#' @param compact Logical. If \code{TRUE}, return only \code{date},
#'   \code{observed}, \code{normalised}, and \code{naive_normalised}. Default
#'   \code{FALSE} returns all columns of \code{x$df}.
#' @param ... Ignored.
#'
#' @return A data frame.
#' @export
as.data.frame.nm_simex_result <- function(x, row.names = NULL, optional = FALSE,
                                          compact = FALSE, ...) {
  out <- if (isTRUE(compact)) {
    x$df[, c("date", "observed", "normalised", "naive_normalised"), drop = FALSE]
  } else {
    x$df
  }
  if (!is.null(row.names)) row.names(out) <- row.names
  out
}

# ---------------------------------------------------------------------------
# 3. Zero-external-data Diurnal Well-Mixed Layer EIV Leakage Audit
# ---------------------------------------------------------------------------

#' Audit Diurnal and Nocturnal Boundary-Layer EIV Leakage
#'
#' Diagnoses nocturnal boundary-layer errors-in-variables (EIV) attenuation in
#' a deweathered series without external radiosonde observations by comparing
#' afternoon well-mixed anchor hours against nocturnal stable boundary-layer
#' hours, regressing deweathered anomalies on surface stability proxies from
#' \code{\link{nm_add_met_physics_features}(..., include_stability = TRUE)}, and
#' testing daily night-minus-day drift using Andrews-bandwidth HAC inference.
#' On undated inputs (providing an \code{"hour"} column without a time axis),
#' annual per-year trends are reported as \code{NA_real_} rather than per-step
#' slopes.
#'
#' @param df_norm A data frame containing \code{normalised_col} and either a
#'   \code{"date"} column (standard dated workflow) or an \code{"hour"} column
#'   (undated fallback where annual trends are \code{NA_real_}).
#' @param df_met Optional meteorological data frame aligned with \code{df_norm}
#'   (defaults to \code{df_norm}).
#' @param normalised_col Character. Name of the deweathered series column in
#'   \code{df_norm}. Default \code{"normalised"}.
#' @param observed_col Character. Name of the observed series column in
#'   \code{df_norm}. Default \code{"observed"}.
#' @param stability_proxy_cols Optional character vector of stability-proxy
#'   column names to evaluate for leakage. Defaults to standard atmospheric
#'   stability proxies present in \code{df_met}.
#' @param blh_col Character. Boundary-layer height column name. Default
#'   \code{"blh"}.
#' @param ws_col Character. Wind-speed column name. Default \code{"ws"}.
#' @param temp_col Character. Near-surface temperature column name. Default
#'   \code{"t2m"}.
#' @param day_hours Integer vector of afternoon well-mixed anchor hours
#'   (0 to 23). Default \code{c(13L, 14L, 15L, 16L)}.
#' @param night_hours Integer vector of nocturnal hours (0 to 23). Default
#'   \code{c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L)}.
#'
#' @return An S3 object of class \code{"nm_diurnal_eiv_audit"} containing
#'   sample counts, annual trend comparisons (or \code{NA_real_} if undated),
#'   daytime and nocturnal stability-proxy leakage R-squared, daily
#'   stagnation-divergence correlation, \code{proxy_correlations},
#'   \code{daily_divergence}, \code{severity} (\code{"low"}, \code{"moderate"},
#'   or \code{"high"}), and \code{warnings}.
#' @export
nm_audit_diurnal_eiv <- function(
    df_norm,
    df_met = NULL,
    normalised_col = "normalised",
    observed_col = "observed",
    stability_proxy_cols = NULL,
    blh_col = "blh",
    ws_col = "ws",
    temp_col = "t2m",
    day_hours = c(13L, 14L, 15L, 16L),
    night_hours = c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L)) {
  if (!is.data.frame(df_norm) || nrow(df_norm) == 0L) {
    nm_error_data("Input `df_norm` must be a non-empty data frame.")
  }
  if (!normalised_col %in% names(df_norm)) {
    nm_error_data(sprintf("Column '%s' not found in `df_norm`.", normalised_col))
  }

  has_date <- ("date" %in% names(df_norm)) || inherits(row.names(df_norm), "POSIXct")
  met_src <- if (is.null(df_met)) df_norm else df_met
  if (!is.data.frame(met_src) || nrow(met_src) == 0L) {
    nm_error_data("Input `df_met` must be a non-empty data frame.")
  }

  agg_by_date <- function(d) {
    t_key <- as.numeric(as.POSIXct(d$date, tz = "UTC"))
    if (!anyDuplicated(t_key)) return(d)
    u_keys <- unique(t_key)
    num_cols <- setdiff(names(d), "date")
    num_cols <- num_cols[vapply(num_cols, function(c_name) is.numeric(d[[c_name]]), logical(1))]
    out_list <- list(date = as.POSIXct(u_keys, origin = "1970-01-01", tz = "UTC"))
    grp <- match(t_key, u_keys)
    for (c_name in num_cols) {
      vals <- .nm_med_as_numeric(d[[c_name]])
      sums <- rowsum(ifelse(is.finite(vals), vals, 0.0), grp, reorder = FALSE)[, 1L]
      cnts <- rowsum(as.numeric(is.finite(vals)), grp, reorder = FALSE)[, 1L]
      out_list[[c_name]] <- ifelse(cnts > 0.0, sums / cnts, NA_real_)
    }
    as.data.frame(out_list, stringsAsFactors = FALSE)
  }

  if (has_date) {
    norm_f <- agg_by_date(.nm_med_ensure_dated_frame(df_norm))
    met_f <- agg_by_date(.nm_med_ensure_dated_frame(met_src))
    t_norm <- as.numeric(as.POSIXct(norm_f$date, tz = "UTC"))
    t_met <- as.numeric(as.POSIXct(met_f$date, tz = "UTC"))
    common_t <- intersect(t_norm, t_met)
    if (length(common_t) < 48L) {
      nm_error_data(sprintf(
        "Need at least 48 aligned hourly timestamps for diurnal EIV audit, got %d.",
        length(common_t)
      ))
    }
    common_t <- sort(common_t)
    norm_al <- norm_f[match(common_t, t_norm), , drop = FALSE]
    met_al <- met_f[match(common_t, t_met), , drop = FALSE]
    row.names(norm_al) <- NULL
    row.names(met_al) <- NULL
    is_dated <- TRUE
  } else {
    if (!"hour" %in% names(df_norm) && !"hour" %in% names(met_src)) {
      nm_error_data("Input DataFrame must contain a 'date' column (or an 'hour' column for undated audit).")
    }
    if (nrow(df_norm) != nrow(met_src)) {
      nm_error_data("Undated `df_norm` and `df_met` must have the same number of rows.")
    }
    if (nrow(df_norm) < 48L) {
      nm_error_data(sprintf(
        "Need at least 48 hourly rows for diurnal EIV audit, got %d.",
        nrow(df_norm)
      ))
    }
    norm_al <- as.data.frame(df_norm, stringsAsFactors = FALSE)
    met_al <- as.data.frame(met_src, stringsAsFactors = FALSE)
    is_dated <- FALSE
  }

  met_al <- .nm_eiv_enrich_stability_proxies(
    met_al, ws_col = ws_col, blh_col = blh_col, temp_col = temp_col
  )

  y_norm <- .nm_med_as_numeric(norm_al[[normalised_col]])
  if ("factual" %in% names(norm_al) && observed_col %in% names(norm_al)) {
    y_obs <- .nm_med_as_numeric(norm_al[[observed_col]])
    y_fact <- .nm_med_as_numeric(norm_al[["factual"]])
    leak_target <- ifelse(is.finite(y_obs) & is.finite(y_fact), y_obs - y_fact, y_norm)
  } else {
    leak_target <- y_norm
  }

  ok_y <- is.finite(y_norm)
  norm_al <- norm_al[ok_y, , drop = FALSE]
  met_al <- met_al[ok_y, , drop = FALSE]
  y_norm <- y_norm[ok_y]
  leak_target <- leak_target[ok_y]

  dates <- if (is_dated) norm_al$date else NULL
  hours_v <- if (is_dated) {
    as.numeric(lubridate::hour(dates))
  } else if ("hour" %in% names(norm_al)) {
    .nm_med_as_numeric(norm_al[["hour"]])
  } else {
    .nm_med_as_numeric(met_al[["hour"]])
  }

  masks <- .nm_eiv_day_night_masks(hours_v, day_hours, night_hours)
  is_day <- masks$is_day
  is_night <- masks$is_night
  n_day <- as.integer(sum(is_day))
  n_night <- as.integer(sum(is_night))
  if (n_day < 15L || n_night < 15L) {
    nm_error_data(sprintf(
      "Need at least 15 daytime (%d) and 15 nocturnal (%d) observations.",
      n_day, n_night
    ))
  }

  if (is_dated) {
    trend_full <- .nm_eiv_trend_slope_per_year(y_norm, dates = dates, estimator = "theil_sen")
    trend_day <- .nm_eiv_trend_slope_per_year(
      y_norm[is_day], dates = dates[is_day], estimator = "theil_sen"
    )
    trend_night <- .nm_eiv_trend_slope_per_year(
      y_norm[is_night], dates = dates[is_night], estimator = "theil_sen"
    )

    tz <- attr(dates, "tzone")
    if (length(tz) == 0L || !nzchar(tz[1L])) tz <- "UTC"
    day_keys <- as.Date(dates, tz = tz)

    daily_agg <- function(vals, keys, fun_name = "mean") {
      ok <- is.finite(vals) & !is.na(keys)
      if (!any(ok)) {
        return(data.frame(date = as.Date(character(0)), val = numeric(0)))
      }
      sp <- split(vals[ok], keys[ok])
      agg_v <- vapply(
        sp,
        function(v) if (identical(fun_name, "max")) max(v) else mean(v),
        numeric(1)
      )
      data.frame(
        date = as.Date(names(agg_v)),
        val = as.numeric(agg_v),
        stringsAsFactors = FALSE
      )
    }

    d_day <- daily_agg(y_norm[is_day], day_keys[is_day], "mean")
    d_night <- daily_agg(y_norm[is_night], day_keys[is_night], "mean")
    common_days <- sort(as.Date(intersect(as.character(d_day$date), as.character(d_night$date))))
    if (length(common_days) > 0L) {
      dm <- d_day$val[match(common_days, d_day$date)]
      nm_v <- d_night$val[match(common_days, d_night$date)]
      daily_df <- data.frame(
        date = common_days,
        day_mean = dm,
        night_mean = nm_v,
        night_minus_day = nm_v - dm,
        stringsAsFactors = FALSE
      )
    } else {
      daily_df <- data.frame(
        date = as.Date(character(0)),
        day_mean = numeric(0),
        night_mean = numeric(0),
        night_minus_day = numeric(0),
        stringsAsFactors = FALSE
      )
    }

    if (nrow(daily_df) >= 15L) {
      nw <- nm_newey_west_se_slope(daily_df$night_minus_day, bandwidth = "andrews")
      day_diffs <- diff(as.numeric(daily_df$date))
      med_step <- if (length(day_diffs) > 0L) stats::median(day_diffs) else 1.0
      scale_yr <- 365.25 / max(med_step, 1e-6)
      diff_trend_yr <- as.numeric(nw$slope * scale_yr)
      diff_se_yr <- as.numeric(nw$se * scale_yr)
      diff_p <- if (is.finite(diff_se_yr) && diff_se_yr > 1e-12) {
        as.numeric(2.0 * stats::pnorm(-abs(diff_trend_yr / diff_se_yr)))
      } else {
        NA_real_
      }
    } else {
      diff_trend_yr <- if (is.finite(trend_night) && is.finite(trend_day)) {
        as.numeric(trend_night - trend_day)
      } else {
        NA_real_
      }
      diff_se_yr <- NA_real_
      diff_p <- NA_real_
    }
  } else {
    trend_full <- NA_real_
    trend_day <- NA_real_
    trend_night <- NA_real_
    diff_trend_yr <- NA_real_
    diff_se_yr <- NA_real_
    diff_p <- NA_real_
    daily_df <- data.frame(
      date = as.Date(character(0)),
      day_mean = numeric(0),
      night_mean = numeric(0),
      night_minus_day = numeric(0),
      stringsAsFactors = FALSE
    )
  }

  preferred <- c(
    "dtheta_dz",
    "bulk_richardson",
    "radiative_cooling_flux",
    "shear_stability_proxy",
    "nocturnal_cooling_rate",
    "diurnal_temp_range",
    ws_col,
    blh_col
  )
  cand_cols <- if (!is.null(stability_proxy_cols)) as.character(stability_proxy_cols) else preferred
  proxy_cols <- unique(cand_cols[
    cand_cols %in% names(met_al) &
      vapply(cand_cols, function(c_name) {
        c_name %in% names(met_al) && is.numeric(met_al[[c_name]])
      }, logical(1))
  ])

  day_r2 <- NA_real_
  night_r2 <- NA_real_
  corr_proxy <- character(0)
  corr_day <- numeric(0)
  corr_night <- numeric(0)
  corr_excess <- numeric(0)

  if (length(proxy_cols) > 0L) {
    Xp_raw <- do.call(cbind, lapply(proxy_cols, function(c_name) .nm_med_as_numeric(met_al[[c_name]])))
    Xp_mat <- Xp_raw
    for (j in seq_len(ncol(Xp_mat))) {
      fin <- Xp_mat[is.finite(Xp_mat[, j]), j]
      mu_j <- if (length(fin) > 0L) mean(fin) else 0.0
      bad <- !is.finite(Xp_mat[, j])
      if (any(bad)) Xp_mat[bad, j] <- mu_j
    }
    day_r2 <- .nm_med_oof_linear_r2(Xp_mat[is_day, , drop = FALSE], leak_target[is_day])
    night_r2 <- .nm_med_oof_linear_r2(Xp_mat[is_night, , drop = FALSE], leak_target[is_night])

    for (j in seq_along(proxy_cols)) {
      xv <- Xp_raw[, j]
      ok_d <- is_day & is.finite(xv) & is.finite(leak_target)
      ok_n <- is_night & is.finite(xv) & is.finite(leak_target)
      r_d <- if (sum(ok_d) >= 10L && .nm_med_pop_sd(xv[ok_d]) > 1e-12) {
        .nm_eiv_spearman(xv[ok_d], leak_target[ok_d])$r
      } else {
        NA_real_
      }
      r_n <- if (sum(ok_n) >= 10L && .nm_med_pop_sd(xv[ok_n]) > 1e-12) {
        .nm_eiv_spearman(xv[ok_n], leak_target[ok_n])$r
      } else {
        NA_real_
      }
      corr_proxy <- c(corr_proxy, proxy_cols[j])
      corr_day <- c(corr_day, r_d)
      corr_night <- c(corr_night, r_n)
      corr_excess <- c(
        corr_excess,
        if (is.finite(r_d) && is.finite(r_n)) abs(r_n) - abs(r_d) else NA_real_
      )
    }
  }
  proxy_corr_df <- data.frame(
    proxy = corr_proxy,
    spearman_day = corr_day,
    spearman_night = corr_night,
    abs_excess_night = corr_excess,
    stringsAsFactors = FALSE
  )

  leak_ratio <- if (is.finite(day_r2) && is.finite(night_r2)) {
    as.numeric(night_r2 / max(day_r2, 1e-4))
  } else {
    NA_real_
  }

  stag_r <- NA_real_
  stag_p <- NA_real_
  if (is_dated && nrow(daily_df) > 0L) {
    stag_specs <- list(
      list(col = ws_col, mask = is_night, agg = "mean", sgn = -1.0),
      list(col = "diurnal_temp_range", mask = rep(TRUE, nrow(met_al)), agg = "max", sgn = 1.0),
      if ("dtheta_dz" %in% names(met_al)) {
        list(col = "dtheta_dz", mask = is_night, agg = "mean", sgn = 1.0)
      } else {
        list(col = blh_col, mask = is_night, agg = "mean", sgn = -1.0)
      }
    )
    comp_mat <- list()
    for (sp in stag_specs) {
      if (!is.null(sp$col) && sp$col %in% names(met_al)) {
        ser_df <- daily_agg(
          .nm_med_as_numeric(met_al[[sp$col]][sp$mask]),
          day_keys[sp$mask],
          sp$agg
        )
        if (nrow(ser_df) >= 2L) {
          sd_s <- stats::sd(ser_df$val)
          if (is.finite(sd_s) && sd_s > 1e-12) {
            z_vals <- sp$sgn * (ser_df$val - mean(ser_df$val)) / sd_s
            aligned <- z_vals[match(daily_df$date, ser_df$date)]
            comp_mat[[length(comp_mat) + 1L]] <- aligned
          }
        }
      }
    }
    if (length(comp_mat) > 0L) {
      cm <- do.call(cbind, comp_mat)
      stag_idx <- rowMeans(cm, na.rm = TRUE)
      stag_idx[!is.finite(stag_idx)] <- NA_real_
      daily_df$nocturnal_stagnation_index <- stag_idx
      ok_pair <- is.finite(daily_df$night_minus_day) & is.finite(stag_idx)
      if (sum(ok_pair) >= 12L && stats::sd(stag_idx[ok_pair]) > 1e-12) {
        sp_res <- .nm_eiv_spearman(stag_idx[ok_pair], daily_df$night_minus_day[ok_pair])
        stag_r <- sp_res$r
        stag_p <- sp_res$p
      }
    }
  }

  sig_drift <- isTRUE(is.finite(diff_p) && diff_p < 0.05)
  sig_stag <- isTRUE(is.finite(stag_p) && stag_p < 0.05 && abs(stag_r) >= 0.20)
  high_night_leak <- isTRUE(
    is.finite(night_r2) &&
      night_r2 >= 0.12 &&
      (!is.finite(day_r2) || night_r2 >= day_r2 + 0.06)
  )
  mod_night_leak <- isTRUE(
    is.finite(night_r2) &&
      night_r2 >= 0.06 &&
      (!is.finite(day_r2) || night_r2 >= day_r2 + 0.03)
  )
  n_flags <- as.integer(sig_drift) + as.integer(sig_stag) + as.integer(high_night_leak)
  severity <- if (n_flags >= 2L || (high_night_leak && is.finite(stag_r) && abs(stag_r) >= 0.30)) {
    "high"
  } else if (n_flags == 1L || mod_night_leak) {
    "moderate"
  } else {
    "low"
  }

  warn_list <- character(0)
  if (sig_drift) {
    warn_list <- c(warn_list, sprintf(
      "Significant night-day deweathered trend divergence (%+.4g/yr, p=%.4g): cross-check headline trend against afternoon well-mixed anchor (%+.4g/yr).",
      diff_trend_yr, diff_p, trend_day
    ))
  }
  if (high_night_leak || mod_night_leak) {
    warn_list <- c(warn_list, sprintf(
      "Elevated nocturnal stability-proxy leakage (night R^2=%.1f%% vs day R^2=%.1f%%): reanalysis nocturnal BLH likely suffers EIV attenuation.",
      100.0 * night_r2, 100.0 * day_r2
    ))
  }
  if (sig_stag) {
    warn_list <- c(warn_list, sprintf(
      "Daily night-day deweathered anomaly correlates with nocturnal stagnation (Spearman r=%+.2f, p=%.4g): add independent stability proxies (include_stability=TRUE), run nm_calibrate_met_errors(), or debias with nm_simex_deweather().",
      stag_r, stag_p
    ))
  }

  structure(
    list(
      n_obs = as.integer(length(y_norm)),
      n_day = n_day,
      n_night = n_night,
      day_hours = masks$day_hours,
      night_hours = masks$night_hours,
      trend_full_per_year = trend_full,
      trend_day_anchor_per_year = trend_day,
      trend_night_per_year = trend_night,
      trend_night_minus_day_per_year = diff_trend_yr,
      trend_diff_se_per_year = diff_se_yr,
      trend_diff_p_value = diff_p,
      day_proxy_leakage_r2 = day_r2,
      night_proxy_leakage_r2 = night_r2,
      leakage_ratio_night_over_day = leak_ratio,
      stagnation_divergence_spearman = stag_r,
      stagnation_divergence_p_value = stag_p,
      proxy_correlations = proxy_corr_df,
      daily_divergence = daily_df,
      severity = severity,
      warnings = warn_list
    ),
    class = "nm_diurnal_eiv_audit"
  )
}

#' Print a Diurnal EIV Leakage Audit
#'
#' @param x An \code{nm_diurnal_eiv_audit} object returned by
#'   \code{\link{nm_audit_diurnal_eiv}}.
#' @param ... Ignored.
#'
#' @return Invisibly returns \code{x}.
#' @export
print.nm_diurnal_eiv_audit <- function(x, ...) {
  lines <- c(
    sprintf(
      "Diurnal Well-Mixed Layer EIV Audit (n=%d, day=%d, night=%d)",
      as.integer(x$n_obs), as.integer(x$n_day), as.integer(x$n_night)
    ),
    sprintf(
      "  Trends (Theil-Sen)      : full=%s/yr, afternoon anchor=%s/yr, night=%s/yr",
      .nm_eiv_fmt_signed(x$trend_full_per_year),
      .nm_eiv_fmt_signed(x$trend_day_anchor_per_year),
      .nm_eiv_fmt_signed(x$trend_night_per_year)
    ),
    sprintf(
      "  Paired night-day drift  : %s +/- %s /yr (p=%s)",
      .nm_eiv_fmt_signed(x$trend_night_minus_day_per_year),
      .nm_eiv_fmt_num(x$trend_diff_se_per_year),
      .nm_eiv_fmt_num(x$trend_diff_p_value)
    ),
    sprintf(
      "  Stability-proxy R^2 leak: day=%s%% vs. night=%s%% (ratio=%sx)",
      if (is.finite(x$day_proxy_leakage_r2)) sprintf("%.1f", 100.0 * x$day_proxy_leakage_r2) else "NA",
      if (is.finite(x$night_proxy_leakage_r2)) sprintf("%.1f", 100.0 * x$night_proxy_leakage_r2) else "NA",
      if (is.finite(x$leakage_ratio_night_over_day)) sprintf("%.2f", x$leakage_ratio_night_over_day) else "NA"
    ),
    sprintf(
      "  Stagnation-divergence r : %s (p=%s)",
      if (is.finite(x$stagnation_divergence_spearman)) sprintf("%+.3f", x$stagnation_divergence_spearman) else "NA",
      .nm_eiv_fmt_num(x$stagnation_divergence_p_value)
    ),
    sprintf("  EIV leakage severity    : %s", toupper(as.character(x$severity)))
  )
  if (length(x$warnings) > 0L) {
    lines <- c(lines, paste0("  Warnings: ", paste(x$warnings, collapse = "; ")))
  }
  cat(paste(lines, collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' Summarise a Diurnal EIV Leakage Audit
#'
#' @param object An \code{nm_diurnal_eiv_audit} object.
#' @param ... Ignored.
#'
#' @return A one-row data frame containing all scalar diurnal EIV audit metrics
#'   and the \code{severity} verdict.
#' @export
summary.nm_diurnal_eiv_audit <- function(object, ...) {
  data.frame(
    n_obs = as.integer(object$n_obs),
    n_day = as.integer(object$n_day),
    n_night = as.integer(object$n_night),
    trend_full_per_year = .nm_eiv_or_na(object$trend_full_per_year),
    trend_day_anchor_per_year = .nm_eiv_or_na(object$trend_day_anchor_per_year),
    trend_night_per_year = .nm_eiv_or_na(object$trend_night_per_year),
    trend_night_minus_day_per_year = .nm_eiv_or_na(object$trend_night_minus_day_per_year),
    trend_diff_se_per_year = .nm_eiv_or_na(object$trend_diff_se_per_year),
    trend_diff_p_value = .nm_eiv_or_na(object$trend_diff_p_value),
    day_proxy_leakage_r2 = .nm_eiv_or_na(object$day_proxy_leakage_r2),
    night_proxy_leakage_r2 = .nm_eiv_or_na(object$night_proxy_leakage_r2),
    leakage_ratio_night_over_day = .nm_eiv_or_na(object$leakage_ratio_night_over_day),
    stagnation_divergence_spearman = .nm_eiv_or_na(object$stagnation_divergence_spearman),
    stagnation_divergence_p_value = .nm_eiv_or_na(object$stagnation_divergence_p_value),
    severity = as.character(object$severity),
    n_warnings = as.integer(length(object$warnings)),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------------
# 4. Zero-sonde Latent Multi-Proxy BLH State-Space Fusion (RTS Kalman)
# ---------------------------------------------------------------------------

#' Fuse Latent Boundary-Layer Height via 1-D Rauch-Tung-Striebel Kalman Smoother
#'
#' Combines cross-fitted BLH-independent surface stability proxies with a pure
#' base-R 1-D Rauch-Tung-Striebel (RTS) Kalman smoother on log-BLH innovations
#' to suppress classical nocturnal reanalysis BLH measurement error without
#' requiring external radiosonde observations.
#'
#' @param df A data frame containing a \code{"date"} column, \code{blh_col}, and
#'   surface meteorological or stability proxy columns.
#' @param blh_col Character. Name of the noisy boundary-layer height column.
#'   Default \code{"blh"}.
#' @param proxy_cols Optional character vector of BLH-independent numeric proxy
#'   column names. Must not contain \code{blh_col}, \code{"ventilation_coef"},
#'   or \code{"mechanical_mixing_scale"}. When \code{NULL}, available stability
#'   and surface meteorological proxies are automatically selected after
#'   enrichment via \code{\link{nm_add_met_physics_features}(..., include_stability = TRUE)}.
#' @param ws_col Character. Wind-speed column name. Default \code{"ws"}.
#' @param temp_col Character. Temperature column name. Default \code{"t2m"}.
#' @param floor Positive numeric floor (in metres) applied to log-BLH transforms
#'   and fused BLH output. Default \code{10.0}.
#' @param model_type Character. Proxy regression model: \code{"ridge"} (default)
#'   or \code{"lightgbm"} (requires optional \pkg{lightgbm}).
#' @param n_cv_splits Integer number of blocked CV folds for out-of-fold proxy
#'   predictions. Default \code{5L}.
#' @param kalman_tau_hours Non-negative numeric AR(1)/OU correlation timescale
#'   (in hours) for latent log-BLH innovations. Default \code{4.0}.
#' @param day_noise_fraction Numeric fraction strictly between 0 and 1
#'   attributing daytime innovation variance to observation noise. Default
#'   \code{0.15}.
#' @param night_noise_ratio Optional numeric ratio (\code{>= 1.0}) specifying
#'   nocturnal-to-daytime observation noise variance ratio. When \code{NULL}
#'   (default), estimated empirically from nocturnal vs. daytime residual
#'   variance.
#' @param day_hours Integer vector of daytime hours (0 to 23). Default
#'   \code{c(13L, 14L, 15L, 16L)}.
#' @param night_hours Integer vector of nocturnal hours (0 to 23). Default
#'   \code{c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L)}.
#' @param output_col Optional character name for the fused BLH column when
#'   \code{replace = FALSE}. Defaults to \code{paste0(blh_col, "_latent")}.
#' @param replace Logical. If \code{TRUE}, replace \code{blh_col} in-place and
#'   store the original in \code{paste0(blh_col, "_raw")}. Default \code{FALSE}.
#' @param seed Integer random seed for reproducibility. Default \code{7654321L}.
#'
#' @return An S3 object of class \code{"nm_latent_blh_result"} containing
#'   \code{df} (with fused BLH, proxy IV prediction \code{<blh_col>_proxy_iv},
#'   and posterior log-SD \code{<blh_col>_latent_sd}), proxy R-squared,
#'   estimated daytime/nocturnal/signal SDs, mean Kalman gains, and
#'   \code{warnings}.
#' @export
nm_fuse_latent_blh <- function(
    df,
    blh_col = "blh",
    proxy_cols = NULL,
    ws_col = "ws",
    temp_col = "t2m",
    floor = 10.0,
    model_type = "ridge",
    n_cv_splits = 5L,
    kalman_tau_hours = 4.0,
    day_noise_fraction = 0.15,
    night_noise_ratio = NULL,
    day_hours = c(13L, 14L, 15L, 16L),
    night_hours = c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L),
    output_col = NULL,
    replace = FALSE,
    seed = 7654321L) {
  if (!is.character(model_type) || length(model_type) != 1L ||
      !model_type %in% c("ridge", "lightgbm")) {
    nm_error_config(sprintf(
      "`model_type` must be 'ridge' or 'lightgbm', got '%s'.",
      paste(as.character(model_type), collapse = ", ")
    ))
  }
  floor <- as.numeric(floor)[1L]
  if (!is.finite(floor) || floor <= 0.0) {
    nm_error_config(sprintf("`floor` must be positive, got %s.", format(floor)))
  }
  day_noise_fraction <- as.numeric(day_noise_fraction)[1L]
  if (!is.finite(day_noise_fraction) || day_noise_fraction <= 0.0 || day_noise_fraction >= 1.0) {
    nm_error_config(sprintf(
      "`day_noise_fraction` must lie strictly in (0, 1), got %s.",
      format(day_noise_fraction)
    ))
  }
  kalman_tau_hours <- as.numeric(kalman_tau_hours)[1L]
  if (!is.finite(kalman_tau_hours) || kalman_tau_hours < 0.0) {
    nm_error_config(sprintf(
      "`kalman_tau_hours` must be non-negative, got %s.",
      format(kalman_tau_hours)
    ))
  }
  if (!is.null(night_noise_ratio)) {
    night_noise_ratio <- as.numeric(night_noise_ratio)[1L]
    if (!is.finite(night_noise_ratio) || night_noise_ratio < 1.0) {
      nm_error_config(sprintf(
        "`night_noise_ratio` must be >= 1.0 when provided, got %s.",
        format(night_noise_ratio)
      ))
    }
  }

  work <- .nm_med_ensure_dated_frame(df)
  if (!is.character(blh_col) || length(blh_col) != 1L || !blh_col %in% names(work)) {
    nm_error_data(sprintf("BLH column '%s' not found in DataFrame.", as.character(blh_col)[1L]))
  }
  blh_dependent <- c(blh_col, "ventilation_coef", "mechanical_mixing_scale")
  work_feat <- if (is.null(proxy_cols)) {
    .nm_eiv_enrich_stability_proxies(work, ws_col = ws_col, blh_col = NULL, temp_col = temp_col)
  } else {
    as.data.frame(work, stringsAsFactors = FALSE)
  }

  if (!is.null(proxy_cols)) {
    p_in <- as.character(proxy_cols)
    bad <- intersect(p_in, blh_dependent)
    if (length(bad) > 0L) {
      nm_error_config(sprintf(
        "`proxy_cols` must be independent of `%s` to avoid EIV leakage; got %s.",
        blh_col, paste(bad, collapse = ", ")
      ))
    }
    use_proxies <- unique(p_in[
      p_in %in% names(work_feat) &
        vapply(p_in, function(c_name) {
          c_name %in% names(work_feat) && is.numeric(work_feat[[c_name]])
        }, logical(1))
    ])
  } else {
    preferred <- c(
      "dtheta_dz",
      "bulk_richardson",
      "radiative_cooling_flux",
      "shear_stability_proxy",
      "nocturnal_cooling_rate",
      "diurnal_temp_range",
      ws_col,
      temp_col,
      "temp",
      "rh",
      "RH",
      "ssrd",
      "u_star"
    )
    use_proxies <- unique(preferred[
      preferred %in% names(work_feat) &
        !(preferred %in% blh_dependent) &
        vapply(preferred, function(c_name) {
          c_name %in% names(work_feat) && is.numeric(work_feat[[c_name]])
        }, logical(1))
    ])
  }
  if (length(use_proxies) == 0L) {
    nm_error_data(
      "No BLH-independent numeric proxy columns found; supply `proxy_cols` or include surface meteorology."
    )
  }

  dates <- work_feat$date
  n_rows <- nrow(work_feat)
  blh_raw <- .nm_med_as_numeric(work_feat[[blh_col]])
  ok_y <- is.finite(blh_raw) & (blh_raw > 0.0)
  if (sum(ok_y) < 30L) {
    nm_error_data(sprintf(
      "Need at least 30 positive finite `%s` observations, got %d.",
      blh_col, as.integer(sum(ok_y))
    ))
  }
  y_log <- ifelse(ok_y, log(pmax(blh_raw, floor)), NA_real_)

  hours <- as.numeric(lubridate::hour(dates))
  doy <- as.numeric(lubridate::yday(dates))
  h_s <- sin(2.0 * pi * hours / 24.0)
  h_c <- cos(2.0 * pi * hours / 24.0)
  p_cols_list <- list(
    h_s,
    h_c,
    sin(4.0 * pi * hours / 24.0),
    cos(4.0 * pi * hours / 24.0),
    sin(2.0 * pi * doy / 365.25),
    cos(2.0 * pi * doy / 365.25)
  )
  for (c_name in use_proxies) {
    v <- .nm_med_as_numeric(work_feat[[c_name]])
    fin <- is.finite(v)
    mu <- if (any(fin)) mean(v[fin]) else 0.0
    sd_raw <- if (any(fin)) .nm_med_pop_sd(v[fin]) else 1.0
    denom <- if (is.finite(sd_raw) && sd_raw > 1e-12) sd_raw else 1.0
    z <- ifelse(fin, (v - mu) / denom, 0.0)
    p_cols_list <- c(p_cols_list, list(z, z * z, z * h_s, z * h_c))
  }
  X_proxy <- do.call(cbind, p_cols_list)

  valid_idx <- which(ok_y)
  x_phys <- rep(NA_real_, n_rows)
  for (fld in .nm_eiv_blocked_folds(length(valid_idx), as.integer(n_cv_splits), 10L)) {
    if (length(fld$tr) >= 10L) {
      tr_rows <- valid_idx[fld$tr]
      te_rows <- valid_idx[fld$te]
      x_phys[te_rows] <- .nm_eiv_fit_pred_tabular(
        X_proxy[tr_rows, , drop = FALSE],
        y_log[tr_rows],
        X_proxy[te_rows, , drop = FALSE],
        model_type = model_type,
        seed = seed,
        leaf_floor = 10L,
        leaf_div = 30L
      )$pred_te
    }
  }
  if (any(!is.finite(x_phys))) {
    p_all <- .nm_eiv_fit_pred_tabular(
      X_proxy[valid_idx, , drop = FALSE],
      y_log[valid_idx],
      X_proxy,
      model_type = model_type,
      seed = seed,
      leaf_floor = 10L,
      leaf_div = 30L
    )$pred_te
    x_phys <- ifelse(is.finite(x_phys), x_phys, p_all)
  }

  ok_oof <- ok_y & is.finite(x_phys)
  ss_res <- sum((y_log[ok_oof] - x_phys[ok_oof])^2)
  ss_tot <- sum((y_log[ok_oof] - mean(y_log[ok_oof]))^2)
  proxy_r2 <- max(0.0, 1.0 - ss_res / max(ss_tot, 1e-12))

  resid <- y_log - x_phys
  masks <- .nm_eiv_day_night_masks(hours, day_hours, night_hours)
  is_day <- masks$is_day
  is_night <- masks$is_night

  v_all <- .nm_med_pop_var(resid[ok_oof])
  r_d <- resid[ok_oof & is_day]
  r_n <- resid[ok_oof & is_night]
  v_day <- if (length(r_d) >= 10L) .nm_med_pop_var(r_d) else v_all
  v_night <- if (length(r_n) >= 10L) .nm_med_pop_var(r_n) else v_all

  f_day <- day_noise_fraction
  sig_var <- max((1.0 - f_day) * v_day, 1e-6)
  r_var_day <- max(f_day * v_day, 1e-6)
  r_var_night <- max(
    r_var_day,
    if (!is.null(night_noise_ratio)) night_noise_ratio * r_var_day else v_night - sig_var
  )
  obs_var <- ifelse(
    is_day,
    r_var_day,
    ifelse(is_night, r_var_night, sqrt(r_var_day * r_var_night))
  )
  dt_hours <- c(NA_real_, diff(as.numeric(as.POSIXct(dates, tz = "UTC"))) / 3600.0)

  kf <- .nm_eiv_rts_kalman_smooth_1d(
    r_obs = resid,
    dt_hours = dt_hours,
    obs_var = obs_var,
    signal_var = sig_var,
    tau_hours = kalman_tau_hours
  )
  a_smooth <- kf$a_smooth
  p_smooth <- kf$p_smooth
  gains <- kf$gains

  blh_fused <- pmax(floor, exp(pmax(-2.0, pmin(10.0, x_phys + a_smooth + 0.5 * p_smooth))))
  wr <- .nm_eiv_write_calibrated_col(
    work,
    src_col = blh_col,
    values = blh_fused,
    replace = isTRUE(replace),
    output_col = output_col,
    suffix = "latent"
  )
  out_df <- wr$df
  iv_col <- paste0(blh_col, "_proxy_iv")
  sd_col <- paste0(blh_col, "_latent_sd")
  out_df[[iv_col]] <- pmax(floor, exp(pmax(-2.0, pmin(10.0, x_phys))))
  out_df[[sd_col]] <- sqrt(pmax(p_smooth, 0.0))

  k_day <- if (any(ok_oof & is_day)) mean(gains[ok_oof & is_day]) else mean(gains)
  k_night <- if (any(ok_oof & is_night)) mean(gains[ok_oof & is_night]) else mean(gains)

  warn_list <- character(0)
  if (is.finite(proxy_r2) && proxy_r2 < 0.25) {
    warn_list <- c(warn_list, sprintf(
      "Weak stability-proxy R^2 (%.1f%%): add upper-air dtheta_dz, bulk_richardson, or radiative_cooling_flux to sharpen latent BLH estimation.",
      100.0 * proxy_r2
    ))
  }
  if (r_var_night <= r_var_day * 1.15 && is.null(night_noise_ratio)) {
    warn_list <- c(
      warn_list,
      "Nocturnal innovation variance did not markedly exceed daytime variance; pass explicit `night_noise_ratio` if nocturnal BLH EIV is known to be elevated."
    )
  }

  structure(
    list(
      df = out_df,
      blh_col = as.character(blh_col),
      output_col = wr$output_col,
      proxy_iv_col = iv_col,
      latent_sd_col = sd_col,
      proxy_cols = use_proxies,
      model_type = model_type,
      proxy_r2_oof = as.numeric(proxy_r2),
      estimated_day_noise_sd = as.numeric(sqrt(r_var_day)),
      estimated_night_noise_sd = as.numeric(sqrt(r_var_night)),
      estimated_signal_sd = as.numeric(sqrt(sig_var)),
      kalman_weight_day = as.numeric(k_day),
      kalman_weight_night = as.numeric(k_night),
      kalman_tau_hours = as.numeric(kalman_tau_hours),
      warnings = warn_list
    ),
    class = "nm_latent_blh_result"
  )
}

#' Print a Latent BLH Fusion Result
#'
#' @param x An \code{nm_latent_blh_result} object returned by
#'   \code{\link{nm_fuse_latent_blh}}.
#' @param ... Ignored.
#'
#' @return Invisibly returns \code{x}.
#' @export
print.nm_latent_blh_result <- function(x, ...) {
  lines <- c(
    sprintf(
      "Latent Multi-Proxy BLH Fusion (%s -> %s, model=%s, tau=%.1fh)",
      x$blh_col, x$output_col, x$model_type, as.numeric(x$kalman_tau_hours)
    ),
    sprintf(
      "  Independent proxies (%d): %s",
      length(x$proxy_cols), paste(x$proxy_cols, collapse = ", ")
    ),
    sprintf("  Proxy IV OOF R^2 (log)  : %.1f%%", 100.0 * as.numeric(x$proxy_r2_oof)),
    sprintf(
      "  Est. log-BLH noise SD   : day=%.3f, night=%.3f (signal=%.3f)",
      as.numeric(x$estimated_day_noise_sd),
      as.numeric(x$estimated_night_noise_sd),
      as.numeric(x$estimated_signal_sd)
    ),
    sprintf(
      "  Mean Kalman gain (re)   : day=%.2f vs. night=%.2f",
      as.numeric(x$kalman_weight_day),
      as.numeric(x$kalman_weight_night)
    )
  )
  if (length(x$warnings) > 0L) {
    lines <- c(lines, paste0("  Warnings: ", paste(x$warnings, collapse = "; ")))
  }
  cat(paste(lines, collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' Summarise a Latent BLH Fusion Result
#'
#' @param object An \code{nm_latent_blh_result} object.
#' @param ... Ignored.
#'
#' @return A one-row data frame containing scalar latent BLH fusion diagnostics.
#' @export
summary.nm_latent_blh_result <- function(object, ...) {
  data.frame(
    blh_col = as.character(object$blh_col),
    output_col = as.character(object$output_col),
    proxy_iv_col = as.character(object$proxy_iv_col),
    latent_sd_col = as.character(object$latent_sd_col),
    n_proxies = as.integer(length(object$proxy_cols)),
    model_type = as.character(object$model_type),
    proxy_r2_oof = .nm_eiv_or_na(object$proxy_r2_oof),
    estimated_day_noise_sd = .nm_eiv_or_na(object$estimated_day_noise_sd),
    estimated_night_noise_sd = .nm_eiv_or_na(object$estimated_night_noise_sd),
    estimated_signal_sd = .nm_eiv_or_na(object$estimated_signal_sd),
    kalman_weight_day = .nm_eiv_or_na(object$kalman_weight_day),
    kalman_weight_night = .nm_eiv_or_na(object$kalman_weight_night),
    kalman_tau_hours = .nm_eiv_or_na(object$kalman_tau_hours),
    n_warnings = as.integer(length(object$warnings)),
    stringsAsFactors = FALSE
  )
}

#' Extract a Data Frame from a Latent BLH Fusion Result
#'
#' @param x An \code{nm_latent_blh_result} object.
#' @param row.names Optional row names passed to the returned data frame.
#' @param optional Ignored (included for generic compatibility).
#' @param ... Ignored.
#'
#' @return A data frame containing the fused latent BLH series and uncertainty
#'   columns.
#' @export
as.data.frame.nm_latent_blh_result <- function(x, row.names = NULL, optional = FALSE, ...) {
  out <- x$df
  if (!is.null(row.names)) row.names(out) <- row.names
  out
}
