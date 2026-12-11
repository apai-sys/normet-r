# Causal mediation and dispersion-elimination methods for bidirectional
# meteorology (Trap 1: temperature-driven emissions T -> E -> Y).
#
# Ported from normet-py's analysis/mediation.py.

.NM_MED_DEFAULT_TIME_COLS <- c("date_unix", "day_julian", "weekday", "hour")

# Coerce a column to numeric the way pandas' to_numeric(errors = "coerce") does.
.nm_med_as_numeric <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  suppressWarnings(as.numeric(x))
}

# Population standard deviation (ddof = 0) on finite values.
.nm_med_pop_sd <- function(x) {
  fin <- x[is.finite(x)]
  if (length(fin) == 0L) return(NA_real_)
  m <- mean(fin)
  sqrt(mean((fin - m)^2))
}

# Population variance (ddof = 0) on finite values.
.nm_med_pop_var <- function(x) {
  fin <- x[is.finite(x)]
  if (length(fin) == 0L) return(NA_real_)
  m <- mean(fin)
  mean((fin - m)^2)
}

# Moore-Penrose pseudoinverse via base SVD (matches numpy.linalg.pinv).
.nm_med_pinv <- function(A, rcond = 1e-15) {
  A <- as.matrix(A)
  if (nrow(A) == 0L || ncol(A) == 0L) {
    return(matrix(0.0, nrow = ncol(A), ncol = nrow(A)))
  }
  s <- svd(A)
  d <- s$d
  if (length(d) == 0L || !is.finite(max(d)) || max(d) == 0.0) {
    return(matrix(0.0, nrow = ncol(A), ncol = nrow(A)))
  }
  cutoff <- rcond * max(d)
  d_inv <- ifelse(d > cutoff, 1.0 / d, 0.0)
  s$v %*% (d_inv * t(s$u))
}

# Return a fresh data.frame sorted by a clean POSIXct `date` column.
.nm_med_ensure_dated_frame <- function(df) {
  if (!is.data.frame(df) || nrow(df) == 0L) {
    nm_error_data("Input DataFrame must be non-empty.")
  }
  work <- as.data.frame(df, stringsAsFactors = FALSE)
  if (!"date" %in% names(work)) {
    if (inherits(row.names(df), "POSIXct")) {
      work$date <- as.POSIXct(row.names(df), tz = "UTC")
    } else {
      nm_error_data("Input DataFrame must contain a 'date' column.")
    }
  }
  raw_d <- work$date
  if (inherits(raw_d, "POSIXct")) {
    tz <- attr(raw_d, "tzone")
    if (length(tz) == 0L || !nzchar(tz[1L])) tz <- "UTC"
    work$date <- as.POSIXct(raw_d, tz = tz)
  } else if (inherits(raw_d, "Date")) {
    work$date <- as.POSIXct(raw_d, tz = "UTC")
  } else {
    work$date <- .to_datetime_coerced(raw_d)
  }
  keep <- !is.na(work$date)
  work <- work[keep, , drop = FALSE]
  if (nrow(work) == 0L) {
    nm_error_data("Input DataFrame contains no valid timestamps.")
  }
  ord <- order(work$date, method = "radix")
  work <- work[ord, , drop = FALSE]
  row.names(work) <- NULL
  work
}

# Convert temperature vector to Celsius with automatic Kelvin detection.
.nm_med_temp_to_celsius <- function(values, temp_unit = "auto") {
  if (!is.character(temp_unit) || length(temp_unit) != 1L ||
      !temp_unit %in% c("auto", "C", "K")) {
    nm_error_config(sprintf(
      "`temp_unit` must be 'auto', 'C', or 'K', got '%s'.",
      paste(as.character(temp_unit), collapse = ", ")
    ))
  }
  arr <- .nm_med_as_numeric(values)
  fin <- arr[is.finite(arr)]
  if (temp_unit == "K" ||
      (temp_unit == "auto" && length(fin) > 0L && stats::median(fin) > 150.0)) {
    return(list(values = arr - 273.15, unit = "K"))
  }
  list(values = arr, unit = "C")
}

# Theil-Sen slope per year, or NA_real_ when the series has no time axis.
#
# The per-step slope is never used as a fallback: on an undated series it would
# be read, and reported, as a rate per year.
.nm_med_safe_theil_sen_per_year <- function(series, dates = NULL, value_col = NULL) {
  if (is.data.frame(series)) {
    if (!"date" %in% names(series)) return(NA_real_)
    d_col <- series[["date"]]
    if (!inherits(d_col, c("POSIXct", "Date"))) return(NA_real_)
    if (is.null(value_col)) {
      num_cols <- setdiff(names(series), "date")
      num_cols <- num_cols[vapply(num_cols, function(c) is.numeric(series[[c]]), logical(1))]
      if (length(num_cols) == 0L) return(NA_real_)
      value_col <- num_cols[1L]
    }
    if (!value_col %in% names(series)) return(NA_real_)
    vals <- .nm_med_as_numeric(series[[value_col]])
    dates <- d_col
  } else {
    vals <- .nm_med_as_numeric(series)
    if (is.null(dates) || !inherits(dates, c("POSIXct", "Date"))) {
      return(NA_real_)
    }
    if (length(dates) != length(vals)) return(NA_real_)
  }
  ok <- is.finite(vals) & !is.na(dates)
  if (sum(ok) < 10L) return(NA_real_)
  tmp <- data.frame(date = dates[ok], value = vals[ok], stringsAsFactors = FALSE)
  res <- tryCatch(
    nm_theil_sen(tmp, value_col = "value"),
    error = function(e) NULL
  )
  if (is.null(res) || is.null(res$slope_per_year) || !is.finite(res$slope_per_year)) {
    return(NA_real_)
  }
  as.numeric(res$slope_per_year)
}

# Assess kNN conditional support of `df` inside `pool` on `cond_cols`.
# Uses FNN::get.knnx when installed, with an exact pure-R chunked fallback.
.nm_med_conditional_support_metrics <- function(df, pool, cond_cols, k) {
  cols <- cond_cols[
    cond_cols %in% names(df) &
      cond_cols %in% names(pool) &
      vapply(cond_cols, function(c) {
        c %in% names(df) && c %in% names(pool) &&
          is.numeric(df[[c]]) && is.numeric(pool[[c]])
      }, logical(1))
  ]
  n_pool <- nrow(pool)
  n_df <- nrow(df)
  if (length(cols) == 0L || n_pool == 0L || n_df == 0L) {
    return(list(
      n_cond_cols = length(cols),
      k = as.integer(k),
      n_pool = as.integer(n_pool),
      effective_pool_fraction = 0.0,
      mean_knn_distance = NA_real_,
      p95_knn_distance = NA_real_,
      support_ok = FALSE
    ))
  }
  d <- length(cols)
  p_mat <- matrix(NA_real_, nrow = n_pool, ncol = d)
  t_mat <- matrix(NA_real_, nrow = n_df, ncol = d)
  for (j in seq_len(d)) {
    p_mat[, j] <- .nm_med_as_numeric(pool[[cols[j]]])
    t_mat[, j] <- .nm_med_as_numeric(df[[cols[j]]])
  }
  p_mean <- numeric(d)
  p_std <- numeric(d)
  for (j in seq_len(d)) {
    fin <- p_mat[is.finite(p_mat[, j]), j]
    if (length(fin) > 0L) {
      m_j <- mean(fin)
      s_j <- sqrt(mean((fin - m_j)^2))
      p_mean[j] <- m_j
      p_std[j] <- if (is.finite(s_j) && s_j > 1e-12) s_j else 1.0
    } else {
      p_mean[j] <- 0.0
      p_std[j] <- 1.0
    }
  }
  p_z <- sweep(sweep(p_mat, 2L, p_mean, "-"), 2L, p_std, "/")
  t_z <- sweep(sweep(t_mat, 2L, p_mean, "-"), 2L, p_std, "/")
  p_z[!is.finite(p_z)] <- 0.0
  t_z[!is.finite(t_z)] <- 0.0

  k_eff <- max(1L, min(as.integer(k), n_pool))
  if (n_df > 2000L) {
    eval_idx <- as.integer(floor(seq(from = 0, to = n_df - 1L, length.out = 2000L))) + 1L
    t_eval <- t_z[eval_idx, , drop = FALSE]
  } else {
    t_eval <- t_z
  }

  if (requireNamespace("FNN", quietly = TRUE)) {
    nn <- FNN::get.knnx(p_z, t_eval, k = k_eff)
    dists <- nn$nn.dist
    if (is.null(dim(dists))) dists <- matrix(dists, ncol = 1L)
    kth <- as.numeric(dists[, k_eff])
  } else {
    n_eval <- nrow(t_eval)
    p_sq <- rowSums(p_z * p_z)
    kth <- numeric(n_eval)
    for (start in seq(from = 1L, to = n_eval, by = 256L)) {
      end <- min(n_eval, start + 255L)
      blk <- t_eval[start:end, , drop = FALSE]
      b_sq <- rowSums(blk * blk)
      d2 <- outer(b_sq, p_sq, "+") - 2.0 * (blk %*% t(p_z))
      d2[d2 < 0.0] <- 0.0
      for (i in seq_len(nrow(blk))) {
        kth[start + i - 1L] <- sqrt(sort(d2[i, ], partial = k_eff)[k_eff])
      }
    }
  }

  norm_d <- kth / sqrt(as.numeric(d))
  p95_d <- as.numeric(stats::quantile(norm_d, probs = 0.95, names = FALSE, type = 7))
  list(
    n_cond_cols = d,
    k = as.integer(k_eff),
    n_pool = as.integer(n_pool),
    effective_pool_fraction = as.numeric(k_eff / max(1L, n_pool)),
    mean_knn_distance = as.numeric(mean(norm_d)),
    p95_knn_distance = p95_d,
    support_ok = isTRUE(is.finite(p95_d) && p95_d <= 1.25 && k_eff >= 15L)
  )
}

# Ridge-regularised OLS with Bartlett-kernel HAC (Andrews 1991 or Newey-West 1994).
.nm_med_ols_hac_inference <- function(X, y, ridge_mask = NULL, ridge_alpha = 1e-8,
                                      bandwidth = "andrews", maxlags = NULL) {
  X <- as.matrix(X)
  y <- as.numeric(y)
  n <- nrow(X)
  p <- ncol(X)
  if (n <= p + 2L) {
    nm_error_data(sprintf("Insufficient observations (%d) for %d design columns.", n, p))
  }
  xtx <- crossprod(X)
  if (!is.null(ridge_mask) && ridge_alpha > 0.0) {
    diag(xtx) <- diag(xtx) + ifelse(as.logical(ridge_mask), as.numeric(ridge_alpha), 0.0)
  }
  inv_xtx <- tryCatch(
    solve(xtx),
    error = function(e) .nm_med_pinv(xtx)
  )
  beta <- as.numeric(inv_xtx %*% crossprod(X, y))
  resid <- as.numeric(y - as.numeric(X %*% beta))
  scores <- X * resid

  if (!is.null(maxlags)) {
    lags <- max(0L, min(as.integer(maxlags), n - 2L))
  } else if (identical(bandwidth, "andrews")) {
    lags <- .nm_andrews_bartlett_lags(resid)
  } else if (identical(bandwidth, "newey_west")) {
    lags <- .nm_default_hac_lags(n)
  } else {
    nm_error_config(sprintf(
      "Unknown HAC bandwidth '%s'; expected 'andrews' or 'newey_west'.",
      paste(as.character(bandwidth), collapse = ", ")
    ))
  }

  meat <- crossprod(scores)
  if (lags > 0L) {
    for (lag in seq_len(lags)) {
      gamma_l <- crossprod(
        scores[(lag + 1L):n, , drop = FALSE],
        scores[seq_len(n - lag), , drop = FALSE]
      )
      w <- 1.0 - lag / (lags + 1.0)
      meat <- meat + w * (gamma_l + t(gamma_l))
    }
  }
  cov_mat <- (n / max(1.0, n - p)) * (inv_xtx %*% meat %*% inv_xtx)
  se <- sqrt(pmax(diag(cov_mat), 0.0))
  list(beta = beta, se = as.numeric(se), resid = resid, lags = as.integer(lags))
}

# Blocked out-of-fold ridge linear R^2.
.nm_med_oof_linear_r2 <- function(X, y, n_splits = 3L) {
  X <- as.matrix(X)
  y <- as.numeric(y)
  n <- length(y)
  p <- ncol(X)
  if (n < 15L || p == 0L) return(NA_real_)
  k_folds <- min(as.integer(n_splits), max(2L, n %/% 5L))
  edges <- as.integer(floor(seq(from = 0, to = n, length.out = k_folds + 1L)))
  preds <- rep(NA_real_, n)
  all_idx <- seq_len(n)
  for (f in seq_len(k_folds)) {
    s_i <- edges[f]
    e_i <- edges[f + 1L]
    if (e_i <= s_i) next
    te <- (s_i + 1L):e_i
    tr <- all_idx[all_idx < (s_i + 1L) | all_idx > e_i]
    if (length(tr) < p + 2L || length(te) == 0L) next
    X_tr_raw <- X[tr, , drop = FALSE]
    X_te_raw <- X[te, , drop = FALSE]
    mu <- colMeans(X_tr_raw)
    sd_v <- sqrt(colMeans(sweep(X_tr_raw, 2L, mu, "-")^2))
    sd_v[!is.finite(sd_v) | sd_v <= 1e-12] <- 1.0
    X_tr <- cbind(1.0, sweep(sweep(X_tr_raw, 2L, mu, "-"), 2L, sd_v, "/"))
    X_te <- cbind(1.0, sweep(sweep(X_te_raw, 2L, mu, "-"), 2L, sd_v, "/"))
    xtx <- crossprod(X_tr)
    diag(xtx)[-1L] <- diag(xtx)[-1L] + 1.0
    coef <- as.numeric(.nm_med_pinv(xtx) %*% crossprod(X_tr, y[tr]))
    preds[te] <- as.numeric(X_te %*% coef)
  }
  ok <- is.finite(preds) & is.finite(y)
  if (sum(ok) < 5L) return(NA_real_)
  y_ok <- y[ok]
  ss_tot <- sum((y_ok - mean(y_ok))^2)
  if (!is.finite(ss_tot) || ss_tot <= 1e-12) return(NA_real_)
  max(0.0, 1.0 - sum((y_ok - preds[ok])^2) / ss_tot)
}

# Build harmonic, trend, and nonlinear dispersion nuisance controls for RKD/RDD.
.nm_med_build_nuisance <- function(dates, df, dispersion_vars, n_harmonics, include_trend) {
  n <- length(dates)
  cols <- list()
  col_names <- character(0)

  add_z <- function(arr, nm) {
    sd_v <- .nm_med_pop_sd(arr)
    if (is.finite(sd_v) && sd_v > 1e-12) {
      cols[[length(cols) + 1L]] <<- (arr - mean(arr)) / sd_v
      col_names <<- c(col_names, nm)
    }
  }

  doy <- as.numeric(lubridate::yday(dates))
  hr <- as.numeric(lubridate::hour(dates))
  has_subdaily <- length(unique(hr)) > 1L
  n_h <- max(0L, as.integer(n_harmonics))
  if (n_h > 0L) {
    for (k in seq_len(n_h)) {
      ang_y <- 2.0 * pi * k * doy / 365.25
      cols[[length(cols) + 1L]] <- sin(ang_y)
      cols[[length(cols) + 1L]] <- cos(ang_y)
      col_names <- c(col_names, paste0("doy_sin_", k), paste0("doy_cos_", k))
      if (has_subdaily && k <= 2L) {
        ang_h <- 2.0 * pi * k * hr / 24.0
        cols[[length(cols) + 1L]] <- sin(ang_h)
        cols[[length(cols) + 1L]] <- cos(ang_h)
        col_names <- c(col_names, paste0("hour_sin_", k), paste0("hour_cos_", k))
      }
    }
  }

  if (isTRUE(include_trend) && n >= 2L) {
    t_days <- as.numeric(difftime(dates, dates[1L], units = "secs")) / 86400.0
    t_span <- max(t_days) - min(t_days)
    if (is.finite(t_span) && t_span > 1e-6) {
      cols[[length(cols) + 1L]] <- (t_days - mean(t_days)) / t_span
      col_names <- c(col_names, "time_trend")
    }
  }

  pos_inv_terms <- list()
  if (!is.null(dispersion_vars) && length(dispersion_vars) > 0L) {
    for (c_name in as.character(dispersion_vars)) {
      if (!c_name %in% names(df) || .nm_is_time_feature(c_name)) next
      vals <- .nm_med_as_numeric(df[[c_name]])
      fin <- is.finite(vals)
      if (sum(fin) < max(10L, n %/% 4L)) next
      fin_vals <- vals[fin]
      m_v <- mean(fin_vals)
      sd_v <- sqrt(mean((fin_vals - m_v)^2))
      if (!is.finite(sd_v) || sd_v <= 1e-12) next
      z <- ifelse(fin, (vals - m_v) / sd_v, 0.0)
      cols[[length(cols) + 1L]] <- z
      col_names <- c(col_names, paste0("disp_", c_name))
      add_z(z * z, paste0("disp_", c_name, "_sq"))
      if (min(fin_vals) > 0.0) {
        floor_c <- max(
          1e-6,
          as.numeric(stats::quantile(fin_vals, probs = 0.02, names = FALSE, type = 7))
        )
        med_v <- stats::median(fin_vals)
        safe_v <- ifelse(fin, pmax(vals, floor_c), med_v)
        add_z(log(safe_v), paste0("disp_", c_name, "_log"))
        inv_v <- 1.0 / safe_v
        inv_sd <- .nm_med_pop_sd(inv_v)
        if (is.finite(inv_sd) && inv_sd > 1e-12) {
          add_z(inv_v, paste0("disp_", c_name, "_inv"))
          pos_inv_terms[[length(pos_inv_terms) + 1L]] <- list(name = c_name, values = inv_v)
        }
      }
    }
  }

  n_inv <- length(pos_inv_terms)
  if (n_inv >= 2L && n_inv <= 5L) {
    for (i in seq_len(n_inv - 1L)) {
      for (j in (i + 1L):n_inv) {
        add_z(
          pos_inv_terms[[i]]$values * pos_inv_terms[[j]]$values,
          sprintf("disp_inv_%s_x_%s", pos_inv_terms[[i]]$name, pos_inv_terms[[j]]$name)
        )
      }
    }
  }

  if (length(cols) == 0L) {
    return(list(X = matrix(numeric(0), nrow = n, ncol = 0L), names = character(0)))
  }
  mat <- do.call(cbind, cols)
  colnames(mat) <- col_names
  list(X = mat, names = col_names)
}

# Parse a single switch date aligned to the timezone of `dates`.
.nm_med_parse_switch_ts <- function(raw_d, tz) {
  if (inherits(raw_d, "POSIXct")) return(raw_d)
  if (inherits(raw_d, "Date")) return(as.POSIXct(raw_d, tz = tz))
  parsed <- .to_datetime_coerced(as.character(raw_d))
  if (is.na(parsed)) return(parsed)
  if (!identical(tz, "UTC")) {
    parsed <- lubridate::force_tz(parsed, tzone = tz)
  }
  parsed
}

# Local-linear regression discontinuity around policy heating switch dates.
.nm_med_evaluate_switch_rdd <- function(dates, y, t_c, Z_nuis, switch_dates,
                                        window_days, hac_bandwidth) {
  if (is.null(switch_dates) || length(switch_dates) == 0L) {
    return(list(jump = NULL, se = NULL, p_value = NULL))
  }
  tz <- attr(dates, "tzone")
  if (length(tz) == 0L || !nzchar(tz[1L])) tz <- "UTC"
  t_sec <- as.numeric(dates)
  w_sec <- as.numeric(window_days) * 86400.0

  keep_idx <- list()
  run_parts <- list()
  post_parts <- list()
  for (i in seq_along(switch_dates)) {
    ts <- .nm_med_parse_switch_ts(switch_dates[[i]], tz = tz)
    if (is.na(ts)) next
    diff_sec <- t_sec - as.numeric(ts)
    idx <- which(abs(diff_sec) <= w_sec)
    if (length(idx) >= 10L) {
      post <- as.numeric(diff_sec[idx] >= 0.0)
      if (sum(post) >= 3.0 && sum(1.0 - post) >= 3.0) {
        keep_idx[[length(keep_idx) + 1L]] <- idx
        run_parts[[length(run_parts) + 1L]] <- diff_sec[idx] / 86400.0
        post_parts[[length(post_parts) + 1L]] <- post
      }
    }
  }
  if (length(keep_idx) == 0L) {
    return(list(jump = NULL, se = NULL, p_value = NULL))
  }

  all_idx <- unlist(keep_idx, use.names = FALSE)
  run_d <- unlist(run_parts, use.names = FALSE)
  post_arr <- unlist(post_parts, use.names = FALSE)
  X_rdd <- cbind(
    rep(1.0, length(all_idx)),
    post_arr,
    run_d,
    run_d * post_arr,
    t_c[all_idx] - mean(t_c[all_idx])
  )
  if (ncol(Z_nuis) > 0L) {
    X_rdd <- cbind(X_rdd, Z_nuis[all_idx, , drop = FALSE])
  }
  fit <- tryCatch(
    .nm_med_ols_hac_inference(
      X_rdd,
      y[all_idx],
      ridge_mask = seq_len(ncol(X_rdd)) >= 5L,
      ridge_alpha = 1e-4,
      bandwidth = hac_bandwidth
    ),
    nm_data_error = function(e) NULL
  )
  if (is.null(fit)) {
    return(list(jump = NULL, se = NULL, p_value = NULL))
  }
  jump <- as.numeric(fit$beta[2L])
  se_j <- as.numeric(fit$se[2L])
  if (!is.finite(se_j) || se_j <= 1e-12) {
    return(list(jump = jump, se = se_j, p_value = NA_real_))
  }
  p_val <- 2.0 * stats::pnorm(abs(jump / se_j), lower.tail = FALSE)
  list(jump = jump, se = se_j, p_value = as.numeric(p_val))
}


#' Path-Conditional Meteorological Normalisation for Bidirectional Meteorology
#'
#' Computes path-specific causal deweathering estimands when thermal or
#' radiative meteorology (\code{thermal_vars}) simultaneously drives pollutant
#' chemistry/dispersion and human or biogenic emissions
#' (\eqn{T \to E \to Y}):
#' \itemize{
#'   \item \strong{Estimand A} (\code{dispersion_normalised}): resamples
#'     \code{dispersion_vars} conditionally on \code{thermal_vars} (and any
#'     \code{activity_vars}) via k-nearest-neighbour on-manifold sampling
#'     \eqn{P(M_{\mathrm{disp}} \mid M_{\mathrm{dual}})}, eliminating dilution
#'     while preserving temperature-driven emission variability.
#'   \item \strong{Estimand B} (\code{full_normalised}): when
#'     \code{compute_full_reference = TRUE}, resamples both
#'     \code{dispersion_vars} and \code{thermal_vars}; if \code{activity_vars}
#'     are supplied, conditions on those front-door activity mediators via
#'     k-nearest neighbours (using \pkg{FNN} when installed, with a pure-R
#'     fallback), otherwise performs full marginal deweathering.
#'   \item \strong{Estimand C} (\code{mediated_normalised}): when
#'     \code{decouple_direct_thermal = TRUE}, decomposes the Estimand A minus
#'     Estimand B contrast via Regression Kink Design (RKD) with cold
#'     (heating degree-day) and optional warm (cooling degree-day) quadratic
#'     kinks, stripping the smooth direct thermal path while retaining the
#'     kink-identified mediated emission signal.
#' }
#'
#' @param df Input data frame containing a \code{date} column, the target,
#'   dispersion variables, thermal variables, and optional activity/time
#'   variables.
#' @param target Character. Name of the target concentration column. Default
#'   \code{"value"}.
#' @param dispersion_vars Character vector of purely physical dispersion
#'   covariates to resample (e.g. \code{c("ws", "wd", "blh")}). Required and
#'   non-empty.
#' @param thermal_vars Character vector of dual-role thermal/radiative
#'   covariates to condition on in Estimand A (e.g. \code{c("t2m")}). Required,
#'   non-empty, and disjoint from \code{dispersion_vars}.
#' @param activity_vars Optional character vector of front-door activity
#'   mediators (e.g. heating fuel consumption or traffic) held fixed via
#'   on-manifold conditioning in Estimand B. Must be disjoint from
#'   \code{dispersion_vars} and \code{thermal_vars}.
#' @param time_vars Optional character vector of time covariates. Defaults to
#'   \code{c("date_unix", "day_julian", "weekday", "hour")}, generated via
#'   \code{\link{nm_add_date_variables}} if absent.
#' @param model Optional pre-trained model for \code{method = "standard"}.
#' @param method Character. Deweathering engine: \code{"standard"} (default),
#'   \code{"crossfit"}, or \code{"dml"}.
#' @param backend Character. Regression backend (\code{"lightgbm"} or
#'   \code{"h2o"}). Default \code{"lightgbm"}.
#' @param model_config Optional list of model configuration options forwarded
#'   to \code{\link{nm_build_model}} / \code{\link{nm_crossfit_normalise}} /
#'   \code{\link{nm_dml_normalise}}.
#' @param conditional_k Optional positive integer specifying the number of
#'   nearest neighbours for on-manifold conditional sampling. Defaults to
#'   \code{min(max(25, round(0.10 * nrow(pool))), 250, nrow(pool))}.
#' @param stratify_by Optional stratification specification forwarded to
#'   normalisation.
#' @param resample_df Optional external pool data frame from which
#'   meteorological draws are taken. Defaults to \code{df}.
#' @param n_samples Integer. Number of Monte Carlo resampling draws per
#'   timestamp. Default \code{200L}.
#' @param log_transform Logical. Fit and normalise on the \code{log1p} scale.
#'   Default \code{FALSE}.
#' @param back_transform Character. Back-transformation rule for log-scale
#'   models: \code{"arithmetic"} (default), \code{"geometric"}, or
#'   \code{"smearing"}.
#' @param paired Logical or character. Paired anomaly-preserving estimator mode
#'   (\code{FALSE}, \code{TRUE}, \code{"additive"}, \code{"log_ratio"}, or
#'   \code{"ratio"}). Default \code{FALSE}.
#' @param compute_full_reference Logical. Compute Estimand B
#'   (\code{full_normalised}) and \code{thermal_divergence}. Default
#'   \code{TRUE}.
#' @param decouple_direct_thermal Logical. Compute Estimand C
#'   (\code{mediated_normalised}) via contrast-space RKD decoupling. Default
#'   \code{FALSE}.
#' @param temp_col Optional temperature column name for Estimand C decoupling.
#'   Defaults to the first temperature-like column in \code{thermal_vars}, or
#'   \code{thermal_vars[1]}.
#' @param heating_base_c Optional fixed heating balance-point temperature in
#'   degrees Celsius for Estimand C. If \code{NULL}, selected via profile RSS.
#' @param include_warm_kink Logical. Include a warm-side cooling degree-day
#'   kink term in Estimand C. Default \code{FALSE}.
#' @param cooling_base_c Numeric. Cooling threshold in degrees Celsius when
#'   \code{include_warm_kink = TRUE}. Default \code{24.0}.
#' @param smooth_degree Integer (\code{1} or \code{2}). Polynomial degree of
#'   the smooth direct temperature term in Estimand C. Default \code{1L}.
#' @param temp_unit Character. Temperature unit: \code{"auto"} (default),
#'   \code{"C"}, or \code{"K"}.
#' @param cutoff_days Numeric. Smoothness bandwidth (days) for
#'   \code{method = "dml"}. Default \code{30.0}.
#' @param n_splits Integer. Number of contiguous temporal folds for
#'   \code{"crossfit"} / \code{"dml"}. Default \code{5L}.
#' @param embargo Integer. Embargo rows around validation folds for
#'   \code{"crossfit"} / \code{"dml"}. Default \code{24L}.
#' @param seed Integer. Random seed. Default \code{7654321L}.
#' @param n_cores Optional integer worker count.
#' @param verbose Logical. Emit progress messages. Default \code{FALSE}.
#'
#' @return An object of S3 class \code{"nm_path_conditional_result"} with
#'   elements \code{df}, \code{dispersion_vars}, \code{thermal_vars},
#'   \code{activity_vars}, \code{conditional_k}, \code{method},
#'   \code{trend_observed_per_year}, \code{trend_dispersion_per_year},
#'   \code{trend_full_per_year}, \code{trend_divergence_per_year},
#'   \code{thermal_variance_share}, \code{conditional_support},
#'   \code{warnings}, \code{model}, \code{trend_mediated_per_year}, and
#'   \code{mediation_audit}.
#' @export
nm_normalise_path_conditional <- function(df,
                                          target = "value",
                                          dispersion_vars,
                                          thermal_vars,
                                          activity_vars = NULL,
                                          time_vars = NULL,
                                          model = NULL,
                                          method = "standard",
                                          backend = "lightgbm",
                                          model_config = NULL,
                                          conditional_k = NULL,
                                          stratify_by = NULL,
                                          resample_df = NULL,
                                          n_samples = 200L,
                                          log_transform = FALSE,
                                          back_transform = "arithmetic",
                                          paired = FALSE,
                                          compute_full_reference = TRUE,
                                          decouple_direct_thermal = FALSE,
                                          temp_col = NULL,
                                          heating_base_c = NULL,
                                          include_warm_kink = FALSE,
                                          cooling_base_c = 24.0,
                                          smooth_degree = 1L,
                                          temp_unit = "auto",
                                          cutoff_days = 30.0,
                                          n_splits = 5L,
                                          embargo = 24L,
                                          seed = 7654321L,
                                          n_cores = NULL,
                                          verbose = FALSE) {
  if (!is.character(method) || length(method) != 1L ||
      !method %in% c("standard", "crossfit", "dml")) {
    nm_error_config(sprintf(
      "`method` must be 'standard', 'crossfit', or 'dml', got '%s'.",
      paste(as.character(method), collapse = ", ")
    ))
  }
  work <- .nm_med_ensure_dated_frame(df)
  if (!is.character(target) || length(target) != 1L || !target %in% names(work)) {
    nm_error_data(sprintf("Target column '%s' not found in DataFrame.", as.character(target)[1L]))
  }

  disp_list <- if (missing(dispersion_vars) || is.null(dispersion_vars)) {
    character(0)
  } else {
    unique(as.character(dispersion_vars))
  }
  therm_list <- if (missing(thermal_vars) || is.null(thermal_vars)) {
    character(0)
  } else {
    unique(as.character(thermal_vars))
  }
  act_list <- if (is.null(activity_vars)) character(0) else unique(as.character(activity_vars))

  if (length(disp_list) == 0L) {
    nm_error_config("`dispersion_vars` must contain at least one dispersion covariate.")
  }
  if (length(therm_list) == 0L) {
    nm_error_config("`thermal_vars` must contain at least one thermal/radiative covariate.")
  }
  overlap <- sort(intersect(disp_list, therm_list))
  if (length(overlap) > 0L) {
    nm_error_config(sprintf(
      "Variables cannot appear in both `dispersion_vars` and `thermal_vars`: %s.",
      paste(overlap, collapse = ", ")
    ))
  }
  bad_act <- sort(intersect(act_list, union(disp_list, therm_list)))
  if (length(bad_act) > 0L) {
    nm_error_config(sprintf(
      "`activity_vars` must be disjoint from meteorological variables: %s.",
      paste(bad_act, collapse = ", ")
    ))
  }
  missing_cols <- setdiff(c(disp_list, therm_list, act_list), names(work))
  if (length(missing_cols) > 0L) {
    nm_error_data(sprintf(
      "Missing columns in DataFrame: %s.",
      paste(missing_cols, collapse = ", ")
    ))
  }

  if (is.null(time_vars)) {
    if (!all(.NM_MED_DEFAULT_TIME_COLS %in% names(work))) {
      work <- as.data.frame(nm_add_date_variables(data.table::as.data.table(work)))
    }
    t_list <- intersect(.NM_MED_DEFAULT_TIME_COLS, names(work))
  } else {
    t_list <- unique(as.character(time_vars))
    if (!all(t_list %in% names(work))) {
      work <- as.data.frame(nm_add_date_variables(data.table::as.data.table(work)))
      still_missing <- setdiff(t_list, names(work))
      if (length(still_missing) > 0L) {
        nm_error_data(sprintf(
          "Time variables not found: %s.",
          paste(still_missing, collapse = ", ")
        ))
      }
    }
  }

  all_covariates <- unique(c(t_list, disp_list, therm_list, act_list))
  pool <- if (!is.null(resample_df)) .nm_med_ensure_dated_frame(resample_df) else work
  n_pool <- nrow(pool)
  if (is.null(conditional_k)) {
    k_eff <- min(max(25L, as.integer(round(0.10 * n_pool))), 250L, max(1L, n_pool))
  } else {
    ck <- suppressWarnings(as.integer(conditional_k)[1L])
    if (is.na(ck) || ck < 1L) {
      nm_error_config(sprintf("`conditional_k` must be >= 1, got %s.", format(conditional_k)))
    }
    k_eff <- min(ck, max(1L, n_pool))
  }

  sup <- .nm_med_conditional_support_metrics(work, pool, therm_list, k_eff)
  need_full <- isTRUE(compute_full_reference) || isTRUE(decouple_direct_thermal)
  fitted_model <- model

  work_for_norm <- NULL
  pool_for_norm <- NULL
  if (method == "standard") {
    if (is.null(fitted_model)) {
      built <- nm_build_model(
        df = work,
        target = target,
        backend = backend,
        covariates = all_covariates,
        model_config = model_config,
        seed = seed,
        n_cores = n_cores,
        verbose = verbose,
        log_transform = isTRUE(log_transform)
      )
      fitted_model <- built$model
    }
    work_for_norm <- nm_process_date(work, verbose = FALSE)
    raw_y <- .nm_med_as_numeric(work_for_norm[[target]])
    work_for_norm[["value"]] <- if (isTRUE(log_transform)) log1p(pmax(raw_y, 0.0)) else raw_y
    pool_for_norm <- nm_process_date(pool, verbose = FALSE)
    if (target %in% names(pool_for_norm) && !"value" %in% names(pool_for_norm)) {
      raw_py <- .nm_med_as_numeric(pool_for_norm[[target]])
      pool_for_norm[["value"]] <- if (isTRUE(log_transform)) log1p(pmax(raw_py, 0.0)) else raw_py
    }
  }

  paired_on <- !(is.null(paired) || identical(paired, FALSE))
  paired_arg <- if (paired_on) paired else FALSE

  run_norm <- function(res_vars, use_cond_k) {
    ck_arg <- if (isTRUE(use_cond_k)) k_eff else NULL
    meth_arg <- if (isTRUE(use_cond_k)) "mc" else "auto"
    if (method == "standard") {
      return(nm_normalise(
        df = work_for_norm,
        model = fitted_model,
        resample_vars = res_vars,
        n_samples = n_samples,
        resample_df = pool_for_norm,
        stratify_by = stratify_by,
        conditional_k = ck_arg,
        method = meth_arg,
        log_transform = isTRUE(log_transform),
        back_transform = back_transform,
        paired = paired_arg,
        seed = seed,
        n_cores = n_cores,
        verbose = verbose
      ))
    }
    if (method == "dml") {
      return(nm_dml_normalise(
        df = work,
        target = target,
        covariates = all_covariates,
        variables_resample = res_vars,
        backend = backend,
        model_config = model_config,
        cutoff_days = cutoff_days,
        n_splits = n_splits,
        embargo = embargo,
        paired = paired_arg,
        n_samples = n_samples,
        log_transform = isTRUE(log_transform),
        back_transform = back_transform,
        stratify_by = stratify_by,
        conditional_k = ck_arg,
        resample_df = pool,
        method = meth_arg,
        seed = seed,
        n_cores = n_cores,
        verbose = verbose
      )$normalised)
    }
    nm_crossfit_normalise(
      df = work,
      target = target,
      covariates = all_covariates,
      variables_resample = res_vars,
      backend = backend,
      model_config = model_config,
      n_splits = n_splits,
      embargo = embargo,
      paired = paired_arg,
      n_samples = n_samples,
      log_transform = isTRUE(log_transform),
      back_transform = back_transform,
      stratify_by = stratify_by,
      conditional_k = ck_arg,
      resample_df = pool,
      method = meth_arg,
      seed = seed,
      n_cores = n_cores,
      verbose = verbose
    )$normalised
  }

  res_disp <- as.data.frame(run_norm(disp_list, TRUE))
  res_full <- if (need_full) {
    as.data.frame(run_norm(c(disp_list, therm_list), length(act_list) > 0L))
  } else {
    NULL
  }

  use_col <- if (paired_on && "paired" %in% names(res_disp)) "paired" else "normalised"
  disp_vals <- .nm_med_as_numeric(res_disp[[use_col]])
  out_df <- data.frame(
    date = res_disp$date,
    observed = .nm_med_as_numeric(res_disp[["observed"]]),
    normalised = disp_vals,
    dispersion_normalised = disp_vals,
    stringsAsFactors = FALSE
  )
  for (pt in c("factual", "paired")) {
    if (pt %in% names(res_disp)) {
      out_df[[pt]] <- .nm_med_as_numeric(res_disp[[pt]])
    }
  }

  trend_obs <- .nm_med_safe_theil_sen_per_year(out_df[["observed"]], dates = out_df$date)
  trend_disp <- .nm_med_safe_theil_sen_per_year(
    out_df[["dispersion_normalised"]], dates = out_df$date
  )
  trend_full <- NULL
  trend_div <- NULL
  therm_var_share <- NULL
  full_vals_arr <- NULL

  if (!is.null(res_full)) {
    full_col <- if (paired_on && "paired" %in% names(res_full)) "paired" else "normalised"
    m_idx <- match(out_df$date, res_full$date)
    full_vals_arr <- .nm_med_as_numeric(res_full[[full_col]])[m_idx]
    if (isTRUE(compute_full_reference)) {
      out_df[["full_normalised"]] <- full_vals_arr
      out_df[["thermal_divergence"]] <- out_df[["dispersion_normalised"]] - out_df[["full_normalised"]]
      trend_full <- .nm_med_safe_theil_sen_per_year(
        out_df[["full_normalised"]], dates = out_df$date
      )
      trend_div <- if (is.finite(trend_disp) && is.finite(trend_full)) {
        as.numeric(trend_disp - trend_full)
      } else {
        NA_real_
      }
      obs_var <- .nm_med_pop_var(out_df[["observed"]])
      div_var <- .nm_med_pop_var(out_df[["thermal_divergence"]])
      therm_var_share <- if (is.finite(obs_var) && obs_var > 1e-12 && is.finite(div_var)) {
        as.numeric(div_var / obs_var)
      } else {
        NA_real_
      }
    }
  }

  trend_mediated <- NULL
  med_audit_res <- NULL
  if (isTRUE(decouple_direct_thermal)) {
    if (!is.null(temp_col)) {
      if (!is.character(temp_col) || length(temp_col) != 1L || !temp_col %in% names(work)) {
        nm_error_data(sprintf("`temp_col` '%s' not found in DataFrame.", as.character(temp_col)[1L]))
      }
      t_col_use <- temp_col
    } else {
      t_cands <- therm_list[
        tolower(therm_list) %in% c("t2m", "temp", "temperature", "air_temp", "tas", "t_2m")
      ]
      t_col_use <- if (length(t_cands) > 0L) t_cands[1L] else therm_list[1L]
    }
    other_therm <- setdiff(therm_list, t_col_use)
    meta_cols <- intersect(c(t_col_use, other_therm), names(work))
    if (anyDuplicated(work$date) > 0L) {
      dt_meta <- data.table::data.table(date = work$date)
      for (mc in meta_cols) {
        data.table::set(dt_meta, j = mc, value = .nm_med_as_numeric(work[[mc]]))
      }
      agg_meta <- dt_meta[, lapply(.SD, function(v) mean(v, na.rm = TRUE)), by = date]
      data.table::setDF(agg_meta)
      m_meta <- match(out_df$date, agg_meta$date)
      aligned_meta <- agg_meta[m_meta, meta_cols, drop = FALSE]
    } else {
      m_meta <- match(out_df$date, work$date)
      aligned_meta <- work[m_meta, meta_cols, drop = FALSE]
    }

    g_disp <- if (isTRUE(log_transform)) log1p(pmax(disp_vals, 0.0)) else disp_vals
    g_full <- if (isTRUE(log_transform)) log1p(pmax(full_vals_arr, 0.0)) else full_vals_arr
    delta_g <- g_disp - g_full

    audit_in <- data.frame(
      date = out_df$date,
      `__delta__` = delta_g,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    for (mc in meta_cols) {
      audit_in[[mc]] <- .nm_med_as_numeric(aligned_meta[[mc]])
    }

    med_audit_res <- nm_audit_thermal_mediation(
      df = audit_in,
      target = "__delta__",
      temp_col = t_col_use,
      dispersion_vars = if (length(other_therm) > 0L) other_therm else NULL,
      heating_base_c = heating_base_c,
      include_warm_kink = include_warm_kink,
      cooling_base_c = cooling_base_c,
      smooth_degree = smooth_degree,
      n_harmonics = 0L,
      include_trend = FALSE,
      log_transform = FALSE,
      temp_unit = temp_unit
    )

    t_vals_all <- .nm_med_temp_to_celsius(audit_in[[t_col_use]], temp_unit = temp_unit)$values
    ok_dec <- is.finite(delta_g) & is.finite(g_disp) & is.finite(t_vals_all)
    med_vals <- rep(NA_real_, nrow(out_df))
    direct_phys <- rep(NA_real_, nrow(out_df))
    kink_phys <- rep(NA_real_, nrow(out_df))

    if (sum(ok_dec) >= 30L) {
      y_delta <- delta_g[ok_dec]
      t_sub <- t_vals_all[ok_dec]
      t0 <- as.numeric(med_audit_res$heating_base_c)
      dt <- t_sub - t0
      hdd_sub <- pmax(0.0, t0 - t_sub)
      d_parts <- list(rep(1.0, length(t_sub)), dt)
      smooth_idxs <- 2L
      if (as.integer(smooth_degree) == 2L) {
        d_parts[[length(d_parts) + 1L]] <- dt * dt
        smooth_idxs <- c(smooth_idxs, 3L)
      }
      kink_idxs <- length(d_parts) + 1L
      d_parts[[length(d_parts) + 1L]] <- hdd_sub
      hdd_sd <- .nm_med_pop_sd(hdd_sub)
      if (is.finite(hdd_sd) && hdd_sd > 1e-9) {
        kink_idxs <- c(kink_idxs, length(d_parts) + 1L)
        d_parts[[length(d_parts) + 1L]] <- hdd_sub * hdd_sub
      }
      if (isTRUE(include_warm_kink)) {
        cdd_sub <- pmax(0.0, t_sub - as.numeric(cooling_base_c))
        cdd_sd <- .nm_med_pop_sd(cdd_sub)
        if (is.finite(cdd_sd) && cdd_sd > 1e-9) {
          kink_idxs <- c(kink_idxs, length(d_parts) + 1L, length(d_parts) + 2L)
          d_parts[[length(d_parts) + 1L]] <- cdd_sub
          d_parts[[length(d_parts) + 1L]] <- cdd_sub * cdd_sub
        }
      }
      n_core_d <- length(d_parts)
      Z_other <- if (length(other_therm) > 0L) {
        .nm_med_build_nuisance(
          out_df$date[ok_dec],
          audit_in[ok_dec, , drop = FALSE],
          other_therm,
          n_harmonics = 0L,
          include_trend = FALSE
        )$X
      } else {
        matrix(numeric(0), nrow = length(t_sub), ncol = 0L)
      }
      X_dec <- do.call(cbind, d_parts)
      if (ncol(Z_other) > 0L) {
        X_dec <- cbind(X_dec, Z_other)
      }
      rmask <- seq_len(ncol(X_dec)) > n_core_d
      xtx_d <- crossprod(X_dec)
      diag(xtx_d) <- diag(xtx_d) + ifelse(rmask, 1e-6, 0.0)
      coef_d <- as.numeric(.nm_med_pinv(xtx_d) %*% crossprod(X_dec, y_delta))

      direct_t <- as.numeric(X_dec[, smooth_idxs, drop = FALSE] %*% coef_d[smooth_idxs])
      direct_other <- if (ncol(Z_other) > 0L) {
        other_idx <- (n_core_d + 1L):ncol(X_dec)
        as.numeric(X_dec[, other_idx, drop = FALSE] %*% coef_d[other_idx])
      } else {
        rep(0.0, length(direct_t))
      }
      y_med_scale <- g_disp[ok_dec] - (
        (direct_t - mean(direct_t)) + (direct_other - mean(direct_other))
      )
      kink_scale <- as.numeric(X_dec[, kink_idxs, drop = FALSE] %*% coef_d[kink_idxs])
      if (isTRUE(log_transform)) {
        med_sub <- pmax(0.0, expm1(y_med_scale))
        kink_sub <- med_sub - pmax(0.0, expm1(y_med_scale - kink_scale))
      } else {
        med_sub <- y_med_scale
        kink_sub <- kink_scale
      }
      med_vals[ok_dec] <- med_sub
      direct_phys[ok_dec] <- disp_vals[ok_dec] - med_sub
      kink_phys[ok_dec] <- kink_sub
    }

    out_df[["mediated_normalised"]] <- med_vals
    out_df[["direct_thermal_effect"]] <- direct_phys
    out_df[["thermal_kink_effect"]] <- kink_phys
    trend_mediated <- .nm_med_safe_theil_sen_per_year(
      out_df[["mediated_normalised"]], dates = out_df$date
    )
  }

  warn_list <- character(0)
  if (!isTRUE(sup$support_ok)) {
    warn_list <- c(warn_list, sprintf(
      "Thin conditional support in thermal_vars (k=%d, p95_std_dist=%.2f); consider increasing pool span or adjusting conditional_k.",
      sup$k,
      as.numeric(sup$p95_knn_distance)
    ))
  }
  if (!is.null(therm_var_share) && is.finite(therm_var_share) && therm_var_share > 0.15) {
    warn_list <- c(warn_list, sprintf(
      "Large Estimand A vs. B divergence (%.1f%% of observed variance): full deweathering removes substantial thermal-linked variability (potential T -> E -> Y over-adjustment; run nm_audit_thermal_mediation to test for a heating/volatilisation kink).",
      100.0 * therm_var_share
    ))
  }

  structure(
    list(
      df = out_df,
      dispersion_vars = disp_list,
      thermal_vars = therm_list,
      activity_vars = act_list,
      conditional_k = as.integer(k_eff),
      method = method,
      trend_observed_per_year = trend_obs,
      trend_dispersion_per_year = trend_disp,
      trend_full_per_year = trend_full,
      trend_divergence_per_year = trend_div,
      thermal_variance_share = therm_var_share,
      conditional_support = sup,
      warnings = warn_list,
      model = fitted_model,
      trend_mediated_per_year = trend_mediated,
      mediation_audit = med_audit_res
    ),
    class = "nm_path_conditional_result"
  )
}


#' Audit Thermal Mediation via Regression Kink and Switch-Date RDD
#'
#' Tests for temperature-driven emissions (\eqn{T \to E \to Y}, Trap 1) by
#' fitting a Regression Kink Design (RKD) with a cold-side Heating Degree-Day
#' (HDD) kink \eqn{\max(0, T_0 - T)}, optional warm-side Cooling Degree-Day
#' (CDD) kink \eqn{\max(0, T - T_{\mathrm{cool}})}, harmonic/trend and
#' nonlinear dispersion controls, Bartlett-kernel HAC standard errors (Andrews
#' 1991 AR(1) optimal bandwidth or Newey-West 1994), and an optional
#' local-linear Regression Discontinuity Design (RDD) around policy
#' district-heating switch dates.
#'
#' @param df Input data frame containing \code{date}, \code{target},
#'   \code{temp_col}, and optional \code{dispersion_vars}.
#' @param target Character. Name of the target concentration column. Default
#'   \code{"value"}.
#' @param temp_col Character. Name of the temperature column. Default
#'   \code{"t2m"}.
#' @param dispersion_vars Optional character vector of dispersion covariates
#'   used as linear, quadratic, log, inverse, and pairwise inverse-product
#'   nuisance controls.
#' @param heating_base_c Optional fixed heating balance-point threshold in
#'   degrees Celsius. When \code{NULL}, searched on a 0.5 C grid over
#'   \code{search_range_c} clipped to the 15th-85th temperature percentiles.
#' @param search_range_c Numeric vector of length 2 giving the lower and upper
#'   bounds (degrees Celsius) for the profile-RSS threshold search. Default
#'   \code{c(8.0, 22.0)}.
#' @param include_warm_kink Logical. Include a warm-side CDD kink above
#'   \code{cooling_base_c}. Default \code{FALSE}.
#' @param cooling_base_c Numeric. Cooling threshold in degrees Celsius when
#'   \code{include_warm_kink = TRUE}. Default \code{24.0}.
#' @param smooth_degree Integer (\code{1} or \code{2}). Polynomial degree of
#'   the smooth direct temperature response. Default \code{1L}.
#' @param n_harmonics Integer. Number of annual Fourier harmonic pairs (plus up
#'   to two diurnal pairs when sub-daily hours are present). Default \code{2L}.
#' @param include_trend Logical. Include a linear time-trend nuisance control.
#'   Default \code{TRUE}.
#' @param log_transform Logical. Fit on the \code{log1p} scale (recommended for
#'   multiplicative box-model dilution). Default \code{FALSE}.
#' @param temp_unit Character. Temperature unit: \code{"auto"} (default;
#'   converts from Kelvin when median > 150), \code{"C"}, or \code{"K"}.
#' @param switch_dates Optional character, \code{Date}, or \code{POSIXct}
#'   vector of policy heating-switch dates for local-linear RDD testing.
#' @param rdd_window_days Numeric. Half-window width (days) around each switch
#'   date. Default \code{14.0}.
#' @param hac_bandwidth Character. HAC lag selection rule: \code{"andrews"}
#'   (default; Andrews 1991 AR(1) optimal Bartlett bandwidth) or
#'   \code{"newey_west"}.
#'
#' @return An object of S3 class \code{"nm_thermal_mediation_audit"} containing
#'   kink and smooth slope estimates with HAC standard errors, variance shares,
#'   optional warm-kink and switch-RDD results, the \code{over_adjustment_risk}
#'   verdict (\code{"high"}, \code{"moderate"}, or \code{"low"}),
#'   \code{hdd_contribution} data frame, \code{profile_curve} data frame, and
#'   \code{warnings}.
#' @export
nm_audit_thermal_mediation <- function(df,
                                       target = "value",
                                       temp_col = "t2m",
                                       dispersion_vars = NULL,
                                       heating_base_c = NULL,
                                       search_range_c = c(8.0, 22.0),
                                       include_warm_kink = FALSE,
                                       cooling_base_c = 24.0,
                                       smooth_degree = 1L,
                                       n_harmonics = 2L,
                                       include_trend = TRUE,
                                       log_transform = FALSE,
                                       temp_unit = "auto",
                                       switch_dates = NULL,
                                       rdd_window_days = 14.0,
                                       hac_bandwidth = "andrews") {
  sd_int <- suppressWarnings(as.integer(smooth_degree)[1L])
  if (is.na(sd_int) || !sd_int %in% c(1L, 2L) || as.numeric(smooth_degree)[1L] != sd_int) {
    nm_error_config(sprintf("`smooth_degree` must be 1 or 2, got %s.", format(smooth_degree)))
  }
  work <- .nm_med_ensure_dated_frame(df)
  if (!is.character(target) || length(target) != 1L || !target %in% names(work)) {
    nm_error_data(sprintf("Target column '%s' not found.", as.character(target)[1L]))
  }
  if (!is.character(temp_col) || length(temp_col) != 1L || !temp_col %in% names(work)) {
    nm_error_data(sprintf("Temperature column '%s' not found.", as.character(temp_col)[1L]))
  }

  y_raw <- .nm_med_as_numeric(work[[target]])
  t_conv <- .nm_med_temp_to_celsius(work[[temp_col]], temp_unit = temp_unit)
  t_c_all <- t_conv$values
  unit_det <- t_conv$unit
  ok <- is.finite(y_raw) & is.finite(t_c_all) & (if (isTRUE(log_transform)) y_raw >= 0.0 else TRUE)
  if (sum(ok) < 30L) {
    nm_error_data(sprintf(
      "Need at least 30 finite observations for RKD audit, got %d.",
      sum(ok)
    ))
  }

  sub <- work[ok, , drop = FALSE]
  row.names(sub) <- NULL
  dates <- sub$date
  y <- if (isTRUE(log_transform)) log1p(y_raw[ok]) else y_raw[ok]
  t_c <- t_c_all[ok]
  nuis <- .nm_med_build_nuisance(
    dates, sub, dispersion_vars,
    n_harmonics = n_harmonics, include_trend = include_trend
  )
  Z_nuis <- nuis$X

  if (!is.null(heating_base_c)) {
    cand_grid <- as.numeric(heating_base_c)[1L]
  } else {
    lo_s <- max(
      as.numeric(search_range_c[1L]),
      as.numeric(stats::quantile(t_c, probs = 0.15, names = FALSE, type = 7))
    )
    hi_s <- min(
      as.numeric(search_range_c[2L]),
      as.numeric(stats::quantile(t_c, probs = 0.85, names = FALSE, type = 7))
    )
    if (hi_s <= lo_s + 0.5) {
      cand_grid <- as.numeric(stats::median(t_c))
    } else {
      cand_grid <- seq(from = floor(lo_s * 2.0) / 2.0, to = hi_s + 1e-9, by = 0.5)
    }
  }

  make_design <- function(t0) {
    dt <- t_c - t0
    parts <- list(rep(1.0, length(t_c)), dt)
    if (sd_int == 2L) {
      parts[[length(parts) + 1L]] <- dt * dt
    }
    parts[[length(parts) + 1L]] <- pmax(0.0, t0 - t_c)
    warm_idx <- NULL
    if (isTRUE(include_warm_kink)) {
      cdd <- pmax(0.0, t_c - as.numeric(cooling_base_c))
      cdd_sd <- .nm_med_pop_sd(cdd)
      if (is.finite(cdd_sd) && cdd_sd > 1e-9) {
        warm_idx <- length(parts) + 1L
        parts[[warm_idx]] <- cdd
      }
    }
    n_core <- length(parts)
    X_full <- do.call(cbind, parts)
    if (ncol(Z_nuis) > 0L) {
      X_full <- cbind(X_full, Z_nuis)
    }
    list(
      X = X_full,
      rmask = seq_len(ncol(X_full)) > n_core,
      warm_idx = warm_idx
    )
  }

  rss_vals <- numeric(length(cand_grid))
  best_rss <- Inf
  best_t0 <- as.numeric(cand_grid[1L])
  for (i in seq_along(cand_grid)) {
    t0 <- as.numeric(cand_grid[i])
    d_try <- make_design(t0)
    xtx <- crossprod(d_try$X)
    diag(xtx) <- diag(xtx) + ifelse(d_try$rmask, 1e-6, 0.0)
    coef <- as.numeric(.nm_med_pinv(xtx) %*% crossprod(d_try$X, y))
    rss <- sum((y - as.numeric(d_try$X %*% coef))^2)
    rss_vals[i] <- rss
    if (rss < best_rss) {
      best_rss <- rss
      best_t0 <- t0
    }
  }
  profile_curve <- data.frame(
    threshold_c = as.numeric(cand_grid),
    rss = rss_vals,
    stringsAsFactors = FALSE
  )

  d_best <- make_design(best_t0)
  hdd_idx <- if (sd_int == 1L) 3L else 4L
  fit <- .nm_med_ols_hac_inference(
    d_best$X, y,
    ridge_mask = d_best$rmask,
    ridge_alpha = 1e-6,
    bandwidth = hac_bandwidth
  )

  smooth_slope <- as.numeric(fit$beta[2L])
  smooth_se <- as.numeric(fit$se[2L])
  kink_slope <- as.numeric(fit$beta[hdd_idx])
  kink_se <- as.numeric(fit$se[hdd_idx])
  kink_z <- if (is.finite(kink_se) && kink_se > 1e-12) kink_slope / kink_se else 0.0
  kink_p <- as.numeric(2.0 * stats::pnorm(abs(kink_z), lower.tail = FALSE))

  warm_base_out <- NULL
  warm_slope_out <- NULL
  warm_se_out <- NULL
  warm_p_out <- NULL
  if (isTRUE(include_warm_kink) && !is.null(d_best$warm_idx)) {
    warm_base_out <- as.numeric(cooling_base_c)
    warm_slope_out <- as.numeric(fit$beta[d_best$warm_idx])
    warm_se_out <- as.numeric(fit$se[d_best$warm_idx])
    warm_z <- if (is.finite(warm_se_out) && warm_se_out > 1e-12) {
      warm_slope_out / warm_se_out
    } else {
      0.0
    }
    warm_p_out <- as.numeric(2.0 * stats::pnorm(abs(warm_z), lower.tail = FALSE))
  }

  hdd_contrib_arr <- kink_slope * pmax(0.0, best_t0 - t_c)
  dt_best <- t_c - best_t0
  smooth_contrib <- smooth_slope * dt_best +
    (if (sd_int == 2L) as.numeric(fit$beta[3L]) * dt_best * dt_best else 0.0)
  warm_contrib <- if (!is.null(warm_slope_out) && !is.null(warm_base_out)) {
    warm_slope_out * pmax(0.0, t_c - as.numeric(cooling_base_c))
  } else {
    0.0
  }
  var_hdd <- .nm_med_pop_var(hdd_contrib_arr)
  var_smooth <- .nm_med_pop_var(smooth_contrib)
  var_total_therm <- .nm_med_pop_var(smooth_contrib + hdd_contrib_arr + warm_contrib)
  hdd_share <- if (kink_slope > 0.0 && is.finite(var_total_therm) && var_total_therm > 1e-12) {
    min(1.0, max(0.0, var_hdd / max(var_hdd + var_smooth, 1e-12)))
  } else {
    0.0
  }
  thermal_r2 <- min(1.0, max(0.0, var_total_therm / max(.nm_med_pop_var(y), 1e-12)))

  rdd <- .nm_med_evaluate_switch_rdd(
    dates, y, t_c, Z_nuis, switch_dates, rdd_window_days, hac_bandwidth
  )

  warm_sig <- !is.null(warm_p_out) && is.finite(warm_p_out) &&
    warm_p_out < 0.05 && !is.null(warm_slope_out) && warm_slope_out > 0.0
  hdd_sig <- is.finite(kink_p) && kink_p < 0.05 && kink_slope > 0.0
  rdd_sig <- !is.null(rdd$p_value) && is.finite(rdd$p_value) &&
    rdd$p_value < 0.05 && !is.null(rdd$jump) && rdd$jump > 0.0

  risk <- if ((hdd_sig && hdd_share >= 0.30) || (hdd_sig && rdd_sig)) {
    "high"
  } else if (hdd_sig || warm_sig || rdd_sig) {
    "moderate"
  } else {
    "low"
  }

  warn_list <- character(0)
  if (risk %in% c("high", "moderate")) {
    warn_list <- c(warn_list, sprintf(
      "Significant non-smooth thermal kink detected (risk=%s): full temperature normalisation will partially absorb temperature-driven emissions (T -> E -> Y). Use nm_normalise_path_conditional() for Estimand A or fix an explicit activity mediator.",
      risk
    ))
  }
  if (mean(t_c < best_t0) < 0.10 || mean(t_c >= best_t0) < 0.10) {
    warn_list <- c(warn_list, sprintf(
      "Temperature support on one side of %.1f C is < 10%%; kink slope identification may be noisy.",
      best_t0
    ))
  }

  structure(
    list(
      n_obs = as.integer(length(y)),
      target_col = target,
      temp_col = temp_col,
      temp_unit_detected = unit_det,
      heating_base_c = best_t0,
      heating_kink_slope = kink_slope,
      heating_kink_se = kink_se,
      heating_kink_z = kink_z,
      heating_kink_p_value = kink_p,
      smooth_temp_slope = smooth_slope,
      smooth_temp_se = smooth_se,
      warm_base_c = warm_base_out,
      warm_kink_slope = warm_slope_out,
      warm_kink_se = warm_se_out,
      warm_kink_p_value = warm_p_out,
      hdd_variance_share = hdd_share,
      thermal_signal_r2 = thermal_r2,
      hac_lags = as.integer(fit$lags),
      rdd_jump = rdd$jump,
      rdd_se = rdd$se,
      rdd_p_value = rdd$p_value,
      over_adjustment_risk = risk,
      hdd_contribution = data.frame(
        date = dates,
        hdd_contribution = as.numeric(hdd_contrib_arr),
        stringsAsFactors = FALSE
      ),
      profile_curve = profile_curve,
      warnings = warn_list
    ),
    class = "nm_thermal_mediation_audit"
  )
}


# Estimate constant, vector, dated-frame, quantile, or rolling-quantile background.
.nm_med_estimate_background <- function(values, dates, spec, quantile, window_days) {
  n <- length(values)
  if (is.data.frame(spec)) {
    bg_df <- .nm_med_ensure_dated_frame(spec)
    val_cols <- setdiff(names(bg_df), "date")
    if (length(val_cols) == 0L) {
      nm_error_data("Background data frame must contain a numeric value column alongside `date`.")
    }
    m <- match(dates, bg_df$date)
    return(.nm_med_as_numeric(bg_df[[val_cols[1L]]])[m])
  }
  if (is.numeric(spec)) {
    if (length(spec) == 1L) {
      return(rep(as.numeric(spec), n))
    }
    if (length(spec) == n) {
      return(as.numeric(spec))
    }
    nm_error_config(sprintf(
      "Numeric background specification must have length 1 or %d, got %d.",
      n, length(spec)
    ))
  }
  if (is.character(spec) && length(spec) == 1L) {
    fin <- values[is.finite(values)]
    q_prob <- as.numeric(quantile)
    global_q <- if (length(fin) > 0L) {
      as.numeric(stats::quantile(fin, probs = q_prob, names = FALSE, type = 7))
    } else {
      0.0
    }
    if (spec == "quantile") {
      return(rep(global_q, n))
    }
    if (spec == "rolling_quantile") {
      win_days <- max(1L, as.integer(round(as.numeric(window_days))))
      half_w <- 0.5 * win_days * 86400.0
      min_p <- max(5L, win_days)
      t_sec <- as.numeric(dates)
      roll <- rep(NA_real_, n)
      lo <- 1L
      hi <- 1L
      for (i in seq_len(n)) {
        t_lo <- t_sec[i] - half_w
        t_hi <- t_sec[i] + half_w
        while (lo <= n && t_sec[lo] < t_lo) lo <- lo + 1L
        while (hi < n && t_sec[hi + 1L] <= t_hi) hi <- hi + 1L
        w_vals <- values[lo:hi]
        w_fin <- w_vals[is.finite(w_vals)]
        if (length(w_fin) >= min_p) {
          roll[i] <- as.numeric(stats::quantile(w_fin, probs = q_prob, names = FALSE, type = 7))
        }
      }
      roll <- zoo::na.locf(roll, na.rm = FALSE)
      roll <- zoo::na.locf(roll, fromLast = TRUE, na.rm = FALSE)
      roll[!is.finite(roll)] <- global_q
      return(as.numeric(roll))
    }
  }
  nm_error_config(sprintf(
    "Background spec must be numeric, data.frame, 'quantile', or 'rolling_quantile'; got '%s'.",
    paste(as.character(spec), collapse = ", ")
  ))
}


#' Dispersion-Invariant Conservative Tracer-Ratio Normalisation
#'
#' Algebraically cancels shared physical boundary-layer dilution (and
#' boundary-layer height errors-in-variables) by taking the above-background
#' excess ratio of a target pollutant to a co-emitted conservative tracer (such
#' as \eqn{\mathrm{NO_2}/\mathrm{CO}} or \eqn{\mathrm{PM}/\mathrm{BC}}),
#' optionally adjusting for photochemical/meteorological covariates in log
#' ratio space, and rescaling to a reference tracer excess.
#'
#' @param df Input data frame containing \code{date}, \code{target},
#'   \code{tracer_col}, and optional \code{chem_vars} / \code{dispersion_vars}.
#' @param target Character. Name of the target concentration column. Default
#'   \code{"value"}.
#' @param tracer_col Character. Name of the conservative tracer column. Required
#'   and distinct from \code{target}.
#' @param target_bg Background specification for \code{target}: numeric scalar,
#'   numeric vector of length \code{nrow(df)}, dated data frame,
#'   \code{"quantile"} (default), or \code{"rolling_quantile"}.
#' @param tracer_bg Background specification for \code{tracer_col} (same options
#'   as \code{target_bg}). Default \code{"quantile"}.
#' @param bg_quantile Numeric in [0, 0.5). Quantile used when \code{target_bg}
#'   or \code{tracer_bg} is \code{"quantile"} or \code{"rolling_quantile"}.
#'   Default \code{0.05}.
#' @param bg_window_days Numeric. Centered rolling window width in days for
#'   \code{"rolling_quantile"}. Default \code{30.0}.
#' @param min_tracer_excess Optional positive numeric SNR floor on tracer
#'   excess; rows below this floor are masked to \code{NA}. When \code{NULL},
#'   set to the \code{tracer_floor_quantile} quantile of positive tracer excess.
#' @param tracer_floor_quantile Numeric in [0, 0.9). Quantile of positive
#'   tracer excess used when \code{min_tracer_excess = NULL}. Default
#'   \code{0.10}.
#' @param reference_tracer_excess Numeric scalar, \code{"median"} (default), or
#'   \code{"mean"} used to rescale the excess ratio back to concentration units.
#' @param tracer_normalised_col Optional column name supplying an externally
#'   normalised tracer series used to rescale the ratio instead of a constant
#'   reference excess.
#' @param chem_vars Optional character vector of photochemical/radiative
#'   covariates regressed out of \code{log(ratio)} via ridge regression.
#' @param dispersion_vars Optional character vector of dispersion covariates
#'   used to compute the out-of-fold linear dispersion-cancellation WRF
#'   diagnostic.
#' @param allow_negative_excess Logical. If \code{FALSE} (default), negative
#'   above-background target excess is clipped to zero.
#'
#' @return An object of S3 class \code{"nm_tracer_ratio_result"} containing
#'   \code{df}, \code{target_col}, \code{tracer_col}, \code{target_bg_median},
#'   \code{tracer_bg_median}, \code{reference_tracer_excess},
#'   \code{min_tracer_excess}, \code{masked_low_snr_fraction},
#'   \code{dispersion_r2_observed}, \code{dispersion_r2_normalised},
#'   \code{dispersion_wrf}, \code{trend_observed_per_year},
#'   \code{trend_normalised_per_year}, \code{trend_ratio_per_year}, and
#'   \code{warnings}.
#' @export
nm_normalise_tracer_ratio <- function(df,
                                      target = "value",
                                      tracer_col,
                                      target_bg = "quantile",
                                      tracer_bg = "quantile",
                                      bg_quantile = 0.05,
                                      bg_window_days = 30.0,
                                      min_tracer_excess = NULL,
                                      tracer_floor_quantile = 0.10,
                                      reference_tracer_excess = "median",
                                      tracer_normalised_col = NULL,
                                      chem_vars = NULL,
                                      dispersion_vars = NULL,
                                      allow_negative_excess = FALSE) {
  bq <- as.numeric(bg_quantile)[1L]
  if (!is.finite(bq) || bq < 0.0 || bq >= 0.5) {
    nm_error_config(sprintf("`bg_quantile` must lie in [0, 0.5), got %s.", format(bg_quantile)))
  }
  tfq <- as.numeric(tracer_floor_quantile)[1L]
  if (!is.finite(tfq) || tfq < 0.0 || tfq >= 0.9) {
    nm_error_config(sprintf(
      "`tracer_floor_quantile` must lie in [0, 0.9), got %s.",
      format(tracer_floor_quantile)
    ))
  }
  work <- .nm_med_ensure_dated_frame(df)
  if (!is.character(target) || length(target) != 1L || !target %in% names(work)) {
    nm_error_data(sprintf("Target column '%s' not found.", as.character(target)[1L]))
  }
  if (missing(tracer_col) || !is.character(tracer_col) || length(tracer_col) != 1L ||
      !tracer_col %in% names(work)) {
    nm_error_data(sprintf(
      "Tracer column '%s' not found.",
      if (missing(tracer_col)) "" else as.character(tracer_col)[1L]
    ))
  }
  if (identical(target, tracer_col)) {
    nm_error_config("`target` and `tracer_col` must be distinct columns.")
  }

  dates <- work$date
  y_obs <- .nm_med_as_numeric(work[[target]])
  tr_obs <- .nm_med_as_numeric(work[[tracer_col]])
  y_bg <- .nm_med_estimate_background(y_obs, dates, target_bg, bq, bg_window_days)
  tr_bg <- .nm_med_estimate_background(tr_obs, dates, tracer_bg, bq, bg_window_days)

  y_exc <- y_obs - y_bg
  if (!isTRUE(allow_negative_excess)) {
    y_exc <- ifelse(is.finite(y_exc), pmax(0.0, y_exc), NA_real_)
  }
  tr_exc <- tr_obs - tr_bg
  pos_tr <- tr_exc[is.finite(tr_exc) & tr_exc > 0.0]
  if (length(pos_tr) < 5L) {
    nm_error_data("Tracer column has fewer than 5 positive above-background observations.")
  }

  if (is.null(min_tracer_excess)) {
    floor_val <- max(
      1e-9,
      as.numeric(stats::quantile(pos_tr, probs = tfq, names = FALSE, type = 7))
    )
  } else {
    floor_val <- as.numeric(min_tracer_excess)[1L]
    if (!is.finite(floor_val) || floor_val <= 0.0) {
      nm_error_config(sprintf(
        "`min_tracer_excess` must be positive, got %s.",
        format(min_tracer_excess)
      ))
    }
  }

  valid_ratio <- is.finite(y_exc) & is.finite(tr_exc) & (tr_exc >= floor_val)
  ratio <- rep(NA_real_, nrow(work))
  ratio[valid_ratio] <- y_exc[valid_ratio] / tr_exc[valid_ratio]
  masked_frac <- as.numeric(1.0 - mean(valid_ratio))

  ratio_adj <- ratio
  if (!is.null(chem_vars) && length(chem_vars) > 0L) {
    use_chem <- as.character(chem_vars)
    use_chem <- use_chem[
      use_chem %in% names(work) &
        vapply(use_chem, function(c) c %in% names(work) && is.numeric(work[[c]]), logical(1))
    ]
    if (length(use_chem) > 0L) {
      pos_r <- valid_ratio & (ratio > 0.0)
      if (sum(pos_r) >= length(use_chem) + 10L) {
        idx_cand <- which(pos_r)
        Xc <- matrix(NA_real_, nrow = length(idx_cand), ncol = length(use_chem))
        for (j in seq_along(use_chem)) {
          Xc[, j] <- .nm_med_as_numeric(work[[use_chem[j]]])[idx_cand]
        }
        c_ok <- apply(Xc, 1L, function(r) all(is.finite(r)))
        idx_pos <- idx_cand[c_ok]
        if (length(idx_pos) >= length(use_chem) + 10L) {
          Xc_fin <- Xc[c_ok, , drop = FALSE]
          mu <- colMeans(Xc_fin)
          sd_v <- sqrt(colMeans(sweep(Xc_fin, 2L, mu, "-")^2))
          sd_v[!is.finite(sd_v) | sd_v <= 1e-12] <- 1.0
          Zc <- sweep(sweep(Xc_fin, 2L, mu, "-"), 2L, sd_v, "/")
          X_des <- cbind(1.0, Zc)
          xtx <- crossprod(X_des)
          diag(xtx)[-1L] <- diag(xtx)[-1L] + 1.0
          coef <- as.numeric(.nm_med_pinv(xtx) %*% crossprod(X_des, log(ratio[idx_pos])))
          ratio_adj[idx_pos] <- ratio[idx_pos] * exp(-as.numeric(Zc %*% coef[-1L]))
        }
      }
    }
  }

  if (is.numeric(reference_tracer_excess) && length(reference_tracer_excess) == 1L) {
    ref_exc <- as.numeric(reference_tracer_excess)
  } else if (is.character(reference_tracer_excess) && length(reference_tracer_excess) == 1L &&
             reference_tracer_excess %in% c("median", "mean")) {
    src_tr <- if (any(valid_ratio)) tr_exc[valid_ratio] else pos_tr
    ref_exc <- if (reference_tracer_excess == "median") {
      as.numeric(stats::median(src_tr))
    } else {
      as.numeric(mean(src_tr))
    }
  } else {
    nm_error_config(sprintf(
      "`reference_tracer_excess` must be a float, 'median', or 'mean'; got '%s'.",
      paste(as.character(reference_tracer_excess), collapse = ", ")
    ))
  }

  if (!is.null(tracer_normalised_col)) {
    if (!is.character(tracer_normalised_col) || length(tracer_normalised_col) != 1L ||
        !tracer_normalised_col %in% names(work)) {
      nm_error_data(sprintf(
        "Column '%s' not found in DataFrame.",
        as.character(tracer_normalised_col)[1L]
      ))
    }
    scale_arr <- pmax(0.0, .nm_med_as_numeric(work[[tracer_normalised_col]]) - tr_bg)
  } else {
    scale_arr <- rep(ref_exc, nrow(work))
  }

  y_norm <- y_bg + ratio_adj * scale_arr
  out_df <- data.frame(
    date = dates,
    observed = y_obs,
    tracer = tr_obs,
    target_bg = y_bg,
    tracer_bg = tr_bg,
    target_excess = y_exc,
    tracer_excess = tr_exc,
    ratio = ratio_adj,
    normalised = y_norm,
    stringsAsFactors = FALSE
  )

  disp_r2_obs <- NULL
  disp_r2_norm <- NULL
  disp_wrf <- NULL
  if (!is.null(dispersion_vars) && length(dispersion_vars) > 0L) {
    d_cols <- as.character(dispersion_vars)
    d_cols <- d_cols[
      d_cols %in% names(work) &
        vapply(d_cols, function(c) c %in% names(work) && is.numeric(work[[c]]), logical(1))
    ]
    if (length(d_cols) > 0L) {
      Xd <- matrix(NA_real_, nrow = nrow(work), ncol = length(d_cols))
      for (j in seq_along(d_cols)) {
        Xd[, j] <- .nm_med_as_numeric(work[[d_cols[j]]])
      }
      ok_d <- apply(Xd, 1L, function(r) all(is.finite(r))) &
        is.finite(y_obs) & is.finite(y_norm)
      if (sum(ok_d) >= 20L) {
        disp_r2_obs <- .nm_med_oof_linear_r2(Xd[ok_d, , drop = FALSE], y_obs[ok_d])
        disp_r2_norm <- .nm_med_oof_linear_r2(Xd[ok_d, , drop = FALSE], y_norm[ok_d])
        if (is.finite(disp_r2_obs) && is.finite(disp_r2_norm) && disp_r2_obs > 1e-6) {
          disp_wrf <- as.numeric(1.0 - disp_r2_norm / disp_r2_obs)
        }
      }
    }
  }

  warn_list <- character(0)
  if (masked_frac > 0.30) {
    warn_list <- c(warn_list, sprintf(
      "%.1f%% of rows were masked due to low tracer excess (< %.4g); check tracer background or lower `min_tracer_excess`.",
      100.0 * masked_frac, floor_val
    ))
  }
  if (!is.null(disp_wrf) && is.finite(disp_wrf) && disp_wrf < 0.30) {
    warn_list <- c(warn_list, sprintf(
      "Low dispersion cancellation WRF (%.1f%%): the tracer and target may not share the same source footprint or dispersion regime.",
      100.0 * disp_wrf
    ))
  }

  structure(
    list(
      df = out_df,
      target_col = target,
      tracer_col = tracer_col,
      target_bg_median = as.numeric(stats::median(y_bg, na.rm = TRUE)),
      tracer_bg_median = as.numeric(stats::median(tr_bg, na.rm = TRUE)),
      reference_tracer_excess = ref_exc,
      min_tracer_excess = floor_val,
      masked_low_snr_fraction = masked_frac,
      dispersion_r2_observed = disp_r2_obs,
      dispersion_r2_normalised = disp_r2_norm,
      dispersion_wrf = disp_wrf,
      trend_observed_per_year = .nm_med_safe_theil_sen_per_year(out_df[["observed"]], dates = dates),
      trend_normalised_per_year = .nm_med_safe_theil_sen_per_year(out_df[["normalised"]], dates = dates),
      trend_ratio_per_year = .nm_med_safe_theil_sen_per_year(out_df[["ratio"]], dates = dates),
      warnings = warn_list
    ),
    class = "nm_tracer_ratio_result"
  )
}


# ---------------------------------------------------------------------------
# S3 Methods
# ---------------------------------------------------------------------------

.nm_med_fmt_signed <- function(v) {
  if (is.null(v) || length(v) != 1L || !is.finite(v)) return("NA")
  sprintf("%+.4g", as.numeric(v))
}

.nm_med_fmt_num <- function(v) {
  if (is.null(v) || length(v) != 1L || !is.finite(v)) return("NA")
  sprintf("%.4g", as.numeric(v))
}

.nm_med_or_na <- function(v) {
  if (is.null(v) || length(v) == 0L) NA_real_ else as.numeric(v)[1L]
}

#' Print a Path-Conditional Deweathering Result
#'
#' @param x An \code{nm_path_conditional_result} object returned by
#'   \code{\link{nm_normalise_path_conditional}}.
#' @param ... Ignored.
#'
#' @return Invisibly returns \code{x}.
#' @export
print.nm_path_conditional_result <- function(x, ...) {
  lines <- c(
    sprintf("Path-Conditional Deweathering (%s, k=%d)", x$method, x$conditional_k),
    sprintf("  Dispersion vars resampled : %s", paste(x$dispersion_vars, collapse = ", ")),
    sprintf("  Thermal vars conditioned  : %s", paste(x$thermal_vars, collapse = ", "))
  )
  if (length(x$activity_vars) > 0L) {
    lines <- c(lines, sprintf(
      "  Front-door mediators fixed: %s", paste(x$activity_vars, collapse = ", ")
    ))
  }
  tr_line <- sprintf(
    "  Annual trends (Theil-Sen) : observed=%s/yr, Estimand A (disp-only)=%s/yr",
    .nm_med_fmt_signed(x$trend_observed_per_year),
    .nm_med_fmt_signed(x$trend_dispersion_per_year)
  )
  if (!is.null(x$trend_mediated_per_year) && is.finite(x$trend_mediated_per_year)) {
    tr_line <- paste0(tr_line, sprintf(
      ", Estimand C (mediated)=%s/yr", .nm_med_fmt_signed(x$trend_mediated_per_year)
    ))
  }
  if (!is.null(x$trend_full_per_year) && !is.null(x$trend_divergence_per_year)) {
    tr_line <- paste0(tr_line, sprintf(
      ", Estimand B (full)=%s/yr (Delta=%s/yr)",
      .nm_med_fmt_signed(x$trend_full_per_year),
      .nm_med_fmt_signed(x$trend_divergence_per_year)
    ))
  }
  lines <- c(lines, tr_line)
  if (!is.null(x$thermal_variance_share) && is.finite(x$thermal_variance_share)) {
    lines <- c(lines, sprintf(
      "  Thermal-path divergence   : %.1f%% of observed variance (Estimand A - Estimand B)",
      100.0 * x$thermal_variance_share
    ))
  }
  sup <- x$conditional_support
  lines <- c(lines, sprintf(
    "  Conditional A2 support    : k=%s, pool_frac=%.3f, p95_std_dist=%.2f",
    as.character(sup$k),
    as.numeric(sup$effective_pool_fraction),
    as.numeric(sup$p95_knn_distance)
  ))
  if (length(x$warnings) > 0L) {
    lines <- c(lines, paste0("  Warnings: ", paste(x$warnings, collapse = "; ")))
  }
  cat(paste(lines, collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' Summarise a Path-Conditional Deweathering Result
#'
#' @param object An \code{nm_path_conditional_result} object.
#' @param ... Ignored.
#'
#' @return A one-row data frame of key estimand trends and conditional support
#'   metrics.
#' @export
summary.nm_path_conditional_result <- function(object, ...) {
  sup <- object$conditional_support
  data.frame(
    method = as.character(object$method),
    conditional_k = as.integer(object$conditional_k),
    n_obs = as.integer(nrow(object$df)),
    trend_observed_per_year = .nm_med_or_na(object$trend_observed_per_year),
    trend_dispersion_per_year = .nm_med_or_na(object$trend_dispersion_per_year),
    trend_full_per_year = .nm_med_or_na(object$trend_full_per_year),
    trend_divergence_per_year = .nm_med_or_na(object$trend_divergence_per_year),
    trend_mediated_per_year = .nm_med_or_na(object$trend_mediated_per_year),
    thermal_variance_share = .nm_med_or_na(object$thermal_variance_share),
    effective_pool_fraction = .nm_med_or_na(sup$effective_pool_fraction),
    p95_knn_distance = .nm_med_or_na(sup$p95_knn_distance),
    support_ok = isTRUE(sup$support_ok),
    n_warnings = as.integer(length(object$warnings)),
    stringsAsFactors = FALSE
  )
}

#' Extract a Data Frame from a Path-Conditional Deweathering Result
#'
#' @param x An \code{nm_path_conditional_result} object.
#' @param row.names Optional row names passed to the returned data frame.
#' @param optional Ignored (included for generic compatibility).
#' @param estimand Optional character string: \code{NULL} (default) returns the
#'   full result table \code{x$df}; \code{"dispersion"}, \code{"full"}, or
#'   \code{"mediated"} returns a standard \code{date}/\code{observed}/
#'   \code{normalised} normet frame for the selected estimand (plus any present
#'   diagnostic columns).
#' @param ... Ignored.
#'
#' @return A data frame.
#' @export
as.data.frame.nm_path_conditional_result <- function(x, row.names = NULL,
                                                     optional = FALSE,
                                                     estimand = NULL, ...) {
  if (is.null(estimand)) {
    out <- x$df
  } else {
    col_map <- c(
      dispersion = "dispersion_normalised",
      full = "full_normalised",
      mediated = "mediated_normalised"
    )
    if (!is.character(estimand) || length(estimand) != 1L || !estimand %in% names(col_map)) {
      nm_error_config(sprintf(
        "`estimand` must be 'dispersion', 'full', or 'mediated', got '%s'.",
        paste(as.character(estimand), collapse = ", ")
      ))
    }
    col <- unname(col_map[[estimand]])
    if (!col %in% names(x$df)) {
      nm_error_config(sprintf(
        "Estimand '%s' is unavailable (column '%s' was not computed).",
        estimand, col
      ))
    }
    out <- data.frame(
      date = x$df$date,
      observed = as.numeric(x$df[["observed"]]),
      normalised = as.numeric(x$df[[col]]),
      stringsAsFactors = FALSE
    )
    extras <- c(
      "factual", "paired", "thermal_divergence",
      "direct_thermal_effect", "thermal_kink_effect"
    )
    for (ex in extras) {
      if (ex %in% names(x$df)) {
        out[[ex]] <- as.numeric(x$df[[ex]])
      }
    }
  }
  if (!is.null(row.names)) row.names(out) <- row.names
  out
}


#' Print a Thermal Mediation Audit
#'
#' @param x An \code{nm_thermal_mediation_audit} object returned by
#'   \code{\link{nm_audit_thermal_mediation}}.
#' @param ... Ignored.
#'
#' @return Invisibly returns \code{x}.
#' @export
print.nm_thermal_mediation_audit <- function(x, ...) {
  lines <- c(
    sprintf("Thermal Mediation Audit (RKD/HDD, n=%d, HAC lags=%d)", x$n_obs, x$hac_lags),
    sprintf("  Target=%s, Temp=%s (detected %s)", x$target_col, x$temp_col, x$temp_unit_detected),
    sprintf(
      "  Heating kink (T < %.1f C): slope=%s +/- %s (z=%+.2f, p=%s)",
      x$heating_base_c,
      .nm_med_fmt_signed(x$heating_kink_slope),
      .nm_med_fmt_num(x$heating_kink_se),
      x$heating_kink_z,
      .nm_med_fmt_num(x$heating_kink_p_value)
    ),
    sprintf(
      "  Smooth direct T slope   : %s +/- %s /C",
      .nm_med_fmt_signed(x$smooth_temp_slope),
      .nm_med_fmt_num(x$smooth_temp_se)
    ),
    sprintf(
      "  HDD share of thermal var: %.1f%% (thermal R^2=%.3f)",
      100.0 * x$hdd_variance_share,
      x$thermal_signal_r2
    )
  )
  if (!is.null(x$warm_base_c) && !is.null(x$warm_kink_slope)) {
    lines <- c(lines, sprintf(
      "  Warm kink (T > %.1f C)   : slope=%s +/- %s (p=%s)",
      x$warm_base_c,
      .nm_med_fmt_signed(x$warm_kink_slope),
      .nm_med_fmt_num(if (is.null(x$warm_kink_se)) 0.0 else x$warm_kink_se),
      .nm_med_fmt_num(x$warm_kink_p_value)
    ))
  }
  if (!is.null(x$rdd_jump)) {
    lines <- c(lines, sprintf(
      "  Heating-switch RDD jump : %s +/- %s (p=%s)",
      .nm_med_fmt_signed(x$rdd_jump),
      .nm_med_fmt_num(if (is.null(x$rdd_se)) 0.0 else x$rdd_se),
      .nm_med_fmt_num(x$rdd_p_value)
    ))
  }
  lines <- c(lines, sprintf("  Over-adjustment risk    : %s", toupper(x$over_adjustment_risk)))
  if (length(x$warnings) > 0L) {
    lines <- c(lines, paste0("  Warnings: ", paste(x$warnings, collapse = "; ")))
  }
  cat(paste(lines, collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' Summarise a Thermal Mediation Audit
#'
#' @param object An \code{nm_thermal_mediation_audit} object.
#' @param ... Ignored.
#'
#' @return A one-row data frame containing all scalar audit statistics and the
#'   \code{over_adjustment_risk} verdict.
#' @export
summary.nm_thermal_mediation_audit <- function(object, ...) {
  data.frame(
    n_obs = as.integer(object$n_obs),
    target_col = as.character(object$target_col),
    temp_col = as.character(object$temp_col),
    temp_unit_detected = as.character(object$temp_unit_detected),
    heating_base_c = .nm_med_or_na(object$heating_base_c),
    heating_kink_slope = .nm_med_or_na(object$heating_kink_slope),
    heating_kink_se = .nm_med_or_na(object$heating_kink_se),
    heating_kink_z = .nm_med_or_na(object$heating_kink_z),
    heating_kink_p_value = .nm_med_or_na(object$heating_kink_p_value),
    smooth_temp_slope = .nm_med_or_na(object$smooth_temp_slope),
    smooth_temp_se = .nm_med_or_na(object$smooth_temp_se),
    warm_base_c = .nm_med_or_na(object$warm_base_c),
    warm_kink_slope = .nm_med_or_na(object$warm_kink_slope),
    warm_kink_se = .nm_med_or_na(object$warm_kink_se),
    warm_kink_p_value = .nm_med_or_na(object$warm_kink_p_value),
    hdd_variance_share = .nm_med_or_na(object$hdd_variance_share),
    thermal_signal_r2 = .nm_med_or_na(object$thermal_signal_r2),
    hac_lags = as.integer(object$hac_lags),
    rdd_jump = .nm_med_or_na(object$rdd_jump),
    rdd_se = .nm_med_or_na(object$rdd_se),
    rdd_p_value = .nm_med_or_na(object$rdd_p_value),
    over_adjustment_risk = as.character(object$over_adjustment_risk),
    n_warnings = as.integer(length(object$warnings)),
    stringsAsFactors = FALSE
  )
}


#' Print a Tracer-Ratio Normalisation Result
#'
#' @param x An \code{nm_tracer_ratio_result} object returned by
#'   \code{\link{nm_normalise_tracer_ratio}}.
#' @param ... Ignored.
#'
#' @return Invisibly returns \code{x}.
#' @export
print.nm_tracer_ratio_result <- function(x, ...) {
  lines <- c(
    sprintf("Conservative Tracer-Ratio Deweathering (%s / %s)", x$target_col, x$tracer_col),
    sprintf(
      "  Backgrounds (median)    : target=%s, tracer=%s",
      .nm_med_fmt_num(x$target_bg_median),
      .nm_med_fmt_num(x$tracer_bg_median)
    ),
    sprintf(
      "  Ref tracer excess       : %s (floor=%s, masked=%.1f%%)",
      .nm_med_fmt_num(x$reference_tracer_excess),
      .nm_med_fmt_num(x$min_tracer_excess),
      100.0 * x$masked_low_snr_fraction
    ),
    sprintf(
      "  Annual trends (Theil-Sen): observed=%s/yr, normalised=%s/yr, ratio=%s/yr",
      .nm_med_fmt_signed(x$trend_observed_per_year),
      .nm_med_fmt_signed(x$trend_normalised_per_year),
      .nm_med_fmt_signed(x$trend_ratio_per_year)
    )
  )
  if (!is.null(x$dispersion_wrf) && is.finite(x$dispersion_wrf)) {
    lines <- c(lines, sprintf(
      "  Dispersion cancellation : WRF=%.1f%% (R^2 %.3f -> %.3f)",
      100.0 * x$dispersion_wrf,
      as.numeric(x$dispersion_r2_observed),
      as.numeric(x$dispersion_r2_normalised)
    ))
  }
  if (length(x$warnings) > 0L) {
    lines <- c(lines, paste0("  Warnings: ", paste(x$warnings, collapse = "; ")))
  }
  cat(paste(lines, collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' Summarise a Tracer-Ratio Normalisation Result
#'
#' @param object An \code{nm_tracer_ratio_result} object.
#' @param ... Ignored.
#'
#' @return A one-row data frame containing scalar background, SNR masking,
#'   dispersion-cancellation WRF, and annual trend metrics.
#' @export
summary.nm_tracer_ratio_result <- function(object, ...) {
  data.frame(
    target_col = as.character(object$target_col),
    tracer_col = as.character(object$tracer_col),
    n_obs = as.integer(nrow(object$df)),
    target_bg_median = .nm_med_or_na(object$target_bg_median),
    tracer_bg_median = .nm_med_or_na(object$tracer_bg_median),
    reference_tracer_excess = .nm_med_or_na(object$reference_tracer_excess),
    min_tracer_excess = .nm_med_or_na(object$min_tracer_excess),
    masked_low_snr_fraction = .nm_med_or_na(object$masked_low_snr_fraction),
    dispersion_r2_observed = .nm_med_or_na(object$dispersion_r2_observed),
    dispersion_r2_normalised = .nm_med_or_na(object$dispersion_r2_normalised),
    dispersion_wrf = .nm_med_or_na(object$dispersion_wrf),
    trend_observed_per_year = .nm_med_or_na(object$trend_observed_per_year),
    trend_normalised_per_year = .nm_med_or_na(object$trend_normalised_per_year),
    trend_ratio_per_year = .nm_med_or_na(object$trend_ratio_per_year),
    n_warnings = as.integer(length(object$warnings)),
    stringsAsFactors = FALSE
  )
}

#' Extract a Data Frame from a Tracer-Ratio Normalisation Result
#'
#' @param x An \code{nm_tracer_ratio_result} object.
#' @param row.names Optional row names passed to the returned data frame.
#' @param optional Ignored (included for generic compatibility).
#' @param compact Logical. If \code{TRUE}, return only the standard normet
#'   columns \code{date}, \code{observed}, \code{normalised}, and \code{ratio}.
#'   Default \code{FALSE} returns all columns of \code{x$df}.
#' @param ... Ignored.
#'
#' @return A data frame.
#' @export
as.data.frame.nm_tracer_ratio_result <- function(x, row.names = NULL,
                                                 optional = FALSE,
                                                 compact = FALSE, ...) {
  out <- if (isTRUE(compact)) {
    x$df[, c("date", "observed", "normalised", "ratio"), drop = FALSE]
  } else {
    x$df
  }
  if (!is.null(row.names)) row.names(out) <- row.names
  out
}
