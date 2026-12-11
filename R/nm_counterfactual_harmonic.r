# Econometric Harmonic and Calendar Counterfactual Inference
#
# Ported from Python normet counterfactual/harmonic.py
# Provides:
#   nm_harmonic_counterfactual - specification for the harmonic BAU model
#   nm_harmonic_fit            - fit the calendar/Fourier Ridge model
#   nm_harmonic_predict        - extrapolate the business-as-usual baseline
#   nm_harmonic_evaluate       - counterfactual impact with predictive bounds
#
# The model combines a 168-cell day-of-week x hour interaction, a linear
# fleet-modernisation trend, annual Fourier harmonics, an optional bank-holiday
# indicator, and optional standardised meteorological covariates. The Ridge
# penalty can be chosen by time-blocked cross-validation.

# The standard normal's 90th percentile: a two-sided 80% band, which is what
# `counterfactual_p10` / `counterfactual_p90` name.
.nm_harmonic_z90 <- 1.2815515655446004

# Shared denominator floor for percentage impact / bias metrics.
.nm_harmonic_pct_denom_floor <- 1e-3

# Linear pre-intervention residual separability audit (matching normet-py's
# counterfactual_separability_audit(..., nonlinear = FALSE, n_boot = 0)).
.nm_harmonic_pre_audit <- function(y_obs, y_fact, X_met) {
  y_o <- as.numeric(y_obs)
  y_f <- as.numeric(y_fact)
  X <- as.matrix(X_met)
  if (ncol(X) == 0L || nrow(X) != length(y_o)) {
    return(list(pre_rc_score_linear = NaN, pre_rho_lb_raw = NaN))
  }
  ok <- is.finite(y_o) & is.finite(y_f) & rowSums(!is.finite(X)) == 0L
  n_ok <- sum(ok)
  if (n_ok < 10L) {
    return(list(pre_rc_score_linear = NaN, pre_rho_lb_raw = NaN))
  }
  yo <- y_o[ok]
  yf <- y_f[ok]
  Xm <- X[ok, , drop = FALSE]

  all_idx <- seq_len(n_ok)
  folds <- list()
  if (n_ok >= 15L) {
    n_f <- min(3L, n_ok %/% 5L)
    edges <- as.integer(floor(seq(0, n_ok, length.out = n_f + 1L)))
    for (fi in seq_len(n_f)) {
      s_i <- edges[fi] + 1L
      e_i <- edges[fi + 1L]
      if (e_i >= s_i && (s_i > 1L || e_i < n_ok)) {
        te <- s_i:e_i
        tr <- setdiff(all_idx, te)
        folds[[length(folds) + 1L]] <- list(train = tr, test = te)
      }
    }
  }
  if (length(folds) == 0L) {
    folds <- list(list(train = all_idx, test = all_idx))
  }

  oof_ridge <- function(X_in, y_in) {
    n <- length(y_in)
    oof <- rep(NA_real_, n)
    if (n < 3L || ncol(X_in) == 0L) return(oof)
    for (fd in folds) {
      tr <- fd$train
      te <- fd$test
      if (length(tr) == 0L || length(te) == 0L) next
      x_tr <- X_in[tr, , drop = FALSE]
      x_te <- X_in[te, , drop = FALSE]
      mu <- colMeans(x_tr)
      sd_x <- apply(x_tr, 2, function(v) sqrt(mean((v - mean(v))^2)))
      sd_x[!is.finite(sd_x) | sd_x <= 1e-12] <- 1.0
      d_tr <- cbind(1.0, sweep(sweep(x_tr, 2, mu, "-"), 2, sd_x, "/"))
      d_te <- cbind(1.0, sweep(sweep(x_te, 2, mu, "-"), 2, sd_x, "/"))
      gram <- crossprod(d_tr)
      reg <- diag(nrow(gram)) * 1e-6
      reg[1L, 1L] <- 0.0
      rhs <- crossprod(d_tr, y_in[tr])
      beta <- tryCatch(
        as.numeric(solve(gram + reg, rhs)),
        error = function(e) as.numeric(qr.solve(gram + reg, rhs))
      )
      oof[te] <- as.numeric(d_te %*% beta)
    }
    oof
  }

  r_raw <- yo - yf
  e0 <- mean(r_raw^2)
  rc_lin <- if (e0 <= 1e-12) {
    0.0
  } else {
    c_lin <- oof_ridge(Xm, r_raw)
    m <- is.finite(r_raw) & is.finite(c_lin)
    if (!any(m)) {
      0.0
    } else {
      e0_m <- mean(r_raw[m]^2)
      if (e0_m <= 1e-12) 0.0 else max(0.0, (e0_m - mean((r_raw[m] - c_lin[m])^2)) / max(e0_m, 1e-12))
    }
  }

  r2_target <- r_raw^2
  best_v <- oof_ridge(Xm, r2_target)
  m2 <- is.finite(r2_target) & is.finite(best_v)
  best_r2 <- if (!any(m2)) {
    NA_real_
  } else {
    sst <- sum((r2_target[m2] - mean(r2_target[m2]))^2)
    if (sst <= 1e-12) 0.0 else 1.0 - sum((r2_target[m2] - best_v[m2])^2) / sst
  }
  rho_lb <- if (!is.finite(best_r2) || best_r2 <= 0.0 || !any(m2)) {
    0.0
  } else {
    sh <- sqrt(pmax(best_v[m2], 0.0))
    min(max(2.0 * mean((sh - mean(sh))^2) / max(mean(r_raw[m2]^2), 1e-12), 0.0), 2.0)
  }

  list(
    pre_rc_score_linear = round(as.numeric(rc_lin), 4),
    pre_rho_lb_raw = round(as.numeric(rho_lb), 4)
  )
}

# A vector of timestamps from a data.frame column, a named numeric vector, or
# a POSIXct vector. `as.POSIXct()` on a Date is midnight UTC.
.nm_harmonic_times <- function(x) {
  if (inherits(x, "POSIXct")) return(x)
  if (inherits(x, "Date")) return(as.POSIXct(x))
  ts <- suppressWarnings(as.POSIXct(as.character(x)))
  if (any(is.na(ts))) {
    stop("Timestamps could not be parsed.", call. = FALSE)
  }
  ts
}

# A numeric series and its timestamps, sorted by time. `series` may be a
# data.frame with `date_col` and `value_col`, or a named numeric vector whose
# names are timestamps.
.nm_harmonic_series <- function(series, date_col = "date", value_col = "value") {
  if (is.data.frame(series)) {
    if (!date_col %in% names(series)) {
      stop(sprintf("`series` has no '%s' column of timestamps.", date_col), call. = FALSE)
    }
    if (!value_col %in% names(series)) {
      num <- names(series)[vapply(series, is.numeric, logical(1))]
      if (length(num) == 0L) {
        stop(sprintf("`series` has no numeric '%s' column.", value_col), call. = FALSE)
      }
      value_col <- num[1]
    }
    index <- .nm_harmonic_times(series[[date_col]])
    values <- suppressWarnings(as.numeric(series[[value_col]]))
  } else if (is.numeric(series)) {
    if (is.null(names(series))) {
      stop("A numeric `series` must be named with timestamps.", call. = FALSE)
    }
    index <- .nm_harmonic_times(names(series))
    values <- as.numeric(series)
  } else {
    stop("`series` must be a data.frame or a named numeric vector.", call. = FALSE)
  }
  ord <- order(index)
  list(index = index[ord], values = values[ord])
}

# Linear interpolation of interior gaps, then backward/forward fill, then 0 -
# the R counterpart of pandas' interpolate().bfill().ffill().fillna(0).
.nm_harmonic_fill <- function(x, times) {
  x <- as.numeric(x)
  ok <- is.finite(x)
  if (!any(ok)) return(rep(0, length(x)))
  if (sum(ok) < length(x) && sum(ok) >= 2L) {
    x <- stats::approx(as.numeric(times[ok]), x[ok], xout = as.numeric(times), rule = 1)$y
  }
  ok <- is.finite(x)
  if (!any(ok)) return(rep(0, length(x)))
  # Forward fill, then backward fill for leading gaps.
  last <- NA_real_
  for (i in seq_along(x)) {
    if (is.finite(x[i])) last <- x[i] else if (is.finite(last)) x[i] <- last
  }
  nxt <- NA_real_
  for (i in rev(seq_along(x))) {
    if (is.finite(x[i])) nxt <- x[i] else if (is.finite(nxt)) x[i] <- nxt
  }
  x[!is.finite(x)] <- 0
  x
}

# Covariates aligned to `times`: a data.frame with a `date_col` timestamp
# column (or timestamp rownames). Returns a list with names, aligned matrix
# and the raw (unstandardised) matrix.
.nm_harmonic_covariates <- function(covariates, times, date_col = "date",
                                    names_in = NULL) {
  if (is.null(covariates)) return(NULL)
  if (!is.data.frame(covariates)) {
    stop("`covariates` must be a data.frame indexed by timestamp.", call. = FALSE)
  }
  if (date_col %in% names(covariates)) {
    cov_times <- .nm_harmonic_times(covariates[[date_col]])
    block <- covariates[, setdiff(names(covariates), date_col), drop = FALSE]
  } else {
    rn <- rownames(covariates)
    if (is.null(rn)) {
      stop("`covariates` needs a timestamp column or timestamp rownames.", call. = FALSE)
    }
    cov_times <- .nm_harmonic_times(rn)
    block <- covariates
  }
  if (is.null(names_in)) names_in <- names(block)
  missing <- setdiff(names_in, names(block))
  if (length(missing) > 0L) {
    stop(sprintf("covariates missing required column(s): %s",
                 paste(missing, collapse = ", ")), call. = FALSE)
  }
  ord <- order(cov_times)
  cov_times <- cov_times[ord]
  aligned <- matrix(NA_real_, nrow = length(times), ncol = length(names_in),
    dimnames = list(NULL, names_in))
  for (j in seq_along(names_in)) {
    raw <- suppressWarnings(as.numeric(block[[names_in[j]]][ord]))
    # Timestamps in `times` may repeat; match the first occurrence.
    pos <- match(as.numeric(times), as.numeric(cov_times))
    vals <- rep(NA_real_, length(times))
    found <- !is.na(pos)
    vals[found] <- raw[pos[found]]
    aligned[, j] <- .nm_harmonic_fill(vals, times)
  }
  aligned
}

# Fit the covariate scaler on `times`: training means and population SDs.
.nm_harmonic_cov_scaler <- function(covariates, times, date_col = "date",
                                    names_in) {
  raw <- .nm_harmonic_covariates(covariates, times,
    date_col = date_col, names_in = names_in)
  mu <- colMeans(raw)
  sd0 <- apply(raw, 2, function(v) sqrt(mean((v - mean(v))^2)))
  sd0[!is.finite(sd0) | sd0 <= 1e-8] <- 1
  list(mean = mu, sd = sd0)
}

# The 168-cell day-of-week x hour category index (1 = Monday 00:00).
.nm_harmonic_dow_hour <- function(times) {
  lt <- as.POSIXlt(times)
  dow <- (lt$wday + 6L) %% 7L
  dow * 24L + lt$hour + 1L
}

# Build the feature matrix in the Python model's column order.
.nm_harmonic_features <- function(model, times, t0_timestamp, covariates = NULL,
                                  covariate_names = character(0),
                                  cov_mean = NULL, cov_std = NULL,
                                  date_col = "date") {
  times <- .nm_harmonic_times(times)
  lt <- as.POSIXlt(times)
  n <- length(times)
  cols <- list()
  nms <- character(0)

  # 1. 168-D day-of-week x hour dummies, first category dropped.
  cat_idx <- .nm_harmonic_dow_hour(times)
  for (k in 2:168) {
    nms <- c(nms, sprintf("dh_dow_%d_h_%02d", (k - 1L) %/% 24L, (k - 1L) %% 24L))
    cols[[length(cols) + 1L]] <- as.numeric(cat_idx == k)
  }

  # 2. Linear fleet-modernisation trend.
  if (isTRUE(model$include_trend)) {
    hours_since_t0 <- as.numeric(difftime(times, t0_timestamp, units = "hours"))
    nms <- c(nms, "linear_trend")
    cols[[length(cols) + 1L]] <- hours_since_t0 / 8766
  }

  # 3. Annual and semi-annual Fourier harmonics.
  day_of_year <- lt$yday + 1 + lt$hour / 24
  for (k in seq_len(as.integer(model$n_harmonics))) {
    nms <- c(nms, paste0("fourier_sin_", k), paste0("fourier_cos_", k))
    cols[[length(cols) + 1L]] <- sin(2 * pi * k * day_of_year / 365.25)
    cols[[length(cols) + 1L]] <- cos(2 * pi * k * day_of_year / 365.25)
  }

  # 4. Bank-holiday adjustment.
  if (length(model$bank_holidays) > 0L) {
    nms <- c(nms, "is_bank_holiday")
    cols[[length(cols) + 1L]] <- as.numeric(as.Date(times) %in% model$bank_holidays)
  }

  # 5. External meteorological / transport covariates.
  if (!is.null(covariates) && length(covariate_names) > 0L) {
    raw <- .nm_harmonic_covariates(covariates, times,
      date_col = date_col, names_in = covariate_names)
    if (isTRUE(model$standardize_covariates) && !is.null(cov_mean) && !is.null(cov_std)) {
      raw <- sweep(sweep(raw, 2, cov_mean, "-"), 2, cov_std, "/")
    }
    for (j in seq_along(covariate_names)) {
      nms <- c(nms, paste0("cov_", covariate_names[j]))
      cols[[length(cols) + 1L]] <- raw[, j]
      if (isTRUE(model$quadratic_covariates)) {
        nms <- c(nms, paste0("cov_sq_", covariate_names[j]))
        cols[[length(cols) + 1L]] <- raw[, j]^2
      }
    }
  }

  X <- if (length(cols) > 0L) do.call(cbind, cols) else matrix(numeric(0), n, 0)
  colnames(X) <- nms
  X[!is.finite(X)] <- 0
  X
}

# Closed-form Ridge with an unpenalised intercept: center X and y, solve
# (Xc'Xc + alpha I) coef = Xc'yc, intercept = ybar - xbar' coef.
.nm_ridge_fit <- function(X, y, alpha) {
  X <- as.matrix(X)
  y <- as.numeric(y)
  x_mu <- colMeans(X)
  y_mu <- mean(y)
  Xc <- sweep(X, 2, x_mu, "-")
  yc <- y - y_mu
  A <- crossprod(Xc) + diag(as.numeric(alpha), ncol(X))
  b <- crossprod(Xc, yc)
  coef <- tryCatch(as.numeric(solve(A, b)),
    error = function(e) as.numeric(qr.solve(A, b)))
  list(intercept = as.numeric(y_mu - sum(x_mu * coef)), coef = coef)
}

.nm_ridge_predict <- function(fit, X) {
  as.numeric(fit$intercept + as.matrix(X) %*% fit$coef)
}

# np.array_split: k contiguous blocks, the first (n %% k) one row longer.
.nm_array_split <- function(n, k) {
  k <- max(1L, as.integer(k))
  base <- n %/% k
  rem <- n %% k
  sizes <- rep(base, k)
  if (rem > 0L) sizes[seq_len(rem)] <- sizes[seq_len(rem)] + 1L
  ends <- cumsum(sizes)
  starts <- c(1L, utils::head(ends, -1L) + 1L)
  lapply(seq_len(k), function(i) if (sizes[i] > 0L) seq.int(starts[i], ends[i]) else integer(0))
}

#' Harmonic and Calendar Counterfactual Model
#'
#' A business-as-usual counterfactual for a time series with strong
#' calendar structure: the feature set is a 168-cell day-of-week x hour
#' interaction, a linear fleet-modernisation trend, annual Fourier
#' harmonics, an optional bank-holiday indicator and optional standardised
#' meteorological covariates, fitted by Ridge regression. The penalty can be
#' selected by time-blocked cross-validation (\code{alpha_ridge = "auto"}),
#' which respects the series' serial order rather than shuffling it.
#'
#' The constructor returns a specification; \code{\link{nm_harmonic_fit}}
#' fits it, \code{\link{nm_harmonic_predict}} extrapolates the baseline and
#' \code{\link{nm_harmonic_evaluate}} computes the intervention impact with
#' predictive bounds.
#'
#' @param n_harmonics Number of annual Fourier harmonics. Default 4.
#' @param alpha_ridge Ridge penalty; a non-negative number, or
#'        \code{"auto"} for time-blocked cross-validation. Default 1.
#' @param include_trend Whether to include the linear time trend.
#'        Default TRUE.
#' @param bank_holidays Optional vector of holiday dates (Date or
#'        character) for an \code{is_bank_holiday} indicator.
#' @param alpha_grid Optional penalty grid for \code{"auto"}; defaults to
#'        15 log-spaced values from 0.01 to 1000.
#' @param cv_folds Maximum number of time blocks in the penalty search.
#'        Default 5.
#' @param standardize_covariates Whether to standardise covariates.
#'        Default TRUE.
#' @param quadratic_covariates Whether to add squared covariates.
#'        Default FALSE.
#'
#' @return A list of class \code{nm_harmonic_counterfactual}.
#' @seealso \code{\link{nm_harmonic_fit}}, \code{\link{nm_harmonic_evaluate}}.
#' @export
nm_harmonic_counterfactual <- function(n_harmonics = 4L, alpha_ridge = 1.0,
                                       include_trend = TRUE, bank_holidays = NULL,
                                       alpha_grid = NULL, cv_folds = 5L,
                                       standardize_covariates = TRUE,
                                       quadratic_covariates = FALSE) {
  if (is.character(alpha_ridge)) {
    if (tolower(alpha_ridge[1]) != "auto") {
      stop(sprintf("alpha_ridge must be numeric >= 0 or 'auto', got '%s'",
                   alpha_ridge[1]), call. = FALSE)
    }
    alpha_ridge <- "auto"
  } else {
    alpha_ridge <- as.numeric(alpha_ridge)
    if (is.na(alpha_ridge) || alpha_ridge < 0) {
      stop(sprintf("alpha_ridge must be non-negative, got %s", format(alpha_ridge)),
        call. = FALSE)
    }
  }
  cv_folds <- as.integer(cv_folds)
  if (is.na(cv_folds) || cv_folds < 2L) {
    stop(sprintf("cv_folds must be >= 2, got %s", format(cv_folds)), call. = FALSE)
  }
  holidays <- if (is.null(bank_holidays) || length(bank_holidays) == 0L) {
    as.Date(character(0))
  } else {
    unique(as.Date(bank_holidays))
  }
  structure(list(
    n_harmonics = as.integer(n_harmonics),
    alpha_ridge = alpha_ridge,
    include_trend = isTRUE(include_trend),
    bank_holidays = holidays,
    alpha_grid = if (is.null(alpha_grid)) NULL else as.numeric(alpha_grid),
    cv_folds = cv_folds,
    standardize_covariates = isTRUE(standardize_covariates),
    quadratic_covariates = isTRUE(quadratic_covariates)
  ), class = "nm_harmonic_counterfactual")
}

#' Fit a Harmonic Counterfactual Model
#'
#' Fits the specification from \code{\link{nm_harmonic_counterfactual}} on
#' pre-intervention baseline data. Missing target values are excluded from
#' the fit (never linearly interpolated). An optional pre-intervention
#' validation split measures out-of-sample bias on a held-out tail before
#' the final model is refit on all finite baseline observations.
#'
#' @param model The specification.
#' @param series Baseline observations: a data.frame with timestamp and
#'        value columns, or a named numeric vector whose names are
#'        timestamps.
#' @param validation_split_date Optional timestamp. When the baseline has at
#'        least 3 points before it and 1 at or after it, that tail is held
#'        out to measure \code{validation_bias_pct} and
#'        \code{validation_rmse}, then the final fit uses all finite points.
#' @param covariates Optional data.frame of covariates with a timestamp
#'        column (or timestamp rownames).
#' @param date_col Timestamp column name. Default \code{"date"}.
#' @param value_col Value column name; defaults to the first numeric
#'        column.
#'
#' @return The fitted model, a list of class \code{nm_harmonic_fitted} with
#'         the selected penalty, cross-validation scores, validation
#'         statistics, coefficients and training matrices.
#' @export
nm_harmonic_fit <- function(model, series, validation_split_date = NULL,
                            covariates = NULL, date_col = "date",
                            value_col = "value") {
  if (!inherits(model, "nm_harmonic_counterfactual")) {
    stop("`model` must come from nm_harmonic_counterfactual().", call. = FALSE)
  }
  s <- .nm_harmonic_series(series, date_col = date_col, value_col = value_col)
  index <- s$index
  if (length(index) == 0L) {
    stop("Input series is empty; cannot fit HarmonicCounterfactual.", call. = FALSE)
  }
  # Fit strictly on observed finite values. Interpolating gaps flattens the
  # calendar profile and inflates res_std (and with it the parametric band).
  y_all <- as.numeric(s$values)
  observed <- is.finite(y_all)
  if (!any(observed)) {
    stop("Input series has no observed value; cannot fit HarmonicCounterfactual.", call. = FALSE)
  }
  t0 <- index[1]

  split_ts <- if (is.null(validation_split_date)) NULL else
    .nm_harmonic_times(validation_split_date)[1]
  stat_mask <- if (!is.null(split_ts) &&
    sum(index < split_ts) >= 3L && sum(index >= split_ts) >= 1L) {
    index < split_ts
  } else {
    rep(TRUE, length(index))
  }
  fit_rows <- stat_mask & observed

  covariate_names <- character(0)
  cov_mean <- NULL
  cov_std <- NULL
  if (!is.null(covariates)) {
    covariate_names <- if (date_col %in% names(covariates)) {
      setdiff(names(covariates), date_col)
    } else {
      names(covariates)
    }
    scaler <- .nm_harmonic_cov_scaler(covariates, index[stat_mask],
      date_col = date_col, names_in = covariate_names)
    cov_mean <- scaler$mean
    cov_std <- scaler$sd
  }

  X_init <- .nm_harmonic_features(model, index, t0,
    covariates = covariates, covariate_names = covariate_names,
    cov_mean = cov_mean, cov_std = cov_std, date_col = date_col)
  feature_names <- colnames(X_init)
  X_cv <- X_init[fit_rows, , drop = FALSE]
  y_cv <- y_all[fit_rows]

  if (is.character(model$alpha_ridge) && tolower(model$alpha_ridge[1]) == "auto") {
    grid <- if (is.null(model$alpha_grid)) {
      exp(seq(log(1e-2), log(1e3), length.out = 15))
    } else {
      as.numeric(model$alpha_grid)
    }
    n_cv <- length(y_cv)
    n_folds <- if (n_cv >= 8L) {
      min(model$cv_folds, max(2L, n_cv %/% 24L))
    } else {
      min(2L, n_cv)
    }
    blocks <- Filter(function(b) length(b) > 0L && n_cv - length(b) >= 2L,
      .nm_array_split(n_cv, max(n_folds, 2L)))
    if (length(blocks) >= 2L) {
      scores <- vapply(grid, function(alpha_cand) {
        fold_mse <- vapply(blocks, function(val_idx) {
          tr_idx <- setdiff(seq_len(n_cv), val_idx)
          fit_cv <- .nm_ridge_fit(X_cv[tr_idx, , drop = FALSE], y_cv[tr_idx], alpha_cand)
          mean((y_cv[val_idx] - .nm_ridge_predict(fit_cv, X_cv[val_idx, , drop = FALSE]))^2)
        }, numeric(1))
        mean(fold_mse)
      }, numeric(1))
      cv_scores <- stats::setNames(scores, as.character(grid))
      alpha_selected <- as.numeric(grid[which.min(scores)])
    } else {
      cv_scores <- NULL
      alpha_selected <- 1
    }
  } else {
    cv_scores <- NULL
    alpha_selected <- as.numeric(model$alpha_ridge)
  }

  validation_bias <- NULL
  validation_rmse <- NULL
  val_mask <- !stat_mask & observed
  if (!is.null(split_ts) && any(val_mask) && length(y_cv) > 0L) {
    fit_v <- .nm_ridge_fit(X_cv, y_cv, alpha_selected)
    val_preds <- pmax(0, .nm_ridge_predict(fit_v, X_init[val_mask, , drop = FALSE]))
    val_obs <- y_all[val_mask]
    val_obs_m <- mean(val_obs)
    validation_bias <- (mean(val_preds) - val_obs_m) / max(val_obs_m, .nm_harmonic_pct_denom_floor) * 100
    validation_rmse <- sqrt(mean((val_obs - val_preds)^2))
  }

  X_full <- X_init
  if (!is.null(covariates) && length(covariate_names) > 0L && !all(stat_mask)) {
    scaler <- .nm_harmonic_cov_scaler(covariates, index,
      date_col = date_col, names_in = covariate_names)
    cov_mean <- scaler$mean
    cov_std <- scaler$sd
    X_full <- .nm_harmonic_features(model, index, t0,
      covariates = covariates, covariate_names = covariate_names,
      cov_mean = cov_mean, cov_std = cov_std, date_col = date_col)
  }
  feature_names <- colnames(X_full)

  X_arr <- X_full[observed, , drop = FALSE]
  y_obs <- y_all[observed]
  fit_full <- .nm_ridge_fit(X_arr, y_obs, alpha_selected)
  preds <- .nm_ridge_predict(fit_full, X_arr)
  residuals <- y_obs - preds
  res_std <- sqrt(mean(residuals^2))

  structure(c(model, list(
    alpha_selected = as.numeric(alpha_selected),
    cv_scores = cv_scores,
    validation_bias_pct = validation_bias,
    validation_rmse = validation_rmse,
    covariate_names = covariate_names,
    cov_mean = cov_mean,
    cov_std = cov_std,
    t0 = t0,
    feature_names = feature_names,
    coef = fit_full$coef,
    intercept = fit_full$intercept,
    train_X = X_arr,
    train_y = y_obs,
    train_residuals = residuals,
    res_std = res_std,
    index = index
  )), class = "nm_harmonic_fitted")
}

#' Extrapolate a Harmonic Business-As-Usual Baseline
#'
#' Predicts the fitted model over \code{future_times}, clamped at zero
#' (concentrations cannot go negative). Covariates are required when the
#' model was fitted with them.
#'
#' @param model The fitted model from \code{\link{nm_harmonic_fit}}.
#' @param future_times Timestamps to predict at.
#' @param t0_timestamp Optional trend origin; defaults to the first
#'        training timestamp.
#' @param covariates Optional data.frame of covariates.
#' @param date_col Timestamp column name in \code{covariates}.
#'
#' @return A numeric vector of predicted baseline values, named by
#'         timestamp.
#' @export
nm_harmonic_predict <- function(model, future_times, t0_timestamp = NULL,
                                covariates = NULL, date_col = "date") {
  if (!inherits(model, "nm_harmonic_fitted")) {
    stop("Model is not fitted. Call nm_harmonic_fit() first.", call. = FALSE)
  }
  if (length(model$covariate_names) > 0L && is.null(covariates)) {
    stop(sprintf(
      "Model was fitted with covariates %s; pass `covariates` to predict().",
      paste(model$covariate_names, collapse = ", ")
    ), call. = FALSE)
  }
  times <- .nm_harmonic_times(future_times)
  t0 <- if (is.null(t0_timestamp)) model$t0 else .nm_harmonic_times(t0_timestamp)[1]
  X <- .nm_harmonic_features(model, times, t0,
    covariates = covariates, covariate_names = model$covariate_names,
    cov_mean = model$cov_mean, cov_std = model$cov_std, date_col = date_col)
  # Align to the training column set (a model fitted with covariates always
  # rebuilds them, so this is a guard rather than a routine path).
  missing <- setdiff(model$feature_names, colnames(X))
  if (length(missing) > 0L) {
    X <- cbind(X, matrix(0, nrow(X), length(missing), dimnames = list(NULL, missing)))
  }
  X <- X[, model$feature_names, drop = FALSE]
  preds <- pmax(0, .nm_ridge_predict(model, X))
  stats::setNames(preds, format(times))
}

# The per-column empirical quantile with Python's linear interpolation
# (R's type 7).
.nm_harmonic_quantile <- function(x, p) {
  as.numeric(stats::quantile(x, p, names = FALSE, type = 7, na.rm = TRUE))
}

#' Evaluate an Intervention Against the Harmonic Baseline
#'
#' Fits the baseline on \code{full_series} up to \code{train_end_date},
#' extrapolates the business-as-usual (BAU) trajectory over the full
#' horizon, and reports the observed-minus-BAU impact with predictive
#' bounds. With \code{uncertainty = "parametric"} the band is
#' \code{BAU +/- 1.2816 * residual SD} (an 80% band). With
#' \code{"block_bootstrap"} training blocks of \code{block_hours} rows are
#' resampled, the Ridge coefficients refit and residuals resampled, which
#' carries both parameter uncertainty and temporal autocorrelation; the
#' p10/p90 bounds are the bootstrap quantiles and the intervention's net
#' impact gets a bootstrap SE and interval.
#'
#' The net impact also carries a Newey-West HAC standard error of the mean
#' daily impact, and the pre-intervention window between
#' \code{val_start_date} (default \code{train_end_date}) and
#' \code{intervention_start_date} gives the validation bias.
#'
#' @param model The specification from
#'        \code{\link{nm_harmonic_counterfactual}}.
#' @param full_series A data.frame or named numeric vector spanning the
#'        baseline and intervention.
#' @param train_end_date End of the pure pre-intervention training window.
#' @param intervention_start_date Start of the policy intervention.
#' @param val_start_date Optional start of the pre-intervention validation
#'        window; defaults to \code{train_end_date}.
#' @param covariates Optional data.frame covering the full horizon.
#' @param uncertainty \code{"parametric"} (default) or
#'        \code{"block_bootstrap"}.
#' @param n_boot Number of moving-block bootstrap replicates. Default 200.
#' @param block_hours Moving-block length in rows. Default 24.
#' @param random_state Random seed for the bootstrap.
#' @param date_col,value_col Column names in \code{full_series}.
#' @param residual_carryover Logical. When \code{TRUE}, carry the decaying
#'        AR(1) pre-intervention residual anomaly into the post-intervention
#'        BAU baseline (and bounds) when the pre-intervention lag-1
#'        autocorrelation is at least \code{carryover_min_phi}. Default
#'        \code{FALSE}.
#' @param carryover_min_phi Numeric. Minimum lag-1 residual autocorrelation
#'        required to apply \code{residual_carryover}. Default 0.2.
#' @param carryover_window Integer. Trailing pre-intervention residual window
#'        averaged to form the initial carryover offset. Default 6.
#'
#' @return A list of class \code{nm_harmonic_result} with the observed and
#'         counterfactual series, p10/p90 bounds, absolute and relative
#'         impact, validation bias, non-zero coefficients and
#'         \code{summary_metrics}. \code{as.data.frame()} returns the
#'         series in one table with columns \code{date}, \code{observed},
#'         \code{counterfactual_bau}, \code{counterfactual_p10},
#'         \code{counterfactual_p90}, \code{impact} and \code{impact_pct}.
#' @seealso \code{\link{nm_harmonic_fit}}, \code{\link{nm_harmonic_predict}}.
#' @export
nm_harmonic_evaluate <- function(model, full_series, train_end_date,
                                 intervention_start_date, val_start_date = NULL,
                                 covariates = NULL, uncertainty = "parametric",
                                 n_boot = 200L, block_hours = 24L,
                                 random_state = 7654321,
                                 date_col = "date", value_col = "value",
                                 residual_carryover = FALSE,
                                 carryover_min_phi = 0.2,
                                 carryover_window = 6L) {
  unc_mode <- tolower(if (is.null(uncertainty)) "parametric" else as.character(uncertainty)[1])
  if (!unc_mode %in% c("parametric", "block_bootstrap")) {
    stop(sprintf("uncertainty must be 'parametric' or 'block_bootstrap', got '%s'",
                 uncertainty), call. = FALSE)
  }
  s <- .nm_harmonic_series(full_series, date_col = date_col, value_col = value_col)
  index <- s$index
  obs <- s$values
  if (length(index) == 0L) {
    stop("full_series is empty; cannot evaluate intervention.", call. = FALSE)
  }
  train_ts <- .nm_harmonic_times(train_end_date)[1]
  interv_ts <- .nm_harmonic_times(intervention_start_date)[1]
  val_ts <- if (is.null(val_start_date)) train_ts else .nm_harmonic_times(val_start_date)[1]

  train_mask <- index <= train_ts
  if (!any(train_mask)) {
    stop(sprintf(
      "Empty baseline window: no observations fall on or before train_end_date=%s (series starts at %s).",
      format(train_ts), format(index[1])
    ), call. = FALSE)
  }
  if (interv_ts <= train_ts) {
    stop(sprintf(
      "intervention_start_date (%s) must be strictly after train_end_date (%s).",
      format(interv_ts), format(train_ts)
    ), call. = FALSE)
  }
  interv_mask <- index >= interv_ts
  if (!any(interv_mask)) {
    stop(sprintf(
      "Empty post-intervention window: no observations fall on or after intervention_start_date=%s (series ends at %s).",
      format(interv_ts), format(index[length(index)])
    ), call. = FALSE)
  }

  train_df <- data.frame(date = index[train_mask], value = obs[train_mask])
  fitted <- nm_harmonic_fit(model, train_df,
    covariates = covariates, date_col = date_col, value_col = "value")

  t0 <- index[1]
  bau_full <- as.numeric(nm_harmonic_predict(fitted, index,
    t0_timestamp = t0, covariates = covariates, date_col = date_col))
  bau_values <- bau_full

  boot_net_stats <- list()
  boot_draws <- NULL
  if (unc_mode == "parametric") {
    p10_full <- pmax(0, bau_full - .nm_harmonic_z90 * fitted$res_std)
    p90_full <- bau_full + .nm_harmonic_z90 * fitted$res_std
  } else {
    X_tr <- fitted$train_X
    y_tr <- fitted$train_y
    r_tr <- fitted$train_residuals
    X_eval <- .nm_harmonic_features(fitted, index, t0,
      covariates = covariates, covariate_names = fitted$covariate_names,
      cov_mean = fitted$cov_mean, cov_std = fitted$cov_std, date_col = date_col)
    missing <- setdiff(fitted$feature_names, colnames(X_eval))
    if (length(missing) > 0L) {
      X_eval <- cbind(X_eval,
        matrix(0, nrow(X_eval), length(missing), dimnames = list(NULL, missing)))
    }
    X_eval <- X_eval[, fitted$feature_names, drop = FALSE]
    n_tr <- nrow(X_tr)
    n_p <- ncol(X_tr)
    n_tot <- length(index)
    B <- min(max(1L, as.integer(block_hours)), max(1L, n_tr %/% 3L))
    n_b_tr <- as.integer(ceiling(n_tr / B))
    n_b_tot <- as.integer(ceiling(n_tot / B))
    ridge_reg <- max(as.numeric(fitted$alpha_selected), 1e-8)
    eye_p <- diag(ridge_reg, n_p)
    n_rep <- max(10L, as.integer(n_boot))
    r_centered <- r_tr - mean(r_tr)
    max_start <- max(1L, n_tr - B + 1L)

    block_indices <- function(n_blocks, limit) {
      starts <- sample.int(max_start, n_blocks, replace = TRUE) - 1L
      idx <- unlist(lapply(starts, function(s0) s0 + seq_len(B)), use.names = FALSE)
      utils::head(idx, limit)
    }

    boot_draws <- .nm_with_local_seed(as.integer(random_state), function() {
      draws <- matrix(NA_real_, n_rep, n_tot)
      for (bi in seq_len(n_rep)) {
        idx_tr <- block_indices(n_b_tr, n_tr)
        Xb <- X_tr[idx_tr, , drop = FALSE]
        yb <- y_tr[idx_tr]
        xb_mu <- colMeans(Xb)
        yb_mu <- mean(yb)
        Xbc <- sweep(Xb, 2, xb_mu, "-")
        A <- crossprod(Xbc) + eye_p
        rhs <- crossprod(Xbc, yb - yb_mu)
        coef_b <- tryCatch(as.numeric(solve(A, rhs)),
          error = function(e) as.numeric(qr.solve(A, rhs)))
        int_b <- yb_mu - sum(xb_mu * coef_b)
        mu_b <- int_b + as.numeric(X_eval %*% coef_b)

        idx_res <- block_indices(n_b_tot, n_tot)
        eps_b <- r_centered[idx_res]
        draws[bi, ] <- pmax(0, mu_b + eps_b)
      }
      draws
    })
    p10_full <- apply(boot_draws, 2, .nm_harmonic_quantile, p = 0.10)
    p90_full <- apply(boot_draws, 2, .nm_harmonic_quantile, p = 0.90)
  }

  pre_mask <- index < interv_ts
  y_pre <- obs[pre_mask]
  bau_pre <- bau_values[pre_mask]
  fin_pre <- is.finite(y_pre) & is.finite(bau_pre)
  r_pre <- y_pre[fin_pre] - bau_pre[fin_pre]
  phi1 <- 0.0
  if (length(r_pre) >= 12L) {
    a_r <- r_pre[-length(r_pre)]
    b_r <- r_pre[-1L]
    sd_a <- sqrt(mean((a_r - mean(a_r))^2))
    sd_b <- sqrt(mean((b_r - mean(b_r))^2))
    if (sd_a > 1e-12 && sd_b > 1e-12) {
      phi1 <- min(max(as.numeric(stats::cor(a_r, b_r)), 0.0), 0.99)
    }
  }

  carryover_applied <- FALSE
  carryover_r0 <- 0.0
  if (isTRUE(residual_carryover) && any(interv_mask) &&
      phi1 >= as.numeric(carryover_min_phi) && length(r_pre) > 0L) {
    w_len <- max(1L, min(as.integer(carryover_window), length(r_pre)))
    carryover_r0 <- mean(utils::tail(r_pre, w_len))
    n_int <- sum(interv_mask)
    cvec <- carryover_r0 * (phi1 ^ seq_len(n_int))
    bau_full[interv_mask] <- pmax(0.0, bau_full[interv_mask] + cvec)
    p10_full[interv_mask] <- pmax(0.0, p10_full[interv_mask] + cvec)
    p90_full[interv_mask] <- pmax(0.0, p90_full[interv_mask] + cvec)
    if (unc_mode == "block_bootstrap" && !is.null(boot_draws)) {
      boot_draws[, interv_mask] <- pmax(
        0.0,
        sweep(boot_draws[, interv_mask, drop = FALSE], 2, cvec, "+")
      )
    }
    carryover_applied <- TRUE
  }

  if (unc_mode == "block_bootstrap" && any(interv_mask) && !is.null(boot_draws)) {
    y_obs_interv <- obs[interv_mask]
    boot_imp <- rowMeans(
      sweep(-boot_draws[, interv_mask, drop = FALSE], 2, y_obs_interv, "+"),
      na.rm = TRUE
    )
    boot_net_stats <- list(
      net_impact_se = round(stats::sd(boot_imp), 3),
      net_impact_p10 = round(.nm_harmonic_quantile(boot_imp, 0.10), 2),
      net_impact_p90 = round(.nm_harmonic_quantile(boot_imp, 0.90), 2)
    )
  }

  pre_audit_metrics <- list()
  if (!is.null(covariates) && sum(fin_pre) >= 15L) {
    cov_names_all <- if (date_col %in% names(covariates)) {
      setdiff(names(covariates), date_col)
    } else {
      names(covariates)
    }
    num_cols <- cov_names_all[vapply(covariates[, cov_names_all, drop = FALSE], is.numeric, logical(1))]
    if (length(num_cols) > 0L) {
      X_pre <- .nm_harmonic_covariates(
        covariates, index[pre_mask][fin_pre],
        date_col = date_col, names_in = num_cols
      )
      X_pre[!is.finite(X_pre)] <- 0.0
      pre_audit_metrics <- .nm_harmonic_pre_audit(y_pre[fin_pre], bau_pre[fin_pre], X_pre)
    }
  }

  impact_abs <- obs - bau_full
  impact_pct <- (impact_abs / pmax(bau_full, .nm_harmonic_pct_denom_floor)) * 100

  # Validation is strictly out of sample: rows after the last training timestamp.
  if (val_ts <= train_ts) {
    if (!is.null(val_start_date)) {
      warning(sprintf(
        "val_start_date %s is not after train_end_date %s; validation uses only the rows after training.",
        format(val_ts), format(train_ts)
      ), call. = FALSE)
    }
    val_ts <- train_ts
  }
  val_mask <- index > train_ts & index >= val_ts & index < interv_ts
  if (any(val_mask)) {
    val_obs_mean <- mean(obs[val_mask], na.rm = TRUE)
    val_bau_mean <- mean(bau_full[val_mask], na.rm = TRUE)
    val_bias_pct <- (val_bau_mean - val_obs_mean) / max(val_obs_mean, .nm_harmonic_pct_denom_floor) * 100
  } else {
    val_bias_pct <- 0
  }

  mean_obs_interv <- if (any(interv_mask)) mean(obs[interv_mask], na.rm = TRUE) else NA_real_
  mean_bau_interv <- if (any(interv_mask)) mean(bau_full[interv_mask], na.rm = TRUE) else NA_real_
  net_impact <- mean_obs_interv - mean_bau_interv
  net_impact_pct <- net_impact / max(mean_bau_interv, .nm_harmonic_pct_denom_floor) * 100
  hac <- if (sum(interv_mask) >= 2L) {
    .nm_newey_west_se_mean(impact_abs[interv_mask])$se
  } else {
    NA_real_
  }

  summary <- c(list(
    train_end = format(train_ts, "%Y-%m-%d %H:%M:%S"),
    intervention_start = format(interv_ts, "%Y-%m-%d %H:%M:%S"),
    alpha_ridge = round(as.numeric(fitted$alpha_selected), 6),
    uncertainty_method = unc_mode,
    validation_bias_pct = round(val_bias_pct, 2),
    mean_observed_during_intervention = round(mean_obs_interv, 2),
    mean_counterfactual_bau = round(mean_bau_interv, 2),
    net_impact_ugm3 = round(net_impact, 2),
    net_impact_pct = round(net_impact_pct, 2),
    net_impact_hac_se = if (is.finite(hac)) round(as.numeric(hac), 3) else NA_real_
  ), boot_net_stats, pre_audit_metrics)

  if (isTRUE(residual_carryover)) {
    summary$residual_carryover_applied <- isTRUE(carryover_applied)
    summary$pre_residual_phi1 <- round(as.numeric(phi1), 4)
    summary$carryover_initial_residual <- round(as.numeric(carryover_r0), 3)
  }

  coef_dict <- if (length(fitted$coef) > 0L) {
    keep <- abs(fitted$coef) > 0.01
    stats::setNames(as.numeric(fitted$coef[keep]), fitted$feature_names[keep])
  } else {
    numeric(0)
  }

  structure(list(
    observed = obs,
    counterfactual_bau = bau_full,
    counterfactual_p10 = p10_full,
    counterfactual_p90 = p90_full,
    absolute_impact = impact_abs,
    relative_impact_pct = impact_pct,
    validation_bias_pct = val_bias_pct,
    coefficients = coef_dict,
    summary_metrics = summary,
    index = index,
    fitted = fitted
  ), class = "nm_harmonic_result")
}

#' @rdname nm_harmonic_evaluate
#' @param x The result of \code{\link{nm_harmonic_evaluate}}.
#' @param row.names,optional Unused.
#' @param ... Unused.
#' @export
as.data.frame.nm_harmonic_result <- function(x, row.names = NULL, optional = FALSE, ...) {
  data.frame(
    date = x$index,
    observed = as.numeric(x$observed),
    counterfactual_bau = as.numeric(x$counterfactual_bau),
    counterfactual_p10 = as.numeric(x$counterfactual_p10),
    counterfactual_p90 = as.numeric(x$counterfactual_p90),
    impact = as.numeric(x$absolute_impact),
    impact_pct = as.numeric(x$relative_impact_pct),
    stringsAsFactors = FALSE
  )
}

#' A one-line reading of a harmonic counterfactual evaluation.
#' @param x The result of \code{\link{nm_harmonic_evaluate}}.
#' @param ... Unused.
#' @export
print.nm_harmonic_result <- function(x, ...) {
  cat(sprintf(
    "harmonic counterfactual (%s): net impact %s (%s%%), BAU %s, validation bias %s%%\n",
    x$summary_metrics$uncertainty_method,
    .nm_pt_g(x$summary_metrics$net_impact_ugm3, 4),
    .nm_pt_g(x$summary_metrics$net_impact_pct, 3),
    .nm_pt_g(x$summary_metrics$mean_counterfactual_bau, 4),
    .nm_pt_g(x$summary_metrics$validation_bias_pct, 3)
  ))
  invisible(x)
}
