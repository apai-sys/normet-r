# Quality diagnostics for meteorological normalisation.
#
# Ported from normet-py's analysis/diagnostics.py:
#   support_audit()           marginal range support and kNN extrapolation
#   diagnose_normalisation()  weather-removal fraction, over-correction
#                              flags, support, MC SE and residual audits.

.nm_align_by_date <- function(frame) {
  work <- as.data.frame(frame)
  if ("date" %in% colnames(work)) {
    work$date <- as.POSIXct(work$date, tz = "UTC")
    work <- work[!is.na(work$date), , drop = FALSE]
  } else {
    stop("Input frame must contain a 'date' column.")
  }
  work[order(work$date, method = "radix"), , drop = FALSE]
}

# Collapse duplicate timestamps: numeric columns to their mean, `set` to its
# first value (normet-py's groupby(level=0).mean()/first()).
.nm_dedupe_date_frame <- function(frame) {
  if (!anyDuplicated(frame$date)) return(frame)
  dt <- data.table::as.data.table(frame)
  num_cols <- colnames(dt)[vapply(dt, is.numeric, logical(1))]
  agged <- dt[, lapply(.SD, function(v) mean(v, na.rm = TRUE)), by = date,
    .SDcols = num_cols
  ]
  if ("set" %in% colnames(dt)) {
    sets <- dt[, .(set = set[1]), by = date]
    agged <- merge(agged, sets, by = "date", all.x = TRUE)
  }
  other <- setdiff(colnames(dt), c("date", num_cols, "set"))
  if (length(other) > 0) {
    firsts <- dt[, lapply(.SD, function(v) v[1]), by = date, .SDcols = other]
    agged <- merge(agged, firsts, by = "date", all.x = TRUE)
  }
  as.data.frame(agged[order(date)])
}

.nm_oof_r2_linear <- function(X, y, folds) {
  n <- length(y)
  if (n < 3 || ncol(X) == 0) return(0.0)
  oof <- rep(NA_real_, n)
  eval_folds <- if (length(folds) > 0) folds else list(list(train = seq_len(n), test = seq_len(n)))
  for (fold in eval_folds) {
    tr <- fold$train
    te <- fold$test
    x_tr <- X[tr, , drop = FALSE]
    x_te <- X[te, , drop = FALSE]
    mu <- colMeans(x_tr)
    sd <- apply(x_tr, 2, .nm_sd_pop)
    sd[!is.finite(sd) | sd <= 1e-12] <- 1
    z_tr <- sweep(sweep(x_tr, 2, mu, "-"), 2, sd, "/")
    z_te <- sweep(sweep(x_te, 2, mu, "-"), 2, sd, "/")
    design_tr <- cbind(1, z_tr)
    design_te <- cbind(1, z_te)
    gram <- crossprod(design_tr)
    reg <- diag(nrow(gram)) * 1e-6
    reg[1, 1] <- 0
    coef <- tryCatch(
      solve(gram + reg, crossprod(design_tr, y[tr])),
      error = function(e) qr.solve(gram + reg, crossprod(design_tr, y[tr]))
    )
    oof[te] <- as.numeric(design_te %*% coef)
  }
  ok <- is.finite(oof) & is.finite(y)
  if (!any(ok)) return(0.0)
  sst <- sum((y[ok] - mean(y[ok]))^2)
  if (sst <= 1e-12) return(0.0)
  sse <- sum((y[ok] - oof[ok])^2)
  max(0.0, 1 - sse / sst)
}

# Nonlinear out-of-fold R^2. normet-py uses ExtraTrees; the R package's
# boosted-tree backend stands in, and the metric is NA when lightgbm is not
# installed (mirroring the Python fallback when sklearn is absent).
.nm_oof_r2_nonlinear <- function(X, y, folds, seed = 7654321) {
  if (length(y) < 15 || ncol(X) == 0 || length(folds) == 0) return(NA_real_)
  if (!requireNamespace("lightgbm", quietly = TRUE)) return(NA_real_)
  oof <- rep(NA_real_, length(y))
  cfg <- list(
    n_trials = 1, cv_folds = 2, nrounds = 40, early_stopping_rounds = 10,
    num_leaves_min = 8, num_leaves_max = 8,
    learning_rate_min = 0.1, learning_rate_max = 0.1
  )
  for (idx in seq_along(folds)) {
    tr <- folds[[idx]]$train
    te <- folds[[idx]]$test
    if (length(tr) < 5 || length(te) == 0) next
    frame <- data.frame(value = y[tr], X[tr, , drop = FALSE], check.names = FALSE)
    fit <- tryCatch(
      nm_train_lgb(
        frame, target = "value", covariates = colnames(X),
        model_config = cfg, seed = as.integer(seed) + idx - 1L, verbose = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(fit)) next
    pred <- tryCatch(
      nm_predict(fit, data.frame(X[te, , drop = FALSE], check.names = FALSE),
        verbose = FALSE),
      error = function(e) NULL
    )
    if (!is.null(pred) && length(pred) == length(te)) oof[te] <- pred
  }
  ok <- is.finite(oof) & is.finite(y)
  if (!any(ok)) return(NA_real_)
  sst <- sum((y[ok] - mean(y[ok]))^2)
  if (sst <= 1e-12) return(0.0)
  max(0.0, 1 - sum((y[ok] - oof[ok])^2) / sst)
}

.nm_lag_autocorr <- function(arr, lag) {
  if (length(arr) <= lag + 2) return(NA_real_)
  a <- arr[seq_len(length(arr) - lag)]
  b <- arr[seq.int(lag + 1L, length(arr))]
  if (.nm_sd_pop(a) <= 1e-12 || .nm_sd_pop(b) <= 1e-12) return(NA_real_)
  stats::cor(a, b)
}

.nm_spearman <- function(x, y) {
  res <- tryCatch(
    suppressWarnings(stats::cor.test(x, y, method = "spearman", exact = FALSE)),
    error = function(e) NULL
  )
  if (is.null(res)) {
    return(c(rho = NA_real_, p = NA_real_))
  }
  c(rho = as.numeric(res$estimate), p = as.numeric(res$p.value))
}

# k-th order distance to a reference set, chunked to bound peak memory.
# `exclude_self` shifts the order statistic by one so pool-internal queries
# skip the zero self-distance, as scipy's k_eff + 1 query does.
.nm_kth_distance <- function(data, query, k, exclude_self = FALSE, chunk = 1000L) {
  n_data <- nrow(data)
  n_query <- nrow(query)
  out <- rep(NA_real_, n_query)
  data_sq <- rowSums(data^2)
  for (start in seq(1L, n_query, by = chunk)) {
    end <- min(n_query, start + chunk - 1L)
    q <- query[start:end, , drop = FALSE]
    d2 <- outer(rowSums(q^2), rep(1, n_data)) - 2 * q %*% t(data) +
      rep(data_sq, each = nrow(q))
    d2[d2 < 0] <- 0
    for (i in seq_len(nrow(q))) {
      ord <- sort(sqrt(d2[i, ]), partial = k)
      out[start + i - 1L] <- ord[k]
    }
  }
  out
}

.nm_knn_kth_distances <- function(pool, target, k, pool_internal = FALSE) {
  n_pool <- nrow(pool)
  # scipy's tree.query(z_pool, k=k_eff + 1) counts the zero self-distance,
  # so the caller's k means "k-th *other* row". FNN::get.knn already
  # excludes self, while FNN::get.knnx keeps a query point that also
  # occurs in the data (distance 0), as scipy does.
  k_eff <- min(max(1L, as.integer(k)), max(n_pool - 1L, 1L))
  if (requireNamespace("FNN", quietly = TRUE)) {
    if (pool_internal) {
      res <- FNN::get.knn(pool, k = k_eff)
      dist <- res$nn.dist
      if (is.null(dim(dist))) dist <- matrix(dist, ncol = 1L)
      return(as.numeric(dist[, ncol(dist)]))
    }
    k_eff <- min(max(1L, as.integer(k)), n_pool)
    res <- FNN::get.knnx(pool, target, k = k_eff)
    dist <- res$nn.dist
    if (is.null(dim(dist))) dist <- matrix(dist, ncol = 1L)
    return(as.numeric(dist[, ncol(dist)]))
  }
  if (pool_internal) {
    return(.nm_kth_distance(pool, pool, k_eff + 1L))
  }
  .nm_kth_distance(pool, target, k_eff)
}


#' Audit Marginal and Multivariate Support Against a Resampling Pool
#'
#' Checks two failure modes that a de-weathered series can hide: pool rows
#' lying outside the marginal range of the meteorological pool, and target
#' rows whose multivariate kNN distance in the pool exceeds the pool's own
#' in-support envelope. Mirrors normet-py's \code{support_audit}.
#'
#' @param df Target frame whose meteorological rows are audited.
#' @param pool Reference meteorological pool (e.g. \code{resample_df}).
#' @param met_cols Meteorological covariate columns present in both frames.
#' @param k Neighbour order used for multivariate thresholding. Default 10.
#' @param quantile Upper quantile of the pool-internal kNN distances that
#'   defines the in-support envelope. Default 0.99.
#'
#' @return A list with \code{support_fraction}, \code{per_col} (a named
#'   numeric of marginal fractions), \code{extrapolation_rate},
#'   \code{knn_threshold}, \code{n_target} and \code{n_pool}.
#' @export
nm_support_audit <- function(df, pool, met_cols, k = 10, quantile = 0.99) {
  df <- as.data.frame(df)
  pool <- as.data.frame(pool)
  use_cols <- met_cols[
    met_cols %in% colnames(df) &
      met_cols %in% colnames(pool) &
      vapply(df[met_cols], is.numeric, logical(1)) &
      vapply(pool[met_cols], is.numeric, logical(1))
  ]
  n_target <- nrow(df)
  n_pool <- nrow(pool)
  if (length(use_cols) == 0 || n_target == 0 || n_pool == 0) {
    return(list(
      support_fraction = if (n_target > 0) 1.0 else 0.0,
      per_col = setNames(numeric(0), character(0)),
      extrapolation_rate = 0.0,
      knn_threshold = NaN,
      n_target = n_target,
      n_pool = n_pool
    ))
  }

  per_col <- setNames(numeric(length(use_cols)), use_cols)
  inside_total <- 0
  cell_total <- 0
  for (col in use_cols) {
    p_vals <- suppressWarnings(as.numeric(pool[[col]]))
    t_vals <- suppressWarnings(as.numeric(df[[col]]))
    p_fin <- p_vals[is.finite(p_vals)]
    if (length(p_fin) == 0) {
      per_col[[col]] <- 0
      cell_total <- cell_total + length(t_vals)
      next
    }
    ok <- is.finite(t_vals) & t_vals >= min(p_fin) & t_vals <= max(p_fin)
    per_col[[col]] <- if (length(ok) > 0) mean(ok) else 0
    inside_total <- inside_total + sum(ok)
    cell_total <- cell_total + length(ok)
  }
  support_fraction <- if (cell_total > 0) inside_total / cell_total else 1.0

  extrap_rate <- 0.0
  knn_thresh <- NaN
  if (n_pool >= 2) {
    x_pool <- vapply(use_cols, function(c) suppressWarnings(as.numeric(pool[[c]])),
      numeric(n_pool)
    )
    if (length(use_cols) == 1) x_pool <- matrix(x_pool, ncol = 1)
    x_tgt <- vapply(use_cols, function(c) suppressWarnings(as.numeric(df[[c]])),
      numeric(n_target)
    )
    if (length(use_cols) == 1) x_tgt <- matrix(x_tgt, ncol = 1)
    mu <- apply(x_pool, 2, function(v) mean(v[is.finite(v)]))
    mu[!is.finite(mu)] <- 0
    sd <- apply(x_pool, 2, .nm_sd_pop)
    sd[!is.finite(sd) | sd <= 1e-12] <- 1
    z_pool <- x_pool
    z_tgt <- x_tgt
    for (j in seq_along(use_cols)) {
      z_pool[, j] <- ifelse(is.finite(x_pool[, j]), (x_pool[, j] - mu[j]) / sd[j], 0)
      z_tgt[, j] <- ifelse(is.finite(x_tgt[, j]), (x_tgt[, j] - mu[j]) / sd[j], 0)
    }

    k_eff <- min(max(1L, as.integer(k)), n_pool - 1L)
    pool_k <- .nm_knn_kth_distances(z_pool, z_pool, k_eff, pool_internal = TRUE)
    knn_thresh <- as.numeric(stats::quantile(pool_k, quantile, names = FALSE))
    tgt_k <- .nm_knn_kth_distances(z_pool, z_tgt, k_eff, pool_internal = FALSE)
    extrap_rate <- mean(tgt_k > knn_thresh)
  }

  list(
    support_fraction = as.numeric(support_fraction),
    per_col = per_col,
    extrapolation_rate = as.numeric(extrap_rate),
    knn_threshold = as.numeric(knn_thresh),
    n_target = as.integer(n_target),
    n_pool = as.integer(n_pool)
  )
}


#' Diagnose a De-Weathering Result
#'
#' Runs the weather-removal, over-correction, support and residual audits on
#' a normalised series. Mirrors normet-py's \code{diagnose_normalisation}:
#' linear (and optionally nonlinear) out-of-fold Weather Removal Fractions,
#' per-variable Spearman attenuation with sign-flip detection, support and
#' kNN extrapolation against the pool, a Monte Carlo SE summary, and
#' out-of-sample residual checks.
#'
#' @param df_norm Output frame from \code{\link{nm_normalise}} /
#'   \code{\link{nm_crossfit_normalise}}.
#' @param df_met Frame carrying the meteorological predictors aligned by
#'   timestamp.
#' @param met_cols Meteorological columns to evaluate. Defaults to the
#'   numeric non-time columns of \code{df_met}.
#' @param normalised_col De-weathered series column. Default
#'   \code{"normalised"}.
#' @param observed_col Observed target column. Default \code{"observed"}.
#' @param resample_df Reference resampling pool for the support checks.
#'   Defaults to the aligned \code{df_met}.
#' @param model Optional fitted model used to compute factual residuals when
#'   \code{df_norm} has no \code{factual} column.
#' @param nonlinear_wrf Compute a nonlinear out-of-fold WRF in addition to
#'   the linear one. Default TRUE (NA without lightgbm).
#' @param seed Seed for the nonlinear cross-validator.
#'
#' @return A list of class \code{nm_normalisation_diagnostics} with fields
#'   \code{wrf_linear}, \code{wrf_nonlinear},
#'   \code{r2_met_observed_linear}, \code{r2_met_normalised_linear},
#'   \code{r2_met_observed_nonlinear}, \code{r2_met_normalised_nonlinear},
#'   \code{variable_correlations} (data frame), \code{overcorrection_flags},
#'   \code{support_fraction}, \code{support_per_col},
#'   \code{extrapolation_rate}, \code{mc_se_summary},
#'   \code{residual_diagnostics} and \code{warnings}. \code{summary()}
#'   returns a tidy metric/value table.
#' @export
nm_diagnose_normalisation <- function(df_norm, df_met, met_cols = NULL,
                                      normalised_col = "normalised",
                                      observed_col = "observed",
                                      resample_df = NULL, model = NULL,
                                      nonlinear_wrf = TRUE, seed = 7654321) {
  norm_idx <- .nm_align_by_date(df_norm)
  met_idx <- .nm_align_by_date(df_met)
  for (req_col in c(normalised_col, observed_col)) {
    if (!req_col %in% colnames(norm_idx)) {
      stop("Column '", req_col, "' not found in `df_norm`.")
    }
  }

  if (is.null(met_cols)) {
    excluded <- c(
      "date", "value", "set", observed_col, normalised_col, "normalised",
      "observed", "paired", "factual", "weather_effect", "mc_se", "fold"
    )
    inferred <- colnames(met_idx)[
      !colnames(met_idx) %in% excluded &
        !vapply(colnames(met_idx), .nm_is_time_feature, logical(1)) &
        vapply(met_idx, is.numeric, logical(1))
    ]
  } else {
    inferred <- met_cols[
      met_cols %in% colnames(met_idx) & vapply(met_idx[met_cols], is.numeric, logical(1))
    ]
  }
  if (length(inferred) == 0) {
    stop("No numeric meteorological columns found for diagnostics.")
  }

  norm_idx <- .nm_dedupe_date_frame(norm_idx)
  met_idx <- .nm_dedupe_date_frame(met_idx)
  common <- intersect(norm_idx$date, met_idx$date)
  if (length(common) == 0) {
    stop("`df_norm` and `df_met` share no common timestamps.")
  }
  norm_al <- norm_idx[match(common, norm_idx$date), , drop = FALSE]
  met_al <- met_idx[match(common, met_idx$date), , drop = FALSE]

  y_obs <- suppressWarnings(as.numeric(norm_al[[observed_col]]))
  y_norm <- suppressWarnings(as.numeric(norm_al[[normalised_col]]))
  valid <- is.finite(y_obs) & is.finite(y_norm)
  if (sum(valid) < 5) {
    stop("Need at least 5 finite paired observations for diagnostics.")
  }
  norm_al <- norm_al[valid, , drop = FALSE]
  met_al <- met_al[valid, , drop = FALSE]
  y_obs <- y_obs[valid]
  y_norm <- y_norm[valid]

  X_df <- as.data.frame(lapply(met_al[inferred], function(v) suppressWarnings(as.numeric(v))))
  col_means <- vapply(X_df, function(v) {
    m <- mean(v, na.rm = TRUE)
    if (is.finite(m)) m else 0
  }, numeric(1))
  for (col in inferred) {
    X_df[[col]][!is.finite(X_df[[col]])] <- col_means[[col]]
  }
  X_mat <- as.matrix(X_df)

  n <- length(y_obs)
  folds <- list()
  if (n >= 15) {
    n_splits <- min(3L, n %/% 5L)
    if (n_splits >= 2L) {
      folds <- nm_blocked_time_cv(
        data.frame(date = norm_al$date), n_splits = n_splits, embargo = 0
      )
    }
  }

  r2_obs_lin <- .nm_oof_r2_linear(X_mat, y_obs, folds)
  r2_norm_lin <- .nm_oof_r2_linear(X_mat, y_norm, folds)
  wrf_lin <- if (r2_obs_lin > 1e-6) 1 - r2_norm_lin / r2_obs_lin else NaN

  r2_obs_nl <- NA_real_
  r2_norm_nl <- NA_real_
  wrf_nl <- NA_real_
  if (isTRUE(nonlinear_wrf) && n >= 30 && length(folds) > 0) {
    r2_obs_nl <- .nm_oof_r2_nonlinear(X_mat, y_obs, folds, seed = seed)
    r2_norm_nl <- .nm_oof_r2_nonlinear(X_mat, y_norm, folds, seed = seed)
    if (is.finite(r2_obs_nl) && is.finite(r2_norm_nl)) {
      wrf_nl <- if (r2_obs_nl > 1e-6) 1 - r2_norm_nl / r2_obs_nl else NaN
    }
  }

  corr_rows <- vector("list", length(inferred))
  over_flags <- character(0)
  for (i in seq_along(inferred)) {
    col <- inferred[i]
    xc <- X_df[[col]]
    ok <- is.finite(xc)
    if (sum(ok) < 5 || .nm_sd_pop(xc[ok]) <= 1e-12) {
      r_o <- r_n <- p_o <- p_n <- NA_real_
    } else {
      sp_o <- .nm_spearman(xc[ok], y_obs[ok])
      sp_n <- .nm_spearman(xc[ok], y_norm[ok])
      r_o <- sp_o[["rho"]]
      p_o <- sp_o[["p"]]
      r_n <- sp_n[["rho"]]
      p_n <- sp_n[["p"]]
    }
    sign_flip <- is.finite(r_o) && is.finite(r_n) &&
      abs(r_o) >= 0.1 && abs(r_n) >= 0.05 && sign(r_o) != sign(r_n)
    if (sign_flip) over_flags <- c(over_flags, col)
    corr_rows[[i]] <- data.frame(
      variable = col,
      spearman_observed = r_o,
      p_observed = p_o,
      spearman_normalised = r_n,
      p_normalised = p_n,
      abs_reduction = if (is.finite(r_o) && is.finite(r_n)) abs(r_o) - abs(r_n) else NA_real_,
      sign_flip = sign_flip,
      stringsAsFactors = FALSE
    )
  }
  corr_df <- do.call(rbind, corr_rows)

  pool_use <- if (!is.null(resample_df)) .nm_align_by_date(resample_df) else met_al
  sup <- nm_support_audit(met_al, pool_use, inferred)

  mc_se_summary <- NULL
  if ("mc_se" %in% colnames(norm_al)) {
    se <- suppressWarnings(as.numeric(norm_al$mc_se))
    ok_se <- is.finite(se)
    if (any(ok_se)) {
      rse <- se[ok_se] / pmax(abs(y_norm[ok_se]), 1e-12)
      mc_se_summary <- c(
        median_se = stats::median(se[ok_se]),
        p95_se = as.numeric(stats::quantile(se[ok_se], 0.95, names = FALSE)),
        median_rse = stats::median(rse),
        p95_rse = as.numeric(stats::quantile(rse, 0.95, names = FALSE))
      )
    }
  }

  residual_diag <- NULL
  y_fact <- NULL
  if ("factual" %in% colnames(norm_al)) {
    cand <- suppressWarnings(as.numeric(norm_al$factual))
    if (sum(is.finite(cand)) >= 5) y_fact <- cand
  } else if (!is.null(model)) {
    cand <- tryCatch(nm_predict(model, met_al, verbose = FALSE), error = function(e) NULL)
    if (!is.null(cand) && length(cand) == length(y_obs)) y_fact <- as.numeric(cand)
  }
  if (!is.null(y_fact)) {
    ok_f <- is.finite(y_fact)
    if (sum(ok_f) >= 5) {
      resid <- y_obs[ok_f] - y_fact[ok_f]
      residual_diag <- c(
        rmse = sqrt(mean(resid^2)),
        mae = mean(abs(resid)),
        lag1_acf = .nm_lag_autocorr(resid, 1L),
        lag24_acf = .nm_lag_autocorr(resid, 24L)
      )
      if ("set" %in% colnames(met_al)) {
        set_arr <- as.character(met_al$set)[ok_f]
        tr_m <- set_arr == "training"
        te_m <- set_arr == "testing"
        if (any(tr_m) && any(te_m)) {
          tr_rmse <- sqrt(mean(resid[tr_m]^2))
          te_rmse <- sqrt(mean(resid[te_m]^2))
          residual_diag[["train_rmse"]] <- tr_rmse
          residual_diag[["test_rmse"]] <- te_rmse
          residual_diag[["overfit_ratio"]] <- te_rmse / max(tr_rmse, 1e-12)
        }
      }
    }
  }

  warn_list <- character(0)
  if (is.finite(wrf_lin) && wrf_lin < 0.5) {
    warn_list <- c(warn_list, sprintf(
      "Low linear WRF (%.2f < 0.50): substantial meteorological signal remains.", wrf_lin
    ))
  }
  if (is.finite(wrf_nl) && wrf_nl < 0.5) {
    warn_list <- c(warn_list, sprintf(
      "Low nonlinear WRF (%.2f < 0.50): nonlinear meteorological signal remains.", wrf_nl
    ))
  }
  if (length(over_flags) > 0) {
    warn_list <- c(warn_list, sprintf(
      "Potential meteorological over-correction (sign flip) on: %s.",
      paste(over_flags, collapse = ", ")
    ))
  }
  if (sup$support_fraction < 0.9) {
    warn_list <- c(warn_list, sprintf(
      "Low marginal support fraction (%.2f < 0.90) vs pool.", sup$support_fraction
    ))
  }
  if (sup$extrapolation_rate > 0.1) {
    warn_list <- c(warn_list, sprintf(
      "High multivariate kNN extrapolation rate (%.2f > 0.10) vs pool.",
      sup$extrapolation_rate
    ))
  }
  if (!is.null(mc_se_summary) && mc_se_summary[["p95_rse"]] > 0.05) {
    warn_list <- c(warn_list, sprintf(
      "Monte Carlo P95 RSE is %.3f (> 0.05); increase n_samples or use sampling='balanced'.",
      mc_se_summary[["p95_rse"]]
    ))
  }
  if (!is.null(residual_diag) && isTRUE(residual_diag[["overfit_ratio"]] > 1.5)) {
    warn_list <- c(warn_list, sprintf(
      "Train/test residual ratio %.2f > 1.50 suggests in-sample overfitting.",
      residual_diag[["overfit_ratio"]]
    ))
  }

  structure(
    list(
      wrf_linear = as.numeric(wrf_lin),
      wrf_nonlinear = as.numeric(wrf_nl),
      r2_met_observed_linear = as.numeric(r2_obs_lin),
      r2_met_normalised_linear = as.numeric(r2_norm_lin),
      r2_met_observed_nonlinear = as.numeric(r2_obs_nl),
      r2_met_normalised_nonlinear = as.numeric(r2_norm_nl),
      variable_correlations = corr_df,
      overcorrection_flags = over_flags,
      support_fraction = as.numeric(sup$support_fraction),
      support_per_col = sup$per_col,
      extrapolation_rate = as.numeric(sup$extrapolation_rate),
      mc_se_summary = mc_se_summary,
      residual_diagnostics = residual_diag,
      warnings = warn_list
    ),
    class = "nm_normalisation_diagnostics"
  )
}


#' Tidy Summary of a Normalisation Diagnostic Report
#'
#' @param object An \code{nm_normalisation_diagnostics} object.
#' @param ... Ignored.
#'
#' @return A two-column data frame (\code{metric}, \code{value}).
#' @export
summary.nm_normalisation_diagnostics <- function(object, ...) {
  rows <- list(
    c("wrf_linear", object$wrf_linear),
    c("wrf_nonlinear", object$wrf_nonlinear),
    c("r2_met_observed_linear", object$r2_met_observed_linear),
    c("r2_met_normalised_linear", object$r2_met_normalised_linear),
    c("r2_met_observed_nonlinear", object$r2_met_observed_nonlinear),
    c("r2_met_normalised_nonlinear", object$r2_met_normalised_nonlinear),
    c("support_fraction", object$support_fraction),
    c("extrapolation_rate", object$extrapolation_rate),
    c("n_overcorrection_flags", length(object$overcorrection_flags))
  )
  if (!is.null(object$mc_se_summary)) {
    for (k in names(object$mc_se_summary)) {
      rows[[length(rows) + 1L]] <- c(paste0("mc_", k), object$mc_se_summary[[k]])
    }
  }
  if (!is.null(object$residual_diagnostics)) {
    for (k in names(object$residual_diagnostics)) {
      rows[[length(rows) + 1L]] <- c(paste0("residual_", k), object$residual_diagnostics[[k]])
    }
  }
  data.frame(
    metric = vapply(rows, function(r) as.character(r[1]), character(1)),
    value = vapply(rows, function(r) as.numeric(r[2]), numeric(1)),
    stringsAsFactors = FALSE
  )
}


#' Print a Normalisation Diagnostic Report
#'
#' @param x An \code{nm_normalisation_diagnostics} object.
#' @param ... Ignored.
#' @export
print.nm_normalisation_diagnostics <- function(x, ...) {
  wrf_nl <- if (is.finite(x$wrf_nonlinear)) {
    sprintf("%.1f%%", 100 * x$wrf_nonlinear)
  } else {
    "n/a"
  }
  cat(sprintf(
    "NormalisationDiagnostics: WRF(lin)=%.1f%%, WRF(nl)=%s\n",
    100 * x$wrf_linear, wrf_nl
  ))
  cat(sprintf(
    "  support=%.1f%%, extrapolation_rate=%.1f%%, overcorrection_flags=%s\n",
    100 * x$support_fraction, 100 * x$extrapolation_rate,
    if (length(x$overcorrection_flags) > 0) {
      paste(x$overcorrection_flags, collapse = ", ")
    } else {
      "none"
    }
  ))
  if (length(x$warnings) > 0) {
    cat("  warnings: ", paste(x$warnings, collapse = "; "), "\n", sep = "")
  }
  invisible(x)
}
