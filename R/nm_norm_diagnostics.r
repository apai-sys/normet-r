# Quality diagnostics for meteorological normalisation.
#
# Ported from normet-py's analysis/diagnostics.py:
#   nm_support_audit()                     marginal range support and kNN extrapolation
#   nm_counterfactual_separability_audit() OOF RC-score, interaction rho/W2 bounds,
#                                          power-transform scan, block-bootstrap upper
#                                          bound, boundary saturation and feature drivers
#   nm_diagnose_normalisation()            weather-removal fraction, over-correction
#                                          flags, support, MC SE, residual and
#                                          counterfactual separability audits.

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

.nm_oof_ridge_predict <- function(X, y, folds) {
  n <- length(y)
  oof <- rep(NA_real_, n)
  if (!is.matrix(X)) X <- matrix(X, ncol = 1L)
  if (n < 3L || ncol(X) == 0L) return(oof)
  eval_folds <- if (length(folds) > 0L) folds else list(list(train = seq_len(n), test = seq_len(n)))
  for (fold in eval_folds) {
    tr <- fold$train
    te <- fold$test
    if (length(tr) == 0L || length(te) == 0L) next
    x_tr <- X[tr, , drop = FALSE]
    x_te <- X[te, , drop = FALSE]
    mu <- colMeans(x_tr)
    sd <- apply(x_tr, 2L, .nm_sd_pop)
    sd[!is.finite(sd) | sd <= 1e-12] <- 1.0
    z_tr <- sweep(sweep(x_tr, MARGIN = 2L, STATS = mu, FUN = "-"), MARGIN = 2L, STATS = sd, FUN = "/")
    z_te <- sweep(sweep(x_te, MARGIN = 2L, STATS = mu, FUN = "-"), MARGIN = 2L, STATS = sd, FUN = "/")
    design_tr <- cbind(1.0, z_tr)
    design_te <- cbind(1.0, z_te)
    gram <- crossprod(design_tr)
    reg <- diag(nrow(gram)) * 1e-6
    reg[1L, 1L] <- 0.0
    coef <- tryCatch(
      solve(gram + reg, crossprod(design_tr, y[tr])),
      error = function(e) qr.solve(gram + reg, crossprod(design_tr, y[tr]))
    )
    oof[te] <- as.numeric(design_te %*% coef)
  }
  oof
}

.nm_oof_r2_raw <- function(y, oof_pred) {
  ok <- is.finite(oof_pred) & is.finite(y)
  if (!any(ok)) return(NA_real_)
  ym <- y[ok]
  pm <- oof_pred[ok]
  sst <- sum((ym - mean(ym))^2)
  if (sst <= 1e-12) return(0.0)
  1.0 - sum((ym - pm)^2) / sst
}

.nm_oof_r2_linear <- function(X, y, folds) {
  r2 <- .nm_oof_r2_raw(y, .nm_oof_ridge_predict(X, y, folds))
  if (is.finite(r2)) max(0.0, r2) else 0.0
}

# Base spline/polynomial ridge OOF predictor used as the nonlinear fallback
# when lightgbm is not installed. Expands each standardised feature with
# linear/quadratic/cubic terms, quartile hinge knots and (for <= 8 features)
# pairwise products, fitted with L2-regularised least squares.
.nm_oof_poly_spline_predict <- function(X, y, folds) {
  n <- length(y)
  if (!is.matrix(X)) X <- matrix(X, ncol = 1L)
  p <- ncol(X)
  if (n < 15L || p == 0L || length(folds) == 0L) return(NULL)

  expand_basis <- function(z, knots_list) {
    cols <- list(rep(1.0, nrow(z)))
    for (j in seq_len(ncol(z))) {
      zj <- z[, j]
      cols[[length(cols) + 1L]] <- zj
      cols[[length(cols) + 1L]] <- zj^2
      cols[[length(cols) + 1L]] <- zj^3
      for (kn in knots_list[[j]]) {
        cols[[length(cols) + 1L]] <- pmax(0.0, zj - kn)
      }
    }
    if (ncol(z) >= 2L && ncol(z) <= 8L) {
      for (j in seq_len(ncol(z) - 1L)) {
        for (k in seq.int(j + 1L, ncol(z))) {
          cols[[length(cols) + 1L]] <- z[, j] * z[, k]
        }
      }
    }
    do.call(cbind, cols)
  }

  oof <- rep(NA_real_, n)
  for (fold in folds) {
    tr <- fold$train
    te <- fold$test
    if (length(tr) < 5L || length(te) == 0L) next
    x_tr <- X[tr, , drop = FALSE]
    x_te <- X[te, , drop = FALSE]
    mu <- colMeans(x_tr)
    sd <- apply(x_tr, 2L, .nm_sd_pop)
    sd[!is.finite(sd) | sd <= 1e-12] <- 1.0
    z_tr <- sweep(sweep(x_tr, MARGIN = 2L, STATS = mu, FUN = "-"), MARGIN = 2L, STATS = sd, FUN = "/")
    z_te <- sweep(sweep(x_te, MARGIN = 2L, STATS = mu, FUN = "-"), MARGIN = 2L, STATS = sd, FUN = "/")
    knots_list <- lapply(seq_len(p), function(j) {
      unique(as.numeric(stats::quantile(z_tr[, j], probs = c(0.25, 0.5, 0.75), names = FALSE)))
    })
    d_tr <- expand_basis(z_tr, knots_list)
    d_te <- expand_basis(z_te, knots_list)
    gram <- crossprod(d_tr)
    reg <- diag(nrow(gram)) * 1.0
    reg[1L, 1L] <- 0.0
    coef <- tryCatch(
      solve(gram + reg, crossprod(d_tr, y[tr])),
      error = function(e) qr.solve(gram + reg, crossprod(d_tr, y[tr]))
    )
    oof[te] <- as.numeric(d_te %*% coef)
  }
  oof
}

# Nonlinear out-of-fold predictions using lightgbm when installed, falling back
# to the base spline/polynomial ridge learner when lightgbm is unavailable.
.nm_oof_nonlinear_predict <- function(X, y, folds, seed = 7654321L) {
  if (!is.matrix(X)) X <- matrix(X, ncol = 1L)
  if (length(y) < 15L || ncol(X) == 0L || length(folds) == 0L) return(NULL)
  if (!requireNamespace("lightgbm", quietly = TRUE)) {
    return(.nm_oof_poly_spline_predict(X, y, folds))
  }
  oof <- rep(NA_real_, length(y))
  for (idx in seq_along(folds)) {
    tr <- folds[[idx]]$train
    te <- folds[[idx]]$test
    if (length(tr) < 5L || length(te) == 0L) next
    x_tr <- X[tr, , drop = FALSE]
    x_te <- X[te, , drop = FALSE]
    min_leaf <- max(3L, min(10L, length(tr) %/% 15L))
    fit <- tryCatch(
      suppressWarnings({
        dtrain <- lightgbm::lgb.Dataset(data = x_tr, label = y[tr])
        lightgbm::lgb.train(
          params = list(
            objective = "regression",
            learning_rate = 0.08,
            num_leaves = 8L,
            max_depth = 5L,
            min_data_in_leaf = min_leaf,
            lambda_l2 = 1.0,
            num_threads = 1L,
            seed = as.integer(seed) + idx - 1L,
            verbose = -1L
          ),
          data = dtrain,
          nrounds = 35L,
          verbose = -1L
        )
      }),
      error = function(e) NULL
    )
    if (is.null(fit)) next
    pred <- tryCatch(
      as.numeric(stats::predict(fit, x_te)),
      error = function(e) NULL
    )
    if (!is.null(pred) && length(pred) == length(te)) oof[te] <- pred
  }
  if (!any(is.finite(oof))) {
    return(.nm_oof_poly_spline_predict(X, y, folds))
  }
  oof
}

# Nonlinear out-of-fold R^2 using lightgbm when installed or base spline/poly
# ridge fallback otherwise.
.nm_oof_r2_nonlinear <- function(X, y, folds, seed = 7654321L) {
  oof <- .nm_oof_nonlinear_predict(X, y, folds, seed = seed)
  if (is.null(oof)) return(NA_real_)
  r2 <- .nm_oof_r2_raw(y, oof)
  if (is.finite(r2)) max(0.0, r2) else NA_real_
}

.nm_power_transform <- function(y, gamma) {
  x <- pmax(as.numeric(y), 0.0) + 1.0
  if (abs(gamma) <= 1e-6) log(x) else (x^gamma - 1.0) / as.numeric(gamma)
}

.nm_rc_from_arrays <- function(r, c_hat) {
  m <- is.finite(r) & is.finite(c_hat)
  if (!any(m)) return(0.0)
  e0 <- mean(r[m]^2)
  if (e0 <= 1e-12) return(0.0)
  e1 <- mean((r[m] - c_hat[m])^2)
  max(0.0, (e0 - e1) / max(e0, 1e-12))
}

.nm_oof_rc_details <- function(X, r, folds, nonlinear = TRUE, seed = 7654321L) {
  if (mean(r^2) <= 1e-12) {
    return(list(
      rc_lin = 0.0,
      rc_nl = if (isTRUE(nonlinear)) 0.0 else NA_real_,
      c_lin = numeric(length(r))
    ))
  }
  c_lin <- .nm_oof_ridge_predict(X, r, folds)
  rc_lin <- .nm_rc_from_arrays(r, c_lin)
  rc_nl <- NA_real_
  if (isTRUE(nonlinear) && length(r) >= 30L && length(folds) > 0L && ncol(X) > 0L) {
    c_nl <- .nm_oof_nonlinear_predict(X, r, folds, seed = seed)
    if (!is.null(c_nl)) {
      rc_nl <- .nm_rc_from_arrays(r, c_nl)
    }
  }
  list(rc_lin = rc_lin, rc_nl = rc_nl, c_lin = c_lin)
}

.nm_best_spread_pred <- function(X, r2_target, folds, nonlinear = TRUE, seed = 7654321L) {
  best_v <- .nm_oof_ridge_predict(X, r2_target, folds)
  r2_lin <- .nm_oof_r2_raw(r2_target, best_v)
  best_r2 <- if (is.finite(r2_lin)) r2_lin else -Inf
  if (isTRUE(nonlinear) && length(r2_target) >= 30L && length(folds) > 0L) {
    v_nl <- .nm_oof_nonlinear_predict(X, r2_target, folds, seed = seed)
    if (!is.null(v_nl)) {
      r2_nl <- .nm_oof_r2_raw(r2_target, v_nl)
      if (is.finite(r2_nl) && r2_nl > best_r2) {
        best_r2 <- r2_nl
        best_v <- v_nl
      }
    }
  }
  list(pred = best_v, r2 = best_r2)
}

.nm_interaction_rho_lower_bound <- function(X, r, folds, nonlinear = TRUE,
                                            seed = 7654321L, spread = NULL) {
  if (length(r) < 3L || ncol(X) == 0L) return(c(rho = 0.0, spread_r2 = 0.0))
  sp <- if (is.null(spread)) {
    .nm_best_spread_pred(X, r^2, folds, nonlinear = nonlinear, seed = seed)
  } else {
    spread
  }
  best_v <- sp$pred
  best_r2 <- sp$r2
  if (!is.finite(best_r2) || best_r2 <= 0.0) return(c(rho = 0.0, spread_r2 = 0.0))
  mask <- is.finite(best_v) & is.finite(r)
  if (!any(mask)) return(c(rho = 0.0, spread_r2 = 0.0))
  sigma_hat <- sqrt(pmax(best_v[mask], 0.0))
  var_sig <- mean((sigma_hat - mean(sigma_hat))^2)
  denom <- max(mean(r[mask]^2), 1e-12)
  rho <- min(max(2.0 * var_sig / denom, 0.0), 2.0)
  c(rho = rho, spread_r2 = best_r2)
}

.nm_interaction_w2_lower_bound <- function(X, r, folds, nonlinear = TRUE,
                                           seed = 7654321L, spread = NULL) {
  n <- length(r)
  if (n < 20L || ncol(X) == 0L) return(0.0)
  sp <- if (is.null(spread)) {
    .nm_best_spread_pred(X, r^2, folds, nonlinear = nonlinear, seed = seed)
  } else {
    spread
  }
  score <- sp$pred
  best_r2 <- sp$r2
  if (!is.finite(best_r2) || best_r2 <= 0.0 || !any(is.finite(score))) {
    score <- rep(NA_real_, n)
    for (fold in folds) {
      tr <- fold$train
      te <- fold$test
      if (length(tr) == 0L || length(te) == 0L) next
      x_tr <- X[tr, , drop = FALSE]
      x_te <- X[te, , drop = FALSE]
      mu <- colMeans(x_tr)
      sd <- apply(x_tr, 2L, .nm_sd_pop)
      sd[!is.finite(sd) | sd <= 1e-9] <- 1.0
      z_tr <- sweep(sweep(x_tr, MARGIN = 2L, STATS = mu, FUN = "-"), MARGIN = 2L, STATS = sd, FUN = "/")
      z_te <- sweep(sweep(x_te, MARGIN = 2L, STATS = mu, FUN = "-"), MARGIN = 2L, STATS = sd, FUN = "/")
      v1 <- tryCatch(svd(z_tr, nu = 0L, nv = 1L)$v[, 1L], error = function(e) NULL)
      score[te] <- if (!is.null(v1)) as.numeric(z_te %*% v1) else z_te[, 1L]
    }
  }
  ok <- is.finite(score) & is.finite(r)
  if (sum(ok) < 20L) return(0.0)
  sc <- score[ok]
  rv <- r[ok]
  rv_c <- rv - mean(rv)
  denom <- max(mean(rv_c^2), 1e-12)
  ord <- order(sc, method = "radix")
  m_len <- length(ord)
  n_bins <- min(6L, max(2L, m_len %/% 25L))
  base_sz <- m_len %/% n_bins
  rem <- m_len %% n_bins
  bins <- list()
  pos <- 1L
  for (b_i in seq_len(n_bins)) {
    sz <- base_sz + if (b_i <= rem) 1L else 0L
    if (sz >= 5L) {
      bins[[length(bins) + 1L]] <- ord[seq.int(pos, pos + sz - 1L)]
    }
    pos <- pos + sz
  }
  if (length(bins) < 2L) return(0.0)
  q_grid <- seq(0.05, 0.95, length.out = 19L)

  grouped_w2 <- function(vals) {
    q_bar <- stats::quantile(vals, probs = q_grid, names = FALSE)
    w_sum <- 0.0
    acc <- 0.0
    for (b in bins) {
      nb <- length(b)
      w_sum <- w_sum + nb
      qb <- stats::quantile(vals[b], probs = q_grid, names = FALSE)
      acc <- acc + nb * mean((qb - q_bar)^2)
    }
    acc / max(w_sum, 1.0)
  }

  w2_null <- .nm_with_local_seed(seed, function() {
    tot <- 0.0
    for (rep_i in seq_len(8L)) {
      tot <- tot + grouped_w2(rv_c[sample.int(length(rv_c))])
    }
    tot / 8.0
  })
  min(max(2.0 * max(0.0, grouped_w2(rv_c) - w2_null) / denom, 0.0), 2.0)
}

.nm_block_bootstrap_rc_upper <- function(r, c_lin, block_length = 24L, n_boot = 200L,
                                         seed = 7654321L) {
  m <- is.finite(r) & is.finite(c_lin)
  r_m <- r[m]
  c_m <- c_lin[m]
  n_m <- length(r_m)
  n_boot <- suppressWarnings(as.integer(n_boot)[1L])
  if (n_m < 10L || is.na(n_boot) || n_boot < 1L) return(NaN)
  b <- max(1L, min(as.integer(block_length)[1L], n_m %/% 2L))
  n_starts <- n_m - b + 1L
  k <- as.integer(ceiling(n_m / b))
  offsets <- seq.int(0L, b - 1L)
  boots <- .nm_with_local_seed(seed, function() {
    out <- numeric(n_boot)
    for (bi in seq_len(n_boot)) {
      starts <- sample.int(n_starts, size = k, replace = TRUE)
      idx <- as.integer(outer(offsets, starts, "+"))[seq_len(n_m)]
      out[bi] <- .nm_rc_from_arrays(r_m[idx], c_m[idx])
    }
    out
  })
  as.numeric(stats::quantile(boots, probs = 0.95, names = FALSE, na.rm = TRUE))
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
      per_col = stats::setNames(numeric(0), character(0)),
      extrapolation_rate = 0.0,
      knn_threshold = NaN,
      n_target = n_target,
      n_pool = n_pool
    ))
  }

  per_col <- stats::setNames(numeric(length(use_cols)), use_cols)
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
    knn_thresh <- as.numeric(stats::quantile(pool_k, probs = quantile, names = FALSE))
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


#' Audit Counterfactual Residual-Reuse Separability
#'
#' Evaluates whether factual residuals \eqn{r_t = y_t - \hat{y}_t} satisfy
#' disturbance-meteorology separability required for counterfactual residual
#' reuse. Mirrors Python \code{analysis/diagnostics.py::counterfactual_separability_audit}:
#' computes out-of-fold linear and nonlinear residual-correction (RC) scores,
#' moving-block-bootstrap 95th-percentile upper bound, last-block RC score,
#' variance-based (\eqn{\rho_{\mathrm{lb}}}) and grouped 2-Wasserstein
#' (\eqn{W_{2,\mathrm{lb}}}) interaction lower bounds in raw and \code{log1p}
#' coordinates, an optimal power-transform scan over \eqn{\gamma \in \{0, 0.25, 0.5, 0.75, 1\}},
#' lower- and upper-boundary saturation rates, residual fresh-information share,
#' per-feature RC and interaction drivers, and a recommended coordinate.
#'
#' @param y_obs Numeric vector of observed target values.
#' @param y_fact Numeric vector of factual model predictions aligned with
#'   \code{y_obs}.
#' @param X_met Numeric matrix, data frame, or vector of meteorological
#'   predictors aligned with \code{y_obs}.
#' @param folds Optional list of \code{list(train = ..., test = ...)} index
#'   folds (as returned by \code{\link{nm_blocked_time_cv}}). When \code{NULL},
#'   up to 3 contiguous temporal blocks are formed automatically.
#' @param nonlinear Logical; when \code{TRUE} (default), evaluate nonlinear OOF
#'   RC and spread models using \pkg{lightgbm} when installed or a base
#'   spline/polynomial ridge fallback otherwise.
#' @param met_names Optional character vector naming the columns of
#'   \code{X_met}. Defaults to \code{colnames(X_met)} when available, else
#'   \code{"x0"}, \code{"x1"}, \dots
#' @param n_boot Number of moving-block bootstrap replicates for
#'   \code{rc_score_linear_upper95}. Default 200.
#' @param block_length Block length for the moving-block bootstrap. Default 24.
#' @param seed RNG seed for bootstrap, permutation null, and nonlinear folds.
#'   Default 7654321.
#'
#' @return A list of class \code{nm_separability_audit} with fields
#'   \code{n_obs}, \code{rc_score_linear}, \code{rc_score_nonlinear},
#'   \code{rc_score_linear_upper95}, \code{rc_score_last_block},
#'   \code{interaction_rho_lb_raw}, \code{interaction_rho_lb_log},
#'   \code{interaction_w2_lb_raw}, \code{interaction_w2_lb_log},
#'   \code{optimal_power_gamma}, \code{interaction_rho_lb_optimal_power},
#'   \code{spread_r2_raw}, \code{spread_r2_log},
#'   \code{floor_saturation_rate}, \code{ceiling_saturation_rate},
#'   \code{residual_fresh_share}, \code{rc_by_feature},
#'   \code{rho_lb_by_feature}, \code{top_rc_feature},
#'   \code{top_interaction_feature} and \code{recommended_coordinate}.
#' @export
nm_counterfactual_separability_audit <- function(y_obs,
                                                 y_fact,
                                                 X_met,
                                                 folds = NULL,
                                                 nonlinear = TRUE,
                                                 met_names = NULL,
                                                 n_boot = 200L,
                                                 block_length = 24L,
                                                 seed = 7654321L) {
  y_o <- suppressWarnings(as.numeric(y_obs))
  y_f <- suppressWarnings(as.numeric(y_fact))
  if (length(y_f) != length(y_o)) {
    stop(sprintf(
      "Length mismatch between y_obs (%d) and y_fact (%d).",
      length(y_o), length(y_f)
    ), call. = FALSE)
  }

  col_names_in <- NULL
  if (is.data.frame(X_met)) {
    col_names_in <- colnames(X_met)
    X_arr <- if (ncol(X_met) > 0L) {
      do.call(cbind, lapply(X_met, function(v) suppressWarnings(as.numeric(v))))
    } else {
      matrix(numeric(0), nrow = nrow(X_met), ncol = 0L)
    }
  } else if (is.matrix(X_met)) {
    col_names_in <- colnames(X_met)
    X_arr <- matrix(suppressWarnings(as.numeric(X_met)), nrow = nrow(X_met), ncol = ncol(X_met))
  } else {
    X_arr <- matrix(suppressWarnings(as.numeric(X_met)), ncol = 1L)
  }

  if (nrow(X_arr) != length(y_o)) {
    stop(sprintf(
      "Length mismatch between y_obs (%d) and X_met (%d).",
      length(y_o), nrow(X_arr)
    ), call. = FALSE)
  }

  n_features <- ncol(X_arr)
  feat_names <- if (!is.null(met_names) && length(met_names) == n_features) {
    as.character(met_names)
  } else if (!is.null(col_names_in) && length(col_names_in) == n_features) {
    as.character(col_names_in)
  } else if (n_features > 0L) {
    paste0("x", seq_len(n_features) - 1L)
  } else {
    character(0)
  }

  ok <- is.finite(y_o) & is.finite(y_f)
  if (n_features > 0L) {
    ok <- ok & (rowSums(!is.finite(X_arr)) == 0L)
  }
  n_ok <- sum(ok)

  if (n_ok < 10L) {
    return(structure(
      list(
        n_obs = as.integer(n_ok),
        rc_score_linear = NaN,
        rc_score_nonlinear = if (isTRUE(nonlinear)) NaN else NA_real_,
        rc_score_linear_upper95 = NaN,
        rc_score_last_block = NaN,
        interaction_rho_lb_raw = NaN,
        interaction_rho_lb_log = NaN,
        interaction_w2_lb_raw = NaN,
        interaction_w2_lb_log = NaN,
        optimal_power_gamma = NaN,
        interaction_rho_lb_optimal_power = NaN,
        spread_r2_raw = NaN,
        spread_r2_log = NaN,
        floor_saturation_rate = NaN,
        ceiling_saturation_rate = NaN,
        residual_fresh_share = NaN,
        rc_by_feature = stats::setNames(numeric(0), character(0)),
        rho_lb_by_feature = stats::setNames(numeric(0), character(0)),
        top_rc_feature = NULL,
        top_interaction_feature = NULL,
        recommended_coordinate = "insufficient_data"
      ),
      class = "nm_separability_audit"
    ))
  }

  yo <- y_o[ok]
  yf <- y_f[ok]
  Xm <- X_arr[ok, , drop = FALSE]

  if (!is.null(folds) && all(ok)) {
    use_folds <- folds
  } else if (n_ok >= 15L) {
    n_splits <- min(3L, n_ok %/% 5L)
    edges <- as.integer(floor(seq(0, n_ok, length.out = n_splits + 1L)))
    all_idx <- seq_len(n_ok)
    use_folds <- list()
    for (k in seq_len(n_splits)) {
      s <- edges[k] + 1L
      e <- edges[k + 1L]
      if (e >= s && (s > 1L || e < n_ok)) {
        te <- seq.int(s, e)
        tr <- all_idx[-te]
        use_folds[[length(use_folds) + 1L]] <- list(train = tr, test = te)
      }
    }
    if (length(use_folds) == 0L) {
      use_folds <- list(list(train = all_idx, test = all_idx))
    }
  } else {
    all_idx <- seq_len(n_ok)
    use_folds <- list(list(train = all_idx, test = all_idx))
  }

  r_raw <- yo - yf
  rc_det <- .nm_oof_rc_details(Xm, r_raw, use_folds, nonlinear = isTRUE(nonlinear), seed = seed)
  rc_lin <- rc_det$rc_lin
  rc_nl <- rc_det$rc_nl
  c_lin <- rc_det$c_lin

  rc_upper95 <- .nm_block_bootstrap_rc_upper(
    r_raw, c_lin, block_length = block_length, n_boot = n_boot, seed = seed
  )
  last_te <- if (length(use_folds) >= 2L) use_folds[[length(use_folds)]]$test else integer(0)
  rc_last <- if (length(last_te) > 0L) {
    .nm_rc_from_arrays(r_raw[last_te], c_lin[last_te])
  } else {
    rc_lin
  }

  spread_raw <- if (n_features > 0L) {
    .nm_best_spread_pred(Xm, r_raw^2, use_folds, nonlinear = isTRUE(nonlinear), seed = seed)
  } else {
    NULL
  }
  rho_raw_pair <- .nm_interaction_rho_lower_bound(
    Xm, r_raw, use_folds, nonlinear = isTRUE(nonlinear), seed = seed, spread = spread_raw
  )
  rho_raw <- rho_raw_pair[["rho"]]
  spread_r2_raw <- rho_raw_pair[["spread_r2"]]
  w2_raw <- .nm_interaction_w2_lower_bound(
    Xm, r_raw, use_folds, nonlinear = isTRUE(nonlinear), seed = seed, spread = spread_raw
  )

  if (all(yo >= -1e-9) && all(yf >= -1e-9)) {
    r_log <- log1p(pmax(yo, 0.0)) - log1p(pmax(yf, 0.0))
    spread_log <- if (n_features > 0L) {
      .nm_best_spread_pred(Xm, r_log^2, use_folds, nonlinear = isTRUE(nonlinear), seed = seed)
    } else {
      NULL
    }
    rho_log_pair <- .nm_interaction_rho_lower_bound(
      Xm, r_log, use_folds, nonlinear = isTRUE(nonlinear), seed = seed, spread = spread_log
    )
    rho_log <- rho_log_pair[["rho"]]
    spread_r2_log <- rho_log_pair[["spread_r2"]]
    w2_log <- .nm_interaction_w2_lower_bound(
      Xm, r_log, use_folds, nonlinear = isTRUE(nonlinear), seed = seed, spread = spread_log
    )
    opt_gamma <- 0.0
    rho_opt <- Inf
    for (g in c(0.0, 0.25, 0.5, 0.75, 1.0)) {
      rho_g <- if (g == 0.0) {
        rho_log
      } else {
        r_g <- .nm_power_transform(yo, g) - .nm_power_transform(yf, g)
        .nm_interaction_rho_lower_bound(
          Xm, r_g, use_folds, nonlinear = isTRUE(nonlinear), seed = seed
        )[["rho"]]
      }
      if (rho_g < rho_opt - 1e-12) {
        opt_gamma <- g
        rho_opt <- rho_g
      }
    }
  } else {
    rho_log <- NaN
    spread_r2_log <- NaN
    w2_log <- NaN
    opt_gamma <- 1.0
    rho_opt <- rho_raw
  }

  hi <- max(yo)
  lo <- min(yo)
  rng_y <- hi - lo
  if (lo >= -1e-9) {
    med_abs <- stats::median(abs(yo))
    tol_zero <- if (is.finite(med_abs) && med_abs > 1e-6) max(1e-6, 0.01 * med_abs) else 1e-6
    floor_rate <- mean(yo <= tol_zero)
    if (floor_rate == 0.0 && rng_y > 1e-12) {
      n_lo <- sum(yo <= lo + max(1e-7, 1e-5 * rng_y))
      if (n_lo >= max(3L, as.integer(0.02 * n_ok))) {
        floor_rate <- n_lo / n_ok
      }
    }
  } else {
    floor_rate <- 0.0
  }
  ceiling_rate <- if (rng_y <= 1e-12) {
    1.0
  } else {
    n_hi <- sum(yo >= hi - max(1e-7, 1e-5 * rng_y))
    if (n_hi <= 1L) 0.0 else n_hi / n_ok
  }

  ac1 <- .nm_lag_autocorr(r_raw, 1L)
  fresh_share <- if (is.finite(ac1)) min(max(1.0 - max(0.0, ac1), 0.0), 1.0) else NaN

  rc_by_feature <- stats::setNames(numeric(n_features), feat_names)
  rho_lb_by_feature <- stats::setNames(numeric(n_features), feat_names)
  for (j in seq_len(n_features)) {
    xj <- Xm[, j, drop = FALSE]
    rc_by_feature[[j]] <- as.numeric(
      .nm_oof_rc_details(xj, r_raw, use_folds, nonlinear = FALSE, seed = seed)$rc_lin
    )
    rho_lb_by_feature[[j]] <- as.numeric(
      .nm_interaction_rho_lower_bound(xj, r_raw, use_folds, nonlinear = FALSE, seed = seed)[["rho"]]
    )
  }
  top_rc <- if (n_features > 0L) feat_names[which.max(rc_by_feature)] else NULL
  top_inter <- if (n_features > 0L) feat_names[which.max(rho_lb_by_feature)] else NULL

  if (is.finite(rho_log)) {
    if (rho_raw >= 0.15 && rho_log >= 0.15) {
      rec_coord <- "conserved_or_rank"
    } else if (rho_raw >= 0.05 && rho_log < 0.6 * rho_raw) {
      rec_coord <- "log1p"
    } else if (rho_raw < 0.05 && rho_log < 0.05) {
      rec_coord <- "raw_or_log"
    } else {
      rec_coord <- if (rho_log < rho_raw) "log1p" else "raw"
    }
  } else {
    rec_coord <- if (rho_raw >= 0.15) "conserved_or_rank" else "raw"
  }

  structure(
    list(
      n_obs = as.integer(n_ok),
      rc_score_linear = as.numeric(rc_lin),
      rc_score_nonlinear = as.numeric(rc_nl),
      rc_score_linear_upper95 = as.numeric(rc_upper95),
      rc_score_last_block = as.numeric(rc_last),
      interaction_rho_lb_raw = as.numeric(rho_raw),
      interaction_rho_lb_log = as.numeric(rho_log),
      interaction_w2_lb_raw = as.numeric(w2_raw),
      interaction_w2_lb_log = as.numeric(w2_log),
      optimal_power_gamma = as.numeric(opt_gamma),
      interaction_rho_lb_optimal_power = as.numeric(rho_opt),
      spread_r2_raw = as.numeric(spread_r2_raw),
      spread_r2_log = as.numeric(spread_r2_log),
      floor_saturation_rate = as.numeric(floor_rate),
      ceiling_saturation_rate = as.numeric(ceiling_rate),
      residual_fresh_share = as.numeric(fresh_share),
      rc_by_feature = rc_by_feature,
      rho_lb_by_feature = rho_lb_by_feature,
      top_rc_feature = top_rc,
      top_interaction_feature = top_inter,
      recommended_coordinate = rec_coord
    ),
    class = "nm_separability_audit"
  )
}


#' Print a Counterfactual Separability Audit
#'
#' @param x An \code{nm_separability_audit} object from
#'   \code{\link{nm_counterfactual_separability_audit}}.
#' @param ... Ignored.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_separability_audit <- function(x, ...) {
  fmt <- function(v) {
    if (is.numeric(v) && length(v) == 1L && is.finite(v)) sprintf("%.3f", v) else "n/a"
  }
  cat(sprintf(
    "CounterfactualSeparabilityAudit (n=%d): recommended=%s\n",
    as.integer(x$n_obs), as.character(x$recommended_coordinate)
  ))
  cat(sprintf(
    "  RC-score: lin=%s (upper95=%s, last=%s), nl=%s\n",
    fmt(x$rc_score_linear), fmt(x$rc_score_linear_upper95),
    fmt(x$rc_score_last_block), fmt(x$rc_score_nonlinear)
  ))
  cat(sprintf(
    "  interaction rho_lb: raw=%s, log1p=%s, opt_power=%s (gamma=%s)\n",
    fmt(x$interaction_rho_lb_raw), fmt(x$interaction_rho_lb_log),
    fmt(x$interaction_rho_lb_optimal_power), fmt(x$optimal_power_gamma)
  ))
  cat(sprintf(
    "  interaction W2_lb: raw=%s, log1p=%s; saturation: floor=%s, ceiling=%s\n",
    fmt(x$interaction_w2_lb_raw), fmt(x$interaction_w2_lb_log),
    fmt(x$floor_saturation_rate), fmt(x$ceiling_saturation_rate)
  ))
  if (!is.null(x$top_rc_feature) || !is.null(x$top_interaction_feature)) {
    cat(sprintf(
      "  top drivers: rc=%s, interaction=%s\n",
      if (!is.null(x$top_rc_feature)) x$top_rc_feature else "none",
      if (!is.null(x$top_interaction_feature)) x$top_interaction_feature else "none"
    ))
  }
  invisible(x)
}


#' Diagnose a De-Weathering Result
#'
#' Runs the weather-removal, over-correction, support, residual and
#' counterfactual separability audits on a normalised series. Mirrors
#' normet-py's \code{diagnose_normalisation}: linear (and optionally nonlinear)
#' out-of-fold Weather Removal Fractions, per-variable Spearman attenuation
#' with sign-flip detection, support and kNN extrapolation against the pool, a
#' Monte Carlo SE summary, out-of-sample residual checks, and
#' \code{\link{nm_counterfactual_separability_audit}} when factual predictions
#' are available.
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
#' @param nonlinear_wrf Compute a nonlinear out-of-fold WRF (and nonlinear
#'   separability probes) in addition to linear models. Default TRUE.
#' @param seed Seed for the nonlinear cross-validator and bootstrap checks.
#' @param temp_col Optional temperature column name in \code{df_met} (reserved
#'   for thermal-mediation and diurnal-EIV causal-physics audits; when
#'   \code{NULL}, inferred from common temperature column names).
#' @param audit_separability Logical; run
#'   \code{\link{nm_counterfactual_separability_audit}} when factual
#'   predictions are available. Default \code{TRUE}.
#' @param audit_mediation Logical; reserved hook for thermal-mediation auditing.
#'   Default \code{FALSE}.
#' @param audit_eiv Logical; reserved hook for diurnal errors-in-variables
#'   auditing. Default \code{FALSE}.
#'
#' @return A list of class \code{nm_normalisation_diagnostics} with fields
#'   \code{wrf_linear}, \code{wrf_nonlinear},
#'   \code{r2_met_observed_linear}, \code{r2_met_normalised_linear},
#'   \code{r2_met_observed_nonlinear}, \code{r2_met_normalised_nonlinear},
#'   \code{variable_correlations} (data frame), \code{overcorrection_flags},
#'   \code{support_fraction}, \code{support_per_col},
#'   \code{extrapolation_rate}, \code{mc_se_summary},
#'   \code{residual_diagnostics}, \code{counterfactual_diagnostics},
#'   \code{thermal_mediation}, \code{diurnal_eiv} and \code{warnings}.
#'   \code{summary()} returns a tidy metric/value table.
#' @export
nm_diagnose_normalisation <- function(df_norm, df_met, met_cols = NULL,
                                      normalised_col = "normalised",
                                      observed_col = "observed",
                                      resample_df = NULL, model = NULL,
                                      nonlinear_wrf = TRUE, seed = 7654321,
                                      temp_col = NULL,
                                      audit_separability = TRUE,
                                      audit_mediation = FALSE,
                                      audit_eiv = FALSE) {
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
        p95_se = as.numeric(stats::quantile(se[ok_se], probs = 0.95, names = FALSE)),
        median_rse = stats::median(rse),
        p95_rse = as.numeric(stats::quantile(rse, probs = 0.95, names = FALSE))
      )
    }
  }

  residual_diag <- NULL
  cf_diag <- NULL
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
    n_cf <- sum(ok_f)
    if (n_cf >= 5) {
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
    if (isTRUE(audit_separability) && n_cf >= 10L) {
      sub_folds <- if (all(ok_f) && length(folds) > 0L) {
        folds
      } else if (n_cf >= 15L && min(3L, n_cf %/% 5L) >= 2L) {
        nm_blocked_time_cv(
          data.frame(date = norm_al$date[ok_f]),
          n_splits = min(3L, n_cf %/% 5L),
          embargo = 0
        )
      } else {
        NULL
      }
      cf_diag <- nm_counterfactual_separability_audit(
        y_obs = y_obs[ok_f],
        y_fact = y_fact[ok_f],
        X_met = X_mat[ok_f, , drop = FALSE],
        folds = sub_folds,
        nonlinear = isTRUE(nonlinear_wrf),
        met_names = inferred,
        seed = seed
      )
    }
  }

  # Extensible causal-physics slots (thermal mediation & diurnal EIV).
  resolved_temp <- if (!is.null(temp_col) && temp_col %in% colnames(met_al)) {
    temp_col
  } else {
    temp_cands <- inferred[tolower(inferred) %in% c("t2m", "temp", "temperature", "air_temp", "tas", "t_2m")]
    if (length(temp_cands) > 0L) temp_cands[1L] else NULL
  }
  med_diag <- NULL
  eiv_diag <- NULL
  if (isTRUE(audit_mediation) && !is.null(resolved_temp) && n >= 40L) {
    med_fn <- get0("nm_audit_thermal_mediation", mode = "function", inherits = TRUE)
    if (is.function(med_fn)) {
      med_diag <- tryCatch({
        disp_for_med <- inferred[
          inferred != resolved_temp & !tolower(inferred) %in% c("ssrd", "rh", "d2m", "dewpoint")
        ]
        med_df <- met_al[, unique(c(resolved_temp, disp_for_med)), drop = FALSE]
        med_df[["__obs__"]] <- y_obs
        med_df$date <- norm_al$date
        do.call(med_fn, list(
          med_df,
          target = "__obs__",
          temp_col = resolved_temp,
          dispersion_vars = if (length(disp_for_med) > 0L) disp_for_med else NULL
        ))
      }, error = function(e) NULL)
    }
  }
  if (isTRUE(audit_eiv) && n >= 48L) {
    eiv_fn <- get0("nm_audit_diurnal_eiv", mode = "function", inherits = TRUE)
    if (is.function(eiv_fn)) {
      hrs <- as.POSIXlt(norm_al$date, tz = "UTC")$hour
      if (sum(hrs %in% c(13L, 14L, 15L, 16L)) >= 15L &&
          sum(hrs %in% c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L)) >= 15L) {
        eiv_diag <- tryCatch({
          blh_cands <- inferred[tolower(inferred) %in% c("blh", "pblh")]
          ws_cands <- inferred[tolower(inferred) %in% c("ws", "wind_speed")]
          do.call(eiv_fn, list(
            norm_al,
            met_al,
            normalised_col = normalised_col,
            observed_col = observed_col,
            blh_col = if (length(blh_cands) > 0L) blh_cands[1L] else "blh",
            ws_col = if (length(ws_cands) > 0L) ws_cands[1L] else "ws",
            temp_col = if (!is.null(resolved_temp)) resolved_temp else "t2m"
          ))
        }, error = function(e) NULL)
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
  if (!is.null(residual_diag) &&
      "overfit_ratio" %in% names(residual_diag) &&
      isTRUE(residual_diag[["overfit_ratio"]] > 1.5)) {
    warn_list <- c(warn_list, sprintf(
      "Train/test residual ratio %.2f > 1.50 suggests in-sample overfitting.",
      residual_diag[["overfit_ratio"]]
    ))
  }
  if (!is.null(cf_diag)) {
    rc_lin_v <- as.numeric(cf_diag$rc_score_linear)
    rc_nl_v <- as.numeric(cf_diag$rc_score_nonlinear)
    if ((is.finite(rc_lin_v) && rc_lin_v > 0.10) ||
        (length(rc_nl_v) == 1L && is.finite(rc_nl_v) && rc_nl_v > 0.15)) {
      warn_list <- c(warn_list, sprintf(
        "Factual residual retains meteorological predictability (RC-score=%.2f); action-contrast bias may affect counterfactuals (consider refit or residual debiasing).",
        rc_lin_v
      ))
    }
    rho_r <- as.numeric(cf_diag$interaction_rho_lb_raw)
    rho_l <- as.numeric(cf_diag$interaction_rho_lb_log)
    if (is.finite(rho_r) && rho_r > 0.15) {
      if (is.finite(rho_l) && rho_l < 0.6 * rho_r) {
        warn_list <- c(warn_list, sprintf(
          "Raw-coordinate residual spread varies strongly with meteorology (rho_lb_raw=%.2f vs rho_lb_log=%.2f); recommend log_transform=TRUE / paired='log_ratio'.",
          rho_r, rho_l
        ))
      } else {
        warn_list <- c(warn_list, sprintf(
          "Non-separable meteorology-emission interaction detected in both raw and log coordinates (rho_lb_raw=%.2f); recommend nm_normalise_ox_invariant or paired_mode='rank'.",
          rho_r
        ))
      }
    }
    fr <- as.numeric(cf_diag$floor_saturation_rate)
    if (is.finite(fr) && fr > 0.10) {
      warn_list <- c(warn_list, sprintf(
        "Lower-boundary saturation rate is %.1f%% (> 10%%); disturbance separability weakens near the floor.",
        100.0 * fr
      ))
    }
    cr <- as.numeric(cf_diag$ceiling_saturation_rate)
    if (is.finite(cr) && cr > 0.10) {
      warn_list <- c(warn_list, sprintf(
        "Upper-boundary saturation rate is %.1f%% (> 10%%); ceiling clipping weakens disturbance separability.",
        100.0 * cr
      ))
    }
  }
  if (!is.null(med_diag) && isTRUE(med_diag$over_adjustment_risk %in% c("high", "moderate"))) {
    warn_list <- c(warn_list, sprintf(
      "Trap 1 thermal-mediation risk is %s (heating kink p=%.3g, base=%.1f C): full temperature resampling may over-adjust T -> E -> Y emissions.",
      med_diag$over_adjustment_risk,
      as.numeric(med_diag$heating_kink_p_value),
      as.numeric(med_diag$heating_base_c)
    ))
  }
  if (!is.null(eiv_diag) && isTRUE(eiv_diag$severity %in% c("high", "moderate"))) {
    warn_list <- c(warn_list, sprintf(
      "Trap 3 nocturnal BLH EIV leakage severity is %s (night R2=%.1f%% vs day R2=%.1f%%).",
      eiv_diag$severity,
      100.0 * as.numeric(eiv_diag$night_proxy_leakage_r2),
      100.0 * as.numeric(eiv_diag$day_proxy_leakage_r2)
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
      counterfactual_diagnostics = cf_diag,
      thermal_mediation = med_diag,
      diurnal_eiv = eiv_diag,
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
  metrics <- c(
    "wrf_linear",
    "wrf_nonlinear",
    "r2_met_observed_linear",
    "r2_met_normalised_linear",
    "r2_met_observed_nonlinear",
    "r2_met_normalised_nonlinear",
    "support_fraction",
    "extrapolation_rate",
    "n_overcorrection_flags"
  )
  vals <- list(
    object$wrf_linear,
    object$wrf_nonlinear,
    object$r2_met_observed_linear,
    object$r2_met_normalised_linear,
    object$r2_met_observed_nonlinear,
    object$r2_met_normalised_nonlinear,
    object$support_fraction,
    object$extrapolation_rate,
    as.numeric(length(object$overcorrection_flags))
  )

  append_block <- function(mapping, prefix, allow = NULL) {
    if (is.null(mapping) || length(mapping) == 0L) return(invisible(NULL))
    keys <- if (!is.null(allow)) intersect(allow, names(mapping)) else names(mapping)
    for (k in keys) {
      v <- mapping[[k]]
      if (is.list(v) || (!is.null(names(v)) && length(v) != 1L) || length(v) > 1L) next
      if (k %in% c("rc_by_feature", "rho_lb_by_feature")) next
      metrics <<- c(metrics, paste0(prefix, k))
      vals[[length(vals) + 1L]] <<- if (is.null(v) || length(v) == 0L) NA_character_ else v
    }
  }

  append_block(object$mc_se_summary, "mc_")
  append_block(object$residual_diagnostics, "residual_")
  append_block(object$counterfactual_diagnostics, "cf_")
  append_block(
    object$thermal_mediation,
    "mediation_",
    c(
      "over_adjustment_risk",
      "heating_base_c",
      "heating_kink_slope",
      "heating_kink_p_value",
      "hdd_variance_share"
    )
  )
  append_block(
    object$diurnal_eiv,
    "eiv_",
    c(
      "severity",
      "trend_night_minus_day_per_year",
      "trend_diff_p_value",
      "day_proxy_leakage_r2",
      "night_proxy_leakage_r2",
      "stagnation_divergence_spearman"
    )
  )

  all_numeric <- all(vapply(vals, function(v) is.numeric(v) && length(v) == 1L, logical(1)))
  value_col <- if (all_numeric) {
    vapply(vals, as.numeric, numeric(1))
  } else {
    vapply(vals, function(v) if (is.na(v)) NA_character_ else as.character(v), character(1))
  }
  data.frame(
    metric = metrics,
    value = value_col,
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
  if (!is.null(x$counterfactual_diagnostics)) {
    cf <- x$counterfactual_diagnostics
    fmt3 <- function(v) {
      if (is.numeric(v) && length(v) == 1L && is.finite(v)) sprintf("%.3f", v) else "n/a"
    }
    cat(sprintf(
      "  separability: RC(lin)=%s, rho_lb(raw=%s, log=%s), rec=%s\n",
      fmt3(cf$rc_score_linear),
      fmt3(cf$interaction_rho_lb_raw),
      fmt3(cf$interaction_rho_lb_log),
      as.character(cf$recommended_coordinate)
    ))
  }
  cp_parts <- character(0)
  if (!is.null(x$thermal_mediation)) {
    risk <- x$thermal_mediation$over_adjustment_risk
    cp_parts <- c(cp_parts, paste0("Trap1_mediation=", if (!is.null(risk)) risk else "n/a"))
  }
  if (!is.null(x$diurnal_eiv)) {
    sev <- x$diurnal_eiv$severity
    cp_parts <- c(cp_parts, paste0("Trap3_eiv=", if (!is.null(sev)) sev else "n/a"))
  }
  if (length(cp_parts) > 0L) {
    cat("  causal_physics: ", paste(cp_parts, collapse = ", "), "\n", sep = "")
  }
  if (length(x$warnings) > 0) {
    cat("  warnings: ", paste(x$warnings, collapse = "; "), "\n", sep = "")
  }
  invisible(x)
}
