# Action-Conditioned JEPA (AC-JEPA) for Latent Deweathered Dynamics and SCM
#
# Ported from Python normet world_model/jepa.py.
# Pure base-R SVD / ridge-CV implementation with zero extra dependencies.
# Provides:
#   nm_fit_latent_jepa       - fit an Action-Conditioned Latent JEPA model
#   nm_jepa_predict_latents  - forward pass producing embeddings & innovations
#   nm_jepa_anomaly_scores   - per-timestamp whitened innovation z-scores
#   nm_detect_jepa_events    - consecutive anomaly episode extraction
#   nm_jepa_select_donors    - calendar-aligned deweathered latent donor ranking
#   nm_jepa_scm              - JEPA-deweathered Synthetic Control Method


# Forward-fill then backward-fill finite numeric values in a single vector.
# @noRd
.nm_jepa_ffill_bfill_vec <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  v[!is.finite(v)] <- NA_real_
  if (length(v) == 0L || all(is.na(v))) {
    return(v)
  }
  v <- zoo::na.locf(v, na.rm = FALSE)
  v <- zoo::na.locf(v, fromLast = TRUE, na.rm = FALSE)
  v
}


# Extract numeric target matrix with per-column forward/backward fill.
# @noRd
.nm_jepa_target_matrix <- function(df_s, target_cols) {
  n <- nrow(df_s)
  m <- length(target_cols)
  Y <- matrix(NA_real_, nrow = n, ncol = m)
  for (j in seq_len(m)) {
    Y[, j] <- .nm_jepa_ffill_bfill_vec(df_s[[target_cols[j]]])
  }
  colnames(Y) <- target_cols
  Y
}


# Encode windows of shape (L, M) into multi-scale spectral/lag features.
# Appends a final tail patch when (n - L) is not a multiple of stride so
# remainder timestamps at the end of a record are always scored.
# Bounds are 1-based inclusive c(start, end) integer pairs.
# @noRd
.nm_jepa_encode_spectral_lag <- function(Y, patch_length, stride) {
  n <- nrow(Y)
  m_dim <- ncol(Y)
  L <- max(2L, as.integer(patch_length))
  st <- max(1L, as.integer(stride))
  if (n < L) {
    stop(sprintf("Need at least patch_length=%d timestamps, got %d.", L, n), call. = FALSE)
  }
  t_grid <- seq(from = -1.0, to = 1.0, length.out = L)
  t_denom <- sum(t_grid^2)
  if (!is.finite(t_denom) || t_denom == 0.0) {
    t_denom <- 1.0
  }
  ang <- 2.0 * pi * (seq_len(L) - 1.0) / max(L, 4L)
  sin_b <- sin(ang)
  cos_b <- cos(ang)

  last_start <- n - L + 1L
  starts <- seq.int(from = 1L, to = last_start, by = st)
  if (starts[length(starts)] != last_start) {
    starts <- c(starts, last_start)
  }

  n_p <- length(starts)
  n_feats <- 9L * m_dim + if (m_dim >= 2L) (m_dim - 1L) else 0L
  feats <- matrix(0.0, nrow = n_p, ncol = n_feats)
  bounds <- vector("list", n_p)

  for (p in seq_len(n_p)) {
    s <- starts[p]
    e <- s + L - 1L
    seg <- Y[s:e, , drop = FALSE]
    pos <- 1L
    for (j in seq_len(m_dim)) {
      v <- seg[, j]
      fin <- is.finite(v)
      if (!any(fin)) {
        feats[p, pos:(pos + 8L)] <- 0.0
        pos <- pos + 9L
        next
      }
      vf <- if (all(fin)) v else ifelse(fin, v, mean(v[fin]))
      mu <- mean(vf)
      dv <- vf - mu
      sd_pop <- sqrt(mean(dv^2))
      qs <- as.numeric(stats::quantile(vf, probs = c(0.25, 0.75), names = FALSE, type = 7L))
      diffs <- diff(vf)
      rms_diff <- if (length(diffs) > 0L) sqrt(mean(diffs^2)) else 0.0
      feats[p, pos:(pos + 8L)] <- c(
        mu,
        sd_pop,
        qs[1L],
        qs[2L],
        sum(t_grid * dv) / t_denom,
        rms_diff,
        vf[L] - vf[1L],
        mean(dv * sin_b),
        mean(dv * cos_b)
      )
      pos <- pos + 9L
    }
    if (m_dim >= 2L) {
      v0 <- seg[, 1L]
      f0 <- is.finite(v0)
      m0 <- if (any(f0)) max(mean(v0[f0]), 0.0) else 0.0
      for (j in seq.int(2L, m_dim)) {
        vj <- seg[, j]
        fj <- is.finite(vj)
        mj <- if (any(fj)) max(mean(vj[fj]), 0.0) else 0.0
        feats[p, pos] <- log1p(m0) - log1p(mj)
        pos <- pos + 1L
      }
    }
    bounds[[p]] <- c(s, e)
  }

  list(feats = feats, bounds = bounds)
}


# Encode target channels via a custom R encoder function or list/environment
# exposing $embed_patches(series, context_length).
# @noRd
.nm_jepa_encode_external <- function(Y, encoder, context_length) {
  n <- nrow(Y)
  m_dim <- ncol(Y)
  eff_ctx <- min(n, max(16L, as.integer(context_length)))
  tail_offset <- max(0L, n - eff_ctx)

  embed_fn <- if (is.function(encoder)) {
    encoder
  } else if ((is.list(encoder) || is.environment(encoder)) &&
             is.function(encoder$embed_patches)) {
    encoder$embed_patches
  } else {
    stop(
      "`encoder` must be 'spectral_lag', a function(series, context_length), or an object with $embed_patches().",
      call. = FALSE
    )
  }

  fml <- names(formals(embed_fn))
  takes_ctx <- ("context_length" %in% fml) || ("..." %in% fml)

  ch_patches <- vector("list", m_dim)
  for (j in seq_len(m_dim)) {
    raw_j <- if (takes_ctx) {
      embed_fn(Y[, j], context_length = eff_ctx)
    } else {
      embed_fn(Y[, j])
    }
    if (!is.matrix(raw_j) && !is.data.frame(raw_j)) {
      stop("Custom JEPA encoder must return a 2D numeric matrix of patch embeddings.", call. = FALSE)
    }
    p_j <- as.matrix(raw_j)
    storage.mode(p_j) <- "double"
    if (length(dim(p_j)) != 2L || nrow(p_j) < 1L || ncol(p_j) < 1L) {
      stop("Custom JEPA encoder returned an empty or non-2D patch matrix.", call. = FALSE)
    }
    ch_patches[[j]] <- p_j
  }

  min_p <- min(vapply(ch_patches, nrow, integer(1L)))
  d_emb <- ncol(ch_patches[[1L]])
  if (any(vapply(ch_patches, ncol, integer(1L)) != d_emb)) {
    stop("Custom JEPA encoder returned inconsistent embedding widths across channels.", call. = FALSE)
  }

  acc <- matrix(0.0, nrow = min_p, ncol = d_emb)
  for (j in seq_len(m_dim)) {
    acc <- acc + ch_patches[[j]][seq_len(min_p), , drop = FALSE]
  }
  feats <- acc / as.numeric(m_dim)

  bounds <- vector("list", min_p)
  for (i in seq_len(min_p)) {
    s <- tail_offset + as.integer(round((i - 1L) * eff_ctx / min_p)) + 1L
    e <- tail_offset + max(as.integer(round(i * eff_ctx / min_p)), s - tail_offset)
    bounds[[i]] <- c(min(s, n), min(e, n))
  }

  list(feats = feats, bounds = bounds)
}


# Average rows of X inside each 1-based inclusive (start, end) patch bound.
# @noRd
.nm_jepa_pool_patch_means <- function(X, bounds) {
  n_p <- length(bounds)
  p <- ncol(X)
  if (p == 0L) {
    return(matrix(numeric(0), nrow = n_p, ncol = 0L))
  }
  out <- matrix(0.0, nrow = n_p, ncol = p)
  for (i in seq_len(n_p)) {
    b <- bounds[[i]]
    out[i, ] <- colMeans(X[b[1L]:b[2L], , drop = FALSE])
  }
  out
}


# Build one-step action-conditioned transition design matrix.
# @noRd
.nm_jepa_transition_design <- function(S, W_p, C_p) {
  n_p <- nrow(S)
  prev_idx <- seq_len(n_p - 1L)
  next_idx <- seq.int(2L, n_p)
  if (ncol(W_p) > 0L) {
    cbind(
      S[prev_idx, , drop = FALSE],
      W_p[prev_idx, , drop = FALSE],
      C_p[next_idx, , drop = FALSE],
      W_p[next_idx, , drop = FALSE]
    )
  } else {
    cbind(
      S[prev_idx, , drop = FALSE],
      C_p[next_idx, , drop = FALSE]
    )
  }
}


# Whitened Mahalanobis norms sqrt(max(diag(E %*% prec %*% t(E)), 0)).
# @noRd
.nm_jepa_mahalanobis_norms <- function(E, prec) {
  sqrt(pmax(rowSums((E %*% prec) * E), 0.0))
}


# Column-center a matrix and flatten row-major (matching numpy .ravel()).
# @noRd
.nm_jepa_flat_centered <- function(mat) {
  centered <- sweep(mat, MARGIN = 2L, STATS = colMeans(mat), FUN = "-")
  as.numeric(t(centered))
}


# Slice the trailing k rows of a matrix while preserving matrix dimensions.
# @noRd
.nm_jepa_tail_rows <- function(mat, k) {
  nr <- nrow(mat)
  mat[seq.int(nr - k + 1L, nr), , drop = FALSE]
}


# Extract raw patches, pooled met & calendar designs, midpoint timestamps, and bounds.
# @noRd
.nm_jepa_raw_patches <- function(df_s,
                                 target_cols,
                                 met_cols,
                                 date_col,
                                 encoder,
                                 patch_length,
                                 stride,
                                 context_length,
                                 met_degree,
                                 n_harmonics,
                                 fit_stats = TRUE,
                                 met_stats = NULL,
                                 cal_basis = NULL) {
  Y <- .nm_jepa_target_matrix(df_s, target_cols)
  enc <- if (is.character(encoder) && length(encoder) == 1L &&
             identical(encoder, "spectral_lag")) {
    .nm_jepa_encode_spectral_lag(Y, patch_length = patch_length, stride = stride)
  } else {
    .nm_jepa_encode_external(Y, encoder = encoder, context_length = context_length)
  }
  raw_S <- enc$feats
  bounds <- enc$bounds

  if (length(met_cols) > 0L) {
    met_res <- .nm_wm_met_feature_matrix(
      df_s,
      met_cols,
      degree = met_degree,
      fit_stats = if (isTRUE(fit_stats)) NULL else met_stats
    )
    X_met <- met_res$X
    met_stats_out <- if (isTRUE(fit_stats)) met_res$stats else met_stats
  } else {
    X_met <- matrix(numeric(0), nrow = nrow(df_s), ncol = 0L)
    met_stats_out <- list(mu = numeric(0), sd = numeric(0))
  }

  dates <- df_s[[date_col]]
  cal_state <- if (isTRUE(fit_stats) || is.null(cal_basis)) {
    .nm_wm_calendar_basis_state(dates, n_harmonics = n_harmonics)
  } else {
    cal_basis
  }
  X_cal <- .nm_wm_build_calendar_basis(dates, state = cal_state)

  n_rows <- nrow(df_s)
  mid_idx <- vapply(bounds, function(b) {
    min((b[1L] + b[2L]) %/% 2L, n_rows)
  }, integer(1L))
  patch_index <- dates[mid_idx]

  list(
    raw_S = raw_S,
    W_p = .nm_jepa_pool_patch_means(X_met, bounds),
    C_p = .nm_jepa_pool_patch_means(X_cal, bounds),
    patch_index = patch_index,
    bounds = bounds,
    met_stats = met_stats_out,
    cal_basis = cal_state
  )
}


# Validate that model is a fitted nm_latent_jepa object.
# @noRd
.nm_jepa_require_fitted <- function(model) {
  if (!inherits(model, "nm_latent_jepa") || !isTRUE(model$is_fitted)) {
    stop("`model` must be a fitted 'nm_latent_jepa' object from nm_fit_latent_jepa().", call. = FALSE)
  }
  invisible(TRUE)
}


# Project out estimated meteorological action effects from patch embeddings.
# @noRd
.nm_jepa_deweathered_state_summary <- function(model, df) {
  .nm_jepa_require_fitted(model)
  date_col <- model$date_col %||% "date"
  df_s <- .nm_wm_ensure_datetime_frame(df, date_col = date_col)
  rp <- .nm_jepa_raw_patches(
    df_s = df_s,
    target_cols = model$target_cols,
    met_cols = model$met_cols,
    date_col = date_col,
    encoder = model$encoder,
    patch_length = model$patch_length,
    stride = model$stride,
    context_length = model$context_length,
    met_degree = model$met_degree,
    n_harmonics = model$n_harmonics,
    fit_stats = FALSE,
    met_stats = model$met_stats,
    cal_basis = model$cal_basis
  )
  S <- .nm_wm_standardize_apply(rp$raw_S, model$pca_mu, model$pca_sd) %*% model$pca_proj
  W_p <- rp$W_p
  if (ncol(W_p) == 0L || length(model$met_stats$mu) == 0L) {
    return(S)
  }
  s_mod <- model$stat_model
  n_cal <- model$n_cal_cols
  met_idx <- seq.int(n_cal + 1L, length(s_mod$mu))
  met_effect <- .nm_wm_standardize_apply(W_p, s_mod$mu[met_idx], s_mod$sd[met_idx]) %*%
    s_mod$coef[met_idx, , drop = FALSE]
  S - sweep(met_effect, MARGIN = 2L, STATS = colMeans(met_effect), FUN = "-")
}


# Validate and prepare a long panel data frame with parsed timestamps and aligned cutoff.
# @noRd
.nm_jepa_prepare_panel <- function(df, date_col, unit_col, outcome_col, cutoff_date) {
  if (!is.data.frame(df)) {
    stop("`df` must be a data.frame.", call. = FALSE)
  }
  req <- c(date_col = date_col, unit_col = unit_col, outcome_col = outcome_col)
  for (nm in names(req)) {
    col <- req[[nm]]
    if (!col %in% names(df)) {
      stop(sprintf("`%s` '%s' not found in data frame.", nm, col), call. = FALSE)
    }
  }
  work <- as.data.frame(df, stringsAsFactors = FALSE)
  work[[date_col]] <- .nm_wm_parse_timestamps(work[[date_col]])
  if (anyNA(work[[date_col]])) {
    stop(sprintf("Column '%s' contains unparseable or NA timestamps.", date_col), call. = FALSE)
  }
  work[[unit_col]] <- as.character(work[[unit_col]])
  cutoff_ts <- .nm_wm_align_timestamp(cutoff_date, work[[date_col]])
  list(work = work, cutoff_ts = cutoff_ts)
}


#' Fit an Action-Conditioned Latent JEPA Model
#'
#' Fits an Action-Conditioned Joint Embedding Predictive Architecture (AC-JEPA)
#' for atmospheric time series using pure base-R SVD projection and
#' leave-one-out cross-validated ridge transition dynamics. Meteorological
#' covariates enter as known action inputs so predictable weather fluctuations
#' are explained by the latent transition predictor, leaving unmodeled emission
#' anomalies in the whitened latent innovations.
#'
#' @param df Data frame containing a timestamp column (\code{date_col}),
#'   target species column(s), and meteorological covariate column(s).
#' @param target_cols Character vector of one or more target species column
#'   names.
#' @param met_cols Character vector of meteorological covariate column names
#'   (may be empty).
#' @param patch_length Integer. Number of consecutive timestamps per patch when
#'   \code{encoder = "spectral_lag"}. Default \code{6L}.
#' @param stride Integer or \code{NULL}. Step size between successive patch
#'   starts; defaults to \code{patch_length}. When the record length is not a
#'   whole multiple of \code{stride}, a trailing tail patch covering the final
#'   \code{patch_length} timestamps is appended so remainder timestamps are
#'   scored.
#' @param latent_dim Integer. Maximum dimension of the SVD latent state
#'   projection. Default \code{8L}.
#' @param met_degree Integer. Polynomial/interaction expansion degree for the
#'   meteorological action features (\code{1L} or \code{2L}). Default \code{2L}.
#' @param n_harmonics Integer. Number of diurnal/annual harmonic pairs in the
#'   calendar basis (pinned at fit time for 90-day / 180-day threshold
#'   invariance). Default \code{2L}.
#' @param alphas Numeric vector of candidate ridge penalties evaluated by exact
#'   SVD leave-one-out cross-validation. Default \code{c(0.1, 1.0, 10.0, 100.0)}.
#' @param encoder Either \code{"spectral_lag"} (default built-in spectral/lag
#'   patch encoder), a custom R function \code{function(series, context_length)}
#'   returning a 2D numeric matrix of patch embeddings, or a list/environment
#'   exposing \code{$embed_patches(series, context_length)}.
#' @param context_length Integer. Maximum trailing context passed to an external
#'   patch encoder. Default \code{2048L}.
#' @param date_col Character. Name of the timestamp column in \code{df}.
#'   Default \code{"date"}.
#' @param seed Integer. Random seed forwarded to the latent separability audit.
#'   Default \code{7654321L}.
#'
#' @return A fitted S3 object of class \code{"nm_latent_jepa"} containing the
#'   learned projection, static and transition ridge models, whitened innovation
#'   precision matrix, pinned calendar basis, and \code{diagnostics}.
#' @export
nm_fit_latent_jepa <- function(df,
                               target_cols,
                               met_cols = character(0),
                               patch_length = 6L,
                               stride = NULL,
                               latent_dim = 8L,
                               met_degree = 2L,
                               n_harmonics = 2L,
                               alphas = c(0.1, 1.0, 10.0, 100.0),
                               encoder = "spectral_lag",
                               context_length = 2048L,
                               date_col = "date",
                               seed = 7654321L) {
  df_s <- .nm_wm_ensure_datetime_frame(df, date_col = date_col)
  tcols <- as.character(target_cols)
  mcols <- if (is.null(met_cols)) character(0) else as.character(met_cols)
  if (length(tcols) == 0L || anyNA(tcols) || any(!nzchar(tcols))) {
    stop("`target_cols` must be a non-empty character vector.", call. = FALSE)
  }
  req_cols <- unique(c(tcols, mcols))
  missing_cols <- setdiff(req_cols, names(df_s))
  if (length(missing_cols) > 0L) {
    stop(sprintf(
      "Column(s) not found in data frame: %s.",
      paste(missing_cols, collapse = ", ")
    ), call. = FALSE)
  }

  L <- max(2L, as.integer(patch_length))
  st <- if (is.null(stride)) L else max(1L, as.integer(stride))
  lat_dim <- max(1L, as.integer(latent_dim))
  m_deg <- max(1L, as.integer(met_degree))
  n_harm <- max(1L, as.integer(n_harmonics))
  ctx_len <- max(16L, as.integer(context_length))
  alpha_grid <- as.numeric(alphas)
  seed_int <- as.integer(seed)

  rp <- .nm_jepa_raw_patches(
    df_s = df_s,
    target_cols = tcols,
    met_cols = mcols,
    date_col = date_col,
    encoder = encoder,
    patch_length = L,
    stride = st,
    context_length = ctx_len,
    met_degree = m_deg,
    n_harmonics = n_harm,
    fit_stats = TRUE
  )

  raw_S <- rp$raw_S
  W_p <- rp$W_p
  C_p <- rp$C_p

  std_pca <- .nm_wm_standardize_fit(raw_S)
  k_lat <- min(lat_dim, ncol(raw_S), max(1L, nrow(raw_S) - 1L))
  sv <- svd(std_pca$Z, nu = 0L, nv = k_lat)
  k_eff <- min(k_lat, ncol(sv$v))
  pca_proj <- sv$v[, seq_len(k_eff), drop = FALSE]
  S <- std_pca$Z %*% pca_proj

  n_p <- nrow(S)
  d_lat <- ncol(S)
  if (n_p < 6L) {
    stop(sprintf(
      "Need at least 6 patches to fit nm_fit_latent_jepa dynamics, got %d. Use smaller patch_length/stride or a longer series.",
      n_p
    ), call. = FALSE)
  }

  X_stat <- if (ncol(W_p) > 0L) cbind(C_p, W_p) else C_p
  stat_fit <- .nm_wm_ridge_cv_fit(X_stat, S, alphas = alpha_grid)

  X_trans <- .nm_jepa_transition_design(S, W_p, C_p)
  S_next <- S[seq.int(2L, n_p), , drop = FALSE]
  trans_fit <- .nm_wm_ridge_cv_fit(X_trans, S_next, alphas = alpha_grid)

  S_pred <- .nm_wm_ridge_predict(
    X_trans,
    coef = trans_fit$coef,
    intercept = trans_fit$intercept,
    mu = trans_fit$mu,
    sd = trans_fit$sd
  )
  E <- S_next - S_pred

  cov_e <- if (d_lat > 1L) {
    stats::cov(E)
  } else {
    matrix(mean((E[, 1L] - mean(E[, 1L]))^2), nrow = 1L, ncol = 1L)
  }
  cov_e[!is.finite(cov_e)] <- 0.0
  reg_diag <- 0.15 * max(mean(diag(cov_e)), 1e-6) + 1e-5
  reg_cov <- 0.85 * cov_e + diag(x = reg_diag, nrow = d_lat, ncol = d_lat)
  prec <- tryCatch(solve(reg_cov), error = function(e) qr.solve(reg_cov))

  raw_norms <- .nm_jepa_mahalanobis_norms(E, prec)
  med <- stats::median(raw_norms)
  sd_pop <- sqrt(mean((raw_norms - mean(raw_norms))^2))
  scale_raw <- max(1.4826 * stats::median(abs(raw_norms - med)), sd_pop, 1e-6)

  audit <- if (ncol(W_p) > 0L && n_p >= 12L) {
    nm_counterfactual_separability_audit(
      y_obs = S_next[, 1L],
      y_fact = S_pred[, 1L],
      X_met = W_p[seq.int(2L, n_p), , drop = FALSE],
      folds = .nm_wm_blocked_folds(n_p - 1L, n_splits = 3L),
      nonlinear = FALSE,
      n_boot = 0L,
      seed = seed_int
    )
  } else {
    list()
  }

  sst <- mean((S_next - mean(S_next))^2)
  latent_r2 <- if (is.finite(sst) && sst > 1e-12) 1.0 - mean(E^2) / sst else 0.0

  diagnostics <- list(
    n_patches = as.integer(n_p),
    latent_dim = as.integer(d_lat),
    static_alpha = as.numeric(stat_fit$alpha),
    transition_alpha = as.numeric(trans_fit$alpha),
    latent_r2 = as.numeric(latent_r2),
    latent_rc_score = if (!is.null(audit$rc_score_linear)) as.numeric(audit$rc_score_linear) else NaN,
    latent_rho_lb = if (!is.null(audit$interaction_rho_lb_raw)) as.numeric(audit$interaction_rho_lb_raw) else NaN
  )

  structure(
    list(
      is_fitted = TRUE,
      target_cols = tcols,
      met_cols = mcols,
      date_col = date_col,
      patch_length = L,
      stride = st,
      latent_dim = lat_dim,
      met_degree = m_deg,
      n_harmonics = n_harm,
      alphas = alpha_grid,
      encoder = encoder,
      context_length = ctx_len,
      seed = seed_int,
      pca_mu = std_pca$mu,
      pca_sd = std_pca$sd,
      pca_proj = pca_proj,
      prec = prec,
      met_stats = rp$met_stats,
      cal_basis = rp$cal_basis,
      n_cal_cols = as.integer(ncol(C_p)),
      stat_model = list(
        coef = stat_fit$coef,
        intercept = stat_fit$intercept,
        mu = stat_fit$mu,
        sd = stat_fit$sd
      ),
      trans_model = list(
        coef = trans_fit$coef,
        intercept = trans_fit$intercept,
        mu = trans_fit$mu,
        sd = trans_fit$sd
      ),
      med_raw_norm = as.numeric(med),
      scale_raw_norm = as.numeric(scale_raw),
      diagnostics = diagnostics
    ),
    class = "nm_latent_jepa"
  )
}


#' Predict Latent Embeddings and Action-Conditioned Innovations
#'
#' Runs a forward pass through a fitted \code{\link{nm_fit_latent_jepa}} model,
#' returning observed patch embeddings, one-step action-conditioned latent
#' predictions, and latent residuals. When the record length is not a whole
#' multiple of \code{stride}, the trailing tail patch is scored automatically.
#'
#' @param model A fitted \code{nm_latent_jepa} object.
#' @param df Data frame containing the timestamp, target, and meteorological
#'   columns used when fitting \code{model}.
#' @param ... Unused; reserved for future extensions.
#'
#' @return An S3 object of class \code{"nm_jepa_result"} with elements
#'   \code{embeddings}, \code{predicted_embeddings}, \code{latent_residuals},
#'   \code{patch_index}, and \code{diagnostics} (including 1-based inclusive
#'   patch \code{bounds}).
#' @export
nm_jepa_predict_latents <- function(model, df, ...) {
  .nm_jepa_require_fitted(model)
  date_col <- model$date_col %||% "date"
  df_s <- .nm_wm_ensure_datetime_frame(df, date_col = date_col)

  rp <- .nm_jepa_raw_patches(
    df_s = df_s,
    target_cols = model$target_cols,
    met_cols = model$met_cols,
    date_col = date_col,
    encoder = model$encoder,
    patch_length = model$patch_length,
    stride = model$stride,
    context_length = model$context_length,
    met_degree = model$met_degree,
    n_harmonics = model$n_harmonics,
    fit_stats = FALSE,
    met_stats = model$met_stats,
    cal_basis = model$cal_basis
  )

  S <- .nm_wm_standardize_apply(rp$raw_S, model$pca_mu, model$pca_sd) %*% model$pca_proj
  n_p <- nrow(S)
  d_lat <- ncol(S)
  S_pred <- matrix(0.0, nrow = n_p, ncol = d_lat)

  W_p <- rp$W_p
  C_p <- rp$C_p
  s_mod <- model$stat_model
  t_mod <- model$trans_model

  X_stat1 <- if (ncol(W_p) > 0L) {
    cbind(C_p[1L, , drop = FALSE], W_p[1L, , drop = FALSE])
  } else {
    C_p[1L, , drop = FALSE]
  }
  S_pred[1L, ] <- .nm_wm_ridge_predict(
    X_stat1,
    coef = s_mod$coef,
    intercept = s_mod$intercept,
    mu = s_mod$mu,
    sd = s_mod$sd
  )[1L, ]

  if (n_p > 1L) {
    X_tr <- .nm_jepa_transition_design(S, W_p, C_p)
    S_pred[seq.int(2L, n_p), ] <- .nm_wm_ridge_predict(
      X_tr,
      coef = t_mod$coef,
      intercept = t_mod$intercept,
      mu = t_mod$mu,
      sd = t_mod$sd
    )
  }

  E <- S - S_pred
  z_cols <- paste0("z_", seq_len(d_lat) - 1L)
  make_lat_df <- function(mat) {
    out <- as.data.frame(mat, stringsAsFactors = FALSE)
    names(out) <- z_cols
    cbind(data.frame(date = rp$patch_index, stringsAsFactors = FALSE), out)
  }

  diag_out <- c(model$diagnostics, list(bounds = rp$bounds))

  structure(
    list(
      embeddings = make_lat_df(S),
      predicted_embeddings = make_lat_df(S_pred),
      latent_residuals = make_lat_df(E),
      patch_index = rp$patch_index,
      diagnostics = diag_out
    ),
    class = "nm_jepa_result"
  )
}


#' Compute Meteorology-Invariant AC-JEPA Anomaly Scores
#'
#' Computes per-timestamp whitened AC-JEPA innovation z-scores aligned to the
#' row order of \code{df}. Predictable meteorological swings are absorbed by the
#' action-conditioned transition predictor, while unmodeled emission bursts
#' produce large positive scores.
#'
#' @param df Data frame containing timestamps, targets, and meteorological
#'   covariates.
#' @param target_cols Character vector of target species column names. Optional
#'   when a fitted \code{jepa} model is supplied.
#' @param met_cols Character vector of meteorological covariate column names.
#'   Optional when a fitted \code{jepa} model is supplied.
#' @param jepa Optional pre-fitted \code{nm_latent_jepa} object from
#'   \code{\link{nm_fit_latent_jepa}}. If \code{NULL}, a model is fitted on
#'   \code{df} using \code{target_cols}, \code{met_cols}, and \code{...}.
#' @param ... Additional arguments forwarded to \code{\link{nm_fit_latent_jepa}}
#'   when \code{jepa} is \code{NULL}.
#'
#' @return A non-negative numeric vector of length \code{nrow(df)} containing
#'   per-timestamp whitened AC-JEPA anomaly z-scores.
#' @export
nm_jepa_anomaly_scores <- function(df,
                                   target_cols = NULL,
                                   met_cols = NULL,
                                   jepa = NULL,
                                   ...) {
  model <- if (!is.null(jepa)) {
    .nm_jepa_require_fitted(jepa)
    jepa
  } else {
    nm_fit_latent_jepa(
      df = df,
      target_cols = target_cols,
      met_cols = if (is.null(met_cols)) character(0) else met_cols,
      ...
    )
  }

  date_col <- model$date_col %||% "date"
  if (!is.data.frame(df) || !(date_col %in% names(df))) {
    stop(sprintf("Input data frame must contain a '%s' column.", date_col), call. = FALSE)
  }
  raw_dates <- .nm_wm_parse_timestamps(df[[date_col]])
  if (anyNA(raw_dates)) {
    stop("Input data frame contains NA timestamps.", call. = FALSE)
  }
  n <- nrow(df)
  ord <- order(as.numeric(raw_dates))
  is_sorted <- identical(ord, seq_len(n))
  df_s <- if (is_sorted) {
    tmp <- as.data.frame(df, stringsAsFactors = FALSE)
    tmp[[date_col]] <- raw_dates
    tmp
  } else {
    tmp <- as.data.frame(df[ord, , drop = FALSE], stringsAsFactors = FALSE)
    tmp[[date_col]] <- raw_dates[ord]
    rownames(tmp) <- NULL
    tmp
  }

  res <- nm_jepa_predict_latents(model, df_s)
  z_cols <- setdiff(names(res$latent_residuals), "date")
  E_mat <- as.matrix(res$latent_residuals[, z_cols, drop = FALSE])
  storage.mode(E_mat) <- "double"

  raw_norms <- .nm_jepa_mahalanobis_norms(E_mat, model$prec)
  if (length(raw_norms) > 0L) {
    raw_norms[1L] <- min(raw_norms[1L], model$med_raw_norm)
  }
  z_patch <- pmax(0.0, (raw_norms - model$med_raw_norm) / model$scale_raw_norm)

  acc <- numeric(n)
  cnt <- numeric(n)
  bounds <- res$diagnostics$bounds
  for (p in seq_along(bounds)) {
    idx_p <- bounds[[p]][1L]:bounds[[p]][2L]
    acc[idx_p] <- pmax(acc[idx_p], z_patch[p])
    cnt[idx_p] <- cnt[idx_p] + 1.0
  }

  scores_sorted <- ifelse(cnt > 0.0, acc, NA_real_)
  scores_sorted <- .nm_jepa_ffill_bfill_vec(scores_sorted)
  scores_sorted[!is.finite(scores_sorted)] <- 0.0

  if (is_sorted) {
    return(as.numeric(scores_sorted))
  }
  out <- numeric(n)
  out[ord] <- scores_sorted
  out
}


#' Detect Consecutive Deweathered Anomaly Episodes from AC-JEPA Innovations
#'
#' Extracts contiguous runs of timestamps where \code{\link{nm_jepa_anomaly_scores}}
#' exceeds \code{threshold}, filtering to episodes with at least \code{min_length}
#' timestamps and sorting by \code{max_score} descending (matching the interval
#' schema of \code{\link{nm_detect_events}}).
#'
#' @param df Data frame containing timestamps, targets, and meteorological
#'   covariates.
#' @param target_cols Character vector of target species column names. Optional
#'   when \code{jepa} is supplied.
#' @param met_cols Character vector of meteorological covariate column names.
#'   Optional when \code{jepa} is supplied.
#' @param jepa Optional pre-fitted \code{nm_latent_jepa} object.
#' @param threshold Numeric. Minimum anomaly z-score to flag a timestamp.
#'   Default \code{3.0}.
#' @param min_length Integer. Minimum number of consecutive flagged timestamps
#'   required to report an event. Default \code{1L}.
#' @param ... Additional arguments forwarded to \code{\link{nm_jepa_anomaly_scores}}.
#'
#' @return A data frame with columns \code{start}, \code{end}, \code{n},
#'   \code{max_score}, and \code{mean_score}, sorted by \code{max_score}
#'   descending.
#' @export
nm_detect_jepa_events <- function(df,
                                  target_cols = NULL,
                                  met_cols = NULL,
                                  jepa = NULL,
                                  threshold = 3.0,
                                  min_length = 1L,
                                  ...) {
  date_col <- if (!is.null(jepa) && inherits(jepa, "nm_latent_jepa")) {
    jepa$date_col %||% "date"
  } else {
    dots <- list(...)
    dots$date_col %||% "date"
  }
  orig_is_date <- is.data.frame(df) && (date_col %in% names(df)) && inherits(df[[date_col]], "Date")
  df_s <- .nm_wm_ensure_datetime_frame(df, date_col = date_col)

  scores <- nm_jepa_anomaly_scores(
    df = df_s,
    target_cols = target_cols,
    met_cols = met_cols,
    jepa = jepa,
    ...
  )
  timestamps <- if (orig_is_date) {
    as.Date(df_s[[date_col]], tz = "UTC")
  } else {
    df_s[[date_col]]
  }

  thr <- as.numeric(threshold)[1L]
  min_len <- max(1L, as.integer(min_length))
  mask <- is.finite(scores) & (scores > thr)

  empty_out <- function() {
    data.frame(
      start = timestamps[0L],
      end = timestamps[0L],
      n = integer(0),
      max_score = numeric(0),
      mean_score = numeric(0),
      stringsAsFactors = FALSE
    )
  }

  if (!any(mask)) {
    return(empty_out())
  }

  rle_mask <- rle(mask)
  end_idx <- cumsum(rle_mask$lengths)
  start_idx <- c(1L, end_idx[-length(end_idx)] + 1L)

  rows <- list()
  for (i in which(rle_mask$values)) {
    n_pts <- as.integer(rle_mask$lengths[i])
    if (n_pts < min_len) {
      next
    }
    seg_scores <- scores[start_idx[i]:end_idx[i]]
    rows[[length(rows) + 1L]] <- data.frame(
      start = timestamps[start_idx[i]],
      end = timestamps[end_idx[i]],
      n = n_pts,
      max_score = max(seg_scores, na.rm = TRUE),
      mean_score = mean(seg_scores, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }

  if (length(rows) == 0L) {
    return(empty_out())
  }
  out <- do.call(rbind, rows)
  out <- out[order(out$max_score, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}


#' Select Synthetic-Control Donors by Pre-Cutoff Deweathered JEPA Dynamics
#'
#' Encodes each station's pre-cutoff outcome trajectory into spectral/lag
#' patches, projects all stations into a shared SVD latent space, removes
#' station-specific meteorological effects via leave-one-out ridge regression,
#' and ranks candidate donors by cosine similarity on calendar-aligned patches
#' (falling back to common-length trailing slices when calendars do not overlap).
#' Simplex donor weights are solved on the common calendar patches (or
#' common-length trailing fallback) via \code{.nm_simplex_weights_l2}.
#'
#' @param df Long-format panel data frame containing timestamp, unit, outcome,
#'   and meteorological columns.
#' @param date_col Character. Name of the timestamp column. Default \code{"date"}.
#' @param unit_col Character. Name of the station/unit identifier column.
#'   Default \code{"ID"}.
#' @param outcome_col Character. Name of the outcome column. Default \code{"value"}.
#' @param met_cols Character vector of meteorological column names used to
#'   deweather latent trajectories. Default \code{character(0)}.
#' @param treated_unit Character. Identifier of the treated unit. Required.
#' @param cutoff_date Character, \code{Date}, or \code{POSIXct}. Intervention
#'   cutoff; only strictly pre-cutoff rows (\code{< cutoff_date}) are used.
#'   Required.
#' @param donors Optional character vector restricting the candidate donor pool.
#'   Defaults to all non-treated units present before \code{cutoff_date}.
#' @param patch_length Integer. Patch length in timestamps. Default \code{6L}.
#' @param stride Integer or \code{NULL}. Patch stride; defaults to
#'   \code{patch_length}.
#' @param latent_dim Integer. Shared SVD latent dimension. Default \code{6L}.
#' @param met_degree Integer. Meteorological feature expansion degree.
#'   Default \code{2L}.
#' @param top_k Optional integer maximum number of donors to select.
#' @param min_similarity Optional numeric minimum cosine similarity required to
#'   select a donor.
#' @param return_weights Logical. If \code{TRUE} (default), solve L2-regularised
#'   simplex weights over the selected donors.
#' @param l2_penalty Numeric. Non-negative L2 ridge penalty on simplex donor
#'   weights. Default \code{0.05}.
#'
#' @return A data frame sorted by \code{similarity} descending with columns
#'   \code{unit}, \code{similarity}, \code{raw_similarity}, \code{rank},
#'   \code{selected}, and \code{weight}.
#' @export
nm_jepa_select_donors <- function(df,
                                  date_col = "date",
                                  unit_col = "ID",
                                  outcome_col = "value",
                                  met_cols = character(0),
                                  treated_unit = NULL,
                                  cutoff_date = NULL,
                                  donors = NULL,
                                  patch_length = 6L,
                                  stride = NULL,
                                  latent_dim = 6L,
                                  met_degree = 2L,
                                  top_k = NULL,
                                  min_similarity = NULL,
                                  return_weights = TRUE,
                                  l2_penalty = 0.05) {
  if (is.null(treated_unit) || !nzchar(as.character(treated_unit)[1L])) {
    stop("`treated_unit` must be a non-empty string.", call. = FALSE)
  }
  if (is.null(cutoff_date)) {
    stop("`cutoff_date` must be provided.", call. = FALSE)
  }
  if (!is.null(top_k) && as.integer(top_k) < 1L) {
    stop(sprintf("`top_k` must be >= 1, got %s.", as.character(top_k)), call. = FALSE)
  }

  prep <- .nm_jepa_prepare_panel(df, date_col, unit_col, outcome_col, cutoff_date)
  work <- prep$work
  cutoff_ts <- prep$cutoff_ts
  treated_key <- as.character(treated_unit)[1L]

  pre <- work[work[[date_col]] < cutoff_ts, , drop = FALSE]
  if (nrow(pre) == 0L) {
    stop("No pre-cutoff observations available before `cutoff_date`.", call. = FALSE)
  }

  units_all <- unique(pre[[unit_col]])
  if (!(treated_key %in% units_all)) {
    stop(sprintf("Treated unit '%s' absent in pre-cutoff period.", treated_key), call. = FALSE)
  }
  donor_list <- if (is.null(donors)) {
    units_all[units_all != treated_key]
  } else {
    d_chr <- unique(as.character(donors))
    d_chr[(d_chr %in% units_all) & (d_chr != treated_key)]
  }
  if (length(donor_list) == 0L) {
    stop("No valid candidate donors available in pre-cutoff period.", call. = FALSE)
  }

  L <- max(2L, as.integer(patch_length))
  st <- if (is.null(stride)) L else max(1L, as.integer(stride))
  mcols <- intersect(
    if (is.null(met_cols)) character(0) else as.character(met_cols),
    names(pre)
  )

  raw_map <- list()
  w_map <- list()
  c_map <- list()
  times_map <- list()
  obs_map <- list()

  min_obs_needed <- max(L * 4L, L + 4L)
  for (u in c(treated_key, donor_list)) {
    sub <- .nm_wm_extract_unit_frame(pre, unit_col, u, date_col = date_col)
    y_u <- .nm_jepa_ffill_bfill_vec(sub[[outcome_col]])
    if (length(y_u) < min_obs_needed) {
      next
    }
    enc <- .nm_jepa_encode_spectral_lag(matrix(y_u, ncol = 1L), patch_length = L, stride = st)
    raw_map[[u]] <- enc$feats
    w_map[[u]] <- .nm_jepa_pool_patch_means(
      .nm_wm_met_feature_matrix(sub, mcols, degree = met_degree)$X,
      enc$bounds
    )
    c_map[[u]] <- .nm_jepa_pool_patch_means(
      .nm_wm_build_calendar_basis(sub[[date_col]], n_harmonics = 2L),
      enc$bounds
    )
    end_idx <- vapply(enc$bounds, function(b) b[2L], integer(1L))
    times_map[[u]] <- as.numeric(sub[[date_col]][end_idx])
    obs_map[[u]] <- list(dates_num = as.numeric(sub[[date_col]]), values = y_u)
  }

  if (is.null(raw_map[[treated_key]])) {
    stop(sprintf("Treated unit '%s' has too few pre-cutoff observations.", treated_key), call. = FALSE)
  }

  pooled <- do.call(rbind, raw_map)
  std_pool <- .nm_wm_standardize_fit(pooled)
  k_lat <- min(max(1L, as.integer(latent_dim)), ncol(pooled), max(1L, nrow(pooled) - 1L))
  sv_p <- svd(std_pool$Z, nu = 0L, nv = k_lat)
  proj <- sv_p$v[, seq_len(min(k_lat, ncol(sv_p$v))), drop = FALSE]

  deweathered <- list()
  for (u in names(raw_map)) {
    S_u <- .nm_wm_standardize_apply(raw_map[[u]], std_pool$mu, std_pool$sd) %*% proj
    W_u <- w_map[[u]]
    C_u <- c_map[[u]]
    if (ncol(W_u) > 0L && nrow(S_u) >= 6L) {
      X_st <- cbind(C_u, W_u)
      fit_u <- .nm_wm_ridge_cv_fit(X_st, S_u, alphas = c(0.1, 1.0, 10.0, 50.0))
      n_c <- ncol(C_u)
      met_idx <- seq.int(n_c + 1L, ncol(X_st))
      Z_st <- .nm_wm_standardize_fit(X_st)$Z
      met_part <- Z_st[, met_idx, drop = FALSE] %*% fit_u$coef[met_idx, , drop = FALSE]
      S_u <- S_u - sweep(met_part, MARGIN = 2L, STATS = colMeans(met_part), FUN = "-")
    }
    deweathered[[u]] <- S_u
  }

  valid_donors <- donor_list[donor_list %in% names(deweathered)]
  if (length(valid_donors) == 0L) {
    stop("No candidate donors have sufficient pre-cutoff patches.", call. = FALSE)
  }

  min_len <- min(vapply(c(treated_key, valid_donors), function(u) nrow(deweathered[[u]]), integer(1L)))
  t_mat <- deweathered[[treated_key]]
  t_times <- times_map[[treated_key]]
  t_obs <- obs_map[[treated_key]]
  t_fb <- .nm_jepa_flat_centered(.nm_jepa_tail_rows(t_mat, min_len))
  t_norm_fb <- sqrt(sum(t_fb^2))

  n_don <- length(valid_donors)
  sims <- numeric(n_don)
  raw_sims <- numeric(n_don)

  for (i in seq_len(n_don)) {
    d <- valid_donors[i]
    d_mat <- deweathered[[d]]
    d_times <- times_map[[d]]
    common_pt <- sort(intersect(t_times, d_times))
    if (length(common_pt) >= 3L) {
      tv <- .nm_jepa_flat_centered(t_mat[match(common_pt, t_times), , drop = FALSE])
      dv <- .nm_jepa_flat_centered(d_mat[match(common_pt, d_times), , drop = FALSE])
      denom <- sqrt(sum(tv^2)) * sqrt(sum(dv^2))
      sims[i] <- if (denom > 0.0) sum(tv * dv) / denom else 0.0
    } else {
      dv <- .nm_jepa_flat_centered(.nm_jepa_tail_rows(d_mat, min_len))
      denom <- t_norm_fb * sqrt(sum(dv^2))
      sims[i] <- if (denom > 0.0) sum(t_fb * dv) / denom else 0.0
    }

    d_obs <- obs_map[[d]]
    common_obs <- sort(intersect(t_obs$dates_num, d_obs$dates_num))
    if (length(common_obs) >= 5L) {
      a_raw <- t_obs$values[match(common_obs, t_obs$dates_num)]
      b_raw <- d_obs$values[match(common_obs, d_obs$dates_num)]
      sd_a <- sqrt(mean((a_raw - mean(a_raw))^2))
      sd_b <- sqrt(mean((b_raw - mean(b_raw))^2))
      raw_sims[i] <- if (sd_a > 1e-12 && sd_b > 1e-12) stats::cor(a_raw, b_raw) else 0.0
    } else {
      raw_sims[i] <- NaN
    }
  }

  ord <- order(-sims, valid_donors)
  units_ord <- valid_donors[ord]
  sims_ord <- sims[ord]
  raw_ord <- raw_sims[ord]
  ranks <- seq_len(n_don)

  sel_flags <- vapply(ranks, function(r) {
    ok_sim <- is.null(min_similarity) || (sims_ord[r] >= as.numeric(min_similarity)[1L])
    ok_k <- is.null(top_k) || (r <= as.integer(top_k))
    isTRUE(ok_sim && ok_k)
  }, logical(1L))
  selected_units <- units_ord[sel_flags]

  weights_out <- rep(0.0, n_don)
  if (isTRUE(return_weights) && length(selected_units) > 0L) {
    common_all <- t_times
    for (u in selected_units) {
      common_all <- intersect(common_all, times_map[[u]])
    }
    common_all <- sort(common_all)

    if (length(common_all) >= 3L) {
      t_vec <- .nm_jepa_flat_centered(t_mat[match(common_all, t_times), , drop = FALSE])
      X_mat <- do.call(cbind, lapply(selected_units, function(u) {
        .nm_jepa_flat_centered(deweathered[[u]][match(common_all, times_map[[u]]), , drop = FALSE])
      }))
    } else {
      sel_min <- min(vapply(c(treated_key, selected_units), function(u) nrow(deweathered[[u]]), integer(1L)))
      t_vec <- .nm_jepa_flat_centered(.nm_jepa_tail_rows(t_mat, sel_min))
      X_mat <- do.call(cbind, lapply(selected_units, function(u) {
        .nm_jepa_flat_centered(.nm_jepa_tail_rows(deweathered[[u]], sel_min))
      }))
    }

    w_sol <- .nm_simplex_weights_l2(X_mat, t_vec, l2_penalty = as.numeric(l2_penalty))
    weights_out[match(selected_units, units_ord)] <- as.numeric(w_sol)
  }

  data.frame(
    unit = units_ord,
    similarity = as.numeric(sims_ord),
    raw_similarity = as.numeric(raw_ord),
    rank = as.integer(ranks),
    selected = as.logical(sel_flags),
    weight = as.numeric(weights_out),
    stringsAsFactors = FALSE
  )
}


#' JEPA-Deweathered Synthetic Control Method
#'
#' Ranks and weights candidate donors by pre-cutoff deweathered AC-JEPA latent
#' dynamics (\code{\link{nm_jepa_select_donors}}), deweathers each station's
#' outcome using a pre-cutoff meteorological head fitted on a single
#' full-timeline calendar basis (invariant across the 90-day / 180-day harmonic
#' thresholds), constructs the level-aligned synthetic counterfactual, and
#' computes the post-period ATT with a Newey-West HAC standard error via
#' \code{\link{nm_newey_west_se_mean}}.
#'
#' @param df Long-format panel data frame containing timestamp, unit, outcome,
#'   and meteorological columns.
#' @param date_col Character. Name of the timestamp column. Default \code{"date"}.
#' @param unit_col Character. Name of the station/unit identifier column.
#'   Default \code{"ID"}.
#' @param outcome_col Character. Name of the outcome column. Default \code{"value"}.
#' @param met_cols Character vector of meteorological column names. Default
#'   \code{character(0)}.
#' @param treated_unit Character. Identifier of the treated unit. Required.
#' @param cutoff_date Character, \code{Date}, or \code{POSIXct}. Intervention
#'   cutoff timestamp. Required.
#' @param donors Optional character vector restricting the candidate donor pool.
#' @param patch_length Integer. Patch length for JEPA donor selection.
#'   Default \code{6L}.
#' @param stride Integer or \code{NULL}. Patch stride; defaults to
#'   \code{patch_length}.
#' @param latent_dim Integer. Shared SVD latent dimension. Default \code{6L}.
#' @param met_head Character. Meteorological action head for per-unit
#'   deweathering: \code{"gam"} (default), \code{"linear"}, \code{"poly"}, or
#'   \code{"tree"}.
#' @param n_knots Integer. Number of interior quantile spline knots when
#'   \code{met_head = "gam"}. Default \code{6L}.
#' @param top_k Optional integer maximum number of selected donors.
#' @param min_similarity Optional numeric minimum cosine similarity for donor
#'   selection.
#' @param l2_penalty Numeric. Non-negative L2 ridge penalty on simplex donor
#'   weights. Default \code{0.05}.
#'
#' @return An S3 object of class \code{"nm_jepa_scm_result"} containing
#'   \code{synthetic} (data frame with \code{date}, \code{observed},
#'   \code{deweathered}, \code{synthetic}, \code{effect}), named numeric
#'   \code{weights}, \code{donor_table}, \code{cutoff_date}, \code{att},
#'   \code{att_pct}, \code{att_hac_se}, \code{pre_rmspe}, and
#'   \code{diagnostics}.
#' @export
nm_jepa_scm <- function(df,
                        date_col = "date",
                        unit_col = "ID",
                        outcome_col = "value",
                        met_cols = character(0),
                        treated_unit = NULL,
                        cutoff_date = NULL,
                        donors = NULL,
                        patch_length = 6L,
                        stride = NULL,
                        latent_dim = 6L,
                        met_head = "gam",
                        n_knots = 6L,
                        top_k = NULL,
                        min_similarity = NULL,
                        l2_penalty = 0.05) {
  donor_tbl <- nm_jepa_select_donors(
    df = df,
    date_col = date_col,
    unit_col = unit_col,
    outcome_col = outcome_col,
    met_cols = met_cols,
    treated_unit = treated_unit,
    cutoff_date = cutoff_date,
    donors = donors,
    patch_length = patch_length,
    stride = stride,
    latent_dim = latent_dim,
    top_k = top_k,
    min_similarity = min_similarity,
    return_weights = TRUE,
    l2_penalty = l2_penalty
  )

  orig_is_date <- is.data.frame(df) && (date_col %in% names(df)) && inherits(df[[date_col]], "Date")
  prep <- .nm_jepa_prepare_panel(df, date_col, unit_col, outcome_col, cutoff_date)
  work <- prep$work
  cutoff_ts <- prep$cutoff_ts
  treated_key <- as.character(treated_unit)[1L]

  active <- donor_tbl[donor_tbl$weight > 1e-8, , drop = FALSE]
  if (nrow(active) == 0L) {
    active <- donor_tbl[1L, , drop = FALSE]
  }
  sel_donors <- as.character(active$unit)
  w_vec <- as.numeric(active$weight)
  w_sum <- sum(w_vec)
  w_vec <- if (is.finite(w_sum) && w_sum > 0.0) {
    w_vec / w_sum
  } else {
    rep(1.0 / length(sel_donors), length(sel_donors))
  }
  mcols <- intersect(
    if (is.null(met_cols)) character(0) else as.character(met_cols),
    names(work)
  )

  deweather_unit <- function(unit_id) {
    sub <- .nm_wm_extract_unit_frame(work, unit_col, unit_id, date_col = date_col)
    idx_u <- sub[[date_col]]
    y_u <- .nm_jepa_ffill_bfill_vec(sub[[outcome_col]])
    pre_m <- idx_u < cutoff_ts
    if (length(mcols) == 0L || sum(pre_m) < 10L) {
      return(list(dates = idx_u, dates_num = as.numeric(idx_u), obs = y_u, dew = y_u))
    }
    # Build calendar basis once over the full record so pre/full splits crossing
    # the 90-day or 180-day harmonic thresholds share one design width and epoch.
    C_full <- .nm_wm_build_calendar_basis(idx_u, n_harmonics = 2L)
    met_pre <- .nm_wm_build_met_design(
      sub[pre_m, , drop = FALSE],
      mcols,
      met_head = met_head,
      degree = 1L,
      n_knots = n_knots
    )
    X_pre <- cbind(C_full[pre_m, , drop = FALSE], met_pre$X)
    fit_r <- .nm_wm_ridge_cv_fit(X_pre, matrix(y_u[pre_m], ncol = 1L), alphas = c(0.1, 1.0, 10.0, 50.0))
    met_full <- .nm_wm_build_met_design(sub, mcols, state = met_pre$state)
    X_full <- cbind(C_full, met_full$X)
    Z_full <- .nm_wm_standardize_apply(X_full, fit_r$mu, fit_r$sd)
    n_c <- ncol(C_full)
    met_idx <- seq.int(n_c + 1L, ncol(Z_full))
    y_dew <- y_u - as.numeric(Z_full[, met_idx, drop = FALSE] %*% fit_r$coef[met_idx, 1L, drop = FALSE])
    list(dates = idx_u, dates_num = as.numeric(idx_u), obs = y_u, dew = y_dew)
  }

  tr_res <- deweather_unit(treated_key)
  donor_res <- stats::setNames(lapply(sel_donors, deweather_unit), sel_donors)

  common_num <- tr_res$dates_num
  for (d in sel_donors) {
    common_num <- intersect(common_num, donor_res[[d]]$dates_num)
  }
  common_num <- sort(common_num)
  if (length(common_num) == 0L) {
    stop("No aligned timestamps across treated unit and selected donors.", call. = FALSE)
  }

  tr_pos <- match(common_num, tr_res$dates_num)
  common_idx <- tr_res$dates[tr_pos]
  y_tr_al <- tr_res$dew[tr_pos]
  obs_tr_al <- tr_res$obs[tr_pos]

  donor_mat <- do.call(cbind, lapply(sel_donors, function(d) {
    dr <- donor_res[[d]]
    dr$dew[match(common_num, dr$dates_num)]
  }))
  synth_raw <- as.numeric(donor_mat %*% w_vec)

  pre_mask <- common_idx < cutoff_ts
  post_mask <- !pre_mask
  if (!any(pre_mask)) {
    stop("No aligned pre-cutoff timestamps across treated and selected donors.", call. = FALSE)
  }

  shift <- mean(y_tr_al[pre_mask] - synth_raw[pre_mask])
  synth <- synth_raw + shift
  effect <- y_tr_al - synth

  if (any(post_mask)) {
    post_eff <- effect[post_mask]
    att <- mean(post_eff)
    att_pct <- 100.0 * att / max(abs(mean(synth[post_mask])), 1e-12)
    hac_se <- if (sum(post_mask) >= 4L) {
      nm_newey_west_se_mean(post_eff)$se
    } else {
      NaN
    }
  } else {
    att <- NaN
    att_pct <- NaN
    hac_se <- NaN
  }

  out_dates <- if (orig_is_date) as.Date(common_idx, tz = "UTC") else common_idx
  syn_df <- data.frame(
    date = out_dates,
    observed = as.numeric(obs_tr_al),
    deweathered = as.numeric(y_tr_al),
    synthetic = as.numeric(synth),
    effect = as.numeric(effect),
    stringsAsFactors = FALSE
  )

  structure(
    list(
      synthetic = syn_df,
      weights = stats::setNames(as.numeric(w_vec), sel_donors),
      donor_table = donor_tbl,
      cutoff_date = if (orig_is_date) as.Date(cutoff_ts, tz = "UTC") else cutoff_ts,
      att = as.numeric(att),
      att_pct = as.numeric(att_pct),
      att_hac_se = if (is.finite(hac_se)) as.numeric(hac_se) else NaN,
      pre_rmspe = as.numeric(sqrt(mean(effect[pre_mask]^2))),
      diagnostics = list(
        n_pre = as.integer(sum(pre_mask)),
        n_post = as.integer(sum(post_mask)),
        n_donors_selected = as.integer(length(sel_donors)),
        met_head = as.character(met_head),
        pre_level_alignment = as.numeric(shift)
      )
    ),
    class = "nm_jepa_scm_result"
  )
}


#' Print a Fitted Latent JEPA Model
#'
#' @param x An \code{nm_latent_jepa} object.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_latent_jepa <- function(x, ...) {
  enc_label <- if (is.character(x$encoder) && length(x$encoder) == 1L) {
    x$encoder
  } else {
    "custom"
  }
  d <- x$diagnostics
  cat(sprintf(
    "<nm_latent_jepa: %s (encoder='%s', patch=%d, stride=%d, latent_dim=%d)>\n",
    paste(x$target_cols, collapse = ", "),
    enc_label,
    as.integer(x$patch_length),
    as.integer(x$stride),
    as.integer(d$latent_dim)
  ))
  cat(sprintf(
    "  patches=%d | met_cols=%d | latent_r2=%.4f | transition_alpha=%.3g\n",
    as.integer(d$n_patches),
    length(x$met_cols),
    as.numeric(d$latent_r2),
    as.numeric(d$transition_alpha)
  ))
  invisible(x)
}


#' Print a Latent JEPA Forward-Pass Result
#'
#' @param x An \code{nm_jepa_result} object.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_jepa_result <- function(x, ...) {
  z_cols <- setdiff(names(x$embeddings), "date")
  cat(sprintf(
    "<nm_jepa_result: %d patches, %d latent dims>\n",
    nrow(x$embeddings),
    length(z_cols)
  ))
  if (length(x$patch_index) > 0L) {
    cat(sprintf(
      "  span: %s to %s\n",
      format(x$patch_index[1L], "%Y-%m-%d %H:%M", tz = "UTC"),
      format(x$patch_index[length(x$patch_index)], "%Y-%m-%d %H:%M", tz = "UTC")
    ))
  }
  invisible(x)
}


#' Print a JEPA Synthetic Control Result
#'
#' @param x An \code{nm_jepa_scm_result} object.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_jepa_scm_result <- function(x, ...) {
  cat(sprintf(
    "<nm_jepa_scm_result: %d selected donor(s), met_head='%s', cutoff=%s>\n",
    as.integer(x$diagnostics$n_donors_selected),
    as.character(x$diagnostics$met_head),
    format(x$cutoff_date)
  ))
  cat(sprintf(
    "  ATT=%.4f (%.1f%%), HAC SE=%.4f | pre RMSPE=%.4f | n_pre=%d, n_post=%d\n",
    as.numeric(x$att),
    as.numeric(x$att_pct),
    as.numeric(x$att_hac_se),
    as.numeric(x$pre_rmspe),
    as.integer(x$diagnostics$n_pre),
    as.integer(x$diagnostics$n_post)
  ))
  invisible(x)
}
