# Orthogonal partially linear Double-ML meteorological normalisation.
#
# Ported from normet-py's analysis/normalise.py (DMLNormaliseResult and
# dml_normalise, "first principles v3") together with the low-pass cosine
# nuisance basis the method relies on. The partially linear model is
# y = m(t) + g(X_met) + e: a slow temporal baseline m(t) is estimated by a
# ridge-penalised half-range cosine series, the meteorological response g(X_met)
# by the configured tree backend on the residualised target, and the two stages
# are combined on the original scale.

# Smooth half-range cosine series low-pass nuisance basis used by
# nm_dml_normalise().
#
# The basis is a half-range cosine series cos(pi * k * u) for k = 1..K over
# u = (t - t0) / span in [0, 1] -- not a DCT-II, whose terms are
# cos(pi * (n + 1/2) * k / N). Each term has k half-periods across the record,
# i.e. a period of 2 * span / k, which is how cutoff_days maps to
# K = round(2 * span_days / cutoff_days) (capped at 64) when n_harmonics is
# NULL. `span_seconds` is clamped to one hour and one day, as in normet-py's
# `_build_dml_basis`.
.nm_build_dml_basis <- function(dates, t0, span_seconds, cutoff_days,
                                n_harmonics = NULL) {
  span_s <- max(as.numeric(span_seconds), 3600)
  span_days <- max(span_s / 86400, 1)
  k_harm <- if (is.null(n_harmonics)) {
    max(1L, min(64L, as.integer(round(2 * span_days / max(as.numeric(cutoff_days), 1)))))
  } else {
    max(1L, as.integer(n_harmonics)[1])
  }
  u_t <- as.numeric(difftime(dates, t0, units = "secs")) / span_s
  phi <- vapply(seq_len(k_harm), function(k) cos(pi * k * u_t), numeric(length(u_t)))
  if (k_harm == 1L) phi <- matrix(phi, ncol = 1L)
  list(phi = unname(phi), n_harmonics = k_harm)
}


# Group a vector by numeric date and average the rows of each date. This is
# the R rendering of pandas' `.groupby(level=0).mean()`: duplicate timestamps
# collapse to one row before the fold output (one row per unique date) is
# aligned to them.
.nm_dml_group_mean <- function(dates, values) {
  stats::aggregate(
    list(v = as.numeric(values)),
    by = list(d = as.numeric(dates)),
    FUN = function(v) mean(v, na.rm = TRUE)
  )
}


# As .nm_dml_group_mean(), for a matrix whose rows follow `dates`.
.nm_dml_group_mean_matrix <- function(dates, mat) {
  frame <- data.frame(d = as.numeric(dates), mat, check.names = FALSE)
  stats::aggregate(
    frame[, -1, drop = FALSE],
    by = list(d = frame$d),
    FUN = function(v) mean(v, na.rm = TRUE)
  )
}


#' Orthogonal Partially Linear Double-ML Meteorological Normalisation
#'
#' Separate smooth low-frequency emission trajectories from high-dimensional
#' nonlinear meteorological responses by Neyman-orthogonal residualisation
#' (Robinson 1988; Chernozhukov et al. 2018). The slow time covariates
#' (\code{date_unix}, \code{year}, \code{day_julian}) are removed from the
#' tree's split space so the trees neither absorb short emission events
#' in-sample nor produce boundary-clamping step artefacts out-of-fold.
#'
#' @details
#' Stage 1 runs per temporal fold from \code{\link{nm_blocked_time_cv}} (with
#' an \code{embargo} on both sides of each validation block). Within a fold, a
#' half-range cosine series low-pass basis in time with \code{n_harmonics}
#' harmonics (derived from \code{cutoff_days} when NULL) and an L2 penalty
#' \code{ridge_alpha} estimates the slow baseline \eqn{m(t)}; the tree backend
#' is fitted by \code{\link{nm_train_model}} to the baseline-residualised
#' target on the meteorological covariates, and \code{\link{nm_normalise}}
#' marginalises the held-out block over the resampling pool. Stage 2 fits one
#' globally smooth slow trend on the concatenated out-of-fold
#' weather-stripped residuals, so boundary steps between folds vanish. Fold
#' models are fitted with \code{seed + (k - 1)} for fold \code{k} (fold 0
#' uses \code{seed}, matching normet-py's zero-based \code{enumerate}); the
#' resampling in every fold uses \code{seed}.
#'
#' @param df Input time series carrying \code{date} (or a datetime column that
#'   \code{\link{nm_process_date}} recognises), the target, and the
#'   predictors.
#' @param target Target concentration column in \code{df}. Default
#'   \code{"value"}.
#' @param covariates Predictor columns. \code{date_unix}, \code{year} and
#'   \code{day_julian} are used solely to build the smooth temporal baseline
#'   and are excluded from the tree's split features.
#' @param variables_resample Variables to marginalise over; defaults to the
#'   non-time predictors among \code{covariates}. Variables not in the tree's
#'   feature set are dropped.
#' @param backend Training backend, \code{"lightgbm"} (default) or
#'   \code{"h2o"}.
#' @param model_config Optional backend configuration, forwarded to
#'   \code{\link{nm_train_model}}.
#' @param cutoff_days Smoothness bandwidth (days) setting the highest slow
#'   Fourier frequency in the low-pass nuisance baseline when
#'   \code{n_harmonics} is NULL. Default 30.
#' @param n_harmonics Explicit number of slow Fourier harmonics in the
#'   nuisance baseline. NULL (default) derives it from \code{cutoff_days}.
#' @param ridge_alpha L2 ridge penalty applied to the non-intercept nuisance
#'   basis coefficients. Default 10.
#' @param n_splits Number of contiguous temporal blocks. Default 5.
#' @param embargo Rows excluded on both sides of each validation block when
#'   fitting its out-of-fold model. Default 24 (one day of hourly data).
#' @param paired Paired anomaly-preserving estimator alongside the
#'   \code{normalised} level: FALSE, TRUE, or one of \code{"additive"},
#'   \code{"ratio"}, \code{"log_ratio"} (default).
#' @param paired_floor Near-zero denominator floor when
#'   \code{paired = "ratio"}. Default \code{1e-6}.
#' @param n_samples Resampling draws per fold. Default 300.
#' @param log_transform Fit and normalise on the \code{log1p} scale.
#' @param back_transform Retransformation mode when \code{log_transform =
#'   TRUE}: \code{"geometric"} (default), \code{"arithmetic"} or
#'   \code{"smearing"}; see \code{\link{nm_normalise_lgb}}.
#' @param stratify_by,conditional_k,conditional_on,resample_pools,resample_df
#'   Forwarded to \code{\link{nm_normalise}} on each fold's validation block.
#' @param return_quantiles Quantile probabilities to append per date, as in
#'   \code{\link{nm_normalise_lgb}}.
#' @param return_mc_se Append a per-date Monte Carlo standard error column.
#' @param sampling Resampling scheme, \code{"iid"} (default) or
#'   \code{"balanced"}.
#' @param control_variates Logical. Default FALSE. When TRUE, the per-fold
#'   resampling subtracts a zero-mean linear control variate built from the
#'   resampled covariates and their conditional pool expectation from every
#'   draw, reducing Monte Carlo variance without bias; see
#'   \code{\link{nm_normalise_lgb}}. Forwarded to \code{\link{nm_normalise}}
#'   on every fold.
#' @param block_hours Positive integer, or NULL (default): draw contiguous
#'   weather blocks of this many rows; see \code{\link{nm_normalise_lgb}}.
#' @param block_mode \code{"independent"} (default) or \code{"markov"}; how
#'   successive contiguous weather blocks are joined when
#'   \code{block_hours > 1}; see \code{\link{nm_normalise_lgb}}. Forwarded to
#'   \code{\link{nm_normalise}} on every fold.
#' @param seed Random seed. Each fold's model is fitted with
#'   \code{seed + (k - 1)} for fold \code{k} (fold 0 uses \code{seed});
#'   its normalisation uses \code{seed}. Default 7654321.
#' @param n_cores Workers for resampling.
#' @param memory_save Batch the resampling. Default FALSE here, matching
#'   normet-py's DML default.
#' @param cache_dir Optional model/result cache directory, forwarded to
#'   \code{\link{nm_train_model}} and \code{\link{nm_normalise}}.
#' @param impute Missing-value strategy fitted on each fold's training rows:
#'   \code{"train_median"} (default), \code{"median"} (also train-only in
#'   this cross-fit context), \code{"time_interp"}, or \code{"none"}.
#' @param max_gap Maximum consecutive missing steps interpolated by
#'   \code{"time_interp"}; must be non-negative or NULL. Default 6.
#' @param circular_cols Degree columns (e.g. wind direction) interpolated on
#'   the circle.
#' @param verbose Emit progress logs.
#' @param method,n_strata,return_discretisation_band Fast-track integration
#'   controls forwarded to \code{\link{nm_normalise}} on every fold.
#'
#' @return A list of class \code{nm_dml_result} with elements
#'   \code{normalised} (the out-of-fold series with \code{observed},
#'   \code{normalised}, optional \code{mc_se}/\code{qXXX} and paired columns,
#'   and a \code{fold} column), \code{oof_metrics} (one row per fold and an
#'   \code{"all"} row), \code{fold_models}, \code{cutoff_days},
#'   \code{n_harmonics} (the number actually used), \code{n_splits},
#'   \code{embargo}, \code{paired_mode}, \code{log_transform},
#'   \code{back_transform} and \code{smearing_factors}.
#' @export
nm_dml_normalise <- function(df, target = "value", covariates,
                             variables_resample = NULL,
                             backend = "lightgbm", model_config = NULL,
                             cutoff_days = 30, n_harmonics = NULL,
                             ridge_alpha = 10, n_splits = 5, embargo = 24L,
                             paired = "log_ratio", paired_floor = 1e-6,
                             n_samples = 300, log_transform = FALSE,
                             back_transform = "geometric",
                             stratify_by = NULL, conditional_k = NULL,
                             conditional_on = NULL, resample_pools = NULL,
                             resample_df = NULL, return_quantiles = NULL,
                             return_mc_se = FALSE, sampling = "iid",
                             control_variates = FALSE, block_hours = NULL,
                             block_mode = "independent", seed = 7654321,
                             n_cores = NULL, memory_save = FALSE,
                             cache_dir = NULL, impute = "train_median",
                             max_gap = 6L, circular_cols = NULL,
                             verbose = FALSE,
                             method = "auto", n_strata = 160L,
                             return_discretisation_band = FALSE) {
  log <- nm_get_logger("analysis.normalise")

  method_spec <- .nm_validate_normalise_method(method, n_strata)
  method <- method_spec$method
  n_strata <- method_spec$n_strata
  return_discretisation_band <- isTRUE(return_discretisation_band)

  if (missing(covariates) || length(covariates) == 0) {
    stop("`covariates` must be a non-empty character vector.")
  }
  cutoff_days <- as.numeric(cutoff_days)[1]
  if (!is.finite(cutoff_days) || cutoff_days <= 0) {
    stop(sprintf("`cutoff_days` must be positive, got %s.", format(cutoff_days)))
  }
  ridge_alpha <- as.numeric(ridge_alpha)[1]
  if (!is.finite(ridge_alpha) || ridge_alpha < 0) {
    stop(sprintf("`ridge_alpha` must be non-negative, got %s.", format(ridge_alpha)))
  }
  back_transform <- match.arg(back_transform, c("geometric", "arithmetic", "smearing"))
  impute <- match.arg(impute, c("median", "train_median", "time_interp", "none"))
  # Mirrors normet-py's impute_values() and the shared engine's own checks:
  # an invalid block_mode must raise, not silently fall back to iid blocks,
  # and a negative max_gap is rejected before any per-fold imputation runs.
  if (!is.null(max_gap)) {
    mg <- suppressWarnings(as.numeric(max_gap)[1])
    if (is.na(mg) || !is.finite(mg) || mg < 0) {
      stop("`max_gap` must be a non-negative number or NULL.")
    }
  }
  if (length(block_mode) != 1L || is.na(block_mode) ||
      !block_mode %in% c("independent", "markov")) {
    stop(sprintf(
      "`block_mode` must be 'independent' or 'markov', got '%s'.",
      paste(block_mode, collapse = ", ")
    ))
  }
  if (!is.null(return_quantiles) && length(return_quantiles) > 0L) {
    .nm_quantile_column_names(return_quantiles)
  }
  control_variates <- isTRUE(control_variates)

  cov_list <- as.character(covariates)
  tree_covs <- setdiff(cov_list, c("date_unix", "year", "day_julian"))
  if (length(tree_covs) == 0) {
    stop(
      "dml_normalise requires at least one meteorological or cyclical covariate ",
      "besides the slow time covariates ('date_unix', 'year', 'day_julian')."
    )
  }
  paired_mode <- .nm_resolve_paired_mode(paired, log_transform = log_transform)
  paired_mode_out <- if (is.null(paired_mode)) "none" else paired_mode
  paired_on <- !(is.null(paired) || identical(paired, FALSE))

  dt <- data.table::as.data.table(nm_process_date(df))
  if (target != "value") {
    if (!target %in% colnames(dt)) {
      stop("Target column '", target, "' not found in df.")
    }
    data.table::setnames(dt, old = target, new = "value")
  }
  dt <- nm_add_date_variables(dt)
  dt <- nm_convert_ordered_to_factor(dt)
  missing_cov <- setdiff(cov_list, colnames(dt))
  if (length(missing_cov) > 0) {
    stop("Missing covariate column(s) after date-feature generation: ",
      paste(missing_cov, collapse = ", "))
  }
  df_base <- nm_check_data(dt, cov_list, "value")
  df_base <- df_base[!is.na(value)]

  res_vars <- if (!is.null(variables_resample)) {
    as.character(variables_resample)[as.character(variables_resample) %in% tree_covs]
  } else {
    tree_covs[!vapply(tree_covs, .nm_is_time_feature, logical(1))]
  }

  ext_pool <- NULL
  if (!is.null(resample_df)) {
    ext_pool <- data.table::as.data.table(nm_process_date(resample_df))
    need_time <- setdiff(
      intersect(c("date_unix", "day_julian", "weekday", "hour"), tree_covs),
      colnames(ext_pool)
    )
    if (length(need_time) > 0) ext_pool <- nm_add_date_variables(ext_pool)
  }

  all_dates <- df_base$date
  t0 <- min(all_dates)
  span_seconds <- as.numeric(difftime(max(all_dates), t0, units = "secs"))
  basis <- .nm_build_dml_basis(
    all_dates, t0 = t0, span_seconds = span_seconds,
    cutoff_days = cutoff_days, n_harmonics = n_harmonics
  )
  phi_all <- basis$phi
  k_harm_used <- basis$n_harmonics
  pen_diag <- (seq_len(k_harm_used) / k_harm_used)^2

  folds <- nm_blocked_time_cv(df_base, n_splits = n_splits, embargo = embargo)
  fold_models <- list()
  smearing_factors <- numeric(0)
  fold_payloads <- list()

  if (isTRUE(verbose)) {
    log$info(
      "dml_normalise: %d rows, %d slow harmonics, %d folds",
      nrow(df_base), k_harm_used, length(folds)
    )
  }

  for (k in seq_along(folds)) {
    tr_idx <- folds[[k]]$train
    te_idx <- folds[[k]]$test
    if (isTRUE(verbose)) log$info("dml_normalise fold %d/%d", k, length(folds))

    df_fold <- data.table::copy(df_base)
    labels <- rep("embargo", nrow(df_fold))
    labels[tr_idx] <- "training"
    labels[te_idx] <- "testing"
    data.table::set(df_fold, j = "set", value = labels)

    fold_impute <- if (impute == "median") "train_median" else impute
    df_fold <- data.table::as.data.table(.nm_impute_fold(
      df_fold, strategy = fold_impute, max_gap = max_gap,
      circular_cols = circular_cols
    ))

    df_tr <- df_fold[tr_idx]
    df_te <- df_fold[te_idx]
    pool_k <- if (is.null(ext_pool)) {
      df_fold[, set := NULL]
    } else {
      ext_pool
    }

    if (isTRUE(log_transform)) {
      df_tr <- data.table::as.data.table(nm_log1p_target(df_tr, "value"))
      df_te <- data.table::as.data.table(nm_log1p_target(df_te, "value"))
      if (is.null(ext_pool) && "value" %in% colnames(pool_k)) {
        pool_k <- nm_log1p_target(pool_k, "value")
      }
    }

    y_tr <- as.numeric(df_tr$value)
    y_te <- as.numeric(df_te$value)

    # Stage 1: ridge low-pass cosine baseline m(t) on this fold's training
    # rows, then the tree on the baseline-residualised target. The basis is
    # centred (and the target de-meaned) so the intercept lives in the stage-2
    # global fit, exactly as in normet-py.
    phi_tr_raw <- phi_all[tr_idx, , drop = FALSE]
    phi_tr <- sweep(phi_tr_raw, 2, colMeans(phi_tr_raw), "-")
    reg_tr <- diag(max(ridge_alpha, 1e-6) * length(tr_idx) * pen_diag,
      nrow = k_harm_used
    )
    theta_tr <- solve(
      crossprod(phi_tr) + reg_tr,
      crossprod(phi_tr, y_tr - mean(y_tr))
    )
    m_tr_zero <- as.numeric(phi_tr %*% theta_tr)

    df_tr_res <- data.table::copy(df_tr)
    data.table::set(df_tr_res, j = "value", value = y_tr - m_tr_zero)

    model_k <- nm_train_model(
      df = df_tr_res, target = "value", covariates = tree_covs,
      model_config = model_config, backend = backend,
      seed = as.integer(seed) + (k - 1L), verbose = isTRUE(verbose && k == 1L),
      cache_dir = cache_dir, n_cores = n_cores
    )
    fold_models[[k]] <- model_k

    phi_k <- 1.0
    if (isTRUE(log_transform) && back_transform == "smearing") {
      tr_res_pred <- nm_predict(model_k, df_tr_res, verbose = FALSE)
      phi_k <- nm_compute_duan_smearing(y_tr, m_tr_zero + tr_res_pred)
    }
    smearing_factors <- c(smearing_factors, phi_k)

    g_fact <- as.numeric(nm_predict(model_k, df_te, verbose = FALSE))
    df_te_res <- data.table::copy(df_te)
    data.table::set(df_te_res, j = "value", value = 0)

    # Normalise the zero-target residual frame: the fold returns the
    # aggregated weather response on the scale selected by back_transform.
    # Smearing's Duan factor is applied once, when the fold is combined with
    # the slow trend below (so the fold aggregates arithmetically here).
    g_norm_df <- nm_normalise(
      df = df_te_res, model = model_k,
      resample_vars = res_vars,
      n_samples = n_samples, aggregate = TRUE, seed = seed,
      n_cores = n_cores, resample_df = pool_k,
      resample_pools = resample_pools, conditional_on = conditional_on,
      stratify_by = stratify_by, conditional_k = conditional_k,
      return_quantiles = return_quantiles, return_mc_se = return_mc_se,
      log_transform = isTRUE(log_transform),
      back_transform = if (back_transform == "smearing") "arithmetic" else back_transform,
      paired = FALSE, paired_floor = paired_floor, sampling = sampling,
      control_variates = control_variates,
      block_hours = block_hours, block_mode = block_mode,
      method = method, n_strata = n_strata,
      return_discretisation_band = return_discretisation_band,
      memory_save = memory_save,
      cache_dir = cache_dir, verbose = FALSE
    )

    g_agg <- .nm_dml_group_mean(df_te$date, g_fact)
    obs_agg <- .nm_dml_group_mean(df_te$date, y_te)
    phi_agg <- .nm_dml_group_mean_matrix(df_te$date, phi_all[te_idx, , drop = FALSE])
    out_key <- as.numeric(g_norm_df$date)
    fold_payloads[[k]] <- list(
      fold = as.integer(k - 1L),
      dates = g_norm_df$date,
      g_norm_df = g_norm_df,
      g_norm = as.numeric(g_norm_df$normalised),
      g_fact = g_agg$v[match(out_key, g_agg$d)],
      obs = obs_agg$v[match(out_key, obs_agg$d)],
      phi_te = as.matrix(phi_agg[match(out_key, phi_agg$d), -1, drop = FALSE]),
      phi_smear = phi_k,
      n_train = length(tr_idx),
      n_test = length(te_idx),
      test_start = min(df_te$date),
      test_end = max(df_te$date)
    )
  }

  # Stage 2: one globally smooth slow low-pass trend across the concatenated
  # cross-fitted weather-stripped residuals, with an intercept and the same
  # ridge penalty scaled by the pooled row count. This is what removes step
  # artefacts between folds.
  obs_cat_raw <- unlist(lapply(fold_payloads, function(p) p$obs), use.names = FALSE)
  g_fact_cat <- unlist(lapply(fold_payloads, function(p) p$g_fact), use.names = FALSE)
  phi_work_all <- do.call(rbind, lapply(fold_payloads, function(p) p$phi_te))
  res_all <- obs_cat_raw - g_fact_cat
  phi_full <- cbind(1, phi_work_all)
  reg_full <- diag(
    c(0, ridge_alpha * (max(length(res_all), 1) / 100) * pen_diag),
    nrow = k_harm_used + 1L
  )
  theta_full <- solve(crossprod(phi_full) + reg_full, crossprod(phi_full, res_all))

  fold_frames <- list()
  fold_stats <- list()
  oof_obs_all <- numeric(0)
  oof_fact_all <- numeric(0)

  for (p in fold_payloads) {
    phi_te_full <- cbind(1, p$phi_te)
    m_te_aligned <- as.numeric(phi_te_full %*% theta_full)
    smear_use <- if (back_transform == "smearing") as.numeric(p$phi_smear) else 1.0

    if (isTRUE(log_transform)) {
      obs_orig <- expm1(p$obs)
      fact_orig <- .nm_back_transform_values(
        m_te_aligned + p$g_fact,
        smearing_factor = smear_use
      )
      # The fold's g_norm is the draw aggregation on the expm1 scale. log1p
      # maps that residual level back to the additive log scale where the
      # slow trend m(t) lives; combining before the inverse transform is what
      # makes the two stages commute.
      norm_orig <- .nm_back_transform_values(
        m_te_aligned + log1p(p$g_norm),
        smearing_factor = smear_use
      )
    } else {
      obs_orig <- p$obs
      fact_orig <- m_te_aligned + p$g_fact
      norm_orig <- m_te_aligned + p$g_norm
    }

    fold_out <- data.frame(
      date = p$dates, observed = obs_orig, normalised = norm_orig,
      check.names = FALSE
    )
    if (isTRUE(return_mc_se) && "mc_se" %in% colnames(p$g_norm_df)) {
      mc_se_raw <- as.numeric(p$g_norm_df$mc_se)
      if (isTRUE(log_transform)) {
        # The fold reports the residual-level MC SE on the expm1 scale;
        # d(level)/d(residual) is exp(m), so the total's SE is
        # phi * exp(m) times it (the Jacobian is applied exactly once).
        mc_se_raw <- smear_use * exp(m_te_aligned) * mc_se_raw
      }
      fold_out$mc_se <- mc_se_raw
    }
    if (isTRUE(return_discretisation_band) &&
        "discretisation_band" %in% colnames(p$g_norm_df)) {
      band_raw <- as.numeric(p$g_norm_df$discretisation_band)
      if (isTRUE(log_transform)) {
        band_raw <- smear_use * exp(m_te_aligned) * band_raw
      }
      fold_out$discretisation_band <- band_raw
    }
    if (!is.null(return_quantiles)) {
      q_requested <- sort(unique(as.numeric(return_quantiles)))
      for (q_col in .nm_quantile_column_names(q_requested)) {
        if (q_col %in% colnames(p$g_norm_df)) {
          q_res <- as.numeric(p$g_norm_df[[q_col]])
          fold_out[[q_col]] <- if (isTRUE(log_transform)) {
            .nm_back_transform_values(
              m_te_aligned + log1p(q_res),
              smearing_factor = smear_use
            )
          } else {
            m_te_aligned + q_res
          }
        }
      }
    }
    if (paired_on) {
      fold_out$factual <- fact_orig
      fold_out$weather_effect <- fact_orig - norm_orig
      fold_out$paired <- .nm_compute_paired_series(
        obs_orig, fact_orig, norm_orig,
        mode = paired_mode, floor = as.numeric(paired_floor)
      )
    }
    fold_out$fold <- p$fold
    fold_frames[[length(fold_frames) + 1L]] <- fold_out

    oof_obs_all <- c(oof_obs_all, obs_orig)
    oof_fact_all <- c(oof_fact_all, fact_orig)
    row <- .stats_from_arrays(fact_orig, obs_orig, .DEFAULT_STATS)
    row$fold <- as.character(p$fold)
    row$n_train <- p$n_train
    row$n_test <- p$n_test
    row$test_start <- p$test_start
    row$test_end <- p$test_end
    fold_stats[[length(fold_stats) + 1L]] <- row
  }

  out_df <- data.table::rbindlist(fold_frames, fill = TRUE)
  data.table::setorder(out_df, date)

  all_row <- .stats_from_arrays(oof_fact_all, oof_obs_all, .DEFAULT_STATS)
  all_row$fold <- "all"
  all_row$n_train <- sum(vapply(fold_stats, function(r) as.integer(r$n_train), integer(1)))
  all_row$n_test <- length(oof_obs_all)
  all_row$test_start <- min(out_df$date)
  all_row$test_end <- max(out_df$date)

  oof_metrics <- do.call(rbind, c(fold_stats, list(all_row)))
  meta <- c("fold", "n_train", "n_test", "test_start", "test_end")
  oof_metrics <- oof_metrics[, c(meta, setdiff(colnames(oof_metrics), meta)), drop = FALSE]

  structure(
    list(
      normalised = as.data.frame(out_df),
      oof_metrics = oof_metrics,
      fold_models = fold_models,
      cutoff_days = cutoff_days,
      n_harmonics = k_harm_used,
      n_splits = length(folds),
      embargo = as.integer(embargo),
      paired_mode = paired_mode_out,
      log_transform = isTRUE(log_transform),
      back_transform = back_transform,
      smearing_factors = smearing_factors
    ),
    class = "nm_dml_result"
  )
}


#' Print a Double-ML Normalisation Result
#' @param x An \code{nm_dml_result}.
#' @param ... Ignored.
#' @export
print.nm_dml_result <- function(x, ...) {
  cat(sprintf(
    "nm_dml_result: %d folds (embargo %d), %d slow harmonics (cutoff %g d)\n",
    x$n_splits, x$embargo, x$n_harmonics, x$cutoff_days
  ))
  cat(sprintf(
    "  paired=%s, log_transform=%s, back_transform=%s\n",
    x$paired_mode, x$log_transform, x$back_transform
  ))
  cat(sprintf(
    "  normalised: %d rows; OOF rows: %d\n",
    nrow(x$normalised), sum(x$oof_metrics$n_test[x$oof_metrics$fold != "all"])
  ))
  invisible(x)
}
