# Temporally blocked, embargoed out-of-fold meteorological normalisation.
#
# Ported from normet-py's analysis/normalise.py (crossfit_normalise) together
# with the per-fold leak-free imputation it relies on.

# Interpolate strictly interior short gaps inside one contiguous split slice.
.nm_interp_segment <- function(vals, max_gap, is_circular) {
  out <- as.numeric(vals)
  is_na <- !is.finite(out)
  if (!any(is_na)) return(out)
  n <- length(out)
  eligible <- rep(FALSE, n)
  i <- 1L
  while (i <= n) {
    if (!is_na[i]) {
      i <- i + 1L
      next
    }
    start <- i
    while (i <= n && is_na[i]) i <- i + 1L
    stop <- i
    run_len <- stop - start
    if (start > 1L && stop <= n && (is.null(max_gap) || run_len <= max_gap)) {
      eligible[start:(stop - 1L)] <- TRUE
    }
  }
  if (!any(eligible)) return(out)
  valid <- which(!is_na)
  if (length(valid) < 2L) return(out)
  if (is_circular) {
    rad <- out * pi / 180
    sin_v <- stats::approx(valid, sin(rad[valid]), xout = which(eligible), rule = 1)$y
    cos_v <- stats::approx(valid, cos(rad[valid]), xout = which(eligible), rule = 1)$y
    ok <- is.finite(sin_v) & is.finite(cos_v) & (sqrt(sin_v^2 + cos_v^2) > 1e-12)
    idx <- which(eligible)[ok]
    out[idx] <- (atan2(sin_v[ok], cos_v[ok]) * 180 / pi) %% 360
    return(out)
  }
  out[eligible] <- stats::approx(valid, out[valid], xout = which(eligible), rule = 1)$y
  out
}

.nm_contiguous_runs <- function(mask) {
  runs <- list()
  n <- length(mask)
  i <- 1L
  while (i <= n) {
    if (!mask[i]) {
      i <- i + 1L
      next
    }
    start <- i
    while (i <= n && mask[i]) i <- i + 1L
    runs[[length(runs) + 1L]] <- c(start, i - 1L)
  }
  runs
}

# Impute a fold's predictors from that fold's training rows alone. Supported
# strategies: "median" (full-frame fill, legacy), "train_median" (fit on the
# training rows only), "time_interp" (short-gap temporal interpolation, then
# train_median) and "none".
.nm_impute_fold <- function(dt, strategy = "train_median", max_gap = 6L,
                            circular_cols = NULL, within_split = TRUE) {
  strategy <- match.arg(strategy, c("median", "train_median", "time_interp", "none"))
  if (strategy == "none") return(dt)
  out <- as.data.frame(dt, stringsAsFactors = FALSE)

  has_train <- "set" %in% colnames(out) && any(out$set == "training", na.rm = TRUE)
  use_train <- has_train && strategy %in% c("train_median", "time_interp")
  ref_mask <- if (use_train) which(out$set == "training") else seq_len(nrow(out))
  circular <- as.character(circular_cols)

  if (strategy == "time_interp" && "date" %in% colnames(out)) {
    exclude <- c("value", "date_unix", "day_julian", "hour")
    order_idx <- order(out$date, method = "radix")
    if ("set" %in% colnames(out) && within_split) {
      labels <- as.character(out$set[order_idx])
      segments <- lapply(unique(labels), function(lab) {
        lapply(.nm_contiguous_runs(labels == lab), function(r) order_idx[r[1]:r[2]])
      })
      segments <- unlist(segments, recursive = FALSE)
    } else {
      segments <- list(order_idx)
    }
    numeric_cols <- names(out)[vapply(out, is.numeric, logical(1))]
    for (col in setdiff(numeric_cols, exclude)) {
      vals_all <- as.numeric(out[[col]])
      if (!anyNA(vals_all)) next
      for (idx in segments) {
        if (length(idx) >= 3L) {
          vals_all[idx] <- .nm_interp_segment(
            vals_all[idx], max_gap = max_gap, is_circular = col %in% circular
          )
        }
      }
      out[[col]] <- vals_all
    }
  }

  numeric_cols <- names(out)[vapply(out, is.numeric, logical(1))]
  for (col in numeric_cols) {
    if (!anyNA(out[[col]])) next
    ref_vals <- as.numeric(out[[col]][ref_mask])
    ref_vals <- ref_vals[is.finite(ref_vals)]
    if (length(ref_vals) == 0) ref_vals <- as.numeric(out[[col]])
    ref_vals <- ref_vals[is.finite(ref_vals)]
    if (length(ref_vals) == 0) next
    fill <- stats::median(ref_vals)
    out[[col]][is.na(out[[col]])] <- fill
  }

  cat_cols <- names(out)[vapply(out, function(x) is.character(x) || is.factor(x), logical(1))]
  for (col in setdiff(cat_cols, c("date", "set"))) {
    if (!anyNA(out[[col]])) next
    mode_v <- nm_getmode(out[[col]][ref_mask])
    if (is.null(mode_v) || (length(mode_v) == 1 && is.na(mode_v))) {
      mode_v <- nm_getmode(out[[col]])
    }
    if (!is.na(mode_v)) out[[col]][is.na(out[[col]])] <- mode_v
  }
  out
}


#' Temporally Blocked, Embargoed Out-of-Fold Meteorological Normalisation
#'
#' Predict each temporal block solely from a model fitted outside that block
#' (excluding an \code{embargo} buffer on both sides), then pair observed
#' concentrations against the out-of-fold factual/counterfactual ratio. This
#' mitigates in-sample absorption of short-to-medium emission events, which a
#' tree model fitted on the whole record can memorise.
#'
#' @param df Input time series carrying \code{date} (or a datetime column
#'   that \code{\link{nm_process_date}} recognises), the target, and the
#'   predictors.
#' @param target Target concentration column in \code{df}. Default
#'   \code{"value"}.
#' @param covariates Model predictors (may include the calendar helpers
#'   \code{date_unix}/\code{day_julian}/\code{weekday}/\code{hour}).
#' @param variables_resample Variables to marginalise over; defaults to the
#'   non-time predictors among \code{covariates}.
#' @param backend Training backend, \code{"lightgbm"} (default) or
#'   \code{"h2o"}.
#' @param model_config Optional backend configuration, forwarded to
#'   \code{\link{nm_train_model}}.
#' @param n_splits Number of contiguous temporal blocks. Default 5.
#' @param embargo Rows excluded on both sides of each validation block when
#'   fitting its out-of-fold model. Default 24 (one day of hourly data).
#' @param paired Paired estimator alongside the level estimate; see
#'   \code{\link{nm_normalise_lgb}}. Default \code{"log_ratio"}.
#' @param paired_floor Denominator guard for \code{paired="ratio"}.
#' @param n_samples Resampling draws per fold. Default 300.
#' @param log_transform Fit and normalise on the \code{log1p} scale.
#' @param back_transform One of \code{"geometric"}, \code{"arithmetic"} or
#'   \code{"smearing"}; see \code{\link{nm_normalise_lgb}}.
#' @param stratify_by,conditional_k,conditional_on,resample_pools,resample_df,return_quantiles,return_mc_se,sampling,block_hours
#'   Forwarded to \code{\link{nm_normalise}} on each fold's validation
#'   block.
#' @param block_mode,control_variates Forwarded to \code{\link{nm_normalise}}:
#'   the block join mode (\code{"independent"} or \code{"markov"}; the latter
#'   needs \code{block_hours > 1}) and the zero-mean control variate.
#' @param method,n_strata,return_discretisation_band Fast-track integration
#'   controls forwarded to \code{\link{nm_normalise}} on every fold.
#' @param seed Random seed. Each fold's model is fitted with
#'   \code{seed + k}; its normalisation uses \code{seed}.
#' @param n_cores Workers for resampling.
#' @param memory_save Batch the resampling. Default FALSE here, matching
#'   normet-py's cross-fit default.
#' @param cache_dir Optional model/result cache directory, forwarded to
#'   \code{\link{nm_train_model}} and \code{\link{nm_normalise}}.
#' @param impute Missing-value strategy fitted on each fold's training rows:
#'   \code{"train_median"} (default), \code{"median"} (also train-only in
#'   this cross-fit context), \code{"time_interp"}, or \code{"none"}.
#' @param max_gap Maximum consecutive missing steps interpolated by
#'   \code{"time_interp"}. Default 6.
#' @param circular_cols Degree columns (e.g. wind direction) interpolated on
#'   the circle.
#' @param verbose Emit progress logs.
#'
#' @return A list of class \code{nm_crossfit_result} with elements
#'   \code{normalised} (the out-of-fold series with a \code{fold} column),
#'   \code{oof_metrics} (one row per fold and an \code{"all"} row),
#'   \code{fold_models}, \code{n_splits}, \code{embargo},
#'   \code{paired_mode}, \code{log_transform}, \code{back_transform} and
#'   \code{smearing_factors}.
#' @export
nm_crossfit_normalise <- function(df, target = "value", covariates,
                                  variables_resample = NULL,
                                  backend = "lightgbm", model_config = NULL,
                                  n_splits = 5, embargo = 24L,
                                  paired = "log_ratio", paired_floor = 1e-6,
                                  n_samples = 300, log_transform = FALSE,
                                  back_transform = "geometric",
                                  stratify_by = NULL, conditional_k = NULL,
                                  conditional_on = NULL, resample_pools = NULL,
                                  resample_df = NULL,
                                  return_quantiles = NULL,
                                  return_mc_se = FALSE, sampling = "iid",
                                  block_hours = NULL, seed = 7654321,
                                  n_cores = NULL, memory_save = FALSE,
                                  cache_dir = NULL, impute = "train_median",
                                  max_gap = 6L, circular_cols = NULL,
                                  verbose = FALSE,
                                  block_mode = "independent",
                                  control_variates = FALSE,
                                  method = "auto",
                                  n_strata = 160L,
                                  return_discretisation_band = FALSE) {
  block_mode <- .nm_block_mode(block_mode)
  .nm_validate_markov_blocks(block_mode, block_hours)
  method_spec <- .nm_validate_normalise_method(method, n_strata)
  method <- method_spec$method
  n_strata <- method_spec$n_strata
  return_discretisation_band <- isTRUE(return_discretisation_band)
  control_variates <- isTRUE(control_variates)
  if (missing(covariates) || length(covariates) == 0) {
    stop("`covariates` must be a non-empty character vector.")
  }
  cov_list <- as.character(covariates)
  paired_mode <- .nm_resolve_paired_mode(paired, log_transform = log_transform)
  paired_mode_out <- if (is.null(paired_mode)) "none" else paired_mode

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

  ext_pool <- NULL
  if (!is.null(resample_df)) {
    ext_pool <- data.table::as.data.table(nm_process_date(resample_df))
    need_time <- setdiff(
      intersect(c("date_unix", "day_julian", "weekday", "hour"), cov_list),
      colnames(ext_pool)
    )
    if (length(need_time) > 0) ext_pool <- nm_add_date_variables(ext_pool)
  }

  folds <- nm_blocked_time_cv(df_base, n_splits = n_splits, embargo = embargo)
  fold_frames <- list()
  fold_stats <- list()
  fold_models <- list()
  smearing_factors <- numeric(0)
  oof_obs_all <- numeric(0)
  oof_fact_all <- numeric(0)

  for (k in seq_along(folds)) {
    tr_idx <- folds[[k]]$train
    te_idx <- folds[[k]]$test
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

    model_k <- nm_train_model(
      df = df_tr, target = "value", covariates = cov_list,
      model_config = model_config, backend = backend,
      seed = as.integer(seed) + k, verbose = isTRUE(verbose && k == 1L),
      cache_dir = cache_dir
    )
    fold_models[[k]] <- model_k

    phi_k <- 1.0
    if (isTRUE(log_transform) && back_transform == "smearing") {
      tr_preds <- nm_predict(model_k, df_tr, verbose = FALSE)
      phi_k <- nm_compute_duan_smearing(df_tr$value, tr_preds)
    }
    smearing_factors <- c(smearing_factors, phi_k)

    norm_k <- nm_normalise(
      df = df_te, model = model_k,
      resample_vars = variables_resample,
      n_samples = n_samples, aggregate = TRUE, seed = seed,
      n_cores = n_cores, resample_df = pool_k,
      resample_pools = resample_pools, conditional_on = conditional_on,
      stratify_by = stratify_by, conditional_k = conditional_k,
      return_quantiles = return_quantiles, return_mc_se = return_mc_se,
      log_transform = log_transform, back_transform = back_transform,
      smearing_factor = if (isTRUE(log_transform) && back_transform == "smearing") {
        phi_k
      } else {
        NULL
      },
      paired = paired, paired_floor = paired_floor, sampling = sampling,
      block_hours = block_hours, control_variates = control_variates,
      block_mode = block_mode,
      method = method, n_strata = n_strata,
      return_discretisation_band = return_discretisation_band,
      memory_save = memory_save,
      cache_dir = cache_dir, verbose = FALSE
    )
    norm_k$fold <- as.integer(k - 1L)
    fold_frames[[k]] <- norm_k

    if ("factual" %in% colnames(norm_k)) {
      y_fact <- as.numeric(norm_k$factual)
      y_obs <- as.numeric(norm_k$observed)
    } else {
      raw_pred <- nm_predict(model_k, df_te, verbose = FALSE)
      if (isTRUE(log_transform)) {
        y_fact <- .nm_back_transform_values(
          raw_pred,
          smearing_factor = if (back_transform == "smearing") phi_k else 1.0
        )
        y_obs <- expm1(as.numeric(df_te$value))
      } else {
        y_fact <- raw_pred
        y_obs <- as.numeric(df_te$value)
      }
    }
    oof_obs_all <- c(oof_obs_all, y_obs)
    oof_fact_all <- c(oof_fact_all, y_fact)

    row <- .stats_from_arrays(y_fact, y_obs, .DEFAULT_STATS)
    row$fold <- as.character(k - 1L)
    row$n_train <- length(tr_idx)
    row$n_test <- length(te_idx)
    dates_te <- sort(df_te$date)
    row$test_start <- dates_te[1]
    row$test_end <- dates_te[length(dates_te)]
    fold_stats[[k]] <- row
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
      n_splits = length(folds),
      embargo = as.integer(embargo),
      paired_mode = paired_mode_out,
      log_transform = isTRUE(log_transform),
      back_transform = back_transform,
      smearing_factors = smearing_factors
    ),
    class = "nm_crossfit_result"
  )
}


#' Print a Cross-Fit Normalisation Result
#' @param x An \code{nm_crossfit_result}.
#' @param ... Ignored.
#' @export
print.nm_crossfit_result <- function(x, ...) {
  cat(sprintf(
    "nm_crossfit_result: %d folds (embargo %d), paired=%s, log_transform=%s\n",
    x$n_splits, x$embargo, x$paired_mode, x$log_transform
  ))
  cat(sprintf(
    "  normalised: %d rows; OOF rows: %d\n",
    nrow(x$normalised), sum(x$oof_metrics$n_test[x$oof_metrics$fold != "all"])
  ))
  invisible(x)
}
