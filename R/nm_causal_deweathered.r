# Two-Stage Deweathered and Transport-Adjusted Synthetic Control
#
# Ported from normet-py causal/deweathered.py (PR #10, "first principles v3").
# Provides:
#   nm_deweathered_scm()       - deweather every unit, then fit SCM on the
#                                 deweathered panel, propagating both the
#                                 meteorological and the matching variance
#   nm_transport_adjusted_scm() - SCM corrected for downwind donor plume
#                                 spillover estimated from transport exposure

NULL


# Mean of the finite entries; NaN when there is none (numpy's nanmean).
.nm_dw_nan_mean <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (length(x) == 0L) return(NaN)
  mean(x)
}

# Sample standard deviation (n - 1) of the finite entries; NA when fewer than
# two remain (numpy's nanstd with ddof = 1).
.nm_dw_nan_sd <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (length(x) < 2L) return(NA_real_)
  stats::sd(x)
}

# Median of the finite entries; NaN when there is none (numpy's nanmedian).
.nm_dw_nan_median <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (length(x) == 0L) return(NaN)
  stats::median(x)
}

# Zero-mean, unit-variance block-correlated Gaussian noise, (n_rows, n_cols):
# each block of `block_length` rows shares a persistent shock (80% of the
# variance) plus an independent per-row innovation (20%). This mirrors the
# Python `_block_correlated_normal` and drives the meteorological-uncertainty
# draws, where it represents weather regimes that persist for several periods.
.nm_dw_block_correlated_normal <- function(n_rows, n_cols, block_length) {
  if (block_length <= 1 || n_rows <= 1) {
    return(matrix(stats::rnorm(n_rows * n_cols), nrow = n_rows, ncol = n_cols))
  }
  block_len <- min(as.integer(block_length), n_rows)
  out <- matrix(0, nrow = n_rows, ncol = n_cols)
  pos <- 1L
  while (pos <= n_rows) {
    end <- min(n_rows, pos + block_len - 1L)
    n_blk <- end - pos + 1L
    z_blk <- matrix(stats::rnorm(n_cols), nrow = 1L, ncol = n_cols)
    z_row <- matrix(stats::rnorm(n_blk * n_cols), nrow = n_blk, ncol = n_cols)
    out[pos:end, ] <- sqrt(0.8) * z_blk[rep(1L, n_blk), , drop = FALSE] +
      sqrt(0.2) * z_row
    pos <- end + 1L
  }
  out
}

# Call `fn` with the arguments it actually accepts (unless it has `...`), so a
# first-stage normaliser of a sibling cluster can be driven by the same list.
.nm_dw_call_filtered <- function(fn, args) {
  fml <- names(formals(fn))
  if ("..." %in% fml) return(do.call(fn, args))
  do.call(fn, args[intersect(names(args), fml)])
}

# The per-timestamp normalised frame from a stage-1 result: a plain data
# frame, or the `normalised` element of a classed result list.
.nm_dw_normalised_frame <- function(x) {
  if (is.data.frame(x)) return(as.data.frame(x))
  if (is.list(x) && !is.null(x$normalised)) return(as.data.frame(x$normalised))
  stop("Stage-1 normalisation did not return a data frame with `normalised`.", call. = FALSE)
}

# One date per input timestamp (the R SCM backends run on Date): finite values
# are averaged per date, which keeps daily input untouched and collapses
# sub-daily input to the backend's own resolution.
.nm_dw_by_date <- function(dates, values) {
  d <- as.Date(dates)
  keep <- !is.na(d)
  if (!any(keep)) return(list(date = as.Date(character(0)), value = numeric(0)))
  agg <- tapply(as.numeric(values)[keep], d[keep], function(z) {
    z <- z[is.finite(z)]
    if (length(z) == 0L) NA_real_ else mean(z)
  })
  list(date = as.Date(names(agg)), value = as.numeric(agg))
}

# Parse a date column while keeping sub-daily resolution, as Python's
# `pd.to_datetime` does. Date and date-only character input stay Date, so a
# daily panel keeps the exact type and behaviour it had; anything carrying a
# clock time becomes POSIXct (UTC, matching `as.Date`'s default timezone).
.nm_dw_parse_timeline <- function(x) {
  if (inherits(x, "POSIXct") || inherits(x, "Date")) return(x)
  if (is.numeric(x)) return(as.Date(x, origin = "1970-01-01"))
  chr <- as.character(x)
  if (any(grepl("[0-9]{1,2}:[0-9]{2}", chr), na.rm = TRUE)) {
    # R's default formats take a space between date and time, not ISO's `T`.
    chr <- sub("^([0-9]{4}-[0-9]{2}-[0-9]{2})T", "\\1 ", chr)
    return(as.POSIXct(chr, tz = "UTC"))
  }
  as.Date(chr)
}

# Class-independent key for aligning a timeline: Date and POSIXct do not match
# or compare cleanly across classes, but a date and midnight of the same day
# share one key here.
.nm_dw_time_key <- function(x) {
  if (inherits(x, "POSIXct")) {
    format(x, "%Y-%m-%d %H:%M:%S")
  } else {
    paste(as.character(as.Date(x)), "00:00:00")
  }
}

# Wide timestamp-by-unit outcome panel, averaging duplicate rows at the same
# timestamp (Python's `pivot_table(aggfunc = "mean")`). Unlike `.pivot_panel`,
# which is last-row-wins once its dates are coerced with `as.Date`, this keeps
# every distinct timestamp, so a sub-daily panel is not collapsed to one row
# per unit and day.
.nm_dw_wide_panel <- function(df, date_col, unit_col, outcome_col) {
  dates <- sort(unique(df[[date_col]]))
  units <- sort(unique(df[[unit_col]]))
  mat <- matrix(NA_real_, nrow = length(dates), ncol = length(units),
    dimnames = list(as.character(dates), units))
  r_idx <- match(df[[date_col]], dates)
  c_idx <- match(df[[unit_col]], units)
  vals <- suppressWarnings(as.numeric(df[[outcome_col]]))
  keep <- !is.na(r_idx) & !is.na(c_idx)
  if (any(keep)) {
    # Column-major cell ids, as R's linear matrix indexing.
    cell <- (c_idx[keep] - 1L) * length(dates) + r_idx[keep]
    vals <- vals[keep]
    finite <- is.finite(vals)
    sums <- rowsum(ifelse(finite, vals, 0), cell, reorder = TRUE)
    counts <- rowsum(as.numeric(finite), cell, reorder = TRUE)
    means <- ifelse(counts > 0, sums / counts, NA_real_)
    mat[as.integer(rownames(sums))] <- as.numeric(means)
  }
  list(dates = dates, units = units, mat = mat)
}

# Run one SCM backend and recover its donor weights when the backend exposes
# them. Mirrors the Python `_fit_scm_with_weights`: the variants return a list
# with `synthetic` and (usually) `weights`; the generic dispatcher returns the
# synthetic table alone.
.nm_dw_fit_scm_with_weights <- function(df_panel, date_col, unit_col, outcome_col,
                                         treated_unit, cutoff_str, donors,
                                         scm_backend, scm_kwargs) {
  backend_l <- tolower(if (is.null(scm_backend) || !nzchar(scm_backend)) "ascm" else scm_backend)
  base_args <- list(
    df = df_panel, date_col = date_col, unit_col = unit_col,
    outcome_col = outcome_col, treated_unit = treated_unit,
    cutoff_date = cutoff_str, donors = donors
  )
  quiet <- function(extra) {
    if (is.null(extra$verbose)) extra$verbose <- FALSE
    extra
  }
  call_variant <- function(fn, extra = scm_kwargs) {
    do.call(fn, c(base_args, extra))
  }

  if (backend_l == "ascm") {
    res <- call_variant(nm_scm_ascm)
    return(list(
      synthetic = res$synthetic, weights = res$weights,
      ridge_lambda = res$ridge_lambda
    ))
  }
  if (backend_l == "sdid") {
    res <- call_variant(nm_sdid)
    return(list(synthetic = res$synthetic, weights = res$weights, ridge_lambda = NULL))
  }
  if (backend_l == "scm") {
    res <- call_variant(nm_scm, quiet(scm_kwargs))
    return(list(synthetic = res$synthetic, weights = res$weights, ridge_lambda = NULL))
  }
  if (backend_l %in% c("abadie", "did", "mcnnm", "robust")) {
    fn <- switch(backend_l,
      abadie = nm_scm_abadie,
      did = nm_did_baseline,
      mcnnm = nm_scm_mcnnm,
      robust = nm_scm_robust
    )
    extra <- if (backend_l == "robust") quiet(scm_kwargs) else scm_kwargs
    res <- call_variant(fn, extra)
    return(list(synthetic = res$synthetic, weights = res$weights, ridge_lambda = NULL))
  }

  syn_df <- do.call(nm_run_scm, c(
    base_args, list(scm_backend = backend_l), quiet(scm_kwargs)
  ))
  if (is.list(syn_df) && !is.data.frame(syn_df) && "synthetic" %in% names(syn_df)) {
    syn_df <- syn_df$synthetic
  }
  list(synthetic = syn_df, weights = NULL, ridge_lambda = NULL)
}

# Stage 1 for one unit: deweather it with the chosen method and return the
# normalised frame (carrying `mc_se` when the method reports it).
.nm_dw_normalise_unit <- function(df_u, method, outcome_col, cov_list, res_list,
                                  ml_backend, model_config, cutoff_days, n_splits,
                                  embargo, n_samples, log_transform, seed, n_cores,
                                  verbose, use_paired = TRUE,
                                  variables_resample = NULL) {
  paired_mode <- if (isTRUE(log_transform)) "log_ratio" else "additive"
  if (identical(method, "world_model") ||
      identical(tolower(as.character(ml_backend)[1L]), "world_model")) {
    if (!is.null(variables_resample)) {
      weather <- cov_list[cov_list %in% names(df_u) &
        !vapply(cov_list, .nm_is_time_feature, logical(1))]
      absent <- setdiff(res_list, names(df_u))
      if (length(absent) > 0L) {
        nm_error_config(sprintf(
          "`variables_resample` names %s, which `df` does not hold. The world model builds its calendar terms from the timestamps and does not resample them.",
          paste(absent, collapse = ", ")
        ))
      }
      held <- setdiff(weather, res_list)
      if (length(held) > 0L) {
        nm_error_config(sprintf(
          "`deweather_method = 'world_model'` resamples all of its meteorological predictors together, so %s cannot be held at their observed values.",
          paste(held, collapse = ", ")
        ))
      }
    }
    wm_met_cols <- res_list[res_list %in% names(df_u)]
    wm_cfg_args <- if (is.null(model_config)) {
      list()
    } else if (inherits(model_config, "nm_world_model_config")) {
      unclass(model_config)
    } else {
      as.list(model_config)
    }
    if (is.null(wm_cfg_args$seed)) wm_cfg_args$seed <- as.integer(seed)
    wm_cfg <- do.call(nm_world_model_config, wm_cfg_args)
    wm_fit <- nm_fit_world_model(
      df = df_u,
      target_cols = outcome_col,
      met_cols = wm_met_cols,
      config = wm_cfg
    )
    wm_norm <- nm_wm_normalise(
      model = wm_fit,
      df = df_u,
      paired = isTRUE(use_paired),
      method = "auto",
      seed = as.integer(seed)
    )
    return(nm_to_normet_frame(wm_norm, species = outcome_col))
  }
  if (method == "dml") {
    fn <- get0("nm_dml_normalise", mode = "function")
    if (is.null(fn)) {
      stop("`deweather_method = 'dml'` requires nm_dml_normalise().", call. = FALSE)
    }
    res <- .nm_dw_call_filtered(fn, list(
      df = df_u, target = outcome_col, covariates = cov_list,
      variables_resample = res_list, backend = ml_backend,
      model_config = model_config, cutoff_days = cutoff_days,
      n_splits = n_splits, embargo = embargo, paired = paired_mode,
      n_samples = n_samples, log_transform = log_transform,
      return_mc_se = TRUE, sampling = "balanced", seed = seed,
      n_cores = n_cores, verbose = verbose
    ))
    return(.nm_dw_normalised_frame(res))
  }
  if (method == "crossfit") {
    res <- .nm_dw_call_filtered(nm_crossfit_normalise, list(
      df = df_u, target = outcome_col, covariates = cov_list,
      variables_resample = res_list, backend = ml_backend,
      model_config = model_config, n_splits = n_splits, embargo = embargo,
      paired = paired_mode, n_samples = n_samples, log_transform = log_transform,
      return_mc_se = TRUE, sampling = "balanced", seed = seed,
      n_cores = n_cores, verbose = verbose
    ))
    return(.nm_dw_normalised_frame(res))
  }

  build <- nm_build_model(
    df = df_u, target = outcome_col, backend = ml_backend,
    covariates = cov_list, model_config = model_config, seed = seed,
    verbose = verbose, log_transform = log_transform
  )
  do.call(nm_normalise, list(
    df = build$df_prep, model = build$model, resample_vars = res_list,
    n_samples = n_samples, aggregate = TRUE, seed = seed, n_cores = n_cores,
    return_mc_se = TRUE, sampling = "balanced", paired = paired_mode,
    log_transform = log_transform, verbose = FALSE
  ))
}

#' Two-Stage Deweathered Synthetic Control
#'
#' \code{nm_deweathered_scm} answers a reviewer's first question about a
#' synthetic control: how much of the estimated effect's uncertainty is
#' weather noise in the first-stage deweathering, and how much is the matching
#' problem of the second stage? It deweathers every unit (treated and donors)
#' independently in Stage 1 while recording each unit's per-timestamp Monte
#' Carlo deweathering standard error \code{mc_se}, fits the selected SCM
#' backend on the deweathered panel in Stage 2, and propagates both sources
#' into \code{se_total = sqrt(se_met^2 + se_scm^2)} by the law of total
#' variance.
#'
#' The meteorological component perturbs the deweathered panel with
#' block-correlated Gaussian noise scaled by \code{mc_se} (persistent weather
#' regimes, not white noise) and re-evaluates the effect. For backends that
#' report donor weights it propagates linearly through the fixed weights; a
#' backend without a weight vector (for example ML-SCM) is refitted for every
#' draw. The matching component is a moving-block bootstrap of the pre-period
#' residuals of the fitted synthetic control, which preserves their serial
#' dependence. \code{met_variance_share} is the meteorological fraction of the
#' ATT's variance, bounded in \eqn{[0, 1]}.
#'
#' The SCM backends run on \code{Date}, so both stages work at daily
#' resolution: sub-daily timestamps are averaged to one row per unit and day
#' before the deweathered panel is fitted.
#'
#' @param df Long panel with one row per unit and timestamp, carrying at least
#'        the date, unit and outcome columns (and the meteorological
#'        covariates when \code{covariates} is NULL).
#' @param date_col Name of the date column (coercible to Date). Stage 1
#'        runs per unit on this timeline.
#' @param unit_col Name of the unit identifier column.
#' @param outcome_col Name of the outcome column.
#' @param treated_unit The treated unit identifier. Required.
#' @param cutoff_date The intervention cutoff (character or Date). Pre-period
#'        is strictly before it, post-period from it onward.
#' @param donors Optional character vector of donor units. If NULL, every
#'        non-treated unit in \code{df} is a donor.
#' @param covariates Optional character vector of model predictors. If NULL,
#'        every numeric non-time column other than the date, unit and outcome
#'        is used, plus the calendar helpers \code{day_julian}, \code{weekday}
#'        and \code{hour} (and \code{date_unix} for non-DML methods).
#' @param variables_resample Optional character vector of variables to
#'        marginalise over in Stage 1. Default: the non-time covariates.
#' @param deweather_method Stage-1 normaliser: \code{"dml"} (default),
#'        \code{"crossfit"}, \code{"standard"}, or \code{"world_model"} (exact
#'        separable world-model deweathering via \code{\link{nm_fit_world_model}}
#'        and \code{\link{nm_wm_normalise}}).
#' @param ml_backend Model backend for Stage 1 (\code{"lightgbm"} or
#'        \code{"h2o"}). Default \code{"lightgbm"}.
#' @param model_config Optional backend configuration list, forwarded to the
#'        stage-1 training.
#' @param scm_backend Stage-2 SCM backend, forwarded to
#'        \code{\link{nm_run_scm}} (default \code{"ascm"}).
#' @param scm_kwargs Optional named list of extra arguments for the SCM
#'        backend (for example \code{list(ridge_lambda = 1)}).
#' @param cutoff_days DML-only: days used to define the treatment window.
#'        Default 30.
#' @param n_splits Number of temporal blocks for the cross-fit / DML
#'        stage-1 fit. Default 5.
#' @param embargo Rows excluded on both sides of each block. Default 24.
#' @param n_samples Monte Carlo resamples per unit in Stage 1. Default 100.
#' @param log_transform Fit and normalise on the \code{log1p} scale. Default
#'        FALSE.
#' @param use_paired Use the anomaly-preserving \code{paired} series from the
#'        Stage-1 output (TRUE, default) rather than the level
#'        \code{normalised} series.
#' @param n_scm_draws Number of draws for both uncertainty components.
#'        Default 100 (at least 10 are used).
#' @param block_length Moving-block length for both the meteorological
#'        perturbation and the residual bootstrap. Default:
#'        \code{round(n_pre^(1/3))}.
#' @param confidence_level Confidence level for the normal-z intervals.
#'        Default 0.95.
#' @param seed Random seed. Stage 1 uses \code{seed + 31 * unit_index}; the
#'        uncertainty draws use \code{seed + 999}. Default 7654321.
#' @param n_cores Workers for Stage 1. Default NULL (the package default).
#' @param verbose Emit progress logs. Default FALSE.
#'
#' @return A list of class \code{nm_deweathered_scm_result} with:
#' \describe{
#'   \item{synthetic}{Data frame with \code{date}, \code{observed},
#'     \code{synthetic}, \code{effect}, \code{observed_raw}, \code{se_met},
#'     \code{se_scm}, \code{se_total}, \code{ci_low} and \code{ci_high}.}
#'   \item{deweathered_panel}{The long Stage-1 panel fed to the SCM.}
#'   \item{att, att_se_total, att_se_met, att_se_scm}{The post-period average
#'     effect and its total, meteorological and matching standard errors.}
#'   \item{att_ci_low, att_ci_high, att_p_value}{Normal-z interval and
#'     two-sided p-value for the ATT.}
#'   \item{met_variance_share}{Meteorological fraction of the ATT variance,
#'     in \eqn{[0, 1]}.}
#'   \item{confidence_level, scm_backend, deweather_method}{The settings
#'     used.}
#'   \item{unit_diagnostics}{One row per unit: role, observation count, mean
#'     observed and deweathered values, median \code{mc_se}, and
#'     \code{uncertainty_basis}.}
#' }
#'
#' @examples
#' \donttest{
#' if (requireNamespace("lightgbm", quietly = TRUE)) {
#'   res <- nm_deweathered_scm(
#'     scm, date_col = "date", unit_col = "code", outcome_col = "NO2_dw",
#'     treated_unit = "MY1", cutoff_date = "2019-04-01",
#'     donors = c("ABD", "AGRN", "BALM"),
#'     covariates = c("day_julian", "weekday"),
#'     variables_resample = "day_julian",
#'     deweather_method = "standard", n_samples = 5, n_scm_draws = 10,
#'     model_config = list(n_trials = 1, cv_folds = 2, nrounds = 10)
#'   )
#'   res$att
#' }
#' }
#'
#' @export
nm_deweathered_scm <- function(df, date_col = "date", unit_col = "ID",
                               outcome_col = "value", treated_unit = NULL,
                               cutoff_date = NULL, donors = NULL,
                               covariates = NULL, variables_resample = NULL,
                               deweather_method = "dml", ml_backend = "lightgbm",
                               model_config = NULL, scm_backend = "ascm",
                               scm_kwargs = NULL, cutoff_days = 30,
                               n_splits = 5, embargo = 24L, n_samples = 100,
                               log_transform = FALSE, use_paired = TRUE,
                               n_scm_draws = 100, block_length = NULL,
                               confidence_level = 0.95, seed = 7654321,
                               n_cores = NULL, verbose = FALSE) {
  if (is.null(treated_unit) || !nzchar(treated_unit)) {
    nm_error_config("`treated_unit` must be a non-empty string.")
  }
  if (!deweather_method %in% c("dml", "crossfit", "standard", "world_model")) {
    nm_error_config(sprintf(
      "`deweather_method` must be 'dml', 'crossfit', 'standard', or 'world_model', got '%s'.",
      deweather_method
    ))
  }
  use_world_model <- identical(deweather_method, "world_model") ||
    identical(tolower(as.character(ml_backend)[1L]), "world_model")
  if (!(confidence_level > 0 && confidence_level < 1)) {
    nm_error_config(sprintf(
      "`confidence_level` must lie in (0, 1), got %s.", confidence_level
    ))
  }
  for (req in c(date_col, unit_col, outcome_col)) {
    if (!req %in% names(df)) {
      nm_error_data(sprintf("Required column '%s' not found in `df`.", req))
    }
  }

  work <- as.data.frame(df)
  work[[date_col]] <- as.Date(work[[date_col]])
  work <- work[!is.na(work[[date_col]]), , drop = FALSE]
  work[[unit_col]] <- as.character(work[[unit_col]])
  treated_key <- as.character(treated_unit)

  all_units <- unique(work[[unit_col]])
  if (!treated_key %in% all_units) {
    nm_error_data(sprintf("Treated unit '%s' not found in `%s`.", treated_unit, unit_col))
  }
  donor_pool <- if (is.null(donors)) {
    all_units[all_units != treated_key]
  } else {
    donors_chr <- unique(as.character(donors))
    donors_chr[donors_chr != treated_key & donors_chr %in% all_units]
  }
  if (length(donor_pool) == 0L) {
    nm_error_data("No valid donor units available after excluding treated unit.")
  }

  cutoff_ts <- suppressWarnings(tryCatch(as.Date(cutoff_date),
    error = function(e) as.Date(NA)))
  if (length(cutoff_ts) != 1L || is.na(cutoff_ts)) {
    nm_error_config("`cutoff_date` must be a single date (or date string).")
  }
  cutoff_str <- format(cutoff_ts, "%Y-%m-%d")

  if (is.null(covariates)) {
    excluded <- c(date_col, unit_col, outcome_col, "set")
    met_inferred <- names(work)[vapply(work, function(col) {
      is.numeric(col)
    }, logical(1))]
    met_inferred <- setdiff(met_inferred, excluded)
    met_inferred <- met_inferred[!vapply(met_inferred, .nm_is_time_feature, logical(1))]
    cov_list <- c(met_inferred, "day_julian", "weekday", "hour")
    if (deweather_method != "dml") cov_list <- c(cov_list, "date_unix")
  } else {
    cov_list <- as.character(covariates)
  }
  res_list <- if (is.null(variables_resample)) {
    cov_list[!vapply(cov_list, .nm_is_time_feature, logical(1))]
  } else {
    as.character(variables_resample)
  }

  units_all <- c(treated_key, donor_pool)
  dew_frames <- list()
  se_by_unit <- list()
  raw_by_unit <- list()
  diag_rows <- list()

  for (u_idx in seq_along(units_all)) {
    unit <- units_all[[u_idx]]
    df_u <- work[work[[unit_col]] == unit, , drop = FALSE]
    # The stage-1 normalisers read a column named `date` and the target by name.
    df_u$date <- as.Date(df_u[[date_col]])
    unit_seed <- as.integer(seed) + 31L * (u_idx - 1L)

    res_u <- .nm_dw_normalise_unit(
      df_u = df_u, method = deweather_method, outcome_col = outcome_col,
      cov_list = cov_list, res_list = res_list, ml_backend = ml_backend,
      model_config = model_config, cutoff_days = cutoff_days,
      n_splits = n_splits, embargo = embargo, n_samples = n_samples,
      log_transform = log_transform, seed = unit_seed, n_cores = n_cores,
      verbose = verbose, use_paired = use_paired,
      variables_resample = variables_resample
    )

    est_col <- if (isTRUE(use_paired) && "paired" %in% names(res_u)) "paired" else "normalised"
    est_vals <- suppressWarnings(as.numeric(res_u[[est_col]]))
    obs_vals <- if ("observed" %in% names(res_u)) {
      suppressWarnings(as.numeric(res_u$observed))
    } else {
      rep(NA_real_, nrow(res_u))
    }
    mc_se_vals <- if ("mc_se" %in% names(res_u)) {
      suppressWarnings(as.numeric(res_u$mc_se))
    } else {
      rep(0, nrow(res_u))
    }
    mc_se_vals[!is.finite(mc_se_vals)] <- 0

    est_day <- .nm_dw_by_date(res_u$date, est_vals)
    obs_day <- .nm_dw_by_date(res_u$date, obs_vals)
    se_day <- .nm_dw_by_date(res_u$date, mc_se_vals)
    se_by_unit[[unit]] <- stats::setNames(se_day$value, as.character(se_day$date))
    raw_by_unit[[unit]] <- stats::setNames(obs_day$value, as.character(obs_day$date))
    dew_frames[[length(dew_frames) + 1L]] <- stats::setNames(
      data.frame(date = est_day$date, unit = unit, value = est_day$value,
        stringsAsFactors = FALSE),
      c(date_col, unit_col, outcome_col)
    )
    diag_rows[[length(diag_rows) + 1L]] <- data.frame(
      unit = unit,
      role = if (unit == treated_key) "treated" else "donor",
      n_obs = as.integer(sum(is.finite(est_vals))),
      mean_observed = .nm_dw_nan_mean(obs_vals),
      mean_deweathered = .nm_dw_nan_mean(est_vals),
      median_mc_se = .nm_dw_nan_median(mc_se_vals),
      uncertainty_basis = if (use_world_model) "world_model_exact" else "mc_weather_resampling",
      stringsAsFactors = FALSE
    )
  }
  df_dew <- do.call(rbind, dew_frames)
  rownames(df_dew) <- NULL

  scm_kw <- if (is.null(scm_kwargs)) list() else as.list(scm_kwargs)
  fit0 <- .nm_dw_fit_scm_with_weights(
    df_panel = df_dew, date_col = date_col, unit_col = unit_col,
    outcome_col = outcome_col, treated_unit = treated_key,
    cutoff_str = cutoff_str, donors = donor_pool,
    scm_backend = scm_backend, scm_kwargs = scm_kw
  )
  syn_df <- fit0$synthetic
  weights_s <- fit0$weights
  ridge_lam <- fit0$ridge_lambda

  idx_all <- as.Date(syn_df$date)
  n_t <- length(idx_all)
  pre_mask <- idx_all < cutoff_ts
  post_mask <- idx_all >= cutoff_ts

  pd2 <- .pivot_panel(
    df_dew, date_col, unit_col, outcome_col, treated_key, donor_pool
  )
  panel <- pd2$panel[match(idx_all, pd2$dates), , drop = FALSE]
  resolved_donors <- pd2$donors
  unit_list_p <- c(treated_key, resolved_donors)
  base_mat <- panel[, unit_list_p, drop = FALSE]
  storage.mode(base_mat) <- "double"
  se_mat <- matrix(0, nrow = n_t, ncol = length(unit_list_p),
    dimnames = list(NULL, unit_list_p))
  for (u in unit_list_p) {
    se_vec <- se_by_unit[[u]]
    se_mat[, u] <- unname(se_vec[match(as.character(idx_all), names(se_vec))])
  }
  se_mat[!is.finite(se_mat)] <- 0

  n_draws <- max(10L, as.integer(n_scm_draws))
  n_pre <- sum(pre_mask)
  blk_len <- if (is.null(block_length)) {
    max(1L, as.integer(round(max(n_pre, 1L)^(1 / 3))))
  } else {
    max(1L, as.integer(block_length))
  }
  set.seed(as.integer(seed) + 999L)

  # Stage-1 meteorological uncertainty into the Stage-2 effect.
  eff_met_draws <- matrix(NA_real_, nrow = n_draws, ncol = n_t)
  backend_l <- tolower(if (is.null(scm_backend) || !nzchar(scm_backend)) "ascm" else scm_backend)
  kw_prop <- scm_kw
  if (backend_l == "ascm" && !is.null(ridge_lam) && is.null(kw_prop$ridge_lambda)) {
    kw_prop$ridge_lambda <- as.numeric(ridge_lam)
  }
  linear_backends <- c("ascm", "scm", "sdid", "abadie")
  syn_base <- as.numeric(syn_df$synthetic)
  obs_base <- as.numeric(syn_df$observed)
  for (m in seq_len(n_draws)) {
    noise <- .nm_dw_block_correlated_normal(n_t, length(unit_list_p), blk_len) * se_mat
    if (!is.null(weights_s) && backend_l %in% linear_backends) {
      w_arr <- unname(weights_s[resolved_donors])
      w_arr[!is.finite(w_arr)] <- 0
      delta_treat <- noise[, 1L]
      delta_syn <- as.numeric(noise[, -1L, drop = FALSE] %*% w_arr)
      eff_met_draws[m, ] <- (obs_base + delta_treat) - (syn_base + delta_syn)
    } else {
      pert_mat <- base_mat + noise
      df_pert <- data.frame(
        date = rep(idx_all, times = length(unit_list_p)),
        unit = rep(unit_list_p, each = n_t),
        value = as.numeric(pert_mat),
        stringsAsFactors = FALSE
      )
      names(df_pert) <- c(date_col, unit_col, outcome_col)
      fit_m <- .nm_dw_fit_scm_with_weights(
        df_panel = df_pert, date_col = date_col, unit_col = unit_col,
        outcome_col = outcome_col, treated_unit = treated_key,
        cutoff_str = cutoff_str, donors = resolved_donors,
        scm_backend = scm_backend, scm_kwargs = kw_prop
      )
      eff_m <- fit_m$synthetic$effect[match(idx_all, as.Date(fit_m$synthetic$date))]
      eff_met_draws[m, ] <- as.numeric(eff_m)
    }
  }
  se_met <- apply(eff_met_draws, 2, .nm_dw_nan_sd)
  att_met_draws <- if (any(post_mask)) {
    apply(eff_met_draws[, post_mask, drop = FALSE], 1, .nm_dw_nan_mean)
  } else {
    rep(0, n_draws)
  }
  att_se_met <- if (n_draws >= 2L) .nm_dw_nan_sd(att_met_draws) else 0

  # Stage-2 matching variance: moving-block bootstrap of pre-period residuals.
  eff_arr <- as.numeric(syn_df$effect)
  pre_resid <- eff_arr[pre_mask]
  pre_resid <- pre_resid[is.finite(pre_resid)]
  if (length(pre_resid) >= 3L) {
    n_pre_r <- length(pre_resid)
    l_scm <- min(blk_len, n_pre_r)
    max_st <- max(1L, n_pre_r - l_scm + 1L)
    n_post <- sum(post_mask)
    n_blk_draw <- as.integer(ceiling(max(n_t, 1L) / l_scm))
    boot_pre <- matrix(NA_real_, nrow = n_draws, ncol = n_t)
    for (m in seq_len(n_draws)) {
      starts <- sample.int(max_st, n_blk_draw, replace = TRUE) - 1L
      # Each block's `l_scm` consecutive residuals stay together, block after
      # block, as numpy's concatenate of aranges builds them.
      seq_idx <- unlist(lapply(starts, function(s) s + seq_len(l_scm)))
      boot_pre[m, ] <- pre_resid[seq_idx[seq_len(n_t)]]
    }
    se_scm <- apply(boot_pre, 2, .nm_dw_nan_sd)
    att_se_scm <- if (n_post > 0L) {
      .nm_dw_nan_sd(apply(boot_pre[, post_mask, drop = FALSE], 1, .nm_dw_nan_mean))
    } else {
      0
    }
  } else {
    se_scm <- rep(0, n_t)
    att_se_scm <- 0
  }

  se_total <- sqrt(se_met^2 + se_scm^2)
  att <- if (any(post_mask)) .nm_dw_nan_mean(eff_arr[post_mask]) else NaN
  att_se_total <- sqrt(att_se_met^2 + att_se_scm^2)

  z_crit <- stats::qnorm(0.5 + 0.5 * as.numeric(confidence_level))
  ci_low <- eff_arr - z_crit * se_total
  ci_high <- eff_arr + z_crit * se_total
  att_ci_low <- if (is.finite(att)) att - z_crit * att_se_total else NaN
  att_ci_high <- if (is.finite(att)) att + z_crit * att_se_total else NaN
  att_p <- if (is.finite(att) && is.finite(att_se_total) && att_se_total > 1e-12) {
    2 * (1 - stats::pnorm(abs(att) / att_se_total))
  } else {
    NaN
  }

  var_tot <- att_se_total^2
  met_share <- if (is.finite(var_tot) && var_tot > 1e-15) {
    max(0, min(1, att_se_met^2 / var_tot))
  } else {
    0
  }

  out_syn <- as.data.frame(syn_df)
  obs_raw <- raw_by_unit[[treated_key]]
  out_syn$observed_raw <- unname(obs_raw[match(as.character(idx_all), names(obs_raw))])
  out_syn$se_met <- se_met
  out_syn$se_scm <- se_scm
  out_syn$se_total <- se_total
  out_syn$ci_low <- ci_low
  out_syn$ci_high <- ci_high

  structure(
    list(
      synthetic = out_syn,
      deweathered_panel = df_dew,
      att = as.numeric(att),
      att_se_total = as.numeric(att_se_total),
      att_se_met = as.numeric(att_se_met),
      att_se_scm = as.numeric(att_se_scm),
      att_ci_low = as.numeric(att_ci_low),
      att_ci_high = as.numeric(att_ci_high),
      att_p_value = as.numeric(att_p),
      met_variance_share = as.numeric(met_share),
      confidence_level = as.numeric(confidence_level),
      scm_backend = scm_backend,
      deweather_method = deweather_method,
      unit_diagnostics = do.call(rbind, diag_rows)
    ),
    class = "nm_deweathered_scm_result"
  )
}

#' Print a Deweathered SCM Result
#'
#' @param x An \code{nm_deweathered_scm_result}.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_deweathered_scm_result <- function(x, ...) {
  cat(sprintf(
    "deweathered SCM (%s deweathering, %s backend, %.0f%% CI)\n",
    x$deweather_method, x$scm_backend, 100 * x$confidence_level
  ))
  cat(sprintf(
    "  ATT %s (total SE %s = met %s + scm %s), %.0f%% CI [%s, %s], p %s\n",
    .nm_pt_g(x$att, 4), .nm_pt_g(x$att_se_total, 3),
    .nm_pt_g(x$att_se_met, 3), .nm_pt_g(x$att_se_scm, 3),
    100 * x$confidence_level,
    .nm_pt_g(x$att_ci_low, 4), .nm_pt_g(x$att_ci_high, 4),
    .nm_pt_g(x$att_p_value, 3)
  ))
  cat(sprintf(
    "  meteorological variance share %s | %d units, %d timestamps\n",
    .nm_pt_g(x$met_variance_share, 3), nrow(x$unit_diagnostics),
    nrow(x$synthetic)
  ))
  invisible(x)
}

# Exposure as a date-by-donor matrix from either a column name in `df` (mean
# over duplicate date/unit rows) or a wide data frame whose dates are a
# `date`-like column or the row names.
.nm_dw_exposure_matrix <- function(spillover_exposure, work, date_col, unit_col) {
  if (is.character(spillover_exposure) && length(spillover_exposure) == 1L) {
    if (!spillover_exposure %in% names(work)) {
      nm_error_data(sprintf(
        "spillover_exposure column '%s' not found in `df`.", spillover_exposure
      ))
    }
    exp_date <- work[[date_col]]
    exp_unit <- work[[unit_col]]
    exp_val <- suppressWarnings(as.numeric(work[[spillover_exposure]]))
    exp_units <- unique(exp_unit)
    exp_dates <- sort(unique(exp_date))
    mat <- matrix(NA_real_, nrow = length(exp_dates), ncol = length(exp_units),
      dimnames = list(as.character(exp_dates), exp_units))
    if (length(exp_val) > 0L) {
      agg <- stats::aggregate(exp_val, by = list(date = exp_date, unit = exp_unit),
        FUN = function(z) {
          z <- z[is.finite(z)]
          if (length(z) == 0L) NA_real_ else mean(z)
        })
      pos <- cbind(match(agg$date, exp_dates), match(agg$unit, exp_units))
      mat[pos] <- agg$x
    }
    return(list(dates = exp_dates, units = exp_units, mat = mat))
  }
  if (!is.data.frame(spillover_exposure)) {
    nm_error_config("`spillover_exposure` must be a data frame or column name string.")
  }
  exp_df <- as.data.frame(spillover_exposure)
  date_field <- intersect(c(date_col, "date"), names(exp_df))
  if (length(date_field) > 0L) {
    exp_dates <- .nm_dw_parse_timeline(exp_df[[date_field[[1L]]]])
    exp_df <- exp_df[, setdiff(names(exp_df), date_field), drop = FALSE]
  } else {
    exp_dates <- .nm_dw_parse_timeline(rownames(exp_df))
    if (all(is.na(exp_dates))) {
      nm_error_data("`spillover_exposure` has no date column and unparseable row names.")
    }
  }
  exp_units <- names(exp_df)
  mat <- as.matrix(exp_df)
  storage.mode(mat) <- "double"
  # Duplicate dates are averaged, as the long-column form is.
  if (anyDuplicated(exp_dates)) {
    agg <- stats::aggregate(mat, by = list(date = exp_dates), FUN = function(z) {
      z <- z[is.finite(z)]
      if (length(z) == 0L) NA_real_ else mean(z)
    })
    exp_dates <- agg$date
    mat <- as.matrix(agg[, setdiff(names(agg), "date"), drop = FALSE])
  }
  rownames(mat) <- as.character(exp_dates)
  list(dates = exp_dates, units = exp_units, mat = mat)
}

#' Transport-Adjusted Synthetic Control
#'
#' When untreated donor sites lie intermittently downwind of the treated zone,
#' a policy at the treated site spills over onto the donors during downwind
#' hours and biases a naive synthetic control toward zero. This estimator
#' identifies a scalar spillover coefficient \code{gamma} from the
#' post-period within-timestamp donor contrasts against the transport
#' exposure (the common regional shock cancels in the contrast), with a
#' Newey-West HAC standard error, and debiases the donor synthetic path only
#' after the cutoff:
#' \deqn{synthetic*(t) = synthetic(t) - gamma * sum_j w_j F_j(t) * 1[t >= cutoff].}
#'
#' The weights are the SCM backend's donor weights; when the backend reports
#' none (or unusable ones) the correction uses equal weights rather than
#' switching itself off. \code{spillover_bias = att_debiased - att_naive}
#' is negative when the naive control understates a negative effect (the
#' correction makes the ATT more negative), which is the bias it removes.
#'
#' The panel keeps its own timeline: sub-daily rows are distinct (duplicate
#' timestamps are averaged, as Python's \code{pivot_table} does), so
#' \code{gamma} is identified from within-timestamp donor contrasts against
#' the exposure at that timestamp, not from one row per day against a daily
#' mean exposure. A backend that keeps the panel's timeline (\code{abadie},
#' \code{did}, \code{mcnnm}, \code{robust}) reports its fitted counterfactual
#' at timestamp resolution, and that path is aligned back to the panel by
#' timestamp. The Date-based backends (\code{ascm} and the other daily ones)
#' report one row per day; their fitted daily counterfactual is carried onto
#' the original timestamps with the weighted within-day donor deviations
#' added, so a daily panel reproduces the backend's path exactly while a
#' sub-daily one is not collapsed for the correction.
#'
#' @param df Long panel with one row per unit and timestamp, carrying at least
#'        the date, unit and outcome columns.
#' @param date_col Name of the date column (coercible to Date, or a
#'        \code{POSIXct} / date-time string when the panel is sub-daily).
#' @param unit_col Name of the unit identifier column.
#' @param outcome_col Name of the outcome column.
#' @param treated_unit The treated unit identifier. Required.
#' @param cutoff_date The intervention cutoff (character or Date). Required.
#' @param donors Optional character vector of donor units. If NULL, every
#'        non-treated unit in \code{df} is a donor.
#' @param spillover_exposure Non-negative transport exposure from the treated
#'        zone: either the name of a column in \code{df} (long form, averaged
#'        over duplicate date/unit rows) or a wide data frame of donor
#'        columns with a \code{date}-like column or date row names.
#' @param scm_backend SCM backend used for the pre-period weighting,
#'        forwarded to \code{\link{nm_run_scm}} (default \code{"ascm"}).
#' @param scm_kwargs Optional named list of extra arguments for the SCM
#'        backend.
#'
#' @return A list of class \code{nm_transport_scm_result} with:
#' \describe{
#'   \item{synthetic}{Data frame with \code{date} at the panel's original
#'     timestamps, \code{observed}, \code{synthetic_naive}, \code{synthetic},
#'     \code{effect_naive}, \code{effect} and \code{spillover_adjustment}.}
#'   \item{gamma, gamma_se, gamma_p_value}{The spillover coefficient, its
#'     Newey-West HAC standard error and two-sided p-value.}
#'   \item{att_naive, att_debiased, spillover_bias}{The post-period average
#'     effect before and after the correction, and their difference.}
#'   \item{weights}{The donor weights used for the correction.}
#'   \item{scm_backend}{The backend used.}
#' }
#'
#' @examples
#' \donttest{
#' donors <- c("ABD", "AGRN", "BALM")
#' exposure <- data.frame(
#'   date = sort(unique(scm$date)), ABD = 0, AGRN = 0, BALM = 0
#' )
#' res <- nm_transport_adjusted_scm(
#'   scm, date_col = "date", unit_col = "code", outcome_col = "NO2_dw",
#'   treated_unit = "MY1", cutoff_date = "2019-04-01", donors = donors,
#'   spillover_exposure = exposure
#' )
#' res$gamma
#' }
#'
#' @export
nm_transport_adjusted_scm <- function(df, date_col = "date", unit_col = "ID",
                                      outcome_col = "value", treated_unit = NULL,
                                      cutoff_date = NULL, donors = NULL,
                                      spillover_exposure, scm_backend = "ascm",
                                      scm_kwargs = NULL) {
  if (is.null(treated_unit) || !nzchar(as.character(treated_unit))) {
    nm_error_config("`treated_unit` must be a non-empty string.")
  }
  for (req in c(date_col, unit_col, outcome_col)) {
    if (!req %in% names(df)) {
      nm_error_data(sprintf("Required column '%s' not found in `df`.", req))
    }
  }
  cutoff_ts <- suppressWarnings(tryCatch(as.Date(cutoff_date),
    error = function(e) as.Date(NA)))
  if (length(cutoff_ts) != 1L || is.na(cutoff_ts)) {
    nm_error_config("`cutoff_date` must be a single date (or date string).")
  }

  work <- as.data.frame(df)
  # Keep the panel's own timeline: sub-daily timestamps stay distinct so gamma
  # comes from within-timestamp donor contrasts, as in Python's `pd.to_datetime`
  # panel, rather than from the last row of each unit-day.
  work[[date_col]] <- .nm_dw_parse_timeline(work[[date_col]])
  work <- work[!is.na(work[[date_col]]), , drop = FALSE]
  work[[unit_col]] <- as.character(work[[unit_col]])
  treated_key <- as.character(treated_unit)
  cutoff_str <- format(cutoff_ts, "%Y-%m-%d")

  all_units <- sort(unique(work[[unit_col]]))
  if (!treated_key %in% all_units) {
    nm_error_data(sprintf("Treated unit '%s' not found in `%s`.", treated_unit, unit_col))
  }
  resolved_donors <- if (is.null(donors)) {
    all_units[all_units != treated_key]
  } else {
    donors_chr <- unique(as.character(donors))
    donors_chr[donors_chr != treated_key & donors_chr %in% all_units]
  }
  if (length(resolved_donors) == 0L) {
    nm_error_data("No valid donor units available after excluding treated unit.")
  }

  ts_panel <- .nm_dw_wide_panel(work, date_col, unit_col, outcome_col)
  dates <- ts_panel$dates

  expo <- .nm_dw_exposure_matrix(spillover_exposure, work, date_col, unit_col)
  exp_pos <- match(.nm_dw_time_key(dates), .nm_dw_time_key(expo$dates))
  exp_aligned <- matrix(0, nrow = length(dates), ncol = length(resolved_donors),
    dimnames = list(NULL, resolved_donors))
  for (d_u in resolved_donors) {
    if (!d_u %in% expo$units) next
    col <- expo$mat[, match(d_u, expo$units)]
    # Preserve NA exposures during gamma estimation; zero-fill only when
    # subtracting spillover_adjustment below.
    exp_aligned[, d_u] <- col[exp_pos]
  }

  scm_kw <- if (is.null(scm_kwargs)) list() else as.list(scm_kwargs)
  fit_naive <- .nm_dw_fit_scm_with_weights(
    df_panel = work, date_col = date_col, unit_col = unit_col,
    outcome_col = outcome_col, treated_unit = treated_key,
    cutoff_str = cutoff_str, donors = resolved_donors,
    scm_backend = scm_backend, scm_kwargs = scm_kw
  )
  syn_naive <- fit_naive$synthetic
  weights_s <- fit_naive$weights
  if (is.null(weights_s)) {
    weights_s <- stats::setNames(
      rep(1 / length(resolved_donors), length(resolved_donors)), resolved_donors
    )
  }
  w_vec <- unname(weights_s[resolved_donors])
  # Missing or unusable weights mean "no donor weighting information": fall
  # back to the equal-weight control the backend implies, and report the
  # weights actually used rather than the backend's NaNs.
  if (length(w_vec) == 0L || any(!is.finite(w_vec)) || sum(w_vec, na.rm = TRUE) <= 0) {
    w_vec <- rep(1 / length(resolved_donors), length(resolved_donors))
    weights_s <- stats::setNames(w_vec, resolved_donors)
  }

  cutoff_cmp <- cutoff_ts
  if (inherits(dates, "POSIXct")) {
    tz <- attr(dates, "tzone")
    if (is.null(tz) || !nzchar(tz[[1L]])) tz <- "UTC"
    cutoff_cmp <- as.POSIXct(cutoff_ts, tz = tz)
  }
  pre_mask <- dates < cutoff_cmp
  post_mask <- dates >= cutoff_cmp
  if (!any(pre_mask) || !any(post_mask)) {
    nm_error_data("Panel must contain both pre- and post-cutoff timestamps.")
  }

  Y_donors <- ts_panel$mat[, resolved_donors, drop = FALSE]
  storage.mode(Y_donors) <- "double"
  F_donors <- exp_aligned[, resolved_donors, drop = FALSE]
  storage.mode(F_donors) <- "double"
  pre_means <- colMeans(Y_donors[pre_mask, , drop = FALSE], na.rm = TRUE)
  dY_post <- Y_donors[post_mask, , drop = FALSE] -
    matrix(pre_means, nrow = sum(post_mask), ncol = length(resolved_donors),
      byrow = TRUE)
  F_post <- F_donors[post_mask, , drop = FALSE]

  # Within-timestamp demeaning over the donors that report removes the common
  # regional shock; both variables are centred over the same donor set and the
  # same finite mask, so a missing outcome cannot shift gamma.
  if (length(resolved_donors) >= 2L) {
    valid <- is.finite(dY_post) & is.finite(F_post)
    n_valid <- pmax(rowSums(valid), 1L)
    dY_mean <- rowSums(ifelse(valid, dY_post, 0)) / n_valid
    F_mean <- rowSums(ifelse(valid, F_post, 0)) / n_valid
    dY_w <- ifelse(valid, dY_post - dY_mean, NA_real_)
    F_w <- ifelse(valid, F_post - F_mean, NA_real_)
  } else {
    dY_w <- dY_post
    F_w <- F_post
  }

  fin <- is.finite(dY_w) & is.finite(F_w)
  f_flat <- F_w[fin]
  y_flat <- dY_w[fin]
  denom <- sum(f_flat * f_flat)
  if (is.finite(denom) && denom > 1e-12) {
    gamma <- sum(f_flat * y_flat) / denom
    resid_mat <- ifelse(fin, dY_w - gamma * F_w, 0)
    t_scores <- rowSums(ifelse(fin, F_w * resid_mat, 0))
    t_denom <- rowSums(ifelse(fin, F_w^2, 0))
    ok_t <- t_denom > 1e-12
    if (sum(ok_t) >= 3L) {
      mean_denom <- mean(t_denom[ok_t])
      psi <- t_scores[ok_t] / max(mean_denom, 1e-12)
      gamma_se <- .nm_newey_west_se_mean(psi)$se
      gamma_p <- 2 * (1 - stats::pnorm(abs(gamma) / max(gamma_se, 1e-12)))
    } else {
      gamma_se <- NaN
      gamma_p <- NaN
    }
  } else {
    gamma <- 0
    gamma_se <- NaN
    gamma_p <- NaN
  }

  # Naive counterfactual at the panel's original timestamps. A backend that
  # keeps the panel's timeline (abadie/did/mcnnm/robust on a sub-daily panel)
  # fits at timestamp resolution and reports its own path there; align that
  # path to the panel by the timestamp key. The Date-based backends (ascm and
  # the other daily ones) fit and report one row per day; carry their fitted
  # daily level onto each timestamp by adding that timestamp's weighted
  # deviation from its day's donor levels. A daily panel adds nothing, so its
  # path is exactly the backend's, while a sub-daily one keeps its hours
  # instead of collapsing to the first row of each day.
  obs_arr <- as.numeric(ts_panel$mat[, treated_key])
  syn_key <- .nm_dw_time_key(syn_naive$date)
  panel_key <- .nm_dw_time_key(dates)
  syn_at_timestamps <- inherits(syn_naive$date, "POSIXct") &&
    !anyDuplicated(syn_key) &&
    all(panel_key %in% syn_key) &&
    length(syn_key) > length(unique(.nm_dw_time_key(as.Date(syn_naive$date))))
  if (syn_at_timestamps) {
    syn_naive_ts <- as.numeric(syn_naive$synthetic)[match(panel_key, syn_key)]
  } else {
    work_day <- work
    work_day[[date_col]] <- as.Date(work[[date_col]])
    pd_day <- .pivot_panel(
      work_day, date_col, unit_col, outcome_col, treated_key, resolved_donors
    )
    idx_syn <- as.Date(syn_naive$date)
    day_pos <- match(idx_syn, pd_day$dates)
    panel_day <- pd_day$panel[day_pos, resolved_donors, drop = FALSE]
    storage.mode(panel_day) <- "double"
    syn_day <- as.numeric(syn_naive$synthetic)
    offset_day <- syn_day - as.numeric(panel_day %*% w_vec)
    date_day <- match(as.Date(dates), pd_day$dates)
    syn_naive_ts <- offset_day[date_day] +
      as.numeric(ts_panel$mat[, resolved_donors, drop = FALSE] %*% w_vec)
  }
  is_post_syn <- as.numeric(post_mask)
  exp_for_spill <- exp_aligned
  exp_for_spill[!is.finite(exp_for_spill)] <- 0
  spillover_component <- as.numeric(exp_for_spill %*% w_vec) * gamma * is_post_syn
  syn_debiased <- syn_naive_ts - spillover_component
  eff_naive <- obs_arr - syn_naive_ts
  eff_debiased <- obs_arr - syn_debiased

  att_naive <- .nm_dw_nan_mean(eff_naive[post_mask])
  att_debiased <- .nm_dw_nan_mean(eff_debiased[post_mask])

  out_df <- data.frame(
    date = dates,
    observed = obs_arr,
    synthetic_naive = syn_naive_ts,
    synthetic = syn_debiased,
    effect_naive = eff_naive,
    effect = eff_debiased,
    spillover_adjustment = spillover_component,
    stringsAsFactors = FALSE
  )

  structure(
    list(
      synthetic = out_df,
      gamma = as.numeric(gamma),
      gamma_se = as.numeric(gamma_se),
      gamma_p_value = as.numeric(gamma_p),
      att_naive = as.numeric(att_naive),
      att_debiased = as.numeric(att_debiased),
      spillover_bias = as.numeric(att_debiased - att_naive),
      weights = weights_s,
      scm_backend = scm_backend
    ),
    class = "nm_transport_scm_result"
  )
}

#' Print a Transport-Adjusted SCM Result
#'
#' @param x An \code{nm_transport_scm_result}.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_transport_scm_result <- function(x, ...) {
  cat(sprintf(
    "transport-adjusted SCM (%s backend): spillover gamma %s (HAC SE %s, p %s)\n",
    x$scm_backend, .nm_pt_g(x$gamma, 4), .nm_pt_g(x$gamma_se, 3),
    .nm_pt_g(x$gamma_p_value, 3)
  ))
  cat(sprintf(
    "  ATT naive %s -> debiased %s (spillover bias %s) | %d timestamps, %d donors\n",
    .nm_pt_g(x$att_naive, 4), .nm_pt_g(x$att_debiased, 4),
    .nm_pt_g(x$spillover_bias, 4), nrow(x$synthetic), length(x$weights)
  ))
  invisible(x)
}
