#' Perform All Steps for Meteorological Normalisation
#'
#' @description
#' `nm_do_all` is a high-level convenience pipeline that:
#' \enumerate{
#'   \item Initializes the computing cluster (H2O) with specific resources.
#'   \item Prepares the data and trains a model (`nm_build_model`).
#'   \item Runs the normalisation process (`nm_normalise`).
#' }
#'
#' @param df The raw input data frame.
#' @param target The target variable name as a string (default 'value').
#' @param backend The modelling backend to use for training: 'lightgbm' (default) or 'h2o'.
#' @param covariates The names of the features used for **training**.
#' @param resample_vars Character vector of variables to resample (shuffle) during normalisation.
#'        If NULL, defaults to all covariates except time variables.
#' @param resample_df External resampling pool. If NULL, `df` is used as the source pool.
#' @param n_samples Number of resampling iterations for normalisation.
#' @param aggregate Logical. If TRUE, returns aggregated means; if FALSE, returns raw rows.
#' @param seed A random seed for reproducibility.
#' @param split_method Method for splitting data for model training (e.g., 'random').
#' @param train_fraction Proportion of data used for training (default 0.75).
#' @param model_config A list of configuration parameters passed to the model training function.
#' @param n_cores Number of CPU cores to use for **H2O cluster initialization**.
#' @param max_mem_size Maximum memory for H2O (e.g., "16G"). If NULL, auto-detected.
#' @param memory_save Logical. If TRUE, enables memory-efficient processing (batching/GC).
#' @param verbose Logical. Should the function print progress messages?
#' @param log_transform Logical. If TRUE (default FALSE), fit on \code{log1p(value)}:
#'        the model trains on the log scale, the de-weathering runs on that scale, and
#'        every result column (observed, normalised, quantiles) is back-transformed
#'        through \code{expm1}, so the output is in the original units and non-negative
#'        by construction. The \code{df_prep} returned is the frame the model was trained
#'        on (the log1p target). See \code{\link{nm_log1p_target}}.
#' @param impute Predictor imputation strategy passed to
#'        \code{\link{nm_prepare_data}}: \code{"median"} (default),
#'        \code{"train_median"}, \code{"time_interp"} or \code{"none"}.
#' @param max_gap Maximum interior gap length filled by \code{"time_interp"}.
#'        Default 6.
#' @param embargo Rows purged around contiguous testing blocks in the
#'        ordinary split. \code{NULL} (default) means 0 there and 24 for
#'        cross-fitting.
#' @param cross_fit Logical. If TRUE, run temporally blocked, embargoed
#'        out-of-fold normalisation via \code{\link{nm_crossfit_normalise}}
#'        and return its result as \code{model} (class
#'        \code{"nm_crossfit_result"}) alongside the normalised frame.
#'        Default FALSE.
#' @param cv_folds Number of contiguous blocks for \code{cross_fit = TRUE}.
#'        Default 5.
#' @param back_transform Passed to \code{\link{nm_normalise}}:
#'        \code{"geometric"} (default), \code{"arithmetic"} or \code{"smearing"}.
#' @param smearing_factor Optional fixed Duan smearing factor for
#'        \code{back_transform = "smearing"}; computed from the training
#'        residuals when \code{NULL}.
#' @param paired Logical or \code{"additive"}/\code{"ratio"}/\code{"log_ratio"}.
#'        Also produce a paired anomaly-preserving series. Default FALSE.
#' @param paired_floor Near-zero denominator floor for \code{paired = "ratio"}.
#'        Default 1e-6.
#' @param return_quantiles Optional quantile levels (e.g. \code{c(0.1, 0.9)})
#'        to return per-timestamp uncertainty columns.
#' @param return_mc_se Logical. Return the Monte-Carlo standard error of the
#'        normalised mean. Default FALSE.
#' @param stratify_by Optional stratification key(s) for the resampling pool.
#' @param conditional_k Integer. Number of nearest-neighbour pool rows
#'        considered for conditional resampling.
#' @param conditional_on Named list of column/value filters applied to the
#'        resampling pool.
#' @param resample_pools Named list of external resampling pools, keyed by a
#'        pool column (see \code{\link{nm_normalise}}).
#' @param sampling Resampling scheme: \code{"iid"} (default),
#'        \code{"block"} or \code{"conditional"}.
#' @param block_hours Block length in hours for \code{sampling = "block"}.
#' @param cache_dir Character. Directory for on-disk result caching. If NULL (default),
#'        caching is disabled. When set, a hit on a matching cache key skips training
#'        and normalisation entirely.
#' @param normalise_method De-weathering engine: \code{"standard"} (default) or
#'        \code{"dml"} (dispatches to \code{\link{nm_dml_normalise}}).
#' @param dml_cutoff_days Low-pass smoothness cutoff in days forwarded to
#'        \code{\link{nm_dml_normalise}} when \code{normalise_method = "dml"}.
#'        Default 90.
#' @param dml_n_harmonics Optional number of slow cosine harmonics forwarded to
#'        \code{\link{nm_dml_normalise}} when \code{normalise_method = "dml"}.
#'        Default 2L.
#' @param method Integration method forwarded to \code{\link{nm_normalise}}:
#'        \code{"auto"} (default), \code{"fast"}, \code{"quantized"}, or
#'        \code{"mc"}.
#' @param n_strata Integer >= 2 (default 160L). Number of tail-refined weather
#'        strata for fast-track normalisation.
#' @param return_discretisation_band Logical. Default FALSE. When TRUE on the
#'        fast track, appends a per-date \code{discretisation_band} column.
#' @param ... Additional arguments passed to underlying functions (e.g.
#'        `output_dir`, and the normalise controls `block_mode` and
#'        `control_variates`; \code{block_mode = "markov"} needs
#'        \code{block_hours > 1}).
#'
#' @return A list containing:
#' \describe{
#'   \item{res}{The normalised data frame.}
#'   \item{model}{The trained model object.}
#'   \item{df_prep}{The prepared data frame used for training.}
#' }
#'
#' @examples
#' \donttest{
#' if (requireNamespace("lightgbm", quietly = TRUE)) {
#'   covariates <- c("ws", "wd", "temp", "RH", "blh", "ssrd")
#'   predictors <- c(covariates, "date_unix", "day_julian", "weekday", "hour")
#'   result <- nm_do_all(
#'     my1[1:150, c("date", "NO2", covariates)],
#'     target = "NO2", covariates = predictors,
#'     model_config = list(n_trials = 1, cv_folds = 2, nrounds = 15,
#'                          num_leaves_min = 5, num_leaves_max = 15),
#'     n_samples = 5, seed = 42, n_cores = 1, memory_save = FALSE, verbose = FALSE
#'   )
#'   names(result)
#'   head(result$res)
#' }
#' }
#'
#' @export
nm_do_all <- function(df = NULL, target = "value", backend = "lightgbm", covariates = NULL,
                      resample_vars = NULL, resample_df = NULL, n_samples = 300,
                      aggregate = TRUE, seed = 7654321,
                      split_method = "random", train_fraction = 0.75,
                      model_config = NULL, n_cores = NULL,
                      max_mem_size = NULL,
                      memory_save = TRUE, verbose = TRUE,
                      log_transform = FALSE,
                      impute = "median", max_gap = 6, embargo = NULL,
                      cross_fit = FALSE, cv_folds = 5,
                      back_transform = "geometric", smearing_factor = NULL,
                      paired = FALSE, paired_floor = 1e-6,
                      return_quantiles = NULL, return_mc_se = FALSE,
                      stratify_by = NULL, conditional_k = NULL,
                      conditional_on = NULL, resample_pools = NULL,
                      sampling = "iid", block_hours = NULL,
                      cache_dir = NULL,
                      normalise_method = "standard",
                      dml_cutoff_days = 90, dml_n_harmonics = 2L,
                      method = "auto", n_strata = 160L,
                      return_discretisation_band = FALSE, ...) {
  log <- nm_get_logger("workflow.do_all")
  start_time <- Sys.time()

  # `block_mode`/`control_variates` are normalise options passed through
  # `...`; reject invalid engine options before any model is trained.
  dots <- list(...)
  .nm_validate_markov_blocks(dots$block_mode, block_hours)
  if (!is.character(normalise_method) || length(normalise_method) != 1L ||
      is.na(normalise_method) || !normalise_method %in% c("standard", "dml")) {
    nm_error_config(sprintf(
      "`normalise_method` must be 'standard' or 'dml', got '%s'.",
      paste(as.character(normalise_method), collapse = ", ")
    ))
  }
  if (identical(normalise_method, "dml") && isTRUE(cross_fit)) {
    nm_error_config(
      "`normalise_method = 'dml'` runs its own blocked out-of-fold pass; set `cross_fit = FALSE`."
    )
  }
  method_spec <- .nm_validate_normalise_method(method, n_strata)
  method <- method_spec$method
  n_strata <- method_spec$n_strata
  return_discretisation_band <- isTRUE(return_discretisation_band)

  if (verbose) {
    log$info("Starting pipeline | backend=%s | target=%s | n_samples=%d", backend, target, n_samples)
  }

  # --- 0. Cache check ---
  cache_key <- NULL
  if (!is.null(cache_dir)) {
    pool_key <- if (!is.null(resample_pools)) {
      nm_config_hash(lapply(resample_pools, function(p) {
        nm_dataframe_hash(p, include_index = FALSE)
      }))
    } else {
      NULL
    }
    # `covariates`/`resample_vars` sorted for the same reason as in
    # nm_normalise(): the result depends on which variables are involved, not
    # on the order they are listed in. (nm_train_model() keeps the order now,
    # but its own cache key covers that.)
    extra_key <- list()
    mode_dots <- .nm_block_mode(dots$block_mode)
    if (!identical(mode_dots, "independent")) extra_key$block_mode <- mode_dots
    if (isTRUE(dots$control_variates)) extra_key$control_variates <- TRUE
    if (!identical(normalise_method, "standard")) {
      extra_key$normalise_method <- normalise_method
      extra_key$dml_cutoff_days <- as.numeric(dml_cutoff_days)
      extra_key$dml_n_harmonics <- dml_n_harmonics
    }
    if (!identical(method, "auto")) extra_key$method <- method
    if (!identical(n_strata, 160L)) extra_key$n_strata <- n_strata
    if (return_discretisation_band) extra_key$discretisation_band <- TRUE
    cache_key <- do.call(nm_config_hash, c(
      list(
        nm_dataframe_hash(df, include_index = FALSE),
        target, backend, sort(covariates), sort(resample_vars), n_samples,
        aggregate, seed, split_method, train_fraction, model_config, log_transform,
        impute, max_gap, embargo, cross_fit, cv_folds,
        back_transform, smearing_factor, paired, paired_floor,
        return_quantiles, return_mc_se, stratify_by, conditional_k,
        conditional_on, pool_key, sampling, block_hours
      ),
      if (length(extra_key)) list(extra_key)
    ))
    cached <- nm_cache_load(cache_dir, cache_key)
    if (!is.null(cached)) {
      if (verbose) log$info("Cache hit (%s). Returning cached result.", cache_key)
      return(cached)
    }
    if (verbose) log$info("Cache miss. Running pipeline...")
  }

  # --- 1. Initialize Backend ---
  if (backend == "h2o") {
    nm_init_h2o(n_cores = n_cores, max_mem_size = max_mem_size, verbose = verbose)
  }

  prep_embargo <- if (is.null(embargo)) 0L else as.integer(embargo)

  # --- 1a. Orthogonal partially linear Double-ML normalisation ---
  if (identical(normalise_method, "dml")) {
    paired_opt <- if (isFALSE(paired) || is.null(paired)) {
      if (isTRUE(log_transform)) "log_ratio" else "additive"
    } else {
      paired
    }
    dml_res <- nm_dml_normalise(
      df = df, target = target, covariates = covariates,
      variables_resample = resample_vars,
      backend = backend, model_config = model_config,
      cutoff_days = as.numeric(dml_cutoff_days),
      n_harmonics = dml_n_harmonics,
      n_splits = as.integer(cv_folds),
      embargo = if (is.null(embargo)) 24L else as.integer(embargo),
      paired = paired_opt, paired_floor = paired_floor,
      n_samples = n_samples, log_transform = log_transform,
      back_transform = back_transform,
      stratify_by = stratify_by, conditional_k = conditional_k,
      conditional_on = conditional_on, resample_pools = resample_pools,
      resample_df = resample_df, return_quantiles = return_quantiles,
      return_mc_se = return_mc_se, sampling = sampling,
      control_variates = isTRUE(dots$control_variates),
      block_hours = block_hours,
      block_mode = .nm_block_mode(dots$block_mode),
      seed = seed, n_cores = n_cores,
      memory_save = memory_save, cache_dir = cache_dir,
      impute = impute, max_gap = max_gap, verbose = verbose,
      method = method, n_strata = n_strata,
      return_discretisation_band = return_discretisation_band
    )
    df_prep_dml <- nm_prepare_data(
      df = df, target = target, covariates = covariates,
      split_method = split_method, train_fraction = train_fraction,
      seed = seed, embargo = prep_embargo,
      impute = impute, max_gap = max_gap, verbose = FALSE
    )
    if (isTRUE(log_transform)) df_prep_dml <- nm_log1p_target(df_prep_dml)
    if (verbose) {
      log$info("do_all finished (dml): %d timestamps", nrow(dml_res$normalised))
    }
    result <- list(
      res = as.data.frame(dml_res$normalised),
      model = dml_res,
      df_prep = df_prep_dml
    )
    if (!is.null(cache_dir) && !is.null(cache_key)) {
      nm_cache_save(cache_dir, cache_key, result)
      if (verbose) log$info("Result cached to '%s'.", cache_dir)
    }
    return(result)
  }

  # --- 1b. Cross-fitted, blocked out-of-fold normalisation ---
  if (isTRUE(cross_fit)) {
    paired_opt <- if (isFALSE(paired) || is.null(paired)) {
      if (isTRUE(log_transform)) "log_ratio" else "additive"
    } else {
      paired
    }
    cf_res <- nm_crossfit_normalise(
      df = df, target = target, covariates = covariates,
      variables_resample = resample_vars,
      backend = backend, model_config = model_config,
      n_splits = as.integer(cv_folds),
      embargo = if (is.null(embargo)) 24L else as.integer(embargo),
      paired = paired_opt, paired_floor = paired_floor,
      n_samples = n_samples, log_transform = log_transform,
      back_transform = back_transform,
      stratify_by = stratify_by, conditional_k = conditional_k,
      conditional_on = conditional_on, resample_pools = resample_pools,
      resample_df = resample_df, return_quantiles = return_quantiles,
      return_mc_se = return_mc_se, sampling = sampling,
      block_hours = block_hours,
      block_mode = .nm_block_mode(dots$block_mode),
      control_variates = isTRUE(dots$control_variates),
      seed = seed, n_cores = n_cores,
      memory_save = memory_save, cache_dir = cache_dir,
      impute = impute, max_gap = max_gap, verbose = verbose,
      method = method, n_strata = n_strata,
      return_discretisation_band = return_discretisation_band
    )
    df_prep_cf <- nm_prepare_data(
      df = df, target = target, covariates = covariates,
      split_method = "ts", train_fraction = 1.0, seed = seed,
      impute = impute, max_gap = max_gap, verbose = FALSE
    )
    if (isTRUE(log_transform)) df_prep_cf <- nm_log1p_target(df_prep_cf)
    result <- list(
      res = as.data.frame(cf_res$normalised),
      model = cf_res,
      df_prep = df_prep_cf
    )
    if (!is.null(cache_dir) && !is.null(cache_key)) {
      nm_cache_save(cache_dir, cache_key, result)
      if (verbose) log$info("Result cached to '%s'.", cache_dir)
    }
    return(result)
  }

  # --- 2) & 3) Prepare data and Train model ---
  # One preparation, not two: nm_build_model() handles nm_prepare_data() and
  # optional nm_log1p_target() in a single pass so the split, embargo and
  # imputation stay identical between the fitted and returned frames.
  build_results <- nm_build_model(
    df = df,
    target = target,
    backend = backend,
    covariates = covariates,
    split_method = split_method,
    train_fraction = train_fraction,
    model_config = model_config,
    seed = seed,
    verbose = verbose,
    impute = impute,
    max_gap = max_gap,
    embargo = prep_embargo,
    log_transform = isTRUE(log_transform),
    n_cores = n_cores
  )

  df_prep <- build_results$df_prep
  model <- build_results$model

  # --- 4) Normalise ---
  res <- nm_normalise(
    df = df_prep,
    model = model,
    resample_vars = resample_vars,
    resample_df = resample_df,
    n_samples = n_samples,
    aggregate = aggregate,
    seed = seed,
    memory_save = memory_save,
    verbose = verbose,
    log_transform = log_transform,
    back_transform = back_transform,
    smearing_factor = smearing_factor,
    paired = paired,
    paired_floor = paired_floor,
    return_quantiles = return_quantiles,
    return_mc_se = return_mc_se,
    stratify_by = stratify_by,
    conditional_k = conditional_k,
    conditional_on = conditional_on,
    resample_pools = resample_pools,
    sampling = sampling,
    block_hours = block_hours,
    method = method,
    n_strata = n_strata,
    return_discretisation_band = return_discretisation_band,
    ...
  )

  if (verbose) {
    duration <- difftime(Sys.time(), start_time, units = "secs")
    log$info("Pipeline finished in %.1f seconds.", as.numeric(duration))
  }

  result <- list(res = res, model = model, df_prep = df_prep)

  # --- 5) Write cache ---
  if (!is.null(cache_dir) && !is.null(cache_key)) {
    nm_cache_save(cache_dir, cache_key, result)
    if (verbose) log$info("Result cached to '%s'.", cache_dir)
  }

  return(result)
}



#' Perform Normalisation with Uncertainty Estimation (Ensemble)
#'
#' @description
#' `nm_do_all_unc` runs a robust uncertainty estimation pipeline by training multiple models
#' (Ensemble Learning) with different random seeds. It aggregates their predictions to provide
#' confidence intervals and a performance-weighted consensus prediction.
#'
#' @details
#' The function performs the following steps:
#' \enumerate{
#'   \item **Ensemble Training**: Trains `n_models` independent models using different random seeds.
#'   \item **Normalisation**: Each model produces its own weather-normalised trend.
#'   \item **Aggregation**: Calculates the Mean, Median, Standard Deviation, and Confidence Intervals (e.g., 95%) across all models.
#'   \item **Weighted Consensus**: Calculates a weighted average trend based on model performance (R2 or RMSE) on the test set.
#' }
#'
#' @param df The raw input data frame.
#' @param target The target variable name as a string (default 'value').
#' @param backend The modelling backend to use (default 'lightgbm', or 'h2o').
#' @param covariates Character vector of features used for **training**.
#' @param resample_vars Character vector of variables to resample during normalisation.
#' @param resample_df External resampling pool.
#' @param n_samples Number of resampling iterations per model for normalisation.
#' @param n_models Number of models to train for the ensemble (default 5).
#' @param memory_save Logical. If TRUE, enables aggressive memory management.
#' @param confidence_level The confidence level for uncertainty bands (default 0.95).
#' @param weighted_method Metric for model weighting: \code{"r2"} (default),
#'        \code{"rmse"}, \code{"inv_mse"} or \code{"uniform"}.
#' @param seed Base random seed for reproducibility.
#' @param split_method Method for splitting data (e.g., 'random').
#' @param train_fraction Proportion of data used for training (default 0.75).
#' @param model_config List of configuration parameters for `nm_build_model`.
#' @param n_cores Number of CPU cores to use for **H2O Initialization**.
#' @param max_mem_size Maximum memory for H2O (e.g., "16G"). If NULL, auto-detected.
#' @param verbose Logical. Print progress?
#' @param cleanup_every Integer. How often (in iterations) to clear H2O memory.
#' @param log_transform Logical. If TRUE (default FALSE), every ensemble member
#'        trains and de-weathering on \code{log1p(value)} as in \code{\link{nm_do_all}},
#'        and the ensemble's means and bounds are back in the original units. Each
#'        member's weighting statistics (the \code{mod_stats} table) are computed on
#'        the same log scale the member was fitted on.
#' @param impute,max_gap Preparation controls passed to
#'        \code{\link{nm_prepare_data}} (see \code{\link{nm_do_all}}).
#' @param embargo Rows purged around contiguous testing blocks; \code{NULL}
#'        (default) means 0 for the ordinary split and 24 for cross-fitting.
#' @param cross_fit,cv_folds Cross-fit controls accepted for symmetry with
#'        \code{\link{nm_do_all}}.
#' @param unc_method Ensemble strategy: \code{"legacy"} (default; repeat
#'        \code{\link{nm_do_all}} across seeds), \code{"block_bootstrap"}
#'        (circular moving-block bootstrap with out-of-bag metrics) or
#'        \code{"crossfit_ensemble"} (repeated blocked out-of-fold ensembles).
#' @param ci_method Confidence-interval method: \code{"quantile"} (default,
#'        empirical order statistics) or \code{"student_t"} (small-sample
#'        Student-t interval around the ensemble mean).
#' @param block_length Block length in rows for \code{unc_method =
#'        "block_bootstrap"}; \code{NULL} uses
#'        \code{max(24, min(168, n \%/\% 10))}.
#' @param back_transform,smearing_factor,paired,paired_floor,return_quantiles,return_mc_se,stratify_by,conditional_k,conditional_on,resample_pools,sampling,block_hours
#'        Normalisation controls forwarded to \code{\link{nm_normalise}} (see
#'        \code{\link{nm_do_all}}).
#' @param block_mode,control_variates Resampling controls forwarded to
#'        \code{\link{nm_normalise}}: the block join mode (\code{"independent"}
#'        or \code{"markov"}; the latter needs \code{block_hours > 1}) and the
#'        zero-mean control variate. The defaults keep existing results.
#' @param normalise_method,dml_cutoff_days,dml_n_harmonics,method,n_strata,return_discretisation_band
#'        Engine and fast-track integration controls forwarded to
#'        \code{\link{nm_do_all}}, \code{\link{nm_crossfit_normalise}}, or
#'        \code{\link{nm_normalise}} (see \code{\link{nm_do_all}}).
#'        \code{normalise_method = "dml"} is supported under
#'        \code{unc_method = "legacy"}.
#'
#' @return A list containing:
#' \describe{
#'   \item{res}{A data frame with the `observed`, `mean` normalised prediction, `weighted` prediction, and uncertainty bands (`lower_bound`, `upper_bound`).}
#'   \item{mod_stats}{A summary table of performance metrics (R2, RMSE) for all trained models.}
#' }
#'
#' @importFrom dplyr rename_with bind_cols bind_rows filter left_join
#' @importFrom progress progress_bar
#' @export
nm_do_all_unc <- function(df = NULL, target = "value", backend = "lightgbm", covariates = NULL,
                          resample_vars = NULL, resample_df = NULL, n_samples = 300, n_models = 5,
                          memory_save = TRUE, confidence_level = 0.95, weighted_method = "r2", seed = 7654321,
                          split_method = "random", train_fraction = 0.75, model_config = NULL,
                          n_cores = NULL, max_mem_size = NULL, verbose = TRUE, cleanup_every = 5,
                          log_transform = FALSE,
                          impute = "median", max_gap = 6, embargo = NULL,
                          cross_fit = FALSE, cv_folds = 5,
                          unc_method = "legacy", ci_method = "quantile",
                          block_length = NULL,
                          back_transform = "geometric", smearing_factor = NULL,
                          paired = FALSE, paired_floor = 1e-6,
                          return_quantiles = NULL, return_mc_se = FALSE,
                          stratify_by = NULL, conditional_k = NULL,
                          conditional_on = NULL, resample_pools = NULL,
                          sampling = "iid", block_hours = NULL,
                          block_mode = "independent", control_variates = FALSE,
                          normalise_method = "standard",
                          dml_cutoff_days = 90, dml_n_harmonics = 2L,
                          method = "auto", n_strata = 160L,
                          return_discretisation_band = FALSE) {

  log <- nm_get_logger("workflow.do_all_unc")

  block_mode <- .nm_block_mode(block_mode)
  .nm_validate_markov_blocks(block_mode, block_hours)
  control_variates <- isTRUE(control_variates)
  if (!is.character(normalise_method) || length(normalise_method) != 1L ||
      is.na(normalise_method) || !normalise_method %in% c("standard", "dml")) {
    nm_error_config(sprintf(
      "`normalise_method` must be 'standard' or 'dml', got '%s'.",
      paste(as.character(normalise_method), collapse = ", ")
    ))
  }
  method_spec <- .nm_validate_normalise_method(method, n_strata)
  method <- method_spec$method
  n_strata <- method_spec$n_strata
  return_discretisation_band <- isTRUE(return_discretisation_band)

  weighted_method <- tolower(as.character(weighted_method)[1])
  if (!weighted_method %in% c("r2", "rmse", "inv_mse", "uniform")) {
    stop("`weighted_method` must be 'r2', 'rmse', 'inv_mse', or 'uniform'.")
  }
  unc_mode <- tolower(as.character(unc_method)[1])
  if (!unc_mode %in% c("legacy", "block_bootstrap", "crossfit_ensemble")) {
    stop("`unc_method` must be 'legacy', 'block_bootstrap', or 'crossfit_ensemble'.")
  }
  if (identical(normalise_method, "dml") && !identical(unc_mode, "legacy")) {
    nm_error_config(
      "`normalise_method = 'dml'` is available through `unc_method = 'legacy'` (which repeats `nm_do_all`) only."
    )
  }
  ci_mode <- tolower(as.character(ci_method)[1])
  if (!ci_mode %in% c("quantile", "student_t")) {
    stop("`ci_method` must be 'quantile' or 'student_t'.")
  }
  if (!(confidence_level > 0 && confidence_level < 1)) {
    stop("`confidence_level` must be strictly between 0 and 1.")
  }

  set.seed(seed)
  seeds <- sample(1:1000000, n_models, replace = FALSE)
  prep_embargo <- if (is.null(embargo)) 0L else as.integer(embargo)
  series_col <- if (isTRUE(paired) ||
    (is.character(paired) && length(paired) == 1L && paired != "none")) {
    "paired"
  } else {
    "normalised"
  }

  if (backend == "h2o") {
    nm_require("h2o", hint = "install.packages('h2o')")
    h2o::h2o.no_progress()
    tryCatch(
      {
        nm_init_h2o(n_cores = n_cores, max_mem_size = max_mem_size, verbose = verbose)
      },
      error = function(e) stop("Failed to initialize H2O: ", e$message))
  }

  # Evaluate every argument a member uses here, before .run_one goes to a worker.
  # Called from the console or a script, `df = my1` is a promise on the global
  # environment, a promise travels to a PSOCK worker unevaluated, and the worker,
  # whose global environment is empty, fails with "object 'my1' not found" -- every
  # member did, and the ensemble stopped with "No outputs generated" (2026-11-13).
  # testthat never saw it: a test's environment is serialised with the closure,
  # the global one is not.
  force(df); force(target); force(backend); force(covariates); force(resample_vars)
  force(resample_df); force(n_samples); force(split_method); force(train_fraction)
  force(model_config); force(memory_save); force(log_transform)
  force(impute); force(max_gap); force(prep_embargo)
  force(back_transform); force(smearing_factor); force(paired); force(paired_floor)
  force(return_quantiles); force(return_mc_se); force(stratify_by)
  force(conditional_k); force(conditional_on); force(resample_pools)
  force(sampling); force(block_hours)
  force(cross_fit); force(cv_folds); force(embargo)
  force(normalise_method); force(dml_cutoff_days); force(dml_n_harmonics)
  force(method); force(n_strata); force(return_discretisation_band)

  series_list <- list()
  stats_list <- list()
  observed_ref <- NULL
  member_errors <- character()

  # Collect one member: its normalised series (named by seed) and metrics.
  add_member <- function(out_i, current_seed, stats_i = NULL) {
    pick <- series_col
    if (!pick %in% colnames(out_i) && "normalised" %in% colnames(out_i)) {
      pick <- "normalised"
    }
    if (!pick %in% colnames(out_i)) return(FALSE)
    if (is.null(observed_ref) && "observed" %in% colnames(out_i)) {
      observed_ref <<- out_i[, "observed", drop = FALSE]
    }
    series_list[[length(series_list) + 1L]] <<- stats::setNames(
      as.data.frame(out_i[, pick, drop = FALSE]),
      paste0("normalised_", current_seed)
    )
    if (!is.null(stats_i) && nrow(stats_i) > 0) {
      stats_list[[length(stats_list) + 1L]] <<- stats_i
    }
    TRUE
  }

  if (verbose) log$info("Starting ensemble run with %d models...", n_models)

  if (unc_mode == "block_bootstrap") {
    # Circular moving-block bootstrap over the full record: each replicate
    # resamples contiguous blocks (so serial correlation survives), refits on
    # the bootstrap sample, and evaluates on the out-of-bag rows with
    # leak-free per-bootstrap imputation. The weather draws share one seed
    # across replicates so model/data uncertainty is isolated.
    if (is.null(covariates) || length(covariates) == 0) {
      stop("covariates must be provided for `unc_method='block_bootstrap'`.")
    }
    df_base <- as.data.frame(nm_prepare_data(
      df = df, target = target, covariates = covariates, dropna = TRUE,
      split_method = "ts", train_fraction = 1.0, seed = seed,
      impute = "none", verbose = FALSE
    ))
    df_base$set <- NULL
    n <- nrow(df_base)
    b_len <- if (!is.null(block_length)) {
      as.integer(block_length)[1]
    } else {
      max(24L, min(168L, max(1L, n %/% 10L)))
    }
    b_len <- max(1L, min(b_len, n))
    cov_list <- as.character(covariates)

    for (i in seq_along(seeds)) {
      s <- as.integer(seeds[i])
      if (verbose) {
        log$info("do_all_unc [block_bootstrap]: member %d/%d (seed=%d)", i, n_models, s)
      }
      set.seed(s)
      n_blocks <- as.integer(ceiling(n / b_len))
      starts <- sample.int(n, n_blocks, replace = TRUE) - 1L
      boot_idx <- unlist(
        lapply(starts, function(st) ((st + seq_len(b_len) - 1L) %% n) + 1L),
        use.names = FALSE
      )
      boot_idx <- boot_idx[seq_len(n)]
      oob_mask <- rep(TRUE, n)
      oob_mask[unique(boot_idx)] <- FALSE

      df_boot_raw <- df_base[boot_idx, , drop = FALSE]
      df_boot_raw$set <- "training"
      df_eval_raw <- df_base
      df_eval_raw$set <- "testing"
      combined <- rbind(df_boot_raw, df_eval_raw)
      # The bootstrap sample is "training" and the out-of-bag rows
      # "testing", so the fill statistics come from the former; the
      # full-frame "median" strategy maps to the training-only one.
      imputed <- as.data.frame(nm_impute_values(
        combined, dropna = FALSE,
        strategy = if (identical(impute, "median")) "train_median" else impute,
        max_gap = max_gap
      ))
      df_boot_tr <- imputed[seq_len(n), , drop = FALSE]
      df_eval_i <- imputed[n + seq_len(n), , drop = FALSE]
      df_eval_i$set <- ifelse(oob_mask, "testing", "in_bag")
      if (isTRUE(log_transform)) {
        df_boot_tr <- nm_log1p_target(df_boot_tr)
        df_eval_i <- nm_log1p_target(df_eval_i)
      }

      model_i <- nm_train_model(
        df = df_boot_tr, target = "value", backend = backend,
        covariates = cov_list, model_config = model_config,
        seed = s, verbose = isTRUE(verbose) && i == 1L
      )
      out_i <- nm_normalise(
        df = df_eval_i, model = model_i,
        resample_vars = resample_vars, resample_df = resample_df,
        n_samples = n_samples, aggregate = TRUE, seed = seed,
        memory_save = memory_save, verbose = FALSE,
        log_transform = log_transform, back_transform = back_transform,
        smearing_factor = smearing_factor, paired = paired,
        paired_floor = paired_floor, return_quantiles = return_quantiles,
        return_mc_se = return_mc_se, stratify_by = stratify_by,
        conditional_k = conditional_k, conditional_on = conditional_on,
        resample_pools = resample_pools, sampling = sampling,
        block_hours = block_hours, control_variates = control_variates,
        block_mode = block_mode, method = method, n_strata = n_strata,
        return_discretisation_band = return_discretisation_band
      )
      if (!any(oob_mask)) df_eval_i$set <- "testing"
      stats_i <- tryCatch(
        .nm_stats_for_member(
          df_eval_i, model_i,
          log_transform = log_transform, back_transform = back_transform,
          smearing_factor = smearing_factor, seed_val = s
        ),
        error = function(e) {
          log$warn("Failed to compute OOB metrics for seed %d: %s", s, e$message)
          NULL
        }
      )
      if (!add_member(out_i, s, stats_i)) {
        log$warn("Model iteration %d missing a normalised series. Skipping.", i)
      }
    }

  } else if (unc_mode == "crossfit_ensemble") {
    # Repeated blocked out-of-fold normalisation: each replicate is one
    # full cross-fit at its own seed, and the pooled OOF metrics weight it.
    if (is.null(covariates) || length(covariates) == 0) {
      stop("covariates must be provided for `unc_method='crossfit_ensemble'`.")
    }
    paired_opt <- if (isFALSE(paired) || is.null(paired)) {
      if (isTRUE(log_transform)) "log_ratio" else "additive"
    } else {
      paired
    }
    for (i in seq_along(seeds)) {
      s <- as.integer(seeds[i])
      if (verbose) {
        log$info("do_all_unc [crossfit_ensemble]: member %d/%d (seed=%d)", i, n_models, s)
      }
      cf_i <- nm_crossfit_normalise(
        df = df, target = target, covariates = as.character(covariates),
        variables_resample = resample_vars, backend = backend,
        model_config = model_config, n_splits = as.integer(cv_folds),
        embargo = if (is.null(embargo)) 24L else as.integer(embargo),
        paired = paired_opt, paired_floor = paired_floor,
        n_samples = n_samples, log_transform = log_transform,
        back_transform = back_transform, stratify_by = stratify_by,
        conditional_k = conditional_k, conditional_on = conditional_on,
        resample_pools = resample_pools, resample_df = resample_df,
        return_quantiles = return_quantiles, return_mc_se = return_mc_se,
        sampling = sampling, block_hours = block_hours,
        control_variates = control_variates, block_mode = block_mode, seed = s,
        n_cores = n_cores, memory_save = memory_save,
        impute = impute, max_gap = max_gap,
        verbose = isTRUE(verbose) && i == 1L,
        method = method, n_strata = n_strata,
        return_discretisation_band = return_discretisation_band
      )
      stats_i <- NULL
      if (nrow(cf_i$oof_metrics) > 0) {
        stats_i <- as.data.frame(cf_i$oof_metrics)
        stats_i$set <- ifelse(
          as.character(stats_i$fold) == "all", "testing", as.character(stats_i$fold)
        )
        stats_i$seed <- s
      }
      if (!add_member(as.data.frame(cf_i$normalised), s, stats_i)) {
        log$warn("Model iteration %d missing a normalised series. Skipping.", i)
      }
    }

  } else {
    # Helper: run one nm_do_all iteration; on error, the error's message (to report)
    .run_one <- function(current_seed) {
      call_args <- list(
        df = df, target = target, backend = backend, covariates = covariates,
        resample_vars = resample_vars, split_method = split_method, train_fraction = train_fraction,
        model_config = model_config, n_samples = n_samples, seed = current_seed,
        n_cores = NULL, resample_df = resample_df,
        memory_save = memory_save, verbose = FALSE, aggregate = TRUE,
        log_transform = log_transform,
        impute = impute, max_gap = max_gap,
        embargo = if (isTRUE(cross_fit) || identical(normalise_method, "dml")) embargo else prep_embargo,
        back_transform = back_transform, smearing_factor = smearing_factor,
        paired = paired, paired_floor = paired_floor,
        return_quantiles = return_quantiles, return_mc_se = return_mc_se,
        stratify_by = stratify_by, conditional_k = conditional_k,
        conditional_on = conditional_on, resample_pools = resample_pools,
        sampling = sampling, block_hours = block_hours,
        control_variates = control_variates, block_mode = block_mode
      )
      if (isTRUE(cross_fit)) {
        call_args$cross_fit <- TRUE
        call_args$cv_folds <- cv_folds
      }
      if (!identical(normalise_method, "standard")) {
        call_args$normalise_method <- normalise_method
        call_args$dml_cutoff_days <- dml_cutoff_days
        call_args$dml_n_harmonics <- dml_n_harmonics
        call_args$cv_folds <- cv_folds
      }
      if (!identical(method, "auto")) call_args$method <- method
      if (!identical(n_strata, 160L)) call_args$n_strata <- n_strata
      if (return_discretisation_band) call_args$return_discretisation_band <- TRUE
      tryCatch(
        do.call(nm_do_all, call_args),
        error = function(e) structure(list(message = conditionMessage(e)),
                                      class = "nm_member_error")
      )
    }

    if (backend == "lightgbm") {
      # Each member is fully independent, so they run in separate R processes.
      # Not forked (parallel::mclapply): by now this process has used lightgbm's
      # OpenMP pool, and on Linux a forked child that enters libgomp again
      # deadlocks (seen in LGBM_DatasetCreateFromMat, CI run of 2026-11-06). A
      # PSOCK worker is a fresh process with its own pool, and works the same on
      # every platform. One member needs no worker at all.
      mc_cores <- .nm_resolve_cores(n_cores, n_tasks = n_models)
      if (verbose) log$info("lightgbm ensemble: running %d models in parallel (%d cores).", n_models, mc_cores)

      if (mc_cores <= 1L) {
        raw_results <- lapply(seeds, .run_one)
      } else {
        cl <- parallel::makeCluster(mc_cores)
        .nm_propagate_libpaths(cl)
        on.exit(parallel::stopCluster(cl), add = TRUE)
        raw_results <- parallel::parLapply(cl, seeds, .run_one)
      }

    } else {
      # H2O must be sequential: single shared cluster. Each member's R-side
      # resampling resolves its own worker count inside nm_normalise_h2o (capped
      # at 2 there), so no cluster is made here -- an idle one would start and
      # stop an R process on every ensemble call.
      if (verbose) log$info("H2O ensemble: running %d model(s) sequentially.", n_models)

      raw_results <- vector("list", n_models)
      pb_h2o <- if (verbose) progress::progress_bar$new(
        format = "  Ensemble Training [:bar] :percent | Model :current/:total | ETA: :eta",
        total = n_models, clear = FALSE, width = 80) else NULL

      for (i in seq_along(seeds)) {
        if (backend == "h2o" && !.nm_h2o_up()) {
          log$warn("H2O cluster down before model %d. Restarting...", i)
          try(nm_stop_h2o(quiet = TRUE), silent = TRUE)
          Sys.sleep(2)
          nm_init_h2o(n_cores = n_cores, max_mem_size = max_mem_size, verbose = FALSE)
        }
        raw_results[[i]] <- .run_one(seeds[i])
        if (!is.null(pb_h2o)) pb_h2o$tick()
        if (i %% cleanup_every == 0) { h2o::h2o.removeAll(); gc(verbose = FALSE) }
      }
      h2o::h2o.removeAll()
      gc(verbose = FALSE)
    }

    for (i in seq_along(seeds)) {
      current_seed <- seeds[i]
      res_i <- raw_results[[i]]

      if (inherits(res_i, "nm_member_error")) {
        log$warn("Model iteration %d (Seed %d) failed: %s", i, current_seed, res_i$message)
        member_errors <- c(member_errors, res_i$message)
        next
      }
      if (is.null(res_i) || is.null(res_i$res)) {
        log$warn("Model iteration %d (Seed %d) returned no results. Skipping.", i, current_seed)
        next
      }
      out_i <- res_i$res
      if (!"normalised" %in% colnames(out_i) && !series_col %in% colnames(out_i)) {
        log$warn("Model iteration %d missing 'normalised' column. Skipping.", i)
        next
      }
      stats_i <- tryCatch(
        if (inherits(res_i$model, c("nm_crossfit_result", "nm_dml_result"))) {
          if (nrow(res_i$model$oof_metrics) > 0) {
            st <- as.data.frame(res_i$model$oof_metrics)
            st$set <- ifelse(as.character(st$fold) == "all", "testing", as.character(st$fold))
            st$seed <- as.integer(current_seed)
            st
          } else {
            NULL
          }
        } else {
          .nm_stats_for_member(
            res_i$df_prep, res_i$model,
            log_transform = log_transform, back_transform = back_transform,
            smearing_factor = smearing_factor, seed_val = as.integer(current_seed)
          )
        },
        error = function(e) {
          log$warn("Failed to compute metrics: %s", e$message)
          NULL
        }
      )
      add_member(out_i, as.integer(current_seed), stats_i)
    }
  }

  series_list <- Filter(Negate(is.null), series_list)
  stats_list <- Filter(Negate(is.null), stats_list)

  if (length(series_list) == 0 || is.null(observed_ref)) {
    log$error("Ensemble failed: All %d models failed.", n_models)
    why <- if (length(member_errors) > 0) {
      paste0(" First error: ", member_errors[1])
    } else ""
    stop("Ensemble execution failed: No outputs generated.", why)
  }

  out <- cbind(observed_ref, dplyr::bind_cols(series_list))
  mod_stats <- if (length(stats_list) > 0) dplyr::bind_rows(stats_list) else data.frame()

  pred_cols <- grep("^normalised_", colnames(out), value = TRUE)
  P <- out[, pred_cols, drop = FALSE]

  out$mean   <- rowMeans(P, na.rm = TRUE)
  out$std    <- apply(P, 1, stats::sd, na.rm = TRUE)
  out$median <- apply(P, 1, stats::median, na.rm = TRUE)

  alpha <- (1.0 - confidence_level) / 2.0
  if (identical(ci_mode, "student_t")) {
    dof <- max(length(pred_cols) - 1L, 1L)
    t_crit <- stats::qt(1.0 - alpha, df = dof)
    lower <- out$mean - t_crit * out$std
    upper <- out$mean + t_crit * out$std
    if (isTRUE(log_transform)) lower <- pmax(lower, 0.0)
    out$lower_bound <- lower
    out$upper_bound <- upper
  } else {
    out$lower_bound <- apply(P, 1, stats::quantile, probs = alpha, na.rm = TRUE)
    out$upper_bound <- apply(P, 1, stats::quantile, probs = 1.0 - alpha, na.rm = TRUE)
  }

  # Performance-weighted consensus, keyed by seed so the weights line up with
  # the series columns even when a member failed.
  perf_rows <- lapply(stats_list, function(si) {
    data.frame(
      seed = as.integer(si$seed[1]),
      r2 = .nm_pick_metric(si, c("r2", "R2", "r_squared", "R2_score")),
      rmse = .nm_pick_metric(si, c("rmse", "RMSE", "root_mean_squared_error"))
    )
  })
  perf <- if (length(perf_rows) > 0) do.call(rbind, perf_rows) else {
    data.frame(seed = integer(0), r2 = numeric(0), rmse = numeric(0))
  }
  seeds_in_P <- suppressWarnings(as.integer(sub("^normalised_", "", pred_cols)))

  scores <- rep(0, length(pred_cols))
  if (identical(weighted_method, "uniform")) {
    scores[] <- 1
  } else if (nrow(perf) > 0) {
    idx <- match(seeds_in_P, perf$seed)
    for (j in seq_along(pred_cols)) {
      if (is.na(idx[j])) next
      if (identical(weighted_method, "r2")) {
        r2 <- perf$r2[idx[j]]
        if (is.finite(r2)) scores[j] <- max(r2, 0)
      } else {
        rm <- perf$rmse[idx[j]]
        if (is.finite(rm)) {
          scores[j] <- if (identical(weighted_method, "inv_mse")) {
            1.0 / (rm * rm + 1e-9)
          } else {
            1.0 / (rm + 1e-9)
          }
        }
      }
    }
  }

  if (length(pred_cols) == 0L) {
    w <- numeric(0)
  } else if (all(!is.finite(scores)) || all(scores <= 0)) {
    w <- rep(1.0 / length(pred_cols), length(pred_cols))
  } else {
    scores[!is.finite(scores) | scores <= 0] <- 0
    ssum <- sum(scores)
    w <- if (ssum > 0) scores / ssum else rep(1.0 / length(pred_cols), length(pred_cols))
  }

  if (ncol(P) > 0 && length(w) == ncol(P)) {
    out$weighted <- as.numeric(as.matrix(P) %*% w)
  } else {
    out$weighted <- out$mean
  }

  if (nrow(mod_stats) > 0 && "seed" %in% colnames(mod_stats)) {
    mod_stats$weight <- w[match(as.integer(mod_stats$seed), seeds_in_P)]
  }

  return(list(res = out, mod_stats = mod_stats))
}

# One member's metrics in the ensemble's mod_stats shape, on the original
# scale when the member was fitted on log1p(value).
.nm_stats_for_member <- function(df_eval, model, log_transform = FALSE,
                                 back_transform = "geometric",
                                 smearing_factor = NULL, seed_val) {
  stats_i <- nm_modStats(
    df = df_eval, model = model,
    log_transform = isTRUE(log_transform),
    back_transform = back_transform,
    smearing_factor = smearing_factor
  )
  if (is.data.frame(stats_i) && nrow(stats_i) > 0) {
    stats_i$seed <- as.integer(seed_val)
    return(stats_i)
  }
  NULL
}

# First value of the first candidate metric present (and finite); NA when none.
.nm_pick_metric <- function(df_in, names) {
  frame <- df_in
  if ("set" %in% colnames(frame)) {
    for (wanted in c("testing", "all")) {
      sel <- frame[frame$set == wanted, , drop = FALSE]
      if (nrow(sel) > 0) {
        frame <- sel
        break
      }
    }
  }
  for (nm_name in names) {
    if (nm_name %in% colnames(frame)) {
      return(as.numeric(frame[[nm_name]][1]))
    }
  }
  NA_real_
}
