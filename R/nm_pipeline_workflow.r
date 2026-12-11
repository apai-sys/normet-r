#' Create a Configuration for a Single Normalisation Run
#'
#' @param target The target variable name.
#' @param backend The modelling backend: 'lightgbm' (default) or 'h2o'.
#' @param covariates Character vector of feature names for training.
#' @param resample_vars Character vector of variables to resample.
#' @param split_method Method for splitting data.
#' @param train_fraction Proportion of data for training.
#' @param model_config List of model configuration parameters.
#' @param n_samples Number of samples for normalisation.
#' @param aggregate Logical flag to return aggregated results.
#' @param seed Random seed for reproducibility.
#' @param n_cores Number of CPU cores to use for H2O initialization.
#' @param max_mem_size Maximum memory for H2O (e.g., "16G").
#' @param memory_save Logical flag for memory-efficient normalisation.
#' @param verbose Should the function print progress messages?
#' @param resample_df External resampling pool.
#' @param log_transform,impute,max_gap,embargo,cross_fit,cv_folds,back_transform,smearing_factor,paired,paired_floor,return_quantiles,return_mc_se,stratify_by,conditional_k,conditional_on,resample_pools,sampling,block_hours,block_mode,control_variates,cache_dir,normalise_method,dml_cutoff_days,dml_n_harmonics,method,n_strata,return_discretisation_band
#'   Additional pipeline and normalisation options forwarded to
#'   \code{\link{nm_do_all}}.
#'
#' @return A named list of configuration options for `nm_do_all`.
#' @export
nm_config_single <- function(target, backend = "lightgbm", covariates = NULL,
                             resample_vars = NULL, split_method = "random",
                             train_fraction = 0.75, model_config = NULL, n_samples = 300,
                             aggregate = TRUE, seed = 7654321,
                             n_cores = NULL, max_mem_size = NULL,
                             memory_save = FALSE, verbose = TRUE,
                             resample_df = NULL,
                             log_transform = FALSE,
                             impute = "median", max_gap = 6,
                             embargo = NULL, cross_fit = FALSE, cv_folds = 5,
                             back_transform = "geometric", smearing_factor = NULL,
                             paired = FALSE, paired_floor = 1e-6,
                             return_quantiles = NULL, return_mc_se = FALSE,
                             stratify_by = NULL, conditional_k = NULL,
                             conditional_on = NULL, resample_pools = NULL,
                             sampling = "iid", block_hours = NULL,
                             block_mode = "independent", control_variates = FALSE,
                             cache_dir = NULL,
                             normalise_method = "standard",
                             dml_cutoff_days = 90, dml_n_harmonics = 2L,
                             method = "auto", n_strata = 160L,
                             return_discretisation_band = FALSE) {
  list(
    target = target, backend = backend, covariates = covariates,
    resample_vars = resample_vars, split_method = split_method,
    train_fraction = train_fraction, model_config = model_config, n_samples = n_samples,
    aggregate = aggregate, seed = seed,
    n_cores = n_cores, max_mem_size = max_mem_size,
    memory_save = memory_save, verbose = verbose,
    resample_df = resample_df,
    log_transform = log_transform,
    impute = impute, max_gap = max_gap,
    embargo = embargo, cross_fit = cross_fit, cv_folds = cv_folds,
    back_transform = back_transform, smearing_factor = smearing_factor,
    paired = paired, paired_floor = paired_floor,
    return_quantiles = return_quantiles, return_mc_se = return_mc_se,
    stratify_by = stratify_by, conditional_k = conditional_k,
    conditional_on = conditional_on, resample_pools = resample_pools,
    sampling = sampling, block_hours = block_hours,
    block_mode = block_mode, control_variates = control_variates,
    cache_dir = cache_dir,
    normalise_method = normalise_method,
    dml_cutoff_days = dml_cutoff_days, dml_n_harmonics = dml_n_harmonics,
    method = method, n_strata = n_strata,
    return_discretisation_band = return_discretisation_band
  )
}

#' Create a Configuration for an Uncertainty Normalisation Run
#'
#' @param ... Parameters passed to `nm_config_single`.
#' @param n_models Number of models to train for uncertainty estimation.
#' @param confidence_level The confidence level for uncertainty estimation.
#' @param weighted_method Method for model weighting ("r2", "rmse", "inv_mse", or "uniform").
#' @param cleanup_every Frequency of H2O memory cleanup.
#' @param unc_method Ensemble strategy: `"legacy"`, `"block_bootstrap"`, or
#'   `"crossfit_ensemble"`.
#' @param ci_method Confidence-interval method: `"quantile"` or `"student_t"`.
#' @param block_length Optional block length for `unc_method = "block_bootstrap"`.
#'
#' @return A named list of configuration options for `nm_do_all_unc`.
#' @export
nm_config_unc <- function(..., n_models = 10, confidence_level = 0.95,
                          weighted_method = "r2", cleanup_every = 5,
                          unc_method = "legacy", ci_method = "quantile",
                          block_length = NULL) {
  # Get the base configuration from the single run config
  # Note: Since nm_config_single now accepts max_mem_size via ..., it flows through automatically
  base_config <- nm_config_single(...)

  # Add or overwrite with uncertainty-specific parameters
  unc_config <- c(base_config, list(
    n_models = n_models,
    confidence_level = confidence_level,
    weighted_method = weighted_method,
    cleanup_every = cleanup_every,
    unc_method = unc_method,
    ci_method = ci_method,
    block_length = block_length
  ))

  # nm_do_all_unc manages its own aggregation logic and does not take cache_dir
  unc_config$aggregate <- NULL
  unc_config$cache_dir <- NULL

  return(unc_config)
}


#' Create a Configuration for a Rolling Window Normalisation Run
#'
#' @description
#' This function creates a structured list of configuration options, specifically
#' for running a rolling window normalisation with `nm_rolling`.
#'
#' @param target The target variable name as a string.
#' @param backend The modelling backend to use if a model needs to be trained: 'lightgbm' (default) or 'h2o'.
#' @param covariates The names of the features used for training.
#' @param resample_vars The names of variables to be resampled during normalisation.
#' @param split_method Method for splitting data for model training.
#' @param train_fraction Proportion of data for training.
#' @param model_config A list of configuration parameters for model training.
#' @param n_samples Number of times to sample the data per window.
#' @param window_days The size of the rolling window in days.
#' @param rolling_every The interval at which the rolling window is applied in days.
#' @param seed A random seed for reproducibility.
#' @param n_cores Number of CPU cores to use for H2O initialization.
#' @param max_mem_size Maximum memory for H2O (e.g., "16G").
#' @param memory_save Logical flag for memory-efficient normalisation.
#' @param verbose Should the function print progress messages and logs?
#' @param resample_df External resampling pool.
#' @param method,n_strata,return_discretisation_band Fast-track integration
#'   controls forwarded to \code{\link{nm_rolling}}.
#'
#' @return A named list of configuration options for `nm_rolling`.
#' @export
nm_config_rolling <- function(target, backend = "lightgbm", covariates = NULL,
                              resample_vars = NULL, split_method = "random",
                              train_fraction = 0.75, model_config = NULL, n_samples = 300,
                              window_days = 14, rolling_every = 7, seed = 7654321,
                              n_cores = NULL, max_mem_size = NULL,
                              memory_save = FALSE, verbose = TRUE,
                              resample_df = NULL,
                              method = "auto", n_strata = 160L,
                              return_discretisation_band = FALSE) {
  list(
    target = target, backend = backend, covariates = covariates,
    resample_vars = resample_vars, split_method = split_method,
    train_fraction = train_fraction, model_config = model_config, n_samples = n_samples,
    window_days = window_days, rolling_every = rolling_every, seed = seed,
    n_cores = n_cores, max_mem_size = max_mem_size,
    memory_save = memory_save, verbose = verbose,
    resample_df = resample_df,
    method = method, n_strata = n_strata,
    return_discretisation_band = return_discretisation_band
  )
}


# --- Workflow Registry ---
# This named list maps a "mode" string to the actual R function to be executed.
.WORKFLOW_REGISTRY <- list(
  single = nm_do_all,
  unc = nm_do_all_unc,
  rolling = nm_rolling
)


# --- Main Entry Point ---

#' Run a Meteorological Normalisation Workflow
#'
#' This is the main entry point for running any of the package's normalisation workflows.
#' You specify the workflow `mode` and provide a corresponding `config` object.
#'
#' @param df The input data frame.
#' @param mode The workflow to run. One of "single", "unc", or "rolling".
#' @param config A configuration list created by one of the `nm_config_*` functions.
#'
#' @return The results from the chosen workflow function.
#'
#' @examples
#' \dontrun{
#' # --- Example 1: Run a single normalisation ---
#' my_config_single <- nm_config_single(
#'   target = "pollutant",
#'   covariates = c("temp", "humidity"),
#'   resample_df = history_df,
#'   n_samples = 50,
#'   n_cores = 4,         # Explicitly set CPU cores
#'   max_mem_size = "8G"  # Explicitly set Memory
#' )
#' single_results <- nm_run_workflow(my_data, mode = "single", config = my_config_single)
#'
#' # --- Example 2: Run an uncertainty analysis ---
#' my_config_unc <- nm_config_unc(
#'   target = "pollutant",
#'   covariates = c("temp", "humidity"),
#'   n_models = 5,
#'   weighted_method = "rmse",
#'   max_mem_size = "16G" # Allocate more RAM for 5 models
#' )
#' unc_results <- nm_run_workflow(my_data, mode = "unc", config = my_config_unc)
#' }
#' @export
nm_run_workflow <- function(df, mode, config) {
  # Look up the runner function from the registry
  if (!mode %in% names(.WORKFLOW_REGISTRY)) {
    stop("Unknown mode '", mode, "'. Available modes are: ", paste(names(.WORKFLOW_REGISTRY), collapse = ", "))
  }
  runner <- .WORKFLOW_REGISTRY[[mode]]

  # Combine the data frame and the config list into a single list of arguments
  # 'df' is always the first argument for all workflows
  args_list <- c(list(df = df), config)

  # Use do.call to execute the function with the prepared arguments
  do.call(runner, args_list)
}
