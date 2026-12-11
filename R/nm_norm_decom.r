#' Decompose Time Series Influences
#'
#' @description
#' `nm_decompose` is a high-level wrapper that performs time series decomposition,
#' separating a target variable (e.g., pollutant concentration) into components
#' driven by emissions/trends and meteorology.
#'
#' @details
#' This function supports two decomposition methods:
#' \itemize{
#'   \item \strong{`emission`}: Isolates the influence of time-based features (Trend, Seasonality, Weekday, Hour).
#'     The result is a breakdown of the "emissions-driven" or "human activity" signal.
#'   \item \strong{`meteorology`}: Isolates the influence of individual meteorological features.
#'     The result is a breakdown of the "meteorology-driven" signal.
#' }
#' If a pre-trained `model` is not provided, the function will first train one.
#'
#' @param method The decomposition method to use. One of `"emission"` or `"meteorology"`.
#' @param df Data frame containing the input data.
#' @param model Optional pre-trained model. If `NULL`, a model will be trained.
#' @param target The target variable name as a string.
#' @param backend The modelling backend to use (default 'lightgbm', or 'h2o').
#' @param covariates The names of the features used for training (if model is NULL).
#' @param split_method Method for splitting data for model training (e.g.,
#'   'random'). See \code{\link{nm_split_into_sets}} for the exact mechanics
#'   and its warning about `"month_ts"`/`"season_ts"`'s fixed-position
#'   training blind spot.
#' @param train_fraction Proportion of data for training if a model is trained.
#' @param model_config A list of configuration parameters for model training.
#' @param n_samples Number of samples for the normalisation process.
#' @param seed A random seed for reproducibility.
#' @param importance_ascending Logical. If `TRUE`, sorts meteorological features by
#'        ascending importance. (Used only when `method = "meteorology"`).
#' @param n_cores Number of CPU cores. For `method = "emission"` it caps the
#'        parallel decomposition stages (one per frozen time component, each
#'        normalising serially); for `"meteorology"` it sizes the resampling
#'        workers of every `nm_normalise()` call. It is also the H2O
#'        allocation when `backend = "h2o"`. Default: detected cores minus
#'        one.
#' @param max_mem_size Maximum memory for H2O (e.g., "16G"). If NULL, auto-detected.
#' @param resample_df External resampling pool. If NULL, `df` is used.
#' @param memory_save Logical flag for memory-efficient normalisation.
#' @param verbose Should the function print progress messages and logs?
#' @param cache_dir Character. Directory for on-disk caching of the internal
#'        model fit (when `model` is NULL) and of every per-component
#'        \code{\link{nm_normalise}} call in the decomposition loop -- see
#'        \code{\link{nm_normalise}}'s `cache_dir` for why this matters
#'        (each step is a full Monte Carlo resample-and-predict). If NULL
#'        (default), caching is disabled.
#' @param variable_order Character vector or NULL. Explicit meteorological-
#'        feature decomposition order, forwarded to \code{\link{nm_decom_met}}
#'        (ignored when `method = "emission"`, which always uses its own
#'        hardcoded calendar order). See \code{\link{nm_decom_met}}'s
#'        `variable_order` for details.
#' @param groups,attribution,n_permutations Forwarded to
#'        \code{\link{nm_decom_met}} (`method = "meteorology"` only; refused
#'        for `method = "emission"`).
#' @param resample_pools,conditional_on Forwarded to
#'        \code{\link{nm_decom_met}} or \code{\link{nm_decom_emi}}.
#' @param stratify_by,conditional_k Forwarded to
#'        \code{\link{nm_decom_met}} or \code{\link{nm_decom_emi}}; see
#'        \code{\link{nm_normalise}} for their meaning.
#' @param exact_base,include_diagnostics,return_uncertainty,scale,log_transform
#'        Forwarded to \code{\link{nm_decom_met}} or
#'        \code{\link{nm_decom_emi}}; `exact_base` applies to
#'        `method = "emission"` only. See those functions.
#' @param normalise_method,n_strata,return_discretisation_band Fast-track
#'        integration controls forwarded to \code{\link{nm_decom_emi}} /
#'        \code{\link{nm_decom_met}} and their \code{\link{nm_normalise}}
#'        calls.
#'
#' @return A data frame with the decomposed components.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("lightgbm", quietly = TRUE)) {
#'   covariates <- c("ws", "wd", "temp", "RH", "blh", "ssrd")
#'   predictors <- c(covariates, "date_unix", "day_julian", "weekday", "hour")
#'   build <- nm_build_model(
#'     my1[1:150, c("date", "NO2", covariates)],
#'     target = "NO2", covariates = predictors,
#'     model_config = list(n_trials = 1, cv_folds = 2, nrounds = 15,
#'                          num_leaves_min = 5, num_leaves_max = 15),
#'     seed = 42, verbose = FALSE
#'   )
#'   decomp <- nm_decompose(
#'     method = "emission", df = build$df_prep, model = build$model,
#'     covariates = predictors, n_samples = 2, n_cores = 1, verbose = FALSE
#'   )
#'   head(decomp)
#' }
#' }
#'
#' @export
nm_decompose <- function(method = "emission",
                         df = NULL,
                         model = NULL,
                         target = "value",
                         covariates = NULL,
                         backend = "lightgbm",
                         split_method = "random",
                         train_fraction = 0.75,
                         model_config = NULL,
                         n_samples = 300,
                         seed = 7654321,
                         importance_ascending = FALSE,
                         n_cores = NULL,
                         max_mem_size = NULL,
                         resample_df = NULL,
                         memory_save = FALSE,
                         verbose = TRUE,
                         cache_dir = NULL,
                         variable_order = NULL,
                         groups = NULL,
                         attribution = NULL,
                         n_permutations = NULL,
                         resample_pools = NULL,
                         conditional_on = NULL,
                         stratify_by = NULL,
                         conditional_k = NULL,
                         exact_base = FALSE,
                         include_diagnostics = FALSE,
                         return_uncertainty = FALSE,
                         scale = "additive",
                         log_transform = FALSE,
                         normalise_method = "auto",
                         n_strata = 160L,
                         return_discretisation_band = FALSE) {
  # --- 1. Validate Common Inputs ---
  if (is.null(df) || is.null(target)) stop("`df` and `target` must be provided.")
  if (is.null(model) && is.null(covariates)) stop("Either `model` or `covariates` must be provided.")
  if (is.null(model) && is.null(backend)) stop("When training a model, `backend` must be specified.")

  # --- 2. Dispatch Based on Method ---
  if (method == "emission") {
    if (!is.null(groups) || !is.null(n_permutations) || !is.null(attribution)) {
      stop("`groups`, `n_permutations` and `attribution` apply to the meteorological ",
           "decomposition (nm_decom_met); nm_decom_emi freezes the time variables in its own ",
           "calendar order.")
    }
    return(nm_decom_emi(
      df = df,
      model = model,
      target = target,
      covariates = covariates,
      backend = backend,
      split_method = split_method,
      train_fraction = train_fraction,
      model_config = model_config,
      n_samples = n_samples,
      seed = seed,
      n_cores = n_cores,
      max_mem_size = max_mem_size,
      resample_df = resample_df,
      memory_save = memory_save,
      verbose = verbose,
      cache_dir = cache_dir,
      resample_pools = resample_pools,
      conditional_on = conditional_on,
      stratify_by = stratify_by,
      conditional_k = conditional_k,
      exact_base = exact_base,
      scale = scale,
      log_transform = log_transform,
      normalise_method = normalise_method,
      n_strata = n_strata,
      return_discretisation_band = return_discretisation_band
    ))
  }

  if (method == "meteorology") {
    return(nm_decom_met(
      df = df,
      model = model,
      target = target,
      covariates = covariates,
      backend = backend,
      split_method = split_method,
      train_fraction = train_fraction,
      model_config = model_config,
      n_samples = n_samples,
      seed = seed,
      importance_ascending = importance_ascending,
      n_cores = n_cores,
      max_mem_size = max_mem_size,
      resample_df = resample_df,
      memory_save = memory_save,
      verbose = verbose,
      cache_dir = cache_dir,
      variable_order = variable_order,
      groups = groups,
      attribution = attribution,
      n_permutations = n_permutations,
      resample_pools = resample_pools,
      conditional_on = conditional_on,
      stratify_by = stratify_by,
      conditional_k = conditional_k,
      include_diagnostics = include_diagnostics,
      return_uncertainty = return_uncertainty,
      scale = scale,
      log_transform = log_transform,
      normalise_method = normalise_method,
      n_strata = n_strata,
      return_discretisation_band = return_discretisation_band
    ))
  }

  # --- 3. Unsupported Method ---
  stop(sprintf("Unsupported decomposition method: '%s'. Use 'emission' or 'meteorology'.", method))
}



#' Decompose Emissions Influences (Trend, Seasonality, Weather)
#'
#' @description
#' `nm_decom_emi` performs a "Freeze-and-Shuffle" decomposition to isolate the contributions
#' of different time components (Trend, Seasonality, Weekday, Hour) from weather variability.
#'
#' @details
#' The function works by iteratively "freezing" time components while keeping others (and weather) shuffled:
#' \enumerate{
#'   \item **Base State**: Everything (Time + Weather) is shuffled. Result: Global Mean.
#'   \item **Trend State**: `date_unix` is frozen; others shuffled. Result: Trend line.
#'   \item **Seasonal State**: `date_unix` + `day_julian` frozen. Result: Trend + Seasonality.
#'   \item **...and so on**.
#' }
#' The final differences between these states reveal the net contribution of each component.
#'
#' **This fixed order is not just bookkeeping -- it determines what each
#' component can and cannot represent.** Because `date_unix` is frozen
#' *before* `day_julian`, `weekday`, and `hour`, the returned `date_unix`
#' ("Trend") component is computed while every within-year calendar
#' position is still being shuffled -- it cannot carry a recurring,
#' calendar-aligned signal (e.g. a Christmas/New Year dip that recurs every
#' year), only a genuine long-term drift. Conversely, `day_julian`
#' (labelled "Seasonality" above) is computed with `date_unix` already
#' frozen at *each row's own observed value*, so it is NOT a pooled,
#' climatological quantity the way a bottom-up seasonal factor would be --
#' it stays native to the specific year and can register a one-off,
#' non-repeating event (e.g. a single year's holiday dip, or a structural
#' break such as a lockdown) despite its "Seasonality" label. If you need
#' to examine a recurring calendar effect, look at `day_julian`, not
#' `date_unix`, even though "Trend" sounds like the more natural place to
#' look for it.
#'
#' Time variables are opt-in at the model level (see
#' \code{\link{nm_build_model}}'s `covariates`), not mandatory -- this
#' function adapts automatically. Only whichever of
#' `date_unix`/`day_julian`/`weekday`/`hour` actually ended up as a model
#' feature get decomposed into their own component; the rest are simply
#' absent from the result (no error). A model trained on none of the four
#' (e.g. meteorology/traffic predictors only) still decomposes cleanly into
#' `base`/`emi_base`/`emi_noise` with no time-variable columns at all.
#'
#' @param df The input data frame. Must contain a 'date' column and the target variable.
#' @param model Pre-trained model. If NULL, a new model will be trained.
#' @param target The target variable name as a string (default 'value').
#' @param covariates Character vector of features used for **training** (if model is NULL).
#' @param backend The modelling backend to use (default 'lightgbm', or 'h2o').
#' @param split_method Method for splitting data (e.g., 'random'). See
#'   \code{\link{nm_split_into_sets}} for the exact mechanics -- in
#'   particular, `"month_ts"`/`"season_ts"` hold out a block at a *fixed
#'   relative position* within every period, which can create a permanent
#'   training blind spot aligned with a specific calendar window (see that
#'   function's warning).
#' @param train_fraction Proportion of data used for training (default 0.75).
#' @param model_config List of configuration parameters for model training.
#' @param n_samples Number of resampling iterations per step (default 300).
#' @param seed Random seed for reproducibility.
#' @param n_cores Number of CPU cores: the cap on the parallel decomposition
#'        stages (one per frozen time component; default: detected cores minus
#'        one, and never more than the number of stages) and the H2O
#'        allocation when `backend = "h2o"`. Each stage's worker normalises
#'        serially, so the stages -- not the resampling -- run in parallel.
#' @param max_mem_size Maximum memory for H2O (e.g., "16G"). If NULL, auto-detected.
#' @param resample_df External resampling pool. **Important**: Usually the full dataset.
#'        If NULL, defaults to `df`.
#' @param memory_save Logical. Enable memory-efficient processing.
#' @param verbose Logical. Print progress messages.
#' @param cache_dir Character. Directory for on-disk caching of the internal
#'        model fit (when `model` is NULL, forwarded to
#'        \code{\link{nm_build_model}}) and of every per-component
#'        \code{\link{nm_normalise}} call. If NULL (default), disabled.
#' @param resample_pools Named list of data frames, or NULL (default). Extra
#'        pools some variables are drawn from instead of `resample_df`,
#'        forwarded to every \code{\link{nm_normalise}} call -- see
#'        \code{\link{nm_normalise_lgb}}.
#' @param conditional_on Named list, or NULL (default). Filter on the
#'        `resample_df` pool (see \code{\link{nm_normalise_ext}}), applied once
#'        before the decomposition.
#' @param stratify_by Character vector, or NULL (default). Stratum column(s)
#'        forwarded to every \code{\link{nm_normalise}} stage, so each row
#'        resamples only within its stratum. Calendar strata activate only
#'        once their own time variable has been frozen in the stage order
#'        (`month`/`season` once `day_julian` is fixed, `weekday` once
#'        `weekday` is fixed, `hour` once `hour` is fixed); non-calendar
#'        columns are active from the first stage.
#' @param conditional_k Positive integer, or NULL (default). kNN on-manifold
#'        resampling within the covariates frozen at each stage; see
#'        \code{\link{nm_normalise}}.
#' @param exact_base Logical. If TRUE and neither `stratify_by` nor an extra
#'        pool applies, the fully resampled base is computed as one analytic
#'        mean prediction over the reference pool instead of a Monte Carlo
#'        average. This removes the base step's sampling noise (`emi_noise`
#'        becomes zero); the other components are still Monte Carlo.
#' @param scale `"additive"` (default) or `"multiplicative"`. The
#'        multiplicative decomposition reports LMDI contributions on the
#'        `log1p` scale and adds `{component}_factor` columns whose product
#'        is the observed/predicted ratio.
#' @param log_transform Logical. Fit and normalise on the `log1p` scale, then
#'        report the decomposition in the original units.
#' @param normalise_method,n_strata,return_discretisation_band Fast-track
#'        integration controls forwarded to every \code{\link{nm_normalise}}
#'        stage.
#'
#' @return A data frame containing:
#' \itemize{
#'   \item `date`: Timestamp.
#'   \item `observed`: Original value.
#'   \item `emi_total`: The fully normalised value (Time Fixed, Weather Shuffled).
#'   \item `emi_base`: The global constant baseline.
#'   \item `emi_noise`: Residual noise (`base` - `emi_base`).
#'   \item Component columns: `date_unix` (Trend), `day_julian` (Seasonality), `weekday`, `hour` (if applicable).
#' }
#'
#' @export
nm_decom_emi <- function(df = NULL, model = NULL, target = "value",
                         covariates = NULL, backend = "lightgbm",
                         split_method = "random", train_fraction = 0.75,
                         model_config = NULL, n_samples = 300, seed = 7654321,
                         n_cores = NULL,
                         max_mem_size = NULL,
                         resample_df = NULL,
                         memory_save = FALSE, verbose = TRUE,
                         cache_dir = NULL,
                         resample_pools = NULL,
                         conditional_on = NULL,
                         stratify_by = NULL,
                         conditional_k = NULL,
                         exact_base = FALSE,
                         scale = "additive",
                         log_transform = FALSE,
                         normalise_method = "auto",
                         n_strata = 160L,
                         return_discretisation_band = FALSE) {

  log <- nm_get_logger("analysis.decompose.emissions")
  .nm_validate_shared_options(scale, conditional_k)
  method_spec <- .nm_validate_normalise_method(normalise_method, n_strata)
  normalise_method <- method_spec$method
  n_strata <- method_spec$n_strata
  return_discretisation_band <- isTRUE(return_discretisation_band)

  # --- 1. Setup & Dependencies ---
  if (is.null(df)) stop("Input `df` must be provided.")

  if (backend == "h2o") {
    # Pass resource constraints explicitly
    nm_init_h2o(n_cores = n_cores, max_mem_size = max_mem_size, verbose = verbose)
    h2o::h2o.no_progress()
  }

  # --- 2. Prepare Data ---
  prep <- .nm_prepare_decomposition_frame(
    df = df, target = target, model = model, covariates = covariates,
    backend = backend, split_method = split_method,
    train_fraction = train_fraction, model_config = model_config,
    seed = seed, verbose = verbose, cache_dir = cache_dir,
    drop_na_target = TRUE, sort_by_importance = FALSE,
    importance_ascending = FALSE, scale = scale, log_transform = log_transform
  )
  df_work <- prep$df_work
  model <- prep$model
  model_feats <- prep$features
  observed_conc <- prep$observed_conc
  is_log_space <- prep$is_log_space

  # --- 3. Decomposition Loop ---
  result <- data.frame(date = df_work$date, observed = observed_conc)

  # Define hierarchy: Base -> Trend -> Season -> Weekday -> Hour
  time_vars_order <- c("date_unix", "day_julian", "weekday", "hour")

  # Only decompose variables that were actually used in the model
  decomp_vars <- c("base", intersect(time_vars_order, model_feats))
  norm_log_flag <- isTRUE(is_log_space) && scale != "multiplicative"

  if (verbose) {
    log$info("Decomposing %d components: %s", length(decomp_vars), paste(decomp_vars, collapse = ", "))
    pb <- progress::progress_bar$new(
      format = "  Decomposing [:bar] :percent | Step :current/:total | ETA: :eta",
      total = length(decomp_vars), clear = FALSE, width = 80
    )
  }

  # The stages are independent: each freezes one more time component and
  # normalises with everything else resampled, always with the same seed and
  # sample count, so their results do not depend on each other or on order.
  # LightGBM's R build predicts single-threaded (the macOS binary carries no
  # OpenMP), so one stage is one predict pass on one core; run the stages in
  # parallel processes -- the pattern nm_do_all_unc uses -- with a serial
  # resampler inside each (n_cores = 1 takes nm_normalise_lgb's cluster-free
  # path). H2O models stay sequential: their prediction runs in the shared
  # H2O cluster, which a worker process does not own.
  resample_sets <- vector("list", length(decomp_vars))
  current_features_to_resample <- setdiff(model_feats, "value")
  for (step in seq_along(decomp_vars)) {
    # If not 'base', freeze variable by REMOVING it from resampling list
    if (decomp_vars[step] != "base") {
      current_features_to_resample <- setdiff(current_features_to_resample, decomp_vars[step])
    }
    resample_sets[[step]] <- current_features_to_resample
  }
  names(resample_sets) <- decomp_vars

  fits <- list()
  use_analytic_base <- isTRUE(exact_base) &&
    .nm_can_use_analytic_base(model, stratify_by, resample_sets[["base"]],
                               resample_pools, model_feats)
  if (use_analytic_base) {
    fits[["base"]] <- .nm_analytic_base_value(
      df_work, model, resample_df, conditional_on, is_log_space, scale,
      nrow(result)
    )
  }
  stage_names <- setdiff(decomp_vars, names(fits))
  stage_strata <- lapply(stage_names, function(v) {
    .nm_step_stratify_by(stratify_by, resample_sets[[v]])
  })
  names(stage_strata) <- stage_names

  run_stage <- function(vars_to_resample, step_strat) {
    df_norm <- nm_normalise(
      df = df_work,
      model = model,
      resample_vars = vars_to_resample,
      resample_df = resample_df,
      resample_pools = resample_pools,
      conditional_on = conditional_on,
      stratify_by = step_strat,
      conditional_k = conditional_k,
      n_samples = n_samples,
      seed = seed,
      memory_save = memory_save,
      verbose = FALSE,
      aggregate = TRUE,
      n_cores = 1L,
      cache_dir = cache_dir,
      log_transform = norm_log_flag,
      method = normalise_method,
      n_strata = n_strata,
      return_discretisation_band = return_discretisation_band
    )
    vals <- .nm_align_normalised(df_norm, df_work$date)
    if (scale == "multiplicative" && !is_log_space) vals <- log1p(pmax(vals, 0))
    vals
  }

  model_backend <- tryCatch(nm_detect_backend(model), error = function(e) NULL)
  stage_workers <- if (identical(model_backend, "lightgbm")) {
    .nm_resolve_cores(n_cores, n_tasks = length(stage_names))
  } else {
    1L
  }
  stage_tasks <- lapply(stage_names, function(v) {
    list(resample = resample_sets[[v]], strat = stage_strata[[v]])
  })

  if (stage_workers > 1L && length(stage_tasks) > 1L) {
    if (verbose) {
      log$info("Decomposing %d stages in parallel on %d worker(s).", length(stage_tasks), stage_workers)
      pb$tick(length(stage_tasks))
    }
    .nm_progress_report(0, length(stage_tasks))
    cl <- parallel::makeCluster(stage_workers)
    .nm_propagate_libpaths(cl)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    tmp_results <- parallel::parLapply(cl, stage_tasks, function(a) {
      run_stage(a$resample, a$strat)
    })
  } else {
    tmp_results <- vector("list", length(stage_tasks))
    for (step in seq_along(stage_tasks)) {
      if (verbose) pb$tick()
      .nm_progress_report(step - 1, length(stage_tasks))
      tmp_results[[step]] <- run_stage(stage_tasks[[step]]$resample,
                                       stage_tasks[[step]]$strat)
    }
  }
  names(tmp_results) <- stage_names
  fits <- c(fits, tmp_results)

  # --- 4. Recompose Components (Calculate Differences) ---
  last_var <- decomp_vars[length(decomp_vars)]
  fits[[last_var]][is.na(fits[[last_var]])] <- observed_conc[is.na(fits[[last_var]])]

  series <- list(`__base__` = fits[["base"]], `__total__` = fits[[last_var]])
  lower_fit <- fits[["base"]]
  if (length(decomp_vars) > 1) {
    for (var_to_fix in decomp_vars[-1]) {
      series[[var_to_fix]] <- fits[[var_to_fix]] - lower_fit
      lower_fit <- fits[[var_to_fix]]
    }
  }

  .nm_finalise_emission_scale(
    result, decomp_vars[-1], series,
    base_key = "__base__", total_key = "__total__", scale = scale,
    is_log_space = if (scale == "multiplicative") TRUE else is_log_space
  )
}


# ---------------------------------------------------------------------------
# Attribution engine for nm_decom_met: what to attribute to (single features
# or named groups) and how (sequential or Shapley). Mirrors normet-py's
# analysis/decomposition.py.
# ---------------------------------------------------------------------------

.NM_TIME_VARS <- c("date_unix", "day_julian", "weekday", "hour")
# nm_decom_met's own result columns, which a group may not be named after.
.NM_MET_RESULT_COLUMNS <- c(
  "date", "observed", "predicted", "emi_total", "met_total", "met_explained",
  "met_base", "met_noise", "residual"
)
# Exact Shapley values need 2^k normalisations for k features or groups.
.NM_SHAPLEY_EXACT_MAX <- 10L

# Validate the attribution options that do not depend on the model's features,
# so a bad call fails before a model is trained. Returns the resolved method.
.nm_attribution_method <- function(groups, attribution, n_permutations, variable_order) {
  method <- if (!is.null(attribution)) attribution else if (!is.null(groups)) "shapley" else "sequential"
  if (!is.character(method) || length(method) != 1 || !method %in% c("sequential", "shapley")) {
    stop(sprintf("`attribution` must be 'sequential' or 'shapley', got '%s'.",
                 paste(attribution, collapse = ", ")))
  }
  if (!is.null(n_permutations)) {
    if (method != "shapley") stop("`n_permutations` only applies to attribution = 'shapley'.")
    if (!is.numeric(n_permutations) || length(n_permutations) != 1 || !is.finite(n_permutations) ||
        n_permutations != round(n_permutations)) {
      stop(sprintf("`n_permutations` must be a whole number, got %s.", format(n_permutations)))
    }
    if (n_permutations < 1) {
      stop(sprintf("`n_permutations` must be at least 1, got %s.", format(n_permutations)))
    }
  }
  if (!is.null(groups) && !is.null(variable_order)) {
    stop("`variable_order` orders single features; with `groups` the groups are the units, ",
         "taken in the order they are listed.")
  }
  if (is.null(groups) && !is.null(variable_order) && method == "shapley") {
    stop("`variable_order` has no effect with attribution = 'shapley', which averages over every order.")
  }
  method
}

.nm_players_from_groups <- function(groups, features) {
  if (!is.list(groups) || is.data.frame(groups) || length(groups) == 0 || is.null(names(groups)) ||
      any(!nzchar(names(groups))) || anyDuplicated(names(groups))) {
    stop("`groups` must be a non-empty named list of feature vectors, e.g. ",
         "list(local = met_cols, transport = traj_cols).")
  }
  owner <- character(0)
  players <- list()
  for (name in names(groups)) {
    if (name %in% .NM_MET_RESULT_COLUMNS) {
      stop(sprintf("group name '%s' clashes with a result column; rename the group.", name))
    }
    feats <- as.character(groups[[name]])
    if (length(feats) == 0) stop(sprintf("group '%s' is empty.", name))
    for (f in feats) {
      if (f %in% .NM_TIME_VARS) {
        stop(sprintf(paste0("group '%s' lists the time variable '%s'; nm_decom_met holds the time ",
                            "variables at their observed values and does not attribute them."), name, f))
      }
      if (!f %in% features) {
        stop(sprintf(paste0("group '%s' lists '%s', which is not a meteorological (non-time) ",
                            "feature of the model. Features: %s."), name, f, paste(features, collapse = ", ")))
      }
      if (f %in% names(owner)) {
        where <- if (owner[[f]] == name) sprintf("twice in group '%s'", name) else
          sprintf("in two groups ('%s' and '%s')", owner[[f]], name)
        stop(sprintf("feature '%s' is listed %s.", f, where))
      }
      owner[f] <- name
    }
    players[[length(players) + 1L]] <- list(name = name, feats = feats)
  }
  unassigned <- setdiff(features, names(owner))
  if (length(unassigned) > 0) {
    stop(sprintf(paste0("every meteorological (non-time) model feature must be in exactly one group; ",
                        "not in any: %s."), paste(unassigned, collapse = ", ")))
  }
  players
}

# Decide what nm_decom_met attributes to and how. `features` arrive in the
# default sequential order (fitted importance). Returns list(players, method),
# players in result-column order, each list(name, feats).
.nm_attribution_plan <- function(features, groups, attribution, n_permutations, variable_order) {
  method <- .nm_attribution_method(groups, attribution, n_permutations, variable_order)
  if (!is.null(groups)) {
    players <- .nm_players_from_groups(groups, features)
  } else if (!is.null(variable_order)) {
    if (!setequal(features, variable_order)) {
      stop(sprintf(paste0("`variable_order` must be exactly the model's meteorological (non-time) ",
                          "features, in any order. Missing: %s. Not in model: %s."),
                   paste(setdiff(features, variable_order), collapse = ", "),
                   paste(setdiff(variable_order, features), collapse = ", ")))
    }
    twice <- unique(variable_order[duplicated(variable_order)])
    if (length(twice) > 0) {
      stop(sprintf("`variable_order` lists %s more than once.", paste(twice, collapse = ", ")))
    }
    players <- lapply(variable_order, function(f) list(name = f, feats = f))
  } else {
    players <- lapply(features, function(f) list(name = f, feats = f))
  }
  k <- length(players)
  if (method == "shapley" && is.null(n_permutations) && k > .NM_SHAPLEY_EXACT_MAX) {
    stop(sprintf(paste0("exact Shapley values over %d features need 2^%d = %s normalisations. Pass ",
                        "`groups` to attribute to fewer, larger units, or `n_permutations` for a ",
                        "sampled estimate."), k, k, format(2^k, big.mark = ",")))
  }
  list(players = players, method = method)
}

# Split v(every player fixed) - v(none fixed) among `players`. value_of(resample)
# returns the normalised series with the features in `resample` resampled and
# every other feature at its observed values; a coalition is the set of players
# held at observed values, and each is evaluated once. Returns list(emi_total,
# contributions), the contributions adding up to v(all fixed) - emi_total for
# every method.
.nm_attribute <- function(players, value_of, method, n_permutations, seed, verbose,
                          value_of_many = NULL) {
  k <- length(players)
  if (method == "shapley" && !is.null(n_permutations)) {
    n_orders <- n_permutations + n_permutations %% 2
    # Sampling that evaluates as many coalitions as the exact values need.
    if (n_orders * max(k - 1, 1) + 2 >= 2^k) n_permutations <- NULL
  }
  planned <- if (method == "sequential") k + 1 else if (is.null(n_permutations)) 2^k else
    (n_permutations + n_permutations %% 2) * (k - 1) + 2
  pb <- if (verbose) progress::progress_bar$new(
    format = "  Decomposing [:bar] :percent | Step :current/:total | ETA: :eta",
    total = planned, clear = FALSE, width = 80
  ) else NULL

  values <- new.env(parent = emptyenv())
  v <- function(fixed) {
    key <- if (length(fixed)) paste(sort(fixed), collapse = ",") else "none"
    if (!exists(key, envir = values, inherits = FALSE)) {
      if (!is.null(pb)) pb$tick()
      done <- length(ls(values))
      .nm_progress_report(done, planned)
      resample <- unlist(lapply(seq_len(k), function(i) if (!i %in% fixed) players[[i]]$feats),
                         use.names = FALSE)
      if (is.null(resample)) resample <- character(0)
      assign(key, .nm_progress_part(done, planned, as.numeric(value_of(resample))),
             envir = values)
    }
    get(key, envir = values, inherits = FALSE)
  }

  emi_total <- v(integer(0))
  totals <- rep(list(numeric(length(emi_total))), k)

  if (method == "sequential") {
    # The chain's k+1 coalitions do not depend on each other; when the caller
    # can evaluate a batch (parallel processes), fill the memo before the walk.
    prefixes <- vector("list", k + 1)
    prefixes[[1]] <- integer(0)
    for (i in seq_len(k)) prefixes[[i + 1]] <- c(prefixes[[i]], i)
    if (!is.null(value_of_many)) {
      resamples <- lapply(prefixes, function(fixed) {
        resample <- unlist(
          lapply(seq_len(k), function(i) if (!i %in% fixed) players[[i]]$feats),
          use.names = FALSE
        )
        if (is.null(resample)) character(0) else resample
      })
      vals <- value_of_many(resamples)
      for (j in seq_along(prefixes)) {
        fixed <- prefixes[[j]]
        key <- if (length(fixed)) paste(sort(fixed), collapse = ",") else "none"
        assign(key, as.numeric(vals[[j]]), envir = values)
      }
      if (!is.null(pb)) pb$tick(length(prefixes))
      .nm_progress_report(length(prefixes), planned)
    }
    prev <- integer(0)
    for (i in seq_len(k)) {
      cur <- c(prev, i)
      totals[[i]] <- v(cur) - v(prev)
      prev <- cur
    }
  } else if (is.null(n_permutations)) {
    # Exact: phi_i = sum over S not containing i of |S|!(k-|S|-1)!/k! * (v(S+i) - v(S)).
    weight <- vapply(0:(k - 1), function(s) factorial(s) * factorial(k - s - 1) / factorial(k),
                     numeric(1))
    coalitions <- lapply(0:(2^k - 1), function(m) which(bitwAnd(m, 2^(0:(k - 1))) > 0))
    coalitions <- coalitions[order(lengths(coalitions))]
    for (s in coalitions) v(s)
    for (s in coalitions) {
      for (i in setdiff(seq_len(k), s)) {
        totals[[i]] <- totals[[i]] + weight[length(s) + 1] * (v(c(s, i)) - v(s))
      }
    }
  } else {
    # Monte Carlo over orders, in antithetic pairs: an order and its reverse.
    # All orders are drawn up front: every nm_normalise() call re-seeds R's
    # global generator, which would otherwise hand back the same order each time.
    n_pairs <- (n_permutations + 1) %/% 2
    set.seed(seed)
    perms <- lapply(seq_len(n_pairs), function(p) sample.int(k))
    for (perm in perms) {
      for (ord in list(perm, rev(perm))) {
        prev <- integer(0)
        for (i in ord) {
          cur <- c(prev, i)
          totals[[i]] <- totals[[i]] + (v(cur) - v(prev))
          prev <- cur
        }
      }
    }
    totals <- lapply(totals, function(t) t / (2 * n_pairs))
  }
  names(totals) <- vapply(players, function(p) p$name, character(1))
  list(emi_total = emi_total, contributions = totals)
}


#' Decompose Meteorological Influences (Weather Contributions)
#'
#' @description
#' `nm_decom_met` quantifies the contribution of individual meteorological variables,
#' or of named groups of them, to the target variable (e.g., "How much did Wind Speed
#' contribute vs Temperature?", or "local weather vs long-range transport?").
#'
#' @details
#' `emi_total` is the normalised series with **every** meteorological (non-time)
#' feature shuffled (resampled); the time variables stay at their observed values
#' throughout. The model's prediction minus `emi_total` -- the part the meteorology
#' accounts for -- is split into one contribution per feature, or per group
#' (`groups`), by re-running \code{\link{nm_normalise}} with some of them frozen at
#' their observed values instead of shuffled:
#' \itemize{
#'   \item `attribution = "sequential"` freezes them one at a time and reports each
#'     step's change. This is cumulative freezing, not leave-one-out: each
#'     contribution is conditional on everything frozen before it, so the split
#'     depends on the order -- `variable_order` if given, else fitted importance
#'     (`importance_ascending`), which can reorder when the model is refitted; with
#'     `groups`, the order they are listed in.
#'   \item `attribution = "shapley"` averages each feature's (or group's) marginal
#'     effect over every order it could be frozen in: the Shapley value of the game
#'     whose value for a set `S` is the normalised series with `S` at observed
#'     values. No order is privileged, so the split does not move when features are
#'     listed differently or importance reshuffles.
#' }
#' Either way the contributions add up exactly to the prediction minus `emi_total`,
#' and every \code{\link{nm_normalise}} call uses the same seed, so the differences
#' between calls are paired (common random numbers).
#'
#' Separating transport from local effects is what `groups` is for:
#' `nm_decom_met(df, model, groups = list(local = met_cols, transport = traj_cols))`
#' gives one `local` and one `transport` column (Shapley by default). Both are
#' measured against `emi_total`, which averages over the air masses in the resample
#' pool, so over the record they are anomalies with a mean near zero. To measure
#' transport against a reference air mass instead, give the trajectory features a
#' pool of their own -- `resample_pools = list(transport = clean_hours[, traj_cols])`
#' makes `emi_total` the level under that air mass and the `transport` column the
#' change from it to the air that actually arrived.
#'
#' Note the asymmetry with \code{\link{nm_decom_emi}}, which freezes the time
#' variables in a hardcoded calendar order chosen so each component has a specific
#' temporal-frequency meaning.
#'
#' @param df The input data frame. Must contain a 'date' column.
#' @param model Pre-trained model. If NULL, a model will be trained.
#' @param target The target variable name as a string (default 'value').
#' @param covariates Character vector of features used for **training** (if model is NULL).
#' @param backend The modelling backend (default 'lightgbm', or 'h2o').
#' @param split_method Method for splitting data (e.g., 'random').
#' @param train_fraction Proportion of data used for training.
#' @param model_config List of configuration parameters for model training.
#' @param n_samples Number of resampling iterations per step (default 300).
#' @param seed Random seed for reproducibility.
#' @param importance_ascending Logical. If TRUE, decomposes variables from least to most important.
#'        If FALSE (default), decomposes from most important to least.
#' @param n_cores Number of CPU cores: the cap on the parallel coalition
#'        evaluations of the sequential (default) attribution -- one worker
#'        per coalition, each normalising serially -- and the H2O allocation
#'        when `backend = "h2o"` (default: detected cores minus one, and never
#'        more than the number of coalitions).
#' @param max_mem_size Maximum memory for H2O (e.g., "16G"). If NULL, auto-detected.
#' @param resample_df External resampling pool. **Important**: Usually the full dataset.
#'        If NULL, defaults to `df`.
#' @param memory_save Logical. Enable memory-efficient processing.
#' @param verbose Logical. Print progress messages.
#' @param cache_dir Character. Directory for on-disk caching of the internal
#'        model fit (when `model` is NULL, forwarded to
#'        \code{\link{nm_build_model}}) and of every per-component
#'        \code{\link{nm_normalise}} call. If NULL (default), disabled.
#' @param variable_order Character vector or NULL (default). Explicit
#'        meteorological-feature decomposition order. If NULL, order is
#'        derived from fitted feature importance via `importance_ascending`,
#'        which can silently reorder "which component comes first" across
#'        refits of the same features/data with a different seed --
#'        results aren't directly comparable run to run. Pass an explicit
#'        vector (must be exactly the model's non-time-variable features,
#'        in any permutation) to get a decomposition order that stays
#'        fixed and comparable across runs regardless of the underlying
#'        model's importance ranking. An incomplete/mismatched vector, or one
#'        listing a feature twice, raises an immediate, clear error.
#' @param groups Named list of character vectors, or NULL (default). Attribute
#'        the meteorological features in named groups rather than one by one,
#'        e.g. `list(local = met_cols, transport = traj_cols)`; the result then
#'        has one contribution column per group. Every non-time model feature
#'        must be in exactly one group. A group is frozen and shuffled as a
#'        unit, so its column is the effect of the group as a whole,
#'        interactions among its members included.
#' @param attribution `"sequential"` or `"shapley"`, or NULL (default: `"shapley"`
#'        when `groups` is given, otherwise `"sequential"`, the historical
#'        behaviour). See Details.
#' @param n_permutations Integer or NULL (default). `attribution = "shapley"`
#'        only. NULL computes the Shapley values exactly from all `2^k`
#'        coalitions of the `k` features or groups (allowed up to `k = 10`;
#'        four normalisations for two groups). An integer estimates them from
#'        that many random orders, drawn in antithetic pairs (an order and its
#'        reverse, so odd values round up); when that would evaluate as many
#'        coalitions as the exact values need, the exact values are computed
#'        instead.
#' @param resample_pools Named list of data frames, or NULL (default). Extra
#'        pools some variables are drawn from instead of `resample_df`,
#'        forwarded to every \code{\link{nm_normalise}} call -- see
#'        \code{\link{nm_normalise_lgb}}.
#' @param conditional_on Named list, or NULL (default). Filter on the
#'        `resample_df` pool (see \code{\link{nm_normalise_ext}}), applied once
#'        before the decomposition.
#' @param stratify_by Character vector, or NULL (default). Stratum column(s)
#'        forwarded to every coalition's \code{\link{nm_normalise}} call, so
#'        each row resamples only within its stratum. Calendar strata
#'        activate only once their time variable is fixed by the coalition
#'        (a time variable never enters a player, so `month`/`season` are
#'        normally active throughout here); non-calendar columns are always
#'        active.
#' @param conditional_k Positive integer, or NULL (default). kNN on-manifold
#'        resampling within the covariates held fixed in a coalition; see
#'        \code{\link{nm_normalise}}.
#' @param include_diagnostics Logical. If TRUE, add `predicted` (the model's
#'        prediction), `met_explained` (the summed contributions) and
#'        `residual` (`observed - predicted`) columns.
#' @param return_uncertainty Logical. If TRUE, add a `_se` column for
#'        `emi_total` and each contribution: the Monte Carlo standard error
#'        across paired per-seed draws, combined by `hypot()` with the
#'        permutation-sampling standard error for sampled Shapley. The point
#'        estimates are unchanged.
#' @param scale `"additive"` (default) or `"multiplicative"`. The
#'        multiplicative decomposition reports LMDI contributions on the
#'        `log1p` scale and adds `{component}_factor` columns whose product
#'        is the observed/predicted ratio.
#' @param log_transform Logical. Fit and normalise on the `log1p` scale, then
#'        report the decomposition in the original units.
#' @param normalise_method,n_strata,return_discretisation_band Fast-track
#'        integration controls forwarded to every \code{\link{nm_normalise}}
#'        coalition call.
#'
#' @return A data frame containing:
#' \itemize{
#'   \item `date`, `observed`: timestamps and the original series. When the model
#'     is trained here, only the rows it was trained on (as
#'     \code{\link{nm_build_model}} keeps them).
#'   \item `emi_total`: The weather-normalised series (every meteorological
#'     feature shuffled).
#'   \item One contribution column per weather variable (e.g., `ws`, `temp`,
#'     `wd`), or per group, named after it.
#'   \item `met_total`: The total meteorological component (`observed` - `emi_total`).
#'   \item `met_base`: Its mean (a constant).
#'   \item `met_noise`: `met_total - met_base - sum of contributions`, which
#'     equals the model residual (`observed - prediction`) shifted by the constant
#'     `met_base` -- what the model does not explain, not a meteorological term.
#' }
#'
#' @export
nm_decom_met <- function(df = NULL, model = NULL, target = "value",
                         covariates = NULL, backend = "lightgbm",
                         split_method = "random", train_fraction = 0.75,
                         model_config = NULL, n_samples = 300, seed = 7654321,
                         importance_ascending = FALSE,
                         n_cores = NULL,
                         max_mem_size = NULL,
                         resample_df = NULL,
                         memory_save = FALSE, verbose = TRUE,
                         cache_dir = NULL,
                         variable_order = NULL,
                         groups = NULL,
                         attribution = NULL,
                         n_permutations = NULL,
                         resample_pools = NULL,
                         conditional_on = NULL,
                         stratify_by = NULL,
                         conditional_k = NULL,
                         include_diagnostics = FALSE,
                         return_uncertainty = FALSE,
                         scale = "additive",
                         log_transform = FALSE,
                         normalise_method = "auto",
                         n_strata = 160L,
                         return_discretisation_band = FALSE) {

  log <- nm_get_logger("analysis.decompose.met")

  # --- 1. Setup & H2O Init ---
  if (is.null(df) || is.null(target)) stop("`df` and `target` must be provided.")
  # Options that do not depend on the model's features fail before any training.
  .nm_attribution_method(groups, attribution, n_permutations, variable_order)
  .nm_validate_shared_options(scale, conditional_k)
  method_spec <- .nm_validate_normalise_method(normalise_method, n_strata)
  normalise_method <- method_spec$method
  n_strata <- method_spec$n_strata
  return_discretisation_band <- isTRUE(return_discretisation_band)

  if (backend == "h2o") {
    # Pass both cores and memory settings
    nm_init_h2o(n_cores = n_cores, max_mem_size = max_mem_size, verbose = verbose)
    h2o::h2o.no_progress()
  }

  # --- 2. Prepare Data and Features ---
  prep <- .nm_prepare_decomposition_frame(
    df = df, target = target, model = model, covariates = covariates,
    backend = backend, split_method = split_method,
    train_fraction = train_fraction, model_config = model_config,
    seed = seed, verbose = verbose, cache_dir = cache_dir,
    drop_na_target = TRUE, sort_by_importance = TRUE,
    importance_ascending = importance_ascending, scale = scale,
    log_transform = log_transform
  )
  df_work <- prep$df_work
  model <- prep$model
  feat_sorted <- prep$features
  observed_series <- prep$observed_conc
  is_log_space <- prep$is_log_space

  # Isolate Weather Variables (Remove Time Components). Already in importance
  # order, which is the default sequential order.
  contrib_candidates <- feat_sorted[!feat_sorted %in% .NM_TIME_VARS]
  plan <- .nm_attribution_plan(contrib_candidates, groups, attribution, n_permutations,
                               variable_order)

  if (length(contrib_candidates) == 0) log$warn("No weather variables found to decompose.")

  # --- 3. Attribution: one nm_normalise() run per coalition ---
  if (verbose) {
    log$info("Decomposing %d meteorological %s (%s attribution)...", length(plan$players),
             if (is.null(groups)) "variables" else "groups", plan$method)
  }

  # The sequential chain (the default) evaluates k+1 coalitions that do not
  # depend on each other; run them one per worker with a serial resampler
  # inside (LightGBM's R build predicts single-threaded, so one coalition is
  # one core). Exact and sampled Shapley keep their own memoised loop, which
  # also hits this batch only when the caller supplied it -- here, only for
  # `sequential`, because the other methods' coalitions are drawn as they go.
  # The paired-draw path (return_uncertainty) keeps its matrices serial.
  model_backend <- tryCatch(nm_detect_backend(model), error = function(e) NULL)
  coal_workers <- if (
    identical(model_backend, "lightgbm") && identical(plan$method, "sequential") &&
      !isTRUE(return_uncertainty)
  ) {
    .nm_resolve_cores(n_cores, n_tasks = length(plan$players) + 1L)
  } else {
    1L
  }
  value_of_many <- NULL
  if (coal_workers > 1L) {
    # A small environment, not this frame: a PSOCK worker gets the data and
    # the model, not the frame's logger and progress bar.
    worker_env <- new.env(parent = asNamespace("normet"))
    worker_env$df_work <- df_work
    worker_env$model <- model
    worker_env$resample_df <- resample_df
    worker_env$resample_pools <- resample_pools
    worker_env$conditional_on <- conditional_on
    worker_env$stratify_by <- stratify_by
    worker_env$conditional_k <- conditional_k
    worker_env$n_samples <- n_samples
    worker_env$seed <- seed
    worker_env$memory_save <- memory_save
    worker_env$cache_dir <- cache_dir
    worker_env$norm_log_flag <- isTRUE(is_log_space) && scale != "multiplicative"
    worker_env$is_mult <- scale == "multiplicative"
    worker_env$is_log_space <- is_log_space
    worker_env$dates <- df_work$date
    worker_env$normalise_method <- normalise_method
    worker_env$n_strata <- n_strata
    worker_env$return_discretisation_band <- return_discretisation_band
    stage_fun <- function(resample) {
      df_norm <- nm_normalise(
        df = df_work, model = model, resample_vars = resample,
        resample_df = resample_df, resample_pools = resample_pools,
        conditional_on = conditional_on, stratify_by = stratify_by,
        conditional_k = conditional_k, n_samples = n_samples, seed = seed,
        memory_save = memory_save, verbose = FALSE, aggregate = TRUE,
        n_cores = 1L, cache_dir = cache_dir, log_transform = norm_log_flag,
        method = normalise_method, n_strata = n_strata,
        return_discretisation_band = return_discretisation_band
      )
      vals <- .nm_align_normalised(df_norm, dates)
      if (is_mult && !is_log_space) vals <- log1p(pmax(vals, 0))
      vals
    }
    environment(stage_fun) <- worker_env
    value_of_many <- function(resamples) {
      if (verbose) log$info("Evaluating %d coalitions on %d workers.", length(resamples), coal_workers)
      cl <- parallel::makeCluster(coal_workers)
      .nm_propagate_libpaths(cl)
      on.exit(parallel::stopCluster(cl), add = TRUE)
      parallel::parLapply(cl, resamples, stage_fun)
    }
  }

  run <- .nm_with_normalise_opts(
    method = normalise_method,
    n_strata = n_strata,
    return_discretisation_band = return_discretisation_band,
    expr = .nm_run_met_attribution(
      df_work = df_work, model = model, feat_sorted = feat_sorted,
      players = plan$players, method = plan$method,
      n_permutations = n_permutations, seed = seed, verbose = verbose,
      n_samples = n_samples, resample_df = resample_df,
      resample_pools = resample_pools, conditional_on = conditional_on,
      stratify_by = stratify_by, conditional_k = conditional_k,
      memory_save = memory_save, cache_dir = cache_dir, scale = scale,
      log_transform = log_transform, is_log_space = is_log_space,
      n_cores = n_cores, include_diagnostics = include_diagnostics,
      return_uncertainty = return_uncertainty, observed = observed_series,
      value_of_many = value_of_many
    )
  )
  run$frame
}


#' Separated Long-Term Component of an Emission Decomposition
#'
#' Extract the emission decomposition's separated long-term component as a
#' level (`date_unix + emi_base`). Recurring calendar cycles (`day_julian`,
#' `weekday`, `hour`) stay in their own columns, leaving the long-term drift
#' and structural breaks ready for trend or breakpoint analysis.
#'
#' @param decom_df Data frame returned by \code{\link{nm_decom_emi}} or
#'   \code{\link{nm_decompose}(method = "emission")} containing at least
#'   \code{date_unix} and \code{emi_base} columns (and optionally \code{date}).
#'
#' @return A data frame with column \code{long_term} equal to
#'   \code{date_unix + emi_base}, preceded by \code{date} when present in
#'   \code{decom_df}. Carries attribute
#'   \code{series_name = "long-term trend (separated)"}.
#'
#' @export
nm_long_term_series <- function(decom_df) {
  if (!is.data.frame(decom_df)) {
    nm_error_data("`decom_df` must be a data frame.")
  }
  for (col in c("date_unix", "emi_base")) {
    if (!col %in% colnames(decom_df)) {
      nm_error_data(sprintf("the table has no '%s' column", col))
    }
  }
  vals <- as.numeric(decom_df[["date_unix"]]) + as.numeric(decom_df[["emi_base"]])
  if ("date" %in% colnames(decom_df)) {
    dates <- decom_df[["date"]]
    if (!inherits(dates, c("POSIXct", "POSIXlt", "Date"))) {
      dates <- suppressWarnings(as.POSIXct(dates, tz = "UTC"))
    }
    out <- data.frame(
      date = dates,
      long_term = vals,
      stringsAsFactors = FALSE
    )
  } else {
    out <- data.frame(
      long_term = vals,
      stringsAsFactors = FALSE
    )
  }
  attr(out, "series_name") <- "long-term trend (separated)"
  out
}
