#' Rolling Window Normalisation
#'
#' @description
#' Performs meteorological normalisation using a rolling window approach.
#' This allows visualizing how the normalised concentration changes over time (trend analysis).
#'
#' @param df Input data frame containing 'date', target 'value', and predictor columns.
#' @param model Pre-trained model. If NULL, a model is trained internally using the full dataset.
#' @param target Target variable name.
#' @param covariates Character vector of ALL features to be used for training the model (if model is NULL).
#' @param resample_vars Variables to be resampled (de-weathered).
#' @param resample_df Resampling pool. If NULL (default), each window draws
#'   \emph{exclusively from its own date range} -- this is what tests
#'   whether meteorological influence separates by timescale, since
#'   resampling from a fixed full-record pool at every window would make
#'   the window width irrelevant to the result. Pass an explicit data
#'   frame (e.g. another site's data) to use a single external pool
#'   globally across all windows instead (for spatial intercomparison).
#' @param split_method Split method for training (if model is NULL).
#' @param train_fraction Training fraction (if model is NULL).
#' @param backend Backend for training (if model is NULL): 'lightgbm' (default) or 'h2o'.
#' @param model_config Config for training (if model is NULL).
#' @param n_samples Number of resampling iterations per window.
#' @param window_days Width of the rolling window in days.
#' @param rolling_every Step size for the rolling window in days.
#' @param seed Random seed.
#' @param n_cores Number of CPU cores for H2O initialisation.
#' @param max_mem_size Maximum memory for H2O (e.g., "16G"). If NULL, auto-detected.
#' @param memory_save Save memory during normalisation?
#' @param verbose Print progress?
#' @param log_transform Fit and normalise on the `log1p` scale.
#' @param back_transform `"geometric"` (default), `"arithmetic"`, or
#'   `"smearing"`; see \code{\link{nm_normalise_lgb}}.
#' @param smearing_factor Optional Duan smearing factor for
#'   `back_transform = "smearing"`.
#' @param stratify_by,conditional_k,conditional_on,resample_pools,sampling,block_hours,paired
#'   Forwarded to every \code{\link{nm_normalise}} call.
#' @param cache_dir Optional on-disk cache directory for normalisation.
#' @param include_summary If TRUE, add `rolling_mean`, `rolling_std`, and
#'   `n_windows` across the window columns.
#' @param refit_per_window If TRUE, refit a model inside every window that
#'   has at least `max(20, min_pool_rows)` rows, instead of using the
#'   full-record model.
#' @param min_pool_rows Windows with fewer rows than this are counted and a
#'   warning reports how many of them there were. Default 30.
#' @param method,n_strata,return_discretisation_band Fast-track integration
#'   controls forwarded to every \code{\link{nm_normalise}} call.
#'
#' @return A data frame with one row per timestamp and one column per rolling
#'   window, containing the normalised (de-weathered) values for that window.
#'   With `include_summary = TRUE`, also includes the three summary columns.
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
#'   roll <- nm_rolling(
#'     build$df_prep, model = build$model, covariates = predictors,
#'     resample_vars = covariates, window_days = 4, rolling_every = 8,
#'     n_samples = 1, n_cores = 1, verbose = FALSE
#'   )
#'   head(roll)
#' }
#' }
#'
#' @export
nm_rolling <- function(df,
                       model = NULL,
                       target = "value",
                       covariates = NULL,
                       resample_vars = NULL,
                       resample_df = NULL,
                       split_method = "random",
                       train_fraction = 0.75,
                       backend = "lightgbm",
                       model_config = NULL,
                       n_samples = 300,
                       window_days = 14,
                       rolling_every = 7,
                       seed = 7654321,
                       n_cores = NULL,
                       max_mem_size = NULL,
                       memory_save = FALSE,
                       verbose = TRUE,
                       log_transform = FALSE,
                       back_transform = "geometric",
                       smearing_factor = NULL,
                       stratify_by = NULL,
                       conditional_k = NULL,
                       conditional_on = NULL,
                       resample_pools = NULL,
                       sampling = "iid",
                       block_hours = NULL,
                       paired = FALSE,
                       cache_dir = NULL,
                       include_summary = FALSE,
                       refit_per_window = FALSE,
                       min_pool_rows = 30,
                       method = "auto",
                       n_strata = 160L,
                       return_discretisation_band = FALSE) {

  log <- nm_get_logger("analysis.rolling")
  nm_require("data.table")
  method_spec <- .nm_validate_normalise_method(method, n_strata)
  method <- method_spec$method
  n_strata <- method_spec$n_strata
  return_discretisation_band <- isTRUE(return_discretisation_band)

  # --- 1. Setup & Validation ---
  df <- data.table::as.data.table(nm_process_date(df))
  if (!"date" %in% names(df)) stop("Input `df` must contain a 'date' column.")
  if (!target %in% names(df)) stop(sprintf("`df` does not contain the target column '%s'.", target))
  df <- df[!is.na(date)]
  data.table::setorder(df, date)
  if (target != "value") df[, value := get(target)]

  # Default resample pool: window-local (drawn exclusively from each
  # window's own date range), matching nm_rolling's documented design --
  # this is what actually tests whether meteorological influence separates
  # by timescale, since a full-record pool would make window width
  # irrelevant to the resampled distribution. If the caller passes an
  # explicit `resample_df` (e.g. an external site's data for spatial
  # intercomparison), that pool is used globally across all windows instead.
  use_local_resample_pool <- is.null(resample_df)
  if (!use_local_resample_pool) {
    resample_df <- data.table::as.data.table(nm_process_date(resample_df))
  }

  set.seed(seed)
  df_work <- data.table::copy(df)
  if (isTRUE(log_transform)) {
    df_work <- data.table::as.data.table(nm_log1p_target(df_work, "value"))
  }

  # Initialize Backend (Resource Management)
  if (backend == "h2o") {
    nm_init_h2o(n_cores = n_cores, max_mem_size = max_mem_size, verbose = verbose)
  }

  # --- 2. Model Training (Auto-Train) ---
  if (is.null(model)) {
    if (is.null(covariates) || length(covariates) == 0) {
      stop("When `model` is NULL you must provide `covariates` for training.")
    }
    if (verbose) log$info("No model provided. Training new model on full dataset...")
    build_results <- nm_build_model(
      df = df_work,
      target = "value",
      backend = backend,
      covariates = covariates,
      split_method = split_method,
      train_fraction = train_fraction,
      model_config = model_config,
      seed = seed,
      verbose = verbose
    )
    df_work <- data.table::as.data.table(build_results$df_prep)
    model <- build_results$model
  }

  covariates_resolved <- covariates
  if (is.null(covariates_resolved)) {
    covariates_resolved <- tryCatch(nm_extract_features(model), error = function(e) NULL)
    if (is.null(covariates_resolved)) {
      stop("`covariates` must be provided, or the model must expose features.")
    }
  }
  resample_vars_resolved <- resample_vars
  if (is.null(resample_vars_resolved)) {
    resample_vars_resolved <- covariates_resolved[
      !vapply(covariates_resolved, .nm_is_time_feature, logical(1))
    ]
  }

  # --- 3. Rolling Window Calculation ---
  day_floor <- lubridate::floor_date(df_work$date, "day")
  min_day <- min(day_floor, na.rm = TRUE)
  max_day <- max(day_floor, na.rm = TRUE)
  last_start <- max_day - lubridate::days(window_days - 1)
  if (last_start < min_day) {
    stop("Window is larger than the entire time span of `df`.")
  }
  start_days <- seq(from = min_day, to = last_start,
                     by = paste(rolling_every, "days"))

  if (length(start_days) == 0) {
    log$warn("Dataset is too short for the requested window_days.")
    return(data.frame())
  }

  # --- Calculate Zero-Padding Width ---
  # Two digits at least, as normet-py names them (window_01, ...); wider where the
  # count needs it (150 windows: window_001, window_010, ...), so the names sort in order.
  pad_width <- max(2L, nchar(as.character(length(start_days))))
  id_fmt <- paste0("window_%0", pad_width, "d")

  if (verbose) {
    log$info("Processing %d rolling windows (Window: %d days, Step: %d days).",
             length(start_days), window_days, rolling_every)
    pb <- progress::progress_bar$new(
      format = "  Rolling [:bar] :percent | Window :current/:total | ETA: :eta",
      total = length(start_days), clear = FALSE, width = 80
    )
  }

  rolling_results_list <- vector("list", length(start_days))
  data.table::setkey(df_work, date)
  small_pools <- 0L

  for (i in seq_along(start_days)) {
    .nm_progress_report(i - 1, length(start_days))
    ds <- start_days[i]
    de <- ds + lubridate::days(window_days)
    dfa <- df_work[date >= ds & date < de]
    if (nrow(dfa) < 2) {
      if (verbose) log$info("window %d skipped (not enough rows).", i)
      if (verbose && exists("pb")) pb$tick()
      next
    }
    if (nrow(dfa) < min_pool_rows) small_pools <- small_pools + 1L

    tryCatch(
      {
        win_model <- model
        if (isTRUE(refit_per_window) && nrow(dfa) >= max(20, min_pool_rows)) {
          win_model <- nm_build_model(
            df = as.data.frame(dfa), target = "value",
            backend = backend, covariates = covariates_resolved,
            split_method = split_method, train_fraction = train_fraction,
            model_config = model_config, seed = seed + i * 997,
            verbose = FALSE
          )$model
        }

        dfar <- .nm_progress_part(i - 1, length(start_days), nm_normalise(
          df = dfa,
          model = win_model,
          resample_vars = resample_vars_resolved,
          resample_df = if (use_local_resample_pool) dfa else resample_df,
          resample_pools = resample_pools,
          conditional_on = conditional_on,
          stratify_by = stratify_by,
          conditional_k = conditional_k,
          n_samples = n_samples,
          replace = TRUE,
          aggregate = TRUE,
          seed = seed + i,
          memory_save = memory_save,
          verbose = FALSE,
          log_transform = log_transform,
          back_transform = back_transform,
          smearing_factor = smearing_factor,
          sampling = sampling,
          block_hours = block_hours,
          paired = paired,
          cache_dir = cache_dir,
          method = method,
          n_strata = n_strata,
          return_discretisation_band = return_discretisation_band
        ))

        res_dt <- data.table::as.data.table(dfar)
        pick <- if (!is.null(paired) && !identical(paired, FALSE) &&
                    "paired" %in% names(res_dt)) "paired" else "normalised"
        window_id_str <- sprintf(id_fmt, i)
        rolling_results_list[[i]] <- data.table::data.table(
          date = res_dt$date, value = res_dt[[pick]],
          window_id = window_id_str
        )
      },
      error = function(e) {
        log$warn("Window %d (%s) failed: %s", i, as.character(ds), e$message)
      })
    if (verbose && exists("pb")) pb$tick()
  }

  if (small_pools > 0) {
    log$warn(paste0("%d/%d rolling window(s) had fewer than min_pool_rows=%d rows ",
                     "in their local resample pool."),
             small_pools, length(start_days), as.integer(min_pool_rows))
  }

  # --- 4. Aggregation ---
  rolling_results_list <- rolling_results_list[!sapply(rolling_results_list, is.null)]

  if (length(rolling_results_list) == 0) {
    log$warn("No rolling windows were successfully processed.")
    return(data.frame())
  }

  if (verbose) log$info("Aggregating results into wide format...")
  combined_long <- data.table::rbindlist(rolling_results_list)
  combined_wide <- data.table::dcast(combined_long, date ~ window_id, value.var = "value")
  data.table::setorder(combined_wide, date)

  if (isTRUE(include_summary)) {
    win_cols <- setdiff(names(combined_wide), "date")
    if (length(win_cols) > 0) {
      vals <- as.matrix(combined_wide[, win_cols, with = FALSE])
      combined_wide[, rolling_mean := rowMeans(vals, na.rm = TRUE)]
      combined_wide[, rolling_std := apply(vals, 1L, stats::sd, na.rm = TRUE)]
      combined_wide[, n_windows := as.integer(rowSums(!is.na(vals)))]
    } else {
      combined_wide[, `:=`(rolling_mean = NA_real_, rolling_std = NA_real_,
                            n_windows = 0L)]
    }
  }

  data.table::setDF(combined_wide)
  combined_wide
}
