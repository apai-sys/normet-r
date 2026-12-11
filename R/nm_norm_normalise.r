#' Format a quantile probability as a column name (e.g. 0.025 -> "q025")
#'
#' Mirrors normet-py's \code{_format_quantile_name} so quantile column names
#' match exactly across languages.
#'
#' @keywords internal
.nm_format_quantile_name <- function(q) {
  q <- as.numeric(q)
  if (length(q) != 1L || is.na(q) || !is.finite(q) || q < 0 || q > 1) {
    stop("Quantile must be in [0,1]: got ", q)
  }
  sprintf("q%03d", round(q * 1000))
}

#' Format a Vector of Quantiles as Column Names, Refusing Collisions
#'
#' Mirrors normet-py's \code{_quantile_column_names}: quantile column names keep
#' three decimals of a percent (\code{q025}, \code{q500}, \code{q975}), so two
#' distinct quantiles closer than 0.001 apart can format to the same column.
#' Refuses collisions upfront instead of silently dropping a requested band.
#'
#' @keywords internal
.nm_quantile_column_names <- function(quantiles) {
  qs <- as.numeric(quantiles)
  names_out <- character(length(qs))
  seen <- list()
  for (i in seq_along(qs)) {
    q <- qs[i]
    nm <- .nm_format_quantile_name(q)
    prev <- seen[[nm]]
    if (!is.null(prev) && !identical(prev, q)) {
      stop(sprintf(
        paste0(
          "Quantiles %s and %s both format to the column name '%s' ",
          "(quantile names keep three decimals of a percent). ",
          "Request quantiles at least 0.001 apart -- e.g. 0.05 and 0.06 ",
          "rather than 0.05 and 0.0501 -- or ask for one of them."
        ),
        format(prev), format(q), nm
      ))
    }
    seen[[nm]] <- q
    names_out[i] <- nm
  }
  names_out
}


#' Generate a Resampled Data Frame (data.table version)
#'
#' Variables that are columns of a `resample_pools` pool are drawn from that
#' pool (whole rows, independently of `resample_df`); the rest from
#' `resample_df`. See \code{\link{nm_normalise_lgb}}'s `resample_pools`.
#'
#' The optional arguments select the v2 sampling schemes; their defaults
#' reproduce the historical iid draw bit for bit. `block_mode = "markov"`
#' joins successive blocks along the pool's z-scored states, and `z_pool_map`
#' supplies those states per stream (they are derived from the pool when it is
#' absent).
#'
#' @keywords internal
nm_generate_resampled <- function(df, resample_vars, replace, seed, resample_df,
                                  resample_pools = NULL,
                                  df_strata = NULL, pool_strata_map = NULL,
                                  knn_map = NULL, sampling = "iid",
                                  block_hours = NULL, block_mode = "independent",
                                  z_pool_map = NULL, base_seed = NULL,
                                  sample_pos = 0L) {
  # Runs on parallel workers, which may not have the package namespace, so the
  # pool logic stays inline rather than calling other package internals.
  if (length(block_mode) != 1L || is.na(block_mode) ||
      !block_mode %in% c("independent", "markov")) {
    stop(sprintf(
      "`block_mode` must be 'independent' or 'markov', got '%s'.",
      paste(block_mode, collapse = ", ")
    ))
  }
  df <- data.table::as.data.table(df)
  resample_df <- data.table::as.data.table(resample_df)
  # A pool draws with set.seed((seed + h * 1000003) %% 2147483647), h a hash of
  # its name, so its draws depend neither on which of its variables are
  # resampled -- they stay paired across nm_decom_met's calls -- nor on what
  # other pools there are. h is never 0, which would be resample_df's stream;
  # that keeps set.seed(seed), so draws without pools are unchanged.
  pool_draws <- list()
  claimed <- character(0)
  for (name in sort(names(resample_pools))) {
    cols <- intersect(resample_vars, colnames(resample_pools[[name]]))
    if (length(cols) == 0) next
    h <- 0
    for (byte in as.integer(charToRaw(enc2utf8(name)))) h <- (h * 257 + byte) %% 2147483647
    pool_draws[[length(pool_draws) + 1L]] <- list(stream = max(h, 1), cols = cols,
                                                 pool = resample_pools[[name]])
    claimed <- c(claimed, cols)
  }
  base_vars <- setdiff(resample_vars, claimed)

  missing_cols <- setdiff(base_vars, colnames(resample_df))
  if (length(missing_cols) > 0) {
    stop("`resample_df` is missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  b_seed <- if (is.null(base_seed)) as.integer(seed) else as.integer(base_seed)
  draw_stream <- function(stream, pool, cols) {
    p_strata <- if (!is.null(pool_strata_map)) pool_strata_map[[as.character(stream)]] else NULL
    knn_spec <- if (!is.null(knn_map)) knn_map[[as.character(stream)]] else NULL
    z_pool <- if (!is.null(z_pool_map)) z_pool_map[[as.character(stream)]] else NULL
    if (is.null(z_pool) && identical(block_mode, "markov") &&
        !is.null(block_hours) && block_hours > 1) {
      pool_values <- if (data.table::is.data.table(pool)) {
        as.data.frame(pool[, cols, with = FALSE])
      } else {
        as.data.frame(pool)[, cols, drop = FALSE]
      }
      z_pool <- .nm_standardize_pool_matrix(pool_values)
    }
    # The Markov-bridge arguments are forwarded only for block draws. A
    # `pkgload::load_all()` test may run this function on a PSOCK worker whose
    # installed namespace predates them; plain iid draws then keep the
    # historical argument set and resolve against either namespace.
    args <- list(
      stream = stream, draw_seed = seed, base_seed = b_seed,
      sample_pos = as.integer(sample_pos), n_pool = nrow(pool),
      n_rows = nrow(df), replace = replace, sampling = sampling,
      block_hours = block_hours, df_strata = df_strata,
      pool_strata = p_strata, knn_spec = knn_spec
    )
    if (!is.null(block_hours) && block_hours > 1) {
      args$block_mode <- block_mode
      args$z_pool <- z_pool
    }
    do.call(.nm_draw_sample_indices, args)
  }

  # Build output by combining static columns + freshly sampled columns.
  # Avoids a full copy(df) followed by immediate overwrite of resample_vars.
  static_cols <- setdiff(colnames(df), resample_vars)
  out <- data.table::data.table(
    df[, (static_cols), with = FALSE],
    seed = seed
  )
  if (length(base_vars) > 0) {
    idx <- draw_stream(0, resample_df, base_vars)
    for (col in base_vars) data.table::set(out, j = col, value = resample_df[[col]][idx])
  }
  for (d in pool_draws) {
    idx <- draw_stream(d$stream, d$pool, d$cols)
    for (col in d$cols) data.table::set(out, j = col, value = d$pool[[col]][idx])
  }

  # Restore original column order (static cols first, then resample vars, seed appended)
  orig_order <- c(intersect(colnames(df), c(static_cols, resample_vars)), "seed")
  data.table::setcolorder(out, intersect(orig_order, colnames(out)))

  return(out)
}


# Validate `resample_pools` once, on the main process, before any worker runs.
# `predictors` are the model's features: a pool none of whose columns is one
# can never serve anything -- almost certainly a misspelt or wrongly subset
# frame, which would otherwise be ignored in silence.
.nm_check_resample_pools <- function(resample_pools, predictors) {
  if (is.null(resample_pools)) return(invisible(NULL))
  if (!is.list(resample_pools) || is.data.frame(resample_pools) || length(resample_pools) == 0 ||
      is.null(names(resample_pools)) || any(!nzchar(names(resample_pools))) ||
      anyDuplicated(names(resample_pools))) {
    stop("`resample_pools` must be a named list of data frames, e.g. list(transport = clean[, traj_cols]).")
  }
  owner <- character(0)
  for (name in names(resample_pools)) {
    pool <- resample_pools[[name]]
    if (!is.data.frame(pool)) {
      stop(sprintf("resample pool '%s' must be a data frame, got %s.", name, class(pool)[1]))
    }
    cols <- intersect(colnames(pool), predictors)
    if (length(cols) == 0) {
      stop(sprintf(paste0(
        "resample pool '%s' has no model feature among its columns (%s); a pool's ",
        "columns name the variables drawn from it."),
        name, paste(utils::head(colnames(pool), 6), collapse = ", ")))
    }
    if (nrow(pool) == 0) stop(sprintf("resample pool '%s' has no rows to draw from.", name))
    twice <- intersect(cols, names(owner))
    if (length(twice) > 0) {
      stop(sprintf(paste0(
        "variable '%s' is a column of two resample pools ('%s' and '%s'); each variable ",
        "is drawn from exactly one pool."), twice[1], owner[[twice[1]]], name))
    }
    owner[cols] <- name
  }
  invisible(NULL)
}


#' Normalise a Time Series Using a Trained Model
#'
#' \code{nm_normalise} is a high-level wrapper that deweathers a time series. It
#' dispatches to a specific implementation based on the model's backend attribute.
#'
#' @param df The input data frame.
#' @param model The trained model object.
#' @param verbose Logical. If TRUE, prints dispatch info. Default is TRUE.
#' @param cache_dir Character. Directory for on-disk result caching (a
#'        \code{\link{nm_make_cache}}-style location, keyed via
#'        \code{\link{nm_config_hash}}/\code{\link{nm_dataframe_hash}}/
#'        \code{\link{nm_model_hash}}). If NULL (default), caching is
#'        disabled. Useful since \code{\link{nm_decompose}} calls
#'        \code{nm_normalise} once per fixed time-variable/meteorological
#'        feature, each a full Monte Carlo resample-and-predict over
#'        \code{n_samples} draws. The model is fingerprinted via
#'        \code{nm_model_hash}, so a re-fit model (even with identical data
#'        and config) correctly invalidates the cache.
#' @param log_transform Logical. Default FALSE. When TRUE, \code{df} and the
#'        model are on the \code{log1p} scale (a fit made with
#'        \code{nm_do_all(log_transform = TRUE)}) and every numeric column of
#'        the result -- \code{observed}, \code{normalised} and the quantiles --
#'        is back-transformed through \code{expm1} before it is returned, so
#'        the output is in the original units and non-negative by construction
#'        (\code{\link{nm_expm1_columns}}). The flag joins the cache key, as
#'        the result's scale is part of what is cached.
#' @param control_variates Logical. Default FALSE. When TRUE (and
#'        \code{aggregate=TRUE}), a zero-mean linear control variate built
#'        from the resampled numeric covariates and their conditional pool
#'        expectation is subtracted from every draw, reducing Monte Carlo
#'        variance without bias. Non-default values join the cache key.
#'        See \code{\link{nm_normalise_lgb}}.
#' @param block_mode \code{"independent"} (default) or \code{"markov"}; how
#'        successive contiguous weather blocks are joined when
#'        \code{block_hours > 1}. Non-default values join the cache key.
#'        See \code{\link{nm_normalise_lgb}}.
#' @param method Integration method: \code{"auto"} (default; selects
#'        deterministic stratified quantisation when compatible and falls back
#'        to Monte Carlo otherwise), \code{"fast"} / \code{"quantized"}, or
#'        \code{"mc"}. Non-default values join the cache key.
#' @param n_strata Integer >= 2 (default 160L). Number of tail-refined weather
#'        strata used by the fast-track integrator. Non-default values join the
#'        cache key.
#' @param return_discretisation_band Logical. Default FALSE. When TRUE on the
#'        fast track, appends a per-date \code{discretisation_band} sensitivity
#'        column. Joins the cache key when TRUE.
#' @param ... Additional arguments passed to the implementation function
#'        (e.g., `n_samples`, `aggregate`, `resample_vars` for H2O).
#'
#' @return A data frame containing the normalised results.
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
#'   norm <- nm_normalise(
#'     build$df_prep, build$model,
#'     resample_vars = covariates, n_samples = 5, n_cores = 1, verbose = FALSE
#'   )
#'   head(norm)
#' }
#' }
#'
#' @export
nm_normalise <- function(df, model, verbose = TRUE, cache_dir = NULL, log_transform = FALSE,
                         control_variates = FALSE, block_mode = "independent",
                         method = "auto", n_strata = 160L,
                         return_discretisation_band = FALSE, ...) {
  log <- nm_get_logger("analysis.normalise")

  if (missing(method) && !is.null(.nm_normalise_scoped_opts$method)) {
    method <- .nm_normalise_scoped_opts$method
  }
  if (missing(n_strata) && !is.null(.nm_normalise_scoped_opts$n_strata)) {
    n_strata <- .nm_normalise_scoped_opts$n_strata
  }
  if (missing(return_discretisation_band) &&
      !is.null(.nm_normalise_scoped_opts$return_discretisation_band)) {
    return_discretisation_band <- .nm_normalise_scoped_opts$return_discretisation_band
  }

  # Validate before the cache lookup: a cached entry written while a markov
  # call without a usable block length was accepted must not bypass the
  # refusal the engine now gives, and colliding quantiles fail upfront.
  dots_early <- list(...)
  block_mode <- .nm_block_mode(block_mode)
  .nm_validate_markov_blocks(block_mode, dots_early$block_hours)
  method_spec <- .nm_validate_normalise_method(method, n_strata)
  method <- method_spec$method
  n_strata <- method_spec$n_strata
  return_discretisation_band <- isTRUE(return_discretisation_band)
  if (!is.null(dots_early$return_quantiles) && length(dots_early$return_quantiles) > 0L) {
    .nm_quantile_column_names(dots_early$return_quantiles)
  }

  # --- 0. Optional Cache Check ---
  cache_key <- NULL
  if (!is.null(cache_dir)) {
    dots <- dots_early
    resample_vars <- dots$resample_vars
    resample_pool <- if (!is.null(dots$resample_df)) dots$resample_df else df
    # sort(): nm_dataframe_hash() serialises the selected columns via as.list(),
    # which carries column order, so an unsorted selection makes the same set of
    # columns hash differently. Canonicalising here is what actually lets a
    # reordered call hit the cache -- sorting the argument list alone (below) is
    # not enough. Include "set" when present: smearing chooses residuals by split.
    key_cols <- sort(intersect(unique(c(resample_vars, "value", "date", "set")), colnames(df)))
    # Strata and conditional filters change which pool rows are eligible, so
    # their columns (and a pool's own dates, when month/season are derived
    # from them) join the pool hash. `date` joins only when it is needed.
    strat_cols <- .nm_parse_stratify_by(dots$stratify_by)
    derived_strata_cols <- if (length(intersect(c("month", "season"), strat_cols)) > 0) {
      "date"
    } else {
      character(0)
    }
    resample_key_cols <- sort(intersect(
      unique(c(
        if (!is.null(resample_vars)) resample_vars else colnames(resample_pool),
        strat_cols,
        names(dots$conditional_on),
        derived_strata_cols
      )),
      colnames(resample_pool)
    ))
    # Canonicalise the key inputs so that logically identical calls hash alike
    # (kept in step with normet-py's analysis/normalise.py):
    #   * drop `n_cores` -- it changes only how the work is scheduled, never the
    #     result, so it must not force a recompute;
    #   * sort `resample_vars`/`covariates` -- the result depends on which
    #     variables are involved, not on the order they are listed in. Callers
    #     that reach the same set by a different route (nm_decom_met's shrinking
    #     sublist of a feature-importance order) otherwise miss every time.
    #     Only these two are sorted: order-bearing arguments such as
    #     `variable_order` must stay order-sensitive or distinct decompositions
    #     would collide;
    #   * sort by argument name -- `list(...)` preserves call order, so the same
    #     call written with its arguments in a different order hashed differently.
    key_dots <- dots[setdiff(names(dots), c("resample_df", "resample_pools", "n_cores"))]
    for (.v in intersect(c("resample_vars", "covariates"), names(key_dots))) {
      if (is.character(key_dots[[.v]])) key_dots[[.v]] <- sort(key_dots[[.v]])
    }
    if (length(strat_cols) > 0) {
      strata_df <- data.frame(
        .s = .nm_extract_strata(df, strat_cols, label = "df"),
        stringsAsFactors = FALSE
      )
      key_dots$.strat_cols <- strat_cols
      key_dots$.strata_hash <- nm_dataframe_hash(
        strata_df, cols = ".s", include_index = FALSE
      )
    }
    if (length(key_dots) && !is.null(names(key_dots)) && all(nzchar(names(key_dots)))) {
      key_dots <- key_dots[order(names(key_dots))]
    }
    # Extra pools join the key only when given, so keys of runs without them --
    # and the caches already on disk -- are unchanged.
    pools <- dots$resample_pools
    pool_keys <- lapply(sort(names(pools)), function(nm) {
      list(nm, nm_dataframe_hash(pools[[nm]], cols = sort(colnames(pools[[nm]])),
                                 include_index = FALSE))
    })
    # The normalise options added after the v2 port join the key only when they
    # are not at their default, so a default call keeps the key -- and the
    # caches already on disk -- it had before the options existed. Mirrors
    # normet-py's conditional option list in its own cache key.
    option_key <- list()
    if (isTRUE(control_variates)) option_key$control_variates <- TRUE
    if (!identical(block_mode, "independent")) option_key$block_mode <- block_mode
    if (!identical(method, "auto")) option_key$method <- method
    if (!identical(n_strata, 160L)) option_key$n_strata <- n_strata
    if (isTRUE(return_discretisation_band)) option_key$discretisation_band <- TRUE
    cache_key <- do.call(nm_config_hash, c(
      list(
        key_dots,
        log_transform,
        nm_dataframe_hash(df, cols = key_cols, include_index = FALSE),
        nm_dataframe_hash(resample_pool, cols = resample_key_cols, include_index = FALSE),
        nm_model_hash(model)
      ),
      if (length(option_key)) list(option_key),
      if (length(pool_keys)) list(pool_keys)
    ))
    cached <- nm_cache_load(cache_dir, cache_key)
    if (!is.null(cached)) {
      if (verbose) log$info("normalise() cache hit (%s).", cache_key)
      return(cached)
    }
    if (verbose) log$info("normalise() cache miss (%s). Computing...", cache_key)
  }

  # --- 1. Backend Detection + Dispatch ---
  model_backend <- nm_detect_backend(model)
  if (!is.null(model_backend) && startsWith(model_backend, "h2o")) {
    if (verbose) log$info("Dispatching to H2O backend for normalisation.")
    result <- nm_normalise_h2o(
      df = df, model = model, verbose = verbose,
      log_transform = log_transform, control_variates = control_variates,
      block_mode = block_mode, method = method, n_strata = n_strata,
      return_discretisation_band = return_discretisation_band, ...
    )

  } else if (!is.null(model_backend) && model_backend == "lightgbm") {
    if (verbose) log$info("Dispatching to lightgbm backend for normalisation.")
    result <- nm_normalise_lgb(
      df = df, model = model, verbose = verbose,
      log_transform = log_transform, control_variates = control_variates,
      block_mode = block_mode, method = method, n_strata = n_strata,
      return_discretisation_band = return_discretisation_band, ...
    )

  } else {
    backend_name <- if (is.null(model_backend)) "NULL" else model_backend
    err_msg <- paste("Unsupported or unidentified model backend for normalisation:", backend_name)
    log$error(err_msg)
    stop(err_msg)
  }

  # The backends return the result in the original units: log_transform and
  # back_transform are resolved inside the shared engine, before any caching.

  # --- 2. Optional Cache Save ---
  if (!is.null(cache_dir) && !is.null(cache_key)) {
    nm_cache_save(cache_dir, cache_key, result)
    if (verbose) log$info("normalise() result cached to '%s'.", cache_dir)
  }

  result
}


#' Normalise Data using an H2O Model (Auto-Feature Detection)
#'
#' @description
#' `nm_normalise_h2o` performs meteorological normalisation (deweathering) using a trained H2O model.
#'
#' **Key Features:**
#' \enumerate{
#'   \item **Auto-Feature Detection**: Automatically extracts predictor names from the H2O model.
#'   \item **Resource Optimized**: Automatically restricts R side parallelism to 2 cores to reserve CPU/RAM for H2O.
#'   \item **Memory Safety**: Uses "Auto-Batching" to chunk data and prevent H2O timeouts.
#'   \item **Smart Disk Offloading**: Automatically switches to disk (Parquet) if output > 50M rows.
#' }
#'
#' @param df The input data frame or data.table. Must contain a 'date' column.
#' @param model The trained H2O model object (class `H2OModel`).
#' @param resample_vars A character vector of variables to be resampled.
#'        If NULL, defaults to all model features excluding time components.
#' @param n_samples Integer. Total number of resampling iterations (e.g., 300 or 1000).
#' @param samples_per_batch Integer or NULL. Auto-calculated if NULL.
#' @param replace Logical. Whether to sample weather conditions with replacement. Default is TRUE.
#' @param aggregate Logical. TRUE returns mean per date; FALSE returns all simulations.
#' @param seed Integer. Random seed for reproducibility.
#' @param resample_df External data frame to sample weather from. If NULL, `df` is used.
#' @param memory_save Logical. If TRUE, enables aggressive GC and strict batching.
#' @param verbose Logical. If TRUE, prints detailed logs.
#' @param output_dir Character (Optional). Directory for disk offloading.
#' @param file_format Character. "parquet", "csv", or "rds". Default "parquet".
#' @param n_cores Integer or NULL. If provided, overrides the conservative
#'        default of 2 R-side resampling workers, which exists to leave the rest
#'        of the machine to H2O. Ignored if \code{cl} is supplied.
#' @param cl Optional existing parallel cluster object. It is registered with
#'   \pkg{foreach} for the call and left registered afterwards; a cluster made
#'   by the function itself is stopped and the sequential backend restored.
#' @param resample_pools Named list of data frames, or NULL (default): extra
#'   pools some resampled variables are drawn from instead of
#'   \code{resample_df}; see \code{\link{nm_normalise_lgb}}.
#' @param conditional_on,conditional_k,stratify_by,back_transform,smearing_factor,return_mc_se,paired,paired_floor,sampling,block_hours,block_mode,control_variates,log_transform,method,n_strata,return_discretisation_band
#'   v2 and fast-track options, forwarded to the shared normalisation engine;
#'   see \code{\link{nm_normalise_lgb}} for their meaning.
#'
#' @return A data frame (if aggregated or small raw) or file paths (if disk offloading).
#' @export
nm_normalise_h2o <- function(df, model, resample_vars = NULL,
                             n_samples = 300, samples_per_batch = NULL,
                             replace = TRUE, aggregate = TRUE, seed = 7654321,
                             resample_df = NULL, memory_save = TRUE, verbose = TRUE,
                             output_dir = NULL, file_format = "parquet",
                             n_cores = NULL, cl = NULL, resample_pools = NULL,
                             conditional_on = NULL, conditional_k = NULL,
                             stratify_by = NULL, back_transform = "geometric",
                             smearing_factor = NULL, return_mc_se = FALSE,
                             paired = FALSE, paired_floor = 1e-6,
                             sampling = "iid", block_hours = NULL,
                             block_mode = "independent",
                             control_variates = FALSE,
                             log_transform = FALSE,
                             method = "auto", n_strata = 160L,
                             return_discretisation_band = FALSE) {

  log <- nm_get_logger("analysis.normalise.h2o")
  nm_require("h2o", hint = "install.packages('h2o')")
  nm_require("data.table", hint = "install.packages('data.table')")

  # --- 1. Auto-Detect Feature Names ---
  # H2O models store the predictor names in the @parameters$x slot.
  if (inherits(model, "H2OModel")) {
    predictors <- model@parameters$x
    if (is.null(predictors) || length(predictors) == 0) {
      try(
        {
          predictors <- h2o::h2o.varimp(model)$variable
        },
        silent = TRUE)
    }
    if (is.null(predictors) || length(predictors) == 0) {
      stop("Could not auto-detect feature names from the H2O model. Is the model object valid?")
    }
  } else {
    stop("The provided 'model' argument is not a valid H2OModel object.")
  }

  if (verbose) log$info("Auto-detected %d features from the model.", length(predictors))
  .nm_check_resample_pools(resample_pools, predictors)

  # --- 2. Validation & Format Setup ---
  file_format <- match.arg(file_format, c("parquet", "csv", "rds"))
  if (file_format == "parquet" && !aggregate && !is.null(output_dir)) {
    nm_require("arrow", hint = "install.packages('arrow')")
  }

  df <- data.table::as.data.table(df)
  if (!is.null(resample_df)) resample_df <- data.table::as.data.table(resample_df)

  # Helper to sanitize categorical columns
  sanitize_dt_inplace <- function(dt, name_tag) {
    cat_cols <- names(dt)[sapply(dt, function(x) is.factor(x) || is.character(x))]
    cat_cols <- intersect(cat_cols, predictors)
    if (length(cat_cols) > 0) {
      if (verbose) log$info("Sanitizing %d categorical columns in '%s'...", length(cat_cols), name_tag)
      for (col in cat_cols) {
        if (any(is.na(dt[[col]]))) dt[is.na(get(col)), (col) := "Missing"]
        if (!is.factor(dt[[col]])) dt[, (col) := as.factor(get(col))]
      }
    }
  }

  sanitize_dt_inplace(df, "input df")
  if (!is.null(resample_df)) sanitize_dt_inplace(resample_df, "resample_df")

  # Legacy safety valve: a raw (aggregate = FALSE) table of more than 50
  # million rows is written to disk batch by batch instead of held in RAM.
  if (!aggregate && is.null(output_dir)) {
    total_predicted_rows <- as.numeric(nrow(df)) * as.numeric(n_samples)
    if (total_predicted_rows > 50 * 10^6) {
      output_dir <- file.path(
        getwd(), paste0("simulated_batches_", format(Sys.time(), "%Y%m%d_%H%M%S"))
      )
      if (verbose) {
        log$warn("High RAM Usage Projected! Switching to disk offloading at '%s'.", output_dir)
      }
    }
  }
  if (!is.null(output_dir) && verbose) {
    log$info("Disk Offloading ON: Saving results to '%s'.", output_dir)
  }

  .nm_normalise_engine(
    df = df, model = model, predictors = predictors,
    predict_fn = function(newdata) nm_predict_h2o(model, newdata, verbose = FALSE),
    resample_vars = resample_vars, n_samples = n_samples, replace = replace,
    aggregate = aggregate, seed = seed, resample_df = resample_df,
    memory_save = memory_save, verbose = verbose, n_cores = n_cores,
    resample_pools = resample_pools,
    conditional_on = conditional_on, conditional_k = conditional_k,
    stratify_by = stratify_by, back_transform = back_transform,
    smearing_factor = smearing_factor, return_mc_se = return_mc_se,
    paired = paired, paired_floor = paired_floor, sampling = sampling,
    block_hours = block_hours, block_mode = block_mode,
    control_variates = control_variates, log_transform = log_transform,
    batch_size = samples_per_batch, cl = cl, cores_limit = 2L,
    output_dir = if (!aggregate) output_dir else NULL,
    file_format = file_format,
    method = method, n_strata = n_strata,
    return_discretisation_band = return_discretisation_band
  )
}


#' Normalise Data Using a lightgbm Model (In-Process, No JVM)
#'
#' A lightweight normalisation path for lightgbm models. Unlike the H2O path,
#' all resampling and prediction happens in the R process — no serialization,
#' no JVM overhead.
#'
#' @param df Input data frame or data.table. Must contain a \code{date} column.
#' @param model A lightgbm Booster object with attribute \code{backend = "lightgbm"}.
#' @param resample_vars Character vector of variables to resample.
#'   If NULL, uses \code{model$feature_names} minus time variables.
#' @param n_samples Number of resampling iterations. Default 300.
#' @param replace Sample with replacement. Default TRUE.
#' @param aggregate If TRUE (default), returns mean per date.
#'   If FALSE, returns all iterations (one row per sample).
#' @param seed Random seed. Default 7654321.
#' @param resample_df External pool to sample from. If NULL, uses \code{df}.
#' @param memory_save If TRUE, processes in smaller batches. Default TRUE.
#' @param verbose Logical. Default TRUE.
#' @param n_cores Integer or NULL. Number of parallel workers for resampling.
#'   If NULL, uses at most 4, and at most one fewer than the cores this process
#'   is actually allowed to use (which respects a batch scheduler's allocation
#'   or a container's CPU quota, not just the machine's size). Never exceeds the
#'   number of resamples in a batch either way.
#' @param return_quantiles Numeric vector of probabilities in `[0,1]` (e.g.
#'   \code{c(0.025, 0.5, 0.975)}), or NULL (default). When supplied, the
#'   output gains one column per quantile (named \code{qXXX}, e.g.
#'   \code{q025}), giving a prediction interval on the deweathered signal
#'   itself -- not to be confused with \code{nm_conformal_effect_interval()},
#'   which is a conformal interval on a \emph{causal (SCM) effect estimate}.
#'   Ports normet-py's \code{normalise(..., return_quantiles=...)}.
#'   \strong{Memory note}: quantiles require the full per-date, per-seed
#'   sample distribution, so supplying \code{return_quantiles} switches off
#'   the O(1) running-sum/transient-batch accumulation (Sect. "Transient
#'   memory pipeline") in favour of materialising all \code{n_samples}
#'   predictions per row -- O(n_samples x nrow(df)) memory, same as
#'   \code{aggregate=FALSE}. This mirrors normet-py's own behaviour: FLAML/
#'   lightgbm's \code{return_quantiles} likewise bypasses its \code{batch_size}
#'   O(1) pipeline for the same reason (quantiles are not summarisable via a
#'   running sum). Ignored (with a warning) if \code{aggregate=FALSE}, since
#'   the full per-seed table is already returned in that case.
#' @param resample_pools Named list of data frames, or NULL (default). Extra
#'   pools some resampled variables are drawn from instead of
#'   \code{resample_df}. A pool's columns name the variables it serves: every
#'   variable in \code{resample_vars} that is a column of the pool is drawn
#'   from it, whole rows at a time (keeping the pool's variables' joint
#'   structure), independently of \code{resample_df} and of the other pools; a
#'   variable may be a column of at most one pool, and the names are labels
#'   only. Without pools every variable comes from one pool, so the result is
#'   the expectation over the \emph{average} conditions in it -- with
#'   trajectory features among the variables, over the average air mass.
#'   \code{list(transport = clean_hours[, traj_cols])} sets a reference air
#'   mass instead while the local weather is still drawn from the whole record.
#' @param conditional_on Named list, or NULL (default). Filter the resampling
#'   pool to rows matching \code{{column: condition}}, where a condition is a
#'   scalar, a vector of allowed values, or a function returning a logical
#'   vector. The filter applies to \code{resample_df} only, never to the
#'   extra pools.
#' @param conditional_k Positive integer, or NULL (default). kNN
#'   on-manifold resampling: each row draws from the \code{k} nearest pool
#'   rows in the fixed numerical covariates (those not resampled), so
#'   combinations physically inconsistent with the held-fixed conditions are
#'   never synthesised. Combines with \code{stratify_by} to search within the
#'   same stratum.
#' @param stratify_by Character vector, or NULL (default). Stratum column(s)
#'   constraining each row to resample only from pool rows sharing its
#'   stratum, e.g. \code{"month"}, \code{"season"}, \code{"hour"},
#'   \code{"weekday"} (derived from \code{date} when absent) or a column such
#'   as \code{"traj_cluster"}.
#' @param back_transform Retransformation mode when \code{log_transform=TRUE}:
#'   \code{"geometric"} (default; average in log1p space and invert once),
#'   \code{"arithmetic"} (invert every draw before averaging), or
#'   \code{"smearing"} (arithmetic with Duan's correction factor).
#' @param smearing_factor Positive number, or NULL (default). Explicit Duan
#'   factor for \code{back_transform="smearing"}; when NULL it is estimated
#'   from the held-out (or else training) residuals.
#' @param return_mc_se Logical. If TRUE and \code{aggregate=TRUE}, append a
#'   per-date \code{mc_se} column: the Monte Carlo standard error
#'   \code{sd(draws)/sqrt(n_samples)} of \code{normalised}.
#' @param paired FALSE (default), TRUE, or one of \code{"additive"},
#'   \code{"ratio"}, \code{"log_ratio"}. Appends \code{factual},
#'   \code{weather_effect} and \code{paired} columns; the paired series
#'   preserves short-term anomalies while removing the meteorological level.
#'   Requires \code{aggregate=TRUE}.
#' @param paired_floor Positive denominator guard for \code{paired="ratio"}.
#' @param sampling \code{"iid"} (default) or \code{"balanced"} (cyclic
#'   balanced permutations, which remove duplicate-draw noise and give exact
#'   population means on a full cycle).
#' @param block_hours Positive integer, or NULL (default). When greater than
#'   1, draw contiguous weather blocks of this many rows instead of isolated
#'   timestamps, preserving the temporal coherence of lag/rolling features.
#' @param block_mode How successive contiguous weather blocks are joined when
#'   \code{block_hours > 1}: \code{"independent"} (default; uniform random
#'   block starts) or \code{"markov"} (a Markov bridge that picks each next
#'   block's start among the pool states nearest the previous block's ending
#'   meteorology, avoiding seam jumps). Has no effect without
#'   \code{block_hours}.
#' @param control_variates Logical. If TRUE and \code{aggregate=TRUE}, each
#'   draw has a zero-mean linear control variate subtracted: a ridge fit of
#'   the factual prediction on the resampled numeric covariates, evaluated
#'   against their exact conditional pool expectation. This reduces the Monte
#'   Carlo variance (and \code{mc_se}) of \code{normalised} without biasing
#'   its mean. Default FALSE, which leaves every result unchanged.
#' @param log_transform Logical. \code{df} and the model are on the
#'   \code{log1p} scale; the result is returned in the original units by the
#'   selected \code{back_transform}.
#' @param batch_size Integer, or NULL (default). Samples per batch; NULL
#'   derives it from the frame's footprint when \code{memory_save=TRUE} and
#'   uses one batch otherwise.
#' @param method Integration method: \code{"auto"} (default; selects
#'   deterministic stratified quantisation when compatible and falls back to
#'   Monte Carlo otherwise), \code{"fast"} / \code{"quantized"}, or
#'   \code{"mc"}.
#' @param n_strata Integer >= 2 (default 160L). Number of tail-refined weather
#'   strata used by the fast-track integrator.
#' @param return_discretisation_band Logical. If TRUE on the fast track,
#'   appends a per-date \code{discretisation_band} sensitivity column. Default
#'   FALSE.
#'
#' @return A data frame with normalised results. If \code{return_quantiles}
#'   is set, includes one \code{qXXX} column per requested quantile. If
#'   \code{paired} is set, includes \code{factual}, \code{weather_effect}
#'   and \code{paired}. If \code{return_mc_se} is set, includes \code{mc_se}.
#'   If \code{return_discretisation_band} is set on the fast track, includes
#'   \code{discretisation_band}.
#' @export
nm_normalise_lgb <- function(df, model, resample_vars = NULL,
                             n_samples = 300, replace = TRUE,
                             aggregate = TRUE, seed = 7654321,
                             resample_df = NULL, memory_save = TRUE,
                             verbose = TRUE, n_cores = NULL,
                             return_quantiles = NULL,
                             resample_pools = NULL,
                             conditional_on = NULL, conditional_k = NULL,
                             stratify_by = NULL,
                             back_transform = "geometric",
                             smearing_factor = NULL, return_mc_se = FALSE,
                             paired = FALSE, paired_floor = 1e-6,
                             sampling = "iid", block_hours = NULL,
                             block_mode = "independent",
                             control_variates = FALSE,
                             log_transform = FALSE, batch_size = NULL,
                             method = "auto", n_strata = 160L,
                             return_discretisation_band = FALSE) {
  nm_require("data.table")
  nm_require("lightgbm")

  predictors <- attr(model, "feature_names")
  if (is.null(predictors)) predictors <- model$feature_names
  if (is.null(predictors)) stop("Could not detect feature names from lightgbm model.")
  .nm_check_resample_pools(resample_pools, predictors)

  .nm_normalise_engine(
    df = df, model = model, predictors = predictors,
    predict_fn = function(newdata) nm_predict_lgb(model, newdata, verbose = FALSE),
    resample_vars = resample_vars, n_samples = n_samples, replace = replace,
    aggregate = aggregate, seed = seed, resample_df = resample_df,
    memory_save = memory_save, verbose = verbose, n_cores = n_cores,
    return_quantiles = return_quantiles, resample_pools = resample_pools,
    conditional_on = conditional_on, conditional_k = conditional_k,
    stratify_by = stratify_by, back_transform = back_transform,
    smearing_factor = smearing_factor, return_mc_se = return_mc_se,
    paired = paired, paired_floor = paired_floor, sampling = sampling,
    block_hours = block_hours, block_mode = block_mode,
    control_variates = control_variates, log_transform = log_transform,
    batch_size = batch_size, method = method, n_strata = n_strata,
    return_discretisation_band = return_discretisation_band
  )
}


#' Auto-Adaptive Weather Normalisation (Auto-Pilot)
#'
#' @description
#' An "Auto-Pilot" wrapper for `nm_normalise` that automatically determines the
#' optimal number of resampling iterations required for convergence.
#'
#' @details
#' Instead of guessing `n_samples` (e.g., 1000), this function runs
#' resampling in batches of `batch_size` and stops when a convergence
#' criterion holds for `stability_streak` consecutive checks. Two criteria
#' are available via `convergence_metric`:
#'
#' * `"series"` (default): stop when the `rse_percentile`-th percentile of
#'   the **per-date relative standard error** of the cumulative mean falls
#'   below `convergence_tol` (default `"3%"`). This targets the actual
#'   deliverable of deweathering -- the per-timestamp series: with the
#'   defaults, at least 95% of timestamps have a Monte-Carlo standard
#'   error below 3% of their value when sampling stops. The RSE is a
#'   CLT-based distance-to-limit measure, so the test does not weaken as
#'   the sample count grows.
#' * `"global"` (legacy): stop when the relative batch-to-batch change of
#'   the **global mean** stays below `convergence_tol` (default `"0.5%"`).
#'   Two caveats motivated the new default above: (i) the global mean
#'   averages over all timestamps, suppressing Monte-Carlo noise by roughly
#'   `sqrt(n_dates)`, so it can satisfy a tight tolerance while individual
#'   timestamps are still far from converged; and (ii) the increment of a
#'   cumulative mean shrinks like `1/n_batches` automatically, so the test
#'   gets weaker as sampling proceeds and cannot catch late, slow drift.
#'
#' @param df Input data frame/data.table.
#' @param model Trained model object.
#' @param resample_vars Variables to resample.
#' @param resample_df Data pool to sample from.
#' @param convergence_metric `"series"` (default) or `"global"` (legacy).
#'   See Details.
#' @param convergence_tol Numeric fraction or percent string. Stopping
#'   threshold; defaults to `"3%"` for `"series"` and `"0.5%"` for
#'   `"global"`.
#' @param rse_percentile Percentile of the per-date relative-standard-error
#'   distribution tested against `convergence_tol` (only used by
#'   `"series"`). Default 95.
#' @param stability_streak Integer. Consecutive checks required to trigger
#'   stop. Defaults to 3 for `"series"` (the RSE declines smoothly as
#'   `1/sqrt(n)`) and 5 for `"global"` (legacy behaviour).
#' @param batch_size Integer. Samples per iteration. Default 100.
#' @param max_samples Integer. Hard limit to prevent infinite loops. Default 5000.
#' @param seed Integer. Random seed for reproducibility. Each batch uses
#'   `seed + cumulative_n` to ensure independent Monte-Carlo resamples.
#'   Default 7654321.
#' @param verbose Logical. Print progress.
#' @param return_history Logical. If TRUE, also return a per-batch
#'   convergence trace (`n`, `metric`, `global_mean`, `stable_count`) --
#'   useful for visualising/auditing the convergence path (e.g. the
#'   "tolerance tunnel" diagnostic plot). Default FALSE.
#' @param return_mc_se Logical. If TRUE, append a per-date `mc_se` column
#'   (the Monte Carlo standard error of the cumulative mean over batches).
#'   Default FALSE.
#' @param method Integration method forwarded to each batch's [nm_normalise()]
#'   call. Defaults to `"mc"` because `nm_normalise_auto()` estimates
#'   convergence across independent Monte Carlo batches.
#' @param n_strata Integer >= 2 (default 160L), forwarded to [nm_normalise()].
#' @param return_discretisation_band Logical. Default FALSE, forwarded to
#'   [nm_normalise()].
#' @param ... Additional arguments forwarded to each batch's [nm_normalise()]
#'        call (e.g. `n_cores`, `replace`, `memory_save`,
#'        `feature_names`, `back_transform`, `paired`, `sampling`,
#'        `stratify_by`, `conditional_k`, `block_hours`).
#'
#' @return A list containing:
#' * `best_n`: Total samples used.
#' * `res`: Data frame with `date`, `observed`, `normalised`, and `mc_se`
#'   when `return_mc_se=TRUE`.
#' * `history`: (only if `return_history=TRUE`) data frame with one row
#'   per convergence check: `n` (cumulative samples), `metric` (the value
#'   tested against `convergence_tol`), `global_mean`, `stable_count`.
#'
#' @export
nm_normalise_auto <- function(df, model, resample_vars = NULL,
                              resample_df = NULL,
                              convergence_metric = "series",
                              convergence_tol = NULL,
                              rse_percentile = 95,
                              stability_streak = NULL,
                              batch_size = 100,
                              max_samples = 5000,
                              seed = 7654321,
                              verbose = TRUE,
                              return_history = FALSE,
                              return_mc_se = FALSE,
                              method = "mc",
                              n_strata = 160L,
                              return_discretisation_band = FALSE,
                              ...) {
  # NOTE: `seed` is varied per batch below (seed + total_n) so each batch
  # draws an independent Monte-Carlo resample. Without this, every batch
  # would call nm_normalise() with the identical seed and therefore produce
  # bit-identical resampled predictions, making the convergence check
  # meaningless (the "global mean" would trivially be constant from the
  # second batch onward regardless of true stability). Do not pass `seed`
  # via `...` -- it is intercepted below and ignored if supplied that way.
  dots <- list(...)
  dots$seed <- NULL
  method_spec <- .nm_validate_normalise_method(method, n_strata)
  method <- method_spec$method
  n_strata <- method_spec$n_strata
  return_discretisation_band <- isTRUE(return_discretisation_band)

  # Log-scale geometric back-transforms accumulate in log1p space so the
  # final expm1(mean) is invariant to batch_size and agrees with a single
  # normalise() call. Arithmetic and smearing batches already return
  # original units.
  is_log <- isTRUE(dots$log_transform)
  bt_mode <- if (is.null(dots$back_transform)) "geometric" else dots$back_transform
  if (!bt_mode %in% c("arithmetic", "smearing", "geometric")) {
    stop("`back_transform` must be 'arithmetic', 'smearing', or 'geometric'.")
  }
  is_log_geom_auto <- is_log && bt_mode == "geometric"
  if (is_log_geom_auto) dots$log_transform <- FALSE

  # --- 0. Argument Pre-processing ---
  convergence_metric <- match.arg(tolower(convergence_metric), c("series", "global"))
  if (is.null(convergence_tol)) {
    convergence_tol <- if (convergence_metric == "series") "3%" else "0.5%"
  }
  if (is.character(convergence_tol)) {
    if (grepl("%", convergence_tol)) {
      val_num <- as.numeric(gsub("%", "", convergence_tol))
      if (is.na(val_num)) stop("Invalid format for `convergence_tol`.")
      convergence_tol <- val_num / 100
    } else {
      convergence_tol <- as.numeric(convergence_tol)
    }
  }
  if (is.null(stability_streak)) {
    stability_streak <- if (convergence_metric == "series") 3L else 5L
  }

  if (!requireNamespace("data.table", quietly = TRUE)) stop("data.table is required")
  df <- data.table::as.data.table(df)
  if (is.null(resample_df)) resample_df <- df

  # --- 1. Initialize State ---
  total_n <- 0
  n_batches <- 0
  stable_count <- 0
  prev_global_mean <- 0
  converged <- FALSE
  history_list <- if (return_history) list() else NULL

  # Accumulator Table: per-date running sum of batch means and of their
  # squares (the latter feeds the series criterion's per-date variance).
  accumulator_dt <- df[, .(date, observed = if ("value" %in% names(df)) value else get(grep("obs|value", names(df), value = TRUE)[1]))]
  accumulator_dt[, `:=`(sum_bm = 0, sum_bm2 = 0)]
  data.table::setkey(accumulator_dt, date)

  if (verbose) {
    message(sprintf("Starting Auto-Normalisation (Metric: %s, Tol: %.2f%%, Batch: %d)",
                    convergence_metric, convergence_tol * 100, batch_size))
    pb <- txtProgressBar(min = 0, max = max_samples, style = 3)
  }

  # --- 2. Main Loop ---
  last_band <- NULL
  while (total_n < max_samples) {
    # === Step A: Run Batch (Aggregate = TRUE) ===
    # seed = seed + total_n varies every batch (matches nm_rolling's
    # seed + i pattern) so each batch is an independent Monte-Carlo draw.
    batch_res <- tryCatch(
      {
        do.call(nm_normalise, c(list(
          df = df,
          model = model,
          resample_vars = resample_vars,
          resample_df = resample_df,
          n_samples = batch_size,
          aggregate = TRUE,
          seed = seed + total_n,
          verbose = FALSE,
          method = method,
          n_strata = n_strata,
          return_discretisation_band = return_discretisation_band
        ), dots))
      },
      error = function(e) stop("Batch simulation failed: ", e$message))

    data.table::setDT(batch_res)
    if (return_discretisation_band && "discretisation_band" %in% names(batch_res)) {
      last_band <- batch_res[, .(date, discretisation_band)]
    }

    # === Step B: Update Accumulators ===
    # batch_res$normalised is the mean of `batch_size` samples -- one batch
    # mean per date per batch.
    accumulator_dt[batch_res, `:=`(
      sum_bm  = sum_bm + i.normalised,
      sum_bm2 = sum_bm2 + i.normalised^2
    ), on = "date"]

    total_n <- total_n + batch_size
    n_batches <- n_batches + 1

    # === Step C: Check Convergence ===
    if (n_batches >= 2) {
      mean_bm <- accumulator_dt$sum_bm / n_batches
      cum_mean <- if (is_log_geom_auto) pmax(expm1(mean_bm), 0) else mean_bm
      current_global_mean <- mean(cum_mean, na.rm = TRUE)

      if (convergence_metric == "series") {
        # Per-date relative standard error of the cumulative mean:
        # SE_t = sd(batch means at t)/sqrt(n_batches); RSE_t = SE_t/|mean_t|.
        var_bm <- (accumulator_dt$sum_bm2 - accumulator_dt$sum_bm^2 / n_batches) / (n_batches - 1)
        se_raw <- sqrt(pmax(var_bm, 0) / n_batches)
        se <- if (is_log_geom_auto) exp(mean_bm) * se_raw else se_raw
        denom <- abs(cum_mean)
        ok <- is.finite(denom) & denom > 1e-12 & is.finite(se)
        metric_value <- if (any(ok)) {
          as.numeric(stats::quantile(se[ok] / denom[ok], rse_percentile / 100, names = FALSE))
        } else {
          Inf
        }
      } else {
        metric_value <- if (prev_global_mean != 0) {
          abs((current_global_mean - prev_global_mean) / prev_global_mean)
        } else {
          Inf
        }
      }

      if (is.finite(metric_value) && metric_value < convergence_tol) {
        stable_count <- stable_count + 1
      } else {
        stable_count <- 0
      }

      if (verbose) setTxtProgressBar(pb, total_n)

      if (return_history) {
        history_list[[length(history_list) + 1]] <- data.frame(
          n = total_n, metric = metric_value,
          global_mean = current_global_mean, stable_count = stable_count)
      }

      if (stable_count >= stability_streak) {
        if (verbose) {
          message(sprintf("\n\n--- Convergence Reached! ---"))
          message(sprintf("Stopped at n = %d | Final Global Mean: %.4f | Metric: %.5f%%",
            total_n, current_global_mean, metric_value * 100))
        }
        converged <- TRUE
        break
      }

      prev_global_mean <- current_global_mean
    } else {
      mean_bm <- accumulator_dt$sum_bm / n_batches
      prev_global_mean <- mean(
        if (is_log_geom_auto) pmax(expm1(mean_bm), 0) else mean_bm, na.rm = TRUE
      )
    }

    # GC periodically
    if (total_n %% (batch_size * 10) == 0) gc(verbose = FALSE)
  }

  if (verbose) close(pb)
  if (!converged) warning("Reached max_samples limit without strict convergence.")

  # --- 3. Finalize ---
  mean_final <- accumulator_dt$sum_bm / n_batches
  accumulator_dt[, normalised := if (is_log_geom_auto) pmax(expm1(mean_final), 0) else mean_final]
  if (is_log) accumulator_dt[, observed := expm1(observed)]

  # Return standardized format
  final_data <- accumulator_dt[, .(date, observed, normalised)]
  if (return_mc_se) {
    if (n_batches >= 2) {
      var_final <- (accumulator_dt$sum_bm2 - accumulator_dt$sum_bm^2 / n_batches) /
        (n_batches - 1)
      se_final <- sqrt(pmax(var_final, 0) / n_batches)
      if (is_log_geom_auto) se_final <- exp(mean_final) * se_final
    } else {
      se_final <- rep(NA_real_, nrow(accumulator_dt))
    }
    final_data[, mc_se := se_final]
  }
  if (return_discretisation_band && !is.null(last_band)) {
    band_aligned <- last_band$discretisation_band[match(final_data$date, last_band$date)]
    if (is_log_geom_auto) band_aligned <- exp(mean_final) * band_aligned
    data.table::set(final_data, j = "discretisation_band", value = band_aligned)
  }
  data.table::setDF(final_data)

  out <- list(
    best_n = total_n,
    res = final_data
  )
  if (return_history) {
    out$history <- if (length(history_list) > 0) do.call(rbind, history_list) else data.frame()
  }
  out
}
