#' Create a value grid for Partial Dependence Plots (Internal Helper)
#'
#' @noRd
.create_pdp_grid <- function(series, quantile_range = c(0.01, 0.99), grid_points = 50) {
  # Convert to numeric and remove non-finite values
  s <- as.numeric(series)
  s <- s[is.finite(s)]

  if (length(s) == 0) return(NULL)

  # Compute quantiles to determine the range of interest
  lo_hi <- stats::quantile(s, probs = quantile_range, na.rm = TRUE)

  # Return NULL if the range is invalid or flat
  if (any(!is.finite(lo_hi)) || lo_hi[1] == lo_hi[2]) return(NULL)

  # Generate a sequence of points grid
  return(seq(lo_hi[1], lo_hi[2], length.out = max(2, grid_points)))
}


#' Predict One PDP Grid in Few Calls (Internal Helper)
#'
#' Stacks one copy of the frame per grid point and predicts the stack, instead
#' of calling the predictor once per point: every call re-converts the frame to
#' a numeric matrix and re-encodes its factor columns, so 50 small calls pay
#' that overhead 50 times (measured 1.7 s -> 0.5 s for a 7-level factor at
#' 4,344 rows; the numeric gain is ~5 %, because the prediction itself is
#' linear in rows). The stack is bounded at ~1e6 rows per chunk (~100 MB of
#' predictor matrix), so a large training set does not inflate memory by the
#' full grid size. Per-point means and SDs use \code{mean()}/\code{sd()} on
#' each block, exactly as the per-point loop did, so results are identical.
#'
#' @return \code{data.frame(variable, value, pdp_mean, pdp_std)}, or NULL for
#'   a flat/unusable variable.
#' @noRd
.nm_validate_back_transform <- function(back_transform, smearing_factor) {
  if (!back_transform %in% c("arithmetic", "smearing", "geometric")) {
    stop("`back_transform` must be 'arithmetic', 'smearing', or 'geometric'.")
  }
  sf <- suppressWarnings(as.numeric(smearing_factor))[1]
  if (is.na(sf) || !is.finite(sf) || sf <= 0) {
    stop("`smearing_factor` must be a positive finite number.")
  }
  sf
}

.nm_back_transform_preds <- function(yhat, log_transform, back_transform, smearing_factor) {
  if (!isTRUE(log_transform)) return(yhat)
  if (back_transform == "smearing") {
    pmax(smearing_factor * exp(yhat) - 1, 0)
  } else {
    pmax(expm1(yhat), 0)
  }
}

.nm_pdp_grid_predict <- function(var, X_df, model, quantile_range, grid_points,
                                  log_transform = FALSE,
                                  back_transform = "geometric",
                                  smearing_factor = 1) {
  x <- X_df[[var]]
  lv <- levels(x)
  grid <- if (is.null(lv)) .create_pdp_grid(x, quantile_range, grid_points) else seq_along(lv)
  if (is.null(grid)) return(NULL)

  n <- nrow(X_df)
  per_chunk <- max(1L, floor(1e6 / max(n, 1L)))
  chunks <- split(grid, ceiling(seq_along(grid) / per_chunk))

  per_point <- lapply(chunks, function(g) {
    X_stack <- X_df[rep(seq_len(n), times = length(g)), , drop = FALSE]
    X_stack[[var]] <- if (is.null(lv)) {
      rep(g, each = n)
    } else {
      factor(rep(lv[g], each = n), levels = lv)
    }
    yhat <- as.numeric(nm_predict(model, X_stack, verbose = FALSE))
    if (isTRUE(log_transform) && back_transform != "geometric") {
      yhat <- .nm_back_transform_preds(
        yhat, log_transform = TRUE, back_transform = back_transform,
        smearing_factor = smearing_factor
      )
    }
    mat <- matrix(yhat, nrow = n)
    if (isTRUE(log_transform) && back_transform == "geometric") {
      mean_z <- apply(mat, 2L, mean, na.rm = TRUE)
      std_z <- apply(mat, 2L, stats::sd, na.rm = TRUE)
      data.frame(
        value = g,
        pdp_mean = pmax(expm1(mean_z), 0),
        pdp_std = exp(mean_z) * std_z
      )
    } else {
      data.frame(
        value = g,
        pdp_mean = apply(mat, 2L, mean, na.rm = TRUE),
        pdp_std = apply(mat, 2L, stats::sd, na.rm = TRUE)
      )
    }
  })
  pts <- do.call(rbind, per_point)

  data.frame(
    variable = var,
    value = pts$value,
    pdp_mean = pts$pdp_mean,
    pdp_std = pts$pdp_std
  )
}


#' Compute Partial Dependence Plots (PDP)
#'
#' @description
#' Main dispatcher function that routes PDP calculation to either the H2O backend
#' or the Generic backend based on the model type.
#'
#' @param df Data frame containing the input data.
#' @param model The trained model object. Must have a 'backend' attribute.
#' @param var_list Character vector of variables to compute PDP for. If NULL, computes for all features.
#' @param verbose Logical. If TRUE, shows progress bars and logs.
#' @param ... Additional arguments passed to the backend functions.
#'
#' @return A data frame with PDP results.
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
#'   pdp <- nm_pdp(build$df_prep, build$model, var_list = c("temp"), n_cores = 1, verbose = FALSE)
#'   head(pdp)
#' }
#' }
#'
#' @export
nm_pdp <- function(df, model, var_list = NULL, verbose = TRUE, ...) {
  log <- nm_get_logger("analysis.pdp")
  model_backend <- nm_detect_backend(model)

  # Dispatch to H2O backend if applicable
  if (!is.null(model_backend) && startsWith(model_backend, "h2o")) {
    if (verbose) log$info("Dispatching to H2O backend for PDP calculation.")
    return(nm_pdp_h2o(df = df, model = model, var_list = var_list, verbose = verbose, ...))
  } else {
    # Default to Generic backend
    if (verbose) log$info("Dispatching to generic backend for PDP calculation.")
    return(nm_pdp_generic(df = df, model = model, var_list = var_list, verbose = verbose, ...))
  }
}


#' Compute PDP for H2O Models
#'
#' @description
#' Internal backend for computing PDPs using H2O's optimized `partialPlot`.
#' Suppresses H2O's internal progress bars to prevent console flooding.
#'
#' @keywords internal
nm_pdp_h2o <- function(df, model, var_list = NULL, training_only = TRUE, verbose = TRUE,
                       grid_points = 50, quantile_range = c(0.01, 0.99),
                       log_transform = FALSE, back_transform = "geometric",
                       smearing_factor = 1) {

  log <- nm_get_logger("analysis.pdp.h2o")
  nm_require("h2o", hint = "install.packages('h2o')")
  sf <- .nm_validate_back_transform(back_transform, smearing_factor)

  # --- OPTIMIZATION: Suppress H2O internal progress bars ---
  # This prevents the " |==========| 100%" spam in the console.
  h2o::h2o.no_progress()
  # Ensure progress bars are restored when the function exits (even on error)
  on.exit(h2o::h2o.show_progress(), add = TRUE)

  # Extract feature names and determine which variables to process
  feature_names <- nm_extract_features(model)
  vars_for_pdp <- if (is.null(var_list)) feature_names else intersect(var_list, feature_names)

  # Prepare H2O Frame
  X_df <- if ("set" %in% colnames(df) && training_only) df[df$set == "training", ] else df
  cols_to_use <- c(feature_names, "value")
  # Intersect ensures we only select columns that actually exist in the dataframe
  df_h2o <- h2o::as.h2o(X_df[, intersect(cols_to_use, colnames(X_df))])

  # Initialize custom progress bar
  if (verbose) {
    if (!requireNamespace("progress", quietly = TRUE)) {
      stop("Package 'progress' is required for progress bars. Please install it.")
    }
    pb <- progress::progress_bar$new(
      format = "  Calculating PDP [:bar] :percent | Elapsed: :elapsed | ETA: :eta",
      total = length(vars_for_pdp), clear = FALSE, width = 80
    )
  }

  pieces <- list()

  # Iterate through variables
  for (var in vars_for_pdp) {
    tryCatch(
      {
        # Calculate partial dependence using H2O's native method
        fr <- h2o::h2o.partialPlot(
          object = model,
          newdata = df_h2o,
          cols = var,
          plot = FALSE
        )

        # Standardize output format: a factor's levels as their codes (weekday:
        # 1 = Mon ... 7 = Sun), as the generic backend gives them
        lv <- levels(df[[var]])
        mean_resp <- as.numeric(fr$mean_response)
        std_resp <- as.numeric(fr$stddev_response)
        if (isTRUE(log_transform)) {
          if (back_transform == "geometric") {
            std_resp <- exp(mean_resp) * std_resp
            mean_resp <- pmax(expm1(mean_resp), 0)
          } else {
            mean_resp <- .nm_back_transform_preds(
              mean_resp, log_transform = TRUE, back_transform = back_transform,
              smearing_factor = sf
            )
          }
        }
        out_df <- data.frame(
          variable = var,
          value = if (is.null(lv)) as.numeric(as.character(fr[[var]])) else match(as.character(fr[[var]]), lv),
          pdp_mean = mean_resp,
          pdp_std = std_resp
        )

        pieces[[var]] <- out_df

      },
      error = function(e) {
        log$warn("PDP failed for '%s' (H2O): %s", var, e$message)
      })

    if (verbose) pb$tick()
  }

  return(dplyr::bind_rows(pieces))
}


#' Compute PDP for Generic Models
#'
#' @description
#' Internal backend for computing PDPs using parallel processing (foreach).
#' Works with any model that supports `nm_predict`.
#'
#' @keywords internal
nm_pdp_generic <- function(df, model, var_list = NULL, training_only = TRUE, n_cores = NULL,
                           grid_points = 50, quantile_range = c(0.01, 0.99), verbose = TRUE,
                           log_transform = FALSE, back_transform = "geometric",
                           smearing_factor = 1) {

  log <- nm_get_logger("analysis.pdp.generic")
  sf <- .nm_validate_back_transform(back_transform, smearing_factor)
  feature_names <- nm_extract_features(model)
  vars_for_pdp <- if (is.null(var_list)) feature_names else intersect(var_list, feature_names)

  # Prepare data — add time features if missing (e.g. when df is raw input, not prepared)
  # Coerce to a plain data.frame so the data.frame-style indexing below (`X_df[i, j]`
  # with `j` as a character vector variable) is well-defined even if `df` is a data.table.
  X_df <- as.data.frame(df)
  if (!"date_unix" %in% colnames(X_df) && any(c("date_unix", "day_julian", "weekday", "hour") %in% feature_names)) {
    X_df <- nm_process_date(X_df, verbose = FALSE)
    data.table::setDT(X_df)
    X_df <- nm_add_date_variables(X_df)
    data.table::setDF(X_df)
  }
  X_df <- if ("set" %in% colnames(X_df) && training_only) {
    X_df[X_df$set == "training", feature_names, drop = FALSE]
  } else {
    X_df[, feature_names, drop = FALSE]
  }

  # Setup parallel cluster. The foreach() below distributes one variable per
  # worker, so `vars_for_pdp` is the cap that matters: a PDP over a single
  # variable must not start one worker per core.
  # One worker is not a cluster: the SOCK round trip re-exports X_df to the
  # worker, which costs more than the whole loop at a single worker.
  n_cores <- .nm_resolve_cores(n_cores, n_tasks = length(vars_for_pdp))
  use_cluster <- n_cores > 1L
  if (use_cluster) {
    cl <- parallel::makeCluster(n_cores)
    .nm_propagate_libpaths(cl)
    doParallel::registerDoParallel(cl)
    on.exit({
      parallel::stopCluster(cl)
      foreach::registerDoSEQ()
    }, add = TRUE)
  }

  # Progress bar for the serial path; doParallel has no per-task callback,
  # so the parallel path reports through the log line above.
  if (verbose) {
    log$info("Calculating PDP in parallel for %d variables on %d cores...", length(vars_for_pdp), n_cores)
    if (!requireNamespace("progress", quietly = TRUE)) {
      stop("Package 'progress' is required for progress bars. Please install it.")
    }
    pb <- progress::progress_bar$new(
      format = "  Calculating PDP [:bar] :percent | Elapsed: :elapsed | ETA: :eta",
      total = length(vars_for_pdp), clear = FALSE, width = 80
    )
  }

  # Execute calculation (parallel only when a cluster exists)
  pieces <- if (use_cluster) {
    foreach::foreach(
      var = vars_for_pdp,
      # Explicitly export necessary internal functions and objects to workers
      .export = c(".LOGGER_NAME", "nm_get_logger", "nm_require", "%||%", "nm_predict", "nm_predict_h2o",
        "nm_predict_lgb", "nm_auto_target_mb", "nm_extract_features",
        "nm_extract_features_h2o", ".create_pdp_grid", ".nm_pdp_grid_predict",
        ".nm_validate_back_transform", ".nm_back_transform_preds"),
      .packages = c("data.table", "lightgbm")
    ) %dopar% .nm_pdp_grid_predict(var, X_df, model, quantile_range, grid_points,
                              log_transform = log_transform, back_transform = back_transform,
                              smearing_factor = sf)
  } else {
    lapply(vars_for_pdp, function(var) {
      out <- .nm_pdp_grid_predict(var, X_df, model, quantile_range, grid_points,
                                   log_transform = log_transform,
                                   back_transform = back_transform,
                                   smearing_factor = sf)
      if (verbose) pb$tick()
      out
    })
  }

  return(dplyr::bind_rows(Filter(Negate(is.null), pieces)))
}


.nm_ale_one <- function(var, X_df, model, n_bins, quantile_range,
                         log_transform, back_transform, smearing_factor) {
  empty <- data.frame(
    variable = character(0), value = numeric(0), ale = numeric(0),
    bin_low = numeric(0), bin_high = numeric(0), n_bin = integer(0),
    stringsAsFactors = FALSE
  )
  if (!is.numeric(X_df[[var]])) return(empty)
  s <- as.numeric(X_df[[var]])
  valid <- is.finite(s)
  if (sum(valid) < 2) return(empty)
  s_valid <- s[valid]
  q_lo <- quantile_range[1]
  q_hi <- quantile_range[2]
  edges <- unique(as.numeric(stats::quantile(
    s_valid, probs = seq(q_lo, q_hi, length.out = n_bins + 1L), na.rm = TRUE
  )))
  if (length(edges) < 2) return(empty)

  in_range <- valid & s >= edges[1] & s <= edges[length(edges)]
  X_in <- X_df[in_range, , drop = FALSE]
  x_in <- s[in_range]
  if (nrow(X_in) == 0) return(empty)

  n_intervals <- length(edges) - 1L
  bin0 <- findInterval(x_in, edges, rightmost.closed = TRUE) - 1L
  bin0 <- pmin(pmax(bin0, 0L), n_intervals - 1L)

  X_lo <- X_in
  X_hi <- X_in
  X_lo[[var]] <- edges[bin0 + 1L]
  X_hi[[var]] <- edges[bin0 + 2L]

  n_in <- nrow(X_in)
  per_chunk <- 500000L
  diffs <- numeric(0)
  for (start in seq.int(1L, max(n_in, 1L), by = per_chunk)) {
    end <- min(n_in, start + per_chunk - 1L)
    if (start > n_in) break
    X_pair <- rbind(X_lo[start:end, , drop = FALSE], X_hi[start:end, , drop = FALSE])
    yhat <- as.numeric(nm_predict(model, X_pair, verbose = FALSE))
    yhat <- .nm_back_transform_preds(
      yhat, log_transform = log_transform, back_transform = back_transform,
      smearing_factor = smearing_factor
    )
    m <- end - start + 1L
    diffs <- c(diffs, yhat[(m + 1L):(2L * m)] - yhat[seq_len(m)])
  }

  deltas <- numeric(0)
  bin_lows <- numeric(0)
  bin_highs <- numeric(0)
  values <- numeric(0)
  n_bin <- integer(0)
  for (k in seq_len(n_intervals)) {
    mask <- bin0 == (k - 1L)
    n_k <- sum(mask)
    if (n_k == 0) next
    d_k <- diffs[mask]
    d_k <- d_k[is.finite(d_k)]
    if (length(d_k) == 0) next
    deltas <- c(deltas, mean(d_k))
    bin_lows <- c(bin_lows, edges[k])
    bin_highs <- c(bin_highs, edges[k + 1L])
    values <- c(values, 0.5 * (edges[k] + edges[k + 1L]))
    n_bin <- c(n_bin, n_k)
  }
  if (length(deltas) == 0) return(empty)

  f_edge <- c(0, cumsum(deltas))
  ale_raw <- 0.5 * (f_edge[-length(f_edge)] + f_edge[-1L])
  ale_centered <- ale_raw - sum(n_bin * ale_raw) / sum(n_bin)

  data.frame(
    variable = var, value = values, ale = ale_centered,
    bin_low = bin_lows, bin_high = bin_highs, n_bin = as.integer(n_bin)
  )
}

#' Accumulated Local Effects (ALE)
#'
#' @description
#' First-order Accumulated Local Effects (Apley & Zhu 2020). Unlike
#' [nm_pdp()], ALE integrates local conditional finite differences within
#' empirical quantile bins, so correlated meteorological covariates are
#' evaluated on-manifold rather than extrapolated into unrealistic
#' combinations.
#'
#' @param df Data frame containing the features (and optionally a
#'        `set == "training"` column).
#' @param model Trained model supported by [nm_predict()].
#' @param var_list Features to evaluate; defaults to all model features
#'        present in `df`.
#' @param training_only If TRUE (default) and `df` has a `set` column, use
#'        only the training rows.
#' @param n_bins Target number of quantile bins. Default 20.
#' @param quantile_range Lower and upper quantiles defining the evaluation
#'        domain. Default `c(0.01, 0.99)`.
#' @param log_transform If TRUE, the model predicts `log1p(y)` and
#'        predictions are inverted before local effects are differenced.
#' @param back_transform One of `"geometric"` (default), `"arithmetic"`, or
#'        `"smearing"`; see [nm_pdp()].
#' @param smearing_factor Duan (1983) smearing factor for
#'        `back_transform = "smearing"`.
#' @param n_cores Accepted for API symmetry; the R implementation runs
#'        serially.
#' @param verbose Emit informational messages when a feature is skipped.
#'
#' @return A data frame with columns `variable`, `value`, `ale`, `bin_low`,
#'   `bin_high`, and `n_bin`, centred so the bin-count-weighted mean of
#'   `ale` per variable is zero.
#'
#' @export
nm_ale <- function(df, model, var_list = NULL, training_only = TRUE, n_bins = 20,
                   quantile_range = c(0.01, 0.99), log_transform = FALSE,
                   back_transform = "geometric", smearing_factor = 1,
                   n_cores = NULL, verbose = TRUE) {
  sf <- .nm_validate_back_transform(back_transform, smearing_factor)
  nb <- suppressWarnings(as.integer(n_bins))[1]
  if (is.na(nb) || nb < 1) stop("`n_bins` must be a positive integer.")
  if (length(quantile_range) != 2 || any(!is.finite(quantile_range)) ||
      quantile_range[1] < 0 || quantile_range[2] > 1 ||
      !(quantile_range[1] < quantile_range[2])) {
    stop("`quantile_range` must satisfy 0 <= lo < hi <= 1.")
  }

  feature_names <- nm_extract_features(model)
  vars_for_ale <- if (is.null(var_list)) feature_names else intersect(var_list, feature_names)
  X_df <- as.data.frame(df)
  if (!"date_unix" %in% colnames(X_df) &&
      any(c("date_unix", "day_julian", "weekday", "hour") %in% feature_names)) {
    X_df <- .nm_add_date_vars_df(nm_process_date(X_df, verbose = FALSE))
  }
  X_df <- if ("set" %in% colnames(X_df) && training_only) {
    X_df[X_df$set == "training", feature_names, drop = FALSE]
  } else {
    X_df[, feature_names, drop = FALSE]
  }

  pieces <- lapply(vars_for_ale, function(var) {
    .nm_ale_one(var, X_df, model, nb, quantile_range, log_transform,
                back_transform, sf)
  })
  pieces <- Filter(function(p) nrow(p) > 0, pieces)
  empty <- data.frame(
    variable = character(0), value = numeric(0), ale = numeric(0),
    bin_low = numeric(0), bin_high = numeric(0), n_bin = integer(0),
    stringsAsFactors = FALSE
  )
  if (length(pieces) == 0) return(empty)
  out <- do.call(rbind, pieces)
  row.names(out) <- NULL
  out
}

#' Plot Partial Dependence Results (Smart Sort & Formatted)
#'
#' @description
#' Visualizes the output of `nm_pdp`.
#' Key Features:
#' 1. **Smart Sorting**: Correctly orders Numbers, Weekdays (Mon-Sun), and Months (Jan-Dec).
#' 2. **Trend-Focused Ticks**: Selects "round" numbers (ending in 0 or 5) to emphasize trends.
#' 3. **Clean Formatting**: Removes unnecessary decimals for integers or large numbers.
#'
#' @param pdp_df Output from `nm_pdp`.
#' @param ncol Number of columns for faceting.
#'
#' @return A ggplot2 object.
#'
#' @export
nm_plot_pdp <- function(pdp_df, ncol = 2) {
  nm_require("ggplot2", hint = "install.packages('ggplot2')")

  # ============================================================================
  # STEP 0: Intelligent Sorting (Global)
  # Purpose: Ensure x-axis follows a logical order (Numeric -> Time -> Alphabetical)
  # instead of default alphabetical order (which causes "1, 10, 2" issues).
  # ============================================================================

  unique_vals <- unique(pdp_df$value)

  # Helper function to assign a numeric rank to every value
  get_sort_rank <- function(v) {
    v_lower <- tolower(v)

    # 1. Try to parse as Number
    num <- suppressWarnings(as.numeric(v))
    if (!is.na(num)) return(num)

    # 2. Try to parse as Weekday (Mon-Sun)
    # Assign specific ranks (0-6) so they sort chronologically
    days <- c("mon", "tue", "wed", "thu", "fri", "sat", "sun",
      "monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday")
    match_idx <- match(v_lower, days)
    if (!is.na(match_idx)) {
      return((match_idx - 1) %% 7) # Normalizes 'Mon' and 'Monday' to the same rank
    }

    # 3. Try to parse as Month (Jan-Dec)
    months <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec",
      "january", "february", "march", "april", "may", "june", "july", "august", "september", "october", "november", "december")
    match_month <- match(v_lower, months)
    if (!is.na(match_month)) {
      return((match_month - 1) %% 12)
    }

    # 4. Fallback: Return Inf (Infinity) to place categorical text at the end
    return(Inf)
  }

  # Compute ranks and sort
  rank_df <- data.frame(val = unique_vals, stringsAsFactors = FALSE)
  rank_df$rank <- sapply(unique_vals, get_sort_rank)

  # Sort order: Rank first, then alphabetical (for ties)
  sort_order <- order(rank_df$rank, rank_df$val, na.last = TRUE)
  sorted_levels <- rank_df$val[sort_order]

  # Apply sorted levels to the dataframe as a Factor
  pdp_df$value <- factor(pdp_df$value, levels = sorted_levels)

  # Sort rows to ensure the line plot draws continuously from left to right
  pdp_df <- pdp_df[order(pdp_df$variable, pdp_df$value), ]


  # ============================================================================
  # STEP 1: Smart "Round" Breaks (Trend Focused)
  # Purpose: Pick ticks that look like "0, 100, 200" rather than "1, 102, 199".
  # ============================================================================
  get_trend_breaks <- function(x) {
    # 'x' contains the factor levels (strings) for the current subplot
    nums <- suppressWarnings(as.numeric(x))

    # If categorical (contains NAs), return all values (rely on overlap check later)
    if (any(is.na(nums))) return(x)

    # Algorithm to find "Pretty" numbers:
    # n = 4: Requests fewer ticks (focus on trend, not detail).
    # min.n = 3: Ensures we have at least start, middle, end.
    # high.u.bias: Strongly prefers round numbers (multiples of 1, 2, 5, 10).
    ideal_breaks <- base::pretty(nums, n = 4, min.n = 3, high.u.bias = 1.5)

    # Snap these ideal round numbers to the *closest existing data point*
    closest_indices <- unique(sapply(ideal_breaks, function(target) {
      which.min(abs(nums - target))
    }))

    return(x[closest_indices])
  }

  # ============================================================================
  # STEP 2: Adaptive Label Formatter
  # Purpose: Remove visual noise (decimals) to emphasize the trend.
  # ============================================================================
  clean_label_formatter <- function(x) {
    sapply(x, function(val) {
      num_val <- suppressWarnings(as.numeric(val))

      # Return categorical labels (e.g., "Mon") as is
      if (is.na(num_val)) return(val)

      # Logic:
      # 1. If it's effectively an Integer (e.g., 12.00001) -> Show "12"
      # 2. If it's a Large Number (>= 100) -> Show "100" (drop decimals)
      if (abs(num_val - round(num_val)) < 0.001 || abs(num_val) >= 100) {
        return(sprintf("%.0f", num_val))
      }

      # 3. For small numbers (< 100), keep up to 3 significant digits
      # 'drop0trailing' ensures 0.50 becomes 0.5
      return(format(num_val, digits = 3, nsmall = 0, scientific = FALSE, trim = TRUE, drop0trailing = TRUE))
    })
  }

  # ============================================================================
  # STEP 3: Plot Construction
  # ============================================================================
  ggplot2::ggplot(pdp_df, ggplot2::aes(x = value, y = pdp_mean, group = variable)) +

    # Line for trend (Using 'linewidth' instead of deprecated 'size')
    ggplot2::geom_line(colour = nm_colours[["component"]], linewidth = .pt_lw(1.4)) +
    # Points to show actual data density (optional, kept small)
    ggplot2::geom_point(colour = nm_colours[["component"]], size = 0.8, alpha = 0.6) +

    # Facet with free X scales allows different ranges per feature
    ggplot2::facet_wrap(~variable, scales = "free_x", ncol = ncol) +

    # Apply the custom break and label logic
    ggplot2::scale_x_discrete(
      breaks = get_trend_breaks,       # Selects the "roundest" indices
      labels = clean_label_formatter,  # Removes decimals
      guide = ggplot2::guide_axis(check.overlap = TRUE) # Prevents text collision
    ) +

    ggplot2::labs(
      title = "Partial Dependence Plots",
      y = "Partial dependence",
      x = NULL
    ) +
    nm_theme_normet()
}
