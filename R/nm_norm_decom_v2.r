# ---------------------------------------------------------------------------
# Decomposition v2: shared helpers and the interfaces added alongside the
# prep-model-eval-v2 port of normet-py's analysis/decomposition.py.
# ---------------------------------------------------------------------------

# nm_add_date_variables() operates on a data.table in place; the
# decomposition helpers carry plain data frames.
.nm_add_date_vars_df <- function(df) {
  as.data.frame(nm_add_date_variables(data.table::as.data.table(df)))
}

# Validate backend-independent options shared by the decomposition functions.
.nm_validate_shared_options <- function(scale, conditional_k, n_sensitivity_anchors = 1) {
  if (!is.character(scale) || length(scale) != 1 || !scale %in% c("additive", "multiplicative")) {
    stop(sprintf("`scale` must be 'additive' or 'multiplicative', got '%s'.",
                 paste(scale, collapse = ", ")))
  }
  if (!is.null(conditional_k)) {
    ck <- suppressWarnings(as.integer(conditional_k))[1]
    if (length(conditional_k) != 1 || is.na(ck) || ck < 1) {
      stop(sprintf("`conditional_k` must be a positive integer or NULL, got %s.",
                   format(conditional_k)))
    }
  }
  invisible(TRUE)
}

# Drop calendar strata whose defining time variable is still resampled in this
# step. A month/season stratum is only meaningful once day_julian is fixed.
.nm_step_stratify_by <- function(stratify_by, resample_vars) {
  cols <- .nm_parse_stratify_by(stratify_by)
  if (length(cols) == 0) return(NULL)
  active <- character(0)
  for (col in cols) {
    if (col %in% c("month", "season") && "day_julian" %in% resample_vars) next
    if (col == "weekday" && "weekday" %in% resample_vars) next
    if (col == "hour" && "hour" %in% resample_vars) next
    active <- c(active, col)
  }
  if (length(active) == 0) NULL else active
}

# Collapse optional Monte Carlo draws (rows x draws) to a row series.
.nm_mean_series <- function(arr) {
  if (is.matrix(arr)) rowMeans(arr, na.rm = TRUE) else as.numeric(arr)
}

# Paired Monte Carlo standard error across draws on columns.
.nm_mc_se <- function(arr) {
  if (!is.matrix(arr) || ncol(arr) <= 1L) return(numeric(if (is.matrix(arr)) nrow(arr) else length(arr)))
  apply(arr, 1L, stats::sd, na.rm = TRUE) / sqrt(ncol(arr))
}

# LMDI weight (c1 - c0) / (log1p(c1) - log1p(c0)) with the additive limit.
.nm_lmdi_weight <- function(conc_end, conc_start) {
  c1 <- pmax(as.numeric(conc_end), 0)
  c0 <- pmax(as.numeric(conc_start), 0)
  z1 <- log1p(c1)
  z0 <- log1p(c0)
  dz <- z1 - z0
  limit <- 1 + 0.5 * (c1 + c0)
  out <- ifelse(abs(dz) > 1e-8, (c1 - c0) / ifelse(abs(dz) > 1e-8, dz, 1), limit)
  as.numeric(out)
}

# Exact second-order Grabisch-Roubens Shapley interactions and adjusted main
# effects from the 2^k coalition values of an exact Shapley run.
.nm_compute_interaction_indices <- function(player_names, values, shapley_phi) {
  k <- length(player_names)
  first <- values[[1]]
  n_rows <- if (is.matrix(first)) nrow(first) else length(first)
  main_effects <- lapply(player_names, function(nm) as.numeric(shapley_phi[[nm]]))
  names(main_effects) <- player_names
  pairwise <- list()
  if (k < 2L) return(list(main_effects = main_effects, pairwise = pairwise))

  weights <- vapply(0:(k - 2), function(s) {
    factorial(s) * factorial(k - s - 2) / factorial(k - 1)
  }, numeric(1))

  key_of <- function(idx) if (length(idx)) paste(sort(idx), collapse = ",") else "none"
  for (i in seq_len(k)) {
    for (j in seq_len(k)) {
      if (j <= i) next
      others <- setdiff(seq_len(k), c(i, j))
      acc <- numeric(n_rows)
      for (mask in 0:(2^length(others) - 1)) {
        s_set <- if (length(others) == 0) integer(0) else {
          others[bitwAnd(mask, 2^(seq_along(others) - 1L)) > 0]
        }
        w <- weights[length(s_set) + 1L]
        diff <- .nm_mean_series(values[[key_of(c(s_set, i, j))]]) -
          .nm_mean_series(values[[key_of(c(s_set, i))]]) -
          .nm_mean_series(values[[key_of(c(s_set, j))]]) +
          .nm_mean_series(values[[key_of(s_set)]])
        acc <- acc + w * diff
      }
      pair_name <- paste0(player_names[i], ":", player_names[j])
      pairwise[[pair_name]] <- acc
      main_effects[[player_names[i]]] <- main_effects[[player_names[i]]] - 0.5 * acc
      main_effects[[player_names[j]]] <- main_effects[[player_names[j]]] - 0.5 * acc
    }
  }
  list(main_effects = main_effects, pairwise = pairwise)
}

# Split v(every player fixed) - v(none fixed) among `players`. value_of() may
# return a numeric vector or a (rows x draws) matrix. Returns the base value,
# the contributions, the memoised coalition values and the permutation SEs.
.nm_attribute_core <- function(players, value_of, method, n_permutations, seed,
                               verbose, value_of_many = NULL) {
  k <- length(players)
  if (method == "shapley" && !is.null(n_permutations)) {
    n_orders <- n_permutations + n_permutations %% 2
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
      assign(key, .nm_progress_part(done, planned, value_of(resample)), envir = values)
    }
    get(key, envir = values, inherits = FALSE)
  }

  emi_total <- v(integer(0))
  template <- emi_total * 0
  totals <- rep(list(template), k)
  names(totals) <- vapply(players, function(p) p$name, character(1))
  perm_se <- lapply(seq_len(k), function(i) {
    if (is.matrix(template)) numeric(nrow(template)) else numeric(length(template))
  })
  names(perm_se) <- names(totals)

  if (method == "sequential") {
    prefixes <- vector("list", k + 1)
    prefixes[[1]] <- integer(0)
    for (i in seq_len(k)) prefixes[[i + 1]] <- c(prefixes[[i]], i)
    if (!is.null(value_of_many) && k > 0) {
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
        assign(key, vals[[j]], envir = values)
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
    if (k > 0) {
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
      v(integer(0))
    }
  } else {
    n_pairs <- (n_permutations + 1) %/% 2
    set.seed(seed)
    perms <- lapply(seq_len(n_pairs), function(p) sample.int(k))
    pair_means <- lapply(seq_len(k), function(i) vector("list", n_pairs))
    for (p in seq_len(n_pairs)) {
      perm <- perms[[p]]
      for (ord in list(perm, rev(perm))) {
        prev <- integer(0)
        pair_accum <- lapply(seq_len(k), function(i) template * 0)
        for (i in ord) {
          cur <- c(prev, i)
          delta <- v(cur) - v(prev)
          totals[[i]] <- totals[[i]] + delta
          pair_accum[[i]] <- pair_accum[[i]] + delta
          prev <- cur
        }
        for (i in seq_len(k)) pair_means[[i]][[p]] <- .nm_mean_series(pair_accum[[i]] / 2)
      }
    }
    totals <- lapply(totals, function(t) t / (2 * n_pairs))
    if (n_pairs >= 2) {
      for (i in seq_len(k)) {
        stacked <- do.call(rbind, pair_means[[i]])
        perm_se[[i]] <- apply(stacked, 2L, stats::sd, na.rm = TRUE) / sqrt(n_pairs)
      }
    }
  }
  coal_values <- as.list(values)
  list(emi_total = emi_total, contributions = totals, values = coal_values,
       perm_se = perm_se)
}

# Backwards-compatible wrapper used by the pre-v2 callers.
.nm_attribute <- function(players, value_of, method, n_permutations, seed, verbose,
                          value_of_many = NULL) {
  core <- .nm_attribute_core(players, value_of, method, n_permutations, seed, verbose,
                             value_of_many = value_of_many)
  list(emi_total = core$emi_total, contributions = core$contributions)
}

# Whether the unfixed baseline can be evaluated analytically (one pool-mean
# predict pass) instead of Monte Carlo draws.
.nm_can_use_analytic_base <- function(model, stratify_by, resample_vars,
                                       resample_pools, model_feats) {
  if (is.null(model)) return(FALSE)
  if (!is.null(.nm_step_stratify_by(stratify_by, resample_vars))) return(FALSE)
  if (length(resample_pools) > 0) {
    for (pool in resample_pools) {
      if (is.data.frame(pool) && length(intersect(colnames(pool), model_feats)) > 0) {
        return(FALSE)
      }
    }
  }
  TRUE
}

# Expected prediction over the reference pool in one predict pass. In
# multiplicative mode the returned value is on the log1p working scale that
# the Monte Carlo path aggregates before mapping back.
.nm_analytic_base_value <- function(df_work, model, resample_df, conditional_on,
                                    is_log_space, scale, n_rows) {
  base_pool <- if (is.null(resample_df)) df_work else resample_df
  base_pool <- as.data.frame(base_pool)
  if (!is.null(conditional_on) && length(conditional_on) > 0) {
    base_pool <- nm_apply_conditional_filter(base_pool, conditional_on)
    if (nrow(base_pool) == 0) {
      stop("`conditional_on` filter left no rows in the resample pool.")
    }
  }
  preds <- as.numeric(nm_predict(model, base_pool, verbose = FALSE))
  scalar <- if (scale == "multiplicative") {
    if (is_log_space) mean(preds, na.rm = TRUE) else {
      log1p(max(mean(preds, na.rm = TRUE), 0))
    }
  } else if (is_log_space) {
    expm1(mean(preds, na.rm = TRUE))
  } else {
    mean(preds, na.rm = TRUE)
  }
  rep(scalar, n_rows)
}

# Shared input cleaning, optional model training, calendar generation and
# observed-series extraction.
.nm_prepare_decomposition_frame <- function(df, target, model, covariates, backend,
                                            split_method, train_fraction, model_config,
                                            seed, verbose, cache_dir, drop_na_target,
                                            sort_by_importance, importance_ascending,
                                            scale, log_transform) {
  if (is.null(df)) stop("`df` must be provided.")
  if (is.null(target)) stop("`target` (target column name) must be provided.")
  if (is.null(model) && is.null(covariates)) {
    stop("Either `model` or `covariates` must be provided.")
  }
  if (is.null(model) && is.null(backend)) {
    stop("When training a model, `backend` must be specified.")
  }

  work <- nm_process_date(df)
  if (!"date" %in% colnames(work)) stop("Could not find or create a 'date' column.")
  if (!target %in% colnames(work)) {
    stop(sprintf("`df` does not contain the target column '%s'.", target))
  }
  if (target != "value") work$value <- work[[target]]

  mask <- !is.na(work$date)
  if (drop_na_target) mask <- mask & !is.na(work$value)
  work <- as.data.frame(work[mask, , drop = FALSE])
  work <- work[order(work$date, method = "radix"), , drop = FALSE]
  row.names(work) <- NULL

  is_log_space <- isTRUE(log_transform)
  observed_conc <- if (is_log_space) expm1(work$value) else as.numeric(work$value)

  if (!is.null(covariates) && length(covariates) > 0) {
    missing_time <- intersect(.NM_TIME_VARS, setdiff(covariates, colnames(work)))
    if (length(missing_time) > 0) work <- .nm_add_date_vars_df(work)
  }

  if (is.null(model)) {
    if (is.null(covariates) || length(covariates) == 0) {
      stop("`covariates` must be provided when `model` is NULL.")
    }
    if (scale == "multiplicative" && !is_log_space) {
      if (any(work$value < 0, na.rm = TRUE)) {
        stop("Cannot apply scale = 'multiplicative' with negative target values.")
      }
      work <- as.data.frame(nm_log1p_target(work, "value"))
      is_log_space <- TRUE
    }
    if (verbose) {
      nm_get_logger("analysis.decompose")$info(
        "Training model via backend='%s' with features=%d...", backend, length(covariates)
      )
    }
    build <- nm_build_model(
      df = work, target = "value", backend = backend, covariates = covariates,
      split_method = split_method, train_fraction = train_fraction,
      model_config = model_config, seed = seed, verbose = verbose, cache_dir = cache_dir
    )
    work <- as.data.frame(build$df_prep)
    model <- build$model
    observed_conc <- if (is_log_space) expm1(work$value) else as.numeric(work$value)
  }

  feats <- tryCatch(
    nm_extract_features(model, importance_ascending = importance_ascending),
    error = function(e) {
      if (backend == "h2o" && inherits(model, "H2OModel")) return(model@parameters$x)
      covariates
    }
  )
  if (is.null(feats)) stop("Cannot infer model features; please provide `covariates`.")
  feats <- as.character(feats)

  missing_time <- intersect(.NM_TIME_VARS, setdiff(feats, colnames(work)))
  if (length(missing_time) > 0) work <- .nm_add_date_vars_df(work)

  feats <- intersect(feats, colnames(work))
  if (length(feats) == 0) stop("No valid model features found in `df`.")

  list(df_work = work, model = model, features = feats,
       observed_conc = observed_conc, is_log_space = is_log_space)
}

# Align a normalise() result to the decomposition frame's date vector.
.nm_align_normalised <- function(df_norm, dates, column = "normalised") {
  idx <- match(dates, df_norm$date)
  as.numeric(df_norm[[column]][idx])
}

# Align the per-seed wide matrix of an aggregate = FALSE normalise() call.
.nm_align_draws <- function(df_norm, dates) {
  seed_cols <- setdiff(colnames(df_norm), c("date", "observed", "normalised", "paired", "mc_se"))
  idx <- match(dates, df_norm$date)
  out <- as.matrix(as.data.frame(df_norm)[idx, seed_cols, drop = FALSE])
  storage.mode(out) <- "double"
  out
}

# Convert raw z (multiplicative) or concentration increments into the
# emission-decomposition output columns.
.nm_finalise_emission_scale <- function(result, component_cols, series, base_key,
                                         total_key, scale, is_log_space,
                                         main_effects = NULL, pairwise = NULL) {
  raw_base <- as.numeric(series[[base_key]])
  raw_total <- as.numeric(series[[total_key]])

  if (scale == "additive") {
    base_mean <- mean(raw_base, na.rm = TRUE)
    for (col in component_cols) result[[col]] <- as.numeric(series[[col]])
    if (!is.null(main_effects)) {
      for (nm in names(main_effects)) result[[paste0(nm, "_main")]] <- as.numeric(main_effects[[nm]])
    }
    if (!is.null(pairwise)) {
      for (nm in names(pairwise)) result[[nm]] <- as.numeric(pairwise[[nm]])
    }
    result$emi_total <- raw_total
    result$emi_noise <- raw_base - base_mean
    result$emi_base <- base_mean
    return(result)
  }

  to_z <- function(arr) if (is_log_space) as.numeric(arr) else log1p(pmax(as.numeric(arr), 0))
  z_base <- to_z(raw_base)
  z_total <- to_z(raw_total)
  z_base_mean <- mean(z_base, na.rm = TRUE)
  emi_total_c <- expm1(z_total)
  emi_base_c <- expm1(z_base_mean)
  w <- .nm_lmdi_weight(emi_total_c, rep(emi_base_c, length(emi_total_c)))

  result$emi_total <- emi_total_c
  result$emi_base <- emi_base_c
  result$emi_noise <- w * (z_base - z_base_mean)
  for (col in component_cols) {
    dz <- if (col %in% names(series)) as.numeric(series[[col]]) else z_total * 0
    result[[col]] <- w * dz
    result[[paste0(col, "_factor")]] <- exp(dz)
  }
  if (!is.null(main_effects)) {
    for (nm in names(main_effects)) {
      result[[paste0(nm, "_main")]] <- w * as.numeric(main_effects[[nm]])
    }
  }
  if (!is.null(pairwise)) {
    for (nm in names(pairwise)) result[[nm]] <- w * as.numeric(pairwise[[nm]])
  }
  result
}

# Add the emission total, contributions, diagnostics, SEs and factors, then
# the legacy met_* totals.
.nm_met_result <- function(result, emi_total, contributions,
                           include_diagnostics = FALSE, uncertainty = NULL,
                           factors = NULL) {
  result$emi_total <- as.numeric(emi_total)
  for (nm in names(contributions)) result[[nm]] <- as.numeric(contributions[[nm]])
  contrib_names <- names(contributions)
  contrib_sum <- if (length(contrib_names) > 0) {
    rowSums(result[, contrib_names, drop = FALSE], na.rm = TRUE)
  } else {
    0.0
  }
  if (isTRUE(include_diagnostics)) {
    result$predicted <- result$emi_total + contrib_sum
    result$met_explained <- contrib_sum
    result$residual <- result$observed - result$predicted
  }
  result$met_total <- result$observed - result$emi_total
  result$met_base <- mean(result$met_total, na.rm = TRUE)
  result$met_noise <- result$met_total - (result$met_base + contrib_sum)
  if (!is.null(uncertainty)) {
    for (nm in names(uncertainty)) result[[nm]] <- as.numeric(uncertainty[[nm]])
  }
  if (!is.null(factors)) {
    for (nm in names(factors)) result[[nm]] <- as.numeric(factors[[nm]])
  }
  result
}

# Shared meteorological attribution engine for nm_decom_met and
# nm_shapley_interactions.
.nm_run_met_attribution <- function(df_work, model, feat_sorted, players, method,
                                     n_permutations, seed, verbose, n_samples,
                                     resample_df, resample_pools, conditional_on,
                                     stratify_by, conditional_k, memory_save,
                                     cache_dir, scale, log_transform, is_log_space,
                                     n_cores, include_diagnostics, return_uncertainty,
                                     observed = df_work$value, value_of_many = NULL) {
  result <- data.frame(date = df_work$date, observed = as.numeric(observed))
  result <- result[order(result$date, method = "radix"), , drop = FALSE]
  row.names(result) <- NULL
  dates <- result$date
  is_mult <- identical(scale, "multiplicative")
  norm_log_flag <- isTRUE(is_log_space) && !is_mult
  want_draws <- isTRUE(return_uncertainty)

  output_scale <- function(values) {
    if (norm_log_flag) return(expm1(values))
    if (is_mult && !is_log_space) return(log1p(pmax(values, 0)))
    values
  }

  value_of <- function(resample) {
    df_norm <- nm_normalise(
      df = df_work, model = model, resample_vars = resample,
      resample_df = resample_df, resample_pools = resample_pools,
      conditional_on = conditional_on, stratify_by = stratify_by,
      conditional_k = conditional_k, n_samples = n_samples, seed = seed,
      memory_save = memory_save, verbose = FALSE, aggregate = !want_draws,
      n_cores = 1L, cache_dir = cache_dir,
      log_transform = if (want_draws) FALSE else norm_log_flag
    )
    if (!want_draws) {
      vals <- .nm_align_normalised(df_norm, dates)
      if (is_mult && !is_log_space) vals <- log1p(pmax(vals, 0))
      return(vals)
    }
    raw <- .nm_align_draws(df_norm, dates)
    point <- output_scale(rowMeans(raw, na.rm = TRUE))
    draws <- output_scale(raw)
    draws + (point - rowMeans(draws, na.rm = TRUE))
  }

  core <- .nm_attribute_core(players, value_of, method, n_permutations, seed, verbose,
                             value_of_many = value_of_many)
  key_all <- if (length(players)) paste(seq_along(players), collapse = ",") else "none"
  mean_values <- lapply(core$values, .nm_mean_series)
  mean_contribs <- lapply(core$contributions, .nm_mean_series)

  uncertainty_cols <- NULL
  factor_cols <- NULL
  if (!is_mult) {
    emi_out <- mean_values[["none"]]
    contribs_out <- mean_contribs
    out_values <- mean_values
    if (want_draws) {
      uncertainty_cols <- list(emi_total_se = .nm_mc_se(core$emi_total))
      for (nm in names(core$contributions)) {
        uncertainty_cols[[paste0(nm, "_se")]] <-
          sqrt(.nm_mc_se(core$contributions[[nm]])^2 + core$perm_se[[nm]]^2)
      }
    }
  } else {
    z_emi <- mean_values[["none"]]
    z_pred <- mean_values[[key_all]]
    emi_out <- expm1(z_emi)
    pred_c <- expm1(z_pred)
    w <- .nm_lmdi_weight(pred_c, emi_out)
    contribs_out <- lapply(mean_contribs, function(dz) w * dz)
    factor_cols <- lapply(mean_contribs, exp)
    names(factor_cols) <- paste0(names(mean_contribs), "_factor")
    out_values <- lapply(mean_values, function(z) w * z)
    if (want_draws) {
      uncertainty_cols <- list(emi_total_se = (1 + pmax(emi_out, 0)) * .nm_mc_se(core$emi_total))
      for (nm in names(core$contributions)) {
        se_z <- sqrt(.nm_mc_se(core$contributions[[nm]])^2 + core$perm_se[[nm]]^2)
        uncertainty_cols[[paste0(nm, "_se")]] <- abs(w) * se_z
      }
    }
  }

  frame <- .nm_met_result(
    result, emi_out, contribs_out,
    include_diagnostics = include_diagnostics,
    uncertainty = uncertainty_cols, factors = factor_cols
  )
  list(frame = frame, contributions = contribs_out, values = out_values)
}


#' Atmospheric-Physics Grouping Taxonomy
#'
#' Named list of predictor-name sets used by [nm_suggest_met_groups()] to
#' pre-group meteorological and transport variables before decomposition:
#' `dynamics` (wind and boundary layer), `thermodynamics` (temperature,
#' humidity, radiation, clouds), and `synoptic_removal` (pressure and
#' precipitation). Trajectory descriptors are recognised by their `traj_`
#' prefix rather than listed here.
#'
#' @format A named list of character vectors.
#'
#' @examples
#' names(MET_PHYSICAL_GROUPS)
#' MET_PHYSICAL_GROUPS$dynamics
#'
#' @export
MET_PHYSICAL_GROUPS <- list(
  dynamics = c("ws", "wd", "u10", "v10", "blh", "pblh", "mixdepth",
               "wind_speed", "wind_dir"),
  thermodynamics = c("t2m", "temp", "air_temp", "d2m", "rh", "rh2m", "ssrd",
                    "ssr", "srad", "solar", "tcc", "cloud"),
  synoptic_removal = c("sp", "msl", "pres", "pressure", "tp", "rain",
                       "rainfall", "precip", "precipitation")
)

#' Group Meteorological and Transport Predictors by Physical Regime
#'
#' Organises non-time predictors into atmospheric-physics groups suitable for
#' `nm_decom_met(groups = ...)`: `dynamics` (wind and boundary layer),
#' `thermodynamics` (temperature, humidity, radiation, clouds),
#' `synoptic_removal` (pressure and precipitation), `transport` (`traj_*`
#' trajectory descriptors, excluding QC bookkeeping columns such as
#' `traj_n_endpoints` and `traj_age_max_h`), and `other` for the rest.
#' Empty groups are omitted.
#'
#' @param features Character vector of model feature names.
#' @param custom_groups Named list of character vectors, or NULL (default).
#'        Groups listed here are placed first and claim their features before
#'        the physical taxonomy is applied.
#'
#' @return A named list of character vectors.
#'
#' @examples
#' nm_suggest_met_groups(c("ws", "blh", "t2m", "ssrd", "sp", "tp",
#'                          "traj_footprint_sw", "traj_n_endpoints",
#'                          "hour", "traffic_flow"))
#'
#' @export
nm_suggest_met_groups <- function(features, custom_groups = NULL) {
  features <- as.character(features)
  seen <- character(0)
  candidates <- character(0)
  for (col in features) {
    if (col %in% seen || col %in% .NM_TIME_VARS) next
    if (exists(".nm_is_trajectory_qc_column", mode = "function") &&
        .nm_is_trajectory_qc_column(col)) next
    seen <- c(seen, col)
    candidates <- c(candidates, col)
  }

  out <- list()
  claimed <- character(0)
  if (!is.null(custom_groups)) {
    custom_groups <- as.list(custom_groups)
    for (g_name in names(custom_groups)) {
      members <- as.character(custom_groups[[g_name]])
      kept <- members[members %in% candidates & !members %in% claimed]
      if (length(kept) > 0) {
        out[[g_name]] <- kept
        claimed <- c(claimed, kept)
      }
    }
  }

  for (col in candidates) {
    if (col %in% claimed) next
    low <- tolower(col)
    grp <- if (low %in% MET_PHYSICAL_GROUPS$dynamics) {
      "dynamics"
    } else if (low %in% MET_PHYSICAL_GROUPS$thermodynamics) {
      "thermodynamics"
    } else if (low %in% MET_PHYSICAL_GROUPS$synoptic_removal) {
      "synoptic_removal"
    } else if (startsWith(col, "traj_")) {
      "transport"
    } else {
      "other"
    }
    out[[grp]] <- c(out[[grp]], col)
    claimed <- c(claimed, col)
  }
  out
}


#' Order-Independent Shapley Decomposition of Time-Scale Components
#'
#' @description
#' Evaluates exact Shapley values over whichever of `date_unix`,
#' `day_julian`, `weekday`, and `hour` are model features (at most
#' `2^4 = 16` coalitions), resolving the order sensitivity between trend and
#' seasonality in [nm_decom_emi()]. With `include_interactions = TRUE`,
#' also exposes adjusted main effects (`{var}_main`) and second-order
#' interaction terms (for example `date_unix:day_julian`, which captures a
#' non-repeating annual anomaly such as a lockdown).
#'
#' @param df Input data frame carrying `date` and the target.
#' @param model Pre-trained model, or NULL to train one from `covariates`.
#' @param target Target column name. Default `"value"`.
#' @param covariates Model predictors when `model` is NULL.
#' @param backend Training backend: `"lightgbm"` (default) or `"h2o"`.
#' @param split_method,train_fraction,model_config,seed Training options
#'        used when `model` is NULL.
#' @param n_samples Monte Carlo draws per coalition. Default 300.
#' @param n_cores CPU cores for H2O allocation and the normalisation
#'        workers.
#' @param max_mem_size H2O memory setting.
#' @param resample_df,resample_pools,conditional_on,stratify_by,conditional_k
#'        Forwarded to every [nm_normalise()] call.
#' @param memory_save,verbose,cache_dir Standard performance and logging
#'        options.
#' @param scale `"additive"` (default) or `"multiplicative"` (LMDI
#'        log-scale closure plus `_factor` columns).
#' @param log_transform Whether `df` and `model` already live on the
#'        `log1p` scale.
#' @param exact_base If TRUE, evaluate the unfixed baseline analytically from
#'        one pool-mean predict pass when the configuration permits it.
#' @param include_interactions If TRUE (default) and at least two time
#'        players are present, return `_main` and pairwise interaction
#'        columns.
#'
#' @return A data frame with `date`, `observed`, the Shapley component
#'   columns, optional interaction columns, `emi_total`, `emi_noise`, and
#'   `emi_base` (plus `_factor` columns in multiplicative mode).
#'
#' @export
nm_decom_emi_shapley <- function(df = NULL, model = NULL, target = "value",
                                 covariates = NULL, backend = "lightgbm",
                                 split_method = "random", train_fraction = 0.75,
                                 model_config = NULL, n_samples = 300, seed = 7654321,
                                 n_cores = NULL, max_mem_size = NULL,
                                 resample_df = NULL, memory_save = FALSE, verbose = TRUE,
                                 cache_dir = NULL, resample_pools = NULL,
                                 conditional_on = NULL, stratify_by = NULL,
                                 conditional_k = NULL, scale = "additive",
                                 log_transform = FALSE, exact_base = FALSE,
                                 include_interactions = TRUE) {
  .nm_validate_shared_options(scale, conditional_k)
  if (backend == "h2o") {
    nm_init_h2o(n_cores = n_cores, max_mem_size = max_mem_size, verbose = verbose)
    h2o::h2o.no_progress()
  }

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

  time_players <- .NM_TIME_VARS[
    .NM_TIME_VARS %in% model_feats & .NM_TIME_VARS %in% colnames(df_work)
  ]
  all_model_vars <- setdiff(model_feats, "value")
  met_vars <- setdiff(all_model_vars, time_players)
  players <- lapply(time_players, function(v) list(name = v, feats = v))
  norm_log_flag <- isTRUE(is_log_space) && scale != "multiplicative"
  n_rows <- length(observed_conc)

  value_of <- function(resample_time) {
    full_resample <- model_feats[
      model_feats != "value" & (model_feats %in% met_vars | model_feats %in% resample_time)
    ]
    if (setequal(resample_time, time_players) && isTRUE(exact_base) &&
        .nm_can_use_analytic_base(model, stratify_by, full_resample,
                                  resample_pools, model_feats)) {
      return(.nm_analytic_base_value(
        df_work, model, resample_df, conditional_on, is_log_space, scale, n_rows
      ))
    }
    step_strat <- .nm_step_stratify_by(stratify_by, full_resample)
    df_norm <- nm_normalise(
      df = df_work, model = model, resample_vars = full_resample,
      resample_df = resample_df, resample_pools = resample_pools,
      conditional_on = conditional_on, stratify_by = step_strat,
      conditional_k = conditional_k, n_samples = n_samples, seed = seed,
      memory_save = memory_save, verbose = FALSE, aggregate = TRUE,
      n_cores = n_cores, cache_dir = cache_dir, log_transform = norm_log_flag
    )
    vals <- .nm_align_normalised(df_norm, df_work$date)
    if (scale == "multiplicative" && !is_log_space) vals <- log1p(pmax(vals, 0))
    vals
  }

  core <- .nm_attribute_core(players, value_of, "shapley", NULL, seed, verbose,
                             value_of_many = NULL)
  all_key <- if (length(players)) paste(seq_along(players), collapse = ",") else "none"
  raw_base <- core$emi_total
  raw_total <- core$values[[all_key]]

  main_eff <- NULL
  pair_eff <- NULL
  if (isTRUE(include_interactions) && length(time_players) >= 2) {
    inter <- .nm_compute_interaction_indices(time_players, core$values, core$contributions)
    main_eff <- inter$main_effects
    pair_eff <- inter$pairwise
  }

  result <- data.frame(date = df_work$date, observed = observed_conc)
  series <- c(
    list(`__base__` = raw_base, `__total__` = raw_total),
    core$contributions
  )
  .nm_finalise_emission_scale(
    result, time_players, series, base_key = "__base__", total_key = "__total__",
    scale = scale,
    is_log_space = if (scale == "multiplicative") TRUE else is_log_space,
    main_effects = main_eff, pairwise = pair_eff
  )
}


# Extract raw TreeSHAP contributions (rows x (features + 1)) from a model.
.nm_predict_tree_contrib <- function(model, X_df, feat_names, n_cores = NULL) {
  if (!inherits(model, "lgb.Booster")) {
    stop(sprintf("Model type '%s' does not expose TreeSHAP pred_contrib.",
                 paste(class(model), collapse = "/")))
  }
  nm_require("lightgbm")
  X_df <- as.data.frame(X_df)[feat_names]
  factor_levels <- attr(model, "factor_levels")
  x <- if (length(factor_levels) > 0) {
    nm_lgb_apply_encoding(X_df, feat_names, factor_levels)
  } else {
    as.matrix(X_df)
  }
  x[!is.finite(x)] <- 0
  arr <- tryCatch(
    stats::predict(model, x, type = "contrib"),
    error = function(e) stats::predict(model, x, predcontrib = TRUE)
  )
  arr <- as.matrix(arr)
  expected <- c(nrow(X_df), length(feat_names) + 1L)
  if (!all(dim(arr) == expected)) {
    stop(sprintf("TreeSHAP contribution shape mismatch: expected (%d, %d), got (%d, %d).",
                 expected[1], expected[2], nrow(arr), ncol(arr)))
  }
  storage.mode(arr) <- "double"
  arr
}


#' Observational TreeSHAP Meteorological Attribution
#'
#' @description
#' Observational path-dependent TreeSHAP attribution for tree models,
#' complementing the interventional Monte Carlo Shapley of
#' [nm_decom_met()]. Conditioning each split on the training joint path
#' distribution keeps highly collinear predictors on-manifold. Use
#' [nm_compare_attributions()] to inspect discrepancies caused by
#' collinear extrapolation.
#'
#' @param df Data frame carrying `date`, `target`, and the model features.
#' @param model Trained lightgbm model.
#' @param target Target column name. Default `"value"`.
#' @param groups Optional named list of feature groups, as in
#'        [nm_decom_met()].
#' @param include_diagnostics If TRUE (default), add `predicted`,
#'        `met_explained`, and `residual`.
#' @param n_cores Accepted for API symmetry; R's TreeSHAP prediction is
#'        single-threaded here.
#'
#' @return A data frame with the same meteorological result columns as
#'   [nm_decom_met()], computed from TreeSHAP contributions.
#'
#' @export
nm_decom_met_treeshap <- function(df, model, target = "value", groups = NULL,
                                  include_diagnostics = TRUE, n_cores = NULL) {
  if (is.null(df)) stop("`df` must be provided.")
  work <- nm_process_date(df)
  if (!"date" %in% colnames(work)) stop("Could not find or create a 'date' column.")
  if (!target %in% colnames(work)) {
    stop(sprintf("`df` does not contain the target column '%s'.", target))
  }
  work <- as.data.frame(work[!is.na(work$date), , drop = FALSE])
  work <- work[order(work$date, method = "radix"), , drop = FALSE]
  row.names(work) <- NULL

  feat_names <- tryCatch(nm_extract_features(model), error = function(e) {
    stop("Could not extract feature names from `model` for TreeSHAP.")
  })
  feat_names <- as.character(feat_names)
  missing_time <- intersect(.NM_TIME_VARS, setdiff(feat_names, colnames(work)))
  if (length(missing_time) > 0) work <- .nm_add_date_vars_df(work)
  missing <- setdiff(feat_names, colnames(work))
  if (length(missing) > 0) {
    stop(sprintf("`df` is missing model features required for TreeSHAP: %s.",
                 paste(missing, collapse = ", ")))
  }

  arr <- .nm_predict_tree_contrib(model, work[, feat_names, drop = FALSE],
                                  feat_names, n_cores = n_cores)
  shap_by_feat <- lapply(seq_along(feat_names), function(i) as.numeric(arr[, i]))
  names(shap_by_feat) <- feat_names
  bias <- as.numeric(arr[, ncol(arr)])

  emi_total <- bias
  for (t_var in intersect(feat_names, .NM_TIME_VARS)) {
    emi_total <- emi_total + shap_by_feat[[t_var]]
  }
  met_feats <- setdiff(feat_names, .NM_TIME_VARS)
  if (!is.null(groups)) {
    players <- .nm_players_from_groups(groups, met_feats)
    contributions <- lapply(players, function(p) {
      Reduce(`+`, shap_by_feat[p$feats])
    })
    names(contributions) <- vapply(players, function(p) p$name, character(1))
  } else {
    contributions <- shap_by_feat[met_feats]
  }

  result <- data.frame(date = work$date, observed = as.numeric(work[[target]]))
  .nm_met_result(result, emi_total, contributions,
                 include_diagnostics = include_diagnostics)
}


#' Compare Interventional and Conditional Attributions
#'
#' @description
#' Aligns two attribution tables on shared timestamps and reports, per
#' component, Pearson correlation, RMSE, MAE, mean difference, spread ratio,
#' and the normalised out-of-distribution discrepancy `rmse / sd(reference)`.
#'
#' @param interventional,conditional Data frames from [nm_decom_met()] and
#'        [nm_decom_met_treeshap()] (or another attribution source).
#' @param cols Optional character vector of components to compare. Defaults
#'        to the shared numeric contribution columns.
#'
#' @return A data frame with one row per component and columns
#'   `component`, `pearson_r`, `rmse`, `mae`, `mean_diff`,
#'   `std_interventional`, `std_conditional`, `std_ratio`, and
#'   `ood_discrepancy`.
#'
#' @export
nm_compare_attributions <- function(interventional, conditional, cols = NULL) {
  a <- as.data.frame(interventional)
  b <- as.data.frame(conditional)
  has_date_a <- "date" %in% colnames(a)
  has_date_b <- "date" %in% colnames(b)
  if (has_date_a != has_date_b) {
    stop("Both tables must carry `date`, or neither (row names are then used).")
  }
  if (has_date_a) {
    a$.__nm_key__ <- as.character(a$date)
    b$.__nm_key__ <- as.character(b$date)
  } else {
    a$.__nm_key__ <- row.names(a)
    b$.__nm_key__ <- row.names(b)
  }
  shared <- intersect(a$.__nm_key__, b$.__nm_key__)
  if (length(shared) == 0) {
    stop("`interventional` and `conditional` share no overlapping timestamps.")
  }
  a <- a[match(shared, a$.__nm_key__), , drop = FALSE]
  b <- b[match(shared, b$.__nm_key__), , drop = FALSE]

  numeric_a <- names(a)[vapply(a, is.numeric, logical(1))]
  numeric_b <- names(b)[vapply(b, is.numeric, logical(1))]
  if (is.null(cols)) {
    skip <- c(.NM_MET_RESULT_COLUMNS, .NM_TIME_VARS, "emi_base", "emi_noise")
    comp_cols <- intersect(numeric_a, numeric_b)
    comp_cols <- setdiff(comp_cols, skip)
    comp_cols <- comp_cols[!grepl("(_se|_factor|_ci_low|_ci_high)$", comp_cols)]
  } else {
    comp_cols <- as.character(cols)
    comp_cols <- comp_cols[comp_cols %in% numeric_a & comp_cols %in% numeric_b]
  }
  if (length(comp_cols) == 0) {
    stop("No shared numeric contribution columns to compare.")
  }

  rows <- lapply(comp_cols, function(col) {
    va <- as.numeric(a[[col]])
    vb <- as.numeric(b[[col]])
    fin <- is.finite(va) & is.finite(vb)
    va_f <- va[fin]
    vb_f <- vb[fin]
    diff <- va_f - vb_f
    std_a <- if (length(va_f)) sqrt(mean((va_f - mean(va_f))^2)) else NA_real_
    std_b <- if (length(vb_f)) sqrt(mean((vb_f - mean(vb_f))^2)) else NA_real_
    rmse <- if (length(diff)) sqrt(mean(diff^2)) else NA_real_
    corr <- if (length(va_f) >= 2 && is.finite(std_a) && is.finite(std_b) &&
                std_a > 1e-12 && std_b > 1e-12) {
      stats::cor(va_f, vb_f)
    } else {
      NA_real_
    }
    data.frame(
      component = col,
      pearson_r = corr,
      rmse = rmse,
      mae = if (length(diff)) mean(abs(diff)) else NA_real_,
      mean_diff = if (length(diff)) mean(diff) else NA_real_,
      std_interventional = std_a,
      std_conditional = std_b,
      std_ratio = if (is.finite(std_a) && std_a > 1e-12) std_b / std_a else NA_real_,
      ood_discrepancy = if (is.finite(std_a) && std_a > 1e-12) rmse / std_a else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}


.nm_pop_sd <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  sqrt(mean((x - mean(x))^2))
}


#' Main Effects and Pairwise Shapley Interactions
#'
#' @description
#' Decomposes the meteorological attribution into pure main effects and
#' pairwise Grabisch-Roubens second-order Shapley interactions, using the
#' `2^k` coalition values already evaluated by exact Shapley attribution
#' (no extra model predictions). Exact closure holds row-wise:
#' `sum(main effects) + sum(pairwise) == decomposition$met_explained`.
#'
#' A model with only calendar features is valid: the main-effect and
#' pairwise tables then have no component columns, and `summary` is empty
#' but carries its standard columns.
#'
#' @param df,model,target,covariates,backend,split_method,train_fraction,model_config,seed,n_samples,n_cores,max_mem_size,resample_df,memory_save,verbose,cache_dir
#'        As in [nm_decom_met()].
#' @param groups,attribution Optional grouping and attribution method; only
#'        `attribution = "shapley"` (or NULL) is accepted.
#' @param importance_ascending Whether the feature importance order is
#'        ascending.
#' @param resample_pools,conditional_on,stratify_by,conditional_k Forwarded
#'        to every [nm_normalise()] call.
#' @param scale,log_transform Attribution scale and input scale.
#'
#' @return An object of class `nm_shapley_interactions`: a list with
#'   `decomposition`, `main_effects`, `pairwise`, `mean_matrix`,
#'   `std_matrix`, and `summary`.
#'
#' @export
nm_shapley_interactions <- function(df = NULL, model = NULL, target = "value",
                                    covariates = NULL, backend = "lightgbm",
                                    split_method = "random", train_fraction = 0.75,
                                    model_config = NULL, n_samples = 300, seed = 7654321,
                                    importance_ascending = FALSE, n_cores = NULL,
                                    max_mem_size = NULL, resample_df = NULL,
                                    memory_save = FALSE, verbose = TRUE, cache_dir = NULL,
                                    groups = NULL, attribution = NULL,
                                    resample_pools = NULL, conditional_on = NULL,
                                    stratify_by = NULL, conditional_k = NULL,
                                    scale = "additive", log_transform = FALSE) {
  if (!is.null(attribution) && !identical(attribution, "shapley")) {
    stop("`nm_shapley_interactions` requires attribution = 'shapley'.")
  }
  .nm_validate_shared_options(scale, conditional_k)
  if (backend == "h2o") {
    nm_init_h2o(n_cores = n_cores, max_mem_size = max_mem_size, verbose = verbose)
    h2o::h2o.no_progress()
  }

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
  is_log_space <- prep$is_log_space

  contrib_candidates <- setdiff(feat_sorted, .NM_TIME_VARS)
  plan <- .nm_attribution_plan(
    features = contrib_candidates, groups = groups, attribution = "shapley",
    n_permutations = NULL, variable_order = NULL
  )
  player_names <- vapply(plan$players, function(p) p$name, character(1))

  run <- .nm_run_met_attribution(
    df_work = df_work, model = model, feat_sorted = feat_sorted,
    players = plan$players, method = "shapley", n_permutations = NULL,
    seed = seed, verbose = verbose, n_samples = n_samples,
    resample_df = resample_df, resample_pools = resample_pools,
    conditional_on = conditional_on, stratify_by = stratify_by,
    conditional_k = conditional_k, memory_save = memory_save,
    cache_dir = cache_dir, scale = scale, log_transform = log_transform,
    is_log_space = is_log_space, n_cores = n_cores,
    include_diagnostics = TRUE, return_uncertainty = FALSE
  )
  frame <- run$frame
  inter <- .nm_compute_interaction_indices(player_names, run$values, run$contributions)

  make_effects <- function(effects) {
    out <- data.frame(date = frame$date)
    for (nm in names(effects)) out[[nm]] <- as.numeric(effects[[nm]])
    out
  }
  main_df <- make_effects(inter$main_effects)
  pair_df <- make_effects(inter$pairwise)

  k <- length(player_names)
  mean_mat <- matrix(0, nrow = k, ncol = k, dimnames = list(player_names, player_names))
  std_mat <- matrix(0, nrow = k, ncol = k, dimnames = list(player_names, player_names))
  summary_rows <- list()
  for (i in seq_len(k)) {
    nm <- player_names[i]
    arr <- frame[[nm]]
    m_val <- mean(arr, na.rm = TRUE)
    s_val <- .nm_pop_sd(arr)
    mean_mat[i, i] <- m_val
    std_mat[i, i] <- s_val
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      term = nm, kind = "main", mean = m_val, std = s_val,
      mean_abs = mean(abs(arr), na.rm = TRUE),
      max_abs = if (length(arr)) max(abs(arr), na.rm = TRUE) else 0,
      stringsAsFactors = FALSE
    )
  }
  if (k >= 2) {
    for (i in seq_len(k)) {
      for (j in seq_len(k)) {
        if (j <= i) next
        pname <- paste0(player_names[i], ":", player_names[j])
        arr <- pair_df[[pname]]
        m_val <- mean(arr, na.rm = TRUE)
        s_val <- .nm_pop_sd(arr)
        mean_mat[i, j] <- mean_mat[j, i] <- m_val
        std_mat[i, j] <- std_mat[j, i] <- s_val
        summary_rows[[length(summary_rows) + 1L]] <- data.frame(
          term = pname, kind = "interaction", mean = m_val, std = s_val,
          mean_abs = mean(abs(arr), na.rm = TRUE),
          max_abs = if (length(arr)) max(abs(arr), na.rm = TRUE) else 0,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  if (length(summary_rows) > 0) {
    summary_df <- do.call(rbind, summary_rows)
    summary_df <- summary_df[order(-summary_df$std, -summary_df$mean_abs), , drop = FALSE]
    row.names(summary_df) <- NULL
  } else {
    summary_df <- data.frame(
      term = character(0), kind = character(0), mean = numeric(0),
      std = numeric(0), mean_abs = numeric(0), max_abs = numeric(0),
      stringsAsFactors = FALSE
    )
  }

  structure(
    list(
      decomposition = frame, main_effects = main_df, pairwise = pair_df,
      mean_matrix = mean_mat, std_matrix = std_mat, summary = summary_df
    ),
    class = "nm_shapley_interactions"
  )
}


#' @export
print.nm_shapley_interactions <- function(x, ...) {
  cat("Shapley interactions\n")
  k <- nrow(x$mean_matrix)
  cat(sprintf("  players: %d   rows: %d\n", k, nrow(x$decomposition)))
  if (nrow(x$summary) > 0) {
    print(utils::head(x$summary, 10L), row.names = FALSE)
  } else {
    cat("  no meteorological players; summary is empty\n")
  }
  invisible(x)
}


# Folds for cross_fit_decompose: either contiguous equal-sized blocks or
# calendar-frequency groups.
.nm_cross_fit_folds <- function(dates, n_folds, block_freq) {
  if (!is.null(block_freq)) {
    freq <- trimws(block_freq)
    m <- regmatches(freq, regexec("^([0-9.]+)\\s*([DdHh])$", freq))[[1]]
    if (length(m) == 3) {
      step <- as.numeric(m[2]) * if (tolower(m[3]) == "d") 86400 else 3600
      if (!is.finite(step) || step <= 0) stop("`block_freq` must be a positive span.")
      t <- as.numeric(dates)
      grp <- floor((t - min(t)) / step)
    } else {
      grp <- as.integer(cut(dates, breaks = freq))
    }
    if (anyNA(grp)) {
      stop("`block_freq` did not partition every timestamp; use e.g. '20D' or '12H'.")
    }
    folds <- split(seq_along(dates), grp)
  } else {
    n <- length(dates)
    k <- as.integer(n_folds)
    if (is.na(k) || k < 2 || k > n) {
      stop(sprintf("`n_folds` must be between 2 and nrow(df) (%d), got %s.", n, n_folds))
    }
    sizes <- rep(n %/% k, k)
    rem <- n %% k
    if (rem > 0) sizes[seq_len(rem)] <- sizes[seq_len(rem)] + 1L
    ends <- cumsum(sizes)
    starts <- c(1L, head(ends, -1L) + 1L)
    folds <- lapply(seq_len(k), function(i) seq.int(starts[i], ends[i]))
  }
  keep <- vapply(folds, length, integer(1)) > 0
  folds <- folds[keep]
  folds[order(vapply(folds, min, integer(1)))]
}


#' Out-of-Fold Temporally Blocked Decomposition
#'
#' @description
#' Trains one model per contiguous temporal block (excluding that block plus
#' an optional `embargo_hours` buffer on either side) and runs
#' [nm_decom_met()], [nm_decom_emi()], or [nm_decom_emi_shapley()] strictly
#' out of sample on each held-out block before stitching the record back
#' together. Imputation statistics come from each fold's training rows only,
#' so a held-out block never leaks into its own fill values.
#'
#' @param df Input data frame carrying `date`, the target, and covariates.
#' @param target Target column name. Default `"value"`.
#' @param covariates Model predictors.
#' @param backend Training backend: `"lightgbm"` (default) or `"h2o"`.
#' @param method `"meteorology"` (default), `"emission"`, or
#'        `"emission_shapley"`.
#' @param n_folds Number of contiguous blocks when `block_freq` is NULL.
#' @param block_freq Optional calendar block span such as `"20D"` or
#'        `"12H"`; overrides `n_folds`.
#' @param embargo_hours Hours excluded on both sides of each held-out block.
#' @param resample_pool `"full"` (default) draws the fold's resample pool
#'        from the whole record; `"train"` from the fold's training rows.
#' @param n_samples,seed,model_config,n_cores,memory_save,verbose,cache_dir,max_mem_size
#'        Training and normalisation options.
#' @param ... Further arguments forwarded to the chosen decomposition
#'        function (`scale`, `log_transform`, `stratify_by`,
#'        `conditional_k`, `include_diagnostics`, `groups`, ...).
#'
#' @return The stitched decomposition data frame, sorted by date.
#'
#' @export
nm_cross_fit_decompose <- function(df, target = "value", covariates, backend = "lightgbm",
                                   method = "meteorology", n_folds = 5,
                                   block_freq = NULL, embargo_hours = 0,
                                   resample_pool = "full", n_samples = 300,
                                   seed = 7654321, model_config = NULL, n_cores = NULL,
                                   memory_save = FALSE, verbose = TRUE,
                                   cache_dir = NULL, max_mem_size = NULL, ...) {
  if (!method %in% c("emission", "meteorology", "emission_shapley")) {
    stop(sprintf("Unsupported `method` '%s': expected 'meteorology', 'emission', or 'emission_shapley'.",
                 method))
  }
  if (!resample_pool %in% c("full", "train")) {
    stop(sprintf("`resample_pool` must be 'full' or 'train', got '%s'.", resample_pool))
  }
  if (!is.numeric(embargo_hours) || length(embargo_hours) != 1 || embargo_hours < 0) {
    stop("`embargo_hours` must be non-negative.")
  }
  if (is.null(covariates) || length(covariates) == 0) {
    stop("`covariates` must be non-empty.")
  }
  dots <- list(...)
  scale <- if (is.null(dots$scale)) "additive" else dots$scale
  log_transform <- isTRUE(dots$log_transform)
  conditional_k <- dots$conditional_k
  .nm_validate_shared_options(scale, conditional_k)
  if (backend == "h2o") {
    nm_init_h2o(n_cores = n_cores, max_mem_size = max_mem_size, verbose = verbose)
    h2o::h2o.no_progress()
  }

  work <- nm_process_date(df)
  if (!"date" %in% colnames(work) || !target %in% colnames(work)) {
    stop(sprintf("`df` must contain 'date' and target column '%s'.", target))
  }
  if (target != "value") work$value <- work[[target]]
  work <- as.data.frame(work[!is.na(work$date) & !is.na(work$value), , drop = FALSE])
  work <- work[order(work$date, method = "radix"), , drop = FALSE]
  row.names(work) <- NULL
  if (nrow(work) == 0) {
    stop("No valid dated observations available for `nm_cross_fit_decompose`.")
  }
  use_covs <- as.character(covariates)
  if (any(.NM_TIME_VARS %in% use_covs & !.NM_TIME_VARS %in% colnames(work))) {
    work <- .nm_add_date_vars_df(work)
  }
  use_covs <- intersect(use_covs, colnames(work))
  if (length(use_covs) == 0) stop("No requested covariates found in `df`.")

  work_fit <- work
  is_log_work <- log_transform
  if (scale == "multiplicative" && !is_log_work) {
    if (any(work_fit$value < 0, na.rm = TRUE)) {
      stop("Cannot apply scale = 'multiplicative' with negative target values.")
    }
    work_fit <- as.data.frame(nm_log1p_target(work_fit, "value"))
    is_log_work <- TRUE
  }

  dates <- work_fit$date
  folds <- .nm_cross_fit_folds(dates, n_folds, block_freq)
  if (length(folds) < 2) {
    stop("Temporal partitioning produced fewer than 2 non-empty folds.")
  }

  parts <- list()
  for (f_idx in seq_along(folds)) {
    test_idx <- folds[[f_idx]]
    t_lo <- min(as.numeric(dates[test_idx]))
    t_hi <- max(as.numeric(dates[test_idx]))
    train_mask <- if (embargo_hours > 0) {
      as.numeric(dates) < (t_lo - embargo_hours * 3600) |
        as.numeric(dates) > (t_hi + embargo_hours * 3600)
    } else {
      !seq_along(dates) %in% test_idx
    }
    if (!any(train_mask)) {
      stop(sprintf(paste0("Fold %d has zero training rows after embargo (%s h); ",
                          "reduce embargo_hours or increase data span."),
                   f_idx, format(embargo_hours)))
    }

    # Fold-local imputation: medians and modes are learned on the training
    # rows (set == "training") and applied to every frame of the fold.
    marked <- work_fit
    marked$set <- ifelse(train_mask, "training", "test")
    imp <- .nm_impute_fold(marked, strategy = "train_median")
    imp$set <- NULL
    df_train <- imp[train_mask, , drop = FALSE]
    df_test <- imp[test_idx, , drop = FALSE]
    row.names(df_train) <- NULL
    row.names(df_test) <- NULL

    ext_pool <- dots$resample_df
    if (!is.null(ext_pool)) {
      fold_pool <- ext_pool
    } else if (resample_pool == "full") {
      fold_pool <- imp
    } else {
      fold_pool <- df_train
    }

    fold_model <- nm_train_model(
      df = df_train, target = "value", backend = backend,
      covariates = use_covs, model_config = model_config,
      seed = seed + f_idx, verbose = verbose, cache_dir = cache_dir
    )

    call_dots <- dots
    call_dots[c("df", "model", "target", "covariates", "backend", "n_samples",
                "seed", "n_cores", "memory_save", "verbose", "cache_dir",
                "resample_df", "log_transform")] <- NULL
    base_args <- list(
      df = df_test, model = fold_model, target = "value",
      covariates = use_covs, backend = backend, n_samples = n_samples,
      seed = seed, n_cores = n_cores, memory_save = memory_save,
      verbose = verbose, cache_dir = cache_dir, resample_df = fold_pool,
      log_transform = is_log_work
    )
    decomp_fun <- if (method == "meteorology") {
      nm_decom_met
    } else if (method == "emission") {
      nm_decom_emi
    } else {
      nm_decom_emi_shapley
    }
    allowed <- names(formals(decomp_fun))
    call_dots <- call_dots[names(call_dots) %in% allowed]
    part <- do.call(decomp_fun, c(base_args, call_dots))
    parts[[length(parts) + 1L]] <- part
  }

  stitched <- do.call(rbind, parts)
  stitched <- stitched[order(stitched$date, method = "radix"), , drop = FALSE]
  row.names(stitched) <- NULL

  if (method == "meteorology") {
    stitched$met_total <- stitched$observed - stitched$emi_total
    stitched$met_base <- mean(stitched$met_total, na.rm = TRUE)
    excluded <- union(.NM_MET_RESULT_COLUMNS, .NM_TIME_VARS)
    c_cols <- setdiff(colnames(stitched), excluded)
    c_cols <- c_cols[!grepl("(_se|_factor)$", c_cols)]
    c_sum <- if (length(c_cols) > 0) {
      rowSums(stitched[, c_cols, drop = FALSE], na.rm = TRUE)
    } else {
      0.0
    }
    stitched$met_noise <- stitched$met_total - (stitched$met_base + c_sum)
    if (isTRUE(dots$include_diagnostics)) {
      stitched$predicted <- stitched$emi_total + c_sum
      stitched$met_explained <- c_sum
      stitched$residual <- stitched$observed - stitched$predicted
    }
  } else if ("emi_base" %in% colnames(stitched) && "emi_noise" %in% colnames(stitched)) {
    g_base <- mean(stitched$emi_base, na.rm = TRUE)
    stitched$emi_noise <- stitched$emi_noise + (stitched$emi_base - g_base)
    stitched$emi_base <- g_base
  }
  stitched
}
