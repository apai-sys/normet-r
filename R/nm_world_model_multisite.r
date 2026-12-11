# Hierarchical Multi-Site Separable Atmospheric World Model
#
# Ported from Python normet world_model/multisite.py (pure base R SVD/solve +
# Huber IRLS on top of nm_fit_world_model / nm_wm_normalise).
#
# Provides:
#   nm_fit_multisite_world_model  - fit per-site world models & regional factors
#   nm_wm_multisite_decompose     - return regional/local network decomposition
#   nm_wm_local_anomaly_scores    - robust z-scores of site-local residuals
#   nm_wm_regional_what_if        - scaled/ablated regional plume counterfactual
#   print.nm_multisite_world_model / print.nm_multisite_decomposition


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

#' Validate Fitted Multisite World Model
#' @noRd
.nm_wm_ms_require_fitted <- function(model) {
  if (!inherits(model, "nm_multisite_world_model") ||
      !isTRUE(model$is_fitted) ||
      is.null(model$decomposition)) {
    stop(
      "`model` must be a fitted 'nm_multisite_world_model' from nm_fit_multisite_world_model().",
      call. = FALSE
    )
  }
  model$decomposition
}


#' Resolve World Model Config and Ellipsis Overrides
#' @noRd
.nm_wm_ms_resolve_config <- function(config, dots) {
  base_cfg <- if (is.null(config)) {
    unclass(nm_world_model_config())
  } else if (inherits(config, "nm_world_model_config")) {
    unclass(config)
  } else if (is.list(config)) {
    defaults <- unclass(nm_world_model_config())
    unknown_c <- setdiff(names(config), names(defaults))
    if (length(unknown_c) > 0L) {
      stop(sprintf(
        "Unknown world model config field(s): %s.",
        paste(sort(unknown_c), collapse = ", ")
      ), call. = FALSE)
    }
    utils::modifyList(defaults, config, keep.null = TRUE)
  } else {
    stop("`config` must be NULL, an 'nm_world_model_config', or a named list.", call. = FALSE)
  }
  if (length(dots) > 0L) {
    unknown_d <- setdiff(names(dots), names(base_cfg))
    if (length(unknown_d) > 0L) {
      stop(sprintf(
        "Unknown world model config override(s): %s.",
        paste(sort(unknown_d), collapse = ", ")
      ), call. = FALSE)
    }
    base_cfg <- utils::modifyList(base_cfg, dots, keep.null = TRUE)
  }
  structure(.nm_wm_validate_config(base_cfg), class = "nm_world_model_config")
}


# ---------------------------------------------------------------------------
# Exported API
# ---------------------------------------------------------------------------

#' Fit a Hierarchical Multi-Site Atmospheric World Model
#'
#' Fits per-station separable world models via \code{\link{nm_fit_world_model}},
#' de-weathers each station with \code{\link{nm_wm_normalise}}, aligns the
#' network onto overlapping timestamps, and decomposes site-centred de-weathered
#' anomalies into shared regional transport factors and site-local residuals
#' using SVD initialisation followed by Huber iteratively reweighted least
#' squares (IRLS).
#'
#' @param df Long-format panel data frame containing timestamps, a station
#'   identifier column, an outcome column, and meteorological covariates.
#' @param date_col Character. Name of the timestamp column. Default
#'   \code{"date"}.
#' @param unit_col Character. Name of the station/site identifier column.
#'   Default \code{"ID"}.
#' @param outcome_col Character. Name of the target concentration column.
#'   Default \code{"value"}.
#' @param met_cols Character vector of meteorological covariate column names.
#'   Columns absent from \code{df} are ignored. Default \code{character(0)}.
#' @param n_regional_factors Integer. Number of shared regional factors to
#'   extract (capped at \code{min(n_sites - 1, n_finite_rows - 1)}). Default
#'   \code{1L}.
#' @param n_samples Integer. Number of Monte Carlo draws passed to
#'   \code{\link{nm_wm_normalise}} when \code{method = "mc"}. Default
#'   \code{60L}.
#' @param method Character. Normalisation integration mode passed to
#'   \code{\link{nm_wm_normalise}} (\code{"auto"}, \code{"exact"}, or
#'   \code{"mc"}). Default \code{"auto"}.
#' @param config Optional \code{nm_world_model_config} object (or named list).
#'   Defaults to \code{\link{nm_world_model_config}()}.
#' @param ... Optional configuration overrides forwarded to
#'   \code{\link{nm_world_model_config}}.
#'
#' @return A fitted S3 object of class \code{"nm_multisite_world_model"}.
#' @export
nm_fit_multisite_world_model <- function(df,
                                         date_col = "date",
                                         unit_col = "ID",
                                         outcome_col = "value",
                                         met_cols = character(0),
                                         n_regional_factors = 1L,
                                         n_samples = 60L,
                                         method = "auto",
                                         config = NULL,
                                         ...) {
  if (!is.data.frame(df)) {
    stop("`df` must be a data.frame.", call. = FALSE)
  }
  date_col <- as.character(date_col)[1L]
  unit_col <- as.character(unit_col)[1L]
  outcome_col <- as.character(outcome_col)[1L]
  for (col in c(date_col, unit_col, outcome_col)) {
    if (!col %in% names(df)) {
      stop(sprintf("Column '%s' not found in data frame.", col), call. = FALSE)
    }
  }

  cfg <- .nm_wm_ms_resolve_config(config, list(...))
  req_factors <- max(1L, as.integer(n_regional_factors)[1L])
  if (is.na(req_factors) || req_factors < 1L) {
    req_factors <- 1L
  }

  work <- as.data.frame(df, stringsAsFactors = FALSE)
  work[[date_col]] <- .nm_wm_parse_timestamps(work[[date_col]])
  if (anyNA(work[[date_col]])) {
    stop(sprintf("Column '%s' contains NA timestamps.", date_col), call. = FALSE)
  }
  work[[unit_col]] <- as.character(work[[unit_col]])
  sites <- unique(work[[unit_col]])
  sites <- sites[!is.na(sites) & nzchar(sites)]
  if (length(sites) < 2L) {
    stop("Multisite world model requires at least 2 stations.", call. = FALSE)
  }

  mcols <- intersect(as.character(met_cols), names(work))
  obs_map <- list()
  dew_map <- list()
  models <- list()
  common_t <- NULL
  tz_use <- "UTC"

  for (s in sites) {
    sub <- .nm_wm_extract_unit_frame(work, unit_col, s, date_col = date_col)
    if (nrow(sub) < 20L) {
      next
    }
    sub_wm <- sub
    if (!identical(date_col, "date")) {
      sub_wm[["date"]] <- sub[[date_col]]
    }
    wm <- nm_fit_world_model(
      sub_wm,
      target_cols = outcome_col,
      met_cols = mcols,
      config = cfg
    )
    norm_res <- nm_wm_normalise(
      wm,
      sub_wm,
      n_samples = as.integer(n_samples)[1L],
      paired = TRUE,
      seed = cfg$seed,
      method = method
    )

    dates_s <- sub_wm[["date"]]
    if (is.null(common_t)) {
      tz_attr <- attr(dates_s, "tzone")
      if (!is.null(tz_attr) && length(tz_attr) > 0L && nzchar(tz_attr[1L])) {
        tz_use <- tz_attr[1L]
      }
    }
    t_obs <- as.numeric(dates_s)
    t_dew <- as.numeric(norm_res$df[["date"]])
    obs_map[[s]] <- list(
      t = t_obs,
      v = suppressWarnings(as.numeric(sub_wm[[outcome_col]]))
    )
    dew_map[[s]] <- list(
      t = t_dew,
      v = as.numeric(norm_res$df[["normalised"]])
    )
    models[[s]] <- wm
    common_t <- if (is.null(common_t)) t_obs else intersect(common_t, t_obs)
  }

  valid_sites <- names(models)
  if (length(valid_sites) < 2L || is.null(common_t) || length(common_t) < 20L) {
    stop("Insufficient overlapping stations/timestamps for multisite fit.", call. = FALSE)
  }

  common_t <- sort(unique(as.numeric(common_t)))
  common_dates <- as.POSIXct(common_t, origin = "1970-01-01", tz = tz_use)
  n_t <- length(common_t)
  n_s <- length(valid_sites)

  obs_mat <- matrix(NA_real_, nrow = n_t, ncol = n_s)
  dew_mat <- matrix(NA_real_, nrow = n_t, ncol = n_s)
  colnames(obs_mat) <- valid_sites
  colnames(dew_mat) <- valid_sites
  for (j in seq_len(n_s)) {
    s <- valid_sites[j]
    pos_o <- match(common_t, obs_map[[s]]$t)
    obs_mat[, j] <- obs_map[[s]]$v[pos_o]
    pos_d <- match(common_t, dew_map[[s]]$t)
    dew_mat[, j] <- dew_map[[s]]$v[pos_d]
  }

  fin_rows <- rowSums(!is.finite(dew_mat)) == 0L
  D_clean <- dew_mat[fin_rows, , drop = FALSE]
  if (nrow(D_clean) < 10L) {
    stop("Fewer than 10 finite aligned rows across sites.", call. = FALSE)
  }

  site_means <- colMeans(D_clean)
  D_anom_clean <- sweep(D_clean, MARGIN = 2L, STATS = site_means, FUN = "-")
  D_anom <- matrix(0.0, nrow = n_t, ncol = n_s)
  D_anom[fin_rows, ] <- D_anom_clean

  k <- min(req_factors, n_s - 1L, nrow(D_anom_clean) - 1L)
  sv <- svd(D_anom_clean)
  s_vals <- as.numeric(sv$d)
  tot_var <- sum(s_vals^2)
  fcols <- paste0("regional_", seq_len(k))
  ev_df <- data.frame(
    factor = fcols,
    singular_value = s_vals[seq_len(k)],
    variance_ratio = if (tot_var > 1e-12) (s_vals[seq_len(k)]^2) / tot_var else rep(0.0, k),
    stringsAsFactors = FALSE
  )

  # V_k has shape k x n_s (rows are right singular vectors)
  V_k <- t(sv$v[, seq_len(k), drop = FALSE])
  eye_k <- 1e-6 * diag(1.0, nrow = k, ncol = k)
  F_all <- D_anom %*% t(V_k)

  for (iter in seq_len(6L)) {
    E_mat <- D_anom - F_all %*% V_k
    row_meds <- apply(E_mat, MARGIN = 1L, FUN = stats::median)
    row_mads <- apply(
      abs(sweep(E_mat, MARGIN = 1L, STATS = row_meds, FUN = "-")),
      MARGIN = 1L,
      FUN = stats::median
    )
    scale_t <- pmax(1.4826 * row_mads, 1e-3)
    abs_e <- abs(E_mat)
    thresh_mat <- matrix(1.345 * scale_t, nrow = n_t, ncol = n_s)
    huber_w <- ifelse(abs_e <= thresh_mat, 1.0, thresh_mat / pmax(abs_e, 1e-8))
    for (t_idx in seq_len(n_t)) {
      Vw <- sweep(V_k, MARGIN = 2L, STATS = huber_w[t_idx, ], FUN = "*")
      lhs <- Vw %*% t(V_k) + eye_k
      rhs <- Vw %*% D_anom[t_idx, ]
      F_all[t_idx, ] <- as.numeric(tryCatch(
        solve(lhs, rhs),
        error = function(e) qr.solve(lhs, rhs)
      ))
    }
  }

  R_comp <- F_all %*% V_k
  L_comp <- D_anom - R_comp
  colnames(R_comp) <- valid_sites
  colnames(L_comp) <- valid_sites
  colnames(F_all) <- fcols

  local_medians <- stats::setNames(numeric(n_s), valid_sites)
  local_scales <- stats::setNames(numeric(n_s), valid_sites)
  for (j in seq_len(n_s)) {
    s <- valid_sites[j]
    col_l <- L_comp[fin_rows, j]
    med <- as.numeric(stats::median(col_l))
    mad_s <- 1.4826 * as.numeric(stats::median(abs(col_l - med)))
    std_s <- sqrt(mean((col_l - mean(col_l))^2))
    local_medians[s] <- med
    local_scales[s] <- max(mad_s, std_s, 1e-6)
  }

  obs_df <- cbind(
    data.frame(date = common_dates, stringsAsFactors = FALSE),
    as.data.frame(obs_mat, check.names = FALSE, stringsAsFactors = FALSE)
  )
  dew_df <- cbind(
    data.frame(date = common_dates, stringsAsFactors = FALSE),
    as.data.frame(dew_mat, check.names = FALSE, stringsAsFactors = FALSE)
  )
  reg_df <- cbind(
    data.frame(date = common_dates, stringsAsFactors = FALSE),
    as.data.frame(R_comp, check.names = FALSE, stringsAsFactors = FALSE)
  )
  loc_df <- cbind(
    data.frame(date = common_dates, stringsAsFactors = FALSE),
    as.data.frame(L_comp, check.names = FALSE, stringsAsFactors = FALSE)
  )
  fac_df <- cbind(
    data.frame(date = common_dates, stringsAsFactors = FALSE),
    as.data.frame(F_all, check.names = FALSE, stringsAsFactors = FALSE)
  )
  load_mat <- t(V_k)
  colnames(load_mat) <- fcols
  loadings_df <- cbind(
    data.frame(site = valid_sites, stringsAsFactors = FALSE),
    as.data.frame(load_mat, check.names = FALSE, stringsAsFactors = FALSE)
  )
  rownames(loadings_df) <- valid_sites

  decomp <- structure(
    list(
      observed = obs_df,
      deweathered = dew_df,
      regional_component = reg_df,
      local_component = loc_df,
      regional_factors = fac_df,
      site_loadings = loadings_df,
      variance_explained = ev_df,
      diagnostics = list(
        n_sites = as.integer(n_s),
        n_timestamps = as.integer(n_t),
        n_regional_factors = as.integer(k),
        total_regional_variance_ratio = as.numeric(sum(ev_df$variance_ratio))
      )
    ),
    class = "nm_multisite_decomposition"
  )

  structure(
    list(
      n_regional_factors = as.integer(k),
      requested_regional_factors = as.integer(req_factors),
      config = cfg,
      sites = valid_sites,
      site_models = models,
      decomposition = decomp,
      local_medians = local_medians,
      local_scales = local_scales,
      is_fitted = TRUE
    ),
    class = "nm_multisite_world_model"
  )
}


#' Return Regional and Local Network Decomposition
#'
#' Extracts the regional transport and site-local decomposition from a fitted
#' \code{nm_multisite_world_model}.
#'
#' @param model A fitted \code{nm_multisite_world_model} from
#'   \code{\link{nm_fit_multisite_world_model}}.
#'
#' @return An S3 object of class \code{"nm_multisite_decomposition"} containing
#'   \code{observed}, \code{deweathered}, \code{regional_component},
#'   \code{local_component}, \code{regional_factors}, \code{site_loadings},
#'   \code{variance_explained}, and \code{diagnostics}.
#' @export
nm_wm_multisite_decompose <- function(model) {
  .nm_wm_ms_require_fitted(model)
}


#' Compute Standardized Site-Local Anomaly Scores
#'
#' Computes robust absolute z-scores of each station's site-local residual
#' component (after removing meteorology and shared regional transport
#' factors).
#'
#' @param model A fitted \code{nm_multisite_world_model} from
#'   \code{\link{nm_fit_multisite_world_model}}.
#'
#' @return A data frame with a \code{date} column and one numeric z-score
#'   column per fitted station.
#' @export
nm_wm_local_anomaly_scores <- function(model) {
  dec <- .nm_wm_ms_require_fitted(model)
  cols <- list(date = dec$local_component[["date"]])
  for (s in model$sites) {
    vals <- as.numeric(dec$local_component[[s]])
    cols[[s]] <- abs(vals - model$local_medians[[s]]) / model$local_scales[[s]]
  }
  as.data.frame(cols, check.names = FALSE, stringsAsFactors = FALSE)
}


#' Reconstruct a Station Trajectory Under a Scaled Regional Plume
#'
#' Computes a site-level What-If counterfactual concentration trajectory over
#' an optional \code{[start, end]} window when the shared regional transport
#' component is scaled by \code{regional_scale} (default \code{0.0} ablates the
#' regional plume completely).
#'
#' @param model A fitted \code{nm_multisite_world_model} from
#'   \code{\link{nm_fit_multisite_world_model}}.
#' @param site Character. Name of a fitted station in \code{model$sites}.
#' @param start Optional start timestamp (character, \code{Date}, or
#'   \code{POSIXct}). Default \code{NULL} (from start of overlap).
#' @param end Optional end timestamp (character, \code{Date}, or
#'   \code{POSIXct}). Default \code{NULL} (to end of overlap).
#' @param regional_scale Numeric scalar multiplying the regional transport
#'   component in the counterfactual scenario (\code{0.0} removes the regional
#'   component; \code{1.0} leaves the observed series unchanged). Default
#'   \code{0.0}.
#'
#' @return A data frame with columns \code{date}, \code{actual},
#'   \code{counterfactual}, \code{difference}, \code{regional_component}, and
#'   \code{local_component}.
#' @export
nm_wm_regional_what_if <- function(model,
                                   site,
                                   start = NULL,
                                   end = NULL,
                                   regional_scale = 0.0) {
  dec <- .nm_wm_ms_require_fitted(model)
  site_chr <- as.character(site)[1L]
  if (!site_chr %in% model$sites) {
    stop(sprintf(
      "Site '%s' not in fitted network (%s).",
      site_chr,
      paste(model$sites, collapse = ", ")
    ), call. = FALSE)
  }

  dates <- dec$observed[["date"]]
  mask <- rep(TRUE, length(dates))
  if (!is.null(start)) {
    mask <- mask & (dates >= .nm_wm_align_timestamp(start, dates))
  }
  if (!is.null(end)) {
    mask <- mask & (dates <= .nm_wm_align_timestamp(end, dates))
  }
  if (!any(mask)) {
    stop("No timestamps inside requested regional_what_if window.", call. = FALSE)
  }

  act <- as.numeric(dec$observed[[site_chr]][mask])
  reg <- as.numeric(dec$regional_component[[site_chr]][mask])
  loc <- as.numeric(dec$local_component[[site_chr]][mask])
  cf <- pmax(0.0, act - (1.0 - as.numeric(regional_scale)[1L]) * reg)

  data.frame(
    date = dates[mask],
    actual = act,
    counterfactual = cf,
    difference = act - cf,
    regional_component = reg,
    local_component = loc,
    stringsAsFactors = FALSE
  )
}


# ---------------------------------------------------------------------------
# S3 Methods
# ---------------------------------------------------------------------------

#' Print a Fitted Multi-Site World Model
#'
#' @param x An \code{nm_multisite_world_model} object.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_multisite_world_model <- function(x, ...) {
  diag <- x$decomposition$diagnostics
  cat(sprintf(
    "<nm_multisite_world_model: %d sites, %d regional factor(s), %d timestamps>\n",
    as.integer(diag$n_sites),
    as.integer(diag$n_regional_factors),
    as.integer(diag$n_timestamps)
  ))
  cat(sprintf(
    "  sites=[%s]\n",
    paste(x$sites, collapse = ", ")
  ))
  cat(sprintf(
    "  total regional variance ratio=%.3f\n",
    as.numeric(diag$total_regional_variance_ratio)
  ))
  invisible(x)
}


#' Print a Multi-Site Network Decomposition Result
#'
#' @param x An \code{nm_multisite_decomposition} object.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_multisite_decomposition <- function(x, ...) {
  diag <- x$diagnostics
  cat(sprintf(
    "<nm_multisite_decomposition: %d sites x %d timestamps, %d regional factor(s)>\n",
    as.integer(diag$n_sites),
    as.integer(diag$n_timestamps),
    as.integer(diag$n_regional_factors)
  ))
  cat(sprintf(
    "  total regional variance ratio=%.3f\n",
    as.numeric(diag$total_regional_variance_ratio)
  ))
  print(x$variance_explained, row.names = FALSE)
  invisible(x)
}
