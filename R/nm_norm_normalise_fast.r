# Stratified-quadrature primitives and deterministic fast-track normalisation.
#
# Ported from normet-py's analysis/_normalise_fast.py and analysis/normalise.py
# (_normalise_quantized_fast). All helpers here are package-internal (@noRd).


# Internal scoped default overrides so decomposition paths that invoke
# nm_normalise() indirectly can forward non-default fast-track controls cleanly.
.nm_normalise_scoped_opts <- new.env(parent = emptyenv())


#' Temporarily Bind Default Fast-Track Options for Indirect nm_normalise Calls
#' @noRd
.nm_with_normalise_opts <- function(method = NULL, n_strata = NULL,
                                    return_discretisation_band = NULL,
                                    expr) {
  old_method <- .nm_normalise_scoped_opts$method
  old_strata <- .nm_normalise_scoped_opts$n_strata
  old_band <- .nm_normalise_scoped_opts$return_discretisation_band
  .nm_normalise_scoped_opts$method <- method
  .nm_normalise_scoped_opts$n_strata <- n_strata
  .nm_normalise_scoped_opts$return_discretisation_band <- return_discretisation_band
  on.exit({
    .nm_normalise_scoped_opts$method <- old_method
    .nm_normalise_scoped_opts$n_strata <- old_strata
    .nm_normalise_scoped_opts$return_discretisation_band <- old_band
  }, add = TRUE)
  force(expr)
}


#' Validate Normalisation Integration Method and Strata Count
#' @noRd
.nm_validate_normalise_method <- function(method = "auto", n_strata = 160L) {
  if (!is.character(method) || length(method) != 1L || is.na(method)) {
    nm_error_config("`method` must be 'auto', 'fast', 'quantized', or 'mc'.")
  }
  method_norm <- tolower(trimws(method))
  if (!method_norm %in% c("auto", "fast", "quantized", "mc")) {
    nm_error_config(sprintf(
      "`method` must be 'auto', 'fast', 'quantized', or 'mc', got '%s'.",
      method
    ))
  }
  if (is.logical(n_strata) || !is.numeric(n_strata) || length(n_strata) != 1L ||
      is.na(n_strata) || !is.finite(n_strata) || n_strata != round(n_strata) ||
      n_strata < 2) {
    nm_error_config(sprintf(
      "`n_strata` must be an integer >= 2, got %s.",
      paste(as.character(n_strata), collapse = ", ")
    ))
  }
  list(method = method_norm, n_strata = as.integer(n_strata))
}


#' Tail-Refined Quantile Edges in the Unit Interval
#'
#' Return `k + 1` quantile edges in `[0, 1]` from a fixed piecewise-constant
#' density with 3x density in the outer 10% tails.
#' @noRd
.nm_tail_refined_edges <- function(k) {
  k <- as.integer(k)[1L]
  if (k < 2L) {
    return(seq(0.0, 1.0, length.out = k + 1L))
  }
  base <- 0.10
  tw <- 3.0
  mass <- tw * 2.0 * base + (1.0 - 2.0 * base)
  cm <- tw * base / mass
  p <- seq(0.0, 1.0, length.out = k + 1L)
  out <- ifelse(
    p < cm,
    p * mass / tw,
    ifelse(
      p <= 1.0 - cm,
      base + (p - cm) * mass,
      1.0 - base + (p - (1.0 - cm)) * mass / tw
    )
  )
  out <- pmin(pmax(out, 0.0), 1.0)
  out[1L] <- 0.0
  out[length(out)] <- 1.0
  cummax(out)
}


#' Linearly Interpolated Weighted Quantiles Along Rows of a (K x N) Matrix
#' @noRd
.nm_weighted_quantiles_interp <- function(values, weights, qs) {
  vals <- as.matrix(values)
  storage.mode(vals) <- "double"
  w <- as.numeric(weights)
  qs_num <- as.numeric(qs)
  k <- nrow(vals)
  n <- ncol(vals)
  n_q <- length(qs_num)
  if (k == 0L || n == 0L) {
    return(matrix(NA_real_, nrow = n_q, ncol = n))
  }
  if (k == 1L) {
    return(matrix(vals[1L, ], nrow = n_q, ncol = n, byrow = TRUE))
  }
  if (!all(is.finite(vals))) {
    out_nan <- matrix(NA_real_, nrow = n_q, ncol = n)
    for (j in seq_len(n)) {
      col_j <- vals[, j]
      fin <- is.finite(col_j)
      if (any(fin)) {
        w_f <- w[fin]
        w_sum <- sum(w_f)
        if (w_sum > 0.0) {
          out_nan[, j] <- .nm_weighted_quantiles_interp(
            matrix(col_j[fin], ncol = 1L), w_f / w_sum, qs_num
          )[, 1L]
        }
      }
    }
    return(out_nan)
  }

  out <- matrix(NA_real_, nrow = n_q, ncol = n)
  for (j in seq_len(n)) {
    col_j <- vals[, j]
    ord <- order(col_j, method = "radix")
    s_vals <- col_j[ord]
    s_w <- w[ord]
    cdf_mid <- cumsum(s_w) - 0.5 * s_w
    hi <- findInterval(qs_num, cdf_mid, left.open = TRUE) + 1L
    hi[hi > k] <- k
    lo <- pmax(hi - 1L, 1L)
    c_lo <- cdf_mid[lo]
    c_hi <- cdf_mid[hi]
    v_lo <- s_vals[lo]
    v_hi <- s_vals[hi]
    denom <- c_hi - c_lo
    safe_denom <- ifelse(denom > 0.0, denom, 1.0)
    t_val <- ifelse(
      denom > 0.0,
      pmin(pmax((qs_num - c_lo) / safe_denom, 0.0), 1.0),
      0.0
    )
    out[, j] <- v_lo + t_val * (v_hi - v_lo)
  }
  out
}


#' Standard Error of a Stratified Mean from Its Per-Stratum Means
#' @noRd
.nm_stratified_band <- function(stratum_means, weights) {
  sm <- as.matrix(stratum_means)
  storage.mode(sm) <- "double"
  k <- nrow(sm)
  n <- ncol(sm)
  if (k < 2L) {
    return(numeric(n))
  }
  w <- as.numeric(weights)
  w_sum <- sum(w)
  w_sq <- sum(w^2)
  denom <- if (w_sum > 0.0) w_sum - w_sq / w_sum else 0.0
  if (denom <= 0.0) {
    return(numeric(n))
  }
  mean_vec <- as.numeric(crossprod(w, sm))
  diff_mat <- sweep(sm, 2L, mean_vec, "-")
  var_vec <- as.numeric(crossprod(w, diff_mat^2)) / denom
  sqrt(pmax(var_vec, 0.0) * w_sq / (w_sum^2))
}


#' Stratified Discretisation Band from Weighted Contributions w_i * y_i
#' @noRd
.nm_leave_one_stratum_out_se <- function(weighted_contrib, weights) {
  wc <- as.matrix(weighted_contrib)
  storage.mode(wc) <- "double"
  w <- as.numeric(weights)
  means <- matrix(0.0, nrow = nrow(wc), ncol = ncol(wc))
  pos <- w > 0.0
  if (any(pos)) {
    means[pos, ] <- wc[pos, , drop = FALSE] / w[pos]
  }
  .nm_stratified_band(means, w)
}


#' Build Reference Constant Column for a Held-Fixed Covariate
#' @noRd
.nm_fast_ref_column <- function(col_vec, n_pool) {
  if (is.numeric(col_vec) && !is.logical(col_vec) && !inherits(col_vec, c("POSIXt", "Date"))) {
    arr_c <- as.numeric(col_vec)
    fin_c <- arr_c[is.finite(arr_c)]
    ref_val <- if (length(fin_c) > 0L) stats::median(fin_c) else 0.0
    return(rep(ref_val, n_pool))
  }
  non_na <- col_vec[!is.na(col_vec)]
  if (length(non_na) > 0L) {
    ux <- unique(non_na)
    ref_val <- ux[which.max(tabulate(match(non_na, ux)))]
  } else {
    ref_val <- col_vec[1L]
  }
  if (is.factor(col_vec)) {
    return(factor(
      rep(as.character(ref_val), n_pool),
      levels = levels(col_vec),
      ordered = is.ordered(col_vec)
    ))
  }
  rep(ref_val, n_pool)
}


#' Deterministic Fast-Track Normalisation via Response-Guided Weather Quantisation
#' @noRd
.nm_normalise_quantized_fast <- function(df, resample_df, predictors, predict_fn,
                                         resample_vars, n_strata = 160L,
                                         phi = 1.0, paired_mode = NULL,
                                         paired_floor = 1e-6,
                                         is_log_arith = FALSE,
                                         is_log_geom = FALSE,
                                         log_transform = FALSE,
                                         return_quantiles = NULL,
                                         return_discretisation_band = FALSE,
                                         verbose = FALSE) {
  log <- nm_get_logger("analysis.normalise")
  cov_list <- as.character(predictors)
  res_set <- as.character(resample_vars)
  n_rows <- nrow(df)
  n_pool <- nrow(resample_df)
  k_req <- as.integer(n_strata)

  score_mean_arr <- NULL
  w_score <- NULL

  if (n_pool <= k_req) {
    rep_idx_arr <- seq_len(n_pool)
    weights_arr <- rep(1.0 / as.numeric(n_pool), n_pool)
  } else {
    ref_cols <- vector("list", length(cov_list))
    names(ref_cols) <- cov_list
    for (c_name in cov_list) {
      if (c_name %in% res_set) {
        ref_cols[[c_name]] <- resample_df[[c_name]]
      } else {
        ref_cols[[c_name]] <- .nm_fast_ref_column(df[[c_name]], n_pool)
      }
    }
    ref_dt <- data.table::as.data.table(ref_cols)
    w_score <- as.numeric(predict_fn(ref_dt))
    # The within-stratum correction below is added to batch_y, so it is taken on
    # batch_y's scale: concentrations when an arithmetic or smearing
    # back-transform turns log-scale predictions into concentrations.
    if (is_log_arith) {
      w_score <- .nm_back_transform_values(w_score, smearing_factor = phi)
    }
    order_pool <- order(w_score, method = "radix")
    edges <- .nm_tail_refined_edges(k_req)
    idx_edges <- as.integer(round(edges * n_pool))
    idx_edges[1L] <- 0L
    idx_edges[length(idx_edges)] <- n_pool
    n_seg <- length(idx_edges) - 1L
    rep_rows_0 <- pmin(
      pmax(as.integer(round(0.5 * (edges[seq_len(n_seg)] + edges[-1L]) * n_pool)), 0L),
      n_pool - 1L
    )
    rep_indices <- integer(0)
    weights <- numeric(0)
    stratum_score_mean <- numeric(0)
    for (i in seq_len(n_seg)) {
      lo <- idx_edges[i]
      hi <- idx_edges[i + 1L]
      if (hi <= lo) next
      rep_pos <- min(rep_rows_0[i], n_pool - 1L) + 1L
      rep_indices <- c(rep_indices, order_pool[rep_pos])
      weights <- c(weights, (hi - lo) / as.numeric(n_pool))
      stratum_score_mean <- c(stratum_score_mean, mean(w_score[order_pool[(lo + 1L):hi]]))
    }
    rep_idx_arr <- as.integer(rep_indices)
    weights_arr <- as.numeric(weights)
    weights_arr <- weights_arr / sum(weights_arr)
    score_mean_arr <- as.numeric(stratum_score_mean)
  }

  k_eff <- length(rep_idx_arr)
  if (verbose) {
    log$info(
      "Fast-track normalisation: %d weather strata from pool of %d rows.",
      k_eff, n_pool
    )
  }

  df_cov_sub <- if (data.table::is.data.table(df)) {
    df[, cov_list, with = FALSE]
  } else {
    df[, cov_list, drop = FALSE]
  }
  df_cov_bytes <- max(as.numeric(utils::object.size(df_cov_sub)), 1.0)
  k_batch <- max(1L, min(as.integer(floor((256 * 1024^2) / df_cov_bytes)), k_eff))

  fixed_cols_data <- list()
  pool_rep_data <- list()
  for (c_name in cov_list) {
    if (c_name %in% res_set) {
      pool_rep_data[[c_name]] <- resample_df[[c_name]][rep_idx_arr]
    } else {
      fixed_cols_data[[c_name]] <- df[[c_name]]
    }
  }

  norm_raw_mean <- numeric(n_rows)
  const_value <- NULL
  const_ok <- TRUE
  want_quantiles <- !is.null(return_quantiles) && length(return_quantiles) > 0L
  z_buf <- if (want_quantiles) matrix(NA_real_, nrow = k_eff, ncol = n_rows) else NULL
  band_requested <- isTRUE(return_discretisation_band)
  se_w <- if (band_requested && n_pool > k_req) {
    matrix(NA_real_, nrow = k_eff, ncol = n_rows)
  } else {
    NULL
  }

  starts <- seq(1L, k_eff, by = k_batch)
  n_batches <- length(starts)
  for (b_idx in seq_len(n_batches)) {
    .nm_progress_report(b_idx - 1L, n_batches)
    start <- starts[b_idx]
    stop_i <- min(start + k_batch - 1L, k_eff)
    b_k <- stop_i - start + 1L
    batch_cols <- vector("list", length(cov_list))
    names(batch_cols) <- cov_list
    for (c_name in cov_list) {
      if (c_name %in% res_set) {
        batch_cols[[c_name]] <- rep(pool_rep_data[[c_name]][start:stop_i], each = n_rows)
      } else {
        batch_cols[[c_name]] <- rep(fixed_cols_data[[c_name]], times = b_k)
      }
    }
    batch_dt <- data.table::as.data.table(batch_cols)
    batch_z <- matrix(as.numeric(predict_fn(batch_dt)), nrow = b_k, ncol = n_rows, byrow = TRUE)
    if (!is.null(z_buf)) {
      z_buf[start:stop_i, ] <- batch_z
    }
    batch_y <- if (is_log_arith) {
      matrix(.nm_back_transform_values(batch_z, smearing_factor = phi), nrow = b_k, ncol = n_rows)
    } else {
      batch_z
    }
    if (!is.null(score_mean_arr)) {
      corr <- score_mean_arr[start:stop_i] - w_score[rep_idx_arr[start:stop_i]]
      batch_y <- batch_y + corr
    }
    w_slice <- weights_arr[start:stop_i]
    norm_raw_mean <- norm_raw_mean + as.numeric(crossprod(w_slice, batch_y))
    if (const_ok && length(batch_y) > 0L) {
      first_val <- batch_y[1L]
      if (!is.finite(first_val) || !isTRUE(all(batch_y == first_val))) {
        const_ok <- FALSE
      } else if (is.null(const_value)) {
        const_value <- first_val
      } else if (!identical(first_val, const_value)) {
        const_ok <- FALSE
      }
    }
    if (!is.null(se_w)) {
      se_w[start:stop_i, ] <- batch_y * w_slice
    }
    rm(batch_cols, batch_dt, batch_z, batch_y)
    if (n_batches > 1L) gc(verbose = FALSE)
  }

  if (const_ok && !is.null(const_value)) {
    norm_raw_mean <- rep(const_value, n_rows)
  }

  obs_raw <- as.numeric(df$value)
  obs_vals <- if (isTRUE(log_transform)) expm1(obs_raw) else obs_raw
  dates_arr <- df$date
  dates_unique <- !anyDuplicated(dates_arr)

  if (dates_unique) {
    ord <- order(dates_arr, method = "radix")
    mean_z <- if (is_log_geom) norm_raw_mean[ord] else NULL
    norm_out <- if (!is.null(mean_z)) pmax(expm1(mean_z), 0.0) else norm_raw_mean[ord]
    df_out <- data.table::data.table(
      date = dates_arr[ord],
      observed = obs_vals[ord],
      normalised = norm_out
    )
    if (want_quantiles) {
      q_arr <- sort(unique(as.numeric(return_quantiles)))
      q_names <- .nm_quantile_column_names(q_arr)
      q_mat <- .nm_weighted_quantiles_interp(z_buf[, ord, drop = FALSE], weights_arr, q_arr)
      if (isTRUE(log_transform)) {
        q_mat <- pmax(expm1(q_mat), 0.0)
      }
      for (qi in seq_along(q_names)) {
        data.table::set(df_out, j = q_names[qi], value = as.numeric(q_mat[qi, ]))
      }
    }
    if (band_requested) {
      band <- if (!is.null(se_w)) {
        .nm_leave_one_stratum_out_se(se_w[, ord, drop = FALSE], weights_arr)
      } else {
        numeric(nrow(df_out))
      }
      data.table::set(
        df_out,
        j = "discretisation_band",
        value = if (!is.null(mean_z)) exp(mean_z) * band else band
      )
    }
  } else {
    df_out <- data.table::data.table(
      date = dates_arr,
      observed = obs_vals,
      normalised = norm_raw_mean
    )[, list(
      observed = mean(observed, na.rm = TRUE),
      normalised = mean(normalised, na.rm = TRUE)
    ), by = "date"]
    data.table::setorderv(df_out, "date")
    mean_z <- if (is_log_geom) as.numeric(df_out$normalised) else NULL
    if (!is.null(mean_z)) {
      data.table::set(df_out, j = "normalised", value = pmax(expm1(mean_z), 0.0))
    }
    need_groups <- want_quantiles || (band_requested && !is.null(se_w))
    date_pos <- if (need_groups) {
      split(seq_len(n_rows), match(dates_arr, df_out$date))
    } else {
      NULL
    }
    if (want_quantiles) {
      q_arr <- sort(unique(as.numeric(return_quantiles)))
      q_names <- .nm_quantile_column_names(q_arr)
      q_out <- matrix(NA_real_, nrow = length(q_arr), ncol = nrow(df_out))
      for (di in seq_len(nrow(df_out))) {
        pos <- date_pos[[as.character(di)]]
        z_col <- matrix(as.numeric(t(z_buf[, pos, drop = FALSE])), ncol = 1L)
        w_col <- rep(weights_arr / as.numeric(length(pos)), each = length(pos))
        q_out[, di] <- .nm_weighted_quantiles_interp(z_col, w_col, q_arr)[, 1L]
      }
      if (isTRUE(log_transform)) {
        q_out <- pmax(expm1(q_out), 0.0)
      }
      for (qi in seq_along(q_names)) {
        data.table::set(df_out, j = q_names[qi], value = as.numeric(q_out[qi, ]))
      }
    }
    if (band_requested) {
      band <- numeric(nrow(df_out))
      if (!is.null(se_w)) {
        for (di in seq_len(nrow(df_out))) {
          pos <- date_pos[[as.character(di)]]
          band[di] <- mean(.nm_leave_one_stratum_out_se(se_w[, pos, drop = FALSE], weights_arr))
        }
      }
      data.table::set(
        df_out,
        j = "discretisation_band",
        value = if (!is.null(mean_z)) exp(mean_z) * band else band
      )
    }
  }

  df_out <- .nm_attach_paired_columns(
    df_out, df, predict_fn,
    phi = phi, paired_mode = paired_mode,
    is_log_arith = is_log_arith, is_log_geom = is_log_geom,
    paired_floor = paired_floor
  )
  if (verbose) log$info("Finished fast-track normalisation.")
  data.table::setDF(df_out)
  df_out
}
