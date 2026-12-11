# Default set of statistics to compute
.DEFAULT_STATS <- c("n", "FAC2", "MB", "MGE", "NMB", "NMGE", "RMSE", "r", "COE", "IOA", "R2")

#' Compute Statistics from DataFrame Columns
#'
#' \code{nm_Stats} computes requested statistics from two columns in a data frame.
#'
#' @param df Input data frame containing columns with predictions and observations.
#' @param mod Column name with model predictions. Default is "value_predict".
#' @param obs Column name with ground-truth observations. Default is "value".
#' @param statistic A character vector of metrics to compute. If NULL, a default set is used.
#' @param effective_n Logical. If TRUE, adjust the two-sided p-value of `r`
#'   for lag-1 serial autocorrelation using Bartlett's effective sample size.
#'
#' @return A single-row data frame with the requested statistics.
#'
#' @export
nm_Stats <- function(df, mod = "value_predict", obs = "value", statistic = NULL,
                     effective_n = FALSE) {
  if (is.null(statistic)) {
    statistic <- .DEFAULT_STATS
  }

  missing_cols <- setdiff(c(mod, obs), colnames(df))
  if (length(missing_cols) > 0) {
    stop("Stats: columns not found in DataFrame: ", paste(missing_cols, collapse = ", "))
  }

  y_pred <- df[[mod]]
  y_true <- df[[obs]]

  return(.stats_from_arrays(y_pred, y_true, statistic, effective_n = effective_n))
}


#' Predict with a Model and Compute Statistics
#'
#' \code{nm_modStats} makes predictions with a model on a data frame and computes statistics.
#'
#' @param df The prepared dataset. Must contain the target column "value".
#' @param model A trained model compatible with the `nm_predict` function.
#' @param subset A character string specifying which data split to evaluate ("training", "testing", "all").
#'   If NULL (default), computes stats for all available splits found in the "set" column, plus "all".
#' @param statistic A character vector of metrics to compute.
#' @param predictor Optional prediction function `function(model, df)` returning
#'   one value per row. Defaults to \code{\link{nm_predict}}.
#' @param by Column name(s) to group results by, or the time tokens `"season"`,
#'   `"month"`, `"hour"`, `"weekday"`, `"year"` and `"day_of_year"`. When
#'   given, the per-`set` aggregation is replaced by a per-group one.
#' @param include_all When `by` is given, also append one row computed over
#'   all rows with group labels `"all"`. Default TRUE.
#' @param log_transform If TRUE and `predictor` is NULL, the model predicts on
#'   the `log1p` scale; predictions are inverted before scoring and `value`
#'   is read as original units.
#' @param back_transform `"arithmetic"` (default), `"smearing"` or
#'   `"geometric"` inversion rule when `log_transform = TRUE`.
#' @param smearing_factor Optional Duan factor for `back_transform =
#'   "smearing"`; estimated from the `"training"` rows when NULL.
#' @param effective_n Adjust the correlation p-value for lag-1 serial
#'   autocorrelation. Default FALSE.
#' @param weekday_start `0` (default, Monday = 0 ... Sunday = 6) or `1`
#'   (Monday = 1 ... Sunday = 7) labels for `by = "weekday"`.
#' @param verbose Should the function print log messages? Default is FALSE.
#'
#' @return A tidy data frame of metrics with a "set" column indicating which
#'   slice was scored, or one column per `by` key.
#'
#' @export
nm_modStats <- function(df, model, subset = NULL, statistic = NULL,
                        predictor = NULL, by = NULL, include_all = TRUE,
                        log_transform = FALSE, back_transform = "arithmetic",
                        smearing_factor = NULL, effective_n = FALSE,
                        weekday_start = 0, verbose = FALSE) {

  log <- nm_get_logger("analysis.modStats")

  if (!weekday_start %in% c(0, 1)) {
    stop("`weekday_start` must be 0 or 1.")
  }
  if (is.null(statistic)) {
    statistic <- .DEFAULT_STATS
  }

  base_pred <- if (is.null(predictor)) {
    function(m, d) nm_predict(m, d, verbose = verbose)
  } else {
    predictor
  }

  if (isTRUE(log_transform)) {
    wrapped <- .nm_wrap_log_predictor(
      df, model, base_pred,
      back_transform = back_transform, smearing_factor = smearing_factor
    )
    df_eval <- wrapped$df
    predict_fn <- wrapped$predict
  } else {
    df_eval <- df
    predict_fn <- base_pred
  }

  # `subset` selects which rows are evaluated, so apply it before branching
  # on `by` (the grouped path previously ignored `subset`).
  if (!is.null(subset) && subset != "all") {
    if (!"set" %in% names(df_eval)) {
      stop("DataFrame has no 'set' column but a `subset` was requested.")
    }
    df_eval <- df_eval[df_eval$set == subset, , drop = FALSE]
  }

  one <- function(df_in) {
    y_pred <- predict_fn(model, df_in)
    .stats_from_arrays(y_pred, df_in[["value"]], statistic, effective_n = effective_n)
  }

  # ----- grouped path -----
  if (!is.null(by)) {
    keys <- as.character(by)
    work <- as.data.frame(df_eval)
    group_cols <- character(0)
    for (k in keys) {
      if (k %in% .TIME_GROUP_TOKENS) {
        work[[k]] <- .expand_time_token(work, k, weekday_start = weekday_start)
        group_cols <- c(group_cols, k)
      } else if (k %in% colnames(work)) {
        group_cols <- c(group_cols, k)
      } else {
        stop("`by` key '", k, "' is neither a column nor a known time token.")
      }
    }

    groups <- .nm_group_indices(work, group_cols)
    pieces <- vector("list", length(groups$idx) + if (isTRUE(include_all)) 1L else 0L)
    for (g in seq_along(groups$idx)) {
      sub <- work[groups$idx[[g]], , drop = FALSE]
      row <- one(sub)
      for (j in seq_along(group_cols)) {
        value <- groups$keys[[group_cols[j]]][g]
        # The trailing "all" row mixes labels with values, so group columns
        # become character when it is requested (as pandas' object dtype).
        if (isTRUE(include_all)) value <- as.character(value)
        row[[group_cols[j]]] <- value
      }
      pieces[[g]] <- row
    }
    if (isTRUE(include_all)) {
      row <- one(work)
      for (col_name in group_cols) row[[col_name]] <- "all"
      pieces[[length(pieces)]] <- row
    }
    if (length(pieces) == 0) return(data.frame())
    out <- dplyr::bind_rows(pieces)
    out[, c(group_cols, setdiff(colnames(out), group_cols)), drop = FALSE]
  } else if (!is.null(subset)) {
    # ----- Specific subset requested -----
    df_use <- df_eval
    if (verbose) {
      if (subset != "all") {
        log$info("Predicting for subset: '%s' (%d rows)", subset, nrow(df_use))
      } else {
        log$info("Predicting for 'all' data (%d rows)", nrow(df_use))
      }
    }
    st <- one(df_use)
    st$set <- subset
    return(st)
  } else if (!"set" %in% names(df_eval)) {
    # ----- No split column -----
    st <- one(df_eval)
    st$set <- "all"
    st
  } else {
    # ----- One row per split plus "all" -----
    if (verbose) log$info("Predicting on full dataset (%d rows) to derive all stats...", nrow(df_eval))
    sets <- unique(df_eval$set)
    pieces <- vector("list", length(sets) + 1L)
    for (i in seq_along(sets)) {
      idx <- which(df_eval$set == sets[i])
      st <- one(df_eval[idx, , drop = FALSE])
      st$set <- as.character(sets[i])
      pieces[[i]] <- st
    }
    st <- one(df_eval)
    st$set <- "all"
    pieces[[length(pieces)]] <- st
    if (verbose) log$info("Finished calculating stats.")
    dplyr::bind_rows(pieces)
  }
}


#' @keywords internal
.fac2 <- function(y_pred, y_true) {
  epsilon <- 1e-9
  # Handling division by zero safely
  ratio <- y_pred / (y_true + epsilon)
  finite_mask <- is.finite(ratio)
  if (!any(finite_mask)) return(NA_real_)

  r <- ratio[finite_mask]
  return(mean((r >= 0.5) & (r <= 2.0)))
}

#' @keywords internal
.nm_numeric_column <- function(values) {
  # A numeric-text or nullable column reads as numbers here, with anything
  # unparseable left as NA for the finite mask to drop.
  if (is.numeric(values)) return(as.numeric(values))
  suppressWarnings(as.numeric(as.character(values)))
}

#' @keywords internal
.nm_lag1_autocorr <- function(arr) {
  if (length(arr) < 3L) return(0.0)
  a <- arr[-length(arr)]
  b <- arr[-1L]
  sa <- sqrt(mean((a - mean(a))^2))
  sb <- sqrt(mean((b - mean(b))^2))
  if (!is.finite(sa) || !is.finite(sb) || sa <= 1e-12 || sb <= 1e-12) return(0.0)
  val <- suppressWarnings(stats::cor(a, b))
  if (is.finite(val)) val else 0.0
}

#' @keywords internal
.stats_from_arrays <- function(y_pred, y_true, statistic, effective_n = FALSE) {

  yp <- .nm_numeric_column(y_pred)
  yt <- .nm_numeric_column(y_true)
  mask <- is.finite(yp) & is.finite(yt)
  yhat <- yp[mask]
  yobs <- yt[mask]
  n <- length(yhat)

  # Handle empty case safely
  if (n == 0) {
    keys <- statistic
    if ("r" %in% statistic) keys <- unique(c(keys, "p_level"))
    out <- stats::setNames(rep(NA_real_, length(keys)), keys)
    if ("n" %in% statistic) out["n"] <- 0
    return(as.data.frame(as.list(out)))
  }

  diff <- yhat - yobs
  adiff <- abs(diff)
  mu_pred <- mean(yhat)
  mu_obs <- mean(yobs)
  res <- list()

  if ("n" %in% statistic) res$n <- as.integer(n)

  if ("FAC2" %in% statistic) res$FAC2 <- .fac2(yhat, yobs)

  if ("MB" %in% statistic) res$MB <- mean(diff)

  if ("MGE" %in% statistic) res$MGE <- mean(adiff)

  if ("RMSE" %in% statistic || "NRMSE" %in% statistic) {
    rmse_val <- sqrt(mean(diff^2))
    if ("RMSE" %in% statistic) res$RMSE <- rmse_val
    if ("NRMSE" %in% statistic) {
      res$NRMSE <- if (abs(mu_obs) > 1e-12) rmse_val / mu_obs else NA_real_
    }
  }

  if ("NSE" %in% statistic || "R2_oos" %in% statistic) {
    sst <- sum((yobs - mu_obs)^2)
    nse_val <- if (sst > 1e-12) 1.0 - sum(diff^2) / sst else NA_real_
    if ("NSE" %in% statistic) res$NSE <- nse_val
    if ("R2_oos" %in% statistic) res$R2_oos <- nse_val
  }

  if ("FB" %in% statistic || "FE" %in% statistic) {
    mean_sum <- mu_pred + mu_obs
    if ("FB" %in% statistic) {
      res$FB <- if (abs(mean_sum) > 1e-12) 2.0 * mean(diff) / mean_sum else NA_real_
    }
    if ("FE" %in% statistic) {
      res$FE <- if (abs(mean_sum) > 1e-12) 2.0 * mean(adiff) / mean_sum else NA_real_
    }
  }

  if ("MG" %in% statistic || "VG" %in% statistic) {
    pos <- yhat > 0.0 & yobs > 0.0
    if (any(pos)) {
      lr <- log(yobs[pos]) - log(yhat[pos])
      if ("MG" %in% statistic) res$MG <- exp(max(min(mean(lr), 50.0), -50.0))
      if ("VG" %in% statistic) {
        res$VG <- exp(max(min(mean(lr * lr), 50.0), -50.0))
      }
    } else {
      if ("MG" %in% statistic) res$MG <- NA_real_
      if ("VG" %in% statistic) res$VG <- NA_real_
    }
  }

  # Log-scale errors: accuracy in log1p space, where a fixed relative miss
  # maps to a bounded error at every level while its absolute error grows
  # without bound. This is the scale a log-transformed fit optimises, so
  # these are the right yardsticks when comparing against a linear fit on
  # skewed, multi-decade data. Pairs with either side below -1 -- outside
  # log1p's domain, e.g. de-weathered residuals -- are dropped from these
  # two metrics only; every other statistic keeps them.
  if ("logMAE" %in% statistic || "logRMSE" %in% statistic) {
    lmask <- (yhat > -1.0) & (yobs > -1.0)
    if (any(lmask)) {
      ldiff <- log1p(yhat[lmask]) - log1p(yobs[lmask])
      if ("logMAE" %in% statistic) res$logMAE <- mean(abs(ldiff))
      if ("logRMSE" %in% statistic) res$logRMSE <- sqrt(mean(ldiff^2))
    }
  }

  sum_obs <- sum(yobs)
  if ("NMB" %in% statistic) res$NMB <- if (sum_obs != 0) sum(diff) / sum_obs else NA_real_

  if ("NMGE" %in% statistic) res$NMGE <- if (sum_obs != 0) sum(adiff) / sum_obs else NA_real_

  denom_abs_obs <- sum(abs(yobs - mean(yobs)))
  if ("COE" %in% statistic) {
    res$COE <- if (denom_abs_obs != 0) 1.0 - (sum(adiff) / denom_abs_obs) else NA_real_
  }

  if ("IOA" %in% statistic) {
    lhs <- sum(adiff)
    rhs <- 2.0 * denom_abs_obs
    if (rhs == 0 && lhs == 0) {
      res$IOA <- 1.0
    } else if (rhs == 0) {
      res$IOA <- NA_real_
    } else {
      res$IOA <- if (lhs <= rhs) 1.0 - lhs / rhs else rhs / lhs - 1.0
    }
  }

  r_val <- NA_real_
  p_val <- NA_real_

  # Correlation Logic (also feeds R2 and KGE)
  if (any(c("r", "R2", "KGE") %in% statistic)) {
    if (n > 1 && stats::sd(yhat) > 0 && stats::sd(yobs) > 0) {
      test <- suppressWarnings(tryCatch(
        stats::cor.test(yhat, yobs, method = "pearson"),
        error = function(e) NULL
      ))
      if (!is.null(test)) {
        r_val <- as.numeric(test$estimate)
        p_val <- test$p.value
      }
    }
    if (isTRUE(effective_n) && n >= 4L && is.finite(r_val)) {
      rho1 <- .nm_lag1_autocorr(yhat)
      rho2 <- .nm_lag1_autocorr(yobs)
      denom_eff <- max(1e-6, 1.0 + rho1 * rho2)
      n_eff <- max(3.0, min(
        as.numeric(n),
        as.numeric(n) * max(1e-6, 1.0 - rho1 * rho2) / denom_eff
      ))
      r2_clip <- min(r_val * r_val, 1.0 - 1e-15)
      t_stat <- abs(r_val) * sqrt((n_eff - 2.0) / max(1e-15, 1.0 - r2_clip))
      p_val <- 2.0 * stats::pt(-t_stat, df = n_eff - 2.0)
    }
  }

  if ("KGE" %in% statistic) {
    sd_pred <- sqrt(mean((yhat - mu_pred)^2))
    sd_obs <- sqrt(mean((yobs - mu_obs)^2))
    if (is.finite(r_val) && sd_obs > 1e-12 && abs(mu_obs) > 1e-12) {
      alpha_k <- sd_pred / sd_obs
      beta_k <- mu_pred / mu_obs
      res$KGE <- 1.0 - sqrt((r_val - 1.0)^2 + (alpha_k - 1.0)^2 + (beta_k - 1.0)^2)
    } else {
      res$KGE <- NA_real_
    }
  }

  if ("Spearman" %in% statistic) {
    if (n >= 2L && stats::sd(yhat) > 1e-12 && stats::sd(yobs) > 1e-12) {
      res$Spearman <- suppressWarnings(stats::cor(yhat, yobs, method = "spearman"))
    } else {
      res$Spearman <- NA_real_
    }
  }

  if ("slope" %in% statistic || "intercept" %in% statistic) {
    yc_o <- yobs - mu_obs
    denom_s <- sum(yc_o * yc_o)
    if (denom_s > 1e-12) {
      sl_val <- sum(yc_o * (yhat - mu_pred)) / denom_s
      ic_val <- mu_pred - sl_val * mu_obs
    } else {
      sl_val <- NA_real_
      ic_val <- NA_real_
    }
    if ("slope" %in% statistic) res$slope <- sl_val
    if ("intercept" %in% statistic) res$intercept <- ic_val
  }

  if ("r" %in% statistic) {
    res$r <- r_val
    # Significance stars
    res$p_level <- if (!is.finite(p_val)) "" else if (p_val >= 0.1) "" else if (p_val >= 0.05) "+" else if (p_val >= 0.01) "*" else if (p_val >= 0.001) "**" else "***"
  }

  if ("R2" %in% statistic) res$R2 <- if (is.finite(r_val)) r_val^2 else NA_real_

  # Fill missing keys with NA (Type safe)
  keys_needed <- statistic
  if ("r" %in% statistic) keys_needed <- union(keys_needed, "p_level")

  for (k in keys_needed) {
    if (is.null(res[[k]])) res[[k]] <- NA_real_ # Use NA_real_ for safety in bind_rows (except p_level)
  }
  if ("p_level" %in% keys_needed && is.na(res$p_level)) res$p_level <- NA_character_

  return(as.data.frame(res))
}
