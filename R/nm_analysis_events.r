# Event and Anomaly Detection for Environmental Time Series
#
# Ported from Python normet analysis/events.py
# Provides three complementary anomaly detection methods:
# - "iqr": robust univariate threshold (median +/- k * IQR)
# - "isolation": IsolationForest on lagged features (IQR-standardised; requires solitude)
# - "stl_residual": STL decomposition then IQR on residuals

NULL

#' Compute Anomaly Scores for a Time Series
#'
#' Compute per-timestamp anomaly scores using one of three methods.
#'
#' @param series Numeric vector or data frame with a \code{value} column.
#' @param value_col Character. Column name if \code{series} is a data frame.
#' @param method Character. One of \code{"iqr"}, \code{"isolation"}, or
#'        \code{"stl_residual"}.
#' @param stl_period Integer. Period for STL decomposition (e.g., 24 for hourly
#'        data with diurnal cycle). Only used when \code{method = "stl_residual"}.
#'        If NULL, defaults to 24.
#' @param seed Integer. Random seed for reproducible methods (currently used by
#'        \code{method = "isolation"}). Default \code{7654321}.
#'
#' @return A numeric vector of anomaly scores (same length as input).
#' @export
nm_anomaly_scores <- function(series, value_col = NULL, method = "iqr", stl_period = NULL, seed = 7654321) {
  if (is.data.frame(series)) {
    if (is.null(value_col) || !value_col %in% colnames(series)) {
      stop("`value_col` is required and must exist in the data frame.")
    }
    s <- as.numeric(series[[value_col]])
  } else {
    s <- as.numeric(series)
  }

  method <- match.arg(method, c("iqr", "isolation", "stl_residual"))

  if (method == "iqr") {
    if (length(s) == 0L) return(numeric(0))
    med <- stats::median(s, na.rm = TRUE)
    qs <- stats::quantile(s, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
    iqr <- qs[2] - qs[1]
    if (is.na(iqr) || iqr <= 0) return(rep(0, length(s)))
    return(abs(s - med) / iqr)
  }

  if (method == "isolation") {
    if (!requireNamespace("solitude", quietly = TRUE)) {
      stop("Package 'solitude' is required for isolation method. Install with: install.packages('solitude')")
    }
    n_s <- length(s)
    if (n_s == 0L) return(numeric(0))
    feats <- data.frame(x = s)
    for (lag in c(1L, 2L, 3L, 6L, 12L)) {
      if (lag >= n_s) {
        feats[[paste0("lag_", lag)]] <- rep(NA_real_, n_s)
      } else {
        feats[[paste0("lag_", lag)]] <- c(rep(NA_real_, lag), s[seq_len(n_s - lag)])
      }
    }
    for (j in seq_len(ncol(feats))) {
      feats[[j]] <- zoo::na.locf(feats[[j]], na.rm = FALSE)
      feats[[j]] <- zoo::na.locf(feats[[j]], fromLast = TRUE, na.rm = FALSE)
      feats[is.na(feats[[j]]), j] <- 0
    }
    # A constant or single-row record cannot be split into trees (solitude's
    # graph traversal errors on degenerate zero-variance frames) and trivially
    # has zero IQR across raw scores.
    is_const <- n_s <= 1L || all(vapply(feats, function(col) {
      all(col == col[1L])
    }, logical(1)))
    if (is_const) return(rep(0, n_s))

    iso <- solitude::isolationForest$new(
      sample_size = min(256L, n_s),
      seed = as.integer(seed)
    )
    iso$fit(feats)
    scores <- iso$predict(feats)
    raw <- as.numeric(scores$anomaly_score)
    med <- stats::median(raw, na.rm = TRUE)
    qs <- stats::quantile(raw, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
    iqr <- qs[2] - qs[1]
    if (!is.finite(iqr) || iqr <= 1e-12) return(rep(0, n_s))
    return((raw - med) / iqr)
  }

  if (method == "stl_residual") {
    if (!requireNamespace("stats", quietly = TRUE)) stop("stats package required.")
    if (!requireNamespace("forecast", quietly = TRUE)) {
      stop("Package 'forecast' is required for STL method. Install with: install.packages('forecast')")
    }
    if (length(s) == 0L) return(numeric(0))
    if (is.null(stl_period)) stl_period <- 24
    ts_obj <- stats::ts(s, frequency = stl_period)
    stl_fit <- tryCatch(
      stats::stl(ts_obj, s.window = "periodic", robust = TRUE),
      error = function(e) forecast::mstl(ts_obj)
    )
    resid <- as.numeric(stl_fit$time.series[, "remainder"])
    resid <- resid[is.finite(resid)]
    med <- stats::median(resid, na.rm = TRUE)
    qs <- stats::quantile(resid, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
    iqr <- max(qs[2] - qs[1], 1e-12)
    scores <- abs(resid - med) / iqr
    # Pad back to original length
    full_scores <- rep(NA, length(s))
    finite_idx <- which(is.finite(s))
    full_scores[finite_idx[seq_along(resid)]] <- scores
    full_scores
  }
}

#' Detect Consecutive Anomalous Intervals
#'
#' Identify consecutive time intervals where anomaly scores exceed a threshold.
#'
#' @param series Numeric vector or data frame. If a vector with
#'        \code{names()} that parse as dates (e.g. \code{as.character(Date)},
#'        as produced when subsetting a panel matrix column), or a data frame
#'        with a \code{date} column / date-like row names, \code{start}/\code{end}
#'        in the result will be \code{Date} values; otherwise they will be
#'        1-based integer positions.
#' @param value_col Character. Column name if \code{series} is a data frame.
#' @param method Character. Anomaly detection method.
#' @param k Numeric. Threshold applied to anomaly scores across all methods
#'        (default 3.0).
#' @param min_length Integer. Minimum number of consecutive flagged timestamps
#'        for an event. Default 1.
#' @param stl_period Integer. Period for STL decomposition.
#' @param seed Integer. Random seed forwarded to \code{\link{nm_anomaly_scores}}.
#'
#' @return A data frame with columns: \code{start}, \code{end}, \code{n},
#'         \code{max_score}, \code{mean_score}, sorted by \code{max_score}
#'         descending. \code{start}/\code{end} are \code{Date} values when
#'         date information can be recovered from \code{series} (see above),
#'         otherwise 1-based integer positions.
#' @export
nm_detect_events <- function(series, value_col = NULL, method = "iqr",
                             k = 3.0, min_length = 1, stl_period = NULL,
                             seed = 7654321) {
  scores <- nm_anomaly_scores(series, value_col = value_col, method = method,
    stl_period = stl_period, seed = seed)
  threshold <- as.numeric(k)[1]
  mask <- scores > threshold & is.finite(scores)

  # Recover Date-like start/end values when possible, falling back to
  # 1-based integer positions (mirrors Python's DatetimeIndex-based output).
  timestamps <- NULL
  if (is.data.frame(series)) {
    if ("date" %in% colnames(series)) {
      timestamps <- series[["date"]]
      if (is.character(timestamps)) {
        conv <- try(as.Date(timestamps), silent = TRUE)
        if (inherits(conv, "Date")) timestamps <- conv
      }
    } else if (inherits(try(as.Date(rownames(series)), silent = TRUE), "Date")) {
      timestamps <- as.Date(rownames(series))
    }
  } else if (!is.null(names(series)) &&
             inherits(try(as.Date(names(series)), silent = TRUE), "Date")) {
    timestamps <- as.Date(names(series))
  }
  if (is.null(timestamps)) timestamps <- seq_along(scores)

  if (!any(mask)) {
    return(data.frame(start = timestamps[0], end = timestamps[0], n = integer(0),
      max_score = numeric(0), mean_score = numeric(0)))
  }

  # Find runs of TRUE
  rle_mask <- rle(mask)
  end_idx <- cumsum(rle_mask$lengths)
  start_idx <- c(1, end_idx[-length(end_idx)] + 1)

  rows <- list()
  for (i in which(rle_mask$values)) {
    n_pts <- rle_mask$lengths[i]
    if (n_pts < min_length) next
    seg_scores <- scores[start_idx[i]:end_idx[i]]
    rows[[length(rows) + 1]] <- data.frame(
      start = timestamps[start_idx[i]],
      end = timestamps[end_idx[i]],
      n = n_pts,
      max_score = max(seg_scores, na.rm = TRUE),
      mean_score = mean(seg_scores, na.rm = TRUE)
    )
  }
  if (length(rows) == 0) {
    return(data.frame(start = timestamps[0], end = timestamps[0], n = integer(0),
      max_score = numeric(0), mean_score = numeric(0)))
  }
  out <- do.call(rbind, rows)
  out[order(out$max_score, decreasing = TRUE), , drop = FALSE]
}

#' Event-Based Placebo Detection
#'
#' Automatically detect candidate cutoff dates from anomaly events.
#' Used internally by Bayesian SCM for automatic cutoff detection.
#'
#' @param series Numeric vector. If named (e.g. with \code{as.character(Date)}
#'        names, as produced when subsetting a panel matrix column), the
#'        names are used to recover \code{start} as a \code{Date} value;
#'        otherwise an integer position is returned.
#' @param method Character. Anomaly method (\code{"iqr"}).
#' @param k Numeric. IQR threshold.
#' @param seed Integer. Random seed forwarded to \code{\link{nm_detect_events}}.
#'
#' @return A Date (or POSIXct) value of the earliest detected event start if
#'         \code{series} carries date-like names, otherwise an integer
#'         position; or \code{NULL} if no event is detected.
#' @keywords internal
nm_detect_cutoff <- function(series, method = "iqr", k = 3.0, seed = 7654321) {
  events <- nm_detect_events(series, method = method, k = k, seed = seed)
  if (nrow(events) == 0) return(NULL)
  events$start[1]
}


# Coerce a timestamp vector (Date, POSIXt, character, or factor) for hindsight
# episode windowing while preserving Date vs POSIXct class.
# @noRd
.nm_hindsight_coerce_index <- function(x) {
  if (inherits(x, "POSIXct")) return(x)
  if (inherits(x, "POSIXlt")) return(as.POSIXct(x))
  if (inherits(x, "Date")) return(x)
  if (is.character(x) || is.factor(x)) {
    xc <- as.character(x)
    parsed <- tryCatch(
      as.POSIXct(
        xc,
        tz = "UTC",
        tryFormats = c(
          "%Y-%m-%d %H:%M:%OS",
          "%Y-%m-%dT%H:%M:%OS",
          "%Y-%m-%d %H:%M",
          "%Y-%m-%dT%H:%M",
          "%Y-%m-%d"
        )
      ),
      error = function(e) rep(as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"), length(xc))
    )
    if (any(is.na(parsed)) && exists("nm_parse_dates", mode = "function")) {
      parsed <- tryCatch(nm_parse_dates(xc), error = function(e) parsed)
    }
    return(parsed)
  }
  stop("Timestamps must be Date, POSIXt, or parseable date-time strings.", call. = FALSE)
}


# Align a scalar or vector timestamp boundary to the class and time zone of
# a reference index `ref_idx`.
# @noRd
.nm_hindsight_align_ts <- function(val, ref_idx) {
  if (inherits(ref_idx, "Date")) {
    if (inherits(val, "Date")) return(val)
    if (inherits(val, "POSIXt")) {
      tz_v <- attr(as.POSIXct(val), "tzone")
      if (is.null(tz_v) || !nzchar(tz_v[1L])) tz_v <- "UTC"
      return(as.Date(val, tz = tz_v[1L]))
    }
    if (is.character(val) || is.factor(val)) {
      vc <- as.character(val)
      d <- suppressWarnings(as.Date(vc))
      if (any(is.na(d)) && exists("nm_parse_dates", mode = "function")) {
        p <- tryCatch(nm_parse_dates(vc), error = function(e) NULL)
        if (!is.null(p)) d <- as.Date(p, tz = "UTC")
      }
      return(d)
    }
    stop("Episode timestamp must be Date, POSIXt, or a date string.", call. = FALSE)
  }

  # POSIXct reference
  ref_tz <- attr(ref_idx, "tzone")
  tz_str <- if (is.null(ref_tz) || !nzchar(ref_tz[1L])) "" else ref_tz[1L]
  if (inherits(val, "POSIXct")) {
    out <- val
    if (nzchar(tz_str)) attr(out, "tzone") <- tz_str
    return(out)
  }
  if (inherits(val, "POSIXlt")) {
    out <- as.POSIXct(val)
    if (nzchar(tz_str)) attr(out, "tzone") <- tz_str
    return(out)
  }
  if (inherits(val, "Date")) {
    return(as.POSIXct(format(val, "%Y-%m-%d"), tz = tz_str))
  }
  if (is.character(val) || is.factor(val)) {
    vc <- as.character(val)
    out <- tryCatch(
      as.POSIXct(
        vc,
        tz = tz_str,
        tryFormats = c(
          "%Y-%m-%d %H:%M:%OS",
          "%Y-%m-%dT%H:%M:%OS",
          "%Y-%m-%d %H:%M",
          "%Y-%m-%dT%H:%M",
          "%Y-%m-%d"
        )
      ),
      error = function(e) rep(as.POSIXct(NA_real_, origin = "1970-01-01", tz = tz_str), length(vc))
    )
    if (any(is.na(out)) && exists("nm_parse_dates", mode = "function")) {
      out <- tryCatch(nm_parse_dates(vc), error = function(e) out)
      if (nzchar(tz_str)) attr(out, "tzone") <- tz_str
    }
    return(out)
  }
  stop("Episode timestamp must be Date, POSIXt, or a date-time string.", call. = FALSE)
}


#' Hindsight Episode Counterfactual
#'
#' Construct a hindsight counterfactual trajectory and attribution summary for
#' an observed episode window by replacing the episode's latent disturbance
#' (observed minus baseline in raw or \code{log1p} coordinates) with an
#' alternative residual.
#'
#' @param df_norm A data frame containing observed values, a baseline column
#'        (\code{factual_col} if present, otherwise \code{normalised_col}), and
#'        timestamps in \code{date_col} (or parseable date-like row names).
#' @param episode_start Start timestamp of the episode window (inclusive).
#'        May be a \code{POSIXct}, \code{Date}, or date-time string.
#' @param episode_end End timestamp of the episode window (inclusive).
#'        May be a \code{POSIXct}, \code{Date}, or date-time string.
#' @param observed_col Character. Name of the observed series column.
#'        Default \code{"observed"}.
#' @param normalised_col Character. Fallback baseline column name when
#'        \code{factual_col} is absent. Default \code{"normalised"}.
#' @param factual_col Character. Preferred baseline column name (factual
#'        predictions under observed meteorology). Default \code{"factual"}.
#' @param coordinate Character. Coordinate space in which residuals are
#'        computed and replaced: \code{"auto"} (uses \code{"log1p"} when all
#'        finite observed and baseline values are \code{>= -1e-9}, else
#'        \code{"raw"}), \code{"raw"}, or \code{"log1p"}. Default \code{"auto"}.
#' @param alternative_residual Counterfactual disturbance to substitute over
#'        the episode window. One of:
#'        \itemize{
#'          \item \code{"zero"} (default): ablate the episode disturbance completely.
#'          \item \code{"pre_mean"}: constant mean pre-episode residual.
#'          \item \code{"pre_median"}: constant median pre-episode residual.
#'          \item A numeric scalar broadcast across the episode window.
#'          \item A numeric vector of length equal to the number of episode steps.
#'          \item A named numeric vector whose names are timestamps (reindexed to
#'                the episode timestamps), or a data frame with \code{date_col}
#'                and a numeric value column.
#'        }
#' @param date_col Character. Timestamp column name in \code{df_norm}.
#'        Default \code{"date"}.
#'
#' @return An S3 object of class \code{"nm_hindsight_episode_result"} with
#'         components:
#'         \describe{
#'           \item{episode_start}{First timestamp inside the episode window.}
#'           \item{episode_end}{Last timestamp inside the episode window.}
#'           \item{n_steps}{Integer number of timestamps in the episode window.}
#'           \item{actual_mean}{Mean observed value over finite episode pairs.}
#'           \item{counterfactual_mean}{Mean counterfactual value over finite episode pairs.}
#'           \item{attribution_abs}{Mean difference (\code{actual - counterfactual}).}
#'           \item{attribution_pct}{Percentage attribution relative to \code{max(abs(counterfactual_mean), 1e-12)}.}
#'           \item{trajectory}{Data frame with columns \code{date}, \code{actual},
#'             \code{counterfactual}, \code{baseline}, \code{difference}, and
#'             \code{disturbance_raw}.}
#'           \item{summary_metrics}{Named list of scalar diagnostics including
#'             \code{coordinate}, \code{baseline_col}, \code{has_factual},
#'             \code{alternative_residual}, \code{n_steps}, \code{actual_mean},
#'             \code{counterfactual_mean}, \code{attribution_abs},
#'             \code{attribution_total}, \code{attribution_pct}, and
#'             \code{episode_residual_autocorr}.}
#'         }
#' @export
nm_hindsight_episode_counterfactual <- function(
  df_norm,
  episode_start,
  episode_end,
  observed_col = "observed",
  normalised_col = "normalised",
  factual_col = "factual",
  coordinate = "auto",
  alternative_residual = "zero",
  date_col = "date"
) {
  if (!is.character(coordinate) || length(coordinate) != 1L ||
      !coordinate %in% c("auto", "raw", "log1p")) {
    stop(
      sprintf(
        "`coordinate` must be 'auto', 'raw', or 'log1p', got %s.",
        paste(as.character(coordinate), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  if (!is.data.frame(df_norm)) {
    stop("`df_norm` must be a data frame.", call. = FALSE)
  }

  raw_idx <- NULL
  if (is.character(date_col) && length(date_col) == 1L && date_col %in% colnames(df_norm)) {
    raw_idx <- df_norm[[date_col]]
  } else {
    rn <- rownames(df_norm)
    is_default_rn <- is.null(rn) || identical(rn, as.character(seq_len(nrow(df_norm))))
    if (!is_default_rn) {
      raw_idx <- rn
    }
  }
  if (is.null(raw_idx)) {
    stop(
      sprintf("`df_norm` must have a '%s' column or date-like row names.", date_col),
      call. = FALSE
    )
  }

  idx <- .nm_hindsight_coerce_index(raw_idx)
  if (any(is.na(idx))) {
    stop("`df_norm` contains unparseable or missing timestamps.", call. = FALSE)
  }

  ord <- order(idx)
  work <- df_norm[ord, , drop = FALSE]
  idx <- idx[ord]

  if (!observed_col %in% colnames(work)) {
    stop(sprintf("Column '%s' not found in `df_norm`.", observed_col), call. = FALSE)
  }
  has_factual <- factual_col %in% colnames(work)
  if (has_factual) {
    base_col <- factual_col
  } else if (normalised_col %in% colnames(work)) {
    base_col <- normalised_col
  } else {
    stop(
      sprintf("Neither '%s' nor '%s' found in `df_norm`.", factual_col, normalised_col),
      call. = FALSE
    )
  }

  ep_s <- .nm_hindsight_align_ts(episode_start, idx)
  ep_e <- .nm_hindsight_align_ts(episode_end, idx)
  if (length(ep_s) != 1L || is.na(ep_s) || length(ep_e) != 1L || is.na(ep_e)) {
    stop("`episode_start` and `episode_end` must be valid single timestamps.", call. = FALSE)
  }
  if (ep_e < ep_s) {
    stop(
      sprintf(
        "`episode_end` (%s) precedes `episode_start` (%s).",
        format(ep_e), format(ep_s)
      ),
      call. = FALSE
    )
  }

  ep_mask <- (idx >= ep_s) & (idx <= ep_e)
  n_ep <- as.integer(sum(ep_mask))
  if (n_ep == 0L) {
    stop("No timestamps fall inside the requested episode window.", call. = FALSE)
  }

  obs_full <- suppressWarnings(as.numeric(work[[observed_col]]))
  base_full <- suppressWarnings(as.numeric(work[[base_col]]))
  fin_full <- is.finite(obs_full) & is.finite(base_full)

  if (identical(coordinate, "auto")) {
    non_neg <- any(fin_full) &&
      all(obs_full[fin_full] >= -1e-9) &&
      all(base_full[fin_full] >= -1e-9)
    coord_eff <- if (non_neg) "log1p" else "raw"
  } else {
    coord_eff <- coordinate
  }

  r_coord <- if (identical(coord_eff, "log1p")) {
    log1p(pmax(obs_full, 0.0)) - log1p(pmax(base_full, 0.0))
  } else {
    obs_full - base_full
  }

  pre_mask <- (idx < ep_s) & fin_full
  ep_idx <- idx[ep_mask]

  if (is.character(alternative_residual) && length(alternative_residual) == 1L) {
    if (identical(alternative_residual, "zero")) {
      r_alt <- rep(0.0, n_ep)
    } else if (alternative_residual %in% c("pre_mean", "pre_median")) {
      if (any(pre_mask)) {
        agg_val <- if (identical(alternative_residual, "pre_mean")) {
          mean(r_coord[pre_mask], na.rm = TRUE)
        } else {
          stats::median(r_coord[pre_mask], na.rm = TRUE)
        }
        r_alt <- rep(as.numeric(agg_val), n_ep)
      } else {
        r_alt <- rep(0.0, n_ep)
      }
    } else {
      stop(
        sprintf(
          "`alternative_residual` string must be 'zero', 'pre_mean', or 'pre_median', got '%s'.",
          alternative_residual
        ),
        call. = FALSE
      )
    }
    alt_label <- alternative_residual
  } else if (is.data.frame(alternative_residual)) {
    if (!date_col %in% colnames(alternative_residual)) {
      stop(
        sprintf(
          "Data frame `alternative_residual` must contain a '%s' column.",
          date_col
        ),
        call. = FALSE
      )
    }
    val_cols <- setdiff(colnames(alternative_residual), date_col)
    if (length(val_cols) == 0L) {
      stop("Data frame `alternative_residual` must contain a value column.", call. = FALSE)
    }
    alt_ts <- .nm_hindsight_align_ts(alternative_residual[[date_col]], idx)
    alt_vals <- suppressWarnings(as.numeric(alternative_residual[[val_cols[1L]]]))
    pos <- match(ep_idx, alt_ts)
    r_alt <- alt_vals[pos]
    alt_label <- "custom"
  } else if (is.numeric(alternative_residual)) {
    nm_alt <- names(alternative_residual)
    reindexed <- FALSE
    if (!is.null(nm_alt) && all(nzchar(nm_alt))) {
      parsed_nm <- tryCatch(.nm_hindsight_align_ts(nm_alt, idx), error = function(e) NULL)
      if (!is.null(parsed_nm) && !any(is.na(parsed_nm))) {
        pos <- match(ep_idx, parsed_nm)
        r_alt <- as.numeric(alternative_residual)[pos]
        reindexed <- TRUE
      }
    }
    if (!reindexed) {
      if (length(alternative_residual) == 1L) {
        r_alt <- rep(as.numeric(alternative_residual), n_ep)
      } else if (length(alternative_residual) == n_ep) {
        r_alt <- as.numeric(alternative_residual)
      } else {
        stop(
          sprintf(
            "Length of `alternative_residual` (%d) does not match episode length (%d).",
            length(alternative_residual), n_ep
          ),
          call. = FALSE
        )
      }
    }
    alt_label <- "custom"
  } else {
    stop(
      "`alternative_residual` must be 'zero', 'pre_mean', 'pre_median', a numeric scalar/vector, or a dated data frame.",
      call. = FALSE
    )
  }

  obs_ep <- obs_full[ep_mask]
  base_ep <- base_full[ep_mask]
  cf_ep <- if (identical(coord_eff, "log1p")) {
    pmax(expm1(log1p(pmax(base_ep, 0.0)) + r_alt), 0.0)
  } else {
    base_ep + r_alt
  }
  diff_ep <- obs_ep - cf_ep

  traj <- data.frame(
    date = ep_idx,
    actual = obs_ep,
    counterfactual = cf_ep,
    baseline = base_ep,
    difference = diff_ep,
    disturbance_raw = obs_ep - base_ep,
    stringsAsFactors = FALSE
  )
  rownames(traj) <- NULL

  valid_ep <- is.finite(obs_ep) & is.finite(cf_ep)
  has_v <- any(valid_ep)
  actual_mean <- if (has_v) mean(obs_ep[valid_ep]) else NA_real_
  cf_mean <- if (has_v) mean(cf_ep[valid_ep]) else NA_real_
  attr_abs <- if (has_v) mean(diff_ep[valid_ep]) else NA_real_
  attr_tot <- if (has_v) sum(diff_ep[valid_ep]) else NA_real_
  attr_pct <- if (is.finite(attr_abs) && is.finite(cf_mean)) {
    100.0 * attr_abs / max(abs(cf_mean), 1e-12)
  } else {
    NA_real_
  }

  r_ep_fin <- r_coord[ep_mask & fin_full]
  ep_ac1 <- NA_real_
  if (length(r_ep_fin) >= 4L) {
    x_prev <- r_ep_fin[-length(r_ep_fin)]
    x_next <- r_ep_fin[-1L]
    sd_prev <- sqrt(mean((x_prev - mean(x_prev))^2))
    sd_next <- sqrt(mean((x_next - mean(x_next))^2))
    if (sd_prev > 1e-12 && sd_next > 1e-12) {
      ep_ac1 <- as.numeric(stats::cor(x_prev, x_next))
    }
  }

  summary_metrics <- list(
    coordinate = coord_eff,
    baseline_col = base_col,
    has_factual = has_factual,
    alternative_residual = alt_label,
    n_steps = n_ep,
    actual_mean = actual_mean,
    counterfactual_mean = cf_mean,
    attribution_abs = attr_abs,
    attribution_total = attr_tot,
    attribution_pct = attr_pct,
    episode_residual_autocorr = ep_ac1
  )

  structure(
    list(
      episode_start = ep_idx[1L],
      episode_end = ep_idx[n_ep],
      n_steps = n_ep,
      actual_mean = actual_mean,
      counterfactual_mean = cf_mean,
      attribution_abs = attr_abs,
      attribution_pct = attr_pct,
      trajectory = traj,
      summary_metrics = summary_metrics
    ),
    class = "nm_hindsight_episode_result"
  )
}


#' Print a Hindsight Episode Counterfactual Result
#'
#' @param x An \code{nm_hindsight_episode_result} object returned by
#'        \code{\link{nm_hindsight_episode_counterfactual}}.
#' @param ... Ignored.
#' @return Invisibly returns \code{x}.
#' @export
print.nm_hindsight_episode_result <- function(x, ...) {
  sm <- x$summary_metrics
  fmt <- function(v, digits = 4L) {
    if (is.null(v) || length(v) != 1L || !is.finite(v)) "NA" else formatC(v, digits = digits, format = "g")
  }
  cat(sprintf(
    "HindsightEpisodeResult [%s .. %s] (n=%d, coord=%s, base=%s, alt=%s)\n",
    format(x$episode_start),
    format(x$episode_end),
    x$n_steps,
    sm$coordinate,
    sm$baseline_col,
    sm$alternative_residual
  ))
  cat(sprintf(
    "  actual_mean=%s, counterfactual_mean=%s, attribution=%s (%s%%)\n",
    fmt(x$actual_mean),
    fmt(x$counterfactual_mean),
    fmt(x$attribution_abs),
    fmt(x$attribution_pct, digits = 3L)
  ))
  invisible(x)
}


#' Summarise a Hindsight Episode Counterfactual Result
#'
#' @param object An \code{nm_hindsight_episode_result} object returned by
#'        \code{\link{nm_hindsight_episode_counterfactual}}.
#' @param ... Ignored.
#' @return A one-row data frame containing the episode window bounds and
#'         scalar attribution metrics.
#' @export
summary.nm_hindsight_episode_result <- function(object, ...) {
  sm <- object$summary_metrics
  data.frame(
    episode_start = object$episode_start,
    episode_end = object$episode_end,
    n_steps = as.integer(sm$n_steps),
    coordinate = as.character(sm$coordinate),
    baseline_col = as.character(sm$baseline_col),
    has_factual = isTRUE(sm$has_factual),
    alternative_residual = as.character(sm$alternative_residual),
    actual_mean = as.numeric(sm$actual_mean),
    counterfactual_mean = as.numeric(sm$counterfactual_mean),
    attribution_abs = as.numeric(sm$attribution_abs),
    attribution_total = as.numeric(sm$attribution_total),
    attribution_pct = as.numeric(sm$attribution_pct),
    episode_residual_autocorr = as.numeric(sm$episode_residual_autocorr),
    stringsAsFactors = FALSE
  )
}
