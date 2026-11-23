# Layer-2 Lagrangian transport analysis
#
# Ported from Python normet analysis/transport.py: gridded receptor models
# (WCWT / WPSCF), footprint inversion, and back-trajectory clustering.
# Builds on the physical endpoint weights in nm_io_trajectory.r (BLH
# coupling, inverse mixing-depth sensitivity, exponential decay and causal
# wet scavenging), so every method below natively supports both raw
# observations and de-weathered series.

NULL

# Kilometres per degree of latitude for local tangent-plane coordinates.
.nm_transport_km_per_deg_lat <- 111.195

# Horizon suffix appended to a trajectory feature, e.g. "_72_500m".
.nm_horizon_suffix_re <- "_[0-9]+(\\.[0-9]+)?_[0-9]+(\\.[0-9]+)?h$"

# Coerce a column the way pandas' to_numeric(errors="coerce") does.
.nm_as_numeric <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  suppressWarnings(as.numeric(x))
}

# Times (UTC seconds) of a data.frame: its `date_col` column, or failing that
# date-like row names (the R stand-in for a pandas DatetimeIndex).
.nm_frame_times <- function(df, date_col, label) {
  if (date_col %in% names(df)) return(.utc_seconds(df[[date_col]]))
  rn <- rownames(df)
  if (!is.null(rn) && !identical(rn, as.character(seq_len(nrow(df))))) {
    tt <- tryCatch(.utc_seconds(rn), error = function(e) NULL)
    if (!is.null(tt) && any(!is.na(tt))) return(tt)
  }
  stop(sprintf("%s has no '%s' column and no DatetimeIndex.", label, date_col), call. = FALSE)
}

#' Resolve a target series to tidy time/value vectors
#'
#' Normalise a target series (a data.frame with a date column, or a numeric
#' vector named by its timestamps) into \code{list(t, y)} sorted by UTC time,
#' deduplicated by exact time with the mean, and restricted to finite rows.
#'
#' @param series A data.frame with a \code{date_col} column (or date-like row
#'   names), or a numeric vector whose names parse as timestamps.
#' @param value_col Character or \code{NULL}. Value column. When \code{NULL},
#'   the first of \code{observed}, \code{normalised}, \code{emi_total},
#'   \code{value} that is present and numeric is used; otherwise a single
#'   numeric column is required.
#' @param date_col Character. Name of the time column. Default \code{"date"}.
#'
#' @return A list with \code{t} (POSIXct, UTC) and \code{y} (numeric).
#' @noRd
.nm_resolve_series <- function(series, value_col = NULL, date_col = "date") {
  if (is.data.frame(series)) {
    tnum <- .nm_frame_times(series, date_col, "series")
    col <- value_col
    if (is.null(col)) {
      for (cand in c("observed", "normalised", "emi_total", "value")) {
        if (cand %in% names(series) && is.numeric(series[[cand]])) {
          col <- cand
          break
        }
      }
    }
    if (is.null(col)) {
      num_cols <- names(series)[
        vapply(series, is.numeric, logical(1)) & names(series) != date_col
      ]
      if (length(num_cols) == 1L) {
        col <- num_cols
      } else {
        stop(sprintf(
          paste0(
            "Could not infer `value_col` uniquely; pass it explicitly ",
            "(numeric columns: [%s])."
          ),
          paste(sprintf("'%s'", utils::head(num_cols, 8L)), collapse = ", ")
        ), call. = FALSE)
      }
    }
    if (!col %in% names(series)) {
      stop(sprintf("Column '%s' not found in series.", col), call. = FALSE)
    }
    y <- .nm_as_numeric(series[[col]])
  } else if (is.numeric(series) && is.null(dim(series))) {
    nms <- names(series)
    tt <- if (is.null(nms)) {
      rep(NA_real_, length(series))
    } else {
      tryCatch(.utc_seconds(nms), error = function(e) rep(NA_real_, length(series)))
    }
    if (is.null(nms) || all(is.na(tt))) {
      stop("Target Series must have a DatetimeIndex.", call. = FALSE)
    }
    tnum <- tt
    y <- .nm_as_numeric(series)
  } else {
    stop(sprintf(
      "series must be a data.frame or a named numeric vector, got %s.",
      class(series)[1]
    ), call. = FALSE)
  }

  ok <- !is.na(tnum) & is.finite(y)
  if (!any(ok)) {
    stop("No finite dated observations in `series`.", call. = FALSE)
  }
  tnum <- tnum[ok]
  y <- y[ok]
  ut <- sort(unique(tnum))
  idx <- match(tnum, ut)
  sums <- as.numeric(rowsum(as.matrix(y), group = idx, reorder = TRUE))
  cnt <- tabulate(idx, nbins = length(ut))
  list(t = .POSIXct(ut, tz = "UTC"), y = sums / cnt)
}

#' Validate trajectory endpoints and attach grouping columns
#'
#' @param endpoints A data.frame of trajectory endpoints.
#'
#' @return The endpoints data.frame with \code{receptor_date} (from
#'   \code{date} when absent), \code{start_height} (default 0),
#'   \code{traj_id} (default 1) and a UTC \code{_t} column; rows without a
#'   valid receptor timestamp are dropped.
#' @noRd
.nm_endpoint_frame <- function(endpoints) {
  if (!is.data.frame(endpoints) || nrow(endpoints) == 0L) {
    stop("`endpoints` must be a non-empty data.frame.", call. = FALSE)
  }
  work <- as.data.frame(endpoints, stringsAsFactors = FALSE)
  if (!"receptor_date" %in% names(work)) {
    if ("date" %in% names(work)) {
      work$receptor_date <- work$date
    } else {
      stop("`endpoints` must contain 'receptor_date' (or 'date').", call. = FALSE)
    }
  }
  for (req in c("age_h", "lat", "lon", "height")) {
    if (!req %in% names(work)) {
      stop(sprintf("`endpoints` missing required column '%s'.", req), call. = FALSE)
    }
  }
  if (!"start_height" %in% names(work)) work$start_height <- 0.0
  if (!"traj_id" %in% names(work)) work$traj_id <- 1

  tt <- .utc_seconds(work$receptor_date)
  keep <- !is.na(tt)
  work <- work[keep, , drop = FALSE]
  tt <- tt[keep]
  if (nrow(work) == 0L) {
    stop("`endpoints` contains no valid receptor timestamps.", call. = FALSE)
  }
  work[["_t"]] <- .POSIXct(tt, tz = "UTC")

  work$start_height <- .nm_as_numeric(work$start_height)
  work$start_height[is.na(work$start_height)] <- 0.0
  work$traj_id <- as.integer(.nm_as_numeric(work$traj_id))
  work$traj_id[is.na(work$traj_id)] <- 1L
  rownames(work) <- NULL
  work
}

# Stable string keys for the (_t, start_height, traj_id) trajectory groups.
.nm_key_strings <- function(t, start_height, traj_id) {
  t <- as.numeric(t)
  start_height <- as.numeric(start_height)
  traj_id <- as.numeric(traj_id)
  start_height[start_height == 0] <- 0
  traj_id[traj_id == 0] <- 0
  paste(
    sprintf("%.17g", t),
    sprintf("%.17g", start_height),
    sprintf("%.17g", traj_id),
    sep = "\r"
  )
}

# A tolerance in seconds: a difftime, a number of seconds, or text such as
# "6h" / "30 min" (read by .as_seconds()).
.nm_tolerance_seconds <- function(tolerance) {
  if (is.null(tolerance)) return(0)
  tol <- if (inherits(tolerance, "difftime")) {
    as.numeric(tolerance, units = "secs")
  } else if (is.numeric(tolerance)) {
    as.numeric(tolerance)[1]
  } else {
    .as_seconds(tolerance)
  }
  if (is.na(tol) || tol < 0) {
    stop(sprintf("tolerance must be non-negative, got %s", format(tolerance)),
         call. = FALSE)
  }
  tol
}

# Nearest-time match of target UTC seconds against a reference series.
# Values further than `tolerance` from every reference time are NA; ties go to
# the earlier reference time (pandas merge_asof(direction="nearest")).
.nm_match_timestamps <- function(target_t, ref_t, ref_y, tolerance = 0) {
  tol <- .nm_tolerance_seconds(tolerance)
  target_t <- as.numeric(target_t)
  ref_t <- as.numeric(ref_t)
  ref_y <- as.numeric(ref_y)
  out <- rep(NA_real_, length(target_t))
  if (length(ref_t) == 0L) return(out)

  ord <- order(ref_t)
  rt <- ref_t[ord]
  ry <- ref_y[ord]
  n_ref <- length(rt)

  left <- findInterval(target_t, rt)
  right <- left + 1L
  d_left <- rep(Inf, length(target_t))
  d_right <- rep(Inf, length(target_t))
  has_left <- !is.na(left) & left >= 1L & left <= n_ref
  has_right <- !is.na(right) & right >= 1L & right <= n_ref
  d_left[has_left] <- target_t[has_left] - rt[left[has_left]]
  d_right[has_right] <- rt[right[has_right]] - target_t[has_right]

  use_right <- d_right < d_left
  pick <- ifelse(use_right, right, left)
  dist <- pmin(d_left, d_right)
  ok <- !is.na(pick) & !is.na(dist) & dist <= tol & pick >= 1L & pick <= n_ref
  out[ok] <- ry[pick[ok]]
  out
}

# Sum values into flat cells (1-based), returning a numeric vector of length
# `n_cells`. Equivalent to numpy's np.add.at on a raveled array.
.nm_accumulate_cells <- function(values, cell, n_cells) {
  out <- numeric(n_cells)
  if (length(values) == 0L) return(out)
  acc <- rowsum(as.numeric(values), group = cell, reorder = FALSE)
  out[as.integer(rownames(acc))] <- as.numeric(acc[, 1])
  out
}

# Evenly spaced grid boundaries from lo to hi (both multiples of res), as
# numpy.arange(lo, hi + 0.5 * res, res) would give.
.nm_grid_edges <- function(lo, hi, res) {
  n <- floor((hi - lo) / res + 1e-9)
  if (!is.finite(n) || n < 0) n <- 0
  lo + res * (0:n)
}

#' Trajectory Quality-Control Column Suffixes
#'
#' The suffix names \code{\link{nm_is_trajectory_qc_column}} recognises: a
#' trajectory table's \code{n_endpoints} (how many endpoints the trajectory
#' actually reached) and \code{age_max_h} (how far back it reached). They
#' describe the trajectory's coverage, not its transport, so they are read
#' alongside the features rather than trained on; a height slice appends
#' \code{_<h>m} to either name.
#'
#' @format A character vector of two suffixes.
#' @examples
#' TRAJ_QC_SUFFIXES
#' nm_is_trajectory_qc_column("traj_age_max_h")
#' nm_is_trajectory_qc_column("traj_n_endpoints_1000m")
#' @export
TRAJ_QC_SUFFIXES <- c("n_endpoints", "age_max_h")

#' Whether a Column Is Trajectory Quality Control
#'
#' TRUE for a trajectory quality-control column rather than a transport
#' predictor: the suffix is one of \code{\link{TRAJ_QC_SUFFIXES}}, optionally
#' with a height slice (\code{"traj_n_endpoints_1000m"}). The companion of
#' \code{\link{nm_trajectory_features}}'s feature names, so a caller that
#' trains on every \code{traj_*} column can leave the QC columns out.
#'
#' @param column A column name (a length-one character vector).
#' @param prefix The trajectory feature prefix. Default \code{"traj_"}.
#' @return A single logical.
#' @examples
#' nm_is_trajectory_qc_column("traj_dist_km")
#' nm_is_trajectory_qc_column("traj_n_endpoints")
#' @export
nm_is_trajectory_qc_column <- function(column, prefix = "traj_") {
  name <- as.character(column)[1]
  if (length(name) == 0L || is.na(name)) return(FALSE)
  if (!nzchar(prefix) || !startsWith(name, prefix)) return(FALSE)
  rest <- substring(name, nchar(prefix) + 1L)
  if (rest %in% TRAJ_QC_SUFFIXES) return(TRUE)
  for (s in TRAJ_QC_SUFFIXES) {
    tag <- paste0(s, "_")
    if (startsWith(rest, tag) && endsWith(rest, "m")) {
      height_part <- substr(rest, nchar(tag) + 1L, nchar(rest) - 1L)
      if (!is.na(suppressWarnings(as.numeric(height_part)))) return(TRUE)
    }
  }
  FALSE
}

# Internal alias kept for the analyses that already call it.
.nm_is_trajectory_qc_column <- function(column, prefix = "traj_") {
  nm_is_trajectory_qc_column(column, prefix)
}

# numpy.unwrap() on radians: correct jumps larger than pi with multiples of 2*pi.
.nm_unwrap_radians <- function(p) {
  if (length(p) < 2L) return(p)
  dd <- diff(p)
  ddmod <- (dd + pi) %% (2 * pi) - pi
  hit <- !is.na(ddmod) & ddmod == -pi & !is.na(dd) & dd > 0
  ddmod[hit] <- pi
  ph <- ddmod - dd
  ph[!is.na(dd) & abs(dd) < pi] <- 0
  up <- p
  up[-1] <- p[-1] + cumsum(ph)
  up
}

# numpy.interp() equivalent with clamped ends (rule = 2).
.nm_interp_clamped <- function(xout, xp, fp) {
  if (length(xp) < 2L) return(rep(NA_real_, length(xout)))
  stats::approx(xp, fp, xout = xout, rule = 2, ties = "ordered")$y
}

# Contiguous, near-equal index splits matching numpy.array_split().
.nm_contiguous_splits <- function(n, n_folds) {
  sizes <- rep(n %/% n_folds, n_folds)
  extra <- n %% n_folds
  if (extra > 0L) sizes[seq_len(extra)] <- sizes[seq_len(extra)] + 1L
  ends <- cumsum(sizes)
  starts <- ends - sizes + 1L
  lapply(seq_len(n_folds), function(k) {
    if (sizes[k] == 0L) integer(0) else starts[k]:ends[k]
  })
}

# Fit y ~ beta0 + F %*% beta with an unpenalized intercept. Non-negative fits
# go through quadprog::solve.QP (numpy/scipy nnls in Python); unconstrained
# fits solve the centered normal equations, falling back to qr.solve().
.nm_solve_centered_ridge <- function(F, y, alpha, non_negative) {
  F <- as.matrix(F)
  y <- as.numeric(y)
  p <- ncol(F)
  f_mean <- colMeans(F)
  y_mean <- mean(y)
  Fc <- sweep(F, 2, f_mean, "-")
  yc <- y - y_mean

  if (isTRUE(non_negative)) {
    if (alpha > 0) {
      A <- rbind(Fc, diag(sqrt(alpha), p))
      b <- c(yc, rep(0, p))
    } else {
      A <- Fc
      b <- yc
    }
    dvec <- as.numeric(2 * crossprod(A, b))
    fit_nn <- function(jitter) {
      Dmat <- 2 * (crossprod(A) + jitter * diag(p))
      quadprog::solve.QP(Dmat, dvec, diag(p), rep(0, p), meq = 0)$solution
    }
    beta <- tryCatch(
      fit_nn(1e-12),
      error = function(e) {
        tryCatch(fit_nn(1e-10), error = function(e2) fit_nn(1e-8))
      }
    )
    # scipy's nnls returns exact zeros (and never negatives) on the active set;
    # solve.QP can land on the boundary a few ulps away, so clamp it and zero
    # the boundary residue.
    beta <- pmax(as.numeric(beta), 0)
    if (p > 0L && any(beta > 0)) {
      beta[beta < .Machine$double.eps * max(1, max(beta))] <- 0
    }
  } else {
    gram <- crossprod(Fc) + (alpha + 1e-12) * diag(p)
    rhs <- as.numeric(crossprod(Fc, yc))
    beta <- tryCatch(solve(gram, rhs), error = function(e) as.numeric(qr.solve(gram, rhs)))
  }

  beta <- as.numeric(beta)
  beta0 <- y_mean - sum(f_mean * beta)
  list(beta0 = as.numeric(beta0), beta = beta)
}

# Pick alpha by mean squared error across contiguous time-ordered CV folds.
.nm_select_alpha_blocked_cv <- function(F, y, alphas, non_negative) {
  F <- as.matrix(F)
  y <- as.numeric(y)
  n <- nrow(F)
  p <- ncol(F)
  n_folds <- min(5L, max(2L, n %/% max(8L, p + 2L)))
  if (n < 2L * n_folds) {
    return(as.numeric(alphas[length(alphas) %/% 2L + 1L]))
  }
  splits <- .nm_contiguous_splits(n, n_folds)
  best_alpha <- as.numeric(alphas[1])
  best_mse <- Inf
  for (a in alphas) {
    sq_errs <- list()
    for (val_idx in splits) {
      if (length(val_idx) == 0L) next
      mask <- setdiff(seq_len(n), val_idx)
      if (length(mask) <= p) next
      fit <- .nm_solve_centered_ridge(F[mask, , drop = FALSE], y[mask], a, non_negative)
      pred <- fit$beta0 + as.vector(F[val_idx, , drop = FALSE] %*% fit$beta)
      sq_errs[[length(sq_errs) + 1L]] <- (y[val_idx] - pred)^2
    }
    if (length(sq_errs) == 0L) next
    mse <- mean(unlist(sq_errs, use.names = FALSE))
    if (mse < best_mse) {
      best_mse <- mse
      best_alpha <- as.numeric(a)
    }
  }
  best_alpha
}

# Flat clusters equivalent to scipy's fcluster(criterion = "maxclust"): the
# smallest distance threshold forming at most `k` clusters, so ties join
# together (which can leave fewer than `k` clusters); `k >= n` gives
# singletons.
.nm_cut_maxclust <- function(hc, k) {
  n <- length(hc$order)
  k <- as.integer(k)[1]
  if (k <= 1L) return(rep(1L, n))
  if (k >= n) return(seq_len(n))
  heights <- sort(hc$height)
  as.integer(stats::cutree(hc, h = heights[n - k]))
}

# Elbow k >= 2: the point of maximum perpendicular distance from the
# (1, max_k) chord in normalized TSV space (Python _auto_tsv_elbow()).
.nm_auto_tsv_elbow <- function(tsv) {
  m <- length(tsv)
  if (m <= 2L) return(as.integer(m))
  x <- seq(0, 1, length.out = m)
  y_span <- as.numeric(tsv[1] - tsv[m])
  if (y_span <= 0) return(as.integer(min(2L, m)))
  y <- (tsv - tsv[m]) / y_span
  dist <- abs(1 - x - y)
  as.integer(which.max(dist[2:(m - 1L)]) + 1L)
}

#' Gridded physical-weight trajectory receptor model (WCWT / WPSCF)
#'
#' Maps a target (or de-weathered) series onto geographic grid cells along
#' back-trajectories. Every endpoint is weighted by its physical surface
#' exposure (see \code{\link{nm_trajectory_endpoint_weights}}): time
#' integration, BLH coupling with inverse-mixing-depth dilution, exponential
#' decay and causal wet scavenging. \code{method = "wcwt"} computes the
#' concentration-weighted trajectory field; \code{method = "wpscf"} computes
#' the potential source contribution function above \code{threshold} (or the
#' \code{threshold_quantile} of the matched series). Cells are additionally
#' down-weighted by Polissar confidence steps based on the number of
#' \emph{distinct} trajectories passing through them, so slow stagnant loops
#' cannot inflate a cell's confidence.
#'
#' @param endpoints A data.frame of trajectory endpoints, one row per
#'   endpoint (e.g. \code{\link{nm_read_trajectory_tdump}} output stacked
#'   across trajectories). Needs \code{age_h}, \code{lat}, \code{lon},
#'   \code{height} and \code{receptor_date} (or \code{date});
#'   \code{start_height} (default 0) and \code{traj_id} (default 1) group the
#'   trajectories when present.
#' @param series The target (or de-weathered) series: a data.frame with a
#'   \code{date_col} column and a numeric value column, or a numeric vector
#'   named by timestamps.
#' @param method Character. \code{"wcwt"} (default) or \code{"wpscf"};
#'   aliases \code{"cwt"} and \code{"pscf"} are accepted.
#' @param value_col Character or \code{NULL}. Value column of \code{series}.
#'   When \code{NULL}, \code{observed}, \code{normalised}, \code{emi_total}
#'   or \code{value} is used if present and numeric; otherwise a single
#'   numeric column is required.
#' @param date_col Character. Name of the time column in \code{series}.
#'   Default \code{"date"}.
#' @param tolerance Numeric seconds (or a difftime / duration string) for
#'   matching receptor timestamps to \code{series}. Default 0 (exact times).
#' @param grid_res Numeric. Grid spacing in degrees when \code{lon_edges} /
#'   \code{lat_edges} are omitted. Default 0.5.
#' @param lon_edges,lat_edges Numeric vectors of cell boundaries, or
#'   \code{NULL} to build them from the endpoint range with \code{pad_deg}.
#' @param pad_deg Numeric. Degrees added around the endpoint range when the
#'   edges are built automatically. Default 0.5.
#' @param threshold Numeric or \code{NULL}. WPSCF value threshold. When
#'   \code{NULL}, the \code{threshold_quantile} of the matched series is used.
#' @param threshold_quantile Numeric in (0, 1). Quantile for the automatic
#'   WPSCF threshold. Default 0.75.
#' @param min_dist_km Numeric. Endpoints closer than this to the receptor
#'   are excluded. Default 0.
#' @param min_count Integer. Minimum number of distinct trajectories visiting
#'   a cell for \code{weighted} to be reported. Default 1.
#' @param weighting Character. \code{"polissar"} (default) applies the
#'   Polissar confidence steps on unique trajectory counts; \code{"none"}
#'   uses 1 for every non-empty cell.
#' @inheritParams nm_trajectory_endpoint_weights
#'
#' @return A named list with \code{method}, \code{lon_edges},
#'   \code{lat_edges}, \code{lon_centers}, \code{lat_centers}, \code{field},
#'   \code{weighted}, \code{weight_matrix}, \code{exposure}, \code{count},
#'   \code{receptor_lat}, \code{receptor_lon}, \code{threshold} and
#'   \code{n_matched_trajectories}. \code{field}, \code{weighted},
#'   \code{weight_matrix} and \code{exposure} are \code{n_lat x n_lon}
#'   matrices with \code{NA} where undefined; \code{count} is an integer
#'   matrix of distinct trajectories per cell.
#' @export
nm_gridded_receptor_model <- function(endpoints, series, method = "wcwt",
                                      value_col = NULL, date_col = "date",
                                      tolerance = 0, grid_res = 0.5,
                                      lon_edges = NULL, lat_edges = NULL,
                                      pad_deg = 0.5, threshold = NULL,
                                      threshold_quantile = 0.75,
                                      blh_coupled = TRUE, blh_factor = 1,
                                      min_blh_m = 100, fallback_height_m = 1500,
                                      decay_hours = NULL, scavenging_coeff = NULL,
                                      exclude_receptor = TRUE, min_dist_km = 0,
                                      min_count = 1, weighting = "polissar") {
  meth <- tolower(as.character(method)[1])
  if (meth %in% c("pscf", "wpscf")) {
    meth <- "wpscf"
  } else if (meth %in% c("cwt", "wcwt")) {
    meth <- "wcwt"
  } else {
    stop(sprintf("method must be 'wcwt' or 'wpscf', got '%s'", method), call. = FALSE)
  }
  if (!weighting %in% c("polissar", "none")) {
    stop(sprintf("weighting must be 'polissar' or 'none', got '%s'", weighting),
         call. = FALSE)
  }
  res_deg <- as.numeric(grid_res)[1]
  if (is.na(res_deg) || res_deg <= 0) {
    stop(sprintf("grid_res must be positive, got %s", format(grid_res)), call. = FALSE)
  }
  tq <- as.numeric(threshold_quantile)[1]
  if (is.na(tq) || tq <= 0 || tq >= 1) {
    stop(sprintf("threshold_quantile must lie in (0, 1), got %s",
                 format(threshold_quantile)), call. = FALSE)
  }

  ep <- .nm_endpoint_frame(endpoints)
  obs <- .nm_resolve_series(series, value_col = value_col, date_col = date_col)

  # Unique matched trajectory keys, sorted by time, height and trajectory id.
  ep_keys <- .nm_key_strings(ep[["_t"]], ep$start_height, ep$traj_id)
  key_df <- data.frame(
    t = as.numeric(ep[["_t"]]),
    h = ep$start_height,
    id = ep$traj_id
  )
  key_df <- key_df[!duplicated(ep_keys), , drop = FALSE]
  key_df <- key_df[order(key_df$t, key_df$h, key_df$id), , drop = FALSE]
  key_str <- .nm_key_strings(key_df$t, key_df$h, key_df$id)
  key_y <- .nm_match_timestamps(
    key_df$t, as.numeric(obs$t), obs$y, tolerance = tolerance
  )
  fin_key <- is.finite(key_y)
  key_df <- key_df[fin_key, , drop = FALSE]
  key_str <- key_str[fin_key]
  key_y <- key_y[fin_key]
  if (nrow(key_df) == 0L) {
    stop("No trajectory receptor timestamps matched `series` within `tolerance`.",
         call. = FALSE)
  }
  key_df$idx <- seq_len(nrow(key_df))

  kpos <- match(ep_keys, key_str)
  sel <- !is.na(kpos)
  ep_m <- ep[sel, , drop = FALSE]
  ep_m[["_traj_idx"]] <- key_df$idx[kpos[sel]]
  ep_m[["_y"]] <- key_y[kpos[sel]]
  rownames(ep_m) <- NULL
  matched_y <- key_y

  thr <- NULL
  if (meth == "wpscf") {
    thr <- if (!is.null(threshold)) {
      as.numeric(threshold)[1]
    } else {
      as.numeric(stats::quantile(matched_y, probs = tq, names = FALSE, type = 7))
    }
  }

  ages_m <- .nm_as_numeric(ep_m$age_h)
  anchor_i <- which.min(abs(ages_m))
  if (length(anchor_i) == 0L) anchor_i <- NA_integer_
  rec_lat <- if ("start_lat" %in% names(ep_m)) {
    stats::median(.nm_as_numeric(ep_m$start_lat), na.rm = TRUE)
  } else {
    .nm_as_numeric(ep_m$lat)[anchor_i]
  }
  rec_lon <- if ("start_lon" %in% names(ep_m)) {
    stats::median(.nm_as_numeric(ep_m$start_lon), na.rm = TRUE)
  } else {
    .nm_as_numeric(ep_m$lon)[anchor_i]
  }

  lon_ep <- .nm_as_numeric(ep_m$lon)
  lat_ep <- .nm_as_numeric(ep_m$lat)
  fin_ep <- is.finite(lon_ep) & is.finite(lat_ep)
  if (!any(fin_ep)) {
    stop("No finite trajectory coordinates available.", call. = FALSE)
  }

  if (is.null(lon_edges)) {
    lo_x <- floor((min(lon_ep[fin_ep]) - as.numeric(pad_deg)) / res_deg) * res_deg
    hi_x <- ceiling((max(lon_ep[fin_ep]) + as.numeric(pad_deg)) / res_deg) * res_deg
    x_edges <- .nm_grid_edges(lo_x, hi_x, res_deg)
    if (length(x_edges) < 2L) x_edges <- c(lo_x, lo_x + res_deg)
  } else {
    x_edges <- as.numeric(lon_edges)
  }
  if (is.null(lat_edges)) {
    lo_y <- max(-90, floor((min(lat_ep[fin_ep]) - as.numeric(pad_deg)) / res_deg) * res_deg)
    hi_y <- min(90, ceiling((max(lat_ep[fin_ep]) + as.numeric(pad_deg)) / res_deg) * res_deg)
    y_edges <- .nm_grid_edges(lo_y, hi_y, res_deg)
    if (length(y_edges) < 2L) y_edges <- c(lo_y, lo_y + res_deg)
  } else {
    y_edges <- as.numeric(lat_edges)
  }

  n_lon <- length(x_edges) - 1L
  n_lat <- length(y_edges) - 1L
  if (n_lon < 1L || n_lat < 1L) {
    stop("lon_edges and lat_edges must each have at least 2 boundary points.",
         call. = FALSE)
  }

  # Physical weights per individual trajectory, aligned with ep_m's rows.
  w_all <- numeric(nrow(ep_m))
  for (tid in unique(ep_m[["_traj_idx"]])) {
    rows <- which(ep_m[["_traj_idx"]] == tid)
    w_all[rows] <- nm_trajectory_endpoint_weights(
      ep_m[rows, , drop = FALSE],
      blh_coupled = blh_coupled,
      blh_factor = blh_factor,
      min_blh_m = min_blh_m,
      fallback_height_m = fallback_height_m,
      decay_hours = decay_hours,
      scavenging_coeff = scavenging_coeff,
      exclude_receptor = exclude_receptor
    )
  }

  if (as.numeric(min_dist_km)[1] > 0) {
    d_rec <- .haversine_km(rec_lat, rec_lon, lat_ep, lon_ep)
    w_all <- ifelse(
      !is.na(d_rec) & d_rec >= as.numeric(min_dist_km)[1], w_all, 0
    )
  }

  # Cell lookup: findInterval() gives vec[i] <= x < vec[i+1], i.e. the same
  # cell as numpy searchsorted(side="right") - 1 (as a 1-based R index).
  li <- findInterval(lat_ep, y_edges)
  lj <- findInterval(lon_ep, x_edges)
  keep <- fin_ep & !is.na(w_all) & w_all > 0 &
    !is.na(li) & li >= 1L & li <= n_lat &
    !is.na(lj) & lj >= 1L & lj <= n_lon

  n_cells <- n_lat * n_lon
  exposure <- matrix(0, nrow = n_lat, ncol = n_lon)
  num <- matrix(0, nrow = n_lat, ncol = n_lon)
  count <- matrix(0L, nrow = n_lat, ncol = n_lon)

  if (any(keep)) {
    # R fills matrices column-major: flat cell = (column - 1) * n_lat + row.
    cell <- (lj[keep] - 1L) * n_lat + li[keep]
    w_k <- w_all[keep]
    y_k <- ep_m[["_y"]][keep]
    t_k <- ep_m[["_traj_idx"]][keep]

    exposure <- matrix(.nm_accumulate_cells(w_k, cell, n_cells), n_lat, n_lon)
    if (meth == "wpscf") {
      hi_mask <- y_k > thr
      if (any(hi_mask)) {
        num <- matrix(
          .nm_accumulate_cells(w_k[hi_mask], cell[hi_mask], n_cells),
          n_lat, n_lon
        )
      }
    } else {
      num <- matrix(.nm_accumulate_cells(w_k * y_k, cell, n_cells), n_lat, n_lon)
    }

    # Count distinct trajectories per cell, not endpoint visits.
    pair_ok <- !duplicated(data.frame(t = t_k, cell = cell))
    count <- matrix(
      as.integer(tabulate(cell[pair_ok], nbins = n_cells)), n_lat, n_lon
    )
  }

  field <- num / exposure
  field[exposure <= 0] <- NA_real_

  non_empty <- count >= 1L
  w_mat <- matrix(NA_real_, nrow = n_lat, ncol = n_lon)
  if (weighting == "polissar" && any(non_empty)) {
    mean_n <- mean(count[non_empty])
    cv <- as.numeric(count)
    wv <- rep(NA_real_, length(cv))
    wv[cv >= 1] <- 0.2
    wv[cv >= mean_n] <- 0.4
    wv[cv >= 1.5 * mean_n] <- 0.7
    wv[cv >= 3 * mean_n] <- 1
    w_mat <- matrix(wv, n_lat, n_lon)
  } else if (any(non_empty)) {
    w_mat[non_empty] <- 1
  }

  weighted <- field * w_mat
  weighted[count < as.integer(min_count)] <- NA_real_

  list(
    method = meth,
    lon_edges = x_edges,
    lat_edges = y_edges,
    lon_centers = 0.5 * (x_edges[-length(x_edges)] + x_edges[-1]),
    lat_centers = 0.5 * (y_edges[-length(y_edges)] + y_edges[-1]),
    field = field,
    weighted = weighted,
    weight_matrix = w_mat,
    exposure = exposure,
    count = count,
    receptor_lat = rec_lat,
    receptor_lon = rec_lon,
    threshold = thr,
    n_matched_trajectories = as.integer(nrow(key_df))
  )
}

#' Weighted potential source contribution function (WPSCF)
#'
#' Wrapper around \code{\link{nm_gridded_receptor_model}} with
#' \code{method = "wpscf"}.
#'
#' @inheritParams nm_gridded_receptor_model
#' @param method Ignored; present so a forwarded \code{method} argument does
#'   not error. The method is always \code{"wpscf"}.
#'
#' @return A named list as returned by \code{\link{nm_gridded_receptor_model}}.
#' @export
nm_wpscf <- function(endpoints, series, value_col = NULL, date_col = "date",
                     tolerance = 0, grid_res = 0.5, lon_edges = NULL,
                     lat_edges = NULL, pad_deg = 0.5, threshold = NULL,
                     threshold_quantile = 0.75, blh_coupled = TRUE,
                     blh_factor = 1, min_blh_m = 100,
                     fallback_height_m = 1500, decay_hours = NULL,
                     scavenging_coeff = NULL, exclude_receptor = TRUE,
                     min_dist_km = 0, min_count = 1,
                     weighting = "polissar", method = NULL) {
  # Accept (and ignore) a forwarded `method` without erroring.
  force(method)
  nm_gridded_receptor_model(
    endpoints, series,
    method = "wpscf", value_col = value_col, date_col = date_col,
    tolerance = tolerance, grid_res = grid_res, lon_edges = lon_edges,
    lat_edges = lat_edges, pad_deg = pad_deg, threshold = threshold,
    threshold_quantile = threshold_quantile, blh_coupled = blh_coupled,
    blh_factor = blh_factor, min_blh_m = min_blh_m,
    fallback_height_m = fallback_height_m, decay_hours = decay_hours,
    scavenging_coeff = scavenging_coeff, exclude_receptor = exclude_receptor,
    min_dist_km = min_dist_km, min_count = min_count, weighting = weighting
  )
}

#' Weighted concentration weighted trajectory field (WCWT)
#'
#' Wrapper around \code{\link{nm_gridded_receptor_model}} with
#' \code{method = "wcwt"}.
#'
#' @inheritParams nm_gridded_receptor_model
#' @param method Ignored; present so a forwarded \code{method} argument does
#'   not error. The method is always \code{"wcwt"}.
#'
#' @return A named list as returned by \code{\link{nm_gridded_receptor_model}}.
#' @export
nm_wcwt <- function(endpoints, series, value_col = NULL, date_col = "date",
                    tolerance = 0, grid_res = 0.5, lon_edges = NULL,
                    lat_edges = NULL, pad_deg = 0.5, threshold = NULL,
                    threshold_quantile = 0.75, blh_coupled = TRUE,
                    blh_factor = 1, min_blh_m = 100,
                    fallback_height_m = 1500, decay_hours = NULL,
                    scavenging_coeff = NULL, exclude_receptor = TRUE,
                    min_dist_km = 0, min_count = 1,
                    weighting = "polissar", method = NULL) {
  # Accept (and ignore) a forwarded `method` without erroring.
  force(method)
  nm_gridded_receptor_model(
    endpoints, series,
    method = "wcwt", value_col = value_col, date_col = date_col,
    tolerance = tolerance, grid_res = grid_res, lon_edges = lon_edges,
    lat_edges = lat_edges, pad_deg = pad_deg, threshold = threshold,
    threshold_quantile = threshold_quantile, blh_coupled = blh_coupled,
    blh_factor = blh_factor, min_blh_m = min_blh_m,
    fallback_height_m = fallback_height_m, decay_hours = decay_hours,
    scavenging_coeff = scavenging_coeff, exclude_receptor = exclude_receptor,
    min_dist_km = min_dist_km, min_count = min_count, weighting = weighting
  )
}

#' Build a time x source-region footprint matrix
#'
#' Aggregates per-endpoint physical weights (see
#' \code{\link{nm_trajectory_endpoint_weights}}) into one footprint per
#' trajectory and source region. Several release heights at the same receptor
#' timestamp are averaged into an ensemble surface footprint per region.
#'
#' @param endpoints A data.frame of trajectory endpoints (see
#'   \code{\link{nm_gridded_receptor_model}}).
#' @param source_regions A named list of regions: each either a bounding box
#'   \code{c(lon_min, lat_min, lon_max, lat_max)} or an sf/sfc polygon
#'   geometry (e.g. from \code{\link{nm_load_source_regions}}).
#' @inheritParams nm_trajectory_endpoint_weights
#'
#' @return A data.frame with a UTC \code{date} column and one numeric column
#'   per region, sorted by date. Values are the trajectory weights summed
#'   inside each region, averaged across starting heights.
#' @export
nm_build_footprint_matrix <- function(endpoints, source_regions,
                                      blh_coupled = TRUE, blh_factor = 1,
                                      min_blh_m = 100, fallback_height_m = 1500,
                                      decay_hours = NULL, scavenging_coeff = NULL,
                                      exclude_receptor = TRUE) {
  if (length(source_regions) == 0L) {
    stop("`source_regions` must be a non-empty mapping.", call. = FALSE)
  }
  ep <- .nm_endpoint_frame(endpoints)
  reg_names <- names(source_regions)
  if (is.null(reg_names)) reg_names <- as.character(seq_along(source_regions) - 1L)

  keys <- .nm_key_strings(ep[["_t"]], ep$start_height, ep$traj_id)
  key_ord <- order(as.numeric(ep[["_t"]]), ep$start_height, ep$traj_id)
  levels_ord <- unique(keys[key_ord])
  rows_by_group <- split(seq_len(nrow(ep)), factor(keys, levels = levels_ord))

  rows_out <- vector("list", length(rows_by_group))
  for (g in seq_along(rows_by_group)) {
    rows <- rows_by_group[[g]]
    grp <- ep[rows, , drop = FALSE]
    w <- nm_trajectory_endpoint_weights(
      grp,
      blh_coupled = blh_coupled,
      blh_factor = blh_factor,
      min_blh_m = min_blh_m,
      fallback_height_m = fallback_height_m,
      decay_hours = decay_hours,
      scavenging_coeff = scavenging_coeff,
      exclude_receptor = exclude_receptor
    )
    lon <- .nm_as_numeric(grp$lon)
    lat <- .nm_as_numeric(grp$lat)
    rec <- list(date = as.numeric(grp[["_t"]][1]))
    for (k in seq_along(source_regions)) {
      inside <- .region_mask(source_regions[[k]], lon, lat)
      inside[is.na(inside)] <- FALSE
      rec[[reg_names[k]]] <- sum(w[inside])
    }
    rows_out[[g]] <- rec
  }

  df <- do.call(rbind, lapply(rows_out, function(r) {
    as.data.frame(r, stringsAsFactors = FALSE, check.names = FALSE)
  }))

  dates <- sort(unique(df$date))
  gidx <- match(df$date, dates)
  sums <- rowsum(as.matrix(df[reg_names]), group = gidx, reorder = TRUE)
  cnt <- tabulate(gidx, nbins = length(dates))
  mean_mat <- sums / cnt

  out <- data.frame(date = .POSIXct(dates, tz = "UTC"), check.names = FALSE)
  for (k in seq_along(reg_names)) out[[reg_names[k]]] <- mean_mat[, k]
  out
}

#' Invert source-region footprints to unit intensities and contributions
#'
#' Solves \eqn{y(t) \approx \beta_0 + \sum_g \beta_g F_g(t)} with a centered
#' ridge penalty and an unpenalized intercept. By default \eqn{\beta_g \ge 0}
#' (a non-negative quadratic program through \code{\link[quadprog]{solve.QP}}),
#' and the penalty is chosen by contiguous time-blocked cross-validation.
#' Moving-block bootstrap resampling gives coefficient confidence intervals
#' that preserve temporal autocorrelation; setting \code{window_days} also
#' returns sliding-window coefficients tracking upwind source intensity.
#'
#' @param footprints A data.frame with a \code{date_col} column (or date-like
#'   row names) and one numeric footprint column per source region.
#' @param series The observed (or de-weathered) series: a data.frame with a
#'   \code{date_col} column and a numeric value column, or a numeric vector
#'   named by timestamps.
#' @param value_col Character or \code{NULL}. Value column of \code{series};
#'   see \code{\link{nm_gridded_receptor_model}} for the inference rule.
#' @param date_col Character. Name of the time column. Default \code{"date"}.
#' @param region_cols Character vector of footprint columns, or \code{NULL} to
#'   infer them: \code{traj_footprint_*} columns without a horizon suffix,
#'   else every numeric non-QC column.
#' @param alpha \code{"auto"} (default), a non-negative scalar, or a vector
#'   of non-negative candidates. \code{"auto"} builds 13 candidates from
#'   \eqn{10^{-3}} to \eqn{10^{3}} scaled by the mean column variance, and
#'   selects one by blocked cross-validation.
#' @param non_negative Logical. Constrain \eqn{\beta_g \ge 0}. Default
#'   \code{TRUE}.
#' @param n_bootstrap Integer. Number of moving-block bootstrap draws for the
#'   coefficient intervals; 0 disables them. Default 200.
#' @param block_length Integer or \code{NULL}. Bootstrap block length in
#'   observations; \code{NULL} uses \code{round(n^(1/3))}.
#' @param seed Integer. Random seed for the bootstrap. Default 7654321.
#' @param window_days Numeric or \code{NULL}. Sliding-window width in days;
#'   when set, sliding-window coefficients are returned. Default \code{NULL}.
#' @param step_days Numeric or \code{NULL}. Sliding-window step in days;
#'   \code{NULL} uses \code{max(1, window_days / 4)}.
#' @param min_window_obs Integer. Minimum observations in a window. Default
#'   20.
#'
#' @return A named list with \code{intercept}, \code{regions} (data.frame
#'   \code{region}, \code{beta}, \code{beta_ci_low}, \code{beta_ci_high},
#'   \code{mean_footprint}, \code{mean_contribution},
#'   \code{share_of_transport}, \code{share_of_total}), \code{contributions}
#'   (data.frame \code{date}, \code{observed}, \code{predicted},
#'   \code{background}, one column per region, \code{transport_total},
#'   \code{residual}), \code{alpha}, \code{r2}, \code{rmse}, \code{n_obs} and
#'   \code{rolling_beta} (a data.frame with \code{date}, \code{n_obs},
#'   \code{intercept}, \code{r2} and one column per region, or \code{NULL}).
#' @export
nm_invert_source_footprints <- function(footprints, series, value_col = NULL,
                                        date_col = "date", region_cols = NULL,
                                        alpha = "auto", non_negative = TRUE,
                                        n_bootstrap = 200, block_length = NULL,
                                        seed = 7654321, window_days = NULL,
                                        step_days = NULL, min_window_obs = 20) {
  if (!is.data.frame(footprints) || nrow(footprints) == 0L) {
    stop("`footprints` must be a non-empty data.frame.", call. = FALSE)
  }
  fp <- as.data.frame(footprints, stringsAsFactors = FALSE)
  fp_t <- .nm_frame_times(fp, date_col, "`footprints`")
  if (date_col %in% names(fp)) fp[[date_col]] <- NULL
  keep <- !is.na(fp_t)
  fp <- fp[keep, , drop = FALSE]
  fp_t <- fp_t[keep]
  ord <- order(fp_t)
  fp <- fp[ord, , drop = FALSE]
  fp_t <- fp_t[ord]

  if (!is.null(region_cols)) {
    r_cols <- as.character(region_cols)
    missing <- setdiff(r_cols, names(fp))
    if (length(missing) > 0L) {
      stop(sprintf(
        "region_cols absent from `footprints`: [%s]",
        paste(sprintf("'%s'", missing), collapse = ", ")
      ), call. = FALSE)
    }
  } else {
    fp_pref <- names(fp)[startsWith(names(fp), "traj_footprint_")]
    if (length(fp_pref) > 0L) {
      base_fp <- fp_pref[!grepl(.nm_horizon_suffix_re, fp_pref)]
      r_cols <- if (length(base_fp) > 0L) base_fp else fp_pref
    } else {
      num_cols <- names(fp)[vapply(fp, is.numeric, logical(1))]
      r_cols <- num_cols[!vapply(
        num_cols, .nm_is_trajectory_qc_column, logical(1), USE.NAMES = FALSE
      )]
    }
  }
  if (length(r_cols) == 0L) {
    stop("No region footprint columns found in `footprints`.", call. = FALSE)
  }

  stripped <- sub("^traj_footprint_", "", r_cols)
  display_names <- if (length(unique(stripped)) == length(stripped)) stripped else r_cols

  obs <- .nm_resolve_series(series, value_col = value_col, date_col = date_col)

  fp_num <- as.data.frame(
    lapply(fp[r_cols], .nm_as_numeric),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  sums <- counts <- matrix(numeric(0), nrow = 0L, ncol = ncol(fp_num))
  ut <- numeric(0)
  if (nrow(fp_num) > 0L) {
    ut <- sort(unique(fp_t))
    gidx <- match(fp_t, ut)
    raw <- as.matrix(fp_num)
    ok <- !is.na(raw)
    zeroed <- raw
    zeroed[!ok] <- 0
    # pandas groupby(...).mean() skips NaN, so divide the NaN-free sum by the
    # number of non-missing values (0 / 0 stays NaN).
    sums <- rowsum(zeroed, group = gidx, reorder = TRUE)
    counts <- rowsum(ok * 1, group = gidx, reorder = TRUE)
  }
  fp_grp <- sums / counts

  common <- intersect(ut, as.numeric(obs$t))
  if (length(common) > 0L) {
    fi <- match(common, ut)
    oi <- match(common, as.numeric(obs$t))
    F <- fp_grp[fi, , drop = FALSE]
    y <- obs$y[oi]
    complete <- stats::complete.cases(F) & is.finite(y)
    F <- F[complete, , drop = FALSE]
    y <- y[complete]
    jt <- common[complete]
  } else {
    F <- matrix(numeric(0), nrow = 0L, ncol = length(r_cols))
    y <- numeric(0)
    jt <- numeric(0)
  }
  n <- nrow(F)
  p <- ncol(F)
  if (n < max(3L, p + 1L)) {
    stop(sprintf(
      "Need at least %d finite aligned rows for inversion, got %d.",
      max(3L, p + 1L), n
    ), call. = FALSE)
  }

  if (is.character(alpha)) {
    if (tolower(alpha[1]) != "auto") {
      stop(sprintf("alpha string must be 'auto', got '%s'", alpha[1]), call. = FALSE)
    }
    scale <- max(mean(apply(F, 2, function(col) mean((col - mean(col))^2))), 1e-6)
    chosen_alpha <- .nm_select_alpha_blocked_cv(
      F, y, scale * 10^seq(-3, 3, length.out = 13), non_negative
    )
  } else if (is.numeric(alpha) && length(alpha) > 1L) {
    cand <- as.numeric(alpha)
    if (length(cand) == 0L || any(cand < 0, na.rm = TRUE)) {
      stop("alpha sequence must contain non-negative floats.", call. = FALSE)
    }
    chosen_alpha <- .nm_select_alpha_blocked_cv(F, y, cand, non_negative)
  } else {
    chosen_alpha <- as.numeric(alpha)[1]
    if (is.na(chosen_alpha) || chosen_alpha < 0) {
      stop(sprintf("alpha must be non-negative, got %s", format(alpha)),
           call. = FALSE)
    }
  }

  fit <- .nm_solve_centered_ridge(F, y, chosen_alpha, non_negative)
  beta0 <- fit$beta0
  beta <- fit$beta
  pred <- beta0 + as.vector(F %*% beta)
  resid <- y - pred
  rmse <- sqrt(mean(resid * resid))
  ss_tot <- sum((y - mean(y))^2)
  r2 <- if (ss_tot > 0) 1 - sum(resid * resid) / ss_tot else NaN

  ci_lo <- rep(NA_real_, p)
  ci_hi <- rep(NA_real_, p)
  n_boot <- as.integer(n_bootstrap)[1]
  if (!is.na(n_boot) && n_boot > 0L && n >= 4L) {
    L <- min(
      n,
      max(1L, if (is.null(block_length)) {
        as.integer(round(n^(1 / 3)))
      } else {
        as.integer(block_length)
      })
    )
    max_start <- max(1L, n - L + 1L)
    n_draws <- as.integer(ceiling(n / L))
    set.seed(as.integer(seed))
    boot_betas <- matrix(NA_real_, nrow = n_boot, ncol = p)
    for (b_i in seq_len(n_boot)) {
      starts <- sample.int(max_start, n_draws, replace = TRUE)
      idx <- unlist(lapply(starts, function(s) s:(s + L - 1L)), use.names = FALSE)
      idx <- idx[seq_len(n)]
      b_fit <- .nm_solve_centered_ridge(
        F[idx, , drop = FALSE], y[idx], chosen_alpha, non_negative
      )
      boot_betas[b_i, ] <- b_fit$beta
    }
    ci_lo <- as.numeric(apply(
      boot_betas, 2, stats::quantile, probs = 0.025, names = FALSE, type = 7
    ))
    ci_hi <- as.numeric(apply(
      boot_betas, 2, stats::quantile, probs = 0.975, names = FALSE, type = 7
    ))
  }

  mean_fp <- colMeans(F)
  mean_contrib <- beta * mean_fp
  total_tr <- sum(mean_contrib)
  mean_y <- mean(y)
  regions <- data.frame(
    region = display_names,
    beta = as.numeric(beta),
    beta_ci_low = as.numeric(ci_lo),
    beta_ci_high = as.numeric(ci_hi),
    mean_footprint = as.numeric(mean_fp),
    mean_contribution = as.numeric(mean_contrib),
    share_of_transport = if (total_tr != 0) {
      as.numeric(mean_contrib / total_tr)
    } else {
      rep(NaN, length(beta))
    },
    share_of_total = if (mean_y != 0) {
      as.numeric(mean_contrib / mean_y)
    } else {
      rep(NaN, length(beta))
    },
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  comp_mat <- F * rep(beta, each = n)
  contributions <- data.frame(
    date = .POSIXct(jt, tz = "UTC"),
    observed = y,
    predicted = pred,
    background = rep(beta0, n),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  for (j in seq_along(display_names)) {
    contributions[[display_names[j]]] <- comp_mat[, j]
  }
  contributions[["transport_total"]] <- rowSums(comp_mat)
  contributions[["residual"]] <- resid

  rolling_beta <- NULL
  if (!is.null(window_days)) {
    win <- as.numeric(window_days)[1] * 86400
    step <- (if (is.null(step_days)) {
      max(1, as.numeric(window_days)[1] / 4)
    } else {
      as.numeric(step_days)[1]
    }) * 86400
    min_obs <- as.integer(min_window_obs)[1]
    t_cur <- jt[1]
    t_last <- jt[n]
    win_rows <- list()
    while (t_cur + win <= t_last + 1) {
      w_end <- t_cur + win
      w_mask <- jt >= t_cur & jt < w_end
      # Population SD (numpy np.std default), so a one-row window reads 0.
      col_sd <- apply(F[w_mask, , drop = FALSE], 2, function(col) {
        sqrt(mean((col - mean(col))^2))
      })
      if (sum(w_mask) >= min_obs && isTRUE(max(col_sd) > 0)) {
        Fw <- F[w_mask, , drop = FALSE]
        yw <- y[w_mask]
        w_fit <- .nm_solve_centered_ridge(Fw, yw, chosen_alpha, non_negative)
        pr_w <- w_fit$beta0 + as.vector(Fw %*% w_fit$beta)
        ss_t <- sum((yw - mean(yw))^2)
        r2_w <- if (ss_t > 0) 1 - sum((yw - pr_w)^2) / ss_t else NaN
        win_rows[[length(win_rows) + 1L]] <- list(
          date = t_cur + win / 2,
          n_obs = as.integer(sum(w_mask)),
          intercept = w_fit$beta0,
          r2 = r2_w,
          beta = w_fit$beta
        )
      }
      t_cur <- t_cur + step
    }
    if (length(win_rows) > 0L) {
      rolling_beta <- data.frame(
        date = .POSIXct(
          vapply(win_rows, function(r) r$date, numeric(1)), tz = "UTC"
        ),
        n_obs = vapply(win_rows, function(r) r$n_obs, integer(1)),
        intercept = vapply(win_rows, function(r) r$intercept, numeric(1)),
        r2 = vapply(win_rows, function(r) r$r2, numeric(1)),
        check.names = FALSE
      )
      for (j in seq_along(display_names)) {
        rolling_beta[[display_names[j]]] <- vapply(
          win_rows, function(r) r$beta[j], numeric(1)
        )
      }
    }
  }

  list(
    intercept = beta0,
    regions = regions,
    contributions = contributions,
    alpha = as.numeric(chosen_alpha),
    r2 = as.numeric(r2),
    rmse = as.numeric(rmse),
    n_obs = as.integer(n),
    rolling_beta = rolling_beta
  )
}

#' Cluster back-trajectories with TSV elbow selection
#'
#' Resamples back-trajectories onto a common age grid in local tangent-plane
#' kilometres about the median receptor, rotates longitudes smoothly across
#' the dateline and clusters them hierarchically: Ward's method on
#' tangent-plane coordinates (\code{metric = "euclidean"}) or average linkage
#' on Sirois-Bottenheim mean directional angles (\code{metric = "angle"}).
#' The number of clusters is chosen by the total spatial variance (TSV) elbow,
#' unless \code{n_clusters} is given, and clusters are numbered \code{1..K}
#' in descending order of frequency.
#'
#' @param endpoints A data.frame of trajectory endpoints, one row per
#'   endpoint (see \code{\link{nm_gridded_receptor_model}}).
#' @param n_clusters Integer or \code{NULL}. Fixed number of clusters;
#'   \code{NULL} selects the TSV elbow.
#' @param max_clusters Integer. Maximum number of clusters explored for the
#'   elbow. Default 8.
#' @param n_points Integer or \code{NULL}. Points per resampled trajectory;
#'   \code{NULL} uses \code{max(3, min(endpoints per trajectory))}.
#' @param z_scale Numeric. Weight of the height term (in kilometres) added
#'   to the clustering coordinates; 0 (default) clusters horizontally.
#' @param metric Character. \code{"euclidean"} (default) or \code{"angle"}.
#' @param series Optional target series (as in
#'   \code{\link{nm_gridded_receptor_model}}) used to summarise each
#'   cluster's target values.
#' @param value_col Character or \code{NULL}. Value column of \code{series}.
#' @param date_col Character. Name of the time column in \code{series}.
#'   Default \code{"date"}.
#' @param tolerance Numeric seconds (or a difftime / duration string) for
#'   matching receptor timestamps to \code{series}. Default 0.
#' @param min_hours Numeric or \code{NULL}. Drop trajectories whose backward
#'   span is shorter than this. Default \code{NULL}.
#'
#' @return A named list with \code{labels} (data.frame \code{date},
#'   \code{traj_cluster}: the dominant cluster per receptor date, ties going
#'   to the smallest cluster id), \code{centroids} (data.frame
#'   \code{cluster}, \code{age_h}, \code{lat}, \code{lon}, \code{height},
#'   \code{n_trajectories}, \code{freq}), \code{summary} (data.frame
#'   \code{cluster}, \code{n_trajectories}, \code{freq},
#'   \code{mean_dist_km}, \code{mean_inflow_deg}, \code{mean_height_m},
#'   plus \code{target_mean}, \code{target_median} and \code{target_p90}
#'   when \code{series} is supplied), \code{tsv} (data.frame \code{k},
#'   \code{tsv}, \code{pct_change}) and \code{n_clusters}.
#' @export
nm_cluster_trajectories <- function(endpoints, n_clusters = NULL,
                                    max_clusters = 8, n_points = NULL,
                                    z_scale = 0, metric = "euclidean",
                                    series = NULL, value_col = NULL,
                                    date_col = "date", tolerance = 0,
                                    min_hours = NULL) {
  metric <- as.character(metric)[1]
  if (!metric %in% c("euclidean", "angle")) {
    stop(sprintf("metric must be 'euclidean' or 'angle', got '%s'", metric),
         call. = FALSE)
  }
  z_scale <- as.numeric(z_scale)[1]
  if (is.na(z_scale) || z_scale < 0) {
    stop(sprintf("z_scale must be non-negative, got %s", format(z_scale)),
         call. = FALSE)
  }
  if (!is.null(n_clusters) && as.integer(n_clusters)[1] < 2L) {
    stop(sprintf("n_clusters must be >= 2, got %s", format(n_clusters)),
         call. = FALSE)
  }

  ep <- .nm_endpoint_frame(endpoints)
  keys <- .nm_key_strings(ep[["_t"]], ep$start_height, ep$traj_id)
  key_ord <- order(as.numeric(ep[["_t"]]), ep$start_height, ep$traj_id)
  levels_ord <- unique(keys[key_ord])
  rows_by_group <- split(seq_len(nrow(ep)), factor(keys, levels = levels_ord))

  trajs <- list()
  rec_num <- numeric(0)
  spans <- numeric(0)
  counts <- integer(0)
  for (rows in rows_by_group) {
    grp <- ep[rows, , drop = FALSE]
    # Receptor first: age_h descending (NA ages sort last, as in pandas).
    gs <- grp[order(-.nm_as_numeric(grp$age_h)), , drop = FALSE]
    rownames(gs) <- NULL
    if (nrow(gs) < 2L) next
    ages <- .nm_as_numeric(gs$age_h)
    if (!all(is.finite(ages))) next
    span <- abs(ages[length(ages)] - ages[1])
    if (!is.null(min_hours) && span < as.numeric(min_hours)[1] - 1e-6) next
    trajs[[length(trajs) + 1L]] <- gs
    rec_num <- c(rec_num, as.numeric(grp[["_t"]][1]))
    spans <- c(spans, span)
    counts <- c(counts, nrow(gs))
  }

  n_traj <- length(trajs)
  if (n_traj < 2L) {
    stop(sprintf(
      "Need at least 2 multi-point trajectories to cluster, got %d.", n_traj
    ), call. = FALSE)
  }

  common_span <- min(spans)
  if (common_span <= 0) {
    stop("Trajectories have zero time span.", call. = FALSE)
  }
  m_pts <- if (is.null(n_points)) {
    max(3L, min(counts))
  } else {
    as.integer(n_points)[1]
  }
  age_grid <- seq(0, -common_span, length.out = m_pts)
  abs_grid <- abs(age_grid)

  lat0 <- stats::median(vapply(trajs, function(t) .nm_as_numeric(t$lat[1]), numeric(1)))
  lon0 <- stats::median(vapply(trajs, function(t) .nm_as_numeric(t$lon[1]), numeric(1)))
  cos_lat0 <- max(cos(lat0 * pi / 180), 0.1)

  dx <- matrix(NA_real_, nrow = n_traj, ncol = m_pts)
  dy <- matrix(NA_real_, nrow = n_traj, ncol = m_pts)
  h_grid <- matrix(NA_real_, nrow = n_traj, ncol = m_pts)
  for (i in seq_len(n_traj)) {
    tr <- trajs[[i]]
    abs_a <- abs(.nm_as_numeric(tr$age_h))
    la <- .nm_as_numeric(tr$lat)
    lo_rel <- ((.nm_as_numeric(tr$lon) - lon0 + 180) %% 360) - 180
    lo_unw <- .nm_unwrap_radians(lo_rel * pi / 180) * 180 / pi
    hg <- .nm_as_numeric(tr$height)

    order_a <- order(abs_a)
    la_i <- .nm_interp_clamped(abs_grid, abs_a[order_a], la[order_a])
    lo_i <- .nm_interp_clamped(abs_grid, abs_a[order_a], lo_unw[order_a])
    h_i <- .nm_interp_clamped(abs_grid, abs_a[order_a], hg[order_a])
    dy[i, ] <- (la_i - lat0) * .nm_transport_km_per_deg_lat
    dx[i, ] <- lo_i * .nm_transport_km_per_deg_lat * cos_lat0
    h_grid[i, ] <- h_i
  }

  X <- cbind(dx, dy)
  if (z_scale > 0) {
    dz <- (h_grid - h_grid[, 1]) / 1000 * z_scale
    X <- cbind(X, dz)
  }

  if (metric == "euclidean") {
    hc <- stats::hclust(stats::dist(X), method = "ward.D2")
  } else {
    # Sirois & Bottenheim (1995) angle distance over step vectors from the
    # receptor.
    vx <- dx[, -1, drop = FALSE]
    vy <- dy[, -1, drop = FALSE]
    norms <- sqrt(vx^2 + vy^2)
    dmat <- matrix(0, nrow = n_traj, ncol = n_traj)
    if (n_traj > 1L) {
      for (i in seq_len(n_traj - 1L)) {
        for (j in (i + 1L):n_traj) {
          denom <- norms[i, ] * norms[j, ]
          valid <- !is.na(denom) & denom > 1e-9
          d <- if (any(valid)) {
            cos_t <- (vx[i, valid] * vx[j, valid] + vy[i, valid] * vy[j, valid]) /
              denom[valid]
            cos_t <- pmin(pmax(cos_t, -1), 1)
            mean(acos(cos_t) / pi)
          } else {
            0
          }
          dmat[i, j] <- d
          dmat[j, i] <- d
        }
      }
    }
    hc <- stats::hclust(stats::as.dist(dmat), method = "average")
  }

  k_max_eff <- min(as.integer(max_clusters)[1], n_traj)
  if (!is.null(n_clusters)) {
    k_max_eff <- max(k_max_eff, min(as.integer(n_clusters)[1], n_traj))
  }
  if (k_max_eff < 2L) k_max_eff <- min(2L, n_traj)

  tsv_vals <- numeric(k_max_eff)
  for (k in seq_len(k_max_eff)) {
    raw_lbl <- if (k > 1L) {
      .nm_cut_maxclust(hc, k)
    } else {
      rep(1L, n_traj)
    }
    sse <- 0
    for (cid in unique(raw_lbl)) {
      sub <- X[raw_lbl == cid, , drop = FALSE]
      sse <- sse + sum(sweep(sub, 2, colMeans(sub))^2)
    }
    tsv_vals[k] <- sse
  }
  pct_chg <- rep(NA_real_, length(tsv_vals))
  if (length(tsv_vals) > 1L) {
    prev <- tsv_vals[-length(tsv_vals)]
    cur <- tsv_vals[-1L]
    pct_chg[-1L] <- ifelse(prev > 0, 100 * (prev - cur) / prev, 0)
  }
  tsv <- data.frame(
    k = seq_len(k_max_eff),
    tsv = tsv_vals,
    pct_change = pct_chg
  )

  chosen_k <- if (!is.null(n_clusters)) {
    as.integer(n_clusters)[1]
  } else {
    .nm_auto_tsv_elbow(tsv_vals)
  }
  chosen_k <- max(1L, min(chosen_k, n_traj))

  raw_lbl <- if (chosen_k > 1L) {
    .nm_cut_maxclust(hc, chosen_k)
  } else {
    rep(1L, n_traj)
  }

  # Relabel 1..K by descending cluster size, ties to the smaller raw id.
  ids <- sort(unique(raw_lbl))
  sizes <- vapply(ids, function(id) sum(raw_lbl == id), integer(1))
  order_c <- ids[order(-sizes, ids)]
  remap <- integer(max(ids))
  remap[order_c] <- seq_along(order_c)
  lbl <- as.integer(remap[raw_lbl])

  y_traj <- NULL
  if (!is.null(series)) {
    obs <- .nm_resolve_series(series, value_col = value_col, date_col = date_col)
    y_traj <- .nm_match_timestamps(rec_num, as.numeric(obs$t), obs$y, tolerance)
  }

  offset <- 0L
  cent_cluster <- integer(chosen_k * m_pts)
  cent_age <- numeric(chosen_k * m_pts)
  cent_lat <- numeric(chosen_k * m_pts)
  cent_lon <- numeric(chosen_k * m_pts)
  cent_height <- numeric(chosen_k * m_pts)
  cent_n <- integer(chosen_k * m_pts)
  cent_freq <- numeric(chosen_k * m_pts)

  sum_cluster <- seq_len(chosen_k)
  sum_n <- integer(chosen_k)
  sum_freq <- numeric(chosen_k)
  sum_dist <- numeric(chosen_k)
  sum_bear <- numeric(chosen_k)
  sum_height <- numeric(chosen_k)
  tgt_mean <- tgt_median <- tgt_p90 <- rep(NA_real_, chosen_k)

  for (k_id in seq_len(chosen_k)) {
    sel <- lbl == k_id
    cnt <- sum(sel)
    freq <- cnt / n_traj
    dx_m <- colMeans(dx[sel, , drop = FALSE])
    dy_m <- colMeans(dy[sel, , drop = FALSE])
    h_m <- colMeans(h_grid[sel, , drop = FALSE])
    c_lat <- lat0 + dy_m / .nm_transport_km_per_deg_lat
    c_lon <- ((lon0 + dx_m / (.nm_transport_km_per_deg_lat * cos_lat0) + 180) %%
      360) - 180

    rng <- (offset + 1L):(offset + m_pts)
    cent_cluster[rng] <- k_id
    cent_age[rng] <- age_grid
    cent_lat[rng] <- c_lat
    cent_lon[rng] <- c_lon
    cent_height[rng] <- h_m
    cent_n[rng] <- cnt
    cent_freq[rng] <- freq
    offset <- offset + m_pts

    mean_dist <- sqrt(dx_m[m_pts]^2 + dy_m[m_pts]^2)
    mean_bear <- (atan2(dx_m[m_pts], dy_m[m_pts]) * 180 / pi + 360) %% 360
    sum_n[k_id] <- cnt
    sum_freq[k_id] <- freq
    sum_dist[k_id] <- mean_dist
    sum_bear[k_id] <- mean_bear
    sum_height[k_id] <- mean(h_m)

    if (!is.null(y_traj)) {
      fin_y <- y_traj[sel]
      fin_y <- fin_y[is.finite(fin_y)]
      if (length(fin_y) > 0L) {
        tgt_mean[k_id] <- mean(fin_y)
        tgt_median[k_id] <- stats::median(fin_y)
        tgt_p90[k_id] <- as.numeric(stats::quantile(
          fin_y, probs = 0.9, names = FALSE, type = 7
        ))
      }
    }
  }

  centroids <- data.frame(
    cluster = cent_cluster,
    age_h = cent_age,
    lat = cent_lat,
    lon = cent_lon,
    height = cent_height,
    n_trajectories = cent_n,
    freq = cent_freq
  )
  summary <- data.frame(
    cluster = sum_cluster,
    n_trajectories = sum_n,
    freq = sum_freq,
    mean_dist_km = sum_dist,
    mean_inflow_deg = sum_bear,
    mean_height_m = sum_height
  )
  if (!is.null(y_traj)) {
    summary[["target_mean"]] <- tgt_mean
    summary[["target_median"]] <- tgt_median
    summary[["target_p90"]] <- tgt_p90
  }

  # Dominant cluster per receptor date; multi-height runs collapse to one row.
  dates_num <- sort(unique(rec_num))
  mode_lbl <- vapply(dates_num, function(d) {
    v <- lbl[rec_num == d]
    tb <- tabulate(v)
    as.integer(which(tb == max(tb))[1])
  }, integer(1))
  labels <- data.frame(
    date = .POSIXct(dates_num, tz = "UTC"),
    traj_cluster = mode_lbl
  )

  list(
    labels = labels,
    centroids = centroids,
    summary = summary,
    tsv = tsv,
    n_clusters = as.integer(chosen_k)
  )
}

# Trajectory groups (rows of one receptor time x start height x trajectory id)
# in first-appearance order, the order a pandas groupby(sort = FALSE) gives.
.nm_trajectory_groups <- function(ep) {
  keys <- .nm_key_strings(ep[["_t"]], ep$start_height, ep$traj_id)
  u <- unique(keys)
  idx <- match(keys, u)
  lapply(seq_along(u), function(k) which(idx == k))
}

#' Screen Donor Units for Air-Mass Transport Spillover
#'
#' \code{mode = "donor_back"}: \code{endpoints} holds back-trajectories
#' arriving at each donor site (identified by \code{site_col}); flags a donor
#' whose incoming air frequently passed inside the boundary layer within
#' \code{radius_km} of the treated site (downwind spillover, a SUTVA
#' violation). \code{mode = "treated_back"}: \code{endpoints} holds
#' back-trajectories arriving at the treated site; flags a donor whose
#' coordinates frequently lie inside the treated site's upwind, BLH-coupled
#' fetch (shared regional transport).
#'
#' Exposure uses \code{\link{nm_trajectory_endpoint_weights}}: each endpoint
#' is weighted by its residence time and BLH coupling (with the receptor
#' endpoint itself zeroed), and a trajectory counts as a hit when any of its
#' weighted endpoints lies within \code{radius_km}.
#'
#' @param endpoints Trajectory endpoints (as \code{\link{nm_read_trajectory_endpoints}}
#'   returns them, or any frame with \code{receptor_date}, \code{age_h},
#'   \code{lat}, \code{lon}, \code{height}).
#' @param treated_lat,treated_lon The treated site's coordinates.
#' @param donors A data.frame of donor units with \code{unit_col},
#'   \code{lat_col} and \code{lon_col}.
#' @param mode \code{"donor_back"} (the default) or \code{"treated_back"}.
#' @param unit_col,lat_col,lon_col Column names in \code{donors}.
#' @param site_col The endpoints' site column, used by \code{"donor_back"}.
#' @param radius_km The spillover radius (km).
#' @param blh_coupled,blh_factor,min_blh_m,fallback_height_m Forwarded to
#'   \code{\link{nm_trajectory_endpoint_weights}}.
#' @param max_exposure_frac A donor is flagged when the fraction of its
#'   trajectories hitting the treated site's fetch exceeds this. Default 0.10.
#'
#' @return A data.frame with \code{unit}, \code{n_trajectories},
#'   \code{hit_frac}, \code{mean_footprint}, \code{role} and \code{flagged},
#'   largest exposure first. A donor with no trajectories has
#'   \code{n_trajectories = 0} and missing fractions.
#' @seealso \code{\link{nm_screen_donors}}, which combines this with the
#'   distance/sector screen.
#' @export
nm_screen_donor_transport <- function(endpoints, treated_lat, treated_lon, donors,
                                      mode = "donor_back", unit_col = "unit",
                                      lat_col = "lat", lon_col = "lon",
                                      site_col = "site", radius_km = 50.0,
                                      blh_coupled = TRUE, blh_factor = 1.0,
                                      min_blh_m = 100.0, fallback_height_m = 1500.0,
                                      max_exposure_frac = 0.10) {
  if (!mode %in% c("donor_back", "treated_back")) {
    stop(sprintf("mode must be 'donor_back' or 'treated_back', got '%s'", mode), call. = FALSE)
  }
  if (!isTRUE(as.numeric(radius_km) > 0)) {
    stop(sprintf("radius_km must be positive, got %s", format(radius_km)), call. = FALSE)
  }
  if (!isTRUE(as.numeric(max_exposure_frac) >= 0 && as.numeric(max_exposure_frac) <= 1)) {
    stop(sprintf("max_exposure_frac must be in [0, 1], got %s",
      format(max_exposure_frac)), call. = FALSE)
  }
  for (col in c(unit_col, lat_col, lon_col)) {
    if (!col %in% names(donors)) {
      stop(sprintf("`donors` missing required column '%s'.", col), call. = FALSE)
    }
  }

  ep <- .nm_endpoint_frame(endpoints)
  rad <- as.numeric(radius_km)
  max_frac <- as.numeric(max_exposure_frac)
  weight_args <- list(
    blh_coupled = blh_coupled, blh_factor = blh_factor,
    min_blh_m = min_blh_m, fallback_height_m = fallback_height_m,
    exclude_receptor = TRUE
  )
  group_rows <- .nm_trajectory_groups(ep)
  group_hit <- function(rows, at_lat, at_lon) {
    g <- ep[rows, , drop = FALSE]
    w <- do.call(nm_trajectory_endpoint_weights, c(list(traj = g), weight_args))
    d_km <- nm_haversine(at_lat, at_lon,
      .nm_as_numeric(g[[lat_col]]), .nm_as_numeric(g[[lon_col]]))
    ok <- is.finite(d_km) & is.finite(w) & d_km <= rad & w > 0
    sum(w[ok])
  }

  rows <- vector("list", nrow(donors))
  if (identical(mode, "donor_back")) {
    if (!site_col %in% names(ep)) {
      stop(sprintf("mode='donor_back' requires '%s' column in `endpoints`.", site_col),
        call. = FALSE)
    }
    site <- as.character(ep[[site_col]])
    for (i in seq_len(nrow(donors))) {
      unit <- as.character(donors[[unit_col]][i])
      sub_rows <- which(!is.na(site) & site == unit)
      if (length(sub_rows) == 0L) {
        rows[[i]] <- data.frame(
          unit = unit, n_trajectories = 0L, hit_frac = NA_real_,
          mean_footprint = NA_real_, role = "downwind_spillover", flagged = FALSE,
          stringsAsFactors = FALSE
        )
        next
      }
      sub_groups <- .nm_trajectory_groups(ep[sub_rows, , drop = FALSE])
      fps <- vapply(sub_groups, function(g) {
        group_hit(sub_rows[g], as.numeric(treated_lat), as.numeric(treated_lon))
      }, numeric(1))
      hits <- sum(fps > 0)
      frac <- hits / length(fps)
      rows[[i]] <- data.frame(
        unit = unit, n_trajectories = length(fps), hit_frac = frac,
        mean_footprint = mean(fps), role = "downwind_spillover",
        flagged = frac > max_frac, stringsAsFactors = FALSE
      )
    }
  } else {
    traj_data <- lapply(group_rows, function(g) {
      gg <- ep[g, , drop = FALSE]
      w <- do.call(nm_trajectory_endpoint_weights, c(list(traj = gg), weight_args))
      list(
        lat = .nm_as_numeric(gg[[lat_col]]),
        lon = .nm_as_numeric(gg[[lon_col]]),
        w = w
      )
    })
    n_t <- length(traj_data)
    for (i in seq_len(nrow(donors))) {
      unit <- as.character(donors[[unit_col]][i])
      dlat <- as.numeric(donors[[lat_col]][i])
      dlon <- as.numeric(donors[[lon_col]][i])
      fps <- vapply(traj_data, function(g) {
        d_km <- nm_haversine(dlat, dlon, g$lat, g$lon)
        ok <- is.finite(d_km) & is.finite(g$w) & d_km <= rad & g$w > 0
        sum(g$w[ok])
      }, numeric(1))
      hits <- sum(fps > 0)
      frac <- if (n_t > 0L) hits / n_t else NA_real_
      rows[[i]] <- data.frame(
        unit = unit, n_trajectories = n_t, hit_frac = frac,
        mean_footprint = if (length(fps) > 0L) mean(fps) else NA_real_,
        role = "upwind_coupled",
        flagged = n_t > 0L && isTRUE(frac > max_frac), stringsAsFactors = FALSE
      )
    }
  }

  out <- do.call(rbind, rows)
  if (is.null(out)) {
    return(data.frame(
      unit = character(0), n_trajectories = integer(0), hit_frac = numeric(0),
      mean_footprint = numeric(0), role = character(0), flagged = logical(0),
      stringsAsFactors = FALSE
    ))
  }
  out <- out[order(-out$hit_frac, -out$mean_footprint, na.last = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}
