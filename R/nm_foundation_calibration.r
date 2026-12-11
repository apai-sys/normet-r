# Adaptive Conformal Calibration for Prediction Intervals
#
# Ported from Python normet foundation/calibration.py (AdaptiveConformalCalibrator).
# Implements causal Adaptive Conformal Inference (ACI; Gibbs & Candes 2021) in
# pure base R with zero deep-learning or external package dependencies.

NULL

# Split-conformal half-width multiple at ceiling((n + 1) * nominal).
# Matches _conformal_threshold() in normet-py foundation/calibration.py.
# @noRd
.nm_conformal_threshold <- function(errors, nominal) {
  n <- length(errors)
  if (n == 0L) return(1.0)
  order_idx <- min(max(as.integer(ceiling((n + 1.0) * nominal)), 1L), n)
  sort(abs(errors), method = "radix")[order_idx]
}

#' Causal Adaptive Conformal Calibration of Prediction Intervals
#'
#' Causally calibrates a time-ordered sequence of prediction intervals using
#' Adaptive Conformal Inference (ACI; Gibbs & Candes 2021). At each step
#' \eqn{t}, a finite-sample split-conformal multiplier is computed from a
#' rolling window of past nonconformity scores
#' \eqn{s_i = |y_i - \hat{y}_i| / h_i} (where \eqn{h_i = (\text{upper}_i -
#' \text{lower}_i) / 2}), the interval is rescaled symmetrically around
#' \code{expected}, and the miscoverage target \eqn{\alpha_t} is updated online
#' via \eqn{\alpha_{t+1} = \mathrm{clip}(\alpha_t + \gamma (\alpha - \mathrm{err}_t),
#' \alpha_{\min}, \alpha_{\max})} where \eqn{\mathrm{err}_t = \mathbf{1}\{y_t
#' \notin [L_t^{\mathrm{cal}}, U_t^{\mathrm{cal}}]\}}.
#'
#' Implemented in pure base R with no external dependencies.
#'
#' @param observed Numeric vector of observed outcomes. Non-finite values are
#'        calibrated (when \code{expected} and half-width are valid) without
#'        updating \code{alpha_t} or the score buffer.
#' @param expected Numeric vector of point predictions (interval centres), same
#'        length as \code{observed}.
#' @param lower Numeric vector of raw lower interval bounds, same length as
#'        \code{observed}.
#' @param upper Numeric vector of raw upper interval bounds, same length as
#'        \code{observed}.
#' @param alpha Numeric scalar in \code{(0, 1)}. Target miscoverage rate
#'        (nominal coverage \code{1 - alpha}). Default \code{0.2}.
#' @param gamma Numeric scalar \code{>= 0}. Online learning rate controlling
#'        how quickly \code{alpha_t} reacts to coverage errors. Default
#'        \code{0.05}.
#' @param window Integer scalar \code{>= 1}. Maximum number of most recent
#'        nonconformity scores retained in the causal rolling buffer. Default
#'        \code{336L}.
#' @param alpha_bounds Numeric length-2 vector \code{c(alpha_min, alpha_max)}
#'        satisfying \code{0 < alpha_min < alpha_max < 1} clamping
#'        \code{alpha_t}. Default \code{c(0.01, 0.5)}.
#'
#' @return An S3 object of class \code{"nm_adaptive_conformal_result"} with
#'         elements:
#'         \describe{
#'           \item{lower_cal}{Numeric vector of calibrated lower bounds.}
#'           \item{upper_cal}{Numeric vector of calibrated upper bounds.}
#'           \item{scale}{Numeric vector of causal conformal half-width multipliers.}
#'           \item{alpha_t}{Numeric vector of the online miscoverage level trajectory.}
#'           \item{covered}{Numeric vector (\code{1}, \code{0}, or \code{NA_real_}) indicating whether \code{observed} fell within \code{[lower_cal, upper_cal]}.}
#'           \item{miscoverage}{Numeric vector (\code{1 - covered}: \code{0}, \code{1}, or \code{NA_real_}) indicating miscoverage events.}
#'           \item{running_coverage}{Numeric vector of cumulative empirical coverage over scored steps.}
#'           \item{series}{Data frame combining all per-step trajectories.}
#'           \item{summary}{Named list summarising nominal vs empirical coverage, miscoverage, scored counts, mean scale, and final \code{alpha_t}.}
#'         }
#' @export
nm_adaptive_conformal_calibrate <- function(
  observed,
  expected,
  lower,
  upper,
  alpha = 0.2,
  gamma = 0.05,
  window = 336L,
  alpha_bounds = c(0.01, 0.5)
) {
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) ||
      alpha <= 0.0 || alpha >= 1.0) {
    stop(sprintf("`alpha` must be a finite scalar in (0, 1), got %s.", paste(alpha, collapse = ", ")), call. = FALSE)
  }
  if (!is.numeric(gamma) || length(gamma) != 1L || !is.finite(gamma) || gamma < 0.0) {
    stop(sprintf("`gamma` must be a finite non-negative scalar, got %s.", paste(gamma, collapse = ", ")), call. = FALSE)
  }
  if (!is.numeric(window) || length(window) != 1L || !is.finite(window) || as.integer(window) < 1L) {
    stop(sprintf("`window` must be an integer >= 1, got %s.", paste(window, collapse = ", ")), call. = FALSE)
  }
  if (!is.numeric(alpha_bounds) || length(alpha_bounds) != 2L || any(!is.finite(alpha_bounds)) ||
      !(0.0 < alpha_bounds[1L] && alpha_bounds[1L] < alpha_bounds[2L] && alpha_bounds[2L] < 1.0)) {
    stop(
      sprintf(
        "`alpha_bounds` must be a numeric vector of length 2 satisfying 0 < min < max < 1, got c(%s).",
        paste(alpha_bounds, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  alpha_f <- as.numeric(alpha)
  gamma_f <- as.numeric(gamma)
  win_i <- as.integer(window)
  a_min <- as.numeric(alpha_bounds[1L])
  a_max <- as.numeric(alpha_bounds[2L])

  obs_names <- names(observed)
  obs <- as.numeric(observed)
  exp_v <- as.numeric(expected)
  lo <- as.numeric(lower)
  hi <- as.numeric(upper)

  n <- length(obs)
  if (!(length(exp_v) == n && length(lo) == n && length(hi) == n)) {
    stop("`observed`, `expected`, `lower`, and `upper` must have the same length.", call. = FALSE)
  }

  lower_cal <- rep(NA_real_, n)
  upper_cal <- rep(NA_real_, n)
  scale_arr <- rep(NA_real_, n)
  alpha_arr <- rep(NA_real_, n)
  covered_arr <- rep(NA_real_, n)
  running_cov <- rep(NA_real_, n)

  alpha_t <- alpha_f
  score_buf <- numeric(win_i)
  buf_len <- 0L
  buf_pos <- 0L
  cov_hits <- 0L
  cov_total <- 0L

  for (t in seq_len(n)) {
    alpha_arr[t] <- alpha_t
    half <- 0.5 * (hi[t] - lo[t])
    if (!(is.finite(exp_v[t]) && is.finite(half) && half > 0.0)) {
      next
    }
    scale_t <- if (buf_len > 0L) {
      .nm_conformal_threshold(score_buf[seq_len(buf_len)], 1.0 - alpha_t)
    } else {
      1.0
    }
    lc <- exp_v[t] - scale_t * half
    uc <- exp_v[t] + scale_t * half
    scale_arr[t] <- scale_t
    lower_cal[t] <- lc
    upper_cal[t] <- uc

    if (is.finite(obs[t])) {
      is_cov <- if (lc <= obs[t] && obs[t] <= uc) 1.0 else 0.0
      cov_hits <- cov_hits + as.integer(is_cov)
      cov_total <- cov_total + 1L
      covered_arr[t] <- is_cov
      running_cov[t] <- cov_hits / cov_total

      alpha_next <- alpha_t + gamma_f * (alpha_f - (1.0 - is_cov))
      alpha_t <- min(max(alpha_next, a_min), a_max)

      buf_pos <- (buf_pos %% win_i) + 1L
      score_buf[buf_pos] <- abs(obs[t] - exp_v[t]) / half
      if (buf_len < win_i) {
        buf_len <- buf_len + 1L
      }
    }
  }

  miscoverage_arr <- 1.0 - covered_arr

  series_df <- data.frame(
    lower_cal = lower_cal,
    upper_cal = upper_cal,
    scale = scale_arr,
    alpha_t = alpha_arr,
    covered = covered_arr,
    miscoverage = miscoverage_arr,
    running_coverage = running_cov,
    stringsAsFactors = FALSE
  )
  if (!is.null(obs_names) && length(obs_names) == n && !any(is.na(obs_names)) &&
      all(nzchar(obs_names)) && !anyDuplicated(obs_names)) {
    rownames(series_df) <- obs_names
  }

  emp_cov <- if (cov_total > 0L) cov_hits / cov_total else NA_real_
  emp_miscov <- if (cov_total > 0L) 1.0 - emp_cov else NA_real_
  nominal_cov <- 1.0 - alpha_f
  mean_sc <- if (any(is.finite(scale_arr))) mean(scale_arr[is.finite(scale_arr)]) else NA_real_

  summary_list <- list(
    alpha = alpha_f,
    nominal_coverage = nominal_cov,
    empirical_coverage = emp_cov,
    empirical_miscoverage = emp_miscov,
    coverage_error = if (is.finite(emp_cov)) emp_cov - nominal_cov else NA_real_,
    n_total = as.integer(n),
    n_scored = as.integer(cov_total),
    n_covered = as.integer(cov_hits),
    mean_scale = mean_sc,
    final_alpha = as.numeric(alpha_t),
    gamma = gamma_f,
    window = win_i,
    alpha_bounds = c(a_min, a_max)
  )

  structure(
    list(
      lower_cal = lower_cal,
      upper_cal = upper_cal,
      scale = scale_arr,
      alpha_t = alpha_arr,
      covered = covered_arr,
      miscoverage = miscoverage_arr,
      running_coverage = running_cov,
      series = series_df,
      summary = summary_list
    ),
    class = "nm_adaptive_conformal_result"
  )
}


#' Convert an Adaptive Conformal Calibration Result to a Data Frame
#'
#' @param x An \code{nm_adaptive_conformal_result} object.
#' @param row.names Unused.
#' @param optional Unused.
#' @param ... Ignored.
#' @return A data frame with columns \code{lower_cal}, \code{upper_cal},
#'         \code{scale}, \code{alpha_t}, \code{covered}, \code{miscoverage},
#'         and \code{running_coverage}.
#' @export
as.data.frame.nm_adaptive_conformal_result <- function(x, row.names = NULL, optional = FALSE, ...) {
  x$series
}


#' Summarise an Adaptive Conformal Calibration Result
#'
#' @param object An \code{nm_adaptive_conformal_result} object.
#' @param ... Ignored.
#' @return A one-row data frame summarising nominal vs empirical coverage and
#'         calibration settings.
#' @export
summary.nm_adaptive_conformal_result <- function(object, ...) {
  s <- object$summary
  data.frame(
    n_total = as.integer(s$n_total),
    n_scored = as.integer(s$n_scored),
    n_covered = as.integer(s$n_covered),
    alpha = as.numeric(s$alpha),
    nominal_coverage = as.numeric(s$nominal_coverage),
    empirical_coverage = as.numeric(s$empirical_coverage),
    empirical_miscoverage = as.numeric(s$empirical_miscoverage),
    coverage_error = as.numeric(s$coverage_error),
    mean_scale = as.numeric(s$mean_scale),
    final_alpha = as.numeric(s$final_alpha),
    gamma = as.numeric(s$gamma),
    window = as.integer(s$window),
    alpha_min = as.numeric(s$alpha_bounds[1L]),
    alpha_max = as.numeric(s$alpha_bounds[2L]),
    stringsAsFactors = FALSE
  )
}


#' Print an Adaptive Conformal Calibration Result
#'
#' @param x An \code{nm_adaptive_conformal_result} object.
#' @param ... Ignored.
#' @return Invisibly returns \code{x}.
#' @export
print.nm_adaptive_conformal_result <- function(x, ...) {
  s <- x$summary
  emp_str <- if (is.finite(s$empirical_coverage)) sprintf("%.1f%%", 100.0 * s$empirical_coverage) else "NA"
  sc_str <- if (is.finite(s$mean_scale)) formatC(s$mean_scale, digits = 4L, format = "g") else "NA"
  cat(sprintf(
    "AdaptiveConformalCalibration (n=%d, scored=%d, window=%d, gamma=%g)\n",
    s$n_total, s$n_scored, s$window, s$gamma
  ))
  cat(sprintf(
    "  coverage: empirical=%s vs nominal=%.1f%% | mean_scale=%s, final_alpha=%g\n",
    emp_str, 100.0 * s$nominal_coverage, sc_str, s$final_alpha
  ))
  invisible(x)
}
