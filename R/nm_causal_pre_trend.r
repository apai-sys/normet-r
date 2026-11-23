# Pre-Trend Diagnostics for Synthetic Control Fits
#
# Ported from Python normet causal/prediagnostics.py
# Provides:
#   nm_pre_trend_test - whether the pre-period was parallel (OLS slope + RMSPE drift)

NULL

# A number in the verdict's format: `digits` significant digits, "nan" and
# "inf" where R would print NA and Inf (the verdict strings mirror normet-py's).
.nm_pt_g <- function(x, digits) {
  if (length(x) != 1L || is.na(x)) return("nan")
  s <- sprintf(paste0("%.", digits, "g"), x)
  if (is.infinite(x)) s <- tolower(s)
  s
}

# An all-NaN result with the `insufficient` verdict, for a pre-period too
# short to support a slope test.
.nm_pre_trend_insufficient <- function(n, min_periods, se_type = "ols") {
  structure(list(
    slope = NA_real_,
    p_slope = NA_real_,
    rmpe_drift = NA_real_,
    n_periods = as.integer(n),
    verdict = sprintf(
      "insufficient: %d pre-period point%s, %d are needed for a trend test",
      as.integer(n), if (n != 1) "s" else "", as.integer(min_periods)
    ),
    se_slope = NA_real_,
    se_type = se_type,
    hac_lags = 0L
  ), class = "nm_pre_trend")
}

# Newey-West (1994) automatic plug-in lag truncation: floor(4*(n/100)^(2/9)).
.nm_default_hac_lags <- function(n) {
  n <- as.integer(n)
  if (n <= 2L) return(0L)
  min(max(0L, n - 2L), as.integer(floor(4 * (n / 100)^(2 / 9))))
}

# Newey-West (1987) Bartlett-kernel HAC standard error of the sample mean,
# with the n/(n-1) finite-sample correction that statsmodels' OLS HAC (on an
# intercept-only regression) applies. Returns the SE and the lag count used.
.nm_newey_west_se_mean <- function(x, maxlags = NULL) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 2L) return(list(se = NA_real_, lags = 0L))
  lags <- if (is.null(maxlags)) .nm_default_hac_lags(n) else max(0L, min(as.integer(maxlags), n - 2L))
  u <- x - mean(x)
  meat <- sum(u * u)
  if (lags > 0L) {
    for (lag in seq_len(lags)) {
      w <- 1 - lag / (lags + 1)
      meat <- meat + 2 * w * sum(u[(lag + 1L):n] * u[seq_len(n - lag)])
    }
  }
  var_mean <- (n / (n - 1)) * max(meat, 0) / (n * n)
  list(se = sqrt(var_mean), lags = as.integer(lags))
}

# OLS slope of e on the period index with a Newey-West HAC standard error.
# The centered regressors are orthogonal, so the slope variance depends only
# on the score (t - mean(t)) * resid and needs no matrix inverse.
.nm_newey_west_se_slope <- function(e, maxlags = NULL) {
  e <- as.numeric(e)
  n <- length(e)
  if (n < 3L) return(list(slope = NA_real_, se = NA_real_, lags = 0L))
  t_idx <- seq_len(n) - 1
  t_mean <- 0.5 * (n - 1)
  t_c <- t_idx - t_mean
  s_tt <- sum(t_c * t_c)
  if (s_tt <= 0) return(list(slope = NA_real_, se = NA_real_, lags = 0L))
  e_mean <- mean(e)
  slope <- sum(t_c * (e - e_mean)) / s_tt
  resid <- e - (e_mean - slope * t_mean + slope * t_idx)
  lags <- if (is.null(maxlags)) .nm_default_hac_lags(n) else max(0L, min(as.integer(maxlags), n - 2L))
  score <- t_c * resid
  meat <- sum(score * score)
  if (lags > 0L) {
    for (lag in seq_len(lags)) {
      w <- 1 - lag / (lags + 1)
      meat <- meat + 2 * w * sum(score[(lag + 1L):n] * score[seq_len(n - lag)])
    }
  }
  var_slope <- (n / (n - 2)) * max(meat, 0) / (s_tt * s_tt)
  list(slope = as.numeric(slope), se = as.numeric(sqrt(var_slope)), lags = as.integer(lags))
}

# RMSPE of the final third of e divided by that of the first two thirds.
.nm_pt_drift <- function(e) {
  n <- length(e)
  third <- n %/% 3
  if (third < 1L) return(NA_real_)
  early <- sqrt(mean(e[seq_len(n - third)]^2))
  late <- sqrt(mean(e[(n - third + 1):n]^2))
  if (early <= 0) return(if (late > 0) Inf else NA_real_)
  late / early
}

#' Pre-Trend Test for a Synthetic-Control Fit
#'
#' The first question a reviewer asks of an SCM is whether the pre-period was
#' parallel: the identification argument rests on the synthetic unit tracking
#' the treated unit *before* the intervention, so a pre-period residual that
#' drifts away from zero is a parallel-trends violation wearing a good
#' pre-RMSE costume. `nm_scm_diagnostics()` reports how close the fit is on
#' average in the pre-period, but not whether the fit is *getting* closer or
#' further as the intervention approaches, which is what a violation about to
#' happen looks like.
#'
#' This test answers it with two complementary numbers on the pre-period
#' residuals `e_t = observed_t - synthetic_t`: the OLS slope of `e_t` against
#' the period index with its classical two-sided t-test, and `rmpe_drift`, the
#' RMSPE of the final third of the pre-period divided by that of the first two
#' thirds (the raw-residual quantity Abadie's post/pre RMSPE ratio is built
#' from). One means a stable fit; above one the residuals grow toward the
#' cutoff. The two catch different failure modes: a slow linear drift has a
#' significant slope but a mild drift ratio (the fit absorbs much of a
#' monotone ramp's level), while a late breakdown has a drift ratio that says
#' so while the slope stays quiet.
#'
#' The t-test is the classical OLS one (it assumes the residuals are
#' independent); pre-period SCM residuals at daily-or-slower frequency are
#' usually close enough to that, and a violation that is *systematic* - which
#' is what the test hunts for - shows up in the drift ratio as well, which
#' makes no independence assumption at all.
#'
#' @param scm_result List or data.frame. Output of \code{nm_scm} or any other
#'        fit in \code{\link{nm_scm_diagnostics}}'s family - anything with a
#'        \code{synthetic} data.frame carrying \code{observed} and
#'        \code{synthetic} columns (or that data.frame directly).
#' @param cutoff_date Character or Date. Treatment cutoff; periods at or
#'        after it are excluded.
#' @param alpha Numeric. Significance level for the slope test in the
#'        verdict. Default 0.05.
#' @param min_periods Integer. Fewer finite pre-period points than this
#'        cannot support the test; the result is then all-missing with an
#'        \code{insufficient} verdict rather than a p-value computed from two
#'        degrees of freedom. Default 5.
#' @param se_type Character. \code{"ols"} (default) uses the classical i.i.d.
#'        OLS standard error, preserving the p-values and verdicts of existing
#'        callers such as \code{\link{nm_scm_diagnostics}}; \code{"hac"} opts
#'        into Newey-West (1987) Bartlett-kernel HAC standard errors, which
#'        avoid inflated false positives when air-quality residuals are
#'        serially correlated.
#' @param maxlags Integer. HAC truncation lag count; defaults to the
#'        Newey-West (1994) rule \code{floor(4 * (n / 100)^(2 / 9))}.
#'
#' @return A list of class \code{nm_pre_trend} with \code{slope} (the OLS
#'         slope of the pre-period residuals, in outcome units per period),
#'         \code{p_slope} (its two-sided t-test p-value), \code{rmpe_drift},
#'         \code{n_periods}, \code{verdict}, \code{se_slope}, \code{se_type}
#'         and \code{hac_lags}. \code{verdict} is a traffic light with its
#'         numbers: \code{fail} when the slope is significant at the 1\%
#'         level - a pre-period that is trending is not parallel, whatever
#'         the drift ratio says; \code{caution} when the slope is significant
#'         at \code{alpha} but not at 1\%, or when the drift ratio exceeds
#'         1.25 (the fit deteriorates toward the cutoff without a resolvable
#'         trend); \code{ok} otherwise. A pre-period too short for the test
#'         gives \code{insufficient}.
#' @seealso \code{\link{nm_scm_diagnostics}}, which carries this result under
#'          \code{pre_trend}.
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 60)
#' syn <- data.frame(
#'   date = dates,
#'   observed = sin(seq_len(60) / 7) + rnorm(60, sd = 0.05),
#'   synthetic = sin(seq_len(60) / 7)
#' )
#' nm_pre_trend_test(syn, "2023-03-01")
#' @export
nm_pre_trend_test <- function(scm_result, cutoff_date, alpha = 0.05, min_periods = 5L,
                               se_type = "ols", maxlags = NULL) {
  se_mode <- tolower(if (is.null(se_type)) "ols" else as.character(se_type)[1])
  if (!se_mode %in% c("hac", "ols")) {
    stop(sprintf("se_type must be 'hac' or 'ols', got '%s'", se_type), call. = FALSE)
  }
  if (is.data.frame(scm_result)) {
    synth <- scm_result
  } else if (is.list(scm_result) && "synthetic" %in% names(scm_result)) {
    synth <- scm_result[["synthetic"]]
  } else {
    stop("`scm_result` must be a data.frame or a list with a 'synthetic' key.", call. = FALSE)
  }
  if (!is.data.frame(synth)) {
    stop("The 'synthetic' entry must be a data.frame.", call. = FALSE)
  }
  for (col in c("observed", "synthetic")) {
    if (!col %in% colnames(synth)) {
      stop(sprintf("Column '%s' missing from the synthetic-control result.", col), call. = FALSE)
    }
  }
  if (!"date" %in% colnames(synth)) {
    stop("Column 'date' missing from the synthetic-control result.", call. = FALSE)
  }

  cutoff_ts <- as.Date(cutoff_date)
  pre <- synth[synth$date < cutoff_ts, , drop = FALSE]
  if (nrow(pre) == 0L) return(.nm_pre_trend_insufficient(0, min_periods, se_mode))

  obs <- suppressWarnings(as.numeric(pre$observed))
  syn <- suppressWarnings(as.numeric(pre$synthetic))
  keep <- is.finite(obs) & is.finite(syn)
  e <- obs[keep] - syn[keep]
  n <- length(e)
  if (n < max(min_periods, 3L)) return(.nm_pre_trend_insufficient(n, min_periods, se_mode))

  dof <- n - 2L
  if (se_mode == "hac") {
    fit <- .nm_newey_west_se_slope(e, maxlags = maxlags)
    slope <- fit$slope
    se_slope <- fit$se
    lags_used <- fit$lags
  } else {
    # OLS of e on the period index; the classical two-sided t-test, which is
    # what lm()'s summary reports (normet-py computes it with scipy).
    lags_used <- 0L
    t_idx <- seq_len(n) - 1
    x <- cbind(1, t_idx)
    xtx_inv <- solve(crossprod(x))
    beta <- as.vector(xtx_inv %*% crossprod(x, e))
    resid <- e - as.vector(x %*% beta)
    s2 <- sum(resid^2) / dof
    se_slope <- sqrt(max(s2, 0) * xtx_inv[2, 2])
    slope <- beta[2]
  }
  if (is.finite(se_slope) && se_slope > 0) {
    p <- 2 * stats::pt(abs(slope / se_slope), df = dof, lower.tail = FALSE)
  } else if (is.finite(slope) && se_slope == 0) {
    p <- if (abs(slope) > 0) 0 else 1
  } else {
    p <- NA_real_
  }
  drift <- .nm_pt_drift(e)

  if (!is.finite(p) || !is.finite(drift)) {
    verdict <- sprintf("indeterminate: the test could not be computed (p=%s, drift=%s)",
                       .nm_pt_g(p, 3), .nm_pt_g(drift, 3))
  } else if (p < 0.01) {
    verdict <- sprintf("fail: significant pre-trend (p=%s, drift=%s) -- the pre-period was not parallel",
                       .nm_pt_g(p, 3), .nm_pt_g(drift, 2))
  } else if (p < alpha) {
    verdict <- sprintf("caution: borderline pre-trend (p=%s, drift=%s)",
                       .nm_pt_g(p, 3), .nm_pt_g(drift, 2))
  } else if (drift > 1.25) {
    verdict <- sprintf("caution: the pre-period fit deteriorates toward the cutoff (p=%s, drift=%s)",
                       .nm_pt_g(p, 3), .nm_pt_g(drift, 2))
  } else {
    verdict <- sprintf("ok: no significant pre-trend (p=%s, drift=%s)",
                       .nm_pt_g(p, 3), .nm_pt_g(drift, 2))
  }

  structure(list(
    slope = slope,
    p_slope = p,
    rmpe_drift = drift,
    n_periods = as.integer(n),
    verdict = verdict,
    se_slope = as.numeric(se_slope),
    se_type = se_mode,
    hac_lags = as.integer(lags_used)
  ), class = "nm_pre_trend")
}

#' A one-line reading of the pre-trend test.
#' @param x The result of \code{\link{nm_pre_trend_test}}.
#' @param ... Unused.
#' @export
print.nm_pre_trend <- function(x, ...) {
  cat(sprintf(
    "pre-trend on %d pre-period points: slope %s, p %s, drift %s | %s\n",
    x$n_periods, .nm_pt_g(x$slope, 3), .nm_pt_g(x$p_slope, 3),
    .nm_pt_g(x$rmpe_drift, 2), x$verdict
  ))
  invisible(x)
}

# Imbens-Manski (2004) critical value: the c solving
#   Phi(c + 2*hw/se) - Phi(-c) == 1 - alpha,
# with z_one = Phi^-1(1-alpha) and z_two = Phi^-1(1-alpha/2) as its bounds.
.nm_imbens_manski_cv <- function(half_width, se, alpha) {
  z_one <- stats::qnorm(1 - alpha)
  z_two <- stats::qnorm(1 - 0.5 * alpha)
  if (!is.finite(se) || se <= 0 || half_width <= 0) return(z_two)
  delta <- 2 * half_width / se
  if (delta > 38) return(z_one)
  fn <- function(c) stats::pnorm(c + delta) - stats::pnorm(-c) - (1 - alpha)
  if (fn(z_one) >= 0) return(z_one)
  if (fn(z_two) <= 0) return(z_two)
  as.numeric(stats::uniroot(fn, c(z_one, z_two), tol = 1e-12)$root)
}

#' Rambachan-Roth Honest-DiD Sensitivity Bounds
#'
#' Asks how much a parallel-trends violation the estimate could tolerate
#' before it becomes statistically indistinguishable from zero. Post-period
#' residual departures `delta` are restricted by a sensitivity parameter
#' `M >= 0`; for each `M` the identified set for the ATT is reported along
#' with an Imbens-Manski (2004) uniform confidence interval, which is wider
#' than a pointwise one because it holds over the whole set. The breakdown
#' value is the smallest `M` at which zero enters the interval (and,
#' separately, the identified set); a larger breakdown means the conclusion
#' is more robust to a violation.
#'
#' The restrictions follow Rambachan and Roth (2023):
#' \itemize{
#'   \item \code{"relative_magnitude"}: post-period first differences of
#'         the bias are bounded by `M` times the largest absolute
#'         pre-period first difference of the residual.
#'   \item \code{"level_magnitude"}: post-period level biases are bounded
#'         by `M` times the largest absolute pre-period residual.
#'   \item \code{"smoothness"}: second differences of the bias are bounded
#'         by `M`, anchored around the extrapolation of the pre-period
#'         residual slope.
#' }
#'
#' The ATT's standard error is the Newey-West (1987) HAC standard error of
#' the mean post-period residual (the autocorrelation-robust choice for
#' daily air-quality series); for two post-period points the sample standard
#' error of their mean is used, and for one the pre-period residual
#' standard deviation.
#'
#' @param scm_result List or data.frame. A synthetic-control fit with a
#'        \code{synthetic} data.frame (or that data.frame directly).
#' @param cutoff_date Character or Date. Treatment cutoff.
#' @param method The restriction class; see Details. Default
#'        \code{"relative_magnitude"}.
#' @param m_grid Optional numeric vector of `M` values. Defaults depend on
#'        \code{method}.
#' @param ci_level Confidence level for the robust intervals. Default 0.95.
#' @param se Optional numeric override of the ATT's standard error.
#' @param maxlags Optional HAC truncation lag count when estimating
#'        \code{se}.
#' @param horizon Optional integer; restrict post-period evaluation to the
#'        first \code{horizon} post dates.
#'
#' @return A list of class \code{nm_honest_did_result} with the sensitivity
#'         \code{table} (columns \code{M}, \code{id_low}, \code{id_high},
#'         \code{ci_low}, \code{ci_high}, \code{contains_zero_id},
#'         \code{contains_zero_ci}), \code{att}, \code{se}, \code{method},
#'         \code{ci_level}, \code{breakdown_m} (zero enters the robust CI),
#'         \code{breakdown_m_id} (zero enters the identified set),
#'         \code{reference_scale}, \code{pre_slope}, \code{n_pre} and
#'         \code{n_post}.
#' @references Rambachan, A. and Roth, J. (2023). A more credible approach
#'   to parallel trends. \emph{Review of Economic Studies}, 90(5),
#'   2555-2591. Imbens, G. W. and Manski, C. F. (2004). Confidence
#'   intervals for partially identified parameters. \emph{Econometrica},
#'   72(6), 1845-1857.
#' @seealso \code{\link{nm_pre_trend_test}}.
#' @examples
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 80)
#' syn <- data.frame(
#'   date = dates,
#'   observed = c(rep(0, 50), rep(2, 30)) + rnorm(80, sd = 0.2),
#'   synthetic = rnorm(80, sd = 0.2)
#' )
#' nm_honest_did_bounds(syn, "2023-02-20")
#' @export
nm_honest_did_bounds <- function(scm_result, cutoff_date,
                                 method = "relative_magnitude", m_grid = NULL,
                                 ci_level = 0.95, se = NULL, maxlags = NULL,
                                 horizon = NULL) {
  method_eff <- tolower(if (is.null(method)) "relative_magnitude" else as.character(method)[1])
  if (!method_eff %in% c("relative_magnitude", "level_magnitude", "smoothness")) {
    stop(sprintf(paste0("method must be 'relative_magnitude', 'level_magnitude', or ",
                        "'smoothness', got '%s'"), method), call. = FALSE)
  }
  ci_level <- as.numeric(ci_level)
  if (!(ci_level > 0 && ci_level < 1)) {
    stop(sprintf("ci_level must be in (0, 1), got %s", format(ci_level)), call. = FALSE)
  }

  if (is.data.frame(scm_result)) {
    synth <- scm_result
  } else if (is.list(scm_result) && "synthetic" %in% names(scm_result)) {
    synth <- scm_result[["synthetic"]]
  } else {
    stop("`scm_result` must be a data.frame or a list with a 'synthetic' key.", call. = FALSE)
  }
  if (!is.data.frame(synth)) {
    stop("The 'synthetic' entry must be a data.frame.", call. = FALSE)
  }
  for (col in c("observed", "synthetic")) {
    if (!col %in% colnames(synth)) {
      stop(sprintf("Column '%s' missing from the synthetic-control result.", col), call. = FALSE)
    }
  }
  if (!"date" %in% colnames(synth)) {
    stop("Column 'date' missing from the synthetic-control result.", call. = FALSE)
  }

  cutoff_ts <- as.Date(cutoff_date)
  pre <- synth[synth$date < cutoff_ts, , drop = FALSE]
  post <- synth[synth$date >= cutoff_ts, , drop = FALSE]
  if (!is.null(horizon)) {
    horizon <- as.integer(horizon)
    if (is.na(horizon) || horizon < 1L) {
      stop(sprintf("horizon must be >= 1, got %s", format(horizon)), call. = FALSE)
    }
    post <- post[seq_len(min(nrow(post), horizon)), , drop = FALSE]
  }

  e_pre <- as.numeric(pre$observed) - as.numeric(pre$synthetic)
  e_pre <- e_pre[is.finite(e_pre)]
  e_post <- as.numeric(post$observed) - as.numeric(post$synthetic)
  e_post <- e_post[is.finite(e_post)]
  n_pre <- length(e_pre)
  n_post <- length(e_post)
  if (n_pre < 3L) {
    stop(sprintf("Need at least 3 finite pre-period residuals, got %d.", n_pre), call. = FALSE)
  }
  if (n_post < 1L) {
    stop("No finite post-period observations.", call. = FALSE)
  }

  att <- mean(e_post)
  if (is.null(se)) {
    if (n_post >= 3L) {
      se_eff <- .nm_newey_west_se_mean(e_post, maxlags = maxlags)$se
    } else if (n_post == 2L) {
      se_eff <- stats::sd(e_post) / sqrt(2)
    } else {
      se_eff <- stats::sd(e_pre)
    }
  } else {
    se_eff <- as.numeric(se)
  }
  if (!is.finite(se_eff) || se_eff < 0) se_eff <- 0

  pre_slope <- 0
  bias_center <- 0
  if (method_eff == "relative_magnitude") {
    ref <- max(abs(diff(e_pre)))
    hw_per_m <- 0.5 * (n_post + 1) * ref
    default_grid <- c(0, 0.25, 0.5, 1, 1.5, 2)
  } else if (method_eff == "level_magnitude") {
    ref <- max(abs(e_pre))
    hw_per_m <- ref
    default_grid <- c(0, 0.25, 0.5, 1, 1.5, 2)
  } else {
    t_pre <- seq_len(n_pre) - 1
    t_c <- t_pre - mean(t_pre)
    s_tt <- sum(t_c * t_c)
    pre_slope <- if (s_tt > 0) sum(t_c * (e_pre - mean(e_pre))) / s_tt else 0
    bias_center <- 0.5 * (n_post + 1) * pre_slope
    hw_per_m <- (n_post + 1) * (n_post + 2) / 6
    if (n_pre >= 4L) {
      ref <- stats::sd(diff(e_pre, differences = 2L))
    } else {
      diffs1 <- diff(e_pre)
      ref <- if (length(diffs1) >= 2L) stats::sd(diffs1) else {
        if (length(diffs1) == 1L) 0 else NaN
      }
    }
    if (is.finite(ref) && ref > 0) {
      default_grid <- c(0, 0.1 * ref, 0.25 * ref, 0.5 * ref, 1 * ref, 2 * ref)
    } else {
      default_grid <- c(0, 0.01, 0.05, 0.1, 0.25, 0.5)
    }
  }

  grid_arr <- if (is.null(m_grid)) default_grid else as.numeric(m_grid)
  if (any(!is.finite(grid_arr)) || any(grid_arr < 0)) {
    stop("All values in m_grid must be finite and non-negative.", call. = FALSE)
  }

  alpha <- 1 - ci_level
  center <- att - bias_center
  rows <- lapply(grid_arr, function(m_val) {
    hw <- m_val * hw_per_m
    id_lo <- center - hw
    id_hi <- center + hw
    c_im <- .nm_imbens_manski_cv(hw, se_eff, alpha)
    ci_lo <- id_lo - c_im * se_eff
    ci_hi <- id_hi + c_im * se_eff
    data.frame(
      M = as.numeric(m_val),
      id_low = as.numeric(id_lo),
      id_high = as.numeric(id_hi),
      ci_low = as.numeric(ci_lo),
      ci_high = as.numeric(ci_hi),
      contains_zero_id = id_lo <= 0 && 0 <= id_hi,
      contains_zero_ci = ci_lo <= 0 && 0 <= ci_hi,
      stringsAsFactors = FALSE
    )
  })
  table <- do.call(rbind, rows)

  # The exact breakdown M at which 0 enters the identified set and the
  # robust confidence interval.
  if (abs(center) == 0) {
    breakdown_id <- 0
  } else if (hw_per_m <= 0) {
    breakdown_id <- Inf
  } else {
    breakdown_id <- abs(center) / hw_per_m
  }
  c0 <- .nm_imbens_manski_cv(0, se_eff, alpha)
  if (abs(center) <= c0 * se_eff) {
    breakdown_ci <- 0
  } else if (hw_per_m <= 0) {
    breakdown_ci <- Inf
  } else {
    margin <- function(m_val) {
      hw <- m_val * hw_per_m
      hw + .nm_imbens_manski_cv(hw, se_eff, alpha) * se_eff - abs(center)
    }
    m_hi <- abs(center) / hw_per_m + 1
    breakdown_ci <- as.numeric(stats::uniroot(margin, c(0, m_hi), tol = 1e-12)$root)
  }

  structure(list(
    table = table,
    att = as.numeric(att),
    se = as.numeric(se_eff),
    method = method_eff,
    ci_level = ci_level,
    breakdown_m = as.numeric(breakdown_ci),
    breakdown_m_id = as.numeric(breakdown_id),
    reference_scale = as.numeric(ref),
    pre_slope = as.numeric(pre_slope),
    n_pre = as.integer(n_pre),
    n_post = as.integer(n_post)
  ), class = "nm_honest_did_result")
}

#' A one-line reading of the honest-DiD bounds.
#' @param x The result of \code{\link{nm_honest_did_bounds}}.
#' @param ... Unused.
#' @export
print.nm_honest_did_result <- function(x, ...) {
  cat(sprintf(
    "honest DiD (%s, %.0f%% CI): ATT %s (SE %s), breakdown M %s for the robust CI, %s for the identified set\n",
    x$method, 100 * x$ci_level, .nm_pt_g(x$att, 4), .nm_pt_g(x$se, 3),
    .nm_pt_g(x$breakdown_m, 3), .nm_pt_g(x$breakdown_m_id, 3)
  ))
  invisible(x)
}
