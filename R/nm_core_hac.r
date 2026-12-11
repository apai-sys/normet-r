# Shared zero-LAPACK Newey-West / Andrews HAC variance estimators.
#
# Ported from Python normet core/hac.py.

#' Newey-West (1994) automatic plug-in lag truncation: floor(4 * (n / 100)^(2/9)).
#' @noRd
.nm_default_hac_lags <- function(n) {
  n <- as.integer(n)
  if (n <= 2L) return(0L)
  min(max(0L, n - 2L), as.integer(floor(4 * (n / 100)^(2 / 9))))
}

#' Andrews (1991) AR(1) plug-in optimal bandwidth for the Bartlett kernel.
#'
#' S_T = 1.1447 * (alpha(1) * n)^(1/3) with, for one AR(1) series (Andrews 1991,
#' eq. 6.4; matching `sandwich::bwAndrews`),
#' alpha(1) = 4 * rho^2 / ((1 - rho)^2 * (1 + rho)^2). Floored at the
#' Newey-West rule and capped at min(n - 2, max(nw, n %/% 4)).
#' @noRd
.nm_andrews_bartlett_lags <- function(u) {
  n <- length(u)
  if (n <= 3L) return(0L)
  nw <- .nm_default_hac_lags(n)
  u_prev <- u[seq_len(n - 1L)]
  denom <- sum(u_prev * u_prev)
  if (denom <= 0) return(nw)
  rho <- sum(u[2:n] * u_prev) / denom
  rho <- max(-0.97, min(0.97, rho))
  alpha1 <- (4 * rho * rho) / (((1 - rho)^2) * ((1 + rho)^2))
  s_t <- as.integer(floor(1.1447 * (alpha1 * n)^(1 / 3)))
  cap <- min(n - 2L, max(nw, n %/% 4L))
  as.integer(min(cap, max(nw, s_t)))
}

#' Bartlett-kernel long-run variance meat sum and lag count.
#' @noRd
.nm_bartlett_meat <- function(u, maxlags = NULL, bandwidth = "newey_west") {
  n <- length(u)
  if (!is.null(maxlags)) {
    lags <- max(0L, min(as.integer(maxlags), n - 2L))
  } else if (identical(bandwidth, "andrews")) {
    lags <- .nm_andrews_bartlett_lags(u)
  } else if (identical(bandwidth, "newey_west")) {
    lags <- .nm_default_hac_lags(n)
  } else {
    stop(sprintf(
      "Unknown HAC bandwidth '%s'; expected 'newey_west' or 'andrews'.",
      as.character(bandwidth)
    ), call. = FALSE)
  }
  meat <- sum(u * u)
  if (lags > 0L) {
    for (lag in seq_len(lags)) {
      w <- 1 - lag / (lags + 1)
      meat <- meat + 2 * w * sum(u[(lag + 1L):n] * u[seq_len(n - lag)])
    }
  }
  list(meat = max(meat, 0), lags = as.integer(lags))
}

#' Newey-West (1987) HAC standard error of the sample mean
#'
#' Zero-LAPACK Bartlett-kernel HAC standard error of the sample mean with the
#' `n / (n - 1)` finite-sample correction. Supports either the Newey-West (1994)
#' plug-in lag rule or the Andrews (1991) AR(1) optimal Bartlett bandwidth.
#'
#' @param x Numeric vector of observations (non-finite values are dropped).
#' @param maxlags Optional integer lag truncation override. When `NULL`, the
#'   bandwidth rule selected by `bandwidth` is used.
#' @param bandwidth Automatic lag rule when `maxlags` is `NULL`: `"newey_west"`
#'   (default) or `"andrews"`.
#' @return A list with elements `se` (numeric scalar) and `lags` (integer lag count).
#' @export
nm_newey_west_se_mean <- function(x, maxlags = NULL, bandwidth = "newey_west") {
  arr <- as.numeric(x)
  arr <- arr[is.finite(arr)]
  n <- length(arr)
  if (n < 2L) return(list(se = NA_real_, lags = 0L))
  bm <- .nm_bartlett_meat(arr - mean(arr), maxlags = maxlags, bandwidth = bandwidth)
  var_mean <- (n / (n - 1)) * bm$meat / (n * n)
  list(se = as.numeric(sqrt(var_mean)), lags = bm$lags)
}

#' Newey-West (1987) HAC standard error of an OLS time-trend slope
#'
#' Zero-LAPACK OLS slope and Bartlett-kernel HAC standard error for
#' `e_t ~ 1 + t` (`t = 0, 1, ..., n - 1`), with the `n / (n - 2)` finite-sample
#' correction.
#'
#' @param e Numeric vector of observations.
#' @param maxlags Optional integer lag truncation override.
#' @param bandwidth Automatic lag rule when `maxlags` is `NULL`: `"newey_west"`
#'   (default) or `"andrews"`.
#' @return A list with elements `slope`, `se`, and `lags`.
#' @export
nm_newey_west_se_slope <- function(e, maxlags = NULL, bandwidth = "newey_west") {
  arr <- as.numeric(e)
  n <- length(arr)
  if (n < 3L) return(list(slope = NA_real_, se = NA_real_, lags = 0L))
  t_idx <- seq_len(n) - 1
  t_mean <- 0.5 * (n - 1)
  t_c <- t_idx - t_mean
  s_tt <- sum(t_c * t_c)
  if (s_tt <= 0) return(list(slope = NA_real_, se = NA_real_, lags = 0L))
  e_mean <- mean(arr)
  slope <- sum(t_c * (arr - e_mean)) / s_tt
  resid <- arr - ((e_mean - slope * t_mean) + slope * t_idx)
  bm <- .nm_bartlett_meat(t_c * resid, maxlags = maxlags, bandwidth = bandwidth)
  var_slope <- (n / (n - 2)) * bm$meat / (s_tt * s_tt)
  list(slope = as.numeric(slope), se = as.numeric(sqrt(var_slope)), lags = bm$lags)
}

# Internal aliases kept for existing package callers.
.nm_newey_west_se_mean <- function(x, maxlags = NULL, bandwidth = "newey_west") {
  nm_newey_west_se_mean(x, maxlags = maxlags, bandwidth = bandwidth)
}

.nm_newey_west_se_slope <- function(e, maxlags = NULL, bandwidth = "newey_west") {
  nm_newey_west_se_slope(e, maxlags = maxlags, bandwidth = bandwidth)
}
