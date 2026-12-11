# Tests for shared zero-LAPACK Newey-West / Andrews HAC estimators (R/nm_core_hac.r),
# pinned against normet-py main:src/normet/core/hac.py.

test_that(".nm_default_hac_lags matches Newey-West (1994) plug-in rule", {
  expect_identical(.nm_default_hac_lags(0L), 0L)
  expect_identical(.nm_default_hac_lags(1L), 0L)
  expect_identical(.nm_default_hac_lags(2L), 0L)
  expect_identical(.nm_default_hac_lags(3L), 1L)
  expect_identical(.nm_default_hac_lags(10L), 2L)
  expect_identical(.nm_default_hac_lags(100L), 4L)
  expect_identical(.nm_default_hac_lags(720L), 6L)
  expect_identical(.nm_default_hac_lags(4000L), 9L)
})

test_that("Andrews (1991) Bartlett bandwidth matches normet-py eq. 6.4 across rho values", {
  # Andrews (1991, eq. 6.4) for one AR(1) series:
  #   alpha(1) = 4 * rho^2 / ((1 - rho)^2 * (1 + rho)^2),
  #   S_T = floor(1.1447 * (alpha(1) * n)^(1/3)),
  # floored at the Newey-West rule and capped at min(n - 2, max(nw, n %/% 4)).
  n <- 4000L
  nw <- .nm_default_hac_lags(n)

  for (phi in c(-0.5, 0.0, 0.5, 0.9)) {
    set.seed(3L)
    eps <- stats::rnorm(n)
    u <- numeric(n)
    u[1L] <- eps[1L]
    for (t in 2:n) {
      u[t] <- phi * u[t - 1L] + eps[t]
    }
    u <- u - mean(u)

    rho <- sum(u[2:n] * u[1:(n - 1L)]) / sum(u[1:(n - 1L)]^2)
    rho <- max(-0.97, min(0.97, rho))
    alpha1 <- (4 * rho^2) / (((1 - rho)^2) * ((1 + rho)^2))
    expected_raw <- as.integer(floor(1.1447 * (alpha1 * n)^(1 / 3)))
    expected <- as.integer(min(min(n - 2L, max(nw, n %/% 4L)), max(nw, expected_raw)))

    got <- .nm_andrews_bartlett_lags(u)
    expect_identical(got, expected)

    if (phi == 0.0) {
      expect_identical(got, nw)
    }
    if (phi == 0.9) {
      # With (1 + rho)^2 in denominator, S_T ~ 81 (< 100), not ~124.
      expect_lt(expected_raw, 100L)
      expect_gt(got, nw)
    }
    if (phi == -0.5) {
      # Including (1 + rho)^2 yields alpha(1) ~ 1.78 -> S_T ~ 22 > nw (9).
      expect_gt(got, nw)
    }
  }
})

test_that("nm_newey_west_se_mean matches normet-py Bartlett HAC formula and bandwidth modes", {
  # Deterministic series with strong positive autocorrelation.
  idx <- seq_len(60L) - 1
  x <- 2.0 * sin(2 * pi * idx / 15) + 0.5 * cos(2 * pi * idx / 7)

  # Direct Bartlett formula check with explicit maxlags = 4
  u <- x - mean(x)
  n <- length(u)
  lags <- 4L
  meat <- sum(u * u)
  for (lag in seq_len(lags)) {
    w <- 1 - lag / (lags + 1)
    meat <- meat + 2 * w * sum(u[(lag + 1L):n] * u[seq_len(n - lag)])
  }
  expected_se <- sqrt((n / (n - 1)) * max(meat, 0) / (n * n))

  res_fixed <- nm_newey_west_se_mean(x, maxlags = 4L)
  expect_equal(res_fixed$se, expected_se, tolerance = 1e-14)
  expect_identical(res_fixed$lags, 4L)

  # Drops non-finite values identically to Python
  res_na <- nm_newey_west_se_mean(c(x, NA_real_, Inf, -Inf), maxlags = 4L)
  expect_equal(res_na$se, res_fixed$se, tolerance = 1e-14)
  expect_identical(res_na$lags, 4L)

  # Internal alias matches exported function
  expect_equal(.nm_newey_west_se_mean(x, maxlags = 4L), res_fixed)

  # Andrews bandwidth adapts upward on persistent AR(1) series
  set.seed(42L)
  n_ar <- 720L
  ar <- numeric(n_ar)
  ar[1L] <- stats::rnorm(1L)
  for (t in 2:n_ar) ar[t] <- 0.9 * ar[t - 1L] + stats::rnorm(1L)

  nw <- nm_newey_west_se_mean(ar, bandwidth = "newey_west")
  an <- nm_newey_west_se_mean(ar, bandwidth = "andrews")
  expect_gt(an$lags, nw$lags)
  expect_gt(an$se, nw$se)

  # Short inputs and unknown bandwidth
  short <- nm_newey_west_se_mean(1.0)
  expect_true(is.na(short$se))
  expect_identical(short$lags, 0L)
  expect_error(nm_newey_west_se_mean(x, bandwidth = "bogus"), "Unknown HAC bandwidth")
})

test_that("nm_newey_west_se_slope matches normet-py Bartlett HAC slope SE", {
  idx <- seq_len(50L) - 1
  e <- 1.5 + 0.25 * idx + 0.8 * sin(2 * pi * idx / 10)

  n <- length(e)
  t_mean <- 0.5 * (n - 1)
  t_c <- idx - t_mean
  s_tt <- sum(t_c * t_c)
  e_mean <- mean(e)
  slope_exp <- sum(t_c * (e - e_mean)) / s_tt
  resid <- e - ((e_mean - slope_exp * t_mean) + slope_exp * idx)
  score <- t_c * resid
  lags <- 3L
  meat <- sum(score * score)
  for (lag in seq_len(lags)) {
    w <- 1 - lag / (lags + 1)
    meat <- meat + 2 * w * sum(score[(lag + 1L):n] * score[seq_len(n - lag)])
  }
  se_exp <- sqrt((n / (n - 2)) * max(meat, 0) / (s_tt * s_tt))

  res <- nm_newey_west_se_slope(e, maxlags = 3L)
  expect_equal(res$slope, slope_exp, tolerance = 1e-14)
  expect_equal(res$se, se_exp, tolerance = 1e-14)
  expect_identical(res$lags, 3L)

  # Internal alias matches exported function
  expect_equal(.nm_newey_west_se_slope(e, maxlags = 3L), res)

  # Short series returns NA
  short <- nm_newey_west_se_slope(c(1, 2))
  expect_true(is.na(short$slope))
  expect_true(is.na(short$se))
  expect_identical(short$lags, 0L)

  # Pure linear series has zero residual and zero SE
  lin <- nm_newey_west_se_slope(2 + 0.5 * idx)
  expect_equal(lin$slope, 0.5, tolerance = 1e-14)
  expect_equal(lin$se, 0.0, tolerance = 1e-14)
})
