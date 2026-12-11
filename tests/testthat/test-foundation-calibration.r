# Tests for R/nm_foundation_calibration.r
# Pinned against normet-py main:src/normet/foundation/calibration.py::AdaptiveConformalCalibrator

test_that("nm_adaptive_conformal_calibrate matches normet-py main online updates exactly", {
  obs <- c(1.2, 2.5, -0.4, 3.0, 0.5, 4.0, -3.5, 0.2, 1.5, 0.8)
  exp_v <- c(1.0, 1.0, 0.0, 1.0, 0.0, 1.0, 0.0, 0.0, 1.0, 1.0)
  lo <- exp_v - 1.0
  hi <- exp_v + 1.0

  res <- nm_adaptive_conformal_calibrate(
    observed = obs,
    expected = exp_v,
    lower = lo,
    upper = hi,
    alpha = 0.2,
    gamma = 0.1,
    window = 4L,
    alpha_bounds = c(0.05, 0.45)
  )

  expect_s3_class(res, "nm_adaptive_conformal_result")
  expect_equal(
    res$lower_cal,
    c(0.0, 0.8, -1.5, -0.5, -2.0, -1.0, -3.0, -3.5, -2.5, -2.5),
    tolerance = 1e-12
  )
  expect_equal(
    res$upper_cal,
    c(2.0, 1.2, 1.5, 2.5, 2.0, 3.0, 3.0, 3.5, 4.5, 4.5),
    tolerance = 1e-12
  )
  expect_equal(
    res$scale,
    c(1.0, 0.2, 1.5, 1.5, 2.0, 2.0, 3.0, 3.5, 3.5, 3.5),
    tolerance = 1e-12
  )
  expect_equal(
    res$alpha_t,
    c(0.2, 0.22, 0.14, 0.16, 0.08, 0.1, 0.05, 0.05, 0.07, 0.09),
    tolerance = 1e-12
  )
  expect_equal(
    res$covered,
    c(1.0, 0.0, 1.0, 0.0, 1.0, 0.0, 0.0, 1.0, 1.0, 1.0),
    tolerance = 1e-12
  )
  expect_equal(res$miscoverage, 1.0 - res$covered, tolerance = 1e-12)
  expect_equal(
    res$running_coverage,
    c(1.0, 0.5, 2 / 3, 0.5, 0.6, 0.5, 3 / 7, 0.5, 5 / 9, 0.6),
    tolerance = 1e-10
  )

  # Summary checks
  expect_equal(res$summary$nominal_coverage, 0.8, tolerance = 1e-12)
  expect_equal(res$summary$empirical_coverage, 0.6, tolerance = 1e-12)
  expect_equal(res$summary$empirical_miscoverage, 0.4, tolerance = 1e-12)
  expect_equal(res$summary$n_total, 10L)
  expect_equal(res$summary$n_scored, 10L)
  expect_equal(res$summary$n_covered, 6L)
  expect_equal(res$summary$final_alpha, 0.11, tolerance = 1e-12)
})

test_that("nm_adaptive_conformal_calibrate handles missing values and degenerate bounds", {
  obs <- c(1.5, NA_real_, 2.0, 0.5, 3.0)
  exp_v <- c(1.0, 1.0, NA_real_, 1.0, 1.0)
  lo <- c(0.0, 0.0, 0.0, 1.0, 0.0)
  hi <- c(2.0, 2.0, 2.0, 1.0, 2.0)

  res <- nm_adaptive_conformal_calibrate(
    observed = obs,
    expected = exp_v,
    lower = lo,
    upper = hi,
    alpha = 0.2,
    gamma = 0.05,
    window = 4L
  )

  expect_equal(res$lower_cal, c(0.0, 0.5, NA_real_, NA_real_, 0.5), tolerance = 1e-12)
  expect_equal(res$upper_cal, c(2.0, 1.5, NA_real_, NA_real_, 1.5), tolerance = 1e-12)
  expect_equal(res$scale, c(1.0, 0.5, NA_real_, NA_real_, 0.5), tolerance = 1e-12)
  expect_equal(res$alpha_t, c(0.2, 0.21, 0.21, 0.21, 0.21), tolerance = 1e-12)
  expect_equal(res$covered, c(1.0, NA_real_, NA_real_, NA_real_, 0.0), tolerance = 1e-12)
  expect_equal(res$miscoverage, c(0.0, NA_real_, NA_real_, NA_real_, 1.0), tolerance = 1e-12)
  expect_equal(res$running_coverage, c(1.0, NA_real_, NA_real_, NA_real_, 0.5), tolerance = 1e-12)
  expect_equal(res$summary$n_total, 5L)
  expect_equal(res$summary$n_scored, 2L)
  expect_equal(res$summary$empirical_coverage, 0.5, tolerance = 1e-12)
})

test_that("nm_adaptive_conformal_calibrate adapts coverage under distribution shift", {
  n <- 300L
  obs <- normet:::.nm_with_local_seed(13L, function() {
    c(stats::rnorm(100L, mean = 0.0, sd = 0.5), stats::rnorm(n - 100L, mean = 0.0, sd = 3.0))
  })
  exp_v <- rep(0.0, n)
  lo <- rep(-1.0, n)
  hi <- rep(1.0, n)

  # Raw uncalibrated coverage collapses after the variance shift
  raw_post_cov <- mean(obs[151:n] >= lo[151:n] & obs[151:n] <= hi[151:n])
  expect_lt(raw_post_cov, 0.45)

  res <- nm_adaptive_conformal_calibrate(
    observed = obs,
    expected = exp_v,
    lower = lo,
    upper = hi,
    alpha = 0.2,
    gamma = 0.1,
    window = 48L
  )

  expect_equal(res$scale[1L], 1.0, tolerance = 1e-12)
  expect_gt(mean(res$scale[151:n]), mean(res$scale[21:90]))
  # Post-shift empirical coverage recovers close to nominal 0.80
  post_cov <- mean(res$covered[151:n])
  expect_gt(post_cov, raw_post_cov + 0.25)
  expect_gte(res$summary$empirical_coverage, 0.65)
  expect_lte(res$summary$empirical_coverage, 0.95)
})

test_that("nm_adaptive_conformal_calibrate supports gamma = 0, empty inputs, names, and S3 methods", {
  # gamma = 0 keeps alpha_t constant
  obs <- c(0.1, 2.0, -3.0, 0.2, 0.5)
  res0 <- nm_adaptive_conformal_calibrate(
    observed = stats::setNames(obs, paste0("t", seq_along(obs))),
    expected = rep(0.0, 5L),
    lower = rep(-1.0, 5L),
    upper = rep(1.0, 5L),
    alpha = 0.2,
    gamma = 0.0,
    window = 10L
  )
  expect_true(all(res0$alpha_t == 0.2))
  s3_tbl <- get(".__S3MethodsTable__.", envir = asNamespace("base"), inherits = FALSE)
  for (gen in c("as.data.frame", "summary", "print")) {
    mname <- paste0(gen, ".nm_adaptive_conformal_result")
    if (!exists(mname, envir = s3_tbl, inherits = FALSE)) {
      fn <- get(mname, envir = asNamespace("normet"), inherits = FALSE)
      registerS3method(gen, "nm_adaptive_conformal_result", fn, envir = asNamespace("base"))
    }
  }
  df0 <- as.data.frame(res0)
  expect_s3_class(df0, "data.frame")
  expect_equal(rownames(df0), paste0("t", seq_along(obs)))
  expect_equal(
    colnames(df0),
    c("lower_cal", "upper_cal", "scale", "alpha_t", "covered", "miscoverage", "running_coverage")
  )

  # S3 summary and print
  sm <- summary(res0)
  expect_s3_class(sm, "data.frame")
  expect_equal(nrow(sm), 1L)
  expect_equal(sm$n_total, 5L)
  out_txt <- utils::capture.output(ret <- print(res0))
  expect_identical(ret, res0)
  expect_true(any(grepl("AdaptiveConformalCalibration", out_txt, fixed = TRUE)))

  # Empty input
  res_empty <- nm_adaptive_conformal_calibrate(numeric(0), numeric(0), numeric(0), numeric(0))
  expect_equal(nrow(res_empty$series), 0L)
  expect_equal(res_empty$summary$n_total, 0L)
  expect_true(is.na(res_empty$summary$empirical_coverage))
})

test_that("nm_adaptive_conformal_calibrate validates arguments", {
  expect_error(nm_adaptive_conformal_calibrate(1, 1, 0, 2, alpha = 0), "alpha")
  expect_error(nm_adaptive_conformal_calibrate(1, 1, 0, 2, alpha = 1), "alpha")
  expect_error(nm_adaptive_conformal_calibrate(1, 1, 0, 2, gamma = -0.01), "gamma")
  expect_error(nm_adaptive_conformal_calibrate(1, 1, 0, 2, window = 0L), "window")
  expect_error(
    nm_adaptive_conformal_calibrate(1, 1, 0, 2, alpha_bounds = c(0.5, 0.2)),
    "alpha_bounds"
  )
  expect_error(
    nm_adaptive_conformal_calibrate(c(1, 2), 1, c(0, 0), c(2, 2)),
    "same length"
  )
})
