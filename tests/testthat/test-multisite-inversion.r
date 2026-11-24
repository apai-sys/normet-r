# Joint multi-receptor footprint inversion.
# Ported from normet-py tests/test_first_principles_methods.py
# (test_invert_multisite_footprints) and analysis/transport.py
# (invert_multisite_footprints, _solve_joint_centered).

# Three hourly sites share one set of region coefficients and differ only in
# their local intercept. The footprint columns carry the traj_footprint_
# prefix, so the display names are stripped as in the per-site inversion.
multisite_fixture <- function(n_t = 80, noise = 0.4, seed = 33) {
  set.seed(seed)
  dates <- as.POSIXct("2023-03-01", tz = "UTC") + (0:(n_t - 1)) * 3600
  true_beta <- c(north = 10, east = 4, south = 0.5)
  true_b0 <- c(site_A = 12, site_B = 25, site_C = 8)
  fp_by <- list()
  ser_by <- list()
  for (site in names(true_b0)) {
    F <- matrix(runif(n_t * 3, 0, 2), nrow = n_t, ncol = 3)
    y <- true_b0[[site]] + as.vector(F %*% true_beta) + rnorm(n_t, 0, noise)
    fp_by[[site]] <- data.frame(
      date = dates,
      traj_footprint_north = F[, 1],
      traj_footprint_east = F[, 2],
      traj_footprint_south = F[, 3],
      stringsAsFactors = FALSE
    )
    ser_by[[site]] <- data.frame(date = dates, normalised = y)
  }
  list(fp = fp_by, series = ser_by, beta = true_beta, intercepts = true_b0)
}

test_that("nm_invert_multisite_footprints recovers the shared region coefficients", {
  fx <- multisite_fixture()
  res <- nm_invert_multisite_footprints(
    fx$fp, fx$series,
    region_coords = list(
      north = c(52.5, -1.5), east = c(52.0, -0.5), south = c(51.0, -1.5)
    ),
    alpha = 0.1, spatial_alpha = 0.05, non_negative = TRUE,
    n_bootstrap = 30, seed = 33
  )

  expect_s3_class(res, "nm_multisite_inversion_result")
  expect_equal(res$n_obs, 3L * 80L)
  expect_gt(res$r2, 0.95)
  expect_equal(res$alpha, 0.1)
  expect_equal(res$spatial_alpha, 0.05)
  expect_equal(res$regions$region, c("north", "east", "south"))
  expect_true(all(is.finite(res$regions$beta_ci_low)))
  expect_true(all(is.finite(res$regions$beta_ci_high)))

  # The joint fit recovers the common coefficients and the per-site levels.
  beta <- res$regions$beta[match(names(fx$beta), res$regions$region)]
  expect_lt(max(abs(beta - fx$beta)), 0.8)
  expect_equal(names(res$intercepts), names(fx$intercepts))
  b0 <- res$intercepts[names(fx$intercepts)]
  expect_lt(max(abs(b0 - fx$intercepts)), 1.2)

  expect_equal(res$site_metrics$site, names(fx$intercepts))
  expect_equal(res$site_metrics$n_obs, rep(80L, 3))
  expect_equal(res$site_metrics$intercept, unname(res$intercepts))
  expect_output(print(res), "nm_multisite_inversion_result")
})

test_that("contributions sum to the fitted regional part and keep their site", {
  fx <- multisite_fixture(n_t = 60, noise = 0.2, seed = 5)
  res <- nm_invert_multisite_footprints(
    fx$fp, fx$series, alpha = "auto", spatial_alpha = 0,
    non_negative = TRUE, n_bootstrap = 0
  )
  contrib <- res$contributions
  expect_equal(
    names(contrib)[1:5],
    c("site", "date", "observed", "predicted", "background")
  )
  expect_equal(unique(contrib$site), names(fx$fp))
  expect_equal(res$n_obs, sum(res$site_metrics$n_obs))

  # Each region column is beta_g * footprint and background is the site
  # intercept, so the columns add up to the model's fitted regional part.
  reg_cols <- res$regions$region
  expect_equal(contrib$transport_total, rowSums(contrib[reg_cols]), tolerance = 1e-12)
  expect_equal(
    contrib$predicted - contrib$background, rowSums(contrib[reg_cols]),
    tolerance = 1e-10
  )
  expect_equal(contrib$observed - contrib$predicted, contrib$residual, tolerance = 1e-12)
  for (site in names(fx$fp)) {
    rows <- contrib[contrib$site == site, , drop = FALSE]
    raw <- fx$fp[[site]]
    expect_equal(rows$date, raw$date)
    for (g in seq_along(reg_cols)) {
      b_g <- res$regions$beta[res$regions$region == reg_cols[g]]
      expect_equal(
        rows[[reg_cols[g]]], b_g * raw[[paste0("traj_footprint_", reg_cols[g])]],
        tolerance = 1e-10
      )
    }
    expect_equal(unique(rows$background), unname(res$intercepts[[site]]),
                 tolerance = 1e-12)
  }
})

test_that("non_negative clamps a source the data would push below zero", {
  set.seed(11)
  n <- 80
  dates <- as.POSIXct("2023-06-01", tz = "UTC") + (0:(n - 1)) * 3600
  f_north <- runif(n, 0, 2)
  f_east <- runif(n, 0, 2)
  y <- 7 + 3 * f_north - 2 * f_east + rnorm(n, 0, 0.2)
  fp <- data.frame(date = dates, north = f_north, east = f_east)
  ser <- data.frame(date = dates, value = y)

  free <- nm_invert_multisite_footprints(
    list(A = fp), list(A = ser), alpha = 1e-6, non_negative = FALSE,
    n_bootstrap = 0
  )
  expect_lt(free$regions$beta[free$regions$region == "east"], 0)

  nn <- nm_invert_multisite_footprints(
    list(A = fp), list(A = ser), alpha = 1e-6, non_negative = TRUE,
    n_bootstrap = 0
  )
  expect_true(all(nn$regions$beta >= 0))
  expect_lt(abs(nn$regions$beta[nn$regions$region == "north"] - 3), 0.05)
  expect_lt(nn$regions$beta[nn$regions$region == "east"], 1e-6)
})

test_that("the moving-block bootstrap is deterministic per seed", {
  fx <- multisite_fixture(n_t = 50, noise = 0.3, seed = 9)
  args <- list(
    fx$fp, fx$series, alpha = 0.05, spatial_alpha = 0, non_negative = TRUE,
    n_bootstrap = 15, seed = 123
  )
  a <- do.call(nm_invert_multisite_footprints, args)
  b <- do.call(nm_invert_multisite_footprints, args)
  expect_equal(a$regions$beta_ci_low, b$regions$beta_ci_low)
  expect_equal(a$regions$beta_ci_high, b$regions$beta_ci_high)
  expect_true(all(is.finite(a$regions$beta_ci_low)))
  expect_true(all(is.finite(a$regions$beta_ci_high)))

  other <- do.call(
    nm_invert_multisite_footprints, modifyList(args, list(seed = 124))
  )
  expect_false(isTRUE(all.equal(a$regions$beta_ci_low, other$regions$beta_ci_low)))
})

test_that("a single site degenerates to nm_invert_source_footprints", {
  fx <- multisite_fixture(n_t = 40, noise = 0.3, seed = 21)
  fp <- fx$fp[["site_A"]]
  ser <- fx$series[["site_A"]]

  joint <- nm_invert_multisite_footprints(
    list(site_A = fp), list(site_A = ser), alpha = 0.01, spatial_alpha = 0,
    non_negative = TRUE, n_bootstrap = 0
  )
  single <- nm_invert_source_footprints(
    fp, ser, alpha = 0.01, non_negative = TRUE, n_bootstrap = 0
  )

  expect_equal(joint$intercepts[["site_A"]], single$intercept, tolerance = 1e-12)
  expect_equal(joint$regions$region, single$regions$region)
  expect_equal(joint$regions$beta, single$regions$beta, tolerance = 1e-12)
  expect_equal(joint$r2, single$r2, tolerance = 1e-12)
  expect_equal(joint$rmse, single$rmse, tolerance = 1e-12)
  expect_equal(joint$n_obs, single$n_obs)
  expect_equal(joint$contributions$predicted, single$contributions$predicted,
               tolerance = 1e-12)
  expect_equal(joint$contributions$residual, single$contributions$residual,
               tolerance = 1e-12)
})

test_that("a partial region_coords map inverts and leaves the missing region out", {
  fx <- multisite_fixture(n_t = 60, noise = 0.2, seed = 17)
  # Only two of the three regions have coordinates. A NULL coordinate lookup
  # must keep its slot (the old code deleted it and read out of bounds).
  res <- nm_invert_multisite_footprints(
    fx$fp, fx$series,
    region_coords = list(north = c(52.5, -1.5), east = c(52.0, -0.5)),
    alpha = 0.1, spatial_alpha = 0.05, non_negative = TRUE, n_bootstrap = 0
  )
  expect_s3_class(res, "nm_multisite_inversion_result")
  expect_equal(res$regions$region, c("north", "east", "south"))
  expect_equal(res$spatial_alpha, 0.05)
  expect_true(all(is.finite(res$regions$beta)))
  beta <- res$regions$beta[match(names(fx$beta), res$regions$region)]
  expect_lt(max(abs(beta - fx$beta)), 1)
})

test_that("region_coords may be keyed by raw footprint column names", {
  raw <- paste0("traj_footprint_", c("north", "east", "south"))
  disp <- c("north", "east", "south")

  reg <- normet:::.nm_build_spatial_reg_factor(
    raw, disp,
    list(
      "traj_footprint_north" = c(52.5, -1.5),
      "traj_footprint_east" = c(52.0, -0.5),
      "traj_footprint_south" = c(51.0, -1.5)
    ),
    0.05, 100
  )
  # Three fully connected regions: one zero and two positive eigenvalues.
  expect_true(is.matrix(reg))
  expect_equal(dim(reg), c(2L, 3L))

  # A partial display-name map: only the north-east edge contributes.
  partial <- normet:::.nm_build_spatial_reg_factor(
    raw, disp,
    list(north = c(52.5, -1.5), east = c(52.0, -0.5)),
    0.05, 100
  )
  expect_equal(dim(partial), c(1L, 3L))

  # A map matching no region leaves no penalty at all.
  expect_null(normet:::.nm_build_spatial_reg_factor(
    raw, disp, list(other = c(0, 0)), 0.05, 100
  ))

  # The public function runs with the raw-keyed map.
  fx <- multisite_fixture(n_t = 60, noise = 0.2, seed = 19)
  res <- nm_invert_multisite_footprints(
    fx$fp, fx$series,
    region_coords = list(
      "traj_footprint_north" = c(52.5, -1.5),
      "traj_footprint_east" = c(52.0, -0.5),
      "traj_footprint_south" = c(51.0, -1.5)
    ),
    alpha = 0.1, spatial_alpha = 0.05, non_negative = TRUE, n_bootstrap = 0
  )
  expect_true(all(is.finite(res$regions$beta)))
})

test_that("multisite inversion fits the de-weathered series when both are present", {
  fx <- multisite_fixture(n_t = 60, noise = 0.1, seed = 23)
  for (site in names(fx$series)) {
    ser <- fx$series[[site]]
    ser$observed <- 1000 + 100 * seq_len(nrow(ser))
    # Raw column first: the shared helper's own order would prefer it.
    fx$series[[site]] <- ser[, c("date", "observed", "normalised")]
  }

  res <- nm_invert_multisite_footprints(
    fx$fp, fx$series, alpha = 0.05, spatial_alpha = 0, non_negative = TRUE,
    n_bootstrap = 0
  )

  expect_equal(
    res$contributions$observed,
    unlist(lapply(fx$series, function(s) s$normalised), use.names = FALSE)
  )
  expect_gt(res$r2, 0.98)
  beta <- res$regions$beta[match(names(fx$beta), res$regions$region)]
  expect_lt(max(abs(beta - fx$beta)), 0.5)

  # The shared helper's default order (used by the other analyses) is intact.
  one <- fx$series[[1]]
  expect_equal(normet:::.nm_resolve_series(one)$y, one$observed)
})

test_that("multisite inversion validates its inputs", {
  fx <- multisite_fixture(n_t = 20, noise = 0.1, seed = 3)
  expect_error(
    nm_invert_multisite_footprints(fx$fp, fx$series, spatial_alpha = -1),
    "spatial_alpha"
  )
  expect_error(
    nm_invert_multisite_footprints(
      list(A = fx$fp[[1]]), list(B = fx$series[[1]])
    ),
    "No overlapping site keys"
  )
  expect_error(
    nm_invert_multisite_footprints(
      list(A = fx$fp[[1]]), list(A = fx$series[[1]]), region_cols = c("nope")
    ),
    "region_cols absent"
  )
})
