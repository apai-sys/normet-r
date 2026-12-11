# Layer-2 transport analyses: the gridded receptor model, the source-footprint
# inversion and the trajectory clustering. The fixtures are small synthetic
# endpoints so every number below can be checked by hand.

transport_fixture <- function(dates) {
  # Two trajectories per receptor date: one arriving from the SW (through the
  # `west` box), one from the NE (through the `north` box). Each has the
  # receptor endpoint and two older ones, 1 h apart.
  shape <- function(date, traj_id, lat, lon, lat2, lon2) {
    data.frame(
      receptor_date = date, start_height = 100, traj_id = traj_id,
      age_h = c(0, -1, -2),
      lat = c(51.52, lat, lat2), lon = c(-0.13, lon, lon2),
      height = c(100, 300, 500), rainfall = c(0, 0.5, 1),
      blh = c(800, 900, 1000), stringsAsFactors = FALSE
    )
  }
  do.call(rbind, lapply(dates, function(d) {
    rbind(
      shape(d, 1, 51.0, -2.0, 50.5, -3.0),
      shape(d, 2, 53.0, 1.0, 54.0, 2.0)
    )
  }))
}

transport_dates <- as.POSIXct("2020-01-01", tz = "UTC") + 0:5 * 86400
transport_eps <- transport_fixture(transport_dates)
transport_series <- data.frame(
  date = transport_dates,
  value = c(10, 12, 11, 13, 12, 14)
)

test_that("nm_gridded_receptor_model maps WCWT and WPSCF fields", {
  g <- nm_gridded_receptor_model(
    transport_eps, transport_series, method = "wcwt", grid_res = 1
  )

  expect_equal(g$method, "wcwt")
  expect_equal(g$n_matched_trajectories, 12)
  # The receptor endpoints are masked; the two older endpoints of each of the
  # 12 trajectories fall in 12 cells (6 trajectories each).
  expect_equal(sum(g$count), 24)
  expect_equal(dim(g$field), c(length(g$lat_centers), length(g$lon_centers)))
  expect_equal(g$lon_edges, -4:3)
  expect_equal(g$lat_edges, 50:55)
  expect_equal(g$receptor_lat, 51.52)
  expect_equal(g$receptor_lon, -0.13)

  cells <- which(g$count > 0, arr.ind = TRUE)
  # WCWT: each matched cell carries the mean of the series values that passed
  # through it -- all six dates, so 12.0.
  expect_equal(g$field[cells], rep(12, nrow(cells)))
  expect_equal(g$count[cells], rep(6, nrow(cells)))
  # Exposure sums the physical weights, not the endpoints: the 500 m endpoint
  # (blh 1000 m) weighs 1, the 300 m one (blh 900 m) 1000/900, six times each.
  expect_equal(sort(g$exposure[cells]), sort(rep(c(6, 6 * 1000 / 900), 2)),
               tolerance = 1e-9)
  expect_null(g$threshold)

  p <- nm_wpscf(transport_eps, transport_series, grid_res = 1)
  expect_equal(p$method, "wpscf")
  expect_true(is.finite(p$threshold))
  expect_equal(p$n_matched_trajectories, 12)
})

test_that("nm_build_footprint_matrix averages heights and trajectories per date", {
  fp <- nm_build_footprint_matrix(
    transport_eps,
    list(west = c(-4, 49, -1, 52), north = c(0, 52, 3, 55))
  )

  expect_equal(names(fp), c("date", "west", "north"))
  expect_equal(nrow(fp), length(transport_dates))
  expect_equal(fp$date, transport_dates)
  # Per (date, height, trajectory) the SW shape's weight inside `west` is
  # 1000/900 + 1000/1000 (the age-0 receptor is masked); the NE shape's is 0.
  # The two trajectories are averaged, giving 2.111.../2 for every date.
  expect_equal(fp$west, rep((1000 / 900 + 1000 / 1000) / 2, 6))
  expect_equal(fp$north, rep((1000 / 900 + 1000 / 1000) / 2, 6))
})

test_that("nm_invert_source_footprints recovers known footprints", {
  # Vary the footprints so the region effects are identifiable, and make the
  # target exactly 2 + 3 * west + 2 * north.
  west <- c(1, 2, 3, 4, 5, 6)
  north <- c(1, 1, 2, 2, 3, 3)
  fp <- data.frame(date = transport_dates, west = west, north = north)
  series <- data.frame(date = transport_dates, value = 2 + 3 * west + 2 * north)

  inv <- nm_invert_source_footprints(fp, series, alpha = 1e-8, n_bootstrap = 0)

  expect_equal(inv$intercept, 2, tolerance = 1e-5)
  expect_equal(inv$r2, 1, tolerance = 1e-6)
  expect_equal(inv$rmse, 0, tolerance = 1e-5)
  expect_equal(inv$n_obs, 6)
  regions <- inv$regions
  expect_equal(regions$region, c("west", "north"))
  expect_equal(regions$beta, c(3, 2), tolerance = 1e-5)
  # No bootstrap asked for: the interval columns are NA, not missing.
  expect_true(all(is.na(regions$beta_ci_low)))
  expect_true(all(c("share_of_transport", "share_of_total") %in% names(regions)))
  expect_true(all(c(
    "date", "observed", "predicted", "background", "west", "north",
    "transport_total", "residual"
  ) %in% names(inv$contributions)))
  expect_null(inv$rolling_beta)

  # A moving window adds the rolling betas, one per complete window.
  roll <- nm_invert_source_footprints(
    fp, series, alpha = 1e-8, n_bootstrap = 0,
    window_days = 3, step_days = 3, min_window_obs = 3
  )
  expect_true(is.data.frame(roll$rolling_beta))
  expect_true(all(c("date", "n_obs", "intercept", "r2", "west", "north") %in%
                    names(roll$rolling_beta)))
})

test_that("nm_cluster_trajectories separates the two air-mass paths", {
  res <- nm_cluster_trajectories(transport_eps, n_clusters = 2)

  expect_equal(res$n_clusters, 2)
  expect_equal(sum(res$summary$n_trajectories), 12)
  expect_equal(sort(res$summary$cluster), c(1, 2))
  # Each cluster's centroid runs through all three ages.
  expect_equal(nrow(res$centroids), 6)
  expect_true(all(c("age_h", "lat", "lon", "height", "n_trajectories", "freq") %in%
                    names(res$centroids)))
  # One label per receptor date; the fixture's two trajectories split the
  # clusters evenly, so the tie goes to the smaller cluster id.
  expect_equal(nrow(res$labels), length(transport_dates))
  expect_true(all(res$labels$traj_cluster %in% c(1, 2)))
  expect_true(all(c("k", "tsv", "pct_change") %in% names(res$tsv)))

  # With a target series, each cluster's mean target is reported.
  res_t <- nm_cluster_trajectories(
    transport_eps, n_clusters = 2, series = transport_series
  )
  expect_true(all(c("target_mean", "target_median", "target_p90") %in%
                    names(res_t$summary)))
})

test_that("nm_cluster_trajectories filters off-domain NA coordinates cleanly", {
  rows <- do.call(rbind, lapply(0:5, function(i) {
    data.frame(
      receptor_date = as.POSIXct("2021-01-01", tz = "UTC") + i * 6 * 3600,
      start_height = 0.0,
      traj_id = 1L,
      age_h = -as.numeric(0:5),
      lat = 40 + 0.1 * i + 0.2 * (0:5),
      lon = -3 + 0.2 * (0:5),
      height = 500 + 10 * (0:5),
      stringsAsFactors = FALSE
    )
  }))

  # Single off-domain NA coordinate: trajectory still has >= 2 points and clusters.
  ep1 <- rows
  ep1$lat[ep1$receptor_date == as.POSIXct("2021-01-01 12:00:00", tz = "UTC") &
            ep1$age_h == -3] <- NA_real_
  res1 <- nm_cluster_trajectories(ep1, n_clusters = 2)
  expect_equal(res1$n_clusters, 2L)
  expect_equal(nrow(res1$labels), 6L)
  expect_true(all(is.finite(res1$labels$traj_cluster)))
  expect_true(all(is.finite(res1$centroids$lat)))

  # Trajectory with fewer than 2 located points is dropped instead of failing.
  ep2 <- rows
  drop_t <- as.POSIXct("2021-01-01 06:00:00", tz = "UTC")
  ep2$lon[ep2$receptor_date == drop_t & ep2$age_h <= -1] <- NA_real_
  res2 <- nm_cluster_trajectories(ep2, n_clusters = 2)
  expect_equal(nrow(res2$labels), 5L)
  expect_false(drop_t %in% res2$labels$date)

  # When z_scale > 0, non-finite heights are also filtered before clustering.
  ep3 <- rows
  ep3$height[ep3$receptor_date == drop_t & ep3$age_h == -2] <- NA_real_
  res3 <- nm_cluster_trajectories(ep3, n_clusters = 2, z_scale = 1.0)
  expect_equal(res3$n_clusters, 2L)
  expect_true(all(is.finite(res3$centroids$height)))
})
