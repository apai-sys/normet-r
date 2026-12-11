# Causal ODE memory and meteorological physics features.
# Ported from normet-py tests/test_first_principles_methods.py
# (test_ode_memory_physics_features, test_ode_memory_is_grouped_and_time_aware).

memory_panel <- function() {
  data.frame(
    date = as.POSIXct("2023-01-01", tz = "UTC") + (0:5) * 3600,
    blh = c(500, 800, 300, 1200, 450, 900),
    ws = c(2, 3, 1, 4, 0.5, 2.5),
    ssrd = c(0, 50, 100, 0, 25, 0),
    tp = c(0, 0.2, 0, 0.5, 0, 0.1)
  )
}

# The Python _causal_ema definition, row by row: s[1] = x[1], then
# s[t] = d[t] * s[t-1] + (1 - d[t]) * x[t].
hand_ema <- function(x, decay) {
  out <- numeric(length(x))
  acc <- x[[1L]]
  out[[1L]] <- acc
  for (t in seq_along(x)[-1L]) {
    acc <- decay[[t]] * acc + (1 - decay[[t]]) * x[[t]]
    out[[t]] <- acc
  }
  out
}

test_that("the memory features follow the causal ODE EMA", {
  df <- memory_panel()
  n <- nrow(df)
  got <- nm_add_met_physics_features(df, include_memory = TRUE)

  tau_eff <- 12 / (1 + df$ws / 3)
  expect_equal(
    got$stagnation_memory,
    hand_ema(1000 / pmax(df$blh, 50), exp(-1 / pmax(tau_eff, 0.25))),
    tolerance = 1e-12
  )
  expect_equal(
    got$photochemical_dose,
    hand_ema(df$ssrd, rep(exp(-1 / 6), n)),
    tolerance = 1e-12
  )
  expect_equal(
    got$wet_scavenging_memory,
    hand_ema(df$tp, rep(exp(-1 / 12), n)),
    tolerance = 1e-12
  )

  # An explicit residence time changes the stagnation and precipitation
  # kernels; the photochemical kernel is fixed at 6 hours.
  slower <- nm_add_met_physics_features(df, include_memory = TRUE, residence_tau_hours = 24)
  expect_equal(
    slower$wet_scavenging_memory,
    hand_ema(df$tp, rep(exp(-1 / 24), n)),
    tolerance = 1e-12
  )
  expect_equal(slower$photochemical_dose, got$photochemical_dose, tolerance = 1e-12)

  # Without a wind column the stagnation kernel is the plain residence time.
  no_ws <- nm_add_met_physics_features(df[, setdiff(names(df), "ws")], include_memory = TRUE)
  expect_equal(
    no_ws$stagnation_memory,
    hand_ema(1000 / pmax(df$blh, 50), rep(exp(-1 / 12), n)),
    tolerance = 1e-12
  )
})

test_that("memory features are omitted when their inputs are absent", {
  df <- memory_panel()
  memory <- c("stagnation_memory", "photochemical_dose", "wet_scavenging_memory")
  expect_true(all(memory %in% names(nm_add_met_physics_features(df, include_memory = TRUE))))

  no_blh <- nm_add_met_physics_features(df[, setdiff(names(df), "blh")], include_memory = TRUE)
  expect_false("stagnation_memory" %in% names(no_blh))
  expect_true(all(c("photochemical_dose", "wet_scavenging_memory") %in% names(no_blh)))

  no_rad <- nm_add_met_physics_features(df[, setdiff(names(df), "ssrd")], include_memory = TRUE)
  expect_false("photochemical_dose" %in% names(no_rad))
  expect_true(all(c("stagnation_memory", "wet_scavenging_memory") %in% names(no_rad)))

  no_precip <- nm_add_met_physics_features(df[, setdiff(names(df), "tp")], include_memory = TRUE)
  expect_false("wet_scavenging_memory" %in% names(no_precip))
  expect_true(all(c("stagnation_memory", "photochemical_dose") %in% names(no_precip)))

  # Naming a column that is not there skips the feature silently, as Python does.
  renamed <- nm_add_met_physics_features(df, include_memory = TRUE, ssrd_col = "radiation")
  expect_false("photochemical_dose" %in% names(renamed))
})

test_that("memory features are accumulated in date order", {
  df <- memory_panel()
  ref <- nm_add_met_physics_features(df, include_memory = TRUE)
  perm <- c(6L, 1L, 4L, 2L, 5L, 3L)
  got <- nm_add_met_physics_features(df[perm, ], include_memory = TRUE)

  expect_equal(got$stagnation_memory, ref$stagnation_memory[perm], tolerance = 1e-12)
  expect_equal(got$photochemical_dose, ref$photochemical_dose[perm], tolerance = 1e-12)
  expect_equal(got$wet_scavenging_memory, ref$wet_scavenging_memory[perm], tolerance = 1e-12)

  # Without a date the rows' own order is the axis, so shuffling changes the result.
  nodate <- df[, setdiff(names(df), "date")]
  in_order <- nm_add_met_physics_features(nodate, include_memory = TRUE)$photochemical_dose
  shuffled <- nm_add_met_physics_features(nodate[perm, ], include_memory = TRUE)$photochemical_dose
  expect_false(isTRUE(all.equal(in_order, shuffled)))
})

test_that("the memory decay follows elapsed hours, not row steps", {
  base <- data.frame(blh = 500, ws = 2, tp = 0)
  daily <- cbind(
    data.frame(date = as.POSIXct("2023-01-01", tz = "UTC") + (0:3) * 86400),
    data.frame(ssrd = c(100, 0, 0, 0)),
    base
  )
  hourly <- cbind(
    data.frame(date = as.POSIXct("2023-01-01", tz = "UTC") + (0:3) * 3600),
    data.frame(ssrd = c(100, 0, 0, 0)),
    base
  )
  d <- nm_add_met_physics_features(daily, include_memory = TRUE)
  h <- nm_add_met_physics_features(hourly, include_memory = TRUE)
  expect_equal(d$photochemical_dose[[2L]], 100 * exp(-4), tolerance = 1e-12)
  expect_equal(h$photochemical_dose[[2L]], 100 * exp(-1 / 6), tolerance = 1e-12)

  # Date columns count their days as 24 hours, like a daily POSIXct axis.
  daily_date <- daily
  daily_date$date <- as.Date(daily_date$date)
  expect_equal(
    nm_add_met_physics_features(daily_date, include_memory = TRUE)$photochemical_dose,
    d$photochemical_dose,
    tolerance = 1e-12
  )

  # Irregular steps use their own elapsed time; duplicate timestamps carry the
  # state forward (dt = 0) instead of advancing it.
  irregular <- data.frame(
    date = as.POSIXct("2023-01-01", tz = "UTC") + c(0, 1, 5, 5) * 3600,
    ssrd = c(100, 0, 0, 50),
    base[rep(1L, 4L), ]
  )
  irr <- nm_add_met_physics_features(irregular, include_memory = TRUE)
  expect_equal(irr$photochemical_dose[[3L]], 100 * exp(-5 / 6), tolerance = 1e-12)
  expect_equal(irr$photochemical_dose[[4L]], irr$photochemical_dose[[3L]], tolerance = 1e-12)
})

test_that("the default call leaves the existing physics columns unchanged", {
  base_names <- c(names(my1), "u_wind", "v_wind", "ventilation_coef")
  memory <- c("stagnation_memory", "photochemical_dose", "wet_scavenging_memory")
  plain <- nm_add_met_physics_features(my1)

  expect_identical(names(plain), base_names)
  expect_equal(plain[, names(my1)], my1)
  expect_false(any(memory %in% names(plain)))
  expect_identical(plain, nm_add_met_physics_features(my1, include_memory = FALSE))

  with_memory <- nm_add_met_physics_features(my1, include_memory = TRUE)
  expect_identical(names(with_memory), c(base_names, memory))
  expect_equal(with_memory[, names(my1)], my1)
  expect_true(all(is.finite(with_memory$stagnation_memory)))
  expect_true(all(with_memory$stagnation_memory > 0))
  expect_true(all(with_memory$photochemical_dose >= 0))
  expect_true(all(with_memory$wet_scavenging_memory >= 0))
})

test_that("a non-positive residence time is rejected", {
  df <- memory_panel()
  expect_error(nm_add_met_physics_features(df, residence_tau_hours = 0), "positive")
  expect_error(
    nm_add_met_physics_features(df, include_memory = TRUE, residence_tau_hours = -1),
    "positive"
  )
})

test_that("the memory state resets at each site", {
  dates <- as.POSIXct("2023-01-01", tz = "UTC") + (0:5) * 86400
  panel <- rbind(
    data.frame(date = dates, site = "A", blh = 500, ws = 2, ssrd = 0, tp = 0),
    data.frame(date = dates, site = "B", blh = 500, ws = 2, ssrd = 100, tp = 0)
  )
  # Shuffled, so the row order cannot accidentally separate the sites.
  set.seed(1)
  panel <- panel[sample(nrow(panel)), ]

  grouped <- nm_add_met_physics_features(panel, include_memory = TRUE, group_col = "site")
  a <- grouped[grouped$site == "A", ]
  a <- a[order(a$date), ]
  b <- grouped[grouped$site == "B", ]
  b <- b[order(b$date), ]
  # A sees no radiation; an ungrouped EMA carries B's radiation into it.
  expect_equal(a$photochemical_dose, rep(0, 6), tolerance = 1e-12)
  expect_equal(b$photochemical_dose, rep(100, 6), tolerance = 1e-9)

  single_a <- panel[panel$site == "A", setdiff(names(panel), "site")]
  single_a <- nm_add_met_physics_features(
    single_a[order(single_a$date), ],
    include_memory = TRUE
  )
  expect_equal(a$stagnation_memory, single_a$stagnation_memory, tolerance = 1e-12)
  expect_equal(a$wet_scavenging_memory, single_a$wet_scavenging_memory, tolerance = 1e-12)

  expect_error(
    nm_add_met_physics_features(panel, include_memory = TRUE, group_col = "nosuch"),
    "not a column"
  )
})

# Stability and thermal-emission physics features (ported from normet-py
# tests/test_eiv.py::TestStabilityPhysicsFeatures).

stability_panel <- function(n_hours = 72L) {
  hours <- seq_len(n_hours) - 1L
  tod <- hours %% 24L
  # Diurnal surface temperature (cold at night, warm mid-afternoon)
  t2m <- 15 - 6 * cos(2 * pi * (tod - 3) / 24)
  # Nocturnal surface inversion: 100 m is warmer than 2 m at night, cooler by day
  inv_offset <- ifelse(tod %in% c(0L, 1L, 2L, 3L, 22L, 23L), 2.5, -0.8)
  t_100m <- t2m + inv_offset
  ws <- ifelse(tod %in% c(0L, 1L, 2L, 3L, 22L, 23L), 1.2, 4.5)
  blh <- ifelse(tod %in% c(0L, 1L, 2L, 3L, 22L, 23L), 180, 1100)
  net_lw <- ifelse(tod %in% c(0L, 1L, 2L, 3L, 22L, 23L), -75, -30)
  u_star <- ifelse(tod %in% c(0L, 1L, 2L, 3L, 22L, 23L), 0.12, 0.42)
  data.frame(
    date = as.POSIXct("2023-07-01 00:00:00", tz = "UTC") + hours * 3600,
    t2m = t2m,
    t_100m = t_100m,
    ws = ws,
    wd = (hours * 15) %% 360,
    blh = blh,
    rh = 60,
    net_lw = net_lw,
    u_star = u_star
  )
}

test_that("stability columns are absent by default (backward compatibility)", {
  df <- stability_panel(48L)
  out_default <- nm_add_met_physics_features(df, include_memory = TRUE)
  out_explicit_false <- nm_add_met_physics_features(
    df,
    include_memory = TRUE,
    include_stability = FALSE
  )
  expect_identical(out_default, out_explicit_false)

  stability_cols <- c(
    "nocturnal_cooling_rate",
    "diurnal_temp_range",
    "shear_stability_proxy",
    "hdd",
    "cdd",
    "dtheta_dz",
    "bulk_richardson",
    "radiative_cooling_flux",
    "mechanical_mixing_scale"
  )
  expect_false(any(stability_cols %in% names(out_default)))
  expect_true(all(c(
    "u_wind", "v_wind", "ventilation_coef", "vpd",
    "dewpoint_depression", "stagnation_memory"
  ) %in% names(out_default)))
})

test_that("stability and thermal-emission proxies match exact physics formulas", {
  df <- stability_panel(72L)
  out <- nm_add_met_physics_features(
    df,
    upper_temp_col = "t_100m",
    upper_height_m = 100.0,
    net_lw_col = "net_lw",
    friction_velocity_col = "u_star",
    include_stability = TRUE,
    heating_base_c = 18.0,
    cooling_base_c = 24.0
  )

  expected_cols <- c(
    "nocturnal_cooling_rate",
    "diurnal_temp_range",
    "shear_stability_proxy",
    "hdd",
    "cdd",
    "dtheta_dz",
    "bulk_richardson",
    "radiative_cooling_flux",
    "mechanical_mixing_scale"
  )
  expect_true(all(expected_cols %in% names(out)))

  # Dry-adiabatic potential temperature gradient: (T_up - T_sfc + 0.0098 * dz) / dz * 100
  expected_dtheta <- (df$t_100m - df$t2m) + 0.98
  expect_equal(out$dtheta_dz, expected_dtheta, tolerance = 1e-12)

  # Bulk Richardson number
  t_bar_k <- 0.5 * ((df$t2m + 273.15) + (df$t_100m + 273.15))
  d_theta <- (df$t_100m - df$t2m) + 0.0098 * 100.0
  expected_ri <- (9.80665 / pmax(t_bar_k, 150.0)) * (d_theta * 100.0) / (df$ws^2 + 0.25)
  expect_equal(out$bulk_richardson, expected_ri, tolerance = 1e-12)

  # Radiative cooling flux and mechanical mixing scale
  expect_equal(out$radiative_cooling_flux, -df$net_lw, tolerance = 1e-12)
  expect_equal(out$mechanical_mixing_scale, pmax(df$u_star, 0) * pmax(df$blh, 0), tolerance = 1e-12)

  # HDD and CDD
  expect_equal(out$hdd, pmax(0, 18.0 - df$t2m), tolerance = 1e-12)
  expect_equal(out$cdd, pmax(0, df$t2m - 24.0), tolerance = 1e-12)

  # Nocturnal cooling rate: -dT/dt for hourly data, NA at first row
  expected_cool <- c(NA_real_, -diff(df$t2m))
  expect_equal(out$nocturnal_cooling_rate, expected_cool, tolerance = 1e-12)

  # Shear stability proxy: max(0, cooling_rate) / (ws^2 + 0.5)
  expected_shear <- ifelse(
    is.finite(expected_cool),
    pmax(0, expected_cool) / (df$ws^2 + 0.5),
    NA_real_
  )
  expect_equal(out$shear_stability_proxy, expected_shear, tolerance = 1e-12)

  # Nocturnal inversion has higher dtheta_dz and positive bulk_richardson on average
  hrs <- as.integer(format(df$date, "%H", tz = "UTC"))
  night_m <- hrs %in% c(0L, 1L, 2L, 3L)
  day_m <- hrs %in% c(13L, 14L, 15L)
  expect_gt(mean(out$dtheta_dz[night_m]), mean(out$dtheta_dz[day_m]))
  expect_gt(mean(out$bulk_richardson[night_m]), 0)

  # Custom heating/cooling base temperatures and Kelvin auto-detection
  df_k <- df
  df_k$t2m <- df$t2m + 273.15
  df_k$t_100m <- df$t_100m + 273.15
  out_k <- nm_add_met_physics_features(
    df_k,
    upper_temp_col = "t_100m",
    include_stability = TRUE,
    heating_base_c = 16.0,
    cooling_base_c = 20.0
  )
  expect_equal(out_k$dtheta_dz, expected_dtheta, tolerance = 1e-10)
  expect_equal(out_k$hdd, pmax(0, 16.0 - df$t2m), tolerance = 1e-10)
  expect_equal(out_k$cdd, pmax(0, df$t2m - 20.0), tolerance = 1e-10)
})

test_that("pressure-level hypsometric dtheta_dz and flux features work independently", {
  df <- stability_panel(24L)
  out_p <- nm_add_met_physics_features(
    df,
    upper_temp_col = "t_100m",
    upper_pressure_hpa = 950.0,
    surface_pressure_hpa = 1013.25,
    net_lw_col = "net_lw",
    friction_velocity_col = "u_star"
  )
  expect_true(all(c(
    "dtheta_dz", "bulk_richardson",
    "radiative_cooling_flux", "mechanical_mixing_scale"
  ) %in% names(out_p)))
  expect_false("nocturnal_cooling_rate" %in% names(out_p))

  t_sfc_k <- df$t2m + 273.15
  t_up_k <- df$t_100m + 273.15
  theta_sfc <- t_sfc_k * ((1000.0 / 1013.25)^0.2854)
  theta_up <- t_up_k * ((1000.0 / 950.0)^0.2854)
  d_theta <- theta_up - theta_sfc
  theta_bar <- 0.5 * (theta_sfc + theta_up)
  dz_m <- (287.05 / 9.80665) * (0.5 * (t_sfc_k + t_up_k)) * log(1013.25 / 950.0)
  expect_equal(out_p$dtheta_dz, (d_theta / dz_m) * 100.0, tolerance = 1e-12)
  expect_equal(
    out_p$bulk_richardson,
    (9.80665 / pmax(theta_bar, 150.0)) * (d_theta * dz_m) / (df$ws^2 + 0.25),
    tolerance = 1e-12
  )
})

test_that("diurnal_temp_range and nocturnal_cooling_rate handle gaps, boundaries, and missing dates", {
  # Hourly series where index 1 has a spike (100 C): included at t = 23h, excluded at t = 24h
  ts <- as.POSIXct("2023-01-01 00:00:00", tz = "UTC") + (0:25) * 3600
  vals <- as.numeric(0:25)
  vals[1L] <- 100.0
  df <- data.frame(date = ts, t2m = vals)
  out <- nm_add_met_physics_features(df, include_stability = TRUE)
  expect_true(is.na(out$diurnal_temp_range[[1L]]))
  expect_equal(out$diurnal_temp_range[[2L]], 99.0, tolerance = 1e-12)
  expect_equal(out$diurnal_temp_range[[24L]], 99.0, tolerance = 1e-12)
  expect_equal(out$diurnal_temp_range[[25L]], 23.0, tolerance = 1e-12)
  expect_equal(out$diurnal_temp_range[[26L]], 23.0, tolerance = 1e-12)

  # Gaps > 6h and duplicate timestamps yield NA cooling rate
  df_gap <- data.frame(
    date = as.POSIXct("2023-01-01 00:00:00", tz = "UTC") + c(0, 2, 2, 10, 13) * 3600,
    t2m = c(20, 16, 15, 10, 7)
  )
  out_gap <- nm_add_met_physics_features(df_gap, include_stability = TRUE)
  expect_true(is.na(out_gap$nocturnal_cooling_rate[[1L]]))
  expect_equal(out_gap$nocturnal_cooling_rate[[2L]], 2.0, tolerance = 1e-12)
  expect_true(is.na(out_gap$nocturnal_cooling_rate[[3L]]))
  expect_true(is.na(out_gap$nocturnal_cooling_rate[[4L]]))
  expect_equal(out_gap$nocturnal_cooling_rate[[5L]], 1.0, tolerance = 1e-12)

  # Without a date column, 24-row trailing window and 1h steps are used
  nodate <- data.frame(t2m = vals)
  out_nd <- nm_add_met_physics_features(nodate, include_stability = TRUE)
  expect_equal(out_nd$diurnal_temp_range, out$diurnal_temp_range, tolerance = 1e-12)
  expect_equal(out_nd$nocturnal_cooling_rate, out$nocturnal_cooling_rate, tolerance = 1e-12)

  # Missing ws omits shear_stability_proxy cleanly
  expect_false("shear_stability_proxy" %in% names(out_nd))

  # Interior NAs in temperature do not break DTR when >= 2 finite values exist
  df_na <- data.frame(
    date = as.POSIXct("2023-01-01 00:00:00", tz = "UTC") + (0:3) * 3600,
    t2m = c(10, NA_real_, 20, NA_real_)
  )
  out_na <- nm_add_met_physics_features(df_na, include_stability = TRUE)
  expect_true(is.na(out_na$diurnal_temp_range[[1L]]))
  expect_true(is.na(out_na$diurnal_temp_range[[2L]]))
  expect_equal(out_na$diurnal_temp_range[[3L]], 10.0, tolerance = 1e-12)
  expect_equal(out_na$diurnal_temp_range[[4L]], 10.0, tolerance = 1e-12)
})

test_that("stability features are isolated per site and invariant to row order", {
  base_df <- stability_panel(48L)
  df_a <- base_df
  df_b <- base_df
  df_b$t2m <- df_b$t2m + 25.0
  df_a$site <- "A"
  df_b$site <- "B"
  panel <- rbind(df_a, df_b)

  # Shuffle rows to ensure date/group sorting restores original row order
  perm <- seq.int(nrow(panel), 1L)
  panel_shuf <- panel[perm, , drop = FALSE]

  out_panel <- nm_add_met_physics_features(
    panel_shuf,
    include_stability = TRUE,
    group_col = "site"
  )
  out_b_alone <- nm_add_met_physics_features(df_b, include_stability = TRUE)

  sub_b <- out_panel[out_panel$site == "B", , drop = FALSE]
  sub_b <- sub_b[order(sub_b$date), , drop = FALSE]

  expect_equal(sub_b$nocturnal_cooling_rate, out_b_alone$nocturnal_cooling_rate, tolerance = 1e-12)
  expect_equal(sub_b$diurnal_temp_range, out_b_alone$diurnal_temp_range, tolerance = 1e-12)
  expect_equal(sub_b$shear_stability_proxy, out_b_alone$shear_stability_proxy, tolerance = 1e-12)
  expect_equal(sub_b$hdd, out_b_alone$hdd, tolerance = 1e-12)
  expect_equal(sub_b$cdd, out_b_alone$cdd, tolerance = 1e-12)

  expect_error(
    nm_add_met_physics_features(panel, include_stability = TRUE, group_col = "nosuch"),
    "not a column"
  )
})

test_that("stability parameter validation rejects invalid heights, pressures, and handles 0 rows", {
  df <- stability_panel(6L)
  expect_error(
    nm_add_met_physics_features(df, upper_temp_col = "t_100m", upper_height_m = 0),
    "positive"
  )
  expect_error(
    nm_add_met_physics_features(df, upper_temp_col = "t_100m", upper_height_m = -50),
    "positive"
  )
  expect_error(
    nm_add_met_physics_features(
      df,
      upper_temp_col = "t_100m",
      upper_pressure_hpa = 1013.25,
      surface_pressure_hpa = 1013.25
    ),
    "upper_pressure_hpa"
  )
  expect_error(
    nm_add_met_physics_features(
      df,
      upper_temp_col = "t_100m",
      upper_pressure_hpa = -10
    ),
    "upper_pressure_hpa"
  )

  empty_out <- nm_add_met_physics_features(
    df[0L, , drop = FALSE],
    upper_temp_col = "t_100m",
    net_lw_col = "net_lw",
    friction_velocity_col = "u_star",
    include_stability = TRUE
  )
  expect_equal(nrow(empty_out), 0L)
  expect_true(all(c("dtheta_dz", "radiative_cooling_flux", "mechanical_mixing_scale") %in% names(empty_out)))
})
