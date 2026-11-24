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
