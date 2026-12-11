# Mirrors normet-py's tests/test_first_principles_methods.py (PR #10, merged
# 6ae509b): the two-stage deweathered SCM and the transport-adjusted SCM.

DW_CUTOFF <- "2023-02-01"
DW_DONORS <- c("D1", "D2", "D3")

# The Python fixture: four units over 60 days. The treated unit has a -12
# policy effect after the cutoff; D1 is intermittently downwind and carries
# -5 * exposure; D2 and D3 are clean. A shared 14-day shock and a
# meteorological response common to every unit make the panel realistic.
.dw_panel <- function(seed = 101L, n_days = 60L, spill = 5, with_spill = TRUE) {
  set.seed(seed)
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = n_days)
  is_post <- dates >= as.Date(DW_CUTOFF)
  ws <- pmin(pmax(4.0 + stats::rnorm(n_days, 0, 1.5), 0.5), 10.0)
  t2m <- 10.0 + 5.0 * sin(2 * pi * (seq_len(n_days) - 1) / 30.0) +
    stats::rnorm(n_days, 0, 1.5)
  common_shock <- 3.0 * sin(2 * pi * (seq_len(n_days) - 1) / 14.0)
  f_d1 <- ifelse(is_post, pmin(pmax(stats::runif(n_days, 0, 1.5), 0), 1.5), 0)

  spec <- list(
    list(unit = "T", offset = 5.0, effect = -12.0, exposure = rep(0, n_days)),
    list(unit = "D1", offset = 2.0, effect = 0.0, exposure = f_d1),
    list(unit = "D2", offset = -1.0, effect = 0.0, exposure = rep(0, n_days)),
    list(unit = "D3", offset = 3.0, effect = 0.0, exposure = rep(0, n_days))
  )
  rows <- lapply(spec, function(s) {
    met_eff <- -2.0 * (ws - 4.0) + 0.5 * (t2m - 10.0)
    y <- 30.0 + s$offset + common_shock + met_eff +
      ifelse(is_post, s$effect, 0.0) + stats::rnorm(n_days, 0, 0.4)
    if (s$unit == "D1" && with_spill) y <- y - spill * s$exposure
    data.frame(
      date = dates, ID = s$unit, value = y, ws = ws, t2m = t2m,
      spillover = s$exposure, stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# A weather-free panel for the transport tests: the shared shock and the
# offset remain, so the naive SCM fit is well identified without a Stage-1
# model. Same unit offsets and spillover structure as the Python fixture.
.dw_transport_panel <- function(seed = 7L, n_days = 40L, spill = 5,
                                with_spill = TRUE) {
  set.seed(seed)
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = n_days)
  is_post <- dates >= as.Date("2023-01-21")
  f_d1 <- ifelse(is_post, stats::runif(n_days, 0, 1.5), 0)
  common_shock <- 2.0 * sin(2 * pi * (seq_len(n_days) - 1) / 9)
  offsets <- c(T = 5, D1 = 2, D2 = -1, D3 = 3)
  rows <- lapply(names(offsets), function(u) {
    exposure <- if (u == "D1") f_d1 else rep(0, n_days)
    y <- 30.0 + offsets[[u]] + common_shock
    if (u == "T") y <- y + ifelse(is_post, -12.0, 0.0)
    if (u == "D1" && with_spill) y <- y - spill * exposure
    y <- y + stats::rnorm(n_days, 0, 0.05)
    data.frame(date = dates, ID = u, value = y, expo = exposure,
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

.dw_fast_cfg <- function() {
  list(n_trials = 1, cv_folds = 2, nrounds = 15, deterministic = TRUE)
}

# Hourly panel for the sub-daily defect: after the cutoff D1 carries
# -spill * exposure, where the exposure is 1 at hours 0-22 and 0 at hour 23
# (and 0 before the cutoff). The last row of every unit-day is therefore the
# exposure-free hour 23. Collapsing the panel to that row while averaging the
# exposure over the day turns the donor-contrast regression into noise and
# attenuates gamma to ~0; staying on the hourly panel recovers the true -5.
.dw_hourly_transport_panel <- function(seed = 29L, n_days = 24L, spill = 5,
                                       with_spill = TRUE) {
  set.seed(seed)
  dates <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
    by = "hour", length.out = n_days * 24L)
  day <- as.Date(dates, tz = "UTC")
  is_post <- day >= as.Date("2023-01-13")
  hour <- as.integer(format(dates, "%H", tz = "UTC"))
  f_d1 <- ifelse(is_post & hour < 23L, 1, 0)
  common_shock <- 2.0 * sin(2 * pi * (seq_along(dates) - 1) / (24 * 9))
  offsets <- c(T = 5, D1 = 2, D2 = -1, D3 = 3)
  rows <- lapply(names(offsets), function(u) {
    exposure <- if (u == "D1") f_d1 else rep(0, length(dates))
    y <- 30.0 + offsets[[u]] + common_shock
    if (u == "T") y <- y + ifelse(is_post, -12.0, 0.0)
    if (u == "D1" && with_spill) y <- y - spill * exposure
    y <- y + stats::rnorm(length(dates), 0, 0.05)
    data.frame(date = dates, ID = u, value = y, expo = exposure,
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

.dw_fit <- function(panel, cfg = .dw_fast_cfg()) {
  suppressWarnings(nm_deweathered_scm(
    panel, treated_unit = "T", cutoff_date = DW_CUTOFF, donors = DW_DONORS,
    covariates = c("ws", "t2m", "day_julian", "weekday"),
    variables_resample = c("ws", "t2m"),
    deweather_method = "standard", ml_backend = "lightgbm",
    model_config = cfg, scm_backend = "ascm", n_samples = 20,
    n_scm_draws = 25, seed = 101, n_cores = 1
  ))
}

test_that("deweathered SCM propagates meteorological and matching variance", {
  skip_if_not_installed("lightgbm")
  res <- .dw_fit(.dw_panel())

  expect_s3_class(res, "nm_deweathered_scm_result")
  expect_true(all(c(
    "synthetic", "deweathered_panel", "att", "att_se_total", "att_se_met",
    "att_se_scm", "att_ci_low", "att_ci_high", "att_p_value",
    "met_variance_share", "confidence_level", "scm_backend",
    "deweather_method", "unit_diagnostics"
  ) %in% names(res)))

  # se_total = hypot(se_met, se_scm) at every timestamp.
  expect_equal(
    res$synthetic$se_total,
    sqrt(res$synthetic$se_met^2 + res$synthetic$se_scm^2),
    tolerance = 1e-10
  )
  expect_true(all(res$synthetic$se_met >= 0))
  expect_true(all(res$synthetic$se_scm >= 0))

  # The -12 policy effect survives the deweathering.
  expect_lt(res$att, -7)
  expect_gt(res$att_se_total, 0)
  expect_equal(res$att_se_total, sqrt(res$att_se_met^2 + res$att_se_scm^2),
    tolerance = 1e-12)
  expect_gte(res$met_variance_share, 0)
  expect_lte(res$met_variance_share, 1)
  expect_true(res$att_ci_low < res$att && res$att < res$att_ci_high)

  # The deweathered panel covers every unit and timestamp; the diagnostics
  # name the treated unit and each donor and tag the uncertainty basis.
  expect_equal(nrow(res$deweathered_panel), 4 * 60)
  expect_setequal(res$unit_diagnostics$unit, c("T", DW_DONORS))
  expect_equal(res$unit_diagnostics$role[res$unit_diagnostics$unit == "T"], "treated")
  expect_true("uncertainty_basis" %in% names(res$unit_diagnostics))
  expect_true(all(res$unit_diagnostics$uncertainty_basis == "mc_weather_resampling"))

  # Same seed, same result.
  res2 <- .dw_fit(.dw_panel())
  expect_equal(res2$att, res$att)
  expect_equal(res2$synthetic$se_met, res$synthetic$se_met)
  expect_equal(res2$synthetic$se_scm, res$synthetic$se_scm)

  expect_output(print.nm_deweathered_scm_result(res), "deweathered SCM")
})

test_that("transport-adjusted SCM recovers gamma and debiases the donor path", {
  res <- suppressMessages(nm_transport_adjusted_scm(
    .dw_transport_panel(), treated_unit = "T", cutoff_date = "2023-01-21",
    donors = DW_DONORS, spillover_exposure = "expo", scm_backend = "ascm"
  ))

  expect_s3_class(res, "nm_transport_scm_result")
  expect_equal(res$gamma, -5, tolerance = 0.8)
  expect_true(is.finite(res$gamma_se) && res$gamma_se > 0)
  expect_gte(res$gamma_p_value, 0)
  expect_lte(res$gamma_p_value, 1)

  # The naive control is contaminated by D1's downwind spillover; debiasing
  # moves the ATT back toward the true -12.
  expect_lt(res$att_naive, 0)
  expect_lt(abs(res$att_debiased - (-12)), abs(res$att_naive - (-12)))
  expect_equal(res$spillover_bias, res$att_debiased - res$att_naive,
    tolerance = 1e-12)
  # att_debiased - att_naive: debiasing a negative ATT downward makes it
  # negative, the sign the roxygen documents.
  expect_lt(res$spillover_bias, 0)
  expect_gt(sum(abs(res$synthetic$spillover_adjustment)), 0)
  # The correction acts only after the cutoff.
  before <- res$synthetic$date < as.Date("2023-01-21")
  expect_equal(
    res$synthetic$synthetic[before], res$synthetic$synthetic_naive[before]
  )
  expect_true(all(res$synthetic$spillover_adjustment[before] == 0))

  expect_output(print.nm_transport_scm_result(res), "transport-adjusted SCM")
})

test_that("a no-spillover panel leaves gamma near zero", {
  panel <- .dw_transport_panel(seed = 11L, with_spill = FALSE)
  # Pass the exposure as a wide date-by-donor frame (the API's other form).
  dates <- sort(unique(panel$date))
  wide <- data.frame(date = dates, stringsAsFactors = FALSE)
  for (u in DW_DONORS) {
    wide[[u]] <- panel$expo[panel$ID == u]
  }
  res <- suppressMessages(nm_transport_adjusted_scm(
    panel, treated_unit = "T", cutoff_date = "2023-01-21",
    donors = DW_DONORS, spillover_exposure = wide, scm_backend = "ascm"
  ))
  expect_lt(abs(res$gamma), 0.5)
  expect_lt(abs(res$spillover_bias), 0.5)
})

test_that("transport SCM estimates gamma on sub-daily timestamps, not last rows", {
  panel <- .dw_hourly_transport_panel()
  res <- suppressMessages(nm_transport_adjusted_scm(
    panel, treated_unit = "T", cutoff_date = "2023-01-13",
    donors = DW_DONORS, spillover_exposure = "expo", scm_backend = "ascm"
  ))

  # The output keeps the hourly timeline rather than one row per day.
  expect_true(inherits(res$synthetic$date, "POSIXct"))
  expect_equal(nrow(res$synthetic), length(unique(panel$date)))
  # The old last-row-per-day panel (exposure-free hour 23 against the daily
  # mean exposure) attenuated gamma to ~0.
  expect_lt(abs(res$gamma + 5), 1)
  expect_equal(res$gamma, -5, tolerance = 0.1)

  # The naive donor control is contaminated during the downwind hours;
  # debiasing recovers the true -12 and moves the ATT downward.
  expect_lt(res$att_naive, 0)
  expect_lt(abs(res$att_debiased - (-12)), abs(res$att_naive - (-12)))
  expect_lt(res$spillover_bias, 0)
  before <- as.Date(res$synthetic$date) < as.Date("2023-01-13")
  expect_true(all(res$synthetic$spillover_adjustment[before] == 0))

  # The same panel with the exposure as a wide timestamp-by-donor frame.
  dates <- sort(unique(panel$date))
  wide <- data.frame(date = dates, stringsAsFactors = FALSE)
  for (u in DW_DONORS) {
    wide[[u]] <- panel$expo[panel$ID == u]
  }
  res_wide <- suppressMessages(nm_transport_adjusted_scm(
    panel, treated_unit = "T", cutoff_date = "2023-01-13",
    donors = DW_DONORS, spillover_exposure = wide, scm_backend = "ascm"
  ))
  expect_equal(res_wide$gamma, res$gamma, tolerance = 1e-8)
  expect_equal(nrow(res_wide$synthetic), nrow(res$synthetic))
})

test_that("a timestamp-resolving backend's naive control follows its own path", {
  # abadie keeps the POSIXct timeline (unlike ascm, which coerces to Date),
  # so it fits at the panel's hourly resolution. The naive counterfactual the
  # transport estimator reports must be that same fitted path at each
  # timestamp -- not the first row of each day plus a within-day offset.
  panel <- .dw_hourly_transport_panel()
  res <- suppressMessages(nm_transport_adjusted_scm(
    panel, treated_unit = "T", cutoff_date = "2023-01-13",
    donors = DW_DONORS, spillover_exposure = "expo", scm_backend = "abadie"
  ))
  ref <- nm_scm_abadie(
    panel, date_col = "date", unit_col = "ID", outcome_col = "value",
    treated_unit = "T", cutoff_date = "2023-01-13", donors = DW_DONORS
  )

  expect_true(inherits(ref$synthetic$date, "POSIXct"))
  key <- function(x) format(as.POSIXct(x, tz = "UTC"), "%Y-%m-%d %H:%M:%S")
  pos <- match(key(res$synthetic$date), key(ref$synthetic$date))
  expect_false(anyNA(pos))
  expect_equal(
    res$synthetic$synthetic_naive, ref$synthetic$synthetic[pos],
    tolerance = 1e-12
  )
  expect_equal(
    res$synthetic$effect_naive,
    res$synthetic$observed - res$synthetic$synthetic_naive,
    tolerance = 1e-12
  )
  # att_naive is the post-period mean of that aligned path.
  post <- res$synthetic$date >= as.POSIXct("2023-01-13 00:00:00", tz = "UTC")
  expect_equal(res$att_naive, mean(res$synthetic$effect_naive[post]),
    tolerance = 1e-12)
})

test_that("the deweathered print method reports the requested confidence level", {
  res <- structure(
    list(
      deweather_method = "standard", scm_backend = "ascm",
      confidence_level = 0.9, att = -1, att_se_total = 0.5,
      att_se_met = 0.3, att_se_scm = 0.4,
      att_ci_low = -1.8, att_ci_high = -0.2, att_p_value = 0.05,
      met_variance_share = 0.36,
      unit_diagnostics = data.frame(unit = "T", role = "treated"),
      synthetic = data.frame(date = as.Date("2023-01-01"), effect = -1)
    ),
    class = "nm_deweathered_scm_result"
  )
  out <- capture.output(print.nm_deweathered_scm_result(res))
  expect_true(any(grepl("90% CI", out, fixed = TRUE)))
  expect_false(any(grepl("95% CI", out, fixed = TRUE)))
})

test_that("the causal SCM entry points validate columns and cutoff_date", {
  df <- data.frame(date = as.Date("2023-01-01"), ID = "T", value = 1)
  expect_error(
    nm_transport_adjusted_scm(
      df, unit_col = "nope", treated_unit = "T",
      cutoff_date = "2023-01-02", spillover_exposure = "value"
    ),
    class = "nm_data_error"
  )
  expect_error(
    nm_transport_adjusted_scm(
      df, treated_unit = "T", cutoff_date = NULL,
      spillover_exposure = "value"
    ),
    class = "nm_config_error"
  )
  expect_error(
    nm_transport_adjusted_scm(
      df, treated_unit = "T", cutoff_date = "not-a-date",
      spillover_exposure = "value"
    ),
    class = "nm_config_error"
  )
  expect_error(
    nm_deweathered_scm(
      data.frame(date = as.Date("2023-01-01") + 0:1,
        ID = c("T", "D"), value = c(1, 2)),
      treated_unit = "T", cutoff_date = NULL,
      deweather_method = "standard", n_samples = 5, n_scm_draws = 10
    ),
    class = "nm_config_error"
  )
})

test_that("transport_adjusted_scm preserves NA exposures during gamma estimation and filters HAC by ok_t", {
  panel <- .dw_transport_panel(seed = 19L, n_days = 50L, spill = 5, with_spill = TRUE)
  dates <- sort(unique(panel$date))
  wide <- data.frame(date = dates, stringsAsFactors = FALSE)
  for (u in DW_DONORS) {
    wide[[u]] <- panel$expo[panel$ID == u]
  }
  # Inject missing exposure on the last 10 post-period days for D1 while D1's
  # outcome still carries spillover: zero-filling NA -> 0 before estimating
  # gamma would bias gamma toward 0, whereas preserving NA keeps gamma near -5.
  na_rows <- seq.int(41L, 50L)
  wide$D1[na_rows] <- NA_real_

  res <- suppressMessages(nm_transport_adjusted_scm(
    panel, treated_unit = "T", cutoff_date = "2023-01-21",
    donors = DW_DONORS, spillover_exposure = wide, scm_backend = "ascm"
  ))
  expect_equal(res$gamma, -5.0, tolerance = 0.25)
  expect_true(is.finite(res$gamma_se) && res$gamma_se > 0)
  expect_true(is.finite(res$gamma_p_value))
  # Spillover adjustment zero-fills NA exposure so synthetic stays finite.
  expect_true(all(is.finite(res$synthetic$synthetic)))
  expect_true(all(is.finite(res$synthetic$spillover_adjustment)))
  expect_true(all(res$synthetic$spillover_adjustment[na_rows] == 0))

  # Adding zero-contrast post-period days (identical exposure across donors, so
  # ok_t is FALSE) must not alter gamma_se via uninformative zero rows.
  panel_base <- .dw_transport_panel(seed = 23L, n_days = 40L, spill = 5, with_spill = TRUE)
  res_base <- suppressMessages(nm_transport_adjusted_scm(
    panel_base, treated_unit = "T", cutoff_date = "2023-01-21",
    donors = DW_DONORS, spillover_exposure = "expo", scm_backend = "ascm"
  ))
  extra_dates <- max(panel_base$date) + seq_len(20L)
  extra_rows <- do.call(rbind, lapply(c("T", DW_DONORS), function(u) {
    data.frame(date = extra_dates, ID = u, value = 30.0, expo = 0.0, stringsAsFactors = FALSE)
  }))
  panel_ext <- rbind(panel_base, extra_rows)
  res_ext <- suppressMessages(nm_transport_adjusted_scm(
    panel_ext, treated_unit = "T", cutoff_date = "2023-01-21",
    donors = DW_DONORS, spillover_exposure = "expo", scm_backend = "ascm"
  ))
  expect_equal(res_ext$gamma, res_base$gamma, tolerance = 1e-12)
  expect_equal(res_ext$gamma_se, res_base$gamma_se, tolerance = 1e-12)
})
