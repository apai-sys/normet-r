# Conserved Ox-NOx photochemistry and regime-conditioned deweathering,
# translated from normet-py's tests/test_first_principles_methods.py. The
# fixture is the F3_titration benchmark's own generating mechanism: conserved
# molar Ox = O3 + NO2 and NOx = NO + NO2, meteorologically diluted NOx
# emissions that halve during the event, and the Leighton f_NO2 partition.

chem_t0 <- as.POSIXct("2023-01-01 00:00:00", tz = "UTC")

chem_met <- c("ws", "blh", "t2m", "ssrd")

chem_covariates <- function() c(chem_met, "hour", "weekday")

chem_fast_cfg <- function() {
  list(
    n_trials = 1, cv_folds = 2, nrounds = 40, early_stopping_rounds = 10,
    num_leaves_min = 5, num_leaves_max = 15, deterministic = TRUE
  )
}

make_f3_titration <- function(n_days = 30, seed = 19, noise_sd = 1.5,
                              event_start_day = 12, event_days = 6,
                              include_no = TRUE) {
  set.seed(seed)
  dates <- chem_t0 + 3600 * (seq_len(n_days * 24) - 1)
  n <- length(dates)
  hr <- as.numeric(format(dates, "%H"))
  doy <- as.numeric(format(dates, "%j"))
  dow <- as.numeric(format(dates, "%u"))

  # Synoptic persistence: a slow AR(1) weather anomaly.
  syn <- as.numeric(stats::filter(stats::rnorm(n), 0.98, method = "recursive"))
  syn[!is.finite(syn)] <- 0
  ws <- pmax(0.4, 4.2 + 1.1 * sin(2 * pi * (hr - 9) / 24) + 0.5 * syn)
  blh <- pmax(
    80, 450 + 480 * pmax(0, sin(pi * pmin(pmax((hr - 6) / 13, 0), 1))) + 40 * syn
  )
  t2m <- 12 + 7.5 * sin(2 * pi * (doy - 105) / 365.25) + 4 * sin(2 * pi * (hr - 9) / 24)
  ssrd <- pmax(0, 650 * pmax(0, sin(pi * pmin(pmax((hr - 6) / 12, 0), 1)))^1.3)

  phi_dil <- ((3.8 / pmax(ws, 0.6))^0.45) * ((550 / pmax(blh, 80))^0.35)
  phi_dil <- phi_dil / mean(phi_dil)

  ev <- dates >= (chem_t0 + event_start_day * 86400) &
    dates < (chem_t0 + (event_start_day + event_days) * 86400)

  diurnal <- 5 * sin(2 * pi * (hr - 6) / 24) - 3 * cos(4 * pi * hr / 24)
  weekly <- ifelse(dow < 6, 2.5, -4.5)
  ox_emi <- pmax(18, 46 + 10 * sin(2 * pi * (doy - 100) / 365.25) + 0.4 * diurnal)
  nox_emi <- pmax(4, (38 + 0.6 * diurnal + weekly) * ifelse(ev, 0.5, 1))

  # Molar (ppb-equivalent) conserved totals; noise enters the totals so the
  # species still add up exactly.
  ox <- pmax(2, ox_emi * (0.75 + 0.25 * phi_dil) + stats::rnorm(n, 0, noise_sd / 48))
  nox <- pmax(1, nox_emi * phi_dil + stats::rnorm(n, 0, noise_sd / 46))
  logit <- -0.35 + 0.85 * log1p(nox / 15) - 0.0022 * ssrd - 0.025 * (t2m - 12)
  f_no2 <- 1 / (1 + exp(-pmin(pmax(logit, -10), 10)))
  no2 <- pmin(pmax(f_no2 * ox, 0), pmin(ox, nox))
  o3 <- pmax(0, ox - no2)
  no <- pmax(0, nox - no2)

  out <- data.frame(
    date = dates,
    ws = as.numeric(ws), blh = as.numeric(blh), t2m = t2m, ssrd = ssrd,
    hour = hr, weekday = factor(dow),
    O3 = o3 * 48.0000, NO2 = no2 * 46.0055,
    Ox = ox * 48.0000, NOx = nox * 46.0055,
    event = ev
  )
  if (include_no) out$NO <- no * 30.0061
  out
}

test_that("nm_normalise_ox_invariant conserves odd oxygen and reallocates titration", {
  testthat::skip_if_not_installed("lightgbm")
  df <- make_f3_titration()

  res <- nm_normalise_ox_invariant(
    df, covariates = chem_covariates(), variables_resample = chem_met,
    unit = "ug_m3", method = "standard", backend = "lightgbm",
    model_config = chem_fast_cfg(), n_samples = 8, seed = 19, n_cores = 1
  )

  expect_s3_class(res, "nm_ox_invariant_result")
  # Exact stoichiometric molar conservation & non-negativity
  expect_lt(res$conservation_max_err, 1e-10)
  sp <- res$species
  expect_true(all(c(
    "O3_observed", "O3_normalised", "NO2_observed", "NO2_normalised",
    "Ox_observed", "Ox_normalised", "NOx_observed", "NOx_normalised",
    "O3_titration_effect", "f_no2_normalised"
  ) %in% names(sp)))
  for (col in c("O3_normalised", "NO2_normalised", "NO_normalised")) {
    expect_true(all(sp[[col]] >= 0))
  }
  expect_true(all(sp$O3_normalised <= sp$Ox_normalised))
  expect_true(all(sp$f_no2_normalised >= 0 & sp$f_no2_normalised <= 1))
  expect_equal(sp$O3_titration_effect, res$titration_reallocation$O3_titration_effect)

  # During the NOx reduction event, titration reallocation should boost the
  # deweathered O3 and cut the deweathered NO2.
  ev <- df$event[match(sp$date, df$date)]
  expect_true(all(!is.na(ev)))
  expect_gt(mean(sp$O3_normalised[ev]), mean(sp$O3_normalised[!ev]))
  expect_lt(mean(sp$NO2_normalised[ev]), mean(sp$NO2_normalised[!ev]))
  expect_gt(mean(res$titration_reallocation$O3_titration_effect[ev]), 0)

  expect_equal(nrow(res$ox_result), nrow(sp))
  expect_equal(nrow(res$nox_result), nrow(sp))
  # Exact constituent mass sums even under ug_m3.
  expect_equal(sp$Ox_observed, sp$O3_observed + sp$NO2_observed, tolerance = 1e-12)
  expect_equal(sp$Ox_normalised, sp$O3_normalised + sp$NO2_normalised, tolerance = 1e-12)
  expect_equal(sp$NOx_observed, sp$NO2_observed + sp$NO_observed, tolerance = 1e-12)
  expect_equal(sp$NOx_normalised, sp$NO2_normalised + sp$NO_normalised, tolerance = 1e-12)
  # Direct frame diagnostic is zero to round-off and rises on perturbation.
  expect_equal(nm_ox_conservation_error(sp, units = res$unit), 0, tolerance = 1e-15)
  perturbed <- sp
  perturbed$O3_normalised <- perturbed$O3_normalised + 1.0
  expect_gt(nm_ox_conservation_error(perturbed, units = res$unit), 1e-8)
  expect_output(print.nm_ox_invariant_result(res), "nm_ox_invariant_result")
})

test_that("nm_ox_conservation_error flags O3-equivalent Ox and perturbations", {
  o3 <- rep(40.0, 4)
  no2 <- rep(20.0, 4)
  ox_o3_eq <- (o3 / 48.0 + no2 / 46.0055) * 48.0
  frame <- data.frame(
    O3_normalised = o3,
    NO2_normalised = no2,
    Ox_normalised = ox_o3_eq
  )
  gap_ug <- abs(ox_o3_eq[1] - (o3[1] + no2[1]))
  expect_gt(gap_ug, 0.5)
  err <- nm_ox_conservation_error(frame, units = "ug_m3")
  expect_equal(err, gap_ug / 48.0e6, tolerance = 1e-12)
  expect_gt(err, 1e-8)

  # Exact constituent sum closes to zero; perturbing a constituent raises it.
  frame$Ox_normalised <- o3 + no2
  expect_equal(nm_ox_conservation_error(frame, units = "ug_m3"), 0)
  frame$O3_normalised <- frame$O3_normalised * 1.01
  expect_gt(nm_ox_conservation_error(frame, units = "ug_m3"), 1e-9)

  # Validation of bad inputs.
  expect_error(nm_ox_conservation_error(frame, units = "ppm"), "units")
  expect_error(nm_ox_conservation_error(data.frame(O3_normalised = 1)), "NO2_normalised")
})

test_that("NO-absent fallback sets NOx = NO2 and string dates coerce", {
  testthat::skip_if_not_installed("lightgbm")
  df <- make_f3_titration(n_days = 20, event_start_day = 8, event_days = 4, include_no = FALSE)
  df$date <- format(df$date, "%Y-%m-%d %H:%M:%S")

  res <- nm_normalise_ox_invariant(
    df, covariates = chem_covariates(), variables_resample = chem_met,
    unit = "ug_m3", method = "standard", backend = "lightgbm",
    model_config = chem_fast_cfg(), n_samples = 8, seed = 31, n_cores = 1
  )

  sp <- res$species
  expect_false(any(c("NO_observed", "NO_normalised") %in% names(sp)))
  # A string `date` column must be coerced, not left as raw group labels
  # (which would leave the observed columns all-NaN).
  expect_true(all(is.finite(sp$O3_observed)))
  expect_lt(res$conservation_max_err, 1e-10)
  # Without NO, NOx falls back to NO2 in both coordinates.
  expect_equal(sp$NOx_observed, sp$NO2_observed)
  expect_true(all(is.finite(sp$Ox_normalised)))
  expect_output(print.nm_ox_invariant_result(res), "conservation_max_err")
})

test_that("ppb units pass through as molar", {
  testthat::skip_if_not_installed("lightgbm")
  df <- make_f3_titration(n_days = 20, event_start_day = 8, event_days = 4)

  res <- nm_normalise_ox_invariant(
    df, covariates = chem_covariates(), variables_resample = chem_met,
    unit = "ppb", method = "standard", backend = "lightgbm",
    model_config = chem_fast_cfg(), n_samples = 8, seed = 37, n_cores = 1
  )

  expect_equal(res$unit, "ppb")
  expect_lt(res$conservation_max_err, 1e-10)
  sp <- res$species
  # ppb is already molar: the conserved totals are the plain sums.
  expect_equal(sp$Ox_observed, sp$O3_observed + sp$NO2_observed, tolerance = 1e-12)
  expect_equal(sp$NOx_observed, sp$NO_observed + sp$NO2_observed, tolerance = 1e-12)
  expect_equal(sp$Ox_normalised, sp$O3_normalised + sp$NO2_normalised, tolerance = 1e-10)
})

test_that("the Ox-NOx estimators validate their options", {
  df <- make_f3_titration(n_days = 8)
  expect_error(
    nm_normalise_ox_invariant(df, covariates = chem_covariates(), unit = "ppm"),
    "unit"
  )
  expect_error(
    nm_normalise_ox_invariant(df, covariates = chem_covariates(), method = "bogus"),
    "method"
  )
  expect_error(nm_normalise_ox_invariant(df, covariates = character(0)), "covariates")
  expect_error(
    nm_normalise_ox_invariant(
      df[, setdiff(names(df), "O3")], covariates = chem_covariates()
    ),
    "O3"
  )
  expect_error(
    nm_normalise_regime_conditioned(df, "O3", "CO", covariates = chem_covariates()),
    "Precursor"
  )
  expect_error(
    nm_normalise_regime_conditioned(df, "O3", "NOx", covariates = "NOx"),
    "outside"
  )
})

test_that("nm_normalise_regime_conditioned reports the precursor regime effect", {
  testthat::skip_if_not_installed("lightgbm")
  df <- make_f3_titration(n_days = 20, event_start_day = 8, event_days = 4)

  res <- nm_normalise_regime_conditioned(
    df, target = "O3", precursors = "NOx", covariates = chem_covariates(),
    variables_resample = chem_met, method = "crossfit", backend = "lightgbm",
    model_config = chem_fast_cfg(), n_splits = 2, embargo = 6, n_samples = 6,
    use_paired = FALSE, seed = 23, n_cores = 1
  )

  expect_s3_class(res, "nm_regime_conditioned_result")
  expect_equal(res$target, "O3")
  expect_equal(res$precursor_names, "NOx")
  expect_true(all(c("normalised_unconditioned", "precursor_regime_effect") %in%
    names(res$normalised)))
  expect_true("NOx" %in% names(res$precursors))
  expect_equal(nrow(res$normalised), nrow(res$precursors))
  expect_equal(nrow(res$normalised), nrow(res$precursor_regime_effect))
  expect_equal(res$normalised$date, res$precursors$date)
  expect_equal(res$normalised$date, res$precursor_regime_effect$date)

  # The regime effect is exactly the conditioned-minus-unconditioned series.
  expect_equal(
    res$normalised$precursor_regime_effect,
    res$normalised$normalised - res$normalised$normalised_unconditioned,
    tolerance = 1e-12
  )
  expect_equal(
    res$precursor_regime_effect$precursor_regime_effect,
    res$normalised$precursor_regime_effect
  )
  expect_true(all(is.finite(res$normalised$precursor_regime_effect)))
  expect_gt(max(abs(res$normalised$precursor_regime_effect)), 1e-6)
  expect_output(print.nm_regime_conditioned_result(res), "nm_regime_conditioned_result")
})
