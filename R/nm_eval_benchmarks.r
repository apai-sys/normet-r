# Synthetic ground-truth benchmarks for meteorological normalisation
#
# Ported from Python normet eval/benchmarks.py. Five controlled data-generating
# mechanisms carry an exact emission truth, so an estimator can be scored
# against what it is meant to recover:
#
# - F1_additive        additive weather anomaly + linear trend + step event
# - F2_multiplicative  multiplicative boundary-layer / ventilation dilution
# - F3_titration       nonlinear NO-NO2-O3 Leighton photochemical titration
#                       (conserved Ox = O3 + NO2, NOx = NO + NO2)
# - F4_nonstationary   piecewise trend break + seasonal modulation
# - F5_transport       local emissions + intermittent upwind transport plume
#
# nm_make_synthetic_benchmark() generates one dataset with its truth frame;
# nm_evaluate_benchmark() scores a normalised series against that truth
# (NRMSE, bias, event recovery, absorption, weather-rationality R^2, Pearson r).
#
# The generators follow the Python formulas exactly. R's RNG is not numpy's,
# so the draws differ for the same seed by design; the structure and the
# exact-truth identities do not.

.NM_BENCH_FAMILIES <- c(
  "F1_additive", "F2_multiplicative", "F3_titration", "F4_nonstationary", "F5_transport"
)

# The workflow's shorthand names mapped onto the canonical F1..F5 names.
.NM_BENCH_FAMILY_ALIASES <- c(
  additive = "F1_additive",
  multiplicative = "F2_multiplicative",
  ox_nox = "F3_titration",
  titration = "F3_titration",
  trend_break = "F4_nonstationary",
  nonstationary = "F4_nonstationary",
  transport = "F5_transport"
)

# Clamp to [lo, hi] (numpy's np.clip; NA propagates).
.nm_bench_clip <- function(x, lo, hi) pmin(pmax(x, lo), hi)

# Resolve a family name (canonical or shorthand) to its canonical form.
.nm_bench_family <- function(family) {
  fam <- as.character(family)[1L]
  if (is.na(fam)) {
    stop(sprintf("Unknown family %s; expected one of %s",
                 deparse(family), paste(.NM_BENCH_FAMILIES, collapse = ", ")),
         call. = FALSE)
  }
  if (fam %in% names(.NM_BENCH_FAMILY_ALIASES)) {
    fam <- unname(.NM_BENCH_FAMILY_ALIASES[fam])
  }
  if (!fam %in% .NM_BENCH_FAMILIES) {
    stop(sprintf("Unknown family '%s'; expected one of %s",
                 fam, paste(.NM_BENCH_FAMILIES, collapse = ", ")),
         call. = FALSE)
  }
  fam
}

# AR(1) with the Python generator's persistence phi: one initial draw and n
# innovations. The innovations are drawn as a block, which is the same stream
# order as numpy's one-at-a-time loop.
.nm_bench_ar1 <- function(n, scale, phi) {
  x <- numeric(n)
  cur <- stats::rnorm(1L, 0, scale)
  inn_sd <- scale * sqrt(max(1 - phi^2, 1e-6))
  inn <- stats::rnorm(n, 0, inn_sd)
  for (t in seq_len(n)) {
    cur <- phi * cur + inn[t]
    x[t] <- cur
  }
  x
}

# Physically plausible hourly meteorology: diurnal, synoptic (3-day AR(1)) and
# seasonal cycles. Draw order matches the Python helper.
.nm_bench_synoptic_met <- function(n, hr, doy, dt_h) {
  phi_ar <- exp(-dt_h / 72.0)  # ~3-day synoptic persistence

  syn_wind <- .nm_bench_ar1(n, 1.4, phi_ar)
  syn_temp <- .nm_bench_ar1(n, 3.2, phi_ar)
  syn_pres <- .nm_bench_ar1(n, 8.0, phi_ar)

  ws <- .nm_bench_clip(
    4.2 + 1.1 * sin(2.0 * pi * (hr - 9.0) / 24.0) + syn_wind +
      stats::rnorm(n, 0.0, 0.4),
    0.4, 18.0
  )
  wd_raw <- (210.0 + 45.0 * sin(2.0 * pi * doy / 365.25) +
               .nm_bench_ar1(n, 45.0, phi_ar)) %% 360.0
  t2m <- 12.0 +
    7.5 * sin(2.0 * pi * (doy - 105.0) / 365.25) +
    4.0 * sin(2.0 * pi * (hr - 9.0) / 24.0) +
    syn_temp
  rh <- .nm_bench_clip(
    72.0 - 14.0 * sin(2.0 * pi * (hr - 9.0) / 24.0) - 0.8 * syn_temp +
      stats::rnorm(n, 0.0, 4.0),
    18.0, 98.0
  )
  blh <- .nm_bench_clip(
    450.0 + 480.0 * pmax(0.0, sin(pi * .nm_bench_clip((hr - 6.0) / 13.0, 0.0, 1.0))) +
      90.0 * (ws - 4.2) + stats::rnorm(n, 0.0, 45.0),
    80.0, 2400.0
  )
  ssrd <- .nm_bench_clip(
    650.0 *
      pmax(0.0, sin(pi * .nm_bench_clip((hr - 6.0) / 12.0, 0.0, 1.0))) ** 1.3 *
      (0.7 + 0.3 * sin(2.0 * pi * (doy - 80.0) / 365.25)) *
      .nm_bench_clip(1.0 - 0.004 * pmax(rh - 55.0, 0.0), 0.25, 1.0),
    0.0, 950.0
  )
  sp <- 1013.25 + syn_pres
  rain_latent <- -1.2 + 0.025 * (rh - 70.0) - 0.05 * syn_pres + stats::rnorm(n, 0.0, 0.6)
  tp <- ifelse(rain_latent > 0.0, 0.4 * rain_latent^2, 0.0)
  list(ws = ws, wd = wd_raw, t2m = t2m, rh = rh, blh = blh, ssrd = ssrd, sp = sp, tp = tp)
}

# NO2 fraction of NOx: a logistic in NOx, downwelling radiation and temperature.
.nm_bench_f_no2 <- function(nox_v, ssrd_v, t_v) {
  logit <- -0.35 + 0.85 * log1p(nox_v / 15.0) - 0.0022 * ssrd_v - 0.025 * (t_v - 12.0)
  1.0 / (1.0 + exp(-.nm_bench_clip(logit, -10.0, 10.0)))
}

# Ridge-stabilised linear R^2 bounded below at 0. Predictors are standardised
# with their population SD (numpy's X.std) and the intercept is unpenalised.
.nm_bench_linear_r2 <- function(X, y) {
  if (!is.matrix(X)) X <- matrix(X, ncol = 1L)
  n <- length(y)
  if (n < 5L || ncol(X) == 0L) return(0.0)
  centred <- sweep(X, 2L, colMeans(X), "-")
  sds <- sqrt(colMeans(centred^2))
  sds <- ifelse(sds > 1e-12, sds, 1.0)
  Z <- cbind(1.0, sweep(centred, 2L, sds, "/"))
  reg <- diag(1e-4, ncol(Z))
  reg[1L, 1L] <- 0.0
  coef <- tryCatch(
    solve(crossprod(Z) + reg, crossprod(Z, y)),
    error = function(e) qr.solve(crossprod(Z) + reg, crossprod(Z, y))
  )
  pred <- as.vector(Z %*% coef)
  sst <- sum((y - mean(y))^2)
  if (sst <= 1e-12) return(0.0)
  sse <- sum((y - pred)^2)
  max(0.0, 1.0 - sse / sst)
}

# Population variance (numpy's np.var, ddof = 0).
.nm_bench_pop_var <- function(x) mean((x - mean(x))^2)

# A timestamp column as epoch seconds, parsing character/Date input as UTC.
.nm_bench_timestamps <- function(x) {
  if (inherits(x, "POSIXct")) return(as.numeric(x))
  if (inherits(x, "Date")) return(as.numeric(as.POSIXct(x, tz = "UTC")))
  if (is.character(x) || is.factor(x)) {
    return(as.numeric(suppressWarnings(as.POSIXct(as.character(x), tz = "UTC"))))
  }
  if (is.numeric(x)) return(as.numeric(x))
  stop("Timestamps must be POSIXct, Date, character or numeric epoch seconds.", call. = FALSE)
}

#' Create a synthetic air-quality benchmark with exact ground-truth components
#'
#' Generates a controlled air-quality time series from one of five known
#' data-generating mechanisms, together with the emission trajectory, the
#' meteorological contribution and the intervention mask an estimator can be
#' scored against (see \code{\link{nm_evaluate_benchmark}}). The formulas
#' follow the Python package's \code{eval/benchmarks.py}; the random draws use
#' R's generator, so a fixed \code{seed} is reproducible in R but does not
#' reproduce numpy's values.
#'
#' @param family The data-generating mechanism: \code{"F1_additive"} (additive
#'        meteorological response + trend + step event),
#'        \code{"F2_multiplicative"} (multiplicative boundary-layer /
#'        ventilation dilution), \code{"F3_titration"} (nonlinear NO-NO2-O3
#'        photochemical titration, with conserved Ox/NOx totals),
#'        \code{"F4_nonstationary"} (piecewise trend break + seasonal
#'        modulation) or \code{"F5_transport"} (local emissions + intermittent
#'        upwind transport plume). The shorthands \code{"additive"},
#'        \code{"multiplicative"}, \code{"ox_nox"}, \code{"trend_break"} and
#'        \code{"transport"} are accepted too. Default \code{"F1_additive"}.
#' @param n_days Total record length in days; must be at least 7. Default 180.
#' @param freq Sampling frequency: \code{"h"} (hourly, the default) or
#'        \code{"D"} (daily).
#' @param start_date Starting timestamp, parsed as UTC. Default
#'        \code{"2023-01-01"}.
#' @param event_start_day Day offset at which the step intervention begins.
#'        Defaults to \code{max(1, n_days \%/\% 2)} (day 90 when
#'        \code{n_days = 180}).
#' @param event_duration_days Duration of the step intervention in days.
#'        Defaults to \code{min(14, max(2, n_days \%/\% 6))} (14 days when
#'        \code{n_days = 180}).
#' @param event_reduction_pct Percentage emission shift during the step event
#'        (e.g. \code{-30.0} is a 30 percent drop). Default -30.
#' @param trend_pct_per_year Annual emission trend percentage. Default -5.
#' @param noise_sd Irreducible observation-noise standard deviation, in target
#'        units (O3 ug/m3 for F3). Default 1.5.
#' @param seed RNG seed for reproducibility. Default 42.
#'
#' @return A list of class \code{nm_synthetic_benchmark} with fields
#'   \code{family}, \code{df} (the observed frame: \code{date}, the eight
#'   meteorology columns, \code{date_unix}, \code{day_julian},
#'   \code{weekday}, \code{hour}, the family's target column and, for
#'   F5, \code{traj_footprint_upwind}), \code{truth} (a frame on the same
#'   timestamps with \code{observed}, \code{emission_true},
#'   \code{baseline_true} where applicable, \code{weather_true},
#'   \code{transport_true} for F5, the five \code{*_true_deweathered} species
#'   columns for F3, and \code{event_mask}), \code{covariates},
#'   \code{met_covariates}, \code{target}, \code{event_start},
#'   \code{event_end} and \code{metadata}.
#'
#' @examples
#' bm <- nm_make_synthetic_benchmark("F1_additive", n_days = 7, seed = 1)
#' bm
#' perfect <- data.frame(normalised = bm$truth$emission_true, date = bm$truth$date)
#' nm_evaluate_benchmark(bm, perfect)
#'
#' @export
nm_make_synthetic_benchmark <- function(family = "F1_additive",
                                        n_days = 180L,
                                        freq = "h",
                                        start_date = "2023-01-01",
                                        event_start_day = NULL,
                                        event_duration_days = NULL,
                                        event_reduction_pct = -30.0,
                                        trend_pct_per_year = -5.0,
                                        noise_sd = 1.5,
                                        seed = 42L) {
  fam <- .nm_bench_family(family)
  n_days <- suppressWarnings(as.integer(n_days)[1L])
  if (is.na(n_days) || n_days < 7L) {
    stop(sprintf("`n_days` must be >= 7, got %s", deparse(n_days)), call. = FALSE)
  }
  freq_chr <- as.character(freq)[1L]
  hourly <- freq_chr %in% c("h", "H", "hour", "hours", "1h", "1H")
  daily <- freq_chr %in% c("D", "d", "day", "days", "1D")
  if (!hourly && !daily) {
    stop(sprintf("`freq` must be hourly ('h') or daily ('D'), got '%s'", freq_chr),
         call. = FALSE)
  }
  event_reduction_pct <- as.numeric(event_reduction_pct)[1L]
  trend_pct_per_year <- as.numeric(trend_pct_per_year)[1L]
  noise_sd <- as.numeric(noise_sd)[1L]
  seed <- as.integer(seed)[1L]

  t0 <- as.POSIXct(start_date, tz = "UTC")
  if (length(t0) != 1L || is.na(t0)) {
    stop("`start_date` could not be parsed as a timestamp.", call. = FALSE)
  }
  step_secs <- if (hourly) 3600 else 86400
  n <- n_days * if (hourly) 24L else 1L
  dates <- t0 + seq.int(0, n - 1L) * step_secs

  lt <- as.POSIXlt(dates, tz = "UTC")
  hr <- as.numeric(lt$hour)
  doy <- as.numeric(lt$yday) + 1.0
  dw <- (as.numeric(lt$wday) + 6.0) %% 7.0  # Monday = 0, as Python's dayofweek
  dt_h <- if (n > 1L) as.numeric(difftime(dates[2L], dates[1L], units = "hours")) else 1.0
  t_yr <- as.numeric(difftime(dates, t0, units = "hours")) / (365.25 * 24.0)

  # The generator is seeded for this call only and the caller's RNG state is
  # restored afterwards, as the Python Generator leaves the global stream alone.
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  set.seed(seed)
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)

  met <- .nm_bench_synoptic_met(n, hr, doy, dt_h)

  ev_start_d <- if (is.null(event_start_day)) max(1L, n_days %/% 2L) else
    as.integer(event_start_day)
  ev_dur_d <- if (is.null(event_duration_days)) min(14L, max(2L, n_days %/% 6L)) else
    as.integer(event_duration_days)
  if (is.na(ev_start_d) || is.na(ev_dur_d)) {
    stop("`event_start_day` and `event_duration_days` must be day offsets.", call. = FALSE)
  }
  ev_start <- t0 + ev_start_d * 86400
  ev_end <- ev_start + ev_dur_d * 86400
  ev_mask <- dates >= ev_start & dates < ev_end
  ev_mult <- ifelse(ev_mask, 1.0 + event_reduction_pct / 100.0, 1.0)

  diurnal <- 5.0 * sin(2.0 * pi * (hr - 6.0) / 24.0) - 3.0 * cos(4.0 * pi * hr / 24.0)
  weekly <- ifelse(dw < 5.0, 2.5, -4.5)
  seasonal <- 4.0 * cos(2.0 * pi * (doy - 15.0) / 365.25)

  if (fam == "F4_nonstationary") {
    mid_yr <- 0.5 * n_days / 365.25
    slope_1 <- trend_pct_per_year / 100.0
    slope_2 <- -2.0 * slope_1
    trend_factor <- ifelse(
      t_yr <= mid_yr,
      1.0 + slope_1 * t_yr,
      1.0 + slope_1 * mid_yr + slope_2 * (t_yr - mid_yr)
    )
    seas_amp <- (1.0 + 0.35 * t_yr) * seasonal
  } else {
    trend_factor <- 1.0 + (trend_pct_per_year / 100.0) * t_yr
    seas_amp <- seasonal
  }

  baseline_true <- pmax(5.0, (42.0 + seas_amp + diurnal + weekly) * trend_factor)
  emission_true <- baseline_true * ev_mult

  # Zero-mean additive weather anomaly and positive unit-mean dilution factor.
  w_raw <- 18.0 * exp(-met$ws / 3.2) +
    12.0 * (350.0 / pmax(met$blh, 80.0)) +
    0.35 * (met$t2m - 12.0) -
    4.5 * log1p(met$tp)
  weather_add <- w_raw - mean(w_raw)

  dil_raw <- (3.8 / pmax(met$ws, 0.6))^0.45 *
    (550.0 / pmax(met$blh, 80.0))^0.35 *
    exp(-0.08 * met$tp)
  phi_dil <- dil_raw / mean(dil_raw)

  df_out <- data.frame(
    date = dates,
    ws = met$ws, wd = met$wd, t2m = met$t2m, rh = met$rh,
    blh = met$blh, ssrd = met$ssrd, sp = met$sp, tp = met$tp,
    date_unix = as.numeric(dates),
    day_julian = as.integer(doy),
    weekday = as.integer(dw) + 1L,
    hour = as.integer(hr),
    stringsAsFactors = FALSE
  )

  met_covs <- c("ws", "wd", "t2m", "rh", "blh", "ssrd", "sp", "tp")
  eps <- stats::rnorm(n, 0.0, noise_sd)

  if (fam == "F1_additive" || fam == "F4_nonstationary") {
    obs <- pmax(0.5, emission_true + weather_add + eps)
    df_out$value <- obs
    truth <- data.frame(
      date = dates,
      observed = obs,
      emission_true = emission_true,
      baseline_true = baseline_true,
      weather_true = weather_add,
      event_mask = ev_mask,
      stringsAsFactors = FALSE
    )
    target_col <- "value"
  } else if (fam == "F2_multiplicative") {
    obs <- pmax(0.5, emission_true * phi_dil + eps)
    weather_true <- emission_true * (phi_dil - 1.0)
    df_out$value <- obs
    truth <- data.frame(
      date = dates,
      observed = obs,
      emission_true = emission_true,
      baseline_true = baseline_true,
      weather_true = weather_true,
      event_mask = ev_mask,
      stringsAsFactors = FALSE
    )
    target_col <- "value"
  } else if (fam == "F3_titration") {
    # Molar units (ppb-equivalent): conserved Ox = O3 + NO2, NOx = NO + NO2.
    mw_o3 <- 48.0000
    mw_no2 <- 46.0055
    mw_no <- 30.0061
    ox_emi_mol <- pmax(
      18.0,
      (46.0 + 10.0 * sin(2.0 * pi * (doy - 100.0) / 365.25) + 0.4 * diurnal) *
        (1.0 + 0.25 * (trend_pct_per_year / 100.0) * t_yr)
    )
    nox_emi_mol <- pmax(4.0, (38.0 + 0.6 * diurnal + weekly) * trend_factor * ev_mult)

    # Observation noise enters the conserved totals, so the species still add
    # up exactly; `noise_sd` is in O3 ug/m3 and the NOx stream carries the
    # same absolute noise converted with its own molar mass.
    noise_ox_mol <- eps / mw_o3
    noise_nox_mol <- stats::rnorm(n, 0.0, noise_sd / mw_no2)
    ox_mol_obs <- pmax(2.0, ox_emi_mol * (0.75 + 0.25 * phi_dil) + noise_ox_mol)
    nox_mol_obs <- pmax(1.0, nox_emi_mol * phi_dil + noise_nox_mol)

    f_obs <- .nm_bench_f_no2(nox_mol_obs, met$ssrd, met$t2m)
    no2_mol_obs <- .nm_bench_clip(f_obs * ox_mol_obs, 0.0, pmin(ox_mol_obs, nox_mol_obs))
    o3_mol_obs <- pmax(0.0, ox_mol_obs - no2_mol_obs)
    no_mol_obs <- pmax(0.0, nox_mol_obs - no2_mol_obs)

    # Ground truth is the estimator's own estimand: the pool expectation
    # E[O3 | emissions], i.e. the response averaged over resampled
    # meteorology. It is noise-free and uses its own stream (seed + 991), as
    # in Python.
    truth_seed <- as.integer((as.numeric(seed) + 991) %% .Machine$integer.max)
    set.seed(truth_seed)
    truth_draws <- 512L
    pool_pos <- sample.int(n, truth_draws, replace = TRUE)
    ox_sum <- numeric(n)
    no2_sum <- numeric(n)
    no_sum <- numeric(n)
    for (j in seq_len(truth_draws)) {
      phi_j <- phi_dil[pool_pos[j]]
      ssrd_j <- met$ssrd[pool_pos[j]]
      t2m_j <- met$t2m[pool_pos[j]]
      ox_j <- ox_emi_mol * (0.75 + 0.25 * phi_j)
      nox_j <- nox_emi_mol * phi_j
      f_j <- .nm_bench_f_no2(nox_j, ssrd_j, t2m_j)
      no2_j <- .nm_bench_clip(f_j * ox_j, 0.0, pmin(ox_j, nox_j))
      ox_sum <- ox_sum + ox_j
      no2_sum <- no2_sum + no2_j
      no_sum <- no_sum + (nox_j - no2_j)
    }
    o3_mol_true <- (ox_sum - no2_sum) / truth_draws
    no2_mol_true <- no2_sum / truth_draws
    no_mol_true <- no_sum / truth_draws

    # Convert ppb-equivalent -> ug/m3 (standard 48.0, 46.0055, 30.0061 g/mol).
    df_out$O3 <- o3_mol_obs * mw_o3
    df_out$NO2 <- no2_mol_obs * mw_no2
    df_out$NO <- no_mol_obs * mw_no
    df_out$Ox <- ox_mol_obs * mw_o3
    df_out$NOx <- nox_mol_obs * mw_no2
    df_out$value <- df_out$O3

    truth <- data.frame(
      date = dates,
      observed = as.numeric(df_out$O3),
      emission_true = o3_mol_true * mw_o3,
      O3_true_deweathered = o3_mol_true * mw_o3,
      NO2_true_deweathered = no2_mol_true * mw_no2,
      NO_true_deweathered = no_mol_true * mw_no,
      Ox_true_deweathered = ox_emi_mol * mw_o3,
      NOx_true_deweathered = nox_emi_mol * mw_no2,
      weather_true = (o3_mol_obs - o3_mol_true) * mw_o3,
      event_mask = ev_mask,
      stringsAsFactors = FALSE
    )
    target_col <- "O3"
  } else {
    # F5_transport: an intermittent upwind plume correlated with westerly
    # winds (180..300 deg).
    wd_rad <- (met$wd - 240.0) * pi / 180.0
    upwind_gate <- pmax(0.0, cos(wd_rad))^2
    fp_upwind <- .nm_bench_clip(
      upwind_gate * (0.4 + 0.6 * stats::rexp(n, rate = 1.0 / 0.5)),
      0.0, 2.5
    )
    df_out$traj_footprint_upwind <- fp_upwind
    met_covs <- c(met_covs, "traj_footprint_upwind")
    transport_contrib <- 14.0 * (fp_upwind - mean(fp_upwind))
    weather_true <- weather_add + transport_contrib
    obs <- pmax(0.5, emission_true + weather_true + eps)
    df_out$value <- obs
    truth <- data.frame(
      date = dates,
      observed = obs,
      emission_true = emission_true,
      baseline_true = baseline_true,
      weather_true = weather_true,
      transport_true = transport_contrib,
      event_mask = ev_mask,
      stringsAsFactors = FALSE
    )
    target_col <- "value"
  }

  covs <- c(met_covs, "date_unix", "day_julian", "weekday", "hour")
  structure(
    list(
      family = fam,
      df = df_out,
      truth = truth,
      covariates = covs,
      met_covariates = met_covs,
      target = target_col,
      event_start = ev_start,
      event_end = ev_end,
      metadata = list(
        n_days = n_days,
        freq = freq_chr,
        event_reduction_pct = event_reduction_pct,
        trend_pct_per_year = trend_pct_per_year,
        seed = seed
      )
    ),
    class = "nm_synthetic_benchmark"
  )
}

#' Score a normalised series against a synthetic benchmark's ground truth
#'
#' Matches \code{result} to the benchmark on timestamps and returns the six
#' scores the Python package reports: relative RMSE and bias against the
#' emission truth, the percentage of the step event recovered (and therefore
#' absorbed), the share of the observation error explained by the weather
#' covariates (\code{wrf_linear}), and the Pearson correlation with the truth.
#' Non-finite estimates and truths are dropped before scoring.
#'
#' @param benchmark An \code{nm_synthetic_benchmark} from
#'        \code{\link{nm_make_synthetic_benchmark}}.
#' @param result The normalised series to score: a data frame (or data.table)
#'        with a \code{col} column and, preferably, a \code{date} column, or a
#'        numeric vector aligned to \code{benchmark$truth}'s rows. A frame
#'        without a \code{date} column is taken as row-aligned and must have
#'        one row per benchmark timestamp. Dates may be POSIXct, Date or
#'        character (parsed as UTC).
#' @param col Column of \code{result} holding the estimate. Default
#'        \code{"normalised"}.
#' @param target_truth_col Column of \code{benchmark$truth} to score against.
#'        Default \code{"emission_true"}; for F3 the species-specific
#'        \code{"O3_true_deweathered"}, \code{"NO2_true_deweathered"},
#'        \code{"NO_true_deweathered"}, \code{"Ox_true_deweathered"} and
#'        \code{"NOx_true_deweathered"} are also available.
#'
#' @return A named list of six numeric scalars: \code{nrmse_pct},
#'   \code{bias_pct}, \code{event_recovery_pct}, \code{absorption_pct},
#'   \code{wrf_linear} and \code{pearson_r}. \code{event_recovery_pct},
#'   \code{absorption_pct} and \code{wrf_linear} are \code{NaN} when the
#'   record cannot identify them (no event on both sides, no observation
#'   error).
#'
#' @examples
#' bm <- nm_make_synthetic_benchmark("F1_additive", n_days = 7, seed = 1)
#' perfect <- data.frame(normalised = bm$truth$emission_true, date = bm$truth$date)
#' nm_evaluate_benchmark(bm, perfect)
#' # A flat estimate absorbs the event entirely:
#' flat <- data.frame(normalised = mean(bm$truth$emission_true), date = bm$truth$date)
#' nm_evaluate_benchmark(bm, flat)$absorption_pct
#'
#' @export
nm_evaluate_benchmark <- function(benchmark, result, col = "normalised",
                                  target_truth_col = "emission_true") {
  if (!is.list(benchmark) || !all(c("truth", "df", "met_covariates") %in% names(benchmark))) {
    stop("`benchmark` must be an nm_synthetic_benchmark from nm_make_synthetic_benchmark().",
         call. = FALSE)
  }
  truth_df <- benchmark$truth
  if (!is.data.frame(truth_df) || !"date" %in% names(truth_df)) {
    stop("`benchmark$truth` must be a data frame with a 'date' column.", call. = FALSE)
  }
  if (!target_truth_col %in% names(truth_df)) {
    stop(sprintf("Column '%s' not found in `benchmark$truth`.", target_truth_col),
         call. = FALSE)
  }
  if (!"observed" %in% names(truth_df) || !"event_mask" %in% names(truth_df)) {
    stop("`benchmark$truth` must carry 'observed' and 'event_mask'.", call. = FALSE)
  }
  truth_dates <- .nm_bench_timestamps(truth_df$date)

  if (is.data.frame(result) || data.table::is.data.table(result)) {
    if (!col %in% names(result)) {
      stop(sprintf("Column '%s' not found in `result`.", col), call. = FALSE)
    }
    est_all <- suppressWarnings(as.numeric(result[[col]]))
    if ("date" %in% names(result)) {
      res_dates <- .nm_bench_timestamps(result[["date"]])
    } else {
      if (nrow(result) != length(truth_dates)) {
        stop("`result` must have a 'date' column (or one row per benchmark timestamp).",
             call. = FALSE)
      }
      res_dates <- truth_dates
    }
  } else {
    est_all <- suppressWarnings(as.numeric(result))
    if (length(est_all) != length(truth_dates)) {
      stop(sprintf("`result` has %d values but the benchmark has %d timestamps.",
                   length(est_all), length(truth_dates)), call. = FALSE)
    }
    res_dates <- truth_dates
  }

  pos <- match(truth_dates, res_dates)
  common <- !is.na(pos)
  if (!any(common)) {
    stop("`result` and `benchmark$truth` share no overlapping timestamps.", call. = FALSE)
  }
  rows <- which(common)
  est <- est_all[pos[common]]
  truth <- suppressWarnings(as.numeric(truth_df[[target_truth_col]]))[common]
  obs <- suppressWarnings(as.numeric(truth_df[["observed"]]))[common]
  ev_m <- as.logical(truth_df[["event_mask"]])[common]

  fin <- is.finite(est) & is.finite(truth) & is.finite(obs)
  if (sum(fin) < 5L) {
    stop("Fewer than 5 overlapping finite points to evaluate benchmark.", call. = FALSE)
  }
  est_f <- est[fin]
  truth_f <- truth[fin]
  obs_f <- obs[fin]
  ev_f <- ev_m[fin]

  mean_truth <- max(mean(truth_f), 1e-12)
  rmse <- sqrt(mean((est_f - truth_f)^2))
  nrmse_pct <- 100.0 * rmse / mean_truth
  bias_pct <- 100.0 * mean(est_f - truth_f) / mean_truth

  sd_est <- sqrt(.nm_bench_pop_var(est_f))
  sd_truth <- sqrt(.nm_bench_pop_var(truth_f))
  pearson_r <- if (sd_est > 1e-12 && sd_truth > 1e-12) {
    stats::cor(est_f, truth_f)
  } else {
    NaN
  }

  if (any(ev_f) && any(!ev_f)) {
    true_jump <- mean(truth_f[ev_f]) - mean(truth_f[!ev_f])
    est_jump <- mean(est_f[ev_f]) - mean(est_f[!ev_f])
    if (abs(true_jump) > 1e-6) {
      event_recovery_pct <- 100.0 * (est_jump / true_jump)
      absorption_pct <- 100.0 - event_recovery_pct
    } else {
      event_recovery_pct <- NaN
      absorption_pct <- NaN
    }
  } else {
    event_recovery_pct <- NaN
    absorption_pct <- NaN
  }

  met_names <- benchmark$met_covariates
  missing_met <- setdiff(met_names, names(benchmark$df))
  if (length(missing_met) > 0L) {
    stop(sprintf("`benchmark$df` is missing meteorology column(s): %s.",
                 paste(missing_met, collapse = ", ")), call. = FALSE)
  }
  df_rows <- rows[fin]
  X_met <- matrix(0.0, nrow = length(df_rows), ncol = length(met_names))
  for (k in seq_along(met_names)) {
    v <- suppressWarnings(as.numeric(benchmark$df[[met_names[k]]][df_rows]))
    v[is.na(v)] <- 0.0
    X_met[, k] <- v
  }
  if ("weather_true" %in% names(truth_df)) {
    w_true <- suppressWarnings(as.numeric(truth_df[["weather_true"]]))[df_rows]
    w_true[is.na(w_true)] <- 0.0
    X_w <- cbind(X_met, w_true)
  } else {
    X_w <- X_met
  }
  err_obs <- obs_f - truth_f
  err_est <- est_f - truth_f
  v_obs <- .nm_bench_linear_r2(X_w, err_obs) * .nm_bench_pop_var(err_obs)
  v_est <- .nm_bench_linear_r2(X_w, err_est) * .nm_bench_pop_var(err_est)
  wrf_linear <- if (v_obs > 1e-9) max(0.0, 1.0 - v_est / v_obs) else NaN

  list(
    nrmse_pct = as.numeric(nrmse_pct),
    bias_pct = as.numeric(bias_pct),
    event_recovery_pct = as.numeric(event_recovery_pct),
    absorption_pct = as.numeric(absorption_pct),
    wrf_linear = as.numeric(wrf_linear),
    pearson_r = as.numeric(pearson_r)
  )
}

#' Print a synthetic benchmark
#'
#' A one-screen summary: the mechanism, the frame size, the timestamp range,
#' the intervention window and the truth columns available for scoring.
#'
#' @param x An \code{nm_synthetic_benchmark} from
#'        \code{\link{nm_make_synthetic_benchmark}}.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#'
#' @export
print.nm_synthetic_benchmark <- function(x, ...) {
  n <- nrow(x$df)
  first <- x$df$date[1L]
  last <- x$df$date[n]
  step_h <- as.numeric(difftime(x$df$date[min(2L, n)], first, units = "hours"))
  cat(sprintf("<nm_synthetic_benchmark: %s>\n", x$family))
  cat(sprintf("  %d rows x %d columns, target '%s'\n", n, ncol(x$df), x$target))
  cat(sprintf(
    "  %s to %s (%gh step)\n",
    format(first, "%Y-%m-%d %H:%M", tz = "UTC"),
    format(last, "%Y-%m-%d %H:%M", tz = "UTC"), step_h
  ))
  cat(sprintf(
    "  event %s to %s (%+.0f%% emissions)\n",
    format(x$event_start, "%Y-%m-%d %H:%M", tz = "UTC"),
    format(x$event_end, "%Y-%m-%d %H:%M", tz = "UTC"),
    x$metadata$event_reduction_pct
  ))
  cat(sprintf("  truth: %s\n", paste(names(x$truth)[-1L], collapse = ", ")))
  invisible(x)
}
