# Meteorological-normalisation v2: back-transform modes, paired estimation,
# sampling schemes, pools/strata, blocked CV, cross-fitting and diagnostics.
# Translates normet-py's tests/test_normalise_v2.py, test_normalise_pools.py
# and tests/test_diagnostics.py to this package's R API.

nm_engine <- function(df, predict_fn, predictors, ..., memory_save = FALSE) {
  normet:::.nm_normalise_engine(
    df = df, model = NULL, predictors = predictors, predict_fn = predict_fn,
    verbose = FALSE, n_cores = 1, memory_save = memory_save, ...
  )
}

nm_hour_dates <- function(n, start = "2024-01-01") {
  as.POSIXct(start, tz = "UTC") + 3600 * (seq_len(n) - 1L)
}

# The aggregate = FALSE path is a per-date wide table: one column per seed.
nm_seed_matrix <- function(wide) {
  cols <- setdiff(colnames(wide), c("date", "observed"))
  as.matrix(wide[, cols[order(as.numeric(cols))], drop = FALSE])
}


test_that("v2 back-transform helpers follow the log1p conventions", {
  bt <- normet:::.nm_back_transform_values
  expect_equal(bt(c(0, log(2))), c(0, 1), tolerance = 1e-15)
  expect_equal(bt(c(0, log(2)), 1.5), 1.5 * exp(c(0, log(2))) - 1, tolerance = 1e-15)

  # Duan's phi: mean(exp(residual)), with non-finite pairs dropped and the
  # residual clipped at +/-50.
  expect_equal(nm_compute_duan_smearing(c(1, NA, 2), c(1, 0.5, 2)), 1)
  expect_equal(nm_compute_duan_smearing(NA_real_, 1), 1)
  expect_equal(
    nm_compute_duan_smearing(c(0, 0), c(-60, 0)),
    mean(exp(c(50, 0))), tolerance = 1e-12
  )
  expect_error(nm_compute_duan_smearing(1:2, 1), "matching length")

  # Paired mode resolution: TRUE is log_ratio on the log scale, additive
  # otherwise; the explicit strings pass through.
  expect_null(normet:::.nm_resolve_paired_mode(FALSE, FALSE))
  expect_equal(normet:::.nm_resolve_paired_mode(TRUE, FALSE), "additive")
  expect_equal(normet:::.nm_resolve_paired_mode(TRUE, TRUE), "log_ratio")
  expect_equal(normet:::.nm_resolve_paired_mode("ratio", TRUE), "ratio")
  expect_error(normet:::.nm_resolve_paired_mode("bogus", FALSE), "paired")

  cps <- normet:::.nm_compute_paired_series
  expect_equal(cps(c(10, 20), c(8, 18), c(5, 15), "additive"), c(7, 17))
  expect_equal(cps(c(10, 20), c(0, 2), c(5, 10), "ratio", floor = 1e-3), c(NA, 100))
  # log_ratio: with observed = factual = 0 the anomaly is the normalised
  # value itself, and it stays finite and non-negative at a zero factual.
  expect_equal(
    cps(c(0, 0), c(0, 10), c(10, 10), "log_ratio"),
    c(10, 0), tolerance = 1e-12
  )
  expect_true(all(is.finite(cps(c(0, 1), c(0, 0), c(3, 0), "log_ratio"))))
  expect_true(all(cps(c(0, 1), c(0, 0), c(3, 0), "log_ratio") >= 0))
})


test_that("log_transform back-transform modes show the Jensen ordering", {
  set.seed(123)
  n <- 400
  w <- rnorm(n)
  z_clean <- 2 + 0.8 * w
  z_obs <- z_clean + rnorm(n, 0, 0.6)
  y_orig <- expm1(z_obs)
  df <- data.frame(date = nm_hour_dates(n), value = z_obs, w = w)
  predict_fn <- function(newdata) 2 + 0.8 * newdata$w

  phi <- nm_compute_duan_smearing(df$value, predict_fn(df))
  expect_equal(phi, mean(exp(z_obs - z_clean)), tolerance = 1e-6)
  expect_gt(phi, 1.05)

  run <- function(back_transform, smearing_factor = NULL) {
    nm_engine(
      df, predict_fn, "w",
      resample_vars = "w", n_samples = 200, seed = 7,
      log_transform = TRUE, back_transform = back_transform,
      smearing_factor = smearing_factor
    )
  }
  geom <- run("geometric")
  arith <- run("arithmetic")
  smear <- run("smearing", phi)

  mean_geom <- mean(geom$normalised)
  mean_arith <- mean(arith$normalised)
  mean_smear <- mean(smear$normalised)
  # Strict Jensen ordering: geometric < arithmetic < smearing.
  expect_lt(mean_geom, mean_arith)
  expect_lt(mean_arith, mean_smear)
  # Arithmetic matches E[expm1(E[z|w])]; smearing matches E[y].
  mean_clean <- mean(expm1(z_clean))
  mean_obs <- mean(y_orig)
  expect_lt(abs(mean_arith - mean_clean) / mean_clean, 0.08)
  expect_lt(abs(mean_smear - mean_obs) / mean_obs, 0.08)
})


test_that("paired estimators preserve an event and guard near-zero factual values", {
  set.seed(33)
  n <- 100
  w <- rnorm(n)
  event <- c(rep(0, 39), rep(12, 11), rep(0, 50))
  obs <- 20 + 4 * w + event
  obs[5] <- 1
  w[5] <- 100
  df <- data.frame(date = nm_hour_dates(n), value = obs, w = w)
  # A zero factual at row 5 exercises the near-zero floor.
  predict_fn <- function(newdata) ifelse(newdata$w > 90, 0, 20 + 4 * newdata$w)
  pool <- df[df$w < 90, , drop = FALSE]
  run <- function(...) {
    nm_engine(
      df, predict_fn, "w",
      resample_vars = "w", resample_df = pool, n_samples = 60, seed = 1, ...
    )
  }

  add <- run(paired = "additive")
  expect_true(all(c("observed", "normalised", "factual", "weather_effect", "paired") %in%
    colnames(add)))
  expect_equal(add$weather_effect, add$factual - add$normalised, tolerance = 1e-12)
  expect_equal(add$paired, add$observed - add$weather_effect, tolerance = 1e-12)
  # Outside row 5 the model matches the DGP, so the injected jump survives.
  jump <- mean(add$paired[40:50]) - mean(add$paired[10:30])
  expect_equal(jump, 12, tolerance = 0.5)

  ratio <- run(paired = "ratio", paired_floor = 1e-3)
  expect_true(is.na(ratio$paired[5]))
  expect_true(all(is.finite(ratio$paired[-5])))

  log_ratio <- run(paired = "log_ratio")
  expect_true(all(is.finite(log_ratio$paired)))
  expect_true(all(log_ratio$paired >= 0))
})


test_that("balanced sampling is exact on a full cycle and lowers MC variance", {
  n <- 16
  w <- seq(0, 15)
  df <- data.frame(date = nm_hour_dates(n), value = 10 + 2 * w, w = w)
  predict_fn <- function(newdata) 10 + 2 * newdata$w
  pop_mean <- mean(10 + 2 * w)

  # n_samples == pool length: every draw is a full permutation of the pool,
  # so each seed reproduces the population mean exactly.
  full <- lapply(1:4, function(s) {
    nm_engine(df, predict_fn, "w",
      resample_vars = "w", n_samples = n, sampling = "balanced", seed = s
    )$normalised
  })
  for (values in full) expect_equal(values, rep(pop_mean, n), tolerance = 1e-11)

  # Half-cycle: the finite-population correction lowers per-row MC variance
  # relative to iid across seeds (pin method = "mc" so iid runs MC rather than
  # the deterministic fast track).
  seeds <- 10:29
  iid <- vapply(seeds, function(s) {
    nm_engine(df, predict_fn, "w",
      resample_vars = "w", n_samples = 8, sampling = "iid", seed = s,
      method = "mc"
    )$normalised
  }, numeric(n))
  bal <- vapply(seeds, function(s) {
    nm_engine(df, predict_fn, "w",
      resample_vars = "w", n_samples = 8, sampling = "balanced", seed = s,
      method = "mc"
    )$normalised
  }, numeric(n))
  expect_lt(mean(apply(bal, 1, stats::var)), mean(apply(iid, 1, stats::var)))
})


test_that("conditional kNN with balanced sampling is exact on a full conditional cycle", {
  n <- 16
  w <- seq(0, 15)
  df <- data.frame(
    date = nm_hour_dates(n), value = 10 + 2 * w, w = w,
    t2m = seq(-1, 1, length.out = n)
  )
  predict_fn <- function(newdata) 10 + 2 * newdata$w

  run <- function(seed) {
    nm_engine(
      df, predict_fn, c("w", "t2m"),
      resample_vars = "w", conditional_k = 6, n_samples = 6,
      sampling = "balanced", seed = seed
    )$normalised
  }
  # Six samples == conditional_k, so the cycle visits every neighbour and
  # the seed no longer matters.
  expect_equal(run(1), run(99), tolerance = 1e-11)
})


test_that("block_hours draws stay contiguous and agree across execution paths", {
  n <- 32
  pool <- data.frame(
    date = nm_hour_dates(n), value = 0:(n - 1),
    ws = as.numeric(0:(n - 1)), wd = 2 * as.numeric(0:(n - 1))
  )
  draw <- normet:::nm_generate_resampled(
    pool, c("ws", "wd"),
    replace = TRUE, seed = 5, resample_df = pool, block_hours = 4
  )
  for (b in seq(1, n, by = 4)) {
    ws_blk <- as.numeric(draw$ws[b:(b + 3)])
    expect_equal(ws_blk, (ws_blk[1] + 0:3) %% n)
  }

  predict_fn <- function(newdata) 5 + newdata$ws + 0.5 * newdata$wd
  run <- function(...) {
    nm_engine(
      pool, predict_fn, c("ws", "wd"),
      resample_vars = c("ws", "wd"), block_hours = 4, n_samples = 8,
      seed = 3, ...
    )
  }
  vec <- run(batch_size = 8)
  batched <- run(batch_size = 3)
  mem <- run(memory_save = TRUE)
  expect_equal(vec$normalised, batched$normalised, tolerance = 1e-10)
  expect_equal(vec$normalised, mem$normalised, tolerance = 1e-10)
})


test_that("batched, vectorised and memory-save paths agree with quantiles and mc_se", {
  set.seed(21)
  n <- 15
  base <- data.frame(
    date = nm_hour_dates(n),
    value = stats::runif(n, 5, 20),
    ws = stats::runif(n, 1, 10),
    t2m = stats::rnorm(n, 15, 4)
  )
  dup <- rbind(base, transform(base[1:5, ], ws = ws + 0.5))
  predict_fn <- function(newdata) 1.2 + 0.1 * newdata$ws + 0.05 * newdata$t2m
  common <- list(
    df = dup, predict_fn = predict_fn, predictors = c("ws", "t2m"),
    resample_vars = c("ws", "t2m"), n_samples = 12,
    return_quantiles = c(0.1, 0.5, 0.9), return_mc_se = TRUE,
    log_transform = TRUE, back_transform = "arithmetic", seed = 42
  )
  vec <- do.call(nm_engine, c(common, list(batch_size = 12)))
  batched <- do.call(nm_engine, c(common, list(batch_size = 4)))
  mem <- do.call(nm_engine, c(common, list(memory_save = TRUE)))

  # Duplicate timestamps collapse to one row, as the resampling mean does.
  expect_equal(nrow(vec), n)
  for (col in c("observed", "normalised", "q100", "q500", "q900", "mc_se")) {
    expect_equal(vec[[col]], batched[[col]], tolerance = 1e-10)
    expect_equal(vec[[col]], mem[[col]], tolerance = 1e-10)
  }
})


# ---------------------------------------------------------------------------
# Pools: a pool's variables come from the pool, the rest from the record.
# The model predicts a + 1000 * b, with a < 1000, so every per-draw
# prediction decodes back into the a and b values that draw used.
# ---------------------------------------------------------------------------

nm_pool_frame <- function() {
  n <- 40
  t <- 0:(n - 1)
  data.frame(
    date = nm_hour_dates(n), value = 1,
    a = as.numeric(t), b = 1 + (t %% 3), hour = t %% 24
  )
}
nm_pool_model <- function(newdata) newdata$a + 1000 * newdata$b
nm_pool_clean <- data.frame(b = c(7, 8))

nm_pool_draws <- function(resample_vars = c("a", "b"), ...) {
  frame <- nm_pool_frame()
  wide <- nm_engine(
    frame, nm_pool_model, c("a", "b", "hour"),
    resample_vars = resample_vars, n_samples = 12, seed = 3,
    aggregate = FALSE, ...
  )
  m <- nm_seed_matrix(wide)
  b <- floor(m / 1000)
  list(a = m - 1000 * b, b = b)
}


test_that("resample pools isolate variables and keep their rows paired", {
  pooled <- nm_pool_draws(resample_pools = list(clean = nm_pool_clean))
  expect_setequal(unique(as.vector(pooled$b)), c(7, 8))
  expect_true(all(unique(as.vector(pooled$a)) %in% nm_pool_frame()$a))
  expect_gt(length(unique(as.vector(pooled$a))), 10)

  plain <- nm_pool_draws()
  expect_setequal(unique(as.vector(plain$b)), c(1, 2, 3))

  # A pool with both columns keeps its own rows paired.
  pair_pool <- data.frame(a = c(100, 200, 300), b = c(1, 2, 3))
  paired <- nm_pool_draws(resample_pools = list(p = pair_pool))
  expect_equal(paired$a, 100 * paired$b, tolerance = 1e-9)

  # The record's stream is untouched by adding a pool for b ...
  expect_equal(pooled$a, plain$a, tolerance = 1e-12)
  # ... and b's draws do not depend on whether a is resampled with it.
  b_alone <- nm_pool_draws(
    resample_vars = "b", resample_pools = list(clean = nm_pool_clean)
  )
  expect_equal(pooled$b, b_alone$b, tolerance = 1e-12)
  # A pool's stream is a hash of its name, so an added earlier-sorting pool
  # does not move its draws.
  two_pools <- nm_pool_draws(resample_pools = list(
    `a-pool` = data.frame(a = c(100, 200)), clean = nm_pool_clean
  ))
  expect_equal(pooled$b, two_pools$b, tolerance = 1e-12)

  # A pool holding only fixed variables is ignored (pin method = "mc" so both
  # calls run the Monte Carlo path rather than fast vs MC).
  frame <- nm_pool_frame()
  fixed <- nm_engine(
    frame, nm_pool_model, c("a", "b", "hour"),
    resample_vars = "a", resample_pools = list(clean = nm_pool_clean),
    n_samples = 12, seed = 3, method = "mc"
  )
  no_pool <- nm_engine(
    frame, nm_pool_model, c("a", "b", "hour"),
    resample_vars = "a", n_samples = 12, seed = 3, method = "mc"
  )
  expect_equal(fixed$normalised, no_pool$normalised, tolerance = 1e-12)

  # generate_resampled() itself honours the pool.
  out <- normet:::nm_generate_resampled(
    frame, c("a", "b"), replace = TRUE, seed = 11,
    resample_df = frame, resample_pools = list(clean = nm_pool_clean)
  )
  expect_true(all(out$b %in% c(7, 8)))
  expect_true(all(out$a %in% frame$a))

  # Bad pools are refused with the same rules as normet-py.
  expect_error(
    nm_pool_draws(resample_pools = list(p = nm_pool_clean, q = data.frame(b = 9))),
    "two resample pools"
  )
  expect_error(
    nm_pool_draws(resample_pools = list(p = nm_pool_clean[0, , drop = FALSE])),
    "no rows"
  )
  expect_error(
    nm_pool_draws(resample_pools = list(p = data.frame(traj_resid_contnent = 0.5))),
    "no model feature"
  )
  expect_error(nm_pool_draws(resample_pools = list(c(1, 2, 3))), "named list")
  expect_error(nm_pool_draws(resample_pools = list(nm_pool_clean)), "named list")
})


test_that("conditional_on filters the record but not its pools", {
  frame <- nm_pool_frame()
  wide <- nm_engine(
    frame, nm_pool_model, c("a", "b", "hour"),
    resample_vars = c("a", "b"), n_samples = 12, seed = 3, aggregate = FALSE,
    resample_pools = list(clean = nm_pool_clean),
    conditional_on = list(hour = c(0, 1))
  )
  m <- nm_seed_matrix(wide)
  a <- m - 1000 * floor(m / 1000)
  b <- floor(m / 1000)
  # record rows with hour 0/1 are t = 0, 1, 24, 25
  expect_true(all(unique(as.vector(a)) %in% c(0, 1, 24, 25)))
  expect_setequal(unique(as.vector(b)), c(7, 8))
})


test_that("stratify_by derives calendar strata and draws within them", {
  extract <- normet:::.nm_extract_strata
  dates <- as.POSIXct(c(
    "2024-01-01 00:00:00", "2024-03-05 07:00:00", "2024-06-10 12:00:00",
    "2024-09-20 18:00:00", "2024-12-25 23:00:00"
  ), tz = "UTC")
  frame <- data.frame(date = dates)
  expect_equal(extract(frame, "month"), c("1", "3", "6", "9", "12"))
  # 0 = DJF, 1 = MAM, 2 = JJA, 3 = SON; December joins DJF.
  expect_equal(extract(frame, "season"), c("0", "1", "2", "3", "0"))
  # weekday: 1 = Monday.
  expect_equal(extract(frame, "weekday"), c("1", "2", "1", "5", "3"))
  expect_equal(extract(frame, "hour"), c("0", "7", "12", "18", "23"))

  # Engine-level: each date draws only from pool rows in its own month.
  n <- 72
  df <- data.frame(date = nm_hour_dates(n), value = 1, ws = seq_len(n))
  predict_fn <- function(newdata) newdata$ws
  wide <- nm_engine(
    df, predict_fn, "ws",
    resample_vars = "ws", n_samples = 10, seed = 4,
    stratify_by = "month", aggregate = FALSE
  )
  month_of <- as.integer(format(df$date, "%m"))
  drawn_cols <- setdiff(colnames(wide), c("date", "observed"))
  for (i in seq_len(n)) {
    drawn <- as.numeric(wide[i, drawn_cols])
    expect_true(all(month_of[drawn] == month_of[i]))
  }
})


test_that("blocked_time_cv covers every row once with an embargo", {
  n <- 53
  df <- data.frame(date = nm_hour_dates(n), x = 0:(n - 1))
  folds <- nm_blocked_time_cv(df, n_splits = 5, embargo = 4)
  expect_length(folds, 5)

  all_test <- unlist(lapply(folds, `[[`, "test"))
  expect_identical(sort(all_test), seq_len(n))
  for (fold in folds) {
    expect_identical(fold$test, seq(min(fold$test), max(fold$test)))
    # No training row within `embargo` steps of any test row.
    dists <- abs(outer(fold$train, fold$test, "-"))
    expect_true(all(dists > 4))
  }
  expect_error(nm_blocked_time_cv(df, n_splits = 1, embargo = 0), "n_splits")
  expect_error(nm_blocked_time_cv(df, n_splits = 5, embargo = -1), "embargo")
})


test_that("nm_support_audit agrees with a brute-force kNN envelope", {
  set.seed(55)
  n <- 120
  ws <- rnorm(n, 5, 1.5)
  t2m <- rnorm(n, 15, 4)
  df <- data.frame(date = nm_hour_dates(n), ws = ws, t2m = t2m)
  shifted <- transform(df, ws = ws - 10)

  audit <- nm_support_audit(df, shifted, c("ws", "t2m"), k = 10, quantile = 0.99)
  # The pool lies 10 units below the target on ws, so no target row has
  # marginal support on ws while t2m fully overlaps: 0.5 overall.
  expect_equal(audit$support_fraction, 0.5)
  expect_equal(audit$per_col[["ws"]], 0)
  expect_equal(audit$per_col[["t2m"]], 1)
  expect_equal(audit$extrapolation_rate, 1)

  # Independent brute-force check of the pool-internal k-th-distance
  # envelope, on population-standardised coordinates.
  x <- as.matrix(df[, c("ws", "t2m")])
  mu <- colMeans(x)
  sd <- apply(x, 2, function(v) sqrt(mean((v - mean(v))^2)))
  z <- sweep(sweep(x, 2, mu, "-"), 2, sd, "/")
  d <- as.matrix(stats::dist(z))
  diag(d) <- Inf
  pool_k <- apply(d, 1, function(v) sort(v)[10])
  expect_equal(audit$knn_threshold,
    as.numeric(stats::quantile(pool_k, 0.99, names = FALSE)),
    tolerance = 1e-10
  )
})


test_that("nm_diagnose_normalisation separates clean from leaky deweathering", {
  skip_if_not_installed("lightgbm")
  set.seed(55)
  n <- 120
  dates <- nm_hour_dates(n)
  ws <- rnorm(n, 5, 1.5)
  t2m <- rnorm(n, 15, 4)
  obs <- 30 - 4 * ws + 2 * t2m + rnorm(n, 0, 0.2)
  met <- data.frame(
    date = dates, ws = ws, t2m = t2m,
    set = c(rep("training", 90), rep("testing", 30))
  )

  # Clean deweathering: normalised is uncorrelated with the meteorology.
  # Orthogonalising the noise against ws and t2m keeps the over-correction
  # sign-flip check from firing on sampling coincidence.
  noise <- residuals(stats::lm(rnorm(n) ~ ws + t2m))
  good <- data.frame(
    date = dates, observed = obs,
    normalised = 30 + 0.2 * noise / stats::sd(noise),
    mc_se = rep(0.1, n),
    factual = obs + rnorm(n, 0, 0.1)
  )
  # lightgbm's startup emits "RhpcBLASctl not found" once per booster; it is
  # not a diagnostic result, so keep it out of the suite's warning count.
  diag_good <- suppressWarnings(nm_diagnose_normalisation(
    good, met, met_cols = c("ws", "t2m"), nonlinear_wrf = TRUE
  ))
  expect_s3_class(diag_good, "nm_normalisation_diagnostics")
  expect_gt(diag_good$wrf_linear, 0.85)
  if (is.finite(diag_good$wrf_nonlinear)) {
    expect_gt(diag_good$wrf_nonlinear, 0.75)
  }
  expect_length(diag_good$overcorrection_flags, 0)
  expect_equal(diag_good$mc_se_summary[["median_se"]], 0.1, tolerance = 1e-12)
  expect_s3_class(summary(diag_good), "data.frame")
  expect_output(print(diag_good), "NormalisationDiagnostics")

  # Leaky normalisation, sign flip, test-residual inflation and a shifted
  # pool all trip their diagnostics.
  bad <- data.frame(
    date = dates, observed = obs,
    normalised = 30 + 3 * ws + 1.8 * t2m,
    factual = ifelse(seq_len(n) < 90, obs, obs + 10)
  )
  diag_bad <- nm_diagnose_normalisation(
    bad, met, met_cols = c("ws", "t2m"),
    resample_df = transform(met, ws = ws - 10), nonlinear_wrf = FALSE
  )
  expect_true("ws" %in% diag_bad$overcorrection_flags)
  expect_lt(diag_bad$support_fraction, 0.9)
  expect_gt(diag_bad$extrapolation_rate, 0.1)
  expect_gt(diag_bad$residual_diagnostics[["overfit_ratio"]], 1.5)
  expect_gte(length(diag_bad$warnings), 3)
})


test_that("nm_crossfit_normalise returns complete OOF folds and smearing factors", {
  skip_if_not_installed("lightgbm")
  set.seed(77)
  n <- 120
  w <- rnorm(n)
  t2m <- rnorm(n, 15, 3)
  df <- data.frame(
    date = nm_hour_dates(n),
    pm = 10 + 4 * w + rnorm(n, 0, 0.4), w = w, t2m = t2m
  )
  df$pm[50:60] <- df$pm[50:60] + 25

  # Deterministic stand-in for the trained model, so the test exercises the
  # fold machinery rather than lightgbm's random search.
  train_calls <- new.env(parent = emptyenv())
  train_calls$n <- 0L
  mock_train <- function(df, target = "value", covariates = NULL, model_config = NULL,
                         backend = "lightgbm", seed = 1, verbose = TRUE,
                         cache_dir = NULL, ...) {
    train_calls$n <- train_calls$n + 1L
    model <- list()
    attr(model, "backend") <- "lightgbm"
    attr(model, "feature_names") <- covariates
    model
  }
  mock_predict <- function(model, newdata, verbose = FALSE, ...) {
    10 + 4 * newdata$w + 0.5 * newdata$t2m
  }
  orig_train <- get("nm_train_model", envir = asNamespace("normet"))
  orig_predict <- get("nm_predict_lgb", envir = asNamespace("normet"))
  assignInNamespace("nm_train_model", mock_train, ns = "normet")
  assignInNamespace("nm_predict_lgb", mock_predict, ns = "normet")
  on.exit({
    assignInNamespace("nm_train_model", orig_train, ns = "normet")
    assignInNamespace("nm_predict_lgb", orig_predict, ns = "normet")
  }, add = TRUE)

  cf <- nm_crossfit_normalise(
    df, target = "pm", covariates = c("w", "t2m"),
    variables_resample = c("w", "t2m"),
    n_splits = 3, embargo = 4, n_samples = 10, seed = 12,
    n_cores = 1, paired = "additive"
  )
  expect_s3_class(cf, "nm_crossfit_result")
  expect_equal(nrow(cf$normalised), n)
  expect_setequal(as.character(cf$oof_metrics$fold), c("0", "1", "2", "all"))
  expect_length(cf$fold_models, 3)
  expect_equal(train_calls$n, 3)
  expect_equal(
    sum(cf$oof_metrics$n_test[cf$oof_metrics$fold != "all"]), n
  )
  expect_true(all(c("date", "observed", "normalised", "factual",
    "weather_effect", "paired", "fold") %in% colnames(cf$normalised)))
  expect_true(all(c("fold", "n_train", "n_test", "test_start", "test_end") %in%
    colnames(cf$oof_metrics)))
  expect_equal(cf$paired_mode, "additive")
  # Every row is predicted out of fold exactly once.
  expect_equal(nrow(cf$normalised), length(unique(cf$normalised$date)))

  # Log scale with smearing: one positive factor per fold.
  mock_predict_log <- function(model, newdata, verbose = FALSE, ...) {
    3 + 0.1 * newdata$w
  }
  assignInNamespace("nm_predict_lgb", mock_predict_log, ns = "normet")
  cf_log <- nm_crossfit_normalise(
    transform(df, pm = pmax(pm, 1)),
    target = "pm", covariates = c("w", "t2m"),
    n_splits = 3, embargo = 4, log_transform = TRUE,
    back_transform = "smearing", n_samples = 5, seed = 3, n_cores = 1
  )
  expect_length(cf_log$smearing_factors, 3)
  expect_true(all(cf_log$smearing_factors > 0))
  expect_output(print(cf), "nm_crossfit_result")
})


test_that("nm_normalise_auto agrees across batch sizes for every log back-transform", {
  skip_if_not_installed("lightgbm")
  set.seed(11)
  n <- 120
  w <- rnorm(n)
  z <- 1.5 + 0.5 * w + 0.3 * rnorm(n)
  df <- data.frame(date = nm_hour_dates(n, "2024-03-01"), value = z, w = w)

  model <- list()
  attr(model, "backend") <- "lightgbm"
  attr(model, "feature_names") <- "w"
  mock_predict <- function(model, newdata, verbose = FALSE, ...) {
    1.5 + 0.5 * newdata$w
  }
  orig_predict <- get("nm_predict_lgb", envir = asNamespace("normet"))
  assignInNamespace("nm_predict_lgb", mock_predict, ns = "normet")
  on.exit(assignInNamespace("nm_predict_lgb", orig_predict, ns = "normet"), add = TRUE)

  for (back_transform in c("arithmetic", "smearing", "geometric")) {
    extra <- if (back_transform == "smearing") list(smearing_factor = 1.15) else list()
    run <- function(batch_size) {
      suppressWarnings(do.call(nm_normalise_auto, c(list(
        df = df, model = model, resample_vars = "w",
        convergence_tol = "0.0001%", batch_size = batch_size,
        max_samples = 40, sampling = "balanced", seed = 9, verbose = FALSE,
        log_transform = TRUE, back_transform = back_transform,
        return_mc_se = TRUE
      ), extra)))
    }
    r10 <- run(10)
    r20 <- run(20)
    expect_equal(r10$best_n, 40)
    expect_setequal(colnames(r10$res), c("date", "observed", "normalised", "mc_se"))
    expect_true(all(is.finite(r10$res$mc_se)))
    expect_true(all(r10$res$mc_se > 0))
    expect_equal(mean(r10$res$normalised), mean(r20$res$normalised), tolerance = 0.05)
  }
})


test_that("log1p back-transforms floor negative predictions at zero across all paths", {
  bt <- normet:::.nm_back_transform_values
  expect_equal(bt(c(-0.5, -0.01, 0, log(2))), c(0, 0, 0, 1), tolerance = 1e-12)
  expect_equal(bt(c(-1.0, NA_real_, 0.5), smearing_factor = 1.1),
    c(0, NA_real_, 1.1 * exp(0.5) - 1), tolerance = 1e-12)

  n <- 12L
  df <- data.frame(
    date = nm_hour_dates(n),
    value = log1p(rep(0.2, n)),
    w = seq(-2, -0.2, length.out = n)
  )
  # Predictor returns negative log1p values everywhere near zero
  neg_pred <- function(newdata) -0.4 + 0.05 * newdata$w

  for (bt_mode in c("geometric", "arithmetic", "smearing")) {
    extra <- if (bt_mode == "smearing") list(smearing_factor = 1.05) else list()
    res <- do.call(nm_engine, c(list(
      df = df, predict_fn = neg_pred, predictors = "w",
      resample_vars = "w", n_samples = 6, seed = 4,
      log_transform = TRUE, back_transform = bt_mode,
      return_quantiles = c(0.1, 0.5, 0.9), paired = "additive"
    ), extra))
    expect_true(all(res$normalised >= 0))
    expect_true(all(res$factual >= 0))
    expect_true(all(res$q100 >= 0 & res$q500 >= 0 & res$q900 >= 0))

    # aggregate = FALSE wide table floors every seed column at zero
    wide <- do.call(nm_engine, c(list(
      df = df, predict_fn = neg_pred, predictors = "w",
      resample_vars = "w", n_samples = 4, seed = 4,
      aggregate = FALSE, log_transform = TRUE, back_transform = bt_mode
    ), extra))
    seed_cols <- setdiff(colnames(wide), c("date", "observed"))
    for (sc in seed_cols) {
      expect_true(all(wide[[sc]] >= 0))
    }
  }

  # Single-pass (no resampled variables) path also floors at zero
  sp <- nm_engine(
    df = df, predict_fn = neg_pred, predictors = "w",
    resample_vars = character(0), n_samples = 4, seed = 4,
    log_transform = TRUE, back_transform = "geometric",
    return_quantiles = c(0.2, 0.8), paired = "additive"
  )
  expect_true(all(sp$normalised >= 0))
  expect_true(all(sp$factual >= 0))
  expect_true(all(sp$q200 >= 0 & sp$q800 >= 0))
})


test_that("colliding quantile column names are rejected upfront", {
  qnames <- normet:::.nm_quantile_column_names
  expect_equal(qnames(c(0.025, 0.5, 0.975)), c("q025", "q500", "q975"))
  expect_equal(qnames(c(0.5, 0.5)), c("q500", "q500"))
  expect_error(qnames(c(0.05, 0.0501)), "0\\.05.*0\\.0501.*q050")

  df <- data.frame(date = nm_hour_dates(10), value = 1:10, w = 1:10)
  called <- FALSE
  expect_error(
    nm_engine(
      df, function(nd) { called <<- TRUE; nd$w }, "w",
      resample_vars = "w", n_samples = 2, return_quantiles = c(0.05, 0.0501)
    ),
    "q050"
  )
  expect_false(called)
})


test_that("conditional_on carries non-covariate columns from df onto the default pool", {
  n <- 30L
  df <- data.frame(
    date = nm_hour_dates(n),
    value = seq_len(n),
    w = c(rep(10, 15), rep(100, 15)),
    site_type = c(rep("urban", 15), rep("rural", 15)),
    stringsAsFactors = FALSE
  )
  # Model predictor is only `w`; `site_type` is not a covariate.
  res <- nm_engine(
    df, function(nd) nd$w, "w",
    resample_vars = "w", n_samples = 8, seed = 7,
    conditional_on = list(site_type = "urban")
  )
  expect_equal(res$normalised, rep(10, n), tolerance = 1e-12)

  # When an explicit resample_df is supplied without the column, it errors clearly.
  expect_error(
    nm_engine(
      df, function(nd) nd$w, "w",
      resample_vars = "w", resample_df = df[, c("date", "w")],
      n_samples = 4, conditional_on = list(site_type = "urban")
    ),
    "site_type"
  )
})


test_that(".nm_draw_rows refuses replace = FALSE when pool is shorter than frame", {
  err <- tryCatch(
    normet:::.nm_draw_rows(0, 42, n_pool = 5L, n_rows = 12L, replace = FALSE),
    error = function(e) e
  )
  expect_s3_class(err, "nm_config_error")
  expect_match(conditionMessage(err), "5")
  expect_match(conditionMessage(err), "12")

  df <- data.frame(
    date = nm_hour_dates(12),
    value = seq_len(12),
    w = seq_len(12),
    tag = c(rep("keep", 5), rep("drop", 7)),
    stringsAsFactors = FALSE
  )
  err_eng <- tryCatch(
    nm_engine(
      df, function(nd) nd$w, "w",
      resample_vars = "w", n_samples = 2, replace = FALSE,
      conditional_on = list(tag = "keep")
    ),
    error = function(e) e
  )
  expect_s3_class(err_eng, "nm_config_error")
  expect_match(conditionMessage(err_eng), "5.*12")
})
