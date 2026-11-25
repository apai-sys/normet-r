# The two meteorological-normalisation options of normet-py's first
# principles v3: Markov-bridge block resampling and zero-mean linear control
# variates. Both are off by default, so every existing result stays
# bit-identical; the tests below exercise the opt-in behaviour and the
# default-preserving contract.

nm_opt_dates <- function(n, start = "2024-01-01") {
  as.POSIXct(start, tz = "UTC") + 3600 * (seq_len(n) - 1L)
}

nm_opt_engine <- function(df, predict_fn, predictors, ...) {
  normet:::.nm_normalise_engine(
    df = df, model = NULL, predictors = predictors, predict_fn = predict_fn,
    verbose = FALSE, n_cores = 1, memory_save = FALSE, ...
  )
}

test_that("an invalid block_mode is refused", {
  df <- data.frame(date = nm_opt_dates(20), value = rnorm(20), w = rnorm(20))
  expect_error(
    nm_opt_engine(df, function(nd) nd$w, "w", resample_vars = "w",
      n_samples = 2, block_mode = "bogus"),
    "`block_mode` must be 'independent' or 'markov'"
  )
  expect_error(
    nm_generate_resampled(df, "w", TRUE, 1, df, block_mode = "bridge"),
    "`block_mode` must be 'independent' or 'markov'"
  )
})

test_that("markov needs block_hours > 1", {
  df <- data.frame(date = nm_opt_dates(20), value = rnorm(20), w = rnorm(20))
  # With NULL or 1 the Markov bridge never engages and the draws would be
  # independent resampling, so the setting must not pass silently.
  expect_error(
    nm_opt_engine(df, function(nd) nd$w, "w", resample_vars = "w",
      n_samples = 2, block_mode = "markov"),
    "needs `block_hours` > 1"
  )
  expect_error(
    nm_opt_engine(df, function(nd) nd$w, "w", resample_vars = "w",
      n_samples = 2, block_mode = "markov", block_hours = 1),
    "needs `block_hours` > 1"
  )
  expect_s3_class(
    nm_opt_engine(df, function(nd) nd$w, "w", resample_vars = "w",
      n_samples = 2, block_mode = "markov", block_hours = 2),
    "data.frame"
  )
  # NULL is the package's spelling of the default; factors and named vectors
  # reduce to the text the engine branches on.
  expect_s3_class(
    nm_opt_engine(df, function(nd) nd$w, "w", resample_vars = "w",
      n_samples = 2, block_mode = NULL),
    "data.frame"
  )
  expect_s3_class(
    nm_opt_engine(df, function(nd) nd$w, "w", resample_vars = "w",
      n_samples = 2, block_mode = factor("markov"), block_hours = 2),
    "data.frame"
  )
})

test_that("the pipelines refuse markov without block_hours > 1", {
  df <- data.frame(
    date = nm_opt_dates(96),
    value = 2 + sin(seq_len(96) / 5),
    t2m = cos(seq_len(96) / 7)
  )
  expect_error(
    nm_do_all(df, target = "value", covariates = "t2m", n_samples = 2,
      block_mode = "markov", verbose = FALSE),
    "needs `block_hours` > 1"
  )
  expect_error(
    nm_do_all_unc(df, target = "value", covariates = "t2m", n_samples = 2,
      n_models = 1, block_mode = "markov", verbose = FALSE),
    "needs `block_hours` > 1"
  )
  expect_error(
    nm_crossfit_normalise(df, covariates = "t2m", n_splits = 2,
      block_mode = "markov"),
    "needs `block_hours` > 1"
  )
})

test_that("the pipelines forward markov and control variates", {
  df <- data.frame(
    date = nm_opt_dates(96),
    value = 2 + sin(seq_len(96) / 5),
    t2m = cos(seq_len(96) / 7)
  )
  base <- list(
    df = df,
    target = "value",
    covariates = "t2m",
    n_splits = 2,
    embargo = 0,
    n_samples = 10,
    block_hours = 2,
    seed = 42,
    verbose = FALSE
  )
  indep <- do.call(nm_crossfit_normalise, base)
  markov <- do.call(nm_crossfit_normalise, c(base, list(block_mode = "markov")))
  expect_false(identical(indep$normalised$normalised, markov$normalised$normalised))
  cv <- do.call(nm_crossfit_normalise, c(base, list(control_variates = TRUE)))
  expect_false(identical(indep$normalised$normalised, cv$normalised$normalised))

  # The pipeline's own cross-fit branch must carry the same options.
  cf <- nm_do_all(df, target = "value", covariates = "t2m", cross_fit = TRUE,
    cv_folds = 2, embargo = 0, n_samples = 10, block_hours = 2, seed = 42,
    verbose = FALSE)
  cf_markov <- nm_do_all(df, target = "value", covariates = "t2m", cross_fit = TRUE,
    cv_folds = 2, embargo = 0, n_samples = 10, block_hours = 2, seed = 42,
    block_mode = "markov", verbose = FALSE)
  expect_false(identical(cf$res$normalised, cf_markov$res$normalised))

  # The uncertainty pipeline's block-bootstrap branch calls nm_normalise
  # directly; its legacy branch goes through nm_do_all.
  unc <- nm_do_all_unc(df, target = "value", covariates = "t2m", n_models = 1,
    n_samples = 10, block_hours = 2, block_length = 4, seed = 42,
    unc_method = "block_bootstrap", verbose = FALSE)
  unc_markov <- nm_do_all_unc(df, target = "value", covariates = "t2m", n_models = 1,
    n_samples = 10, block_hours = 2, block_length = 4, seed = 42,
    unc_method = "block_bootstrap", block_mode = "markov", verbose = FALSE)
  expect_false(identical(unc$res$normalised, unc_markov$res$normalised))
})

test_that("block draws keep contiguous blocks inside the pool", {
  n_pool <- 60L
  n_rows <- 100L
  b_len <- 7L
  idx <- normet:::.nm_draw_rows_block(0, 42, n_pool, n_rows, b_len)

  expect_length(idx, n_rows)
  expect_true(all(idx >= 1L & idx <= n_pool))
  blocks <- split(idx, ceiling(seq_along(idx) / b_len))
  for (blk in blocks) {
    expect_lte(length(blk), b_len)
    expect_true(all(diff(blk) %% n_pool == 1))
  }
  expect_equal(length(blocks[[1]]), b_len)
  # The block starts are independent draws, so identical seeds replay and a
  # different seed moves the blocks.
  expect_identical(idx, normet:::.nm_draw_rows_block(0, 42, n_pool, n_rows, b_len))
  expect_false(identical(idx, normet:::.nm_draw_rows_block(0, 43, n_pool, n_rows, b_len)))

  # Through the resampling entry point the drawn values are pool values.
  df <- data.frame(date = nm_opt_dates(30), value = rnorm(30), w = rnorm(30))
  pool <- data.frame(w = seq_len(24))
  out <- nm_generate_resampled(df, "w", TRUE, 3, pool, block_hours = 5)
  expect_true(all(out$w %in% pool$w))
  expect_identical(out$w, nm_generate_resampled(df, "w", TRUE, 3, pool, block_hours = 5)$w)
})

test_that("the Markov bridge is deterministic and reduces seam jumps", {
  set.seed(77)
  n_pool <- 1000L
  t <- seq(0, 20 * pi, length.out = n_pool)
  pool <- cbind(sin(t), cos(t)) + 0.05 * matrix(rnorm(2 * n_pool), n_pool, 2)
  z_pool <- normet:::.nm_standardize_pool_matrix(pool)
  expect_false(is.null(z_pool))

  b_len <- 20L
  n_rows <- 400L
  idx_ind <- normet:::.nm_draw_rows_block(
    0, 42, n_pool, n_rows, b_len, block_mode = "independent"
  )
  idx_mkv <- normet:::.nm_draw_rows_block(
    0, 42, n_pool, n_rows, b_len, z_pool = z_pool, block_mode = "markov"
  )
  # Deterministic given the seed, and distinct from the independent draw.
  expect_identical(
    idx_mkv,
    normet:::.nm_draw_rows_block(
      0, 42, n_pool, n_rows, b_len, z_pool = z_pool, block_mode = "markov"
    )
  )
  expect_false(identical(idx_ind, idx_mkv))

  # Seams are the first rows of blocks two, three, ...: the bridge chooses a
  # start near the previous block's end, so the normalised jump is smaller.
  seams <- seq(b_len + 1L, n_rows, by = b_len)
  jump <- function(idx) {
    d <- z_pool[idx[seams], , drop = FALSE] - z_pool[idx[seams - 1L], , drop = FALSE]
    mean(sqrt(rowSums(d^2)))
  }
  expect_lt(jump(idx_mkv), 0.6 * jump(idx_ind))

  # Without a pool matrix the bridge falls back to the independent draw.
  expect_identical(
    normet:::.nm_draw_rows_block(0, 42, n_pool, n_rows, b_len, block_mode = "markov"),
    idx_ind
  )
})

test_that("control variates leave the default draw path unchanged", {
  set.seed(7)
  n <- 120L
  df <- data.frame(
    date = nm_opt_dates(n),
    value = 10 + 2 * sin(seq_len(n) / 10) + rnorm(n, 0, 0.2),
    w = rnorm(n),
    q = runif(n, 0, 2)
  )
  pred <- function(newdata) 2 + 3 * newdata$w - 1.5 * newdata$q
  run <- function(...) {
    nm_opt_engine(
      df, pred, c("w", "q"), resample_vars = c("w", "q"),
      n_samples = 80, seed = 11, return_mc_se = TRUE, return_quantiles = c(0.1, 0.9), ...
    )
  }
  base <- run()
  explicit <- run(control_variates = FALSE, block_mode = "independent")
  expect_identical(base, explicit)
  expect_true(all(c("date", "observed", "normalised", "mc_se", "q100", "q900") %in%
    names(base)))
})

test_that("control variates cut Monte-Carlo variance without changing the mean", {
  set.seed(7)
  n <- 120L
  df <- data.frame(
    date = nm_opt_dates(n),
    value = 10 + 2 * sin(seq_len(n) / 10) + rnorm(n, 0, 0.2),
    w = rnorm(n),
    q = runif(n, 0, 2)
  )
  # A deterministic linear response: the fitted control variate is exact, so
  # every adjusted draw collapses onto the pool expectation.
  pred <- function(newdata) 2 + 3 * newdata$w - 1.5 * newdata$q
  run <- function(...) {
    nm_opt_engine(
      df, pred, c("w", "q"), resample_vars = c("w", "q"),
      n_samples = 120, seed = 11, return_mc_se = TRUE, ...
    )
  }
  base <- run()
  cv <- run(control_variates = TRUE)

  expect_identical(names(cv), names(base))
  expect_lt(median(cv$mc_se), 0.1 * median(base$mc_se))
  expect_lt(abs(mean(cv$normalised) - mean(base$normalised)), 0.05)
  expected <- 2 + 3 * mean(df$w) - 1.5 * mean(df$q)
  expect_lt(max(abs(cv$normalised - expected)), 0.05)

  # The quantile bands follow the same adjusted draws, so they stay ordered
  # and centred on the adjusted level.
  q <- nm_opt_engine(
    df, pred, c("w", "q"), resample_vars = c("w", "q"),
    n_samples = 40, seed = 11, control_variates = TRUE,
    return_quantiles = c(0.1, 0.5, 0.9)
  )
  expect_true(all(q$q100 <= q$q500 + 1e-9))
  expect_true(all(q$q500 <= q$q900 + 1e-9))
  expect_lt(max(abs(q$q500 - expected)), 0.05)
})

test_that("the new options join the normalise cache key", {
  # nm_normalise_lgb() requires lightgbm before it predicts, even when the
  # prediction is mocked below.
  skip_if_not_installed("lightgbm")

  df <- data.frame(
    date = nm_opt_dates(24),
    value = rnorm(24),
    w = rnorm(24)
  )
  model <- list()
  attr(model, "backend") <- "lightgbm"
  attr(model, "feature_names") <- "w"

  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  local_mocked_bindings(nm_predict_lgb = function(model, newdata, verbose = FALSE, ...) {
    calls$n <- calls$n + 1L
    2 + 3 * newdata$w
  })

  cache_dir <- file.path(tempdir(), paste0("nmcache_opts_", as.integer(runif(1, 1, 1e8))))
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)

  run <- function(...) {
    nm_normalise(
      df, model, cache_dir = cache_dir, verbose = FALSE,
      resample_vars = "w", n_samples = 4, seed = 1, n_cores = 1, ...
    )
  }

  first <- run()
  cached <- calls$n
  expect_identical(run(), first)
  expect_identical(calls$n, cached)

  # A non-default control_variates must not be served from the default key.
  run(control_variates = TRUE)
  expect_gt(calls$n, cached)
  cv_cached <- calls$n
  run(control_variates = TRUE)
  expect_identical(calls$n, cv_cached)

  # Same for block_mode at equal block_hours.
  run(block_hours = 2)
  block_cached <- calls$n
  run(block_hours = 2, block_mode = "markov")
  expect_gt(calls$n, block_cached)
})

test_that("nm_normalise runs with the new options and returns the usual columns", {
  skip_if_not_installed("lightgbm")

  set.seed(42)
  n <- 60L
  df <- data.frame(
    date = seq(as.POSIXct("2020-01-01", tz = "UTC"), by = "day", length.out = n),
    value = 10 + 2 * sin(2 * pi * seq_len(n) / 30) + rnorm(n, 0, 0.5),
    temp = 15 + 5 * sin(2 * pi * seq_len(n) / 30) + rnorm(n, 0, 1),
    ws = 3 + 2 * sin(2 * pi * seq_len(n) / 30) + rnorm(n, 0, 0.5)
  )
  build <- nm_build_model(
    df, target = "value", covariates = c("temp", "ws"),
    model_config = list(n_trials = 3, cv_folds = 2), seed = 42, verbose = FALSE
  )
  run <- function(n_samples = 12, ...) {
    nm_normalise(
      build$df_prep, build$model, resample_vars = c("temp", "ws"),
      n_samples = n_samples, seed = 5, verbose = FALSE, ...
    )
  }

  base <- run()
  cv <- run(control_variates = TRUE)
  expect_s3_class(cv, "data.frame")
  expect_identical(names(cv), names(base))
  expect_true(all(c("date", "observed", "normalised") %in% names(cv)))
  expect_true(all(is.finite(cv$normalised)))

  block <- run(n_samples = 6, block_hours = 3, block_mode = "markov")
  expect_identical(names(block), names(base))
  expect_true(all(is.finite(block$normalised)))
})

test_that("stratified control variates use the per-stratum pool expectation", {
  # Two strata whose pool means are far apart. With an exactly linear
  # response every adjusted draw collapses onto the conditional pool
  # expectation E[w | stratum], not the global pool mean.
  set.seed(31)
  n <- 120L
  n_pool <- 80L
  df <- data.frame(
    date = nm_opt_dates(n),
    value = rnorm(n),
    w = rnorm(n),
    regime = rep(c("clean", "dust"), each = n / 2)
  )
  pool <- data.frame(
    w = c(rnorm(n_pool / 2, 1, 0.2), rnorm(n_pool / 2, 9, 0.2)),
    regime = rep(c("clean", "dust"), each = n_pool / 2)
  )
  pred <- function(newdata) 2 + 3 * newdata$w
  res <- nm_opt_engine(
    df, pred, "w",
    resample_vars = "w", resample_df = pool, stratify_by = "regime",
    n_samples = 40, seed = 11, control_variates = TRUE
  )

  mu_clean <- mean(pool$w[pool$regime == "clean"])
  mu_dust <- mean(pool$w[pool$regime == "dust"])
  expected <- ifelse(df$regime == "clean", 2 + 3 * mu_clean, 2 + 3 * mu_dust)
  expect_equal(res$normalised, expected, tolerance = 1e-3)

  # The conditional expectations differ from the global-pool-mean answer by
  # far more than the tolerance: the old all-global mu_col cannot pass.
  global <- 2 + 3 * mean(pool$w)
  expect_gt(min(abs(expected - global)), 10)
  expect_gt(min(abs(res$normalised - global)), 10)
})

test_that("a caller-supplied cluster keeps the serial scheme for block draws", {
  set.seed(21)
  n <- 96L
  df <- data.frame(date = nm_opt_dates(n), value = rnorm(n), w = rnorm(n))
  pred <- function(newdata) 2 + 3 * newdata$w
  run <- function(cl = NULL) {
    nm_opt_engine(
      df, pred, "w", resample_vars = "w", n_samples = 24, seed = 9,
      block_hours = 4, block_mode = "markov", return_mc_se = TRUE, cl = cl
    )
  }

  serial <- run()
  cl <- tryCatch(parallel::makeCluster(2), error = function(e) NULL)
  skip_if(is.null(cl), "could not start a PSOCK cluster")
  on.exit({
    parallel::stopCluster(cl)
    foreach::registerDoSEQ()
  }, add = TRUE)

  # A block/Markov draw is a serial scheme, so the caller's cluster must not
  # divert it to the iid foreach path (which used to drop block_hours).
  expect_identical(run(cl), serial)
  # The block structure is real: it differs from the plain iid draw.
  iid <- nm_opt_engine(
    df, pred, "w", resample_vars = "w", n_samples = 24, seed = 9,
    return_mc_se = TRUE
  )
  expect_false(isTRUE(all.equal(serial, iid)))
})

test_that("a factor pool column is dropped from the z-scored Markov pool", {
  set.seed(5)
  pool <- data.frame(
    w = rnorm(40),
    regime = factor(rep(c("clean", "dust"), length.out = 40)),
    q = runif(40)
  )
  z <- normet:::.nm_standardize_pool_matrix(pool)
  expect_equal(ncol(z), 2L)
  expect_identical(colnames(z), c("w", "q"))

  z_w <- (pool$w - mean(pool$w)) / sqrt(mean((pool$w - mean(pool$w))^2))
  z_q <- (pool$q - mean(pool$q)) / sqrt(mean((pool$q - mean(pool$q))^2))
  expect_equal(unname(z[, 1]), z_w)
  expect_equal(unname(z[, 2]), z_q)

  # Python coerces numeric-looking labels back to numbers and keeps them;
  # only a genuinely non-numeric factor is dropped.
  num_factor <- data.frame(code = factor(c("1", "2", "3", "4")), w = c(1, 2, 3, 4))
  z_num <- normet:::.nm_standardize_pool_matrix(num_factor)
  expect_equal(ncol(z_num), 2L)
  expect_identical(colnames(z_num), c("code", "w"))

  # A pool with no numeric column at all has no distance axis.
  expect_null(normet:::.nm_standardize_pool_matrix(
    data.frame(regime = factor(c("a", "b")), tag = factor(c("x", "y")))
  ))
})
