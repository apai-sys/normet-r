test_that("nm_train_lgb trains a model and predictions work", {
  skip_if_not_installed("lightgbm")

  set.seed(42)
  n <- 100
  df <- data.frame(
    date = seq(as.POSIXct("2020-01-01", tz = "UTC"), by = "day", length.out = n),
    value = 10 + 2 * sin(2 * pi * 1:n / 30) + rnorm(n, 0, 0.5),
    x1 = rnorm(n, 5, 1),
    x2 = rnorm(n, 20, 3)
  )
  df <- nm_process_date(df, verbose = FALSE)
  df <- normet:::nm_add_date_variables(data.table::as.data.table(df))
  data.table::setDF(df)

  model <- nm_train_lgb(
    df = df,
    target = "value",
    covariates = c("x1", "x2"),
    model_config = list(n_trials = 5, cv_folds = 2),
    seed = 42,
    verbose = FALSE
  )

  expect_true(inherits(model, "lgb.Booster"))
  expect_equal(attr(model, "backend"), "lightgbm")

  feat <- nm_extract_features(model)
  expect_equal(feat, c("x1", "x2"))

  preds <- nm_predict(model, df, verbose = FALSE)
  expect_length(preds, n)
  expect_true(is.numeric(preds))
})

test_that("nm_train_lgb handles factor predictors (weekday) without degenerating", {
  skip_if_not_installed("lightgbm")

  set.seed(42)
  n <- 200
  df <- data.frame(
    date = seq(as.POSIXct("2020-01-01", tz = "UTC"), by = "day", length.out = n),
    value = 10 + 2 * sin(2 * pi * 1:n / 30) + rnorm(n, 0, 0.5),
    x1 = rnorm(n, 5, 1),
    x2 = rnorm(n, 20, 3)
  )
  df <- nm_process_date(df, verbose = FALSE)
  df <- normet:::nm_add_date_variables(data.table::as.data.table(df))
  data.table::setDF(df)

  predictors <- c("x1", "x2", "weekday")

  model <- nm_train_lgb(
    df = df,
    target = "value",
    covariates = predictors,
    model_config = list(n_trials = 2, cv_folds = 2, num_leaves_min = 5, num_leaves_max = 15),
    seed = 42,
    verbose = FALSE
  )

  expect_equal(attr(model, "factor_levels")$weekday, levels(df$weekday))

  preds <- nm_predict(model, df, verbose = FALSE)
  expect_length(preds, n)
  expect_true(is.numeric(preds))
  expect_true(length(unique(preds)) > 1)
})

test_that("nm_normalise works with lightgbm model", {
  skip_if_not_installed("lightgbm")

  set.seed(42)
  n <- 50
  df <- data.frame(
    date = seq(as.POSIXct("2020-01-01", tz = "UTC"), by = "day", length.out = n),
    value = 10 + 2 * sin(2 * pi * 1:n / 30) + rnorm(n, 0, 0.5),
    temp = 15 + 5 * sin(2 * pi * 1:n / 30) + rnorm(n, 0, 1),
    ws = 3 + 2 * sin(2 * pi * 1:n / 30) + rnorm(n, 0, 0.5)
  )

  result <- nm_build_model(
    df, target = "value",
    covariates = c("temp", "ws"),
    model_config = list(n_trials = 5, cv_folds = 2),
    seed = 42, verbose = FALSE
  )

  class_before <- class(result$df_prep)

  norm <- nm_normalise(
    df = result$df_prep,
    model = result$model,
    resample_vars = c("temp", "ws"),
    n_samples = 20, aggregate = TRUE,
    verbose = FALSE
  )

  expect_s3_class(norm, "data.frame")
  expect_true(all(c("date", "observed", "normalised") %in% names(norm)))
  expect_true(all(is.finite(norm$normalised)))

  # nm_normalise must not mutate the caller's df_prep in place (e.g. via
  # data.table::setDT(), which would silently turn it into a data.table).
  expect_equal(class(result$df_prep), class_before)

  # And df_prep must remain usable by other functions afterwards.
  pdp <- nm_pdp(result$df_prep, result$model, var_list = c("temp"), verbose = FALSE)
  expect_s3_class(pdp, "data.frame")
})

test_that("nm_pdp works with lightgbm model", {
  skip_if_not_installed("lightgbm")

  set.seed(42)
  n <- 100
  df <- data.frame(
    date = seq(as.POSIXct("2020-01-01", tz = "UTC"), by = "day", length.out = n),
    value = 10 + 2 * sin(2 * pi * 1:n / 30) + rnorm(n, 0, 0.5),
    temp = 15 + 5 * sin(2 * pi * 1:n / 30) + rnorm(n, 0, 1),
    ws = 3 + 2 * sin(2 * pi * 1:n / 30) + rnorm(n, 0, 0.5)
  )

  result <- nm_build_model(
    df, target = "value",
    covariates = c("temp", "ws"),
    model_config = list(n_trials = 5, cv_folds = 2),
    seed = 42, verbose = FALSE
  )

  pdp <- nm_pdp(
    df, result$model, var_list = c("temp"),
    training_only = FALSE, verbose = FALSE
  )

  expect_s3_class(pdp, "data.frame")
  expect_true(all(c("variable", "value", "pdp_mean") %in% names(pdp)))
  expect_true("temp" %in% pdp$variable)
})

test_that("nm_pdp gives a factor (weekday) its levels as codes", {
  skip_if_not_installed("lightgbm")

  set.seed(42)
  n <- 24 * 28
  dates <- seq(as.POSIXct("2020-01-06", tz = "UTC"), by = "hour", length.out = n)
  df <- data.frame(
    date = dates,
    value = 10 + 3 * (as.POSIXlt(dates)$wday %in% c(0, 6)) + rnorm(n, 0, 0.5),
    temp = rnorm(n, 15, 3)
  )
  result <- nm_build_model(
    df, target = "value",
    covariates = c("temp", "weekday"),
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 20),
    seed = 42, verbose = FALSE
  )
  pdp <- nm_pdp(result$df_prep, result$model, var_list = c("weekday", "temp"),
                n_cores = 1, verbose = FALSE)
  wk <- pdp[pdp$variable == "weekday", ]
  expect_equal(wk$value, 1:7)  # 1 = Mon ... 7 = Sun
  expect_true(all(is.finite(wk$pdp_mean)))
  expect_true("temp" %in% pdp$variable)
})

test_that("nm_run_scm works with mlscm backend using lightgbm", {
  skip_if_not_installed("lightgbm")

  set.seed(42)
  dates <- seq(as.Date("2020-01-01"), as.Date("2020-01-30"), by = "day")
  units <- c("Treated", "C1", "C2", "C3")
  grid <- expand.grid(date = dates, code = units, stringsAsFactors = FALSE)

  grid$outcome <- 0
  grid$outcome[grid$code == "C1"] <- 10 + sin(1:30)
  grid$outcome[grid$code == "C2"] <- 8 + cos(1:30)
  grid$outcome[grid$code == "C3"] <- 12 + stats::rnorm(30, 0, 0.5)
  grid$outcome[grid$code == "Treated"] <-
    0.6 * grid$outcome[grid$code == "C1"] +
    0.4 * grid$outcome[grid$code == "C2"] +
    stats::rnorm(30, sd = 0.1)

  res <- nm_run_scm(
    df = grid,
    date_col = "date",
    outcome_col = "outcome",
    unit_col = "code",
    treated_unit = "Treated",
    donors = c("C1", "C2", "C3"),
    cutoff_date = "2020-01-20",
    scm_backend = "mlscm",
    model_config = list(n_trials = 3, cv_folds = 2),
    verbose = FALSE
  )

  expect_true(is.data.frame(res))
  expect_true(all(c("date", "observed", "synthetic", "effect") %in% names(res)))
  expect_true(all(is.finite(res$synthetic)))
})

test_that("nm_extract_features detects lightgbm model", {
  skip_if_not_installed("lightgbm")

  set.seed(42)
  n <- 50
  df <- data.frame(
    date = seq(as.POSIXct("2020-01-01", tz = "UTC"), by = "day", length.out = n),
    value = rnorm(n, 10, 1),
    a = rnorm(n), b = rnorm(n), c = rnorm(n)
  )

  result <- nm_build_model(
    df, target = "value",
    covariates = c("a", "b", "c"),
    model_config = list(n_trials = 3, cv_folds = 2),
    seed = 42, verbose = FALSE
  )

  feat <- nm_extract_features(result$model)
  expect_equal(sort(feat), sort(c("a", "b", "c")))
})

test_that("nm_feature_importance reads a LightGBM booster's gain", {
  skip_if_not_installed("lightgbm")
  covariates <- c("ws", "wd", "temp", "RH")
  build <- nm_build_model(
    my1[1:400, c("date", "NO2", covariates)], target = "NO2",
    covariates = c(covariates, "hour"),
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 15,
                        num_leaves_min = 5, num_leaves_max = 15),
    seed = 1, verbose = FALSE
  )
  fi <- nm_feature_importance(build$model)
  expect_equal(names(fi), c("variable", "relative_importance", "scaled_importance", "percentage"))
  expect_setequal(fi$variable, c(covariates, "hour"))
  expect_equal(sum(fi$percentage), 1)
  expect_equal(max(fi$scaled_importance), 1)
  expect_false(is.unsorted(rev(fi$relative_importance)))
})


test_that("sample_weight cleans non-finite values to 0 before prepare_data and rejects negatives", {
  skip_if_not_installed("lightgbm")
  set.seed(19)
  n <- 60L
  df <- data.frame(
    date = seq(as.POSIXct("2024-01-01", tz = "UTC"), by = "hour", length.out = n),
    value = 20 + rnorm(n, 0, 2),
    ws = runif(n, 1, 8),
    temp = rnorm(n, 15, 3)
  )
  w <- seq(0.5, 2.0, length.out = n)
  w[c(2, 10, 20)] <- NA_real_
  w[5] <- Inf
  cfg <- list(n_trials = 1, cv_folds = 2, nrounds = 5)

  seen <- list()
  orig_resolve <- get(".nm_resolve_sample_weight", envir = asNamespace("normet"))
  local_mocked_bindings(
    .nm_resolve_sample_weight = function(sample_weight, df_full, df_sub, train_mask) {
      res <- orig_resolve(sample_weight, df_full, df_sub, train_mask)
      seen[[length(seen) + 1L]] <<- res
      res
    }
  )

  # 1. Numeric vector path through nm_build_model(): warns once, zero-weighted (not median-imputed)
  expect_warning(
    res_vec <- nm_build_model(
      df, target = "value", covariates = c("ws", "temp"),
      split_method = "ts", train_fraction = 0.8,
      model_config = cfg, sample_weight = w, seed = 3, verbose = FALSE
    ),
    "non-finite"
  )
  expect_length(seen, 1L)
  expect_true(all(is.finite(seen[[1L]])))
  expect_equal(seen[[1L]][c(2, 5, 10, 20)], c(0, 0, 0, 0))

  # 2. Named column path through nm_build_model(): also warns and zeros before prepare_data
  df_col <- df
  df_col$wt <- w
  expect_warning(
    res_col <- nm_build_model(
      df_col, target = "value", covariates = c("ws", "temp"),
      split_method = "ts", train_fraction = 0.8,
      model_config = cfg, sample_weight = "wt", seed = 3, verbose = FALSE
    ),
    "non-finite"
  )
  expect_equal(seen[[2L]][c(2, 5, 10, 20)], c(0, 0, 0, 0))
  expect_equal(res_col$df_prep$wt[c(2, 5, 10, 20)], c(0, 0, 0, 0))

  # 3. Direct nm_train_lgb() path agrees: warns and zeros non-finite weights
  prep <- nm_prepare_data(df, "value", c("ws", "temp"), split_method = "ts", verbose = FALSE)
  w_direct <- rep(1.0, nrow(prep))
  w_direct[c(1, 3)] <- c(NA_real_, -Inf)
  expect_warning(
    nm_train_lgb(prep, "value", c("ws", "temp"), model_config = cfg,
      sample_weight = w_direct, verbose = FALSE),
    "non-finite"
  )
  expect_equal(seen[[3L]][c(1, 3)], c(0, 0))

  # 4. Negative weights stop cleanly on both paths
  w_neg <- rep(1.0, n)
  w_neg[4] <- -0.5
  expect_error(
    nm_build_model(df, target = "value", covariates = c("ws", "temp"),
      model_config = cfg, sample_weight = w_neg, verbose = FALSE),
    "non-negative"
  )
  df_neg <- df
  df_neg$wt <- w_neg
  expect_error(
    nm_build_model(df_neg, target = "value", covariates = c("ws", "temp"),
      model_config = cfg, sample_weight = "wt", verbose = FALSE),
    "non-negative"
  )
})


test_that("nm_train_lgb accepts native_nan in model_config without unsupported-key warning", {
  skip_if_not_installed("lightgbm")
  set.seed(5)
  n <- 50L
  df <- data.frame(
    date = seq(as.POSIXct("2024-01-01", tz = "UTC"), by = "hour", length.out = n),
    value = rnorm(n, 10, 1),
    x1 = rnorm(n), x2 = rnorm(n)
  )
  log_lines <- utils::capture.output(
    m <- nm_train_lgb(
      df, "value", c("x1", "x2"),
      model_config = list(n_trials = 1, cv_folds = 2, nrounds = 5, native_nan = TRUE),
      verbose = FALSE
    )
  )
  expect_false(grepl("unsupported model_config", paste(log_lines, collapse = " ")))
  expect_true(isTRUE(attr(m, "native_nan")))
})


test_that("nm_train_lgb errors clearly when training rows are fewer than cv_folds", {
  skip_if_not_installed("lightgbm")
  df <- data.frame(
    date = seq(as.POSIXct("2024-01-01", tz = "UTC"), by = "hour", length.out = 4),
    value = c(1, 2, 3, 4),
    x1 = c(1, 2, 3, 4),
    set = c("training", "training", "training", "testing")
  )
  expect_error(
    nm_train_lgb(
      df, "value", "x1",
      model_config = list(n_trials = 1, cv_folds = 5, nrounds = 5),
      verbose = FALSE
    ),
    "cv_folds.*5.*3"
  )
})


test_that(".nm_auto_train_threads scales by problem size, explicit n_cores and check cap", {
  auto_fn <- normet:::.nm_auto_train_threads
  old_limit <- Sys.getenv("_R_CHECK_LIMIT_CORES_", unset = NA_character_)
  on.exit({
    if (is.na(old_limit)) {
      Sys.unsetenv("_R_CHECK_LIMIT_CORES_")
    } else {
      Sys.setenv("_R_CHECK_LIMIT_CORES_" = old_limit)
    }
  }, add = TRUE)

  Sys.unsetenv("_R_CHECK_LIMIT_CORES_")
  local_mocked_bindings(.nm_available_cores = function() 12L)

  # Small record: 1 thread to avoid OpenMP barrier overhead
  expect_identical(auto_fn(10000L, 10L, NULL), 1L)
  # Medium record (< 100k rows, or >= 25k): capped at 4
  expect_identical(auto_fn(50000L, 10L, NULL), 4L)
  expect_identical(auto_fn(20000L, 30L, NULL), 4L)
  # Large record (>= 100k rows): capped at 8
  expect_identical(auto_fn(150000L, 10L, NULL), 8L)
  # Explicit positive n_cores is honoured verbatim
  expect_identical(auto_fn(1000L, 5L, 3L), 3L)

  # _R_CHECK_LIMIT_CORES_ caps at 2L for both auto and explicit
  Sys.setenv("_R_CHECK_LIMIT_CORES_" = "true")
  expect_identical(auto_fn(150000L, 10L, NULL), 2L)
  expect_identical(auto_fn(1000L, 5L, 6L), 2L)
})


test_that("n_cores forwards through nm_build_model and nm_train_model to LightGBM", {
  skip_if_not_installed("lightgbm")
  set.seed(12)
  n <- 50L
  df <- data.frame(
    date = seq(as.POSIXct("2024-01-01", tz = "UTC"), by = "hour", length.out = n),
    value = 10 + rnorm(n),
    x1 = rnorm(n)
  )
  build <- nm_build_model(
    df, target = "value", covariates = "x1",
    model_config = list(n_trials = 1, cv_folds = 2, nrounds = 5),
    seed = 1, verbose = FALSE, n_cores = 2L
  )
  expect_equal(as.integer(build$model$params$num_threads), 2L)
})
