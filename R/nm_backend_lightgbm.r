#' Encode Factor/Character Predictors for lightgbm
#'
#' Converts factor/character predictor columns to 0-based integer codes, as
#' required by lightgbm's `categorical_feature`. Returns the resulting
#' numeric matrix together with the level mapping used, so the identical
#' encoding can be reapplied to new data at prediction time.
#'
#' @keywords internal
nm_lgb_encode_predictors <- function(df, predictors) {
  df <- as.data.frame(df)
  x_df <- df[, predictors, drop = FALSE]
  factor_levels <- list()

  for (p in predictors) {
    col <- x_df[[p]]
    if (is.factor(col) || is.character(col)) {
      lv <- if (is.factor(col)) levels(col) else sort(unique(as.character(col)))
      factor_levels[[p]] <- lv
      x_df[[p]] <- as.integer(factor(as.character(col), levels = lv)) - 1L
    }
  }

  list(x = as.matrix(x_df), factor_levels = factor_levels)
}


#' Apply a Stored lightgbm Factor Encoding to New Data
#'
#' Re-applies the factor/character -> integer code mapping produced by
#' \code{nm_lgb_encode_predictors()} during training, ensuring train and
#' predict time use identical category codes. Levels not seen during
#' training are mapped to \code{NA} (and later set to 0).
#'
#' @keywords internal
nm_lgb_apply_encoding <- function(df, predictors, factor_levels) {
  df <- as.data.frame(df)
  x_df <- df[, predictors, drop = FALSE]

  for (p in names(factor_levels)) {
    if (p %in% predictors) {
      x_df[[p]] <- as.integer(factor(as.character(x_df[[p]]), levels = factor_levels[[p]])) - 1L
    }
  }

  as.matrix(x_df)
}


# Adaptive tree-training thread count (mirrors normet-py's auto_train_threads).
# On small-to-medium records (< 25k rows and n*p < 500k) OpenMP barrier
# synchronisation dominates histogram work, so 1 thread avoids stall.
.nm_auto_train_threads <- function(n_rows, n_cols, n_cores = NULL) {
  n_rows <- as.numeric(n_rows)[1]
  n_cols <- max(1, as.numeric(n_cols)[1])
  if (!is.null(n_cores)) {
    nc <- suppressWarnings(as.integer(n_cores)[1])
    if (!is.na(nc) && nc > 0L) {
      if (nzchar(Sys.getenv("_R_CHECK_LIMIT_CORES_"))) {
        nc <- min(nc, 2L)
      }
      return(as.integer(nc))
    }
  }
  avail <- max(1L, .nm_available_cores() - 1L)
  threads <- if (n_rows < 25000 && n_rows * n_cols < 500000) {
    1L
  } else if (n_rows < 100000) {
    max(1L, min(avail, 4L))
  } else {
    max(1L, min(avail, 8L))
  }
  if (nzchar(Sys.getenv("_R_CHECK_LIMIT_CORES_"))) {
    threads <- min(threads, 2L)
  }
  as.integer(threads)
}


#' Train a Model Using lightgbm with Random Hyperparameter Search
#'
#' Performs automatic model training with random hyperparameter search and
#' cross-validation, similar in spirit to H2O AutoML but using lightgbm
#' in-process (no JVM overhead).
#'
#' @param df Training data frame or data.table.
#' @param target Target column name. Default \code{"value"}.
#' @param covariates Character vector of feature column names. Factor/character
#'   columns (e.g. \code{"weekday"}) are automatically encoded as categorical
#'   features for lightgbm.
#' @param model_config Optional list. Supported keys:
#'   \itemize{
#'     \item \code{n_trials} — number of random search trials (default 50).
#'     \item \code{cv_folds} — number of CV folds (default 5).
#'     \item \code{cv_strategy} — \code{"random"} (default), \code{"blocked"}
#'       or \code{"time"}; \code{cv_type} is accepted as the older spelling.
#'     \item \code{cv_embargo} — rows purged around blocked validation folds
#'       where the fold interface allows (default 0).
#'     \item \code{nrounds} — max boosting rounds (default 1000).
#'     \item \code{early_stopping_rounds} (default 20).
#'     \item \code{num_leaves_min}, \code{num_leaves_max} — tree complexity range.
#'     \item \code{learning_rate_min}, \code{learning_rate_max} (default 0.01 – 0.3).
#'     \item \code{objective} — \code{"regression"}/\code{"l2"},
#'       \code{"l1"}/\code{"mae"}, \code{"huber"}, \code{"fair"},
#'       \code{"tweedie"}, \code{"poisson"} or \code{"quantile"} (default
#'       \code{"regression"}); the matching objective metric is used for CV.
#'     \item \code{metric} — override the CV metric (default: the objective's).
#'     \item \code{alpha} — quantile level (default 0.5) or Huber delta.
#'     \item \code{tweedie_variance_power} — in (1, 2) for \code{"tweedie"}.
#'     \item \code{deterministic} — when \code{TRUE}, pin LightGBM's own
#'       seeds and \code{force_col_wise} so repeated fits are reproducible
#'       on one machine (default \code{FALSE}, keeping this window's existing
#'       random-search draws unchanged).
#'   }
#' @param seed Random seed. Default 7654321.
#' @param verbose Logical. Print progress. Default TRUE.
#' @param native_nan Logical. When \code{TRUE}, missing/infinite predictors
#'   are passed to LightGBM as \code{NA} so each split learns a default
#'   direction for them; when \code{FALSE} (default) they are filled with 0.
#' @param sample_weight Optional case weights: a column name in \code{df}, or
#'   a numeric vector of length \code{nrow(df)} (or of the training subset).
#'   Non-finite weights warn and enter the fit as weight 0; negative weights
#'   raise an error.
#' @param n_cores Integer or NULL. Optional CPU thread count for LightGBM.
#'   When \code{NULL} (default), threads are chosen adaptively by record size.
#'
#' @return A lightgbm Booster object with attribute \code{backend = "lightgbm"}.
#' @export
nm_train_lgb <- function(df, target = "value", covariates = NULL,
                         model_config = NULL, seed = 7654321, verbose = TRUE,
                         native_nan = FALSE, sample_weight = NULL,
                         n_cores = NULL) {

  nm_require("lightgbm", hint = "install.packages('lightgbm')")
  log <- nm_get_logger("model.train.lgb")

  # Only the training split may inform the model. nm_prepare_data() marks rows
  # with set = "training"/"testing"; the h2o backend filters internally too, so
  # training on the full frame here would silently leak the test split.
  df_full <- df
  train_mask <- rep(TRUE, nrow(df_full))
  if ("set" %in% colnames(df_full) && any(df_full$set == "training")) {
    train_mask <- df_full$set == "training"
    df <- df_full[train_mask, , drop = FALSE]
  }

  set.seed(seed)

  cfg <- list(
    n_trials = 50, cv_folds = 5, nrounds = 1000, early_stopping_rounds = 20,
    num_leaves_min = NULL, num_leaves_max = NULL,
    learning_rate_min = 0.01, learning_rate_max = 0.3,
    cv_type = "random", cv_strategy = "random", cv_embargo = 0,
    objective = "regression", metric = NULL, alpha = NULL,
    tweedie_variance_power = NULL, deterministic = FALSE,
    native_nan = NULL
  )
  if (!is.null(model_config)) {
    unknown_keys <- setdiff(names(model_config), names(cfg))
    if (length(unknown_keys) > 0L) {
      log$warn(
        "LightGBM backend ignoring unsupported model_config key(s): %s",
        paste(sort(unknown_keys), collapse = ", ")
      )
    }
    cfg <- utils::modifyList(cfg, model_config)
  }
  if (!is.null(cfg$native_nan)) {
    native_nan <- isTRUE(cfg$native_nan)
  }

  n <- nrow(df)
  n_feat <- length(covariates)

  # --- Optional cases weights (aligned to the training rows) ---
  weights_vec <- .nm_resolve_sample_weight(sample_weight, df_full, df, train_mask)

  # --- Objective / metric / deterministic settings ---
  objective_metric <- c(
    regression = "rmse", l2 = "rmse", l1 = "l1", mae = "l1",
    huber = "huber", fair = "fair", tweedie = "tweedie",
    poisson = "poisson", quantile = "quantile"
  )
  obj_req <- tolower(as.character(cfg$objective)[1])
  if (!obj_req %in% names(objective_metric)) {
    stop(
      "Unsupported LightGBM `objective` '", obj_req, "'; expected one of ",
      paste(sort(names(objective_metric)), collapse = ", "), "."
    )
  }
  lgb_objective <- if (obj_req == "mae") "l1" else obj_req
  eval_metric <- if (!is.null(cfg$metric)) {
    tolower(as.character(cfg$metric)[1])
  } else {
    objective_metric[[obj_req]]
  }

  alpha_val <- cfg$alpha
  if (lgb_objective == "quantile" && is.null(alpha_val)) alpha_val <- 0.5
  if (!is.null(alpha_val)) {
    alpha_f <- as.numeric(alpha_val)[1]
    if (lgb_objective == "quantile" && !(alpha_f > 0 && alpha_f < 1)) {
      stop("Quantile `alpha` must be in (0, 1), got ", alpha_f, ".")
    }
    if (lgb_objective == "huber" && alpha_f <= 0) {
      stop("Huber `alpha` must be > 0, got ", alpha_f, ".")
    }
  }
  tweedie_p <- cfg$tweedie_variance_power
  if (!is.null(tweedie_p) &&
    !(as.numeric(tweedie_p)[1] > 1 && as.numeric(tweedie_p)[1] < 2)) {
    stop("`tweedie_variance_power` must be in (1, 2), got ", tweedie_p, ".")
  }
  is_deterministic <- isTRUE(cfg$deterministic)

  # --- CV folds: random, contiguous time blocks, or blocked with embargo ---
  cv_strategy <- tolower(as.character(cfg$cv_strategy)[1])
  cv_type <- tolower(as.character(cfg$cv_type)[1])
  if (!cv_strategy %in% c("auto", "random", "blocked", "time")) {
    stop("Unknown LightGBM `cv_strategy` '", cv_strategy,
      "'; expected 'auto', 'random', 'blocked', or 'time'.")
  }
  if (!is.null(model_config$cv_type)) {
    if (!cv_type %in% c("random", "time")) {
      stop("`cv_type` must be 'random' or 'time', got '", cv_type, "'.")
    }
  } else if (!is.null(model_config$cv_strategy)) {
    cv_type <- if (cv_strategy %in% c("blocked", "time")) "time" else "random"
  } else {
    cv_type <- "random"
  }

  leaves_min <- if (is.null(cfg$num_leaves_min)) max(8L, min(127L, n %/% 20L)) else cfg$num_leaves_min
  leaves_max <- if (is.null(cfg$num_leaves_max)) min(127L, max(16L, n %/% 3L)) else cfg$num_leaves_max
  leaves_max <- max(leaves_min + 1L, leaves_max)

  enc <- nm_lgb_encode_predictors(df, covariates)
  x <- enc$x
  y <- df[[target]]

  if (anyNA(y)) stop("Target column contains NA values.")
  if (isTRUE(native_nan)) {
    x[is.infinite(x)] <- NA_real_
  } else {
    x[!is.finite(x)] <- 0
  }

  cat_features <- names(enc$factor_levels)
  ds_args <- list(
    x, label = y,
    categorical_feature = if (length(cat_features) > 0) cat_features else NULL
  )
  if (!is.null(weights_vec)) ds_args$weight <- weights_vec
  dtrain <- do.call(lightgbm::lgb.Dataset, ds_args)

  # Time-aware internal validation (mirrors the Python flaml `split_type="time"`
  # fix): with cv_type="time", use contiguous time-ordered blocks as CV folds
  # instead of random folds, so model selection is not fooled by temporally
  # leaked random folds on autocorrelated air-quality series. Folds are ordered
  # by `date_unix` when present, otherwise by row order. With
  # cv_strategy="blocked" the same blocks come from nm_blocked_time_cv (its
  # test sets; lightgbm's folds interface cannot express the train-side purge).
  n_folds <- suppressWarnings(as.integer(cfg$cv_folds)[1])
  if (is.na(n_folds) || n_folds < 2L) {
    stop("`cv_folds` must be an integer >= 2, got ", cfg$cv_folds, ".")
  }
  if (n < n_folds) {
    stop(sprintf(
      paste0(
        "`cv_folds`=%d but only %d training row(s) are available; ",
        "%d-fold CV needs at least %d training rows. ",
        "Set model_config$cv_folds <= %d or provide more training rows."
      ),
      n_folds, n, n_folds, n_folds, n
    ))
  }

  folds_arg <- NULL
  if (cv_type == "time") {
    if (identical(cv_strategy, "blocked") && "date" %in% names(df) &&
      inherits(df$date, c("Date", "POSIXt"))) {
      blocked <- nm_blocked_time_cv(
        df, n_splits = n_folds, embargo = cfg$cv_embargo
      )
      folds_arg <- lapply(blocked, function(f) f$test)
    } else {
      ord <- if ("date_unix" %in% names(df)) order(df[["date_unix"]]) else seq_len(n)
      blk <- cut(seq_len(n), breaks = n_folds, labels = FALSE)
      folds_arg <- split(ord, blk)
    }
  }

  threads <- .nm_auto_train_threads(n, n_feat, n_cores = n_cores)

  best_score <- Inf
  best_params <- NULL
  best_nrounds <- cfg$nrounds

  if (verbose) {
    log$info(
      "lightgbm random search: %d trials, %d-fold %s CV, objective=%s, %d predictors, %d rows",
      cfg$n_trials, n_folds, cv_type, lgb_objective, n_feat, n
    )
  }

  for (i in seq_len(cfg$n_trials)) {
    .nm_progress_report(i - 1, cfg$n_trials)

    params <- list(
      objective          = lgb_objective,
      metric             = eval_metric,
      verbosity          = -1,
      feature_pre_filter = FALSE,
      num_threads        = threads,
      num_leaves         = sample(leaves_min:leaves_max, 1L),
      learning_rate    = stats::runif(1, cfg$learning_rate_min, cfg$learning_rate_max),
      min_data_in_leaf = sample(seq(max(3L, min(100L, n %/% 50L)),
        min(500L, max(20L, n %/% 5L))), 1L),
      feature_fraction = stats::runif(1, 0.5, 1.0),
      bagging_fraction = stats::runif(1, 0.5, 1.0),
      bagging_freq     = sample(c(0L, 1L, 5L), 1L),
      lambda_l1        = if (stats::runif(1) < 0.5) 0 else 10^stats::runif(1, -3, 1),
      lambda_l2        = if (stats::runif(1) < 0.5) 0 else 10^stats::runif(1, -3, 1)
    )
    if (!is.null(alpha_val) && lgb_objective %in% c("quantile", "huber")) {
      params$alpha <- as.numeric(alpha_val)[1]
    }
    if (!is.null(tweedie_p) && lgb_objective == "tweedie") {
      params$tweedie_variance_power <- as.numeric(tweedie_p)[1]
    }
    if (is_deterministic) {
      trial_seed <- as.integer(seed) + i * 31L
      params$seed <- trial_seed
      params$bagging_seed <- trial_seed + 1L
      params$feature_fraction_seed <- trial_seed + 2L
      params$data_random_seed <- as.integer(seed)
      params$deterministic <- TRUE
      params$force_col_wise <- TRUE
    }

    cv <- lightgbm::lgb.cv(
      params = params, data = dtrain, nrounds = cfg$nrounds,
      nfold = n_folds, folds = folds_arg,
      early_stopping_rounds = cfg$early_stopping_rounds,
      verbose = -1L
    )

    score <- cv$best_score

    if (score < best_score) {
      best_score <- score
      best_params <- params
      best_nrounds <- cv$best_iter
      if (verbose) {
        log$info("  Trial %d/%d: best %s = %.4f (leaves=%d, lr=%.3f, rounds=%d)",
          i, cfg$n_trials, eval_metric, score, params$num_leaves,
          params$learning_rate, best_nrounds)
      }
    } else if (verbose && i %% 10 == 0) {
      log$info("  Trial %d/%d: %s = %.4f (best = %.4f)",
        i, cfg$n_trials, eval_metric, score, best_score)
    }
  }

  if (verbose) {
    log$info("Training final model (rounds=%d, leaves=%d)", best_nrounds, best_params$num_leaves)
  }

  model <- lightgbm::lightgbm(
    data = dtrain, params = best_params, nrounds = best_nrounds,
    verbose = -1L
  )

  attr(model, "backend") <- "lightgbm"
  attr(model, "feature_names") <- covariates
  attr(model, "factor_levels") <- enc$factor_levels
  attr(model, "native_nan") <- isTRUE(native_nan)
  attr(model, "objective") <- lgb_objective
  model
}


# Resolve and validate finite non-negative sample weights against the
# training rows (the same contract as normet-py's resolve_sample_weight).
.nm_resolve_sample_weight <- function(sample_weight, df_full, df_sub, train_mask) {
  if (is.null(sample_weight)) return(NULL)
  if (is.character(sample_weight) && length(sample_weight) == 1L) {
    if (!sample_weight %in% colnames(df_sub)) {
      stop("sample_weight column '", sample_weight, "' not found in DataFrame.")
    }
    arr <- suppressWarnings(as.numeric(df_sub[[sample_weight]]))
  } else {
    raw <- suppressWarnings(as.numeric(sample_weight))
    if (length(raw) == nrow(df_sub)) {
      arr <- raw
    } else if (length(raw) == nrow(df_full) && length(train_mask) == nrow(df_full)) {
      arr <- raw[train_mask]
    } else {
      stop(
        "sample_weight length (", length(raw), ") does not match training rows (",
        nrow(df_sub), ") or input frame (", nrow(df_full), ")."
      )
    }
  }
  bad <- !is.finite(arr)
  if (any(bad)) {
    warning(sprintf(
      "%d non-finite `sample_weight` value(s) were dropped (given weight 0).",
      sum(bad)
    ), call. = FALSE)
    arr[bad] <- 0.0
  }
  if (any(arr < 0.0)) {
    stop("`sample_weight` must contain non-negative values.", call. = FALSE)
  }
  arr
}


#' Predict Using a lightgbm Model
#'
#' Automatically detects the model's feature names and subsets \code{newdata}
#' to the correct columns, preventing shape mismatches.
#'
#' @param model A lightgbm Booster object.
#' @param newdata Data frame or data.table of predictors.
#' @param verbose Ignored (for API compatibility).
#'
#' @return Numeric vector of predictions.
#' @export
nm_predict_lgb <- function(model, newdata, verbose = FALSE) {
  feat <- attr(model, "feature_names")
  if (is.null(feat)) feat <- model$feature_names
  if (is.null(feat)) stop("Could not detect feature names from lightgbm model.")

  newdata_df <- data.frame(newdata)
  missing <- setdiff(feat, names(newdata_df))
  if (length(missing) > 0L) {
    # The booster is positional: a missing predictor still needs its slot.
    # Leave it NA here so the non-finite fill below routes it down the same
    # zero path training used for an absent value.
    for (m in missing) newdata_df[[m]] <- NA_real_
  }
  newdata_df <- newdata_df[, feat, drop = FALSE]
  factor_levels <- attr(model, "factor_levels")

  x <- if (length(factor_levels) > 0) {
    nm_lgb_apply_encoding(newdata_df, feat, factor_levels)
  } else {
    as.matrix(newdata_df)
  }

  native_nan <- isTRUE(attr(model, "native_nan"))
  if (native_nan) {
    # LightGBM routes NaN down its learned default direction; +/-inf is not a
    # valid input, so map it onto the same channel.
    x[is.infinite(x)] <- NA_real_
  } else {
    x[!is.finite(x)] <- 0
  }
  as.numeric(stats::predict(model, x))
}


#' Save Trained lightgbm Model
#'
#' @description
#' `nm_save_lgb` persists a trained lightgbm Booster, together with its
#' \code{backend} and \code{feature_names} attributes, to disk via
#' \code{saveRDS}. This is the lightgbm-specific implementation.
#'
#' @param model The trained lightgbm Booster object to save.
#' @param path A string specifying the directory path where the model will be saved.
#' @param filename A string specifying the desired filename for the saved model.
#' @param verbose Should the function print log messages? Default is `TRUE`.
#'
#' @return A string indicating the full path of the saved model.
#' @keywords internal
nm_save_lgb <- function(model, path = "./", filename = "automl", verbose = TRUE) {
  log <- nm_get_logger("model.save.lgb")

  path <- normalizePath(path, mustWork = FALSE)
  if (!dir.exists(path)) dir.create(path, recursive = TRUE)

  model_path <- file.path(path, filename)
  saveRDS(model, model_path)

  if (verbose) log$info("lightgbm model saved to: %s", model_path)

  model_path
}


#' Load Saved lightgbm Model
#'
#' \code{nm_load_lgb} loads a previously saved lightgbm model from disk.
#'
#' @param path A string specifying the directory path where the model is saved. Default is './'.
#' @param filename A string specifying the name of the saved model file. Default is 'automl'.
#' @param verbose Should the function print log messages? Default is TRUE.
#'
#' @return The loaded lightgbm Booster object with its "backend" attribute correctly set.
#' @keywords internal
nm_load_lgb <- function(path = "./", filename = "automl", verbose = TRUE) {
  log <- nm_get_logger("model.load.lgb")

  if (file.exists(path) && !dir.exists(path)) {
    model_path <- path
  } else if (is.null(filename) || !nzchar(filename)) {
    stop("File not found at path: '", path, "'", call. = FALSE)
  } else {
    model_path <- file.path(path, filename)
  }
  if (!file.exists(model_path) || dir.exists(model_path)) {
    stop("File not found at path: '", model_path, "'", call. = FALSE)
  }

  if (verbose) log$info("Loading lightgbm model from: %s", model_path)

  model <- readRDS(model_path)
  attr(model, "backend") <- "lightgbm"

  if (verbose) log$info("lightgbm model loaded successfully and 'backend' attribute attached.")

  model
}
