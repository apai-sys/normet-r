#' Detect Model Backend
#'
#' @param model Trained model object.
#' @return Character string identifying the backend, or NULL if unknown.
#' @keywords internal
nm_detect_backend <- function(model) {
  b <- attr(model, "backend")
  if (is.null(b) && inherits(model, "H2OModel")) b <- "h2o"
  b
}

#' Extract and Sort Feature Names by Importance from a Model
#'
#' \code{nm_extract_features} is a high-level wrapper that extracts feature names from a model.
#' It automatically detects the model backend (e.g., H2O) and dispatches accordingly.
#'
#' @param model The trained model object.
#' @param verbose Should the function print log messages? Default is FALSE.
#' @param ... Additional arguments to be passed to the backend-specific function.
#'
#' @return A vector of feature names (sorted by importance if available, otherwise unsorted).
#' @export
nm_extract_features <- function(model, verbose = FALSE, ...) {

  log <- nm_get_logger("features.extract")

  # 1. Backend Detection + Dispatch
  model_backend <- nm_detect_backend(model)
  if (!is.null(model_backend) && startsWith(model_backend, "h2o")) {
    if (verbose) log$info("Dispatching to backend: %s", model_backend)
    return(nm_extract_features_h2o(model, verbose = verbose, ...))

  } else if (!is.null(model_backend) && model_backend == "lightgbm") {
    feat <- attr(model, "feature_names")
    if (is.null(feat)) feat <- model$feature_names
    if (is.null(feat)) stop("Could not detect feature names from lightgbm model.")
    return(feat)

  } else {
    if (!is.null(attr(model, "names"))) {
      return(attr(model, "names"))
    }

    err_msg <- "Model type not supported or backend could not be determined."
    log$error(err_msg)
    stop(err_msg)
  }
}

#' Extract and Sort Feature Names by Importance from an H2O Model
#'
#' \code{nm_extract_features_h2o} attempts to sort features by importance using `h2o.varimp`.
#' **Robustness**: If the H2O cluster is down (meaning `varimp` is inaccessible),
#' it falls back to the static feature list stored in the model metadata.
#'
#' @param model The trained H2O model object.
#' @param importance_ascending A logical value for sorting order. Default is `FALSE`.
#' @param verbose Should the function print log messages? Default is FALSE.
#'
#' @return A vector of feature names.
#' @export
nm_extract_features_h2o <- function(model, importance_ascending = FALSE, verbose = FALSE) {

  log <- nm_get_logger("features.extract.h2o")
  nm_require("h2o", hint = "install.packages('h2o')")

  if (verbose) log$info("Extracting feature importance from H2O model...")

  # --- Attempt 1: Get Variable Importance (Requires Live Cluster) ---
  # Only try if cluster is up, otherwise we assume the pointer is dead.
  varimp_success <- FALSE
  varimp_df <- NULL

  if (.nm_h2o_up()) {
    tryCatch(
      {
        varimp_obj <- h2o::h2o.varimp(model)
        if (!is.null(varimp_obj)) {
          varimp_df <- as.data.frame(varimp_obj)
          varimp_success <- TRUE
        }
      },
      error = function(e) {
        if (verbose) log$warn("h2o.varimp call failed (Cluster might be reset): %s", e$message)
      })
  }

  # Process Varimp if successful
  if (varimp_success && nrow(varimp_df) > 0) {
    # Handle different column naming conventions
    predictors <- NULL
    scores <- NULL

    if ("variable" %in% names(varimp_df) && "relative_importance" %in% names(varimp_df)) {
      # Standard (GBM, DRF, DL)
      predictors <- varimp_df$variable
      scores <- varimp_df$relative_importance
    } else if ("names" %in% names(varimp_df) && "coefficients" %in% names(varimp_df)) {
      # GLM
      predictors <- varimp_df$names
      scores <- abs(varimp_df$coefficients) # Sort by magnitude
    } else if ("variable" %in% names(varimp_df) && "scaled_importance" %in% names(varimp_df)) {
      # AutoEncoder / other
      predictors <- varimp_df$variable
      scores <- varimp_df$scaled_importance
    }

    if (!is.null(predictors)) {
      # Filter out 'Intercept'
      idx_keep <- predictors != "Intercept"
      predictors <- predictors[idx_keep]
      scores <- scores[idx_keep]

      # Sort
      idx <- order(scores, decreasing = !importance_ascending)
      return(as.character(predictors[idx]))
    }
  }

  # --- Attempt 2: Metadata Fallback (The Safety Net) ---
  # If we are here, either:
  # 1. The model type (e.g. StackedEnsemble) doesn't support varimp.
  # 2. The H2O cluster restarted, so the model object is "dead" (cannot query API),
  #    BUT the R object still holds the metadata we attached in nm_train_h2o.

  if (verbose) log$warn("Variable importance unavailable. Falling back to metadata.")

  # Priority: The explicit attribute we attached (Guaranteed to be correct)
  if (!is.null(attr(model, "names"))) {
    return(attr(model, "names"))
  }

  # Fallback: H2O internal slots (Only works if object structure is intact)
  if (!is.null(model@parameters$x)) return(as.character(model@parameters$x))
  if (!is.null(model@allparameters$x)) return(as.character(model@allparameters$x))

  # Total Failure
  log$warn("Could not extract any feature names from model.")
  return(character(0))
}

#' Extract Feature Importance Table from a Model
#'
#' @description
#' Extracts variable importance values from a trained model and returns a standardized data frame.
#'
#' @param model A trained model object.
#' @param verbose Logical flag to enable progress messages.
#' @param ... Additional arguments passed to the implementation function.
#'
#' @return A data frame containing variables and their importance metrics,
#'   largest first: `variable`, `relative_importance`, `scaled_importance` (relative
#'   to the largest) and `percentage` (a share of the total). For a LightGBM booster
#'   the importance is each feature's total gain (`lightgbm::lgb.importance`); a
#'   feature the booster never split on is listed with zero.
#' @export
nm_feature_importance <- function(model, verbose = FALSE, ...) {
  log <- nm_get_logger("features.importance")

  model_backend <- nm_detect_backend(model)

  if (!is.null(model_backend) && startsWith(model_backend, "h2o")) {
    if (verbose) log$info("Dispatching to H2O backend for feature importance table.")
    return(nm_feature_importance_h2o(model, verbose = verbose, ...))
  } else if (identical(model_backend, "lightgbm")) {
    return(.nm_feature_importance_lgb(model))
  } else {
    err_msg <- "Model type not supported or 'backend' attribute is missing."
    log$error(err_msg)
    stop(err_msg)
  }
}

# A LightGBM booster's importance (total gain per feature), in the H2O table's columns.
.nm_feature_importance_lgb <- function(model) {
  nm_require("lightgbm", hint = "install.packages('lightgbm')")
  imp <- as.data.frame(lightgbm::lgb.importance(model))
  feats <- tryCatch(nm_extract_features(model), error = function(e) character(0))
  gain <- stats::setNames(imp$Gain, imp$Feature)
  vars <- unique(c(imp$Feature, feats))
  rel <- as.numeric(gain[vars])
  rel[is.na(rel)] <- 0
  out <- data.frame(
    variable = vars,
    relative_importance = rel,
    scaled_importance = if (max(rel) > 0) rel / max(rel) else rel,
    percentage = if (sum(rel) > 0) rel / sum(rel) else rel,
    stringsAsFactors = FALSE
  )
  out <- out[order(out$relative_importance, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Extract Feature Importance Table from an H2O Model
#'
#' @description
#' Helper function that interacts with H2O's backend to extract detailed variable importance.
#'
#' @param model A trained H2O model object (class `H2OModel`).
#' @param verbose Logical flag to enable progress messages.
#'
#' @return A data frame containing variables and their importance metrics.
#' @export
nm_feature_importance_h2o <- function(model, verbose = FALSE) {

  log <- nm_get_logger("features.importance.h2o")
  nm_require("h2o", hint = "install.packages('h2o')")

  if (!.nm_h2o_up()) {
    log$error("Cannot extract feature importance table: H2O cluster is down.")
    return(data.frame())
  }

  if (verbose) log$info("Retrieving detailed variable importance from H2O model...")

  imp_obj <- tryCatch(
    {
      h2o::h2o.varimp(model)
    },
    error = function(e) {
      if (verbose) log$warn("h2o.varimp failed: %s", e$message)
      return(NULL)
    })

  if (is.null(imp_obj)) {
    if (verbose) log$warn("No variable importance information found for this model.")
    return(data.frame())
  }

  df_imp <- as.data.frame(imp_obj)

  if (nrow(df_imp) > 0) {
    # Normalize GLM to look like GBM output
    if ("names" %in% colnames(df_imp) && "coefficients" %in% colnames(df_imp)) {
      colnames(df_imp)[colnames(df_imp) == "names"] <- "variable"
      df_imp$scaled_importance <- abs(df_imp$coefficients)

      # Calculate percentage for consistency
      total_imp <- sum(df_imp$scaled_importance, na.rm = TRUE)
      df_imp$percentage <- if (total_imp > 0) df_imp$scaled_importance / total_imp else 0
    }

    # Normalize GBM/DRF to ensure 'variable' and 'scaled_importance' exist
    if ("variable" %in% names(df_imp) && "relative_importance" %in% names(df_imp)) {
      if (!"scaled_importance" %in% names(df_imp)) {
        df_imp$scaled_importance <- df_imp$relative_importance
      }
    }

    # Final Cleanup
    if ("variable" %in% names(df_imp)) {
      df_imp <- df_imp[df_imp$variable != "Intercept", ]

      if ("scaled_importance" %in% names(df_imp)) {
        df_imp <- df_imp[order(df_imp$scaled_importance, decreasing = TRUE), ]
      }
    }
  }

  return(df_imp)
}

#' Extract Predictor Names in the Model's Training Order
#'
#' Unlike \code{\link{nm_extract_features}}, which may reorder names by
#' importance, this returns the predictors in the exact order the model was
#' trained on -- the order prediction expects.
#'
#' @param model A trained model object.
#'
#' @return A character vector of feature names.
#' @export
nm_model_feature_names <- function(model) {
  backend <- nm_detect_backend(model)

  if (!is.null(backend) && startsWith(backend, "h2o")) {
    feat <- attr(model, "names")
    if (is.null(feat)) {
      feat <- tryCatch(as.character(model@allparameters$x), error = function(e) NULL)
    }
    if (is.null(feat) || length(feat) == 0L) {
      stop("H2O model does not expose feature names.")
    }
    return(as.character(feat))
  }

  if (identical(backend, "lightgbm")) {
    feat <- attr(model, "feature_names")
    if (is.null(feat)) feat <- tryCatch(model$feature_names, error = function(e) NULL)
    if (is.null(feat) || length(feat) == 0L) {
      stop("LightGBM model does not expose feature names.")
    }
    return(as.character(feat))
  }

  feat <- attr(model, "feature_names")
  if (is.null(feat)) feat <- attr(model, "names")
  if (is.null(feat) || length(feat) == 0L) {
    stop("Model does not expose feature names.")
  }
  as.character(feat)
}

# Scalar score for nm_permutation_importance (RMSE/MGE/MAE/NSE/R2).
.nm_eval_metric_score <- function(y_pred, y_true, metric_key) {
  ok <- is.finite(y_pred) & is.finite(y_true)
  if (!any(ok)) return(NaN)
  yp <- y_pred[ok]
  yt <- y_true[ok]
  if (metric_key == "RMSE") {
    return(sqrt(mean((yp - yt)^2)))
  }
  if (metric_key %in% c("MGE", "MAE")) {
    return(mean(abs(yp - yt)))
  }
  if (metric_key == "NSE") {
    sst <- sum((yt - mean(yt))^2)
    return(if (sst > 1e-12) 1 - sum((yp - yt)^2) / sst else NaN)
  }
  # R2 (squared Pearson correlation)
  sp <- stats::sd(yp)
  st <- stats::sd(yt)
  if (!is.finite(sp) || !is.finite(st) || sp <= 1e-12 || st <= 1e-12) {
    return(NaN)
  }
  stats::cor(yp, yt)^2
}

#' Out-of-Sample (Block) Permutation Feature Importance
#'
#' Measures each predictor's contribution to held-out generalization by
#' permuting its values and re-scoring the model. With \code{block_size > 1},
#' whole contiguous blocks of rows are permuted instead of single rows, which
#' preserves short-range autocorrelation as far as the permutation allows.
#'
#' @param df A data frame with the model's predictors and the target.
#' @param model A trained model object.
#' @param target Character. Target column. Default \code{"value"}.
#' @param covariates Character vector, optional. Predictors to evaluate;
#'        defaults to the model's own feature names.
#' @param subset Character or \code{NULL}. Value of the \code{set} column to
#'        evaluate on (default \code{"testing"}); \code{NULL} or \code{"all"}
#'        uses every row.
#' @param metric Character. \code{"RMSE"}, \code{"MGE"}, \code{"MAE"},
#'        \code{"NSE"} or \code{"R2"}. Default \code{"RMSE"}.
#' @param n_repeats Integer. Permutations per predictor. Default 10.
#' @param block_size Integer. Permutation block length in rows. Default 1.
#' @param log_transform Logical. Whether the model was trained on
#'        \code{log1p(target)}. Default \code{FALSE}.
#' @param back_transform Character. \code{"arithmetic"}, \code{"smearing"} or
#'        \code{"geometric"}; how predictions are returned to the original
#'        scale when \code{log_transform = TRUE}. Default \code{"arithmetic"}.
#' @param smearing_factor Numeric. Positive smearing factor for
#'        \code{back_transform = "smearing"}. Default 1.
#' @param seed Integer. Random seed for the permutations. Default 7654321.
#' @param n_cores Integer, optional. Accepted for API compatibility with the
#'        Python implementation; R prediction is single-threaded.
#'
#' @return A data frame with columns \code{variable}, \code{importance_mean},
#'   \code{importance_std}, \code{baseline_score} and \code{metric}, largest
#'   importance first.
#' @export
nm_permutation_importance <- function(df, model, target = "value",
                                      covariates = NULL, subset = "testing",
                                      metric = "RMSE", n_repeats = 10L,
                                      block_size = 1L, log_transform = FALSE,
                                      back_transform = "arithmetic",
                                      smearing_factor = 1.0,
                                      seed = 7654321, n_cores = NULL) {
  metric_key <- toupper(as.character(metric)[1])
  if (!metric_key %in% c("RMSE", "MGE", "MAE", "NSE", "R2")) {
    stop("Unsupported `metric` '", metric,
      "'; choose from ('RMSE', 'MGE', 'MAE', 'NSE', 'R2').")
  }
  if (length(n_repeats) != 1L || is.na(n_repeats) || n_repeats < 1) {
    stop("`n_repeats` must be >= 1.")
  }
  if (length(block_size) != 1L || is.na(block_size) || block_size < 1) {
    stop("`block_size` must be >= 1.")
  }
  if (!back_transform %in% c("arithmetic", "smearing", "geometric")) {
    stop("`back_transform` must be 'arithmetic', 'smearing', or 'geometric', got '",
      back_transform, "'.")
  }
  sf <- as.numeric(smearing_factor)[1]
  if (!is.finite(sf) || sf <= 0) {
    stop("`smearing_factor` must be a positive finite float.")
  }
  if (!target %in% names(df)) {
    stop("Target column '", target, "' not found in DataFrame.")
  }

  eval_vars <- if (is.null(covariates)) {
    nm_model_feature_names(model)
  } else {
    as.character(covariates)
  }
  eval_vars <- eval_vars[eval_vars %in% names(df)]
  if (length(eval_vars) == 0L) {
    stop("No evaluation covariates found in `df`.")
  }

  work <- as.data.frame(df)
  if ("set" %in% names(work) && !is.null(subset) && !identical(subset, "all")) {
    sub_df <- work[work$set == subset, , drop = FALSE]
    if (nrow(sub_df) > 0L) work <- sub_df
  }
  if ("date" %in% names(work) &&
    (inherits(work$date, "Date") || inherits(work$date, "POSIXt"))) {
    work <- work[order(as.numeric(work$date), method = "radix"), , drop = FALSE]
  }
  rownames(work) <- NULL

  y_raw <- suppressWarnings(as.numeric(work[[target]]))
  y_true <- if (log_transform) expm1(y_raw) else y_raw

  predict_orig <- function(frame) {
    yhat <- as.numeric(nm_predict(model, frame))
    if (!log_transform) {
      return(yhat)
    }
    if (identical(back_transform, "smearing")) {
      return(pmax(sf * exp(yhat) - 1, 0))
    }
    pmax(expm1(yhat), 0)
  }

  base_score <- .nm_eval_metric_score(predict_orig(work), y_true, metric_key)
  higher_is_better <- metric_key %in% c("NSE", "R2")

  n <- nrow(work)
  b_len <- as.integer(block_size)
  repeats <- as.integer(n_repeats)
  blocks <- if (b_len > 1L) {
    split(seq_len(n), (seq_len(n) - 1L) %/% b_len)
  } else {
    list()
  }

  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  } else {
    NULL
  }
  set.seed(seed)
  on.exit(
    {
      if (is.null(old_seed)) {
        if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
          rm(".Random.seed", envir = .GlobalEnv)
        }
      } else {
        assign(".Random.seed", old_seed, envir = .GlobalEnv)
      }
    },
    add = TRUE
  )

  rows <- vector("list", length(eval_vars))
  for (j in seq_along(eval_vars)) {
    col <- eval_vars[j]
    diffs <- numeric(repeats)
    col_vals <- work[[col]]
    x_perm <- work
    for (r in seq_len(repeats)) {
      if (b_len == 1L || length(blocks) <= 1L) {
        perm_idx <- sample.int(n, n, replace = FALSE)
      } else {
        b_order <- sample.int(length(blocks))
        perm_idx <- unlist(blocks[b_order], use.names = FALSE)
      }
      x_perm[[col]] <- col_vals[perm_idx]
      perm_score <- .nm_eval_metric_score(predict_orig(x_perm), y_true, metric_key)
      diffs[r] <- if (higher_is_better) base_score - perm_score else perm_score - base_score
    }
    imp_std <- if (repeats > 1L) stats::sd(diffs, na.rm = TRUE) else 0
    rows[[j]] <- data.frame(
      variable = col,
      importance_mean = mean(diffs, na.rm = TRUE),
      importance_std = imp_std,
      baseline_score = base_score,
      metric = metric,
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, rows)
  out <- out[order(-out$importance_mean, method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  out
}
