# Time Series Cross-Validation Utilities
#
# Ported from Python normet utils/cv.py
# Provides walk-forward (forward-chaining) CV splits
# and an automated cv_score function.

NULL

#' Walk-Forward Time Series Cross-Validation Splits
#'
#' Generate train/test index pairs for walk-forward (forward-chaining)
#' cross-validation that respects temporal ordering.
#'
#' @param df A data frame with a datetime \code{date_col} column.
#' @param n_splits Integer. Number of folds. Default 5.
#' @param gap Integer. Rows to skip between train and test. Default 0.
#' @param test_size Integer. Test segment size in rows.
#'        If NULL (default), splits the tail evenly into \code{n_splits}.
#' @param max_train_size Integer. If given, train is a sliding window of this
#'        many rows; otherwise train is expanding (anchored at start).
#' @param date_col Character. Date column name. Default \code{"date"}.
#'
#' @return A list of lists, each with elements \code{train} and \code{test}
#'         containing integer index vectors into the date-sorted data frame.
#' @export
nm_time_series_cv <- function(df, n_splits = 5, gap = 0, test_size = NULL,
                              max_train_size = NULL, date_col = "date") {
  if (n_splits < 1) stop("`n_splits` must be >= 1.")
  if (gap < 0) stop("`gap` must be >= 0.")

  if (!date_col %in% colnames(df)) stop("`", date_col, "` column not found.")
  n <- nrow(df)
  if (n < n_splits + 1) stop("Need at least n_splits+1 rows.")

  sort_pos <- order(df[[date_col]])
  if (is.null(test_size)) test_size <- max(1, n %/% (n_splits + 1))
  total_test <- n_splits * test_size + gap * n_splits
  if (total_test >= n) stop("Not enough rows: reduce n_splits or test_size.")

  end_indices <- rev(seq(from = n, by = -test_size, length.out = n_splits))
  folds <- vector("list", n_splits)

  for (i in seq_len(n_splits)) {
    test_end <- end_indices[i]
    test_start <- test_end - test_size + 1
    train_end <- test_start - gap - 1
    if (max_train_size > 0 && !is.null(max_train_size)) {
      train_start <- max(1, train_end - max_train_size + 1)
    } else {
      train_start <- 1
    }
    if (train_end < train_start) next
    folds[[i]] <- list(
      train = sort_pos[train_start:train_end],
      test = sort_pos[test_start:test_end]
    )
  }
  folds[!sapply(folds, is.null)]
}

#' Blocked Time-Series Cross-Validation Splits with Embargo
#'
#' Yield contiguous blocked K-fold train/test index pairs with an optional
#' embargo. Unlike walk-forward CV, every observation falls into exactly one
#' held-out validation block across the folds, so the union of validation
#' blocks covers the full record out-of-fold. For each fold, rows within
#' \code{embargo} positions immediately before or after the validation block
#' are excluded from that fold's training set, suppressing serial-correlation
#' leakage across block boundaries. Mirrors normet-py's \code{blocked_time_cv}.
#'
#' @param df A data frame with a datetime \code{date_col} column.
#' @param n_splits Integer. Number of contiguous temporal blocks (>= 2).
#' @param embargo Integer. Rows skipped immediately before and after each
#'   test block. Default 0.
#' @param date_col Character. Date column name. Default \code{"date"}.
#'
#' @return A list of folds, each a list with \code{train} and \code{test}
#'   integer vectors of positional indices into \code{df} (rows in date order).
#' @export
nm_blocked_time_cv <- function(df, n_splits = 5, embargo = 0, date_col = "date") {
  if (as.integer(n_splits) < 2) stop("`n_splits` must be >= 2 for nm_blocked_time_cv.")
  if (as.integer(embargo) < 0) stop("`embargo` must be >= 0.")
  if (!date_col %in% colnames(df)) {
    stop("`", date_col, "` not found in df.")
  }
  if (!inherits(df[[date_col]], c("POSIXct", "Date"))) {
    stop("`", date_col, "` must be datetime-like.")
  }
  n <- nrow(df)
  k_splits <- as.integer(n_splits)
  emb <- as.integer(embargo)
  if (n < k_splits) stop(sprintf("Need at least n_splits (%d) rows; got %d.", k_splits, n))

  sort_pos <- order(df[[date_col]], method = "radix")
  # Equal-width blocks, earlier blocks one row larger when n is not divisible
  # (numpy.array_split semantics).
  sizes <- rep(n %/% k_splits, k_splits) + (seq_len(k_splits) <= n %% k_splits)
  blocks <- split(seq_len(n), rep(seq_len(k_splits), sizes))
  folds <- vector("list", k_splits)
  for (k in seq_along(blocks)) {
    blk <- blocks[[k]]
    s <- min(blk)
    e <- max(blk)
    left <- seq_len(max(0, s - emb - 1L))
    right <- if (min(n, e + emb) < n) seq.int(min(n, e + emb) + 1L, n) else integer(0)
    tr_pos <- c(left, right)
    if (length(tr_pos) == 0) {
      stop(sprintf(
        "With n=%d, n_splits=%d, embargo=%d, no room left for training.",
        n, k_splits, emb
      ))
    }
    folds[[k]] <- list(
      train = sort_pos[tr_pos],
      test = sort_pos[blk]
    )
  }
  folds
}


#'
#' Train and evaluate the configured backend across temporal CV folds
#'
#' @param df A data frame containing a date column, target \code{value}, and predictors.
#' @param target Character. Target column name. Default \code{"value"}.
#' @param covariates Character vector. Predictor column names.
#' @param backend Character. Model backend. Default \code{"lightgbm"} (or \code{"h2o"}).
#' @param strategy \code{"walk_forward"} (default, forward-chaining) or
#'   \code{"blocked"} (contiguous blocks covering the full record).
#' @param n_splits Integer. Number of CV folds. Default 5.
#' @param gap Integer. Gap between train/test for the walk-forward splitter.
#' @param embargo Integer. Rows purged around each validation block for
#'   \code{strategy = "blocked"}; when 0, \code{gap} is used instead.
#' @param test_size Integer. Test size per fold. NULL auto-calculates.
#' @param max_train_size Integer. Max train rows per fold.
#' @param statistic Character vector. Metrics to compute (see \code{nm_modStats}).
#' @param model_config List. Backend training configuration.
#' @param impute \code{"none"} (default), \code{"median"}, \code{"train_median"}
#'   or \code{"time_interp"}: predictor imputation fitted within each fold's
#'   training rows only. The target is never imputed.
#' @param max_gap Maximum gap length for \code{"time_interp"}. Default 6.
#' @param circular_cols Optional columns interpolated on the circle (degrees).
#' @param log_transform Fit each fold on \code{log1p(target)} and score the
#'   original units after inversion.
#' @param back_transform \code{"arithmetic"} (default), \code{"smearing"} or
#'   \code{"geometric"} inversion rule when \code{log_transform = TRUE}.
#' @param include_pooled Append a \code{fold = "pooled"} row scored over all
#'   concatenated out-of-fold predictions.
#' @param return_oof Return \code{list(cv = <table>, oof = <frame>)} with the
#'   out-of-fold \code{date}, \code{observed}, \code{predicted} and \code{fold}.
#' @param seed Integer. Random seed. Default 7654321.
#' @param verbose Logical. Print progress.
#' @param date_col Character. Date column name. Default \code{"date"}.
#' @param n_cores Integer or NULL. Optional CPU thread count forwarded to
#'   \code{\link{nm_train_model}}. Default \code{NULL}.
#'
#' @return A data frame with one row per fold, or a list with the CV table
#'   and the OOF frame when \code{return_oof = TRUE}.
#' @export
nm_cv_score <- function(df, target = "value", covariates = NULL, backend = "lightgbm",
                        strategy = "walk_forward", n_splits = 5, gap = 0,
                        embargo = 0, test_size = NULL, max_train_size = NULL,
                        statistic = NULL, model_config = NULL, impute = "none",
                        max_gap = 6, circular_cols = NULL, log_transform = FALSE,
                        back_transform = "arithmetic", include_pooled = FALSE,
                        return_oof = FALSE, seed = 7654321, verbose = FALSE,
                        date_col = "date", n_cores = NULL) {
  if (is.null(covariates) || length(covariates) == 0) stop("`covariates` must be non-empty.")
  if (!target %in% colnames(df)) stop("Target column '", target, "' not found.")
  strategy <- match.arg(tolower(as.character(strategy)[1]), c("walk_forward", "blocked"))
  impute <- match.arg(impute, c("none", "median", "train_median", "time_interp"))
  if (!back_transform %in% c("arithmetic", "smearing", "geometric")) {
    stop("`back_transform` must be 'arithmetic', 'smearing', or 'geometric'.")
  }

  work <- df[order(df[[date_col]]), , drop = FALSE]
  folds_idx <- if (strategy == "blocked") {
    b_embargo <- if (as.integer(embargo) > 0L) as.integer(embargo) else as.integer(gap)
    nm_blocked_time_cv(work, n_splits = n_splits, embargo = b_embargo,
                       date_col = date_col)
  } else {
    nm_time_series_cv(
      work, n_splits = n_splits, gap = gap,
      test_size = test_size, max_train_size = max_train_size,
      date_col = date_col
    )
  }

  results <- vector("list", length(folds_idx))
  oof_dates <- list()
  oof_obs <- list()
  oof_pred <- list()
  oof_fold <- list()

  for (i in seq_along(folds_idx)) {
    tr_idx <- folds_idx[[i]]$train
    te_idx <- folds_idx[[i]]$test

    if (impute != "none") {
      fold_work <- as.data.frame(work)
      labels <- rep("embargo", nrow(fold_work))
      labels[tr_idx] <- "training"
      labels[te_idx] <- "testing"
      fold_work$set <- labels
      target_before <- fold_work[[target]]
      fold_impute <- if (impute == "median") "train_median" else impute
      fold_work <- .nm_impute_fold(
        fold_work, strategy = fold_impute, max_gap = max_gap,
        circular_cols = circular_cols, within_split = TRUE
      )
      # The truth is an observation, not a predictor: restore any target gap
      # instead of scoring it against the training median.
      fold_work[[target]] <- target_before
      df_tr <- fold_work[tr_idx, , drop = FALSE]
      df_te <- fold_work[te_idx, , drop = FALSE]
    } else {
      df_tr <- work[tr_idx, , drop = FALSE]
      df_te <- work[te_idx, , drop = FALSE]
    }

    # A missing target cannot supervise a fit; keep validation gaps as NA so
    # the metric layer excludes them.
    train_ok <- is.finite(.nm_numeric_column(df_tr[[target]]))
    df_tr <- df_tr[train_ok, , drop = FALSE]
    if (nrow(df_tr) == 0) stop(sprintf("Fold %d has no training rows with an observed target.", i))

    y_true <- .nm_numeric_column(df_te[[target]])
    if (isTRUE(log_transform)) {
      df_tr <- nm_log1p_target(df_tr, target)
    }

    if (verbose) {
      cat(sprintf("Fold %d/%d: train=%d, test=%d\n", i, length(folds_idx), nrow(df_tr), nrow(df_te)))
    }

    model <- tryCatch(
      {
        nm_train_model(
          df = df_tr, target = target, backend = backend,
          covariates = covariates, model_config = model_config,
          seed = seed, verbose = FALSE, n_cores = n_cores
        )
      },
      error = function(e) {
        if (verbose) warning("Fold ", i, " training failed: ", e$message)
        NULL
      })
    if (is.null(model)) next

    raw_pred <- as.numeric(nm_predict(model, df_te, verbose = FALSE))
    if (isTRUE(log_transform)) {
      if (back_transform == "smearing") {
        tr_raw <- as.numeric(nm_predict(model, df_tr, verbose = FALSE))
        phi <- nm_compute_duan_smearing(df_tr[[target]], tr_raw)
        y_pred <- pmax(phi * exp(raw_pred) - 1.0, 0.0)
      } else {
        y_pred <- pmax(expm1(raw_pred), 0.0)
      }
    } else {
      y_pred <- raw_pred
    }

    row <- .stats_from_arrays(y_pred, y_true, statistic %||% .DEFAULT_STATS)
    row$fold <- as.character(i)
    row$train_start <- as.character(work[[date_col]][tr_idx[1]])
    row$train_end <- as.character(work[[date_col]][tr_idx[length(tr_idx)]])
    row$test_start <- as.character(work[[date_col]][te_idx[1]])
    row$test_end <- as.character(work[[date_col]][te_idx[length(te_idx)]])
    row$n_train <- nrow(df_tr)
    row$n_test <- nrow(df_te)
    results[[i]] <- row

    oof_dates[[length(oof_dates) + 1L]] <- df_te[[date_col]]
    oof_obs[[length(oof_obs) + 1L]] <- y_true
    oof_pred[[length(oof_pred) + 1L]] <- y_pred
    oof_fold[[length(oof_fold) + 1L]] <- rep.int(i, nrow(df_te))
  }

  results <- Filter(Negate(is.null), results)
  empty_oof <- data.frame(
    date = work[[date_col]][0], observed = numeric(0),
    predicted = numeric(0), fold = integer(0)
  )
  if (length(results) == 0) {
    empty_cv <- data.frame()
    if (isTRUE(return_oof)) return(list(cv = empty_cv, oof = empty_oof))
    return(empty_cv)
  }

  if (isTRUE(include_pooled) && length(oof_obs) > 0) {
    all_obs <- unlist(oof_obs, use.names = FALSE)
    all_pred <- unlist(oof_pred, use.names = FALSE)
    pooled <- .stats_from_arrays(all_pred, all_obs, statistic %||% .DEFAULT_STATS)
    pooled$fold <- "pooled"
    pooled$train_start <- min(vapply(results, function(r) r$train_start[[1]], character(1)))
    pooled$train_end <- max(vapply(results, function(r) r$train_end[[1]], character(1)))
    pooled$test_start <- min(vapply(results, function(r) r$test_start[[1]], character(1)))
    pooled$test_end <- max(vapply(results, function(r) r$test_end[[1]], character(1)))
    pooled$n_train <- sum(vapply(results, function(r) r$n_train[[1]], numeric(1)))
    pooled$n_test <- length(all_obs)
    results[[length(results) + 1L]] <- pooled
  }

  out <- dplyr::bind_rows(results)
  meta_cols <- c("fold", "train_start", "train_end", "test_start", "test_end", "n_train", "n_test")
  out <- out[, c(meta_cols, setdiff(colnames(out), meta_cols)), drop = FALSE]

  if (isTRUE(return_oof)) {
    oof <- data.frame(
      date = unlist(oof_dates, use.names = FALSE),
      observed = unlist(oof_obs, use.names = FALSE),
      predicted = unlist(oof_pred, use.names = FALSE),
      fold = unlist(oof_fold, use.names = FALSE)
    )
    return(list(cv = out, oof = oof))
  }
  out
}
