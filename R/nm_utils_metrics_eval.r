# Extended model-evaluation metrics
#
# Ported from normet-py's utils/metrics.py (exceedance_stats, compare_models)
# and the grouped/log-aware modStats path. The statistics themselves live in
# nm_utils_metrics.r; this file adds the evaluation helpers around them.

# Run `fn` under `seed`, restoring the caller's RNG state afterwards.
.nm_with_local_seed <- function(seed, fn) {
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  set.seed(as.integer(seed))
  on.exit({
    if (had) {
      assign(".Random.seed", old, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  fn()
}

# Group a frame by `group_cols`, in the sorted order pandas' groupby uses
# (missing values last), returning the key rows and each group's row indices.
.nm_group_indices <- function(work, group_cols) {
  n <- nrow(work)
  empty_keys <- as.data.frame(work[0, group_cols, drop = FALSE])
  if (n == 0 || length(group_cols) == 0) {
    return(list(keys = empty_keys, idx = list()))
  }
  ord_args <- c(lapply(group_cols, function(col) work[[col]]),
                list(na.last = TRUE, method = "radix"))
  ord <- do.call(order, ord_args)
  keydf <- work[ord, group_cols, drop = FALSE]
  keys <- keydf[!duplicated(keydf), , drop = FALSE]
  rownames(keys) <- NULL
  idx <- vector("list", nrow(keys))
  for (i in seq_len(nrow(keys))) {
    keep <- rep(TRUE, n)
    for (col in group_cols) {
      value <- keys[[col]][i]
      colv <- work[[col]]
      keep <- keep & if (is.na(value)) is.na(colv) else (!is.na(colv) & colv == value)
    }
    idx[[i]] <- which(keep)
  }
  list(keys = keys, idx = idx)
}

# Convert a log1p-scale frame and predictor to the original concentration
# scale, estimating Duan's factor from the training rows when it is not given.
.nm_wrap_log_predictor <- function(df, model, raw_predictor,
                                    back_transform = "arithmetic",
                                    smearing_factor = NULL) {
  if (!back_transform %in% c("arithmetic", "smearing", "geometric")) {
    stop("`back_transform` must be 'arithmetic', 'smearing', or 'geometric'.")
  }
  phi <- 1.0
  if (back_transform == "smearing") {
    if (!is.null(smearing_factor)) {
      phi <- as.numeric(smearing_factor)[1]
      if (!is.finite(phi) || phi <= 0) {
        stop("`smearing_factor` must be positive and finite.")
      }
    } else {
      is_train <- "set" %in% colnames(df) & !is.na(df$set) & df$set == "training"
      ref <- if (any(is_train)) df[which(is_train), , drop = FALSE] else df
      tr_preds <- as.numeric(raw_predictor(model, ref))
      phi <- nm_compute_duan_smearing(ref$value, tr_preds)
    }
  }
  df_orig <- as.data.frame(df)
  df_orig$value <- expm1(.nm_numeric_column(df_orig$value))
  predict <- function(m, x) {
    z <- as.numeric(raw_predictor(m, x))
    if (back_transform == "smearing") {
      pmax(phi * exp(z) - 1.0, 0.0)
    } else {
      pmax(expm1(z), 0.0)
    }
  }
  list(df = df_orig, predict = predict, smearing_factor = phi)
}

#' Contingency and Upper-Tail Skill Metrics Above a Threshold
#'
#' Scores an air-quality threshold against paired predictions and observations:
#' the contingency counts and the standard verification measures built from
#' them (POD, FAR, CSI, FBI, HSS), plus the RMSE over the observed exceedances.
#' Missing pairs are dropped.
#'
#' @param y_pred The forecast; one value per row.
#' @param y_true The observation; one value per row, the same rows.
#' @param threshold The exceedance threshold (finite).
#'
#' @return A one-row data frame with `threshold`, `n`, `n_obs_exc`,
#'   `n_pred_exc`, `hits`, `misses`, `false_alarms`, `correct_negatives`,
#'   `POD`, `FAR`, `CSI`, `FBI`, `HSS` and `tail_RMSE`.
#' @export
nm_exceedance_stats <- function(y_pred, y_true, threshold) {
  thresh <- as.numeric(threshold)[1]
  if (!is.finite(thresh)) stop("`threshold` must be finite.")

  yp <- .nm_numeric_column(y_pred)
  yt <- .nm_numeric_column(y_true)
  if (length(yp) != length(yt)) {
    stop(sprintf("The forecast has %d rows and the observation %d.", length(yp), length(yt)))
  }
  mask <- is.finite(yp) & is.finite(yt)
  yp <- yp[mask]
  yt <- yt[mask]
  n <- length(yp)

  empty <- data.frame(
    threshold = thresh, n = 0L, n_obs_exc = 0L, n_pred_exc = 0L,
    hits = 0L, misses = 0L, false_alarms = 0L, correct_negatives = 0L,
    POD = NA_real_, FAR = NA_real_, CSI = NA_real_, FBI = NA_real_,
    HSS = NA_real_, tail_RMSE = NA_real_
  )
  if (n == 0) return(empty)

  obs_exc <- yt >= thresh
  pred_exc <- yp >= thresh
  a <- sum(pred_exc & obs_exc)
  b <- sum(pred_exc & !obs_exc)
  c_ <- sum(!pred_exc & obs_exc)
  d <- sum(!pred_exc & !obs_exc)

  pod <- if (a + c_ > 0) a / (a + c_) else NA_real_
  far <- if (a + b > 0) b / (a + b) else NA_real_
  csi <- if (a + b + c_ > 0) a / (a + b + c_) else NA_real_
  fbi <- if (a + c_ > 0) (a + b) / (a + c_) else NA_real_
  hss_denom <- (a + c_) * (c_ + d) + (a + b) * (b + d)
  hss <- if (hss_denom > 0) 2.0 * (a * d - b * c_) / hss_denom else NA_real_
  tail_rmse <- if (any(obs_exc)) {
    sqrt(mean((yp[obs_exc] - yt[obs_exc])^2))
  } else {
    NA_real_
  }

  data.frame(
    threshold = thresh, n = as.integer(n),
    n_obs_exc = as.integer(sum(obs_exc)), n_pred_exc = as.integer(sum(pred_exc)),
    hits = as.integer(a), misses = as.integer(c_),
    false_alarms = as.integer(b), correct_negatives = as.integer(d),
    POD = pod, FAR = far, CSI = csi, FBI = fbi, HSS = hss,
    tail_RMSE = tail_rmse
  )
}

#' Compare Two Models with a Block Bootstrap and a Diebold-Mariano Test
#'
#' Computes a scalar metric for two models on the same aligned observations,
#' a circular moving-block bootstrap confidence interval for the difference
#' `score_b - score_a`, and a two-sided Diebold-Mariano test whose variance
#' is Newey-West HAC with a Bartlett kernel.
#'
#' @param df Frame containing the target and the predictors both models read.
#' @param model_a,model_b The two models.
#' @param target Observation column. Default `"value"`.
#' @param subset When `df` has a `set` column, evaluate only these rows;
#'   `NULL` or `"all"` uses every row. Default `"testing"`.
#' @param metric One of `"RMSE"`, `"MGE"`, `"MAE"`, `"NSE"`, `"R2"` or
#'   `"KGE"`. `"MAE"` is scored as `MGE`, its mean-absolute-error form.
#' @param block_size Circular block length in rows. Default 24.
#' @param n_bootstrap Bootstrap resamples. Default 500.
#' @param confidence_level Two-sided confidence level for the interval.
#' @param log_transform_a,log_transform_b Whether each predictor returns
#'   `log1p`-scale values, to be inverted before scoring.
#' @param back_transform Inversion rule for a log flag: `"arithmetic"`
#'   (default), `"smearing"` or `"geometric"`.
#' @param smearing_a,smearing_b Duan factors when
#'   `back_transform = "smearing"`.
#' @param y_scale `"original"` (default) reads the target as stored;
#'   `"log1p"` applies `expm1` to it first.
#' @param predictor_a,predictor_b Prediction functions
#'   `function(model, df)`; default \code{\link{nm_predict}}.
#' @param seed Seed for the bootstrap resampler. The caller's RNG state is
#'   restored afterwards.
#'
#' @return A list with `metric`, `n`, `score_a`, `score_b`, `diff`,
#'   `ci_low`, `ci_high`, `dm_stat`, `dm_pvalue` and a one-row `summary`
#'   data frame.
#' @export
nm_compare_models <- function(df, model_a, model_b, target = "value",
                              subset = "testing", metric = "RMSE",
                              block_size = 24L, n_bootstrap = 500L,
                              confidence_level = 0.95,
                              log_transform_a = FALSE, log_transform_b = FALSE,
                              back_transform = "arithmetic",
                              smearing_a = 1.0, smearing_b = 1.0,
                              y_scale = "original",
                              predictor_a = NULL, predictor_b = NULL,
                              seed = 7654321) {
  valid_metrics <- c("RMSE", "MGE", "MAE", "NSE", "R2", "KGE")
  metric_up <- toupper(metric)
  metric_norm <- if (metric_up == "MAE") {
    "MGE"
  } else if (metric %in% valid_metrics) {
    metric
  } else {
    metric_up
  }
  if (!metric_norm %in% valid_metrics) {
    stop(sprintf(
      "Unsupported `metric` '%s'; choose from %s.",
      metric, paste(sort(valid_metrics), collapse = ", ")
    ))
  }
  bs <- as.integer(block_size)[1]
  if (is.na(bs) || bs < 1L) stop("`block_size` must be >= 1.")
  nb <- as.integer(n_bootstrap)[1]
  if (is.na(nb) || nb < 1L) stop("`n_bootstrap` must be >= 1.")
  if (!(confidence_level > 0 && confidence_level < 1)) {
    stop("`confidence_level` must be strictly between 0 and 1.")
  }
  if (!back_transform %in% c("arithmetic", "smearing", "geometric")) {
    stop("`back_transform` must be 'arithmetic', 'smearing', or 'geometric'.")
  }
  if (!y_scale %in% c("original", "log1p")) {
    stop("`y_scale` must be 'original' or 'log1p'.")
  }
  if (!target %in% colnames(df)) {
    stop(sprintf("Target column '%s' not found in DataFrame.", target))
  }

  work <- as.data.frame(df)
  if ("set" %in% colnames(work) && !is.null(subset) && subset != "all") {
    sel <- which(work$set == subset)
    if (length(sel) > 0) work <- work[sel, , drop = FALSE]
  }
  if ("date" %in% colnames(work) && inherits(work$date, c("POSIXct", "Date"))) {
    work <- work[order(work$date, method = "radix"), , drop = FALSE]
  }
  if (nrow(work) == 0) stop("Nothing to compare: the selected rows are empty.")

  y_raw <- .nm_numeric_column(work[[target]])

  fn_a <- if (is.null(predictor_a)) {
    function(m, d) nm_predict(m, d, verbose = FALSE)
  } else {
    predictor_a
  }
  fn_b <- if (is.null(predictor_b)) {
    function(m, d) nm_predict(m, d, verbose = FALSE)
  } else {
    predictor_b
  }
  pa <- as.numeric(fn_a(model_a, work))
  pb <- as.numeric(fn_b(model_b, work))
  if (length(pa) != nrow(work) || length(pb) != nrow(work)) {
    stop("Each predictor must return one value per row of `df`.")
  }

  if (isTRUE(log_transform_a)) {
    pa <- if (back_transform == "smearing") {
      pmax(as.numeric(smearing_a) * exp(pa) - 1.0, 0.0)
    } else {
      pmax(expm1(pa), 0.0)
    }
  }
  if (isTRUE(log_transform_b)) {
    pb <- if (back_transform == "smearing") {
      pmax(as.numeric(smearing_b) * exp(pb) - 1.0, 0.0)
    } else {
      pmax(expm1(pb), 0.0)
    }
  }
  y_eval <- if (y_scale == "log1p") expm1(y_raw) else y_raw

  mask <- is.finite(y_eval) & is.finite(pa) & is.finite(pb)
  yt <- y_eval[mask]
  pa_m <- pa[mask]
  pb_m <- pb[mask]
  n <- length(yt)
  if (n < 3L) {
    stop(sprintf("Need at least 3 aligned finite observations to compare models; got %d.", n))
  }

  score_of <- function(p, y, key) {
    as.numeric(.stats_from_arrays(p, y, key)[[key]])[1]
  }
  score_a <- score_of(pa_m, yt, metric_norm)
  score_b <- score_of(pb_m, yt, metric_norm)
  diff_val <- score_b - score_a

  # Circular moving-block bootstrap for the difference interval.
  b_len <- max(1L, min(bs, n))
  n_blocks <- as.integer(ceiling(n / b_len))
  offsets <- seq.int(0L, b_len - 1L)
  boot_diffs <- rep(NA_real_, nb)
  .nm_with_local_seed(seed, function() {
    for (b_idx in seq_len(nb)) {
      starts <- sample.int(n, n_blocks, replace = TRUE) - 1L
      idx <- as.vector(outer(starts, offsets, "+")) %% n
      idx <- idx[seq_len(n)] + 1L
      sa_b <- score_of(pa_m[idx], yt[idx], metric_norm)
      sb_b <- score_of(pb_m[idx], yt[idx], metric_norm)
      boot_diffs[b_idx] <<- sb_b - sa_b
    }
  })

  alpha <- (1.0 - confidence_level) / 2.0
  fin_bd <- boot_diffs[is.finite(boot_diffs)]
  if (length(fin_bd) > 0) {
    qs <- stats::quantile(fin_bd, c(alpha, 1.0 - alpha), names = FALSE, type = 7)
    ci_low <- qs[1]
    ci_high <- qs[2]
  } else {
    ci_low <- NA_real_
    ci_high <- NA_real_
  }

  # Newey-West HAC Diebold-Mariano test on the loss differential.
  if (metric_norm == "MGE") {
    loss_a <- abs(pa_m - yt)
    loss_b <- abs(pb_m - yt)
  } else {
    loss_a <- (pa_m - yt)^2
    loss_b <- (pb_m - yt)^2
  }
  d <- loss_a - loss_b
  d_mean <- mean(d)
  dc <- d - d_mean
  gamma0 <- sum(dc * dc) / n
  max_lag <- min(max(0L, b_len - 1L), n - 1L)
  lrv <- gamma0
  if (max_lag > 0) {
    for (lag in seq_len(max_lag)) {
      w_bartlett <- 1.0 - lag / (max_lag + 1.0)
      gamma_k <- sum(dc[(lag + 1L):n] * dc[1L:(n - lag)]) / n
      lrv <- lrv + 2.0 * w_bartlett * gamma_k
    }
  }

  if (!is.finite(lrv) || lrv <= 1e-18) {
    dm_stat <- 0.0
    dm_pval <- 1.0
  } else {
    dm_stat <- d_mean / sqrt(lrv / n)
    dm_pval <- 2.0 * stats::pt(-abs(dm_stat), df = n - 1L)
  }

  summary_df <- data.frame(
    metric = metric, n = as.integer(n), score_a = score_a, score_b = score_b,
    diff_b_minus_a = diff_val, ci_low = ci_low, ci_high = ci_high,
    dm_stat = dm_stat, dm_pvalue = dm_pval
  )

  list(
    metric = metric, n = as.integer(n), score_a = score_a, score_b = score_b,
    diff = diff_val, ci_low = ci_low, ci_high = ci_high,
    dm_stat = dm_stat, dm_pvalue = dm_pval, summary = summary_df
  )
}
