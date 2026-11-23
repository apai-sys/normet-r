# Meteorological-normalisation v2: resampling schemes, paired estimation,
# back-transform modes, Monte Carlo standard errors and the shared engine.
#
# Ported from normet-py's analysis/normalise.py (feature/prep-model-eval-v2).
# The defaults reproduce this package's existing iid behaviour bit for bit; the
# new options are opt-in.

.nm_time_vars_exact <- c(
  "date_unix", "day_julian", "weekday", "hour", "month", "year",
  "dayofyear", "dayofweek", "day_of_year", "day_of_week"
)

.nm_time_vars_cyclical <- c(
  "hour_sin", "hour_cos", "dow_sin", "dow_cos", "doy_sin", "doy_cos",
  "weekday_sin", "weekday_cos", "day_julian_sin", "day_julian_cos",
  "month_sin", "month_cos"
)

#' Is a Column a Deterministic Calendar/Time Feature?
#' @keywords internal
.nm_is_time_feature <- function(col) {
  col %in% .nm_time_vars_exact || col %in% .nm_time_vars_cyclical
}


#' Invert log1p with an Optional Duan Smearing Multiplier
#' @keywords internal
.nm_back_transform_values <- function(z, smearing_factor = 1.0) {
  z <- as.numeric(z)
  if (identical(as.numeric(smearing_factor), 1)) {
    return(expm1(z))
  }
  as.numeric(smearing_factor) * exp(z) - 1
}


#' Resolve the Paired Estimation Mode
#'
#' `TRUE` means `"log_ratio"` on the log scale and `"additive"` otherwise,
#' mirroring normet-py's `_resolve_paired_mode`.
#' @keywords internal
.nm_resolve_paired_mode <- function(paired, log_transform = FALSE) {
  if (is.null(paired) || identical(paired, FALSE)) return(NULL)
  if (identical(paired, TRUE)) {
    return(if (isTRUE(log_transform)) "log_ratio" else "additive")
  }
  mode <- tolower(trimws(as.character(paired)[1]))
  if (!mode %in% c("additive", "ratio", "log_ratio")) {
    stop(sprintf(
      "`paired` must be FALSE, TRUE, 'additive', 'ratio', or 'log_ratio', got %s.",
      paste(utils::capture.output(print(paired)), collapse = " ")
    ))
  }
  mode
}


#' Compute the Paired, Anomaly-Preserving Series
#'
#' @param obs_orig Observed values in the original units.
#' @param fact_orig Factual (unresampled) model estimate.
#' @param norm_orig Normalised estimate.
#' @param mode One of `"additive"`, `"ratio"`, `"log_ratio"`.
#' @param floor Denominator guard for `"ratio"`.
#' @keywords internal
.nm_compute_paired_series <- function(obs_orig, fact_orig, norm_orig,
                                      mode, floor = 1e-6) {
  obs_orig <- as.numeric(obs_orig)
  fact_orig <- as.numeric(fact_orig)
  norm_orig <- as.numeric(norm_orig)
  if (mode == "additive") {
    return(obs_orig - (fact_orig - norm_orig))
  }
  if (mode == "ratio") {
    safe <- ifelse(abs(fact_orig) > floor, fact_orig, NA_real_)
    return(obs_orig * (norm_orig / safe))
  }
  z_obs <- log1p(pmax(obs_orig, 0))
  z_fact <- log1p(pmax(fact_orig, 0))
  z_norm <- log1p(pmax(norm_orig, 0))
  pmax(expm1(z_obs - (z_fact - z_norm)), 0)
}


#' Duan's Nonparametric Smearing Factor
#'
#' For a model fitted on `z = log1p(y)` with log-scale residual `r`, the
#' empirical factor `phi = mean(exp(r))` corrects the retransformation bias:
#' `E[y | X] ~~ phi * exp(z_hat) - 1`. Mirrors normet-py's
#' `compute_duan_smearing`.
#'
#' @param y_true_log Observed target on the log1p scale.
#' @param y_pred_log Model predictions on the log1p scale.
#'
#' @return The smearing multiplier `phi >= 0` (1 when no finite pair exists).
#' @export
nm_compute_duan_smearing <- function(y_true_log, y_pred_log) {
  y_t <- as.numeric(y_true_log)
  y_p <- as.numeric(y_pred_log)
  if (length(y_t) != length(y_p)) {
    stop(sprintf(
      "`y_true_log` and `y_pred_log` must have matching length (%d vs %d).",
      length(y_t), length(y_p)
    ))
  }
  ok <- is.finite(y_t) & is.finite(y_p)
  if (!any(ok)) return(1.0)
  resid <- pmax(pmin(y_t[ok] - y_p[ok], 50), -50)
  as.numeric(mean(exp(resid)))
}


# Resolve phi for a log-scale call. The factor is estimated from the held-out
# testing rows when at least ten are usable, otherwise from the training rows,
# and only when the model was fitted on the log1p scale.
.nm_resolve_smearing_factor <- function(df_dated, df_checked, predict_fn,
                                        log_transform, back_transform,
                                        smearing_factor) {
  if (!isTRUE(log_transform) || back_transform != "smearing") return(1.0)
  if (!is.null(smearing_factor)) return(as.numeric(smearing_factor))
  sub <- df_checked
  if ("set" %in% names(df_dated) && nrow(df_dated) == nrow(df_checked)) {
    val <- suppressWarnings(as.numeric(df_checked$value))
    test_mask <- df_dated$set == "testing" & is.finite(val)
    train_mask <- df_dated$set == "training" & is.finite(val)
    if (sum(test_mask) >= 10) {
      sub <- df_checked[test_mask, , drop = FALSE]
    } else if (any(train_mask)) {
      sub <- df_checked[train_mask, , drop = FALSE]
    }
  }
  preds <- predict_fn(sub)
  nm_compute_duan_smearing(sub$value, preds)
}


# ---------------------------------------------------------------------------
# Strata, pools and sampling schemes
# ---------------------------------------------------------------------------

.nm_parse_stratify_by <- function(stratify_by) {
  if (is.null(stratify_by)) return(character(0))
  cols <- trimws(as.character(stratify_by))
  cols[nzchar(cols)]
}

.nm_extract_strata <- function(frame, strat_cols, label = "frame") {
  if (length(strat_cols) == 0) return(NULL)
  parts <- vector("list", length(strat_cols))
  dates <- NULL
  for (i in seq_along(strat_cols)) {
    col <- strat_cols[i]
    if (col %in% colnames(frame)) {
      vals <- as.character(frame[[col]])
    } else if (col %in% c("month", "season", "hour", "weekday")) {
      if (is.null(dates)) {
        if ("date" %in% colnames(frame)) {
          dates <- as.POSIXct(frame[["date"]], tz = "UTC")
        } else {
          stop(sprintf(
            "stratify_by column '%s' requires a 'date' column in %s.", col, label
          ))
        }
      }
      if (anyNA(dates)) {
        stop(sprintf("%s contains missing dates needed for stratify_by='%s'.", label, col))
      }
      m <- as.integer(format(dates, "%m"))
      if (col == "month") {
        vals <- as.character(m)
      } else if (col == "season") {
        # 0 = DJF, 1 = MAM, 2 = JJA, 3 = SON (normet-py's encoding)
        vals <- as.character((m %% 12) %/% 3)
      } else if (col == "hour") {
        vals <- as.character(as.integer(format(dates, "%H")))
      } else {
        vals <- as.character(as.integer(format(dates, "%u")))  # 1 = Monday
      }
    } else {
      stop(sprintf(
        "stratify_by column '%s' not found in %s (available: %s).", col, label,
        paste(utils::head(colnames(frame), 8), collapse = ", ")
      ))
    }
    parts[[i]] <- vals
  }
  if (length(parts) == 1) return(parts[[1]])
  do.call(paste, c(parts, list(sep = "\u001f")))
}

# Assign each resampled variable to the pool it is drawn from. Stream 0 is
# `resample_df`; a pool's stream is a stable hash of its name, so a variable's
# draws do not move when other variables or pools change.
.nm_split_across_pools <- function(variables_resample, resample_df, resample_pools) {
  if (is.null(resample_pools)) resample_pools <- list()
  if (!is.list(resample_pools) || is.data.frame(resample_pools)) {
    stop("`resample_pools` must be a named list of data frames.")
  }
  claimed <- character(0)
  extra <- list()
  for (name in sort(names(resample_pools))) {
    pool <- resample_pools[[name]]
    if (!is.data.frame(pool)) {
      stop(sprintf("resample pool '%s' must be a data frame.", name))
    }
    cols <- intersect(variables_resample, colnames(pool))
    if (length(cols) == 0) next
    if (nrow(pool) == 0) stop(sprintf("resample pool '%s' has no rows to draw from.", name))
    twice <- intersect(cols, claimed)
    if (length(twice) > 0) {
      stop(sprintf(
        "variable '%s' is a column of two resample pools; each variable is drawn from exactly one pool.",
        twice[1]
      ))
    }
    claimed <- c(claimed, cols)
    h <- 0
    for (byte in as.integer(charToRaw(enc2utf8(name)))) h <- (h * 257 + byte) %% 2147483647
    extra[[length(extra) + 1L]] <- list(stream = max(h, 1), cols = cols, pool = pool)
  }
  base <- setdiff(variables_resample, claimed)
  c(
    if (length(base) > 0) list(list(stream = 0, cols = base, pool = resample_df)),
    extra
  )
}

# RNG stream derivation. Stream 0 keeps the package's historical seed, so the
# default iid draws are unchanged.
.nm_stream_seed <- function(seed, stream) {
  if (stream == 0) return(as.integer(seed))
  as.integer((as.numeric(seed) + stream * 1000003) %% 2147483647)
}

.nm_cycle_seed <- function(base_seed, stream, cycle, salt) {
  as.integer((as.numeric(base_seed) + stream * 1000003 + cycle * 7919 + salt) %% 2147483646) + 1L
}

.nm_draw_rows <- function(stream, seed, n_pool, n_rows, replace) {
  set.seed(.nm_stream_seed(seed, stream))
  sample.int(n_pool, n_rows, replace = replace)
}

.nm_draw_rows_balanced <- function(stream, base_seed, sample_pos, n_pool, n_rows) {
  cycle <- sample_pos %/% n_pool
  pos_in_cycle <- sample_pos %% n_pool
  set.seed(.nm_cycle_seed(base_seed, stream, cycle, 1340))
  perm <- sample.int(n_pool)
  offsets <- sample.int(n_pool, n_rows, replace = TRUE) - 1L
  perm[((offsets + pos_in_cycle) %% n_pool) + 1L]
}

.nm_draw_rows_stratified <- function(stream, seed, df_strata, pool_strata, replace) {
  set.seed(.nm_stream_seed(seed, stream))
  n_pool <- length(pool_strata)
  out <- integer(length(df_strata))
  missing_keys <- character(0)
  for (key in sort(unique(df_strata))) {
    pos <- which(df_strata == key)
    cand <- which(pool_strata == key)
    if (length(cand) == 0) {
      missing_keys <- c(missing_keys, key)
      cand <- seq_len(n_pool)
    }
    use_replace <- isTRUE(replace) || length(pos) > length(cand)
    out[pos] <- cand[sample.int(length(cand), length(pos), replace = use_replace)]
  }
  if (length(missing_keys) > 0 && stream %in% c(0, 1)) {
    nm_get_logger("analysis.normalise")$warn(
      "stratify_by: %d stratum value(s) absent from pool (%s); fell back to full pool.",
      length(missing_keys), paste(utils::head(missing_keys, 4), collapse = ", ")
    )
  }
  out
}

.nm_draw_rows_stratified_balanced <- function(stream, base_seed, sample_pos,
                                              df_strata, pool_strata) {
  out <- integer(length(df_strata))
  keys_df <- sort(unique(df_strata))
  keys_pool <- sort(unique(pool_strata))
  full_pool <- seq_along(pool_strata)
  missing_keys <- character(0)
  for (s_idx in seq_along(keys_df)) {
    key <- keys_df[s_idx]
    pos <- which(df_strata == key)
    cand <- which(pool_strata == key)
    if (length(cand) == 0) {
      missing_keys <- c(missing_keys, key)
      cand <- full_pool
    }
    p_s <- length(cand)
    cycle <- sample_pos %/% p_s
    pos_in_cycle <- sample_pos %% p_s
    set.seed(.nm_cycle_seed(base_seed, stream, cycle, 1339 + s_idx))
    perm <- sample.int(p_s)
    offsets <- sample.int(p_s, length(pos), replace = TRUE) - 1L
    out[pos] <- cand[perm[((offsets + pos_in_cycle) %% p_s) + 1L]]
  }
  if (length(missing_keys) > 0 && stream %in% c(0, 1) && sample_pos == 0) {
    nm_get_logger("analysis.normalise")$warn(
      "stratify_by: %d stratum value(s) absent from pool (%s); fell back to full pool.",
      length(missing_keys), paste(utils::head(missing_keys, 4), collapse = ", ")
    )
  }
  out
}

.nm_draw_rows_block <- function(stream, seed, n_pool, n_rows, block_hours,
                                df_strata = NULL, pool_strata = NULL) {
  set.seed(.nm_stream_seed(seed, stream))
  b_len <- as.integer(block_hours)
  out <- integer(n_rows)
  for (start_r in seq(1L, n_rows, by = b_len)) {
    seg <- min(b_len, n_rows - start_r + 1L)
    start_p <- NULL
    if (!is.null(df_strata) && !is.null(pool_strata)) {
      key <- df_strata[start_r]
      cand <- which(pool_strata == key)
      if (length(cand) > 0) {
        if (seg <= n_pool) {
          valid <- cand[cand <= n_pool - seg + 1L]
          choices <- if (length(valid) > 0) valid else cand
        } else {
          choices <- cand
        }
        start_p <- choices[sample.int(length(choices), 1L)]
      }
    }
    if (is.null(start_p)) {
      max_start <- if (seg <= n_pool) n_pool - seg + 1L else n_pool
      start_p <- sample.int(max(1L, max_start), 1L)
    }
    out[start_r:(start_r + seg - 1L)] <- ((start_p - 1L + 0:(seg - 1L)) %% n_pool) + 1L
  }
  out
}


.nm_sd_pop <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  sqrt(mean((x - mean(x))^2))
}

.nm_standardize_for_knn <- function(df, pool, cond_cols) {
  x_pool <- vapply(cond_cols, function(c) as.numeric(pool[[c]]), numeric(nrow(pool)))
  if (length(cond_cols) == 1) x_pool <- matrix(x_pool, ncol = 1)
  x_df <- vapply(cond_cols, function(c) as.numeric(df[[c]]), numeric(nrow(df)))
  if (length(cond_cols) == 1) x_df <- matrix(x_df, ncol = 1)
  mu <- apply(x_pool, 2, function(v) mean(v[is.finite(v)]))
  sd <- apply(x_pool, 2, .nm_sd_pop)
  mu[!is.finite(mu)] <- 0
  sd[!is.finite(sd) | sd <= 1e-12] <- 1
  z_pool <- x_pool
  z_df <- x_df
  for (j in seq_along(cond_cols)) {
    z_pool[, j] <- ifelse(is.finite(x_pool[, j]), (x_pool[, j] - mu[j]) / sd[j], 0)
    z_df[, j] <- ifelse(is.finite(x_df[, j]), (x_df[, j] - mu[j]) / sd[j], 0)
  }
  list(df = z_df, pool = z_pool)
}

.nm_brute_knn <- function(data, query, k, chunk = 1000L) {
  n_data <- nrow(data)
  n_query <- nrow(query)
  out <- matrix(NA_integer_, n_query, k)
  data_sq <- rowSums(data^2)
  for (start in seq(1L, n_query, by = chunk)) {
    end <- min(n_query, start + chunk - 1L)
    q <- query[start:end, , drop = FALSE]
    d2 <- outer(rowSums(q^2), rep(1, n_data)) - 2 * q %*% t(data) +
      rep(data_sq, each = nrow(q))
    for (i in seq_len(nrow(q))) {
      out[start + i - 1L, ] <- order(d2[i, ], partial = seq_len(k))[seq_len(k)]
    }
  }
  out
}

.nm_knn_query <- function(data, query, k, chunk = 1000L) {
  if (requireNamespace("FNN", quietly = TRUE)) {
    res <- FNN::get.knnx(data, query, k = k)
    idx <- res$nn.index
    if (is.null(dim(idx))) idx <- matrix(idx, ncol = 1L)
    return(list(index = idx, dist = res$nn.dist))
  }
  idx <- .nm_brute_knn(data, query, k, chunk)
  # Distances are computed a row at a time to keep the fallback's memory bounded.
  dists <- matrix(NA_real_, nrow(idx), ncol(idx))
  for (i in seq_len(nrow(query))) {
    d2 <- colSums((t(data) - query[i, ])^2)
    dists[i, ] <- sqrt(d2[idx[i, ]])
  }
  list(index = idx, dist = dists)
}

# Precompute each target row's nearest pool neighbours among the fixed numeric
# covariates. Returns a list(index = n_rows x width, counts = NULL or n_rows).
.nm_build_knn_indices <- function(df, pool, cond_cols, k, df_strata = NULL,
                                   pool_strata = NULL) {
  n_rows <- nrow(df)
  n_pool <- nrow(pool)
  if (n_pool == 0) stop("Resample pool has no rows for conditional_k matching.")
  k_target <- max(1L, as.integer(k))
  z <- .nm_standardize_for_knn(df, pool, cond_cols)

  if (!is.null(df_strata) && !is.null(pool_strata)) {
    width <- min(k_target, n_pool)
    out <- matrix(0L, n_rows, width)
    counts <- rep(width, n_rows)
    need_counts <- FALSE
    transformed <- FALSE
    for (key in sort(unique(df_strata))) {
      pos <- which(df_strata == key)
      cand <- which(pool_strata == key)
      if (length(cand) == 0) {
        k_eff <- min(width, n_pool)
        q <- .nm_knn_query(z$pool, z$df[pos, , drop = FALSE], k_eff)
        mapped <- q$index
      } else {
        k_eff <- min(width, length(cand))
        q <- .nm_knn_query(z$pool[cand, , drop = FALSE], z$df[pos, , drop = FALSE], k_eff)
        mapped <- cand[q$index]
      }
      out[pos, seq_len(k_eff)] <- mapped
      if (k_eff < width) {
        counts[pos] <- k_eff
        need_counts <- TRUE
      }
    }
    return(list(index = out, counts = if (need_counts) counts else NULL))
  }

  k_eff <- min(k_target, n_pool)
  q <- .nm_knn_query(z$pool, z$df, k_eff)
  list(index = q$index, counts = NULL)
}

.nm_draw_rows_knn <- function(stream, seed, nbr_idx, valid_counts = NULL) {
  set.seed(.nm_stream_seed(seed, stream))
  n_rows <- nrow(nbr_idx)
  high <- if (is.null(valid_counts)) ncol(nbr_idx) else valid_counts
  pick <- floor(stats::runif(n_rows) * high) + 1L
  nbr_idx[cbind(seq_len(n_rows), pick)]
}

.nm_draw_rows_knn_balanced <- function(stream, base_seed, sample_pos, nbr_idx,
                                       valid_counts = NULL) {
  n_rows <- nrow(nbr_idx)
  if (is.null(valid_counts)) {
    width <- ncol(nbr_idx)
    cycle <- sample_pos %/% width
    pos_in_cycle <- sample_pos %% width
    set.seed(.nm_cycle_seed(base_seed, stream, cycle, 1337))
    perm <- sample.int(width)
    offsets <- sample.int(width, n_rows, replace = TRUE) - 1L
    pick <- perm[((offsets + pos_in_cycle) %% width) + 1L]
    return(nbr_idx[cbind(seq_len(n_rows), pick)])
  }
  pick_all <- integer(n_rows)
  for (k_val in sort(unique(valid_counts))) {
    k_int <- as.integer(k_val)
    pos <- which(valid_counts == k_int)
    cycle <- sample_pos %/% k_int
    pos_in_cycle <- sample_pos %% k_int
    set.seed(.nm_cycle_seed(base_seed, stream, cycle, 1338 + k_int))
    perm <- sample.int(k_int)
    offsets <- sample.int(k_int, length(pos), replace = TRUE) - 1L
    pick_all[pos] <- perm[((offsets + pos_in_cycle) %% k_int) + 1L]
  }
  nbr_idx[cbind(seq_len(n_rows), pick_all)]
}

# One Monte Carlo draw of pool row indices, dispatched across all schemes.
.nm_draw_sample_indices <- function(stream, draw_seed, base_seed, sample_pos,
                                    n_pool, n_rows, replace,
                                    sampling = "iid", block_hours = NULL,
                                    df_strata = NULL, pool_strata = NULL,
                                    knn_spec = NULL) {
  if (!is.null(block_hours) && block_hours > 1) {
    return(.nm_draw_rows_block(
      stream, draw_seed, n_pool, n_rows, block_hours,
      df_strata = df_strata, pool_strata = pool_strata
    ))
  }
  if (!is.null(knn_spec)) {
    if (sampling == "balanced") {
      return(.nm_draw_rows_knn_balanced(
        stream, base_seed, sample_pos, knn_spec$index, knn_spec$counts
      ))
    }
    return(.nm_draw_rows_knn(stream, draw_seed, knn_spec$index, knn_spec$counts))
  }
  if (!is.null(df_strata) && !is.null(pool_strata)) {
    if (sampling == "balanced") {
      return(.nm_draw_rows_stratified_balanced(
        stream, base_seed, sample_pos, df_strata, pool_strata
      ))
    }
    return(.nm_draw_rows_stratified(stream, draw_seed, df_strata, pool_strata, replace))
  }
  if (sampling == "balanced") {
    return(.nm_draw_rows_balanced(stream, base_seed, sample_pos, n_pool, n_rows))
  }
  .nm_draw_rows(stream, draw_seed, n_pool, n_rows, replace)
}


.nm_conditional_mask <- function(pool, conditional_on) {
  mask <- rep(TRUE, nrow(pool))
  for (col in names(conditional_on)) {
    if (!col %in% colnames(pool)) {
      stop("`conditional_on` key '", col, "' not found in resample pool columns.")
    }
    cond <- conditional_on[[col]]
    if (is.function(cond)) {
      m <- cond(pool[[col]])
    } else if (length(cond) > 1) {
      m <- pool[[col]] %in% cond
    } else {
      m <- pool[[col]] == cond
    }
    m[is.na(m)] <- FALSE
    mask <- mask & m
  }
  mask
}


# ---------------------------------------------------------------------------
# Shared normalisation engine
# ---------------------------------------------------------------------------

# Runs one normalise() call for a backend. `predict_fn` takes a data frame and
# returns predictions; `predictors` is the model's trained feature list.
.nm_normalise_engine <- function(df, model, predictors, predict_fn,
                                 resample_vars = NULL, n_samples = 300,
                                 replace = TRUE, aggregate = TRUE,
                                 seed = 7654321, resample_df = NULL,
                                 memory_save = TRUE, verbose = TRUE,
                                 n_cores = NULL, return_quantiles = NULL,
                                 resample_pools = NULL, conditional_on = NULL,
                                 conditional_k = NULL, stratify_by = NULL,
                                 back_transform = "geometric",
                                 smearing_factor = NULL, return_mc_se = FALSE,
                                 paired = FALSE, paired_floor = 1e-6,
                                 sampling = "iid", block_hours = NULL,
                                 log_transform = FALSE, batch_size = NULL,
                                 cl = NULL, cores_limit = 4L,
                                 output_dir = NULL, file_format = "parquet") {
  log <- nm_get_logger("analysis.normalise")
  nm_require("data.table")

  # --- Option validation -------------------------------------------------
  if (!back_transform %in% c("arithmetic", "smearing", "geometric")) {
    stop("`back_transform` must be 'arithmetic', 'smearing', or 'geometric'.")
  }
  sampling <- match.arg(sampling, c("iid", "balanced"))
  if (!is.null(conditional_k)) {
    ck <- suppressWarnings(as.integer(conditional_k))[1]
    if (is.na(ck) || ck < 1) stop("`conditional_k` must be a positive integer or NULL.")
    conditional_k <- ck
  }
  if (!is.null(block_hours)) {
    bh <- suppressWarnings(as.integer(block_hours))[1]
    if (is.na(bh) || bh < 1) stop("`block_hours` must be a positive integer or NULL.")
    block_hours <- bh
  }
  if (!is.null(smearing_factor)) {
    sf <- suppressWarnings(as.numeric(smearing_factor))[1]
    if (is.na(sf) || !is.finite(sf) || sf <= 0) {
      stop("`smearing_factor` must be a positive finite number or NULL.")
    }
    smearing_factor <- sf
  }
  paired_mode <- .nm_resolve_paired_mode(paired, log_transform)
  pf <- suppressWarnings(as.numeric(paired_floor))[1]
  if (is.na(pf) || !is.finite(pf) || pf <= 0) {
    stop("`paired_floor` must be a positive finite number.")
  }
  if (!is.null(return_quantiles)) {
    if (any(return_quantiles < 0 | return_quantiles > 1)) {
      stop("`return_quantiles` must all be in [0, 1].")
    }
    if (!aggregate) {
      warning("`return_quantiles` is ignored when aggregate=FALSE (the full per-seed table already contains everything needed to compute quantiles yourself).")
      return_quantiles <- NULL
    }
  }
  want_quantiles <- !is.null(return_quantiles)

  # --- Prepare data ------------------------------------------------------
  df_dated <- data.table::as.data.table(nm_process_date(df))
  strat_cols <- .nm_parse_stratify_by(stratify_by)
  df_strata <- if (length(strat_cols) > 0) {
    .nm_extract_strata(df_dated, strat_cols, label = "df")
  } else {
    NULL
  }
  df <- nm_check_data(df_dated, predictors, "value")

  pool_was_null <- is.null(resample_df)
  resample_df <- if (pool_was_null) df else data.table::as.data.table(resample_df)
  base_strata_source <- if (pool_was_null) df_dated else resample_df

  if (is.null(resample_vars)) {
    resample_vars <- predictors[!vapply(predictors, .nm_is_time_feature, logical(1))]
  }

  if (!is.null(conditional_on) && length(conditional_on) > 0) {
    before <- nrow(resample_df)
    cond_mask <- .nm_conditional_mask(resample_df, conditional_on)
    resample_df <- resample_df[cond_mask, , drop = FALSE]
    base_strata_source <- if (pool_was_null) {
      data.table::as.data.table(df_dated)[cond_mask, , drop = FALSE]
    } else {
      resample_df
    }
    if (nrow(resample_df) == 0) {
      stop(sprintf(
        "`conditional_on` filter left no rows in the resample pool (was %d).", before
      ))
    }
    if (verbose) {
      log$info("conditional_on filter: %d -> %d rows in resample pool.", before, nrow(resample_df))
    }
  }

  .nm_check_resample_pools(resample_pools, predictors)
  draws <- .nm_split_across_pools(resample_vars, resample_df, resample_pools)
  base_cols <- if (length(draws) > 0 && draws[[1]]$stream == 0) draws[[1]]$cols else character(0)
  missing <- setdiff(base_cols, colnames(resample_df))
  if (length(missing) > 0) {
    stop("`resample_df` is missing required columns: ", paste(missing, collapse = ", "))
  }
  if (!is.null(block_hours) && block_hours > 1) {
    for (d in draws) {
      if (nrow(d$pool) < block_hours) {
        log$warn(
          "block_hours=%d exceeds resample pool length %d; blocks wrap cyclically.",
          block_hours, nrow(d$pool)
        )
        break
      }
    }
  }

  pool_strata_map <- list()
  if (length(strat_cols) > 0) {
    pool_strata_map[["0"]] <- .nm_extract_strata(
      base_strata_source, strat_cols, label = "resample_df"
    )
    for (name in names(resample_pools)) {
      pool <- resample_pools[[name]]
      h <- 0
      for (byte in as.integer(charToRaw(enc2utf8(name)))) h <- (h * 257 + byte) %% 2147483647
      pool_strata_map[[as.character(max(h, 1))]] <- .nm_extract_strata(
        pool, strat_cols, label = sprintf("resample_pools[%s]", name)
      )
    }
  }
  for (d in draws) {
    d$pool_strata <- pool_strata_map[[as.character(d$stream)]]
  }

  knn_map <- list()
  if (!is.null(conditional_k) && length(resample_vars) > 0) {
    cond_cols <- predictors[
      !predictors %in% resample_vars &
        !vapply(predictors, .nm_is_time_feature, logical(1)) &
        predictors %in% colnames(df) &
        vapply(df[, (predictors), with = FALSE], is.numeric, logical(1))
    ]
    if (length(cond_cols) > 0) {
      for (d in draws) {
        p_cond <- cond_cols[
          cond_cols %in% colnames(d$pool) &
            vapply(d$pool[, (cond_cols), with = FALSE], is.numeric, logical(1))
        ]
        if (length(p_cond) > 0) {
          knn_map[[as.character(d$stream)]] <- .nm_build_knn_indices(
            df, d$pool, p_cond, conditional_k,
            df_strata = df_strata, pool_strata = d$pool_strata
          )
        }
      }
    }
  }

  n_cores_eff <- .nm_resolve_cores(n_cores)
  is_log_arith <- isTRUE(log_transform) && back_transform %in% c("arithmetic", "smearing")
  is_log_geom <- isTRUE(log_transform) && back_transform == "geometric"
  phi <- .nm_resolve_smearing_factor(
    df_dated, df, predict_fn, log_transform, back_transform, smearing_factor
  )

  set.seed(seed)
  random_seeds <- sample(1:1e6, n_samples, replace = FALSE)

  # --- No resampled variables: single pass ------------------------------
  if (length(resample_vars) == 0) {
    preds <- predict_fn(df)
    obs_raw <- as.numeric(df$value)
    obs_vals <- if (isTRUE(log_transform)) expm1(obs_raw) else obs_raw
    pred_vals <- if (is_log_arith) {
      .nm_back_transform_values(preds, smearing_factor = phi)
    } else {
      preds
    }
    df_one <- data.table::data.table(
      date = df$date, observed = obs_vals, normalised = pred_vals
    )
    if (aggregate) {
      df_out <- df_one[, .(
        observed = mean(observed, na.rm = TRUE),
        normalised = mean(normalised, na.rm = TRUE)
      ), by = date]
      data.table::setorder(df_out, date)
      if (is_log_geom) {
        df_out[, normalised := expm1(normalised)]
      }
      if (return_mc_se) {
        df_out[, mc_se := if (n_samples >= 2) 0 else NA_real_]
      }
      if (want_quantiles) {
        q_arr <- sort(unique(as.numeric(return_quantiles)))
        q_names <- vapply(q_arr, .nm_format_quantile_name, character(1))
        # Quantiles are taken on the model's scale, then inverted once (a
        # monotone transform commutes with the quantile) -- for arithmetic
        # and smearing as well as geometric.
        # Quantiles are taken over the long per-seed table: each input row
        # appears n_samples times, so duplicate dates pool all their draws
        # rather than contributing one row each.
        q_one <- data.table::data.table(
          date = rep(df$date, each = n_samples),
          z = rep(preds, each = n_samples)
        )
        q_dt <- q_one[, as.list(stats::setNames(
          stats::quantile(z, probs = q_arr, na.rm = TRUE, names = FALSE),
          q_names
        )), by = date]
        if (isTRUE(log_transform)) {
          for (q in q_names) data.table::set(q_dt, j = q, value = expm1(q_dt[[q]]))
        }
        df_out <- merge(df_out, q_dt, by = "date", all.x = TRUE)
        data.table::setorder(df_out, date)
      }
      df_out <- .nm_attach_paired_columns(
        df_out, df, predict_fn, phi = phi, paired_mode = paired_mode,
        is_log_arith = is_log_arith, is_log_geom = is_log_geom,
        paired_floor = pf, fact_raw_precomputed = preds
      )
      data.table::setDF(df_out)
      if (verbose) log$info("Finished normalisation (no resampled variables; single pass).")
      return(df_out)
    }
    agg <- df_one[, .(
      observed = mean(observed, na.rm = TRUE),
      normalised = mean(normalised, na.rm = TRUE)
    ), by = date]
    data.table::setorder(agg, date)
    if (is_log_geom) agg[, normalised := expm1(normalised)]
    sorted_seeds <- sort(as.integer(random_seeds))
    wide <- data.table::copy(agg)
    for (s in sorted_seeds) data.table::set(wide, j = as.character(s), value = wide$normalised)
    wide[, normalised := NULL]
    data.table::setDF(wide)
    return(wide)
  }

  # --- Batching ----------------------------------------------------------
  if (is.null(batch_size)) {
    if (memory_save) {
      one_copy <- as.numeric(utils::object.size(df))
      safe_bytes <- 400 * 1024^2
      chunk_size <- max(1L, min(floor(safe_bytes / max(one_copy, 1)), n_samples))
    } else {
      chunk_size <- n_samples
    }
  } else {
    chunk_size <- max(1L, min(as.integer(batch_size), n_samples))
  }
  seed_chunks <- split(random_seeds, ceiling(seq_along(random_seeds) / chunk_size))

  # --- Parallel setup ----------------------------------------------------
  # The non-iid schemes need the strata / neighbour maps in the workers, so
  # they run serially; plain iid keeps the existing parallel path.
  serial_scheme <- sampling != "iid" || !is.null(df_strata) ||
    length(knn_map) > 0 || (!is.null(block_hours) && block_hours > 1)
  r_cores <- .nm_resolve_cores(n_cores, n_tasks = max(lengths(seed_chunks)), limit = cores_limit)
  use_cluster <- r_cores > 1L && !serial_scheme
  if (!is.null(cl)) {
    use_cluster <- TRUE
    doParallel::registerDoParallel(cl)
  } else if (use_cluster) {
    cl <- parallel::makeCluster(r_cores, port = .nm_sock_port())
    .nm_propagate_libpaths(cl)
    on.exit({
      parallel::stopCluster(cl)
      foreach::registerDoSEQ()
    }, add = TRUE)
    doParallel::registerDoParallel(cl)
  }

  if (verbose) {
    log$info(
      "lightgbm normalisation: %d samples, %d batches, %d cores, sampling=%s",
      n_samples, length(seed_chunks), r_cores, sampling
    )
    pb <- progress::progress_bar$new(
      total = length(seed_chunks),
      format = "  Progress [:bar] :percent | Batch :current/:total | ETA: :eta",
      width = 80, clear = FALSE
    )
  }

  # --- Core loop ---------------------------------------------------------
  running_stats <- NULL
  all_samples <- if (want_quantiles || return_mc_se) {
    vector("list", length(seed_chunks))
  } else {
    NULL
  }
  saved_files <- character(0)
  offload <- !aggregate && !is.null(output_dir)
  if (offload && !dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  sample_offset <- 0L
  for (i in seq_along(seed_chunks)) {
    .nm_progress_report(i - 1, length(seed_chunks))
    current_seeds <- seed_chunks[[i]]
    if (verbose && exists("pb")) pb$tick()

    positions <- seq(sample_offset, sample_offset + length(current_seeds) - 1L)
    resampled_batch_list <- if (use_cluster) {
      foreach::foreach(
        s = current_seeds, .packages = c("data.table"),
        .export = "nm_generate_resampled"
      ) %dopar% {
        nm_generate_resampled(df, resample_vars, replace, s, resample_df, resample_pools)
      }
    } else {
      lapply(seq_along(current_seeds), function(j) {
        nm_generate_resampled(
          df, resample_vars, replace, current_seeds[j], resample_df, resample_pools,
          df_strata = df_strata, pool_strata_map = pool_strata_map,
          knn_map = knn_map, sampling = sampling, block_hours = block_hours,
          base_seed = seed, sample_pos = positions[j]
        )
      })
    }
    df_batch <- data.table::rbindlist(resampled_batch_list)

    preds_batch <- predict_fn(df_batch)
    batch_y <- if (is_log_arith) {
      .nm_back_transform_values(preds_batch, smearing_factor = phi)
    } else {
      preds_batch
    }

    if (aggregate) {
      batch_dt <- data.table::data.table(
        date = df_batch$date, observed = df_batch$value,
        normalised = batch_y
      )
      batch_stats <- batch_dt[, .(
        sum_norm = sum(normalised, na.rm = TRUE),
        n_norm = sum(!is.na(normalised)),
        sum_obs = sum(observed, na.rm = TRUE),
        n_obs = sum(!is.na(observed))
      ), by = date]
      running_stats <- if (is.null(running_stats)) {
        batch_stats
      } else {
        data.table::rbindlist(list(running_stats, batch_stats))[, .(
          sum_norm = sum(sum_norm), n_norm = sum(n_norm),
          sum_obs = sum(sum_obs), n_obs = sum(n_obs)
        ), by = date]
      }
      if (!is.null(all_samples)) {
        all_samples[[i]] <- data.table::data.table(
          date = df_batch$date, seed = df_batch$seed,
          z = preds_batch, y = batch_y
        )
      }
      rm(batch_dt, batch_stats)
    } else {
      batch_result <- data.table::data.table(
        date = df_batch$date, observed = df_batch$value,
        normalised = preds_batch, seed = df_batch$seed
      )
      if (offload) {
        batch_wide <- if (i == 1) {
          data.table::dcast(batch_result, date + observed ~ seed, value.var = "normalised")
        } else {
          data.table::dcast(batch_result, date ~ seed, value.var = "normalised")
        }
        ext <- switch(file_format, parquet = ".parquet", csv = ".csv", rds = ".rds")
        file_name <- file.path(output_dir, paste0("batch_wide_", i, ext))
        if (file_format == "parquet") {
          nm_require("arrow", hint = "install.packages('arrow')")
          arrow::write_parquet(batch_wide, file_name)
        } else if (file_format == "rds") {
          saveRDS(batch_wide, file_name)
        } else {
          data.table::fwrite(batch_wide, file_name)
        }
        saved_files <- c(saved_files, file_name)
        rm(batch_wide)
      } else {
        all_samples[[i]] <- batch_result
      }
      rm(batch_result)
    }

    rm(df_batch, resampled_batch_list, preds_batch, batch_y)
    if (isTRUE(memory_save)) gc(verbose = FALSE)
    sample_offset <- sample_offset + length(current_seeds)
  }

  if (offload) return(saved_files)

  # --- Assemble output ---------------------------------------------------
  if (aggregate) {
    df_out <- running_stats[, .(
      date = date, observed = sum_obs / n_obs, normalised = sum_norm / n_norm
    )]
    data.table::setorder(df_out, date)

    mean_z <- if (is_log_geom) {
      data.table::data.table(date = df_out$date, mean_z = df_out$normalised)
    } else {
      NULL
    }
    if (isTRUE(log_transform)) {
      df_out[, observed := expm1(observed)]
      if (is_log_geom) df_out[, normalised := expm1(normalised)]
    }

    if (return_mc_se) {
      samples <- data.table::rbindlist(all_samples)
      per_seed <- samples[, .(v = mean(y, na.rm = TRUE)), by = .(date, seed)]
      se_dt <- per_seed[, .(mc_se = if (.N >= 2) stats::sd(v) / sqrt(.N) else NA_real_),
        by = date
      ]
      se_dt <- if (is_log_geom) {
        merge(se_dt, mean_z, by = "date", all.x = TRUE)[
          , mc_se := exp(mean_z) * mc_se
        ][, mean_z := NULL]
      } else {
        se_dt
      }
      df_out <- merge(df_out, se_dt, by = "date", all.x = TRUE)
      data.table::setorder(df_out, date)
    }

    if (want_quantiles) {
      samples <- data.table::rbindlist(all_samples)
      q_arr <- sort(unique(as.numeric(return_quantiles)))
      q_names <- vapply(q_arr, .nm_format_quantile_name, character(1))
      q_dt <- samples[, as.list(stats::setNames(
        stats::quantile(z, probs = q_arr, na.rm = TRUE, names = FALSE),
        q_names
      )), by = date]
      if (isTRUE(log_transform)) {
        for (q in q_names) data.table::set(q_dt, j = q, value = expm1(q_dt[[q]]))
      }
      df_out <- merge(df_out, q_dt, by = "date", all.x = TRUE)
      data.table::setorder(df_out, date)
    }

    df_out <- .nm_attach_paired_columns(
      df_out, df, predict_fn, phi = phi, paired_mode = paired_mode,
      is_log_arith = is_log_arith, is_log_geom = is_log_geom,
      paired_floor = pf
    )
    if (verbose) log$info("Normalisation complete.")
    data.table::setDF(df_out)
    return(df_out)
  }

  # aggregate = FALSE: the full per-seed wide table.
  samples <- data.table::rbindlist(all_samples)
  wide <- data.table::dcast(samples, date ~ seed, value.var = "normalised")
  observed <- samples[, .(observed = mean(observed, na.rm = TRUE)), by = date]
  df_out <- merge(observed, wide, by = "date", all = TRUE)
  data.table::setorder(df_out, date)
  seed_cols <- setdiff(colnames(df_out), c("date", "observed"))
  if (is_log_arith) {
    for (s in seed_cols) {
      data.table::set(df_out, j = s, value = .nm_back_transform_values(
        df_out[[s]], smearing_factor = phi
      ))
    }
  } else if (is_log_geom) {
    for (s in seed_cols) data.table::set(df_out, j = s, value = expm1(df_out[[s]]))
  }
  if (isTRUE(log_transform)) df_out[, observed := expm1(observed)]
  data.table::setDF(df_out)
  df_out
}


# Append factual, weather_effect and paired columns when pairing is enabled.
.nm_attach_paired_columns <- function(df_out, df, predict_fn, phi, paired_mode,
                                      is_log_arith, is_log_geom,
                                      paired_floor = 1e-6,
                                      fact_raw_precomputed = NULL) {
  if (is.null(paired_mode)) return(df_out)
  fact_raw <- if (!is.null(fact_raw_precomputed)) {
    fact_raw_precomputed
  } else {
    predict_fn(df)
  }
  fact_vals <- if (is_log_arith) {
    .nm_back_transform_values(fact_raw, smearing_factor = phi)
  } else if (is_log_geom) {
    expm1(fact_raw)
  } else {
    fact_raw
  }
  fact_dt <- data.table::data.table(date = df$date, factual = fact_vals)[
    , .(factual = mean(factual, na.rm = TRUE)), by = date
  ]
  fact_aligned <- fact_dt$factual[match(df_out$date, fact_dt$date)]
  obs_arr <- df_out$observed
  norm_arr <- df_out$normalised
  df_out[, factual := fact_aligned]
  df_out[, weather_effect := fact_aligned - norm_arr]
  df_out[, paired := .nm_compute_paired_series(
    obs_arr, fact_aligned, norm_arr,
    mode = paired_mode, floor = paired_floor
  )]
  df_out
}
