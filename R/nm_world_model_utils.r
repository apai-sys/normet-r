# Shared numerical, calendar, spline, ridge, and coordinate utilities for the
# separable latent atmospheric world model.
#
# Ported from Python normet world_model/_common.py (plus internal coordinate
# and serialisation helpers from world_model/latent_wm.py). All helpers in
# this file are package-internal (@noRd).


#' Parse Timestamps into POSIXct
#' @noRd
.nm_wm_parse_timestamps <- function(x, tz = "UTC") {
  if (inherits(x, "POSIXct")) {
    return(x)
  }
  if (inherits(x, "POSIXlt")) {
    return(as.POSIXct(x))
  }
  if (inherits(x, "Date")) {
    return(as.POSIXct(format(x, "%Y-%m-%d"), tz = tz))
  }
  s <- trimws(as.character(x))
  if (length(s) == 0L) {
    return(as.POSIXct(character(0), tz = tz))
  }
  # Normalise ISO-8601 'T' separator and trailing 'Z'
  s_clean <- sub("Z$", "", s)
  s_clean <- sub("T", " ", s_clean, fixed = TRUE)
  out <- suppressWarnings(as.POSIXct(
    s_clean,
    format = "%Y-%m-%d %H:%M:%OS",
    tz = tz
  ))
  miss <- is.na(out) & !is.na(x)
  if (any(miss)) {
    out[miss] <- suppressWarnings(as.POSIXct(
      s_clean[miss],
      format = "%Y-%m-%d",
      tz = tz
    ))
  }
  miss2 <- is.na(out) & !is.na(x)
  if (any(miss2)) {
    out[miss2] <- suppressWarnings(as.POSIXct(s_clean[miss2], tz = tz))
  }
  out
}


#' Return a Time-Sorted Data Frame with Valid POSIXct Timestamps
#' @noRd
.nm_wm_ensure_datetime_frame <- function(df, date_col = "date") {
  if (!is.data.frame(df)) {
    stop("Input must be a data.frame.", call. = FALSE)
  }
  out <- as.data.frame(df, stringsAsFactors = FALSE)
  if (!date_col %in% names(out)) {
    stop(sprintf(
      "Input data frame must contain a '%s' column.",
      date_col
    ), call. = FALSE)
  }
  dates <- .nm_wm_parse_timestamps(out[[date_col]])
  if (anyNA(dates)) {
    stop("Input data frame contains NA timestamps.", call. = FALSE)
  }
  out[[date_col]] <- dates
  if (length(dates) > 1L && any(diff(as.numeric(dates)) < 0.0)) {
    ord <- order(as.numeric(dates))
    out <- out[ord, , drop = FALSE]
    rownames(out) <- NULL
  }
  out
}


#' Extract Time-Sorted De-Duplicated Frame for One Panel Station
#' @noRd
.nm_wm_extract_unit_frame <- function(work, unit_col, unit_id, date_col = "date") {
  sub_df <- work[work[[unit_col]] == unit_id, , drop = FALSE]
  sub_df <- .nm_wm_ensure_datetime_frame(sub_df, date_col = date_col)
  keep <- !duplicated(as.numeric(sub_df[[date_col]]))
  sub_df <- sub_df[keep, , drop = FALSE]
  rownames(sub_df) <- NULL
  sub_df
}


#' Align a Timestamp to Reference Timezone
#' @noRd
.nm_wm_align_timestamp <- function(ts, ref_dates) {
  tz <- attr(ref_dates, "tzone")
  if (is.null(tz) || length(tz) == 0L || !nzchar(tz[1L])) {
    tz <- "UTC"
  } else {
    tz <- tz[1L]
  }
  if (inherits(ts, "POSIXct")) {
    out <- ts[1L]
    attr(out, "tzone") <- tz
    return(out)
  }
  if (inherits(ts, "POSIXlt")) {
    out <- as.POSIXct(ts[1L])
    attr(out, "tzone") <- tz
    return(out)
  }
  if (inherits(ts, "Date")) {
    return(as.POSIXct(format(ts[1L], "%Y-%m-%d"), tz = tz))
  }
  parsed <- .nm_wm_parse_timestamps(ts[1L], tz = tz)
  if (is.na(parsed)) {
    stop(sprintf("Could not parse timestamp '%s'.", as.character(ts[1L])), call. = FALSE)
  }
  parsed
}


#' Calendar Harmonic Basis Column Count
#' @noRd
.nm_wm_calendar_basis_width <- function(span_days, n_harmonics) {
  k <- max(1L, as.integer(n_harmonics))
  d <- as.numeric(span_days)
  as.integer(3L + 2L * k + (if (d >= 90.0) 1L else 0L) + (if (d >= 180.0) 2L * k else 0L))
}


#' Pin Calendar Basis Epoch, Span, and Column Count at Fit Time
#' @noRd
.nm_wm_calendar_basis_state <- function(dates, n_harmonics = 2L) {
  h <- max(1L, as.integer(n_harmonics))
  n <- length(dates)
  if (n == 0L) {
    return(list(
      t0 = NULL,
      span_sec = 3600.0,
      span_days = 3600.0 / 86400.0,
      n_harmonics = h,
      n_cols = 0L
    ))
  }
  span_sec <- if (n > 1L) {
    as.numeric(difftime(dates[n], dates[1L], units = "secs"))
  } else {
    1.0
  }
  span_sec <- max(span_sec, 3600.0)
  span_days <- span_sec / 86400.0
  list(
    t0 = dates[1L],
    span_sec = span_sec,
    span_days = span_days,
    n_harmonics = h,
    n_cols = .nm_wm_calendar_basis_width(span_days, h)
  )
}


#' Infer Legacy Calendar Basis State from Stored Column Width
#' @noRd
.nm_wm_legacy_calendar_basis <- function(dates, n_cal, n_harmonics = 2L) {
  state <- .nm_wm_calendar_basis_state(dates, n_harmonics = n_harmonics)
  width <- as.integer(n_cal)
  k <- max(1L, as.integer(n_harmonics))
  w0 <- .nm_wm_calendar_basis_width(0.0, k)
  w1 <- .nm_wm_calendar_basis_width(90.0, k)
  w2 <- .nm_wm_calendar_basis_width(180.0, k)
  if (width <= 0L || !(width %in% c(w0, w1, w2))) {
    return(state)
  }
  sd_cur <- as.numeric(state$span_days)
  if (width == w0) {
    state$span_days <- min(sd_cur, 89.0)
  } else if (width == w1) {
    state$span_days <- min(max(sd_cur, 90.0), 179.0)
  } else {
    state$span_days <- max(sd_cur, 180.0)
  }
  state$n_cols <- width
  state
}


#' Build Smooth Trend plus Diurnal, Weekly, and Annual Harmonic Basis
#' @noRd
.nm_wm_build_calendar_basis <- function(dates, n_harmonics = 2L, state = NULL) {
  n <- length(dates)
  if (n == 0L) {
    return(matrix(numeric(0), nrow = 0L, ncol = 0L))
  }
  st <- if (is.null(state)) {
    .nm_wm_calendar_basis_state(dates, n_harmonics = n_harmonics)
  } else {
    state
  }
  k_max <- max(1L, as.integer(st$n_harmonics))
  span_sec <- as.numeric(st$span_sec)
  span_days <- as.numeric(st$span_days)
  ref <- if (is.null(st$t0)) dates[1L] else .nm_wm_align_timestamp(st$t0, dates)

  t_norm <- as.numeric(difftime(dates, ref, units = "secs")) / span_sec - 0.5
  tz <- attr(dates, "tzone")
  tz_use <- if (is.null(tz) || length(tz) == 0L || !nzchar(tz[1L])) "UTC" else tz[1L]
  lt <- as.POSIXlt(dates, tz = tz_use)
  hr <- as.numeric(lt$hour) + as.numeric(lt$min) / 60.0
  doy <- as.numeric(lt$yday) + 1.0
  dw <- as.numeric((lt$wday + 6L) %% 7L)

  cols <- list(t_norm)
  if (span_days >= 90.0) {
    cols[[length(cols) + 1L]] <- t_norm^2
  }
  for (k in seq_len(k_max)) {
    ang_d <- 2.0 * pi * k * hr / 24.0
    cols[[length(cols) + 1L]] <- sin(ang_d)
    cols[[length(cols) + 1L]] <- cos(ang_d)
    if (span_days >= 180.0) {
      ang_a <- 2.0 * pi * k * doy / 365.25
      cols[[length(cols) + 1L]] <- sin(ang_a)
      cols[[length(cols) + 1L]] <- cos(ang_a)
    }
  }
  ang_w <- 2.0 * pi * dw / 7.0
  cols[[length(cols) + 1L]] <- sin(ang_w)
  cols[[length(cols) + 1L]] <- cos(ang_w)
  do.call(cbind, cols)
}


#' Map Calendar Component Names to 1-Based Basis Column Indices
#' @noRd
.nm_wm_calendar_basis_groups <- function(state) {
  k_max <- max(1L, as.integer(state$n_harmonics))
  span_days <- as.numeric(state$span_days)
  trend <- 1L
  annual <- integer(0)
  daily <- integer(0)
  j <- 2L
  if (span_days >= 90.0) {
    trend <- c(trend, j)
    j <- j + 1L
  }
  for (k in seq_len(k_max)) {
    daily <- c(daily, j, j + 1L)
    j <- j + 2L
    if (span_days >= 180.0) {
      annual <- c(annual, j, j + 1L)
      j <- j + 2L
    }
  }
  groups <- list(
    date_unix = trend,
    day_julian = annual,
    weekday = c(j, j + 1L),
    hour = daily
  )
  groups[vapply(groups, function(v) length(v) > 0L, logical(1L))]
}


#' Population Column Variance Helper
#' @noRd
.nm_wm_col_pop_var <- function(M) {
  n <- nrow(M)
  if (n == 0L) {
    return(rep(0.0, ncol(M)))
  }
  mu <- colMeans(M)
  centered <- sweep(M, MARGIN = 2L, STATS = mu, FUN = "-")
  colMeans(centered^2)
}


#' Standardize Feature Matrix (Fit)
#' @noRd
.nm_wm_standardize_fit <- function(X) {
  arr <- if (is.matrix(X)) {
    storage.mode(X) <- "double"
    X
  } else {
    matrix(as.numeric(X), ncol = 1L)
  }
  p <- ncol(arr)
  if (p == 0L) {
    return(list(
      Z = arr,
      mu = numeric(0),
      sd = numeric(0)
    ))
  }
  n <- nrow(arr)
  mu <- numeric(p)
  sd_v <- numeric(p)
  filled <- arr
  for (j in seq_len(p)) {
    v <- arr[, j]
    fin <- is.finite(v)
    mj <- if (any(fin)) mean(v[fin]) else 0.0
    if (!is.finite(mj)) mj <- 0.0
    mu[j] <- mj
    if (!all(fin)) {
      v[!fin] <- mj
      filled[, j] <- v
    }
    sj <- if (n > 0L) sqrt(mean((v - mj)^2)) else 1.0
    sd_v[j] <- if (is.finite(sj) && sj > 1e-12) sj else 1.0
  }
  Z <- sweep(sweep(filled, MARGIN = 2L, STATS = mu, FUN = "-"), MARGIN = 2L, STATS = sd_v, FUN = "/")
  list(Z = Z, mu = mu, sd = sd_v)
}


#' Standardize Feature Matrix (Apply)
#' @noRd
.nm_wm_standardize_apply <- function(X, mu, sd) {
  arr <- if (is.matrix(X)) {
    storage.mode(X) <- "double"
    X
  } else {
    matrix(as.numeric(X), ncol = 1L)
  }
  p <- ncol(arr)
  if (p == 0L) {
    return(arr)
  }
  filled <- arr
  for (j in seq_len(p)) {
    v <- arr[, j]
    fin <- is.finite(v)
    if (!all(fin)) {
      v[!fin] <- mu[j]
      filled[, j] <- v
    }
  }
  sweep(sweep(filled, MARGIN = 2L, STATS = mu, FUN = "-"), MARGIN = 2L, STATS = sd, FUN = "/")
}


#' Multi-Output Ridge Regression with Feature Standardization
#' @noRd
.nm_wm_ridge_fit <- function(X, Y, alpha = 1.0) {
  Y_arr <- if (is.matrix(Y)) {
    storage.mode(Y) <- "double"
    Y
  } else {
    matrix(as.numeric(Y), ncol = 1L)
  }
  std <- .nm_wm_standardize_fit(X)
  Z <- std$Z
  y_mu <- colMeans(Y_arr)
  Yc <- sweep(Y_arr, MARGIN = 2L, STATS = y_mu, FUN = "-")
  p <- ncol(Z)
  m <- ncol(Y_arr)
  if (p == 0L) {
    return(list(
      coef = matrix(0.0, nrow = 0L, ncol = m),
      intercept = as.numeric(y_mu),
      mu = std$mu,
      sd = std$sd
    ))
  }
  gram <- crossprod(Z) + diag(max(as.numeric(alpha), 1e-8), nrow = p, ncol = p)
  rhs <- crossprod(Z, Yc)
  coef <- tryCatch(
    solve(gram, rhs),
    error = function(e) qr.solve(gram, rhs)
  )
  if (!is.matrix(coef)) {
    coef <- matrix(as.numeric(coef), nrow = p, ncol = m)
  }
  list(
    coef = coef,
    intercept = as.numeric(y_mu),
    mu = std$mu,
    sd = std$sd
  )
}


#' Predict from Fitted Multi-Output Ridge Regression
#' @noRd
.nm_wm_ridge_predict <- function(X, coef, intercept, mu, sd) {
  n <- nrow(X)
  m <- length(intercept)
  if (ncol(X) == 0L) {
    return(matrix(rep(as.numeric(intercept), each = n), nrow = n, ncol = m))
  }
  Z <- .nm_wm_standardize_apply(X, mu, sd)
  pred <- Z %*% coef
  sweep(pred, MARGIN = 2L, STATS = as.numeric(intercept), FUN = "+")
}


#' Select Multi-Output Ridge Penalty via Exact SVD Leave-One-Out CV
#' @noRd
.nm_wm_ridge_cv_fit <- function(X, Y, alphas = c(1e-2, 1e-1, 1.0, 10.0, 100.0)) {
  Y_arr <- if (is.matrix(Y)) {
    storage.mode(Y) <- "double"
    Y
  } else {
    matrix(as.numeric(Y), ncol = 1L)
  }
  n <- nrow(X)
  p <- ncol(X)
  if (p == 0L || n < 5L) {
    a0 <- if (length(alphas) > 0L) as.numeric(alphas[1L]) else 1.0
    fit0 <- .nm_wm_ridge_fit(X, Y_arr, alpha = a0)
    fit0$alpha <- a0
    return(fit0)
  }
  std <- .nm_wm_standardize_fit(X)
  Z <- std$Z
  y_mu <- colMeans(Y_arr)
  Yc <- sweep(Y_arr, MARGIN = 2L, STATS = y_mu, FUN = "-")
  sv <- svd(Z)
  U <- sv$u
  s <- sv$d
  V <- sv$v
  s2 <- s^2
  UtY <- crossprod(U, Yc)
  U2 <- U^2
  eps <- .Machine$double.eps

  best_alpha <- as.numeric(alphas[1L])
  best_mse <- Inf
  for (a in alphas) {
    alpha <- max(as.numeric(a), 1e-8)
    d <- s2 / (s2 + alpha)
    denom <- pmax(1.0 - 1.0 / n - as.numeric(U2 %*% d), eps)
    pred_c <- U %*% sweep(UtY, MARGIN = 1L, STATS = d, FUN = "*")
    loo_mat <- sweep(Yc - pred_c, MARGIN = 1L, STATS = denom, FUN = "/")
    mse <- mean(loo_mat^2)
    if (is.finite(mse) && mse < best_mse) {
      best_mse <- mse
      best_alpha <- alpha
    }
  }
  scale_v <- ifelse(s2 + best_alpha > 1e-12, s / (s2 + best_alpha), 0.0)
  coef <- sweep(V, MARGIN = 2L, STATS = scale_v, FUN = "*") %*% UtY
  if (!is.matrix(coef)) {
    coef <- matrix(as.numeric(coef), nrow = p, ncol = ncol(Y_arr))
  }
  list(
    coef = coef,
    intercept = as.numeric(y_mu),
    mu = std$mu,
    sd = std$sd,
    alpha = best_alpha
  )
}


#' Contiguous Blocked Time-Series CV Folds with Optional Embargo
#' @noRd
.nm_wm_blocked_folds <- function(n, n_splits = 3L, embargo = 0L) {
  n <- as.integer(n)
  all_idx <- seq_len(n)
  if (n < 9L) {
    return(list(list(train = all_idx, test = all_idx)))
  }
  k <- max(2L, min(as.integer(n_splits), n %/% 5L))
  edges <- as.integer(floor(seq(from = 0, to = n, length.out = k + 1L)))
  emb <- min(max(0L, as.integer(embargo)), max(0L, n %/% (2L * k) - 1L))
  folds <- list()
  for (i in seq_len(k)) {
    s_i <- edges[i] + 1L
    e_i <- edges[i + 1L]
    if (e_i < s_i) next
    te <- seq.int(s_i, e_i)
    left_end <- s_i - 1L - emb
    right_start <- e_i + 1L + emb
    tr_left <- if (left_end >= 1L) seq.int(1L, left_end) else integer(0)
    tr_right <- if (right_start <= n) seq.int(right_start, n) else integer(0)
    tr <- c(tr_left, tr_right)
    if (length(tr) == 0L) {
      tr <- all_idx[-te]
    }
    if (length(tr) > 0L && length(te) > 0L) {
      folds[[length(folds) + 1L]] <- list(train = tr, test = te)
    }
  }
  if (length(folds) == 0L) {
    return(list(list(train = all_idx, test = all_idx)))
  }
  folds
}


#' Day-Interleaved Block CV Folds with Boundary Embargo
#' @noRd
.nm_wm_day_interleaved_folds <- function(n, block_len = 24L, n_splits = 3L, embargo = 0L) {
  n <- as.integer(n)
  b <- max(1L, as.integer(block_len))
  k <- max(2L, as.integer(n_splits))
  if (n < b * k * 2L) {
    return(.nm_wm_blocked_folds(n, n_splits = k, embargo = embargo))
  }
  idx <- seq_len(n)
  emb <- min(max(0L, as.integer(embargo)), max(0L, ((k - 1L) * b) %/% 2L - 2L))
  block_ids <- ((idx - 1L) %/% b) %% k
  folds <- list()
  for (f in seq.int(0L, k - 1L)) {
    te_mask <- block_ids == f
    te <- idx[te_mask]
    if (emb > 0L) {
      emb_mask <- te_mask
      for (off in seq_len(emb)) {
        emb_mask[seq_len(n - off)] <- emb_mask[seq_len(n - off)] | te_mask[(off + 1L):n]
        emb_mask[(off + 1L):n] <- emb_mask[(off + 1L):n] | te_mask[seq_len(n - off)]
      }
      tr <- idx[!emb_mask]
      if (length(tr) == 0L) {
        tr <- idx[!te_mask]
      }
    } else {
      tr <- idx[!te_mask]
    }
    if (length(tr) > 0L && length(te) > 0L) {
      folds[[length(folds) + 1L]] <- list(train = tr, test = te)
    }
  }
  if (length(folds) == 0L) {
    return(.nm_wm_blocked_folds(n, n_splits = k, embargo = embargo))
  }
  folds
}


#' Extract Numeric Matrix from Data Frame Columns
#' @noRd
.nm_wm_numeric_matrix <- function(df, cols) {
  n <- nrow(df)
  if (length(cols) == 0L) {
    return(matrix(numeric(0), nrow = n, ncol = 0L))
  }
  mat <- matrix(0.0, nrow = n, ncol = length(cols))
  for (j in seq_along(cols)) {
    mat[, j] <- suppressWarnings(as.numeric(df[[cols[j]]]))
  }
  colnames(mat) <- cols
  mat
}


#' Linear or Degree-2 Standardized Meteorological Design Matrix
#' @noRd
.nm_wm_met_feature_matrix <- function(df, met_cols, degree = 1L, fit_stats = NULL) {
  cols <- as.character(met_cols)
  n <- nrow(df)
  if (length(cols) == 0L) {
    return(list(
      X = matrix(numeric(0), nrow = n, ncol = 0L),
      stats = list(mu = numeric(0), sd = numeric(0))
    ))
  }
  X_raw <- .nm_wm_numeric_matrix(df, cols)
  if (is.null(fit_stats)) {
    std <- .nm_wm_standardize_fit(X_raw)
    Z <- std$Z
    stats_out <- list(mu = std$mu, sd = std$sd)
  } else {
    Z <- .nm_wm_standardize_apply(X_raw, fit_stats$mu, fit_stats$sd)
    stats_out <- fit_stats
  }
  if (as.integer(degree) <= 1L || ncol(Z) == 0L) {
    return(list(X = Z, stats = stats_out))
  }
  k_inter <- min(ncol(Z), 8L)
  Z_sub <- Z[, seq_len(k_inter), drop = FALSE]
  Z_tan <- tanh(0.5 * Z_sub)
  softplus_neg <- log1p(exp(-pmin(pmax(Z_sub, -6.0), 6.0)))
  inter_cols <- list()
  if (k_inter >= 2L) {
    for (i in seq_len(k_inter - 1L)) {
      for (j in seq.int(i + 1L, k_inter)) {
        inter_cols[[length(inter_cols) + 1L]] <- Z_tan[, i] * Z_tan[, j]
      }
    }
  }
  X_out <- if (length(inter_cols) > 0L) {
    cbind(Z, softplus_neg, do.call(cbind, inter_cols))
  } else {
    cbind(Z, softplus_neg)
  }
  list(X = X_out, stats = stats_out)
}


#' Deduplicate Sorted Interior Spline Knots
#' @noRd
.nm_wm_dedup_knots <- function(q, min_gap = 1e-5) {
  qs <- sort(as.numeric(q))
  kept <- numeric(0)
  for (v in qs) {
    if (is.finite(v) && (length(kept) == 0L || v - kept[length(kept)] >= min_gap)) {
      kept <- c(kept, v)
    }
  }
  kept
}


#' Apply Truncated-Power Linear GAM Spline Basis
#' @noRd
.nm_wm_gam_basis_apply <- function(X, state) {
  Z <- .nm_wm_standardize_apply(X, state$mu, state$sd)
  if (ncol(Z) == 0L) {
    return(matrix(numeric(0), nrow = nrow(Z), ncol = 0L))
  }
  terms <- list()
  for (j in seq_along(state$knots)) {
    zj <- Z[, j]
    terms[[length(terms) + 1L]] <- zj
    ks <- state$knots[[j]]
    for (qk in ks) {
      terms[[length(terms) + 1L]] <- pmax(zj - as.numeric(qk), 0.0)
    }
  }
  do.call(cbind, terms)
}


#' Fit Truncated-Power Linear GAM Spline Basis with Interior Quantile Knots
#' @noRd
.nm_wm_gam_basis_fit <- function(X, n_knots = 6L) {
  std <- .nm_wm_standardize_fit(X)
  Z <- std$Z
  if (ncol(Z) == 0L) {
    return(list(
      X = matrix(numeric(0), nrow = nrow(Z), ncol = 0L),
      state = list(mu = std$mu, sd = std$sd, knots = list())
    ))
  }
  q_probs <- seq(from = 0.10, to = 0.90, length.out = max(2L, as.integer(n_knots)))
  knots <- lapply(seq_len(ncol(Z)), function(j) {
    .nm_wm_dedup_knots(as.numeric(
      stats::quantile(Z[, j], probs = q_probs, names = FALSE, type = 7L)
    ))
  })
  st <- list(mu = std$mu, sd = std$sd, knots = knots)
  list(X = .nm_wm_gam_basis_apply(X, st), state = st)
}


#' Build Meteorological Action Design Matrix
#' @noRd
.nm_wm_build_met_design <- function(df,
                                    met_cols,
                                    met_head = "gam",
                                    degree = 1L,
                                    n_knots = 6L,
                                    state = NULL) {
  cols <- as.character(met_cols)
  head_eff <- tolower(trimws(as.character(
    if (!is.null(state)) state$met_head else met_head
  )))
  if (!head_eff %in% c("gam", "linear", "poly", "tree")) {
    stop(sprintf(
      "`met_head` must be 'gam', 'linear', 'poly', or 'tree', got '%s'.",
      head_eff
    ), call. = FALSE)
  }
  n <- nrow(df)
  if (length(cols) == 0L) {
    return(list(
      X = matrix(numeric(0), nrow = n, ncol = 0L),
      state = list(
        met_head = head_eff,
        stats = list(mu = numeric(0), sd = numeric(0)),
        gam_state = list(mu = numeric(0), sd = numeric(0), knots = list())
      )
    ))
  }
  if (head_eff %in% c("linear", "tree", "poly")) {
    deg_eff <- if (head_eff == "poly") {
      if (!is.null(state) && !is.null(state$degree)) {
        as.integer(state$degree)
      } else {
        max(2L, as.integer(degree))
      }
    } else {
      1L
    }
    res <- .nm_wm_met_feature_matrix(
      df,
      cols,
      degree = deg_eff,
      fit_stats = if (!is.null(state)) state$stats else NULL
    )
    out_state <- list(met_head = head_eff, stats = res$stats)
    if (head_eff == "poly") {
      out_state$degree <- deg_eff
    }
    return(list(X = res$X, state = out_state))
  }
  X_raw <- .nm_wm_numeric_matrix(df, cols)
  if (is.null(state)) {
    gam <- .nm_wm_gam_basis_fit(X_raw, n_knots = n_knots)
    return(list(
      X = gam$X,
      state = list(met_head = "gam", gam_state = gam$state)
    ))
  }
  list(
    X = .nm_wm_gam_basis_apply(X_raw, state$gam_state),
    state = state
  )
}


#' Bijective Shifted Box-Cox Transform
#' @noRd
.nm_wm_shifted_power <- function(y, gamma) {
  arr <- as.numeric(y)
  g <- as.numeric(gamma)[1L]
  if (abs(g - 1.0) <= 1e-6) {
    return(arr)
  }
  pos <- pmax(arr, 0.0)
  if (abs(g) <= 1e-6) {
    return(log1p(pos))
  }
  ((pos + 1.0)^g - 1.0) / g
}


#' Inverse Shifted Box-Cox Transform with Clamp Tracking
#' @noRd
.nm_wm_inv_shifted_power_checked <- function(s, gamma) {
  arr <- as.numeric(s)
  g <- as.numeric(gamma)[1L]
  if (abs(g - 1.0) <= 1e-6) {
    return(list(values = arr, n_clamped = 0L))
  }
  if (abs(g) <= 1e-6) {
    clipped <- pmin(pmax(arr, -30.0), 30.0)
    ex <- expm1(clipped)
    n_cl <- sum(is.finite(arr) & ((arr < -30.0) | (arr > 30.0) | (ex < 0.0)))
    return(list(values = pmax(ex, 0.0), n_clamped = as.integer(n_cl)))
  }
  raw_inner <- 1.0 + g * arr
  raw_y <- (pmax(raw_inner, 1e-12)^(1.0 / g)) - 1.0
  n_cl <- sum(is.finite(arr) & ((raw_inner <= 1e-12) | (raw_y < 0.0)))
  list(values = pmax(raw_y, 0.0), n_clamped = as.integer(n_cl))
}


#' Inverse Shifted Box-Cox Transform
#' @noRd
.nm_wm_inv_shifted_power <- function(s, gamma) {
  .nm_wm_inv_shifted_power_checked(s, gamma)$values
}


#' Fast OOF Multi-Output Separability Diagnostics
#' @noRd
.nm_wm_fast_oof_separability <- function(S, X_met, X_cal, folds, alpha = 2.0) {
  S_mat <- if (is.matrix(S)) S else matrix(as.numeric(S), ncol = 1L)
  n <- nrow(S_mat)
  m_dim <- ncol(S_mat)
  if (n < 12L || m_dim == 0L || ncol(X_met) == 0L) {
    return(list(
      rc = 0.0,
      rho = 0.0,
      resid = matrix(0.0, nrow = n, ncol = m_dim),
      fvu = 0.0
    ))
  }
  X_full <- if (ncol(X_cal) > 0L) cbind(X_cal, X_met) else X_met
  S_hat <- matrix(0.0, nrow = n, ncol = m_dim)
  for (fd in folds) {
    fit <- .nm_wm_ridge_fit(X_full[fd$train, , drop = FALSE], S_mat[fd$train, , drop = FALSE], alpha = alpha)
    S_hat[fd$test, ] <- .nm_wm_ridge_predict(
      X_full[fd$test, , drop = FALSE], fit$coef, fit$intercept, fit$mu, fit$sd
    )
  }
  R <- S_mat - S_hat
  R2 <- R^2
  fvu <- mean(colMeans(R2) / pmax(.nm_wm_col_pop_var(S_mat), 1e-12))
  C_pred <- matrix(0.0, nrow = n, ncol = m_dim)
  V_pred <- matrix(0.0, nrow = n, ncol = m_dim)
  for (fd in folds) {
    c_fit <- .nm_wm_ridge_fit(X_met[fd$train, , drop = FALSE], R[fd$train, , drop = FALSE], alpha = alpha)
    C_pred[fd$test, ] <- .nm_wm_ridge_predict(
      X_met[fd$test, , drop = FALSE], c_fit$coef, c_fit$intercept, c_fit$mu, c_fit$sd
    )
    v_fit <- .nm_wm_ridge_fit(X_met[fd$train, , drop = FALSE], R2[fd$train, , drop = FALSE], alpha = alpha)
    V_pred[fd$test, ] <- .nm_wm_ridge_predict(
      X_met[fd$test, , drop = FALSE], v_fit$coef, v_fit$intercept, c_fit$mu, c_fit$sd
    )
  }
  rc_vals <- numeric(m_dim)
  rho_vals <- numeric(m_dim)
  for (j in seq_len(m_dim)) {
    rj <- R[, j]
    r2j <- R2[, j]
    vj <- V_pred[, j]
    e0 <- mean(r2j)
    if (e0 <= 1e-12) {
      rc_vals[j] <- 0.0
      rho_vals[j] <- 0.0
      next
    }
    rc_vals[j] <- max(0.0, (e0 - mean((rj - C_pred[, j])^2)) / e0)
    sst <- mean((r2j - mean(r2j))^2)
    r2_var <- if (sst > 1e-12) 1.0 - mean((r2j - vj)^2) / sst else 0.0
    if (r2_var > 0.0) {
      sv <- sqrt(pmax(vj, 0.0))
      rho_vals[j] <- min(max(2.0 * mean((sv - mean(sv))^2) / e0, 0.0), 2.0)
    } else {
      rho_vals[j] <- 0.0
    }
  }
  list(rc = mean(rc_vals), rho = mean(rho_vals), resid = R, fvu = fvu)
}


#' Precompute Fold Ridge Operator
#' @noRd
.nm_wm_fold_ridge_op <- function(X_tr, X_te, alpha) {
  p <- ncol(X_tr)
  if (p == 0L) {
    return(list(
      A = matrix(numeric(0), nrow = 0L, ncol = nrow(X_tr)),
      Z_te = matrix(numeric(0), nrow = nrow(X_te), ncol = 0L)
    ))
  }
  std <- .nm_wm_standardize_fit(X_tr)
  Z_tr <- std$Z
  Z_te <- .nm_wm_standardize_apply(X_te, std$mu, std$sd)
  gram <- crossprod(Z_tr) + diag(max(as.numeric(alpha), 1e-8), nrow = p, ncol = p)
  A <- tryCatch(
    solve(gram, t(Z_tr)),
    error = function(e) qr.solve(gram, t(Z_tr))
  )
  list(A = A, Z_te = Z_te)
}


#' Build Precomputed Fold Projector for Fast Coordinate Search
#' @noRd
.nm_wm_build_fold_projector <- function(X_cal,
                                        X_met_design,
                                        X_met_audit,
                                        folds,
                                        alpha_mean = 1.0,
                                        alpha_audit = 2.0) {
  X_full <- if (ncol(X_met_design) > 0L) cbind(X_cal, X_met_design) else X_cal
  n_c <- ncol(X_cal)
  n_folds <- length(folds)
  full_tr <- vector("list", n_folds)
  full_te <- vector("list", n_folds)
  met_tr <- vector("list", n_folds)
  met_te <- vector("list", n_folds)
  met_act_te <- vector("list", n_folds)
  for (k in seq_len(n_folds)) {
    tr <- folds[[k]]$train
    te <- folds[[k]]$test
    op_f <- .nm_wm_fold_ridge_op(X_full[tr, , drop = FALSE], X_full[te, , drop = FALSE], alpha_mean)
    op_m <- .nm_wm_fold_ridge_op(X_met_audit[tr, , drop = FALSE], X_met_audit[te, , drop = FALSE], alpha_audit)
    full_tr[[k]] <- op_f$A
    full_te[[k]] <- op_f$Z_te
    if (ncol(op_f$Z_te) > n_c) {
      met_act_te[[k]] <- op_f$Z_te[, seq.int(n_c + 1L, ncol(op_f$Z_te)), drop = FALSE]
    } else {
      met_act_te[[k]] <- matrix(numeric(0), nrow = length(te), ncol = 0L)
    }
    met_tr[[k]] <- op_m$A
    met_te[[k]] <- op_m$Z_te
  }
  list(
    folds = folds,
    full_tr = full_tr,
    full_te = full_te,
    met_tr = met_tr,
    met_te = met_te,
    met_action_te = met_act_te,
    n_cal = as.integer(n_c)
  )
}


#' Fast OOF Separability Scoring Using Precomputed Fold Operators
#' @noRd
.nm_wm_fast_oof_separability_proj <- function(S, proj) {
  S_mat <- if (is.matrix(S)) S else matrix(as.numeric(S), ncol = 1L)
  n <- nrow(S_mat)
  m_dim <- ncol(S_mat)
  if (n < 12L || m_dim == 0L || (length(proj$met_te) > 0L && ncol(proj$met_te[[1L]]) == 0L)) {
    return(c(rc = 0.0, het = 0.0, fvu = 0.0))
  }
  S_hat <- matrix(0.0, nrow = n, ncol = m_dim)
  m_hat <- matrix(0.0, nrow = n, ncol = m_dim)
  n_c <- proj$n_cal
  for (k in seq_along(proj$folds)) {
    tr <- proj$folds[[k]]$train
    te <- proj$folds[[k]]$test
    y_tr <- S_mat[tr, , drop = FALSE]
    mu_y <- colMeans(y_tr)
    if (nrow(proj$full_tr[[k]]) > 0L) {
      yc_tr <- sweep(y_tr, MARGIN = 2L, STATS = mu_y, FUN = "-")
      coef <- proj$full_tr[[k]] %*% yc_tr
      S_hat[te, ] <- sweep(proj$full_te[[k]] %*% coef, MARGIN = 2L, STATS = mu_y, FUN = "+")
      if (ncol(proj$met_action_te[[k]]) > 0L) {
        m_hat[te, ] <- proj$met_action_te[[k]] %*% coef[seq.int(n_c + 1L, nrow(coef)), , drop = FALSE]
      }
    } else {
      S_hat[te, ] <- matrix(rep(mu_y, each = length(te)), nrow = length(te), ncol = m_dim)
    }
  }
  R <- S_mat - S_hat
  R2 <- R * R
  C_pred <- matrix(0.0, nrow = n, ncol = m_dim)
  for (k in seq_along(proj$folds)) {
    tr <- proj$folds[[k]]$train
    te <- proj$folds[[k]]$test
    r_tr <- R[tr, , drop = FALSE]
    mu_r <- colMeans(r_tr)
    if (nrow(proj$met_tr[[k]]) > 0L) {
      rc_tr <- sweep(r_tr, MARGIN = 2L, STATS = mu_r, FUN = "-")
      C_pred[te, ] <- sweep(proj$met_te[[k]] %*% (proj$met_tr[[k]] %*% rc_tr), MARGIN = 2L, STATS = mu_r, FUN = "+")
    } else {
      C_pred[te, ] <- matrix(rep(mu_r, each = length(te)), nrow = length(te), ncol = m_dim)
    }
  }
  R_orth <- R - C_pred
  fvu <- mean(colMeans(R2) / pmax(.nm_wm_col_pop_var(S_mat), 1e-12))
  rc_vals <- numeric(m_dim)
  het_vals <- numeric(m_dim)
  for (j in seq_len(m_dim)) {
    e0 <- mean(R2[, j])
    if (e0 <= 1e-12) {
      rc_vals[j] <- 0.0
      het_vals[j] <- 0.0
      next
    }
    rc_vals[j] <- max(0.0, (e0 - mean(R_orth[, j]^2)) / e0)
    ra <- abs(R_orth[, j])
    mh <- m_hat[, j]
    sd_ra <- sqrt(mean((ra - mean(ra))^2))
    sd_mh <- sqrt(mean((mh - mean(mh))^2))
    c_val <- if (sd_ra > 1e-12 && sd_mh > 1e-12) {
      stats::cor(ra, mh)
    } else {
      0.0
    }
    if (!is.finite(c_val)) c_val <- 0.0
    het_vals[j] <- max(0.0, c_val * c_val - 0.015)
  }
  c(rc = mean(rc_vals), het = mean(het_vals), fvu = fvu)
}


#' Invertible Unit-Determinant LU Mixing Matrix
#' @noRd
.nm_wm_lu_matrix <- function(theta, m_dim) {
  m_dim <- as.integer(m_dim)
  L <- diag(1.0, nrow = m_dim, ncol = m_dim)
  U <- diag(1.0, nrow = m_dim, ncol = m_dim)
  if (m_dim < 2L) {
    return(L)
  }
  k <- 1L
  for (i in seq.int(2L, m_dim)) {
    for (j in seq_len(i - 1L)) {
      L[i, j] <- as.numeric(theta[k])
      k <- k + 1L
    }
  }
  for (i in seq_len(m_dim - 1L)) {
    for (j in seq.int(i + 1L, m_dim)) {
      U[i, j] <- as.numeric(theta[k])
      k <- k + 1L
    }
  }
  L %*% U
}


#' Exact Condition Number of a Square Matrix via SVD
#' @noRd
.nm_wm_matrix_cond <- function(W) {
  if (length(W) == 0L) {
    return(1.0)
  }
  sv <- tryCatch(svd(W, nu = 0L, nv = 0L)$d, error = function(e) numeric(0))
  if (length(sv) == 0L || any(!is.finite(sv))) {
    return(Inf)
  }
  s_min <- min(sv)
  if (s_min <= 0.0) {
    return(Inf)
  }
  max(sv) / s_min
}


#' Linear Interpolation Bracket on a Sorted Vector
#' @noRd
.nm_wm_interp_sorted_q <- function(sorted_vals, q) {
  n <- length(sorted_vals)
  pos <- as.numeric(q) * (n - 1L)
  lo0 <- as.integer(floor(pos))
  hi0 <- min(lo0 + 1L, n - 1L)
  list(
    lo = as.numeric(sorted_vals[lo0 + 1L]),
    hi = as.numeric(sorted_vals[hi0 + 1L]),
    alpha = pos - lo0
  )
}


#' Physical Meteorological Interaction Augmentation
#' @noRd
.nm_wm_augment_met_physics <- function(df, met_cols) {
  cols <- as.character(met_cols)
  extra <- list()
  get_num <- function(c_name) suppressWarnings(as.numeric(df[[c_name]]))

  if ("ws" %in% cols && "wd" %in% cols && !all(c("u10", "v10") %in% cols)) {
    ws <- get_num("ws")
    wd_rad <- get_num("wd") * pi / 180.0
    extra[["_phys_u"]] <- -ws * sin(wd_rad)
    extra[["_phys_v"]] <- -ws * cos(wd_rad)
  }
  if ("ws" %in% cols && "blh" %in% cols) {
    extra[["_phys_vent"]] <- get_num("ws") * get_num("blh")
  }
  temp_col <- if ("temp" %in% cols) "temp" else if ("t2m" %in% cols) "t2m" else NULL
  if (!is.null(temp_col) && "ssrd" %in% cols) {
    extra[["_phys_photo"]] <- get_num(temp_col) * get_num("ssrd")
  }
  if (length(extra) == 0L) {
    return(list(df = df, cols = cols))
  }
  df_aug <- df
  for (nm in names(extra)) {
    df_aug[[nm]] <- extra[[nm]]
    cols <- c(cols, nm)
  }
  list(df = df_aug, cols = cols)
}


#' Fit Tree Meteorological Action Head (lightgbm with GAM Fallback)
#' @noRd
.nm_wm_fit_tree_head <- function(S, X_cal, X_met_raw, seed = 7654321L) {
  m_dim <- ncol(S)
  cal_std <- .nm_wm_standardize_fit(X_cal)
  cal_stats <- list(mu = cal_std$mu, sd = cal_std$sd)
  c_fit <- .nm_wm_ridge_fit(X_cal, S, alpha = 1.0)
  if (ncol(X_met_raw) == 0L) {
    return(list(
      ok = TRUE,
      cal_stats = cal_stats,
      coef_cal = c_fit$coef,
      intercept = c_fit$intercept,
      tree_models = NULL,
      tree_met_mean = rep(0.0, m_dim)
    ))
  }
  if (!requireNamespace("lightgbm", quietly = TRUE)) {
    warning(
      "Package 'lightgbm' is not installed for met_head = 'tree'; falling back to met_head = 'gam'.",
      call. = FALSE
    )
    return(list(ok = FALSE))
  }
  X_clean <- X_met_raw
  X_clean[!is.finite(X_clean)] <- 0.0

  fit_lgb_multi <- function(resid_mat) {
    models <- vector("list", m_dim)
    preds <- matrix(0.0, nrow = nrow(X_clean), ncol = m_dim)
    for (j in seq_len(m_dim)) {
      dtrain <- lightgbm::lgb.Dataset(
        data = X_clean,
        label = as.numeric(resid_mat[, j])
      )
      params <- list(
        objective = "regression",
        learning_rate = 0.08,
        num_leaves = 15L,
        min_data_in_leaf = max(2L, min(5L, nrow(X_clean) %/% 4L)),
        feature_fraction = 0.9,
        bagging_fraction = 0.9,
        bagging_freq = 1L,
        num_threads = 1L,
        seed = as.integer(seed) + j - 1L,
        verbose = -1L
      )
      bst <- lightgbm::lgb.train(
        params = params,
        data = dtrain,
        nrounds = 60L,
        verbose = -1L
      )
      models[[j]] <- bst
      preds[, j] <- as.numeric(stats::predict(bst, X_clean))
    }
    list(models = models, preds = preds)
  }

  cal_pred0 <- .nm_wm_ridge_predict(X_cal, c_fit$coef, c_fit$intercept, cal_stats$mu, cal_stats$sd)
  step0 <- fit_lgb_multi(S - cal_pred0)
  g0 <- step0$preds
  g0_c <- sweep(g0, MARGIN = 2L, STATS = colMeans(g0), FUN = "-")
  c_fit <- .nm_wm_ridge_fit(X_cal, S - g0_c, alpha = 1.0)
  cal_pred1 <- .nm_wm_ridge_predict(X_cal, c_fit$coef, c_fit$intercept, cal_stats$mu, cal_stats$sd)
  step1 <- fit_lgb_multi(S - cal_pred1)

  list(
    ok = TRUE,
    cal_stats = cal_stats,
    coef_cal = c_fit$coef,
    intercept = c_fit$intercept,
    tree_models = step1$models,
    tree_met_mean = as.numeric(colMeans(step1$preds))
  )
}


#' Serialize Numeric Vector to JSON-Safe List (Preserving Length-1 Arrays)
#' @noRd
.nm_wm_vec_to_json <- function(v) {
  vals <- as.numeric(v)
  if (any(!is.finite(vals))) {
    stop("Cannot serialise non-finite (NA/NaN/Inf) values to world model archive.", call. = FALSE)
  }
  as.list(vals)
}


#' Deserialize JSON List Back to Numeric Vector
#' @noRd
.nm_wm_vec_from_json <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(numeric(0))
  }
  as.numeric(unlist(x, use.names = FALSE))
}


#' Serialize Numeric Matrix Row-Major to JSON-Safe List of Lists
#' @noRd
.nm_wm_mat_to_json <- function(mat) {
  nr <- nrow(mat)
  nc <- ncol(mat)
  if (nr == 0L) {
    return(list())
  }
  if (any(!is.finite(mat))) {
    stop("Cannot serialise non-finite (NA/NaN/Inf) matrix entries to world model archive.", call. = FALSE)
  }
  lapply(seq_len(nr), function(i) {
    if (nc == 0L) list() else as.list(as.numeric(mat[i, ]))
  })
}


#' Deserialize Row-Major JSON List of Lists Back to Numeric Matrix
#' @noRd
.nm_wm_mat_from_json <- function(x, ncol_default = 0L) {
  if (is.null(x) || length(x) == 0L) {
    return(matrix(numeric(0), nrow = 0L, ncol = as.integer(ncol_default)))
  }
  nr <- length(x)
  first <- x[[1L]]
  nc <- length(first)
  if (nc == 0L) {
    return(matrix(numeric(0), nrow = nr, ncol = 0L))
  }
  vals <- unlist(lapply(x, function(row) as.numeric(unlist(row, use.names = FALSE))), use.names = FALSE)
  matrix(vals, nrow = nr, ncol = nc, byrow = TRUE)
}


#' Serialize or Deserialize Meteorological Design State
#' @noRd
.nm_wm_met_state_serde <- function(state, encode = TRUE) {
  out <- list(met_head = as.character(state$met_head %||% "gam"))
  if (!is.null(state$degree)) {
    out$degree <- as.integer(state$degree)
  }
  if (!is.null(state$stats)) {
    if (encode) {
      out$stats <- list(
        .nm_wm_vec_to_json(state$stats$mu),
        .nm_wm_vec_to_json(state$stats$sd)
      )
    } else {
      out$stats <- list(
        mu = .nm_wm_vec_from_json(state$stats[[1L]]),
        sd = .nm_wm_vec_from_json(state$stats[[2L]])
      )
    }
  }
  if (!is.null(state$gam_state)) {
    gs <- state$gam_state
    if (encode) {
      out$gam_state <- list(
        mu = .nm_wm_vec_to_json(gs$mu),
        sd = .nm_wm_vec_to_json(gs$sd),
        knots = lapply(gs$knots, .nm_wm_vec_to_json)
      )
    } else {
      out$gam_state <- list(
        mu = .nm_wm_vec_from_json(gs$mu),
        sd = .nm_wm_vec_from_json(gs$sd),
        knots = lapply(gs$knots, .nm_wm_vec_from_json)
      )
    }
  }
  out
}


#' Serialize or Deserialize Pinned Calendar Basis State
#' @noRd
.nm_wm_calendar_basis_serde <- function(state, encode = TRUE) {
  if (is.null(state)) {
    return(NULL)
  }
  t0 <- state$t0
  t0_val <- if (is.null(t0)) {
    NULL
  } else if (encode) {
    format(as.POSIXct(t0), format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
  } else {
    .nm_wm_parse_timestamps(t0, tz = "UTC")
  }
  list(
    t0 = t0_val,
    span_sec = as.numeric(state$span_sec),
    span_days = as.numeric(state$span_days),
    n_harmonics = as.integer(state$n_harmonics),
    n_cols = as.integer(state$n_cols)
  )
}
