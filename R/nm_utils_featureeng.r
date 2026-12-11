# Feature Engineering Utilities
#
# Ported from Python normet utils/featureeng.py
# Provides cyclical encoding, wind-to-uv decomposition,
# lag features, and rolling-window statistics.

NULL

#' Cyclically Encode a Periodic Variable
#'
#' Replace a periodic feature (e.g., hour of day, day of year, wind direction)
#' with its sine/cosine encoding to preserve circular continuity.
#'
#' @param df A data frame.
#' @param col Character. Column name to encode. Must be numeric in \eqn{[0, period)}.
#' @param period Numeric. Cycle length (e.g., 24 for hour, 365.25 for day of year).
#' @param drop Logical. If TRUE, drop the original column.
#' @param prefix Character. Optional prefix for new columns (defaults to \code{col}).
#'        New columns are named \code{{prefix}_sin} and \code{{prefix}_cos}.
#'
#' @return A data frame with sine/cosine columns appended.
#' @export
nm_cyclical_encode <- function(df, col, period, drop = FALSE, prefix = NULL) {
  if (!col %in% colnames(df)) stop("Column '", col, "' not found in df.")
  if (period <= 0) stop("`period` must be positive.")

  out <- as.data.frame(df)
  base <- prefix %||% col
  theta <- 2 * pi * as.numeric(out[[col]]) / period
  out[[paste0(base, "_sin")]] <- sin(theta)
  out[[paste0(base, "_cos")]] <- cos(theta)
  if (drop) out[[col]] <- NULL
  out
}

#' Decompose Wind Speed and Direction into u/v Components
#'
#' Convert wind speed and meteorological wind direction into
#' zonal (u, east-west) and meridional (v, north-south) components.
#'
#' @param speed Numeric vector. Wind speed (any unit).
#' @param direction_deg Numeric vector. Wind direction in degrees.
#' @param convention Character. \code{"meteorological"} (direction wind is *from*,
#'        clockwise from North) or \code{"oceanographic"} (direction wind is *toward*).
#'
#' @return A data frame with columns \code{u} (zonal) and \code{v} (meridional).
#' @export
nm_wind_to_uv <- function(speed, direction_deg, convention = "meteorological") {
  s <- as.numeric(speed)
  d <- as.numeric(direction_deg)
  if (length(s) != length(d)) stop("`speed` and `direction_deg` must have the same length.")

  rad <- d * pi / 180
  if (convention == "meteorological") {
    u <- -s * sin(rad)
    v <- -s * cos(rad)
  } else if (convention == "oceanographic") {
    u <- s * sin(rad)
    v <- s * cos(rad)
  } else {
    stop("`convention` must be 'meteorological' or 'oceanographic'.")
  }
  data.frame(u = u, v = v)
}

#' Add Lag Features
#'
#' Create lagged copies of specified columns.
#'
#' @param df A data frame with a datetime \code{date} column.
#' @param cols Character vector. Column names to lag.
#' @param lags Integer vector. Positive lag values (e.g., 1, 2, 3).
#' @param group_col Character. Optional column name for within-group lags.
#' @param date_col Character. Date column name. Default \code{"date"}.
#' @param suffix Character. Suffix for new column names. Default \code{"_lag"}.
#' @param freq Optional regular frequency (e.g. \code{"h"}, \code{"D"}, or a
#'   number of seconds). When set, lags shift along a uniform calendar grid
#'   \code{seq(min(date), max(date), by = freq)} instead of physical row
#'   positions, so a missing timestamp yields \code{NA} rather than shifting
#'   across the gap. Duplicate timestamps in \code{date} then raise an error.
#'
#' @return A data frame with lag columns appended.
#' @export
nm_add_lag_features <- function(df, cols, lags, group_col = NULL,
                                date_col = "date", suffix = "_lag",
                                freq = NULL) {
  if (length(cols) == 0 || length(lags) == 0) return(as.data.frame(df))
  if (any(lags <= 0)) stop("`lags` must contain positive integers.")

  out <- df[order(df[[date_col]]), , drop = FALSE]
  if (is.null(freq)) {
    for (c in cols) {
      for (k in lags) {
        name <- paste0(c, suffix, k)
        if (!is.null(group_col)) {
          out[[name]] <- unlist(stats::ave(seq_len(nrow(out)), out[[group_col]],
            FUN = function(idx) {
              x <- out[[c]][idx]
              c(rep(NA, k), x[seq_len(length(x) - k)])
            }))
        } else {
          out[[name]] <- c(rep(NA, k), out[[c]][seq_len(nrow(out) - k)])
        }
      }
    }
    return(out)
  }

  col_list <- unique(cols)
  for (k in lags) {
    for (c in col_list) out[[paste0(c, suffix, k)]] <- NA_real_
  }
  for (sub in .nm_date_slices(out, group_col)) {
    if (length(sub) == 0L) next
    grid <- .nm_date_grid(out[[date_col]][sub], freq, date_col)
    pos <- .nm_grid_positions(out[[date_col]][sub], grid, freq, date_col)
    n_grid <- length(grid)
    for (c in col_list) {
      gv <- rep(NA_real_, n_grid)
      gv[pos] <- as.numeric(out[[c]][sub])
      for (k in lags) {
        shifted <- if (k < n_grid) c(rep(NA_real_, k), gv[seq_len(n_grid - k)]) else {
          rep(NA_real_, n_grid)
        }
        out[[paste0(c, suffix, k)]][sub] <- shifted[pos]
      }
    }
  }
  out
}

#' Add Rolling Window Statistics
#'
#' Compute rolling window statistics (mean, sd, min, max, median, sum) for
#' specified columns.
#'
#' @param df A data frame with a datetime \code{date} column.
#' @param cols Character vector. Columns to compute rolling stats for.
#' @param windows Integer vector. Window sizes in rows (or \code{freq} steps
#'        when \code{freq} is set).
#' @param aggs Character vector. Aggregation functions.
#'        One or more of \code{"mean"}, \code{"sd"} (alias \code{"std"}),
#'        \code{"min"}, \code{"max"}, \code{"median"}, \code{"sum"}.
#' @param min_periods Integer. Minimum periods for rolling window (defaults to window size).
#' @param group_col Character. Optional column name for within-group rolling stats.
#' @param date_col Character. Date column name.
#' @param suffix Character. Suffix for new columns. Default \code{"_roll"}.
#' @param causal Logical. If TRUE (default), use trailing windows (no look-ahead).
#'        If FALSE, use centred windows.
#' @param freq Optional regular frequency (e.g. \code{"h"}, \code{"D"}, or a
#'        number of seconds). When set, each series is reindexed onto a
#'        uniform calendar grid before rolling, so missing intervals count as
#'        \code{NA} steps rather than being skipped.
#'
#' @return A data frame with rolling statistic columns appended.
#' @export
nm_add_rolling_features <- function(df, cols, windows, aggs = "mean",
                                    min_periods = NULL, group_col = NULL,
                                    date_col = "date", suffix = "_roll",
                                    causal = TRUE, freq = NULL) {
  aggs <- ifelse(aggs == "std", "sd", aggs)
  allowed <- c("mean", "sd", "min", "max", "median", "sum")
  bad_aggs <- setdiff(aggs, allowed)
  if (length(bad_aggs) > 0) stop("Unsupported aggs: ", paste(bad_aggs, collapse = ", "))
  if (any(windows <= 0)) stop("`windows` must contain positive integers.")

  out <- df[order(df[[date_col]]), , drop = FALSE]
  if (is.null(freq)) {
    for (c in cols) {
      for (w in windows) {
        mp <- if (is.null(min_periods)) w else min_periods
        for (agg in aggs) {
          name <- paste0(c, suffix, w, "_", agg)
          vals <- rep(NA_real_, nrow(out))

          if (!is.null(group_col)) {
            for (grp in unique(out[[group_col]])) {
              idx <- which(out[[group_col]] == grp)
              if (length(idx) == 0) next
              x <- out[[c]][idx]
              rolled <- .roll_apply(x, w, mp, agg, causal)
              vals[idx] <- rolled
            }
          } else {
            vals <- .roll_apply(out[[c]], w, mp, agg, causal)
          }
          out[[name]] <- vals
        }
      }
    }
    return(out)
  }

  col_list <- unique(cols)
  for (c in col_list) {
    for (w in windows) {
      for (agg in aggs) out[[paste0(c, suffix, w, "_", agg)]] <- NA_real_
    }
  }
  for (sub in .nm_date_slices(out, group_col)) {
    if (length(sub) == 0L) next
    grid <- .nm_date_grid(out[[date_col]][sub], freq, date_col)
    pos <- .nm_grid_positions(out[[date_col]][sub], grid, freq, date_col)
    n_grid <- length(grid)
    for (c in col_list) {
      gv <- rep(NA_real_, n_grid)
      gv[pos] <- as.numeric(out[[c]][sub])
      for (w in windows) {
        mp <- if (is.null(min_periods)) w else min_periods
        for (agg in aggs) {
          name <- paste0(c, suffix, w, "_", agg)
          out[[name]][sub] <- .roll_apply(gv, w, mp, agg, causal)[pos]
        }
      }
    }
  }
  out
}

# Row indices of each group (or the whole frame), in the frame's date order.
.nm_date_slices <- function(out, group_col = NULL) {
  if (is.null(group_col)) {
    return(list(seq_len(nrow(out))))
  }
  unname(split(seq_len(nrow(out)), out[[group_col]]))
}

# Parse a frequency specification into a `seq()` step: a number of seconds,
# or a number of months for month-based steps.
.nm_freq_spec <- function(freq) {
  if (is.numeric(freq)) {
    if (length(freq) != 1L || !is.finite(freq) || freq <= 0) {
      stop("`freq` must be a positive number of seconds.", call. = FALSE)
    }
    return(list(seconds = freq, months = NULL))
  }
  f <- tolower(trimws(as.character(freq)[1]))
  m <- regmatches(f, regexec(
    "^(\\d*)\\s*(s|sec|secs|second|seconds|min|mins|minute|minutes|h|hr|hrs|hour|hours|d|day|days|w|week|weeks|month|months)$",
    f
  ))[[1]]
  if (length(m) == 0L) {
    stop("Unsupported `freq` ", sQuote(freq),
      "; use a number of seconds or one of 's', 'min', 'h', 'D', 'W', 'month'.",
      call. = FALSE
    )
  }
  n <- if (nzchar(m[2])) as.numeric(m[2]) else 1
  unit <- m[3]
  if (unit %in% c("month", "months")) {
    return(list(seconds = NULL, months = n))
  }
  secs <- switch(unit,
    s = 1, sec = 1, secs = 1, second = 1, seconds = 1,
    min = 60, mins = 60, minute = 60, minutes = 60,
    h = 3600, hr = 3600, hrs = 3600, hour = 3600, hours = 3600,
    d = 86400, day = 86400, days = 86400,
    w = 604800, week = 604800, weeks = 604800
  )
  list(seconds = n * secs, months = NULL)
}

# Uniform calendar grid spanning the slice's date range.
.nm_date_grid <- function(dates, freq, date_col = "date") {
  spec <- .nm_freq_spec(freq)
  if (!is.null(spec$months)) {
    seq(as.POSIXct(min(dates), tz = "UTC"),
      as.POSIXct(max(dates), tz = "UTC"),
      by = paste(spec$months, "months")
    )
  } else {
    seq(as.POSIXct(min(dates), tz = "UTC"),
      as.POSIXct(max(dates), tz = "UTC"),
      by = spec$seconds
    )
  }
}

# Positions of the slice's timestamps on `grid`; duplicate timestamps
# cannot be aligned uniquely and raise an error.
.nm_grid_positions <- function(dates, grid, freq, date_col = "date") {
  if (anyDuplicated(dates) > 0L) {
    stop(sprintf(
      "Duplicate timestamps in `%s` cannot be uniquely aligned to `freq=%s`.",
      date_col, as.character(freq)[1]
    ), call. = FALSE)
  }
  pos <- match(round(as.numeric(dates), 6), round(as.numeric(grid), 6))
  if (anyNA(pos)) {
    stop("Timestamps do not fall on the `freq` grid (off-grid seconds).", call. = FALSE)
  }
  pos
}

.roll_apply <- function(x, window, min_periods, agg, causal) {
  n <- length(x)
  out <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    if (causal) {
      idx_start <- max(1, i - window + 1)
      idx_end <- i
    } else {
      half <- floor(window / 2)
      idx_start <- max(1, i - half)
      idx_end <- min(n, i + (window - half - 1))
    }
    if ((idx_end - idx_start + 1) < min_periods) next
    chunk <- x[idx_start:idx_end]
    chunk <- chunk[is.finite(chunk)]
    if (length(chunk) < min_periods) next
    out[i] <- switch(agg,
      mean = mean(chunk),
      sd = sd(chunk),
      min = min(chunk),
      max = max(chunk),
      median = median(chunk),
      sum = sum(chunk),
      NA_real_
    )
  }
  out
}


# ---------------------------------------------------------------------------
# Lag-structure diagnostics (ACF / PACF / pre-whitened CCF)
# ---------------------------------------------------------------------------

# Shift a vector by `k` rows. Positive k looks back (k=1 -> previous row),
# matching nm_add_lag_features; negative k looks ahead. Out-of-range -> all NA.
.nm_lag_shift <- function(x, k) {
  n <- length(x)
  if (k == 0) return(x)
  if (abs(k) >= n) return(rep(NA_real_, n))
  if (k > 0) return(c(rep(NA_real_, k), x[seq_len(n - k)]))
  k <- -k
  c(x[(k + 1):n], rep(NA_real_, k))
}

# Pearson cross-correlation at each lag; lag k>0 => cor(shift(driver, k),
# target), i.e. the driver leads the target by k rows.
.nm_ccf_at_lags <- function(driver, target, lags) {
  vapply(lags, function(k) {
    d <- .nm_lag_shift(driver, k)
    ok <- is.finite(d) & is.finite(target)
    if (sum(ok) < 3L) NA_real_ else stats::cor(d[ok], target[ok])
  }, numeric(1))
}

# Box-Jenkins pre-whitening: fit an AR(p) to the driver (AIC up to max_ar), take
# its innovations as the white driver, and filter the centred target with the
# same AR polynomial. Returns aligned, full-length vectors plus the order p.
# With gaps in the driver, the AR fit uses an interior-interpolated copy while
# the filter runs on the original grid positions, so a missing step stays
# missing instead of compressing the series.
.nm_prewhiten <- function(driver, target, max_ar) {
  if (anyNA(driver)) {
    d_interp <- .nm_interp_series(driver)
    d_fit <- d_interp[is.finite(d_interp)]
    if (length(d_fit) < 3L) return(list(driver = driver, target = target, p = 0L))
    eff_max <- min(max(1L, as.integer(max_ar)), max(1L, length(d_fit) %/% 3L))
    fit <- .nm_ar_select_ols(d_fit, eff_max)
    phi <- fit$phi
    p <- fit$order
    dc <- driver - mean(driver, na.rm = TRUE)
    yc <- target - mean(target, na.rm = TRUE)
    if (p < 1L || length(phi) == 0L) {
      return(list(driver = dc, target = yc, p = 0L))
    }
    filt <- c(1, -phi)
    dw <- as.numeric(stats::filter(dc, filt, method = "convolution", sides = 1))
    yf <- as.numeric(stats::filter(yc, filt, method = "convolution", sides = 1))
    dw[seq_len(p)] <- NA_real_
    yf[seq_len(p)] <- NA_real_
    return(list(driver = dw, target = yf, p = p))
  }

  fit <- .nm_ar_select_ols(driver, max(1L, as.integer(max_ar)))
  phi <- fit$phi
  dc <- driver - mean(driver, na.rm = TRUE)
  yc <- target - mean(target, na.rm = TRUE)
  if (fit$order < 1L || length(phi) == 0L) {
    return(list(driver = dc, target = yc, p = 0L))
  }
  filt <- c(1, -phi)
  dw <- stats::filter(dc, filt, method = "convolution", sides = 1)
  yf <- stats::filter(yc, filt, method = "convolution", sides = 1)
  list(
    driver = as.numeric(dw), target = as.numeric(yf),
    p = as.integer(fit$order)
  )
}

# AR order selection for the pre-whitening filter, matching normet-py's
# statsmodels call: candidates AR(0..max_ar) are fitted by OLS on one shared
# hold-back window (statsmodels' ar_select_order(glob = FALSE)), scored by
# AIC = -2 llf + 2 * (parameters), and the selected order is refitted on every
# row for the filter coefficients.
.nm_ar_select_ols <- function(x, max_ar) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3L) return(list(order = 0L, phi = numeric(0)))
  maxlag <- max(1L, min(as.integer(max_ar), n - 1L))
  if (n - maxlag < 2L) maxlag <- max(1L, n %/% 2L)
  m <- n - maxlag
  yy <- x[(maxlag + 1L):n]
  lag_cols <- lapply(seq_len(maxlag), function(k) x[(maxlag + 1L - k):(n - k)])

  aic_for <- function(i) {
    rss <- if (i == 0L) {
      sum((yy - mean(yy))^2)
    } else {
      x_mat <- cbind(1, do.call(cbind, lag_cols[seq_len(i)]))
      sum(stats::lm.fit(x_mat, yy)$residuals^2)
    }
    sigma2 <- rss / m
    if (!is.finite(sigma2) || sigma2 <= 0) return(Inf)
    m * (log(2 * pi * sigma2) + 1) + 2 * (i + 1L)
  }

  aics <- vapply(0L:maxlag, aic_for, numeric(1))
  p <- which.min(aics) - 1L
  if (p < 1L) return(list(order = 0L, phi = numeric(0)))
  tt <- (p + 1L):n
  x_mat <- cbind(1, do.call(cbind, lapply(seq_len(p), function(k) x[tt - k])))
  fit <- stats::lm.fit(x_mat, x[tt])
  list(order = p, phi = as.numeric(fit$coefficients[-1]))
}

# Fill every strictly-interior gap of a numeric vector by linear
# interpolation between the flanking finite values (leading/trailing gaps
# stay NA).
.nm_interp_series <- function(vals) {
  out <- as.numeric(vals)
  valid <- which(is.finite(out))
  if (length(valid) < 2L) return(out)
  fill_idx <- which(!is.finite(out) & seq_along(out) > valid[1] &
    seq_along(out) < valid[length(valid)])
  if (length(fill_idx) == 0L) return(out)
  out[fill_idx] <- stats::approx(valid, out[valid], xout = fill_idx, rule = 1)$y
  out
}

# Gap-preserving ACF and Yule-Walker PACF for a series on a regular grid
# (pairwise-complete correlations; lags with fewer than three pairs stay NA).
.nm_pairwise_acf_pacf <- function(y, nlags) {
  arr <- as.numeric(y)
  n <- length(arr)
  acf <- rep(NA_real_, nlags + 1L)
  acf[1] <- 1
  for (k in seq_len(nlags)) {
    if (k >= n) break
    a <- arr[seq_len(n - k)]
    b <- arr[(k + 1L):n]
    ok <- is.finite(a) & is.finite(b)
    if (sum(ok) < 3L) next
    if (stats::sd(a[ok]) > 1e-12 && stats::sd(b[ok]) > 1e-12) {
      acf[k + 1L] <- stats::cor(a[ok], b[ok])
    }
  }
  pacf_lags <- min(nlags, max(1L, sum(is.finite(arr)) %/% 2L - 1L))
  pacf <- rep(NA_real_, pacf_lags + 1L)
  pacf[1] <- 1
  for (k in seq_len(pacf_lags)) {
    sub_r <- acf[seq_len(k + 1L)]
    if (any(!is.finite(sub_r))) break
    mat <- outer(seq_len(k) - 1L, seq_len(k) - 1L, function(i, j) {
      sub_r[abs(i - j) + 1L]
    })
    phi <- tryCatch(
      solve(mat + 1e-12 * diag(k), sub_r[2:(k + 1L)]),
      error = function(e) NULL
    )
    if (is.null(phi)) break
    pacf[k + 1L] <- min(1, max(-1, phi[k]))
  }
  list(acf = acf, pacf = pacf)
}

# Values of `cols` reindexed onto a uniform `freq` grid: missing steps are
# NA, so ACF/PACF/CCF keep the true temporal spacing across gaps.
.nm_grid_extract <- function(df, cols, freq, date_col) {
  grid <- .nm_date_grid(df[[date_col]], freq, date_col)
  pos <- .nm_grid_positions(df[[date_col]], grid, freq, date_col)
  out <- list(.grid = grid)
  for (c in cols) {
    v <- rep(NA_real_, length(grid))
    v[pos] <- as.numeric(df[[c]])
    out[[c]] <- v
  }
  out
}

#' Diagnose Lag Structure (ACF / PACF / Pre-whitened CCF)
#'
#' Compute a target's autocorrelation (ACF) and partial autocorrelation (PACF)
#' to suggest autoregressive lags, and -- when a \code{driver} is given -- the
#' cross-correlation (CCF) between driver and target to suggest predictive
#' driver lags. By default the CCF uses \emph{pre-whitened} series so that
#' shared seasonality / autocorrelation does not produce spurious peaks
#' (Box-Jenkins pre-whitening).
#'
#' The series is sorted by \code{date_col}. With \code{freq = NULL} it is
#' assumed to be regularly spaced and rows are the lag unit; when \code{freq}
#' is given (e.g. \code{"hour"}) the timestamps are reindexed onto that
#' regular grid first, so a gap keeps its true temporal spacing and the lags
#' count grid steps. Non-finite values are dropped pairwise. For multi-site
#' panels, call this once per site (pass a single-site slice).
#'
#' @param df A data frame with a datetime column.
#' @param target Character. Response column (e.g. the pollutant).
#' @param driver Character. Optional driver column (e.g. a meteorological
#'        variable). If \code{NULL}, only ACF/PACF of the target are returned.
#' @param max_lag Integer. Maximum lag (rows) for ACF/PACF and the CCF range.
#'        Default 48.
#' @param date_col Character. Datetime column to sort by. Default \code{"date"}.
#' @param prewhiten Logical. Pre-whiten before the CCF (recommended for
#'        autocorrelated, seasonal series). Ignored when \code{driver} is
#'        \code{NULL}. Default \code{TRUE}.
#' @param max_ar Integer. Maximum AR order for the pre-whitening filter
#'        (AIC-selected). Default 24.
#' @param alpha Numeric. Two-sided significance level for the white-noise bands.
#'        Default 0.05.
#' @param freq Character. Optional regular frequency (e.g. \code{"hour"}) to
#'        reindex the timestamps onto before computing ACF/PACF/CCF, so gaps
#'        keep their true temporal spacing. Default \code{NULL} (row steps).
#' @param x An \code{"nm_lag_diagnostics"} object (the \code{print} and
#'        \code{plot} methods).
#' @param ... Passed on to other methods.
#'
#' @return An object of class \code{"nm_lag_diagnostics"}: a list with
#'   \code{acf}/\code{pacf} (and \code{ccf} when a driver is given) data frames
#'   of \code{lag}/\code{value}, the suggested \code{target_ar_lags} and
#'   \code{driver_lags}, the \code{peak_lag}, the significance \code{band}, and
#'   bookkeeping fields. A \code{ccf} lag \code{k > 0} means the driver leads
#'   the target by \code{k} rows, matching \code{nm_add_lag_features(lags = k)}.
#' @export
nm_analyze_lag <- function(df, target, driver = NULL, max_lag = 48L,
                           date_col = "date", prewhiten = TRUE,
                           max_ar = 24L, alpha = 0.05, freq = NULL) {
  if (max_lag < 1L) stop("`max_lag` must be >= 1.")
  if (!target %in% colnames(df)) stop("Column '", target, "' not found in df.")
  if (!is.null(driver) && !driver %in% colnames(df)) {
    stop("Column '", driver, "' not found in df.")
  }

  out <- df[order(df[[date_col]]), , drop = FALSE]
  if (!is.null(freq)) {
    g <- .nm_grid_extract(out, unique(c(target, driver)), freq, date_col)
    y <- as.numeric(g[[target]])
    x <- if (is.null(driver)) NULL else as.numeric(g[[driver]])
  } else {
    y <- as.numeric(out[[target]])
    x <- if (is.null(driver)) NULL else as.numeric(out[[driver]])
  }
  y[!is.finite(y)] <- NA_real_
  if (!is.null(x)) x[!is.finite(x)] <- NA_real_
  z <- stats::qnorm(1 - alpha / 2)

  n_target <- sum(is.finite(y))
  if (n_target < 3L) {
    stop(
      "`", target, "` has ", n_target,
      " finite observation(s); at least 3 are needed."
    )
  }

  if (!is.null(freq) && anyNA(y)) {
    nlags <- min(as.integer(max_lag), max(1L, length(y) - 2L))
    pp <- .nm_pairwise_acf_pacf(y, nlags)
    acf_df <- data.frame(lag = seq.int(0L, nlags), value = pp$acf)
    pacf_df <- data.frame(
      lag = seq.int(0L, length(pp$pacf) - 1L), value = pp$pacf
    )
  } else {
    nlags <- min(as.integer(max_lag), max(1L, n_target - 2L))
    na_pass <- stats::na.pass
    a <- stats::acf(y, lag.max = nlags, plot = FALSE, na.action = na_pass)
    pa <- stats::pacf(y, lag.max = nlags, plot = FALSE, na.action = na_pass)
    acf_df <- data.frame(
      lag = as.integer(a$lag[, , 1]), value = as.numeric(a$acf[, , 1])
    )
    pacf_df <- data.frame(
      lag = as.integer(pa$lag[, , 1]), value = as.numeric(pa$acf[, , 1])
    )
  }

  band <- z / sqrt(max(n_target, 1L))
  ar_sig <- pacf_df$lag >= 1L & is.finite(pacf_df$value) &
    abs(pacf_df$value) > band
  target_ar_lags <- pacf_df$lag[ar_sig]

  result <- list(
    target = target, driver = NULL, n = n_target, alpha = alpha, band = band,
    acf = acf_df, pacf = pacf_df, ccf = NULL,
    target_ar_lags = as.integer(target_ar_lags),
    driver_lags = integer(0), peak_lag = NA_integer_, prewhitened = FALSE
  )

  if (is.null(driver)) {
    return(structure(result, class = "nm_lag_diagnostics"))
  }

  prewhitened <- isTRUE(prewhiten)
  if (prewhitened) {
    pw <- tryCatch(.nm_prewhiten(x, y, max_ar), error = function(e) NULL)
    if (is.null(pw)) {
      warning("Pre-whitening failed; falling back to raw CCF.")
      prewhitened <- FALSE
      x_use <- x
      y_use <- y
    } else {
      x_use <- pw$driver
      y_use <- pw$target
    }
  } else {
    x_use <- x
    y_use <- y
  }

  lags <- seq.int(-as.integer(max_lag), as.integer(max_lag))
  ccf_vals <- .nm_ccf_at_lags(x_use, y_use, lags)
  ccf_df <- data.frame(lag = lags, value = ccf_vals)

  n_ccf <- sum(is.finite(x_use) & is.finite(y_use))
  band_ccf <- z / sqrt(max(n_ccf, 1L))

  lead <- ccf_df[ccf_df$lag >= 0L & is.finite(ccf_df$value), , drop = FALSE]
  driver_lags <- lead$lag[abs(lead$value) > band_ccf]
  peak_lag <- if (nrow(lead) > 0L) {
    lead$lag[which.max(abs(lead$value))]
  } else {
    NA_integer_
  }

  result$driver <- driver
  result$n <- n_ccf
  result$band <- band_ccf
  result$ccf <- ccf_df
  result$driver_lags <- as.integer(driver_lags)
  result$peak_lag <- as.integer(peak_lag)
  result$prewhitened <- prewhitened
  structure(result, class = "nm_lag_diagnostics")
}

#' @rdname nm_analyze_lag
#' @export
print.nm_lag_diagnostics <- function(x, ...) {
  hdr <- sprintf("<nm_lag_diagnostics> target='%s'", x$target)
  if (!is.null(x$driver)) {
    hdr <- paste0(hdr, sprintf(", driver='%s'", x$driver))
  }
  cat(hdr, "\n", sep = "")
  info <- sprintf("  n=%d | band=+/-%.3f (alpha=%s)", x$n, x$band, x$alpha)
  cat(info, "\n", sep = "")
  ar_str <- if (length(x$target_ar_lags)) {
    paste(x$target_ar_lags, collapse = ", ")
  } else {
    "-"
  }
  cat(sprintf("  target AR lags (PACF): %s\n", ar_str))
  if (!is.null(x$driver)) {
    tag <- if (isTRUE(x$prewhitened)) "pre-whitened" else "raw"
    dl_str <- if (length(x$driver_lags)) {
      paste(x$driver_lags, collapse = ", ")
    } else {
      "-"
    }
    cat(sprintf("  driver lags (CCF, %s): %s\n", tag, dl_str))
    cat(sprintf("  peak driver-leading lag: %s\n", x$peak_lag))
  }
  invisible(x)
}

#' @rdname nm_analyze_lag
#' @export
plot.nm_lag_diagnostics <- function(x, ...) {
  npanels <- if (!is.null(x$ccf)) 3L else 2L
  op <- graphics::par(mfrow = c(npanels, 1), mar = c(4, 4, 2, 1))
  on.exit(graphics::par(op), add = TRUE)

  stem <- function(frame, title, xlab) {
    plot(frame$lag, frame$value,
      type = "h", main = title, xlab = xlab, ylab = "corr"
    )
    graphics::abline(h = 0, col = "grey50")
    graphics::abline(h = c(-x$band, x$band), col = "red", lty = 2)
  }
  stem(x$acf, paste0("ACF - ", x$target), "lag")
  stem(x$pacf, paste0("PACF - ", x$target), "lag")
  if (!is.null(x$ccf)) {
    tag <- if (isTRUE(x$prewhitened)) "pre-whitened" else "raw"
    stem(
      x$ccf,
      paste0("CCF (", tag, ") - ", x$driver, " -> ", x$target),
      "lag (driver leads target ->)"
    )
  }
  invisible(x)
}

#' Default Meteorological Plausibility Bounds
#'
#' Absolute plausibility ranges for common meteorological columns, for use as
#' the \code{bounds} argument of \code{\link{nm_screen_aq_data}}: wind
#' direction (0--360 degrees), wind speed (0--100, in the column's own unit),
#' relative humidity (0--100 \%), and boundary-layer height (0--10000 m).
#'
#' @format A named list of numeric vectors \code{c(low, high)}:
#' \describe{
#'   \item{wd}{Wind direction, degrees.}
#'   \item{ws}{Wind speed.}
#'   \item{rh}{Relative humidity, percent.}
#'   \item{blh}{Boundary-layer height, metres.}
#' }
#' @export
DEFAULT_MET_BOUNDS <- list(
  wd = c(0, 360),
  ws = c(0, 100),
  rh = c(0, 100),
  blh = c(0, 10000)
)

.nm_phys_numeric <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  suppressWarnings(as.numeric(x))
}

.nm_phys_to_celsius <- function(x, temp_unit) {
  raw <- .nm_phys_numeric(x)
  fin <- raw[is.finite(raw)]
  is_k <- temp_unit == "K" ||
    (temp_unit == "auto" && length(fin) > 0L && stats::median(fin) > 150)
  if (is_k) raw - 273.15 else raw
}

# Saturation vapour pressure (kPa) via the Magnus formula for T in Celsius.
.nm_magnus_es <- function(temp_c) {
  denom <- temp_c + 237.3
  safe <- ifelse(denom > 1, denom, NA_real_)
  0.6108 * exp((17.27 * temp_c) / safe)
}

# First-order causal ODE exponential accumulation:
# s[t] = d[t] * s[t-1] + (1 - d[t]) * x[t], with the first row starting at x[1].
# `reset` marks the first row of each independent segment (a site): the state
# restarts there, so one panel's air mass does not carry into the next's.
.nm_causal_ema <- function(values, decay, reset = NULL) {
  n <- length(values)
  out <- numeric(n)
  if (n == 0L) return(out)
  d <- rep_len(decay, n)
  r <- if (is.null(reset)) rep(FALSE, n) else rep_len(reset, n)
  acc <- NA_real_
  for (t in seq_len(n)) {
    if (t == 1L || r[[t]]) {
      acc <- values[[t]]
    } else {
      acc <- d[[t]] * acc + (1 - d[[t]]) * values[[t]]
    }
    out[[t]] <- acc
  }
  out
}

# Causal 24-hour (or 24-row without timestamps) trailing temperature amplitude
# (max - min) with min_periods = 2, matching pandas rolling("24h", min_periods=2)
# (right-closed interval (t - 24h, t]).
.nm_rolling_dtr <- function(vals, ts_sec = NULL) {
  m <- length(vals)
  out <- rep(NA_real_, m)
  if (m < 2L) return(out)
  v <- as.numeric(vals)
  fin <- is.finite(v)
  v[!fin] <- NA_real_
  cs_fin <- c(0L, cumsum(fin))

  if (is.null(ts_sec)) {
    left <- pmax(1L, seq_len(m) - 23L)
  } else {
    ts <- as.numeric(ts_sec)
    ts_ok <- is.finite(ts)
    left <- rep(NA_integer_, m)
    if (any(ts_ok)) {
      ok_idx <- which(ts_ok)
      ts_fin <- ts[ok_idx]
      left[ok_idx] <- ok_idx[findInterval(ts_fin - 86400, ts_fin) + 1L]
    }
  }

  cur_max_idx <- 0L
  cur_min_idx <- 0L
  cur_max <- -Inf
  cur_min <- Inf
  for (i in seq_len(m)) {
    l <- left[[i]]
    if (is.na(l) || (cs_fin[[i + 1L]] - cs_fin[[l]]) < 2L) {
      cur_max_idx <- 0L
      cur_min_idx <- 0L
      next
    }
    if (cur_max_idx < l) {
      sub <- v[l:i]
      k_max <- which.max(sub)
      cur_max_idx <- l + k_max - 1L
      cur_max <- sub[[k_max]]
    } else if (fin[[i]] && v[[i]] >= cur_max) {
      cur_max_idx <- i
      cur_max <- v[[i]]
    }
    if (cur_min_idx < l) {
      sub <- v[l:i]
      k_min <- which.min(sub)
      cur_min_idx <- l + k_min - 1L
      cur_min <- sub[[k_min]]
    } else if (fin[[i]] && v[[i]] <= cur_min) {
      cur_min_idx <- i
      cur_min <- v[[i]]
    }
    out[[i]] <- cur_max - cur_min
  }
  out
}

# Row order and elapsed hours for the memory and stability integrals. Rows are
# ordered by `group_col` (when given) then by the `date` column when it is a
# Date/POSIXt axis; without one, one row is taken as one hour. Duplicate
# timestamps get dt = 0 (the memory state is carried forward), each group's
# first row restarts the state (dt = 1 for memory, NA for cooling rate), and
# missing steps fall back to one hour for memory integrals, as in Python.
.nm_memory_axis <- function(out, group_col = NULL) {
  n <- nrow(out)
  dates <- NULL
  if ("date" %in% names(out) &&
    (inherits(out$date, "Date") || inherits(out$date, "POSIXt"))) {
    dates <- out$date
  }
  groups <- if (is.null(group_col)) NULL else as.character(out[[group_col]])
  codes <- if (is.null(dates)) rep(1, n) else as.numeric(dates)
  # Missing timestamps sort ahead of real ones, as NaT does in the Python sort.
  codes[is.na(codes)] <- -Inf
  if (is.null(groups)) {
    ord <- if (is.null(dates)) seq_len(n) else order(codes, method = "radix")
    reset <- NULL
  } else {
    # `na.last = FALSE`: a missing group sorts ahead, as factorize's -1 does.
    ord <- if (is.null(dates)) {
      order(groups, seq_len(n), method = "radix", na.last = FALSE)
    } else {
      order(groups, codes, method = "radix", na.last = FALSE)
    }
    sorted <- groups[ord]
    same <- c(FALSE, if (n > 1L) {
      a <- sorted[-n]
      b <- sorted[-1L]
      (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
    } else logical(0))
    reset <- !same
  }
  if (is.null(dates)) {
    step <- rep(1, n)
    if (!is.null(reset)) step[reset] <- 1
    return(list(
      order = ord, dt_hours = step, raw_dt_hours = rep(1, n),
      reset = reset, dates = NULL
    ))
  }
  per_unit <- if (inherits(dates, "Date")) 24 else 1 / 3600
  raw_step <- if (n > 1L) c(NA_real_, diff(codes[ord]) * per_unit) else NA_real_
  if (!is.null(reset)) raw_step[reset] <- NA_real_
  step <- raw_step
  if (n > 0L) step[[1L]] <- 1
  if (!is.null(reset)) step[reset] <- 1
  step[!is.finite(step) | step < 0] <- 1
  list(
    order = ord, dt_hours = step, raw_dt_hours = raw_step,
    reset = reset, dates = dates
  )
}

#' Derive Meteorological Physics Features
#'
#' Add physically meaningful boundary-layer, thermodynamic, residence-memory,
#' and atmospheric stability features from whichever input columns are
#' available, without mutating \code{df}:
#' \itemize{
#'   \item \code{u_wind}, \code{v_wind} from wind speed and direction
#'         (via \code{\link{nm_wind_to_uv}}, meteorological convention);
#'   \item \code{ventilation_coef = ws * blh};
#'   \item \code{vpd} (vapour pressure deficit, kPa) and
#'         \code{dewpoint_depression} (degrees C), plus \code{rh_derived}
#'         (percent) when a dewpoint column is present without an RH column.
#' }
#'
#' With \code{include_memory = TRUE} it also adds causal first-order ODE
#' residence integrals: \code{stagnation_memory} (inverse boundary-layer
#' height, shortened by wind), \code{photochemical_dose} (shortwave
#' radiation, 6-hour kernel) and \code{wet_scavenging_memory} (precipitation,
#' kernel of \code{residence_tau_hours}). Each accumulates
#' \code{s[t] = d[t] * s[t-1] + (1 - d[t]) * x[t]} in date order with
#' \code{d[t] = exp(-dt / tau)} per elapsed hour, so hourly, daily and
#' irregular records share one physical kernel; without a datetime column one
#' row is taken as one hour.
#'
#' With \code{include_stability = TRUE} (or when \code{upper_temp_col},
#' \code{net_lw_col}, or \code{friction_velocity_col} is supplied), it adds
#' independent boundary-layer stability and thermal-emission proxies:
#' \code{nocturnal_cooling_rate}, \code{diurnal_temp_range},
#' \code{shear_stability_proxy}, \code{hdd}, \code{cdd},
#' \code{dtheta_dz} (K per 100 m), \code{bulk_richardson},
#' \code{radiative_cooling_flux}, and \code{mechanical_mixing_scale}.
#'
#' A feature is silently skipped when its input column is absent. The memory
#' and stability integrals are causal and stateful, so a panel of several sites
#' must be accumulated per site: with \code{group_col} set the state restarts
#' at each group and rows are ordered by group then date.
#'
#' @param df A data frame of observations.
#' @param ws_col,wd_col,blh_col,temp_col,rh_col,dewpoint_col Character column
#'        names, or \code{NULL} to skip that input. Defaults \code{"ws"},
#'        \code{"wd"}, \code{"blh"}, \code{"t2m"}, \code{"rh"}, \code{"d2m"}.
#' @param temp_unit Character. \code{"auto"}, \code{"C"} or \code{"K"}: the
#'        unit of the temperature columns. \code{"auto"} treats values whose
#'        median exceeds 150 as Kelvin. Default \code{"auto"}.
#' @param include_memory Logical. Add the causal memory integrals.
#'        Default \code{FALSE}.
#' @param residence_tau_hours Numeric or \code{NULL}. Residence time in hours
#'        of the stagnation and wet-scavenging kernels; \code{NULL} uses the
#'        default of 12. Must be positive.
#' @param ssrd_col,precip_col Character column names for the shortwave
#'        radiation and precipitation inputs of the memory integrals.
#'        \code{NULL} (the default) uses \code{"ssrd"} and \code{"tp"}; a
#'        name absent from \code{df} silently skips that feature.
#' @param group_col Character column name, or \code{NULL} (the default): the
#'        panel's site column, at which the memory and stability states restart.
#' @param include_stability Logical. Add causal stability and thermal-emission
#'        proxies (\code{nocturnal_cooling_rate}, \code{diurnal_temp_range},
#'        \code{hdd}, \code{cdd}, and \code{shear_stability_proxy}).
#'        Default \code{FALSE}.
#' @param upper_temp_col Character column name of an upper-air temperature
#'        observation (e.g. 100 m tower or pressure-level temperature), or
#'        \code{NULL} to skip \code{dtheta_dz} and \code{bulk_richardson}.
#' @param upper_height_m Numeric. Height difference in metres between the
#'        surface and \code{upper_temp_col} when \code{upper_pressure_hpa} is
#'        \code{NULL}. Must be positive. Default \code{100.0}.
#' @param upper_pressure_hpa Numeric or \code{NULL}. Pressure level (hPa) of
#'        \code{upper_temp_col} for hypsometric potential-temperature gradient
#'        calculation; must lie strictly between 0 and
#'        \code{surface_pressure_hpa}. Default \code{NULL}.
#' @param surface_pressure_hpa Numeric. Surface pressure (hPa) used when
#'        \code{upper_pressure_hpa} is provided. Default \code{1013.25}.
#' @param net_lw_col Character column name of net surface longwave radiation
#'        flux (positive downward), or \code{NULL}. When present, adds
#'        \code{radiative_cooling_flux = -net_lw}.
#' @param friction_velocity_col Character column name of friction velocity
#'        (\eqn{u_*}), or \code{NULL}. When present alongside \code{blh_col},
#'        adds \code{mechanical_mixing_scale = max(u_*, 0) * max(blh, 0)}.
#' @param heating_base_c Numeric. Base temperature (degrees C) for heating
#'        degree-days (\code{hdd}). Default \code{18.0}.
#' @param cooling_base_c Numeric. Base temperature (degrees C) for cooling
#'        degree-days (\code{cdd}). Default \code{24.0}.
#'
#' @return A data frame with the derivable physics columns appended.
#' @export
nm_add_met_physics_features <- function(df, ws_col = "ws", wd_col = "wd",
                                        blh_col = "blh", temp_col = "t2m",
                                        rh_col = "rh", dewpoint_col = "d2m",
                                        temp_unit = "auto",
                                        include_memory = FALSE,
                                        residence_tau_hours = NULL,
                                        ssrd_col = NULL, precip_col = NULL,
                                        group_col = NULL,
                                        include_stability = FALSE,
                                        upper_temp_col = NULL,
                                        upper_height_m = 100.0,
                                        upper_pressure_hpa = NULL,
                                        surface_pressure_hpa = 1013.25,
                                        net_lw_col = NULL,
                                        friction_velocity_col = NULL,
                                        heating_base_c = 18.0,
                                        cooling_base_c = 24.0) {
  if (!temp_unit %in% c("auto", "C", "K")) {
    stop("`temp_unit` must be 'auto', 'C', or 'K', got '", temp_unit, "'.")
  }
  tau_base <- if (is.null(residence_tau_hours)) 12 else as.numeric(residence_tau_hours)
  if (length(tau_base) != 1L || !is.finite(tau_base) || tau_base <= 0) {
    stop("`residence_tau_hours` must be positive, got '", residence_tau_hours, "'.")
  }
  uh_m <- if (is.null(upper_height_m)) 100.0 else as.numeric(upper_height_m)
  if (length(uh_m) != 1L || !is.finite(uh_m) || uh_m <= 0) {
    stop("`upper_height_m` must be positive, got '", upper_height_m, "'.")
  }
  p_sfc <- if (is.null(surface_pressure_hpa)) 1013.25 else as.numeric(surface_pressure_hpa)
  if (length(p_sfc) != 1L || !is.finite(p_sfc) || p_sfc <= 0) {
    stop("`surface_pressure_hpa` must be positive, got '", surface_pressure_hpa, "'.")
  }
  if (!is.null(upper_pressure_hpa)) {
    p_up <- as.numeric(upper_pressure_hpa)
    if (length(p_up) != 1L || !is.finite(p_up) || !(p_up > 0 && p_up < p_sfc)) {
      stop("`upper_pressure_hpa` must lie strictly between 0 and `surface_pressure_hpa`.")
    }
  }
  hb_c <- if (is.null(heating_base_c)) 18.0 else as.numeric(heating_base_c)
  cb_c <- if (is.null(cooling_base_c)) 24.0 else as.numeric(cooling_base_c)

  out <- as.data.frame(df)

  if (!is.null(ws_col) && !is.null(wd_col) &&
    ws_col %in% names(out) && wd_col %in% names(out)) {
    uv <- nm_wind_to_uv(
      .nm_phys_numeric(out[[ws_col]]), .nm_phys_numeric(out[[wd_col]]),
      convention = "meteorological"
    )
    out$u_wind <- uv$u
    out$v_wind <- uv$v
  }

  if (!is.null(ws_col) && !is.null(blh_col) &&
    ws_col %in% names(out) && blh_col %in% names(out)) {
    out$ventilation_coef <- .nm_phys_numeric(out[[ws_col]]) *
      .nm_phys_numeric(out[[blh_col]])
  }

  t_c <- NULL
  if (!is.null(temp_col) && temp_col %in% names(out)) {
    t_c <- .nm_phys_to_celsius(out[[temp_col]], temp_unit)
    es_t <- .nm_magnus_es(t_c)

    has_rh <- !is.null(rh_col) && rh_col %in% names(out)
    has_td <- !is.null(dewpoint_col) && dewpoint_col %in% names(out)

    if (has_rh) {
      rh_vals <- pmin(pmax(.nm_phys_numeric(out[[rh_col]]), 0), 100)
      out$vpd <- pmax(0, es_t * (1 - rh_vals / 100))
      if (!has_td) {
        rh_pos <- pmin(pmax(rh_vals, 1e-3), 100)
        denom <- ifelse(t_c + 237.3 > 1, t_c + 237.3, NA_real_)
        gamma <- log(rh_pos / 100) + (17.27 * t_c) / denom
        gamma_denom <- ifelse(abs(17.27 - gamma) > 1e-6, 17.27 - gamma, NA_real_)
        td_est <- (237.3 * gamma) / gamma_denom
        out$dewpoint_depression <- pmax(0, t_c - td_est)
      }
    }

    if (has_td) {
      td_c <- .nm_phys_to_celsius(out[[dewpoint_col]], temp_unit)
      out$dewpoint_depression <- t_c - td_c
      if (!has_rh) {
        es_td <- .nm_magnus_es(td_c)
        out$vpd <- pmax(0, es_t - es_td)
        out$rh_derived <- 100 * pmin(pmax(es_td / pmax(es_t, 1e-12), 0), 1)
      }
    }
  }

  n <- nrow(out)
  need_axis <- n > 0L && (isTRUE(include_memory) || (isTRUE(include_stability) && !is.null(t_c)))
  axis <- NULL
  restore <- NULL
  if (need_axis) {
    if (!is.null(group_col) && !group_col %in% names(out)) {
      stop("`group_col` '", group_col, "' is not a column of `df`.")
    }
    axis <- .nm_memory_axis(out, group_col)
    ord <- axis$order
    reset <- axis$reset
    # The ordered series accumulate in `ord` order; put them back on the rows.
    restore <- function(x) {
      v <- numeric(n)
      v[ord] <- x
      v
    }
  }

  if (isTRUE(include_memory) && !is.null(axis)) {
    dt_hours <- axis$dt_hours

    if (!is.null(blh_col) && blh_col %in% names(out)) {
      blh_arr <- .nm_phys_numeric(out[[blh_col]])[ord]
      inv_blh <- 1000 / pmax(ifelse(is.finite(blh_arr), blh_arr, 500), 50)
      if (!is.null(ws_col) && ws_col %in% names(out)) {
        ws_arr <- .nm_phys_numeric(out[[ws_col]])[ord]
        ws_clean <- pmax(ifelse(is.finite(ws_arr), ws_arr, 2), 0)
        tau_eff <- tau_base / (1 + ws_clean / 3)
      } else {
        tau_eff <- rep(tau_base, n)
      }
      decay_stag <- exp(-dt_hours / pmax(tau_eff, 0.25))
      out$stagnation_memory <- restore(.nm_causal_ema(inv_blh, decay_stag, reset))
    }

    ssrd_name <- if (is.null(ssrd_col)) "ssrd" else ssrd_col
    if (!is.null(ssrd_name) && ssrd_name %in% names(out)) {
      rad_arr <- .nm_phys_numeric(out[[ssrd_name]])[ord]
      rad_clean <- pmax(ifelse(is.finite(rad_arr), rad_arr, 0), 0)
      out$photochemical_dose <- restore(
        .nm_causal_ema(rad_clean, exp(-dt_hours / 6), reset)
      )
    }

    precip_name <- if (is.null(precip_col)) "tp" else precip_col
    if (!is.null(precip_name) && precip_name %in% names(out)) {
      tp_arr <- .nm_phys_numeric(out[[precip_name]])[ord]
      tp_clean <- pmax(ifelse(is.finite(tp_arr), tp_arr, 0), 0)
      decay_tp <- exp(-dt_hours / max(tau_base, 0.5))
      out$wet_scavenging_memory <- restore(.nm_causal_ema(tp_clean, decay_tp, reset))
    }
  }

  if (!is.null(net_lw_col) && net_lw_col %in% names(out)) {
    out$radiative_cooling_flux <- -.nm_phys_numeric(out[[net_lw_col]])
  }

  if (!is.null(friction_velocity_col) && friction_velocity_col %in% names(out) &&
    !is.null(blh_col) && blh_col %in% names(out)) {
    out$mechanical_mixing_scale <- pmax(.nm_phys_numeric(out[[friction_velocity_col]]), 0) *
      pmax(.nm_phys_numeric(out[[blh_col]]), 0)
  }

  if (!is.null(upper_temp_col) && upper_temp_col %in% names(out) && !is.null(t_c)) {
    tu_c <- .nm_phys_to_celsius(out[[upper_temp_col]], temp_unit)
    t_sfc_k <- t_c + 273.15
    t_up_k <- tu_c + 273.15
    if (!is.null(upper_pressure_hpa)) {
      p_up <- as.numeric(upper_pressure_hpa)
      theta_sfc <- t_sfc_k * ((1000.0 / p_sfc)^0.2854)
      theta_up <- t_up_k * ((1000.0 / p_up)^0.2854)
      d_theta <- theta_up - theta_sfc
      theta_bar <- 0.5 * (theta_sfc + theta_up)
      dz_m <- (287.05 / 9.80665) * (0.5 * (t_sfc_k + t_up_k)) * log(p_sfc / p_up)
    } else {
      dz_m <- uh_m
      d_theta <- (tu_c - t_c) + 0.0098 * dz_m
      theta_bar <- 0.5 * (t_sfc_k + t_up_k)
    }
    out$dtheta_dz <- (d_theta / dz_m) * 100.0
    if (!is.null(ws_col) && ws_col %in% names(out)) {
      ws_v <- pmax(.nm_phys_numeric(out[[ws_col]]), 0)
      out$bulk_richardson <- (9.80665 / pmax(theta_bar, 150.0)) *
        (d_theta * dz_m) / (ws_v * ws_v + 0.25)
    }
  }

  if (isTRUE(include_stability) && !is.null(axis) && !is.null(t_c)) {
    dt_s <- axis$raw_dt_hours
    t_ord <- t_c[ord]
    cooling_ord <- rep(NA_real_, n)
    if (n > 1L) {
      dt_tail <- dt_s[-1L]
      dt_valid <- is.finite(dt_tail) & dt_tail > 0 & dt_tail <= 6.0
      idx <- which(dt_valid)
      if (length(idx) > 0L) {
        cooling_ord[idx + 1L] <- -(t_ord[idx + 1L] - t_ord[idx]) / dt_tail[idx]
      }
      if (!is.null(reset)) {
        cooling_ord[reset] <- NA_real_
      }
    }
    cooling_rate <- restore(cooling_ord)
    out$nocturnal_cooling_rate <- cooling_rate

    dtr_ord <- rep(NA_real_, n)
    seg_starts <- if (is.null(reset)) 1L else which(reset)
    if (length(seg_starts) == 0L || seg_starts[[1L]] != 1L) {
      seg_starts <- c(1L, seg_starts)
    }
    seg_stops <- c(seg_starts[-1L] - 1L, n)
    ts_ord <- if (is.null(axis$dates)) {
      NULL
    } else if (inherits(axis$dates, "Date")) {
      as.numeric(axis$dates[ord]) * 86400
    } else {
      as.numeric(axis$dates[ord])
    }
    for (k in seq_along(seg_starts)) {
      s0 <- seg_starts[[k]]
      s1 <- seg_stops[[k]]
      dtr_ord[s0:s1] <- .nm_rolling_dtr(
        t_ord[s0:s1],
        if (is.null(ts_ord)) NULL else ts_ord[s0:s1]
      )
    }
    out$diurnal_temp_range <- restore(dtr_ord)

    out$hdd <- ifelse(is.finite(t_c), pmax(0, hb_c - t_c), NA_real_)
    out$cdd <- ifelse(is.finite(t_c), pmax(0, t_c - cb_c), NA_real_)

    if (!is.null(ws_col) && ws_col %in% names(out)) {
      ws_v2 <- pmax(.nm_phys_numeric(out[[ws_col]]), 0)
      ok_ss <- is.finite(cooling_rate) & is.finite(ws_v2)
      out$shear_stability_proxy <- ifelse(
        ok_ss,
        pmax(0, cooling_rate) / (ws_v2 * ws_v2 + 0.5),
        NA_real_
      )
    }
  }

  out
}

# Ordered row positions within one group: by date when available, else the
# rows' own order.
.nm_ordered_positions <- function(positions, date_values) {
  if (is.null(date_values)) {
    return(positions)
  }
  positions[order(as.numeric(date_values[positions]), method = "radix")]
}

# Flag positions of constant (tolerance 1e-12) finite runs of length >= w_min.
.nm_flatline_flags <- function(pos_ord, vals, w_min) {
  v_ord <- vals[pos_ord]
  f_ord <- is.finite(v_ord)
  n_ord <- length(pos_ord)
  flat <- rep(FALSE, n_ord)
  i <- 1L
  while (i <= n_ord) {
    if (!f_ord[i]) {
      i <- i + 1L
      next
    }
    j <- i + 1L
    while (j <= n_ord && f_ord[j] && abs(v_ord[j] - v_ord[i]) <= 1e-12) {
      j <- j + 1L
    }
    if (j - i >= w_min) flat[i:(j - 1L)] <- TRUE
    i <- j
  }
  flat
}

#' Screen Air-Quality Observations and Meteorology
#'
#' Flag and clean common QA/QC anomalies: values below a validity floor
#' (negatives), values above a ceiling, constant sensor plateaus
#' (flatlines), robust Tukey IQR outliers, and out-of-range meteorological
#' columns (see \code{\link{DEFAULT_MET_BOUNDS}}).
#'
#' Temporal ordering, flatline runs and IQR quartiles are computed within
#' each \code{group_col} level when it is given, so a value from another
#' site neither breaks a stuck-sensor run nor widens the IQR fence.
#'
#' @param df A data frame of observations, possibly several sites.
#' @param target Character. Observation column to screen and clean.
#' @param date_col Character. Datetime column establishing temporal order.
#'        Default \code{"date"}.
#' @param min_value,max_value Numeric or \code{NULL}. Fixed validity bounds
#'        for \code{target}; \code{NULL} disables that check. Defaults
#'        \code{0} and \code{NULL}.
#' @param negative_action Character. What to do with below-\code{min_value}
#'        values in the cleaned frame: \code{"nan"} (default), \code{"clip"},
#'        \code{"drop"} or \code{"keep"}.
#' @param flatline_window Integer or \code{NULL}. Minimum run length of a
#'        constant value that counts as a stuck sensor. Default 6.
#' @param bounds Named list, optional. Extra columns mapped to
#'        \code{c(low, high)} plausibility bounds; out-of-range cells become
#'        \code{NA} and are flagged. \code{NA} in a bound disables that side.
#'        Bounds are absolute, so grouping does not affect them.
#' @param iqr_multiplier Numeric or \code{NULL}. Tukey fence multiplier:
#'        values outside \code{Q1 - m*IQR .. Q3 + m*IQR} (quartiles from the
#'        group's own distribution) are flagged. Default \code{NULL}.
#' @param group_col Character or \code{NULL}. Column identifying independent
#'        series (typically a station id). Default \code{NULL} (one series).
#' @param return_flags Logical. If \code{TRUE}, return a list with the
#'        cleaned frame (\code{data}) and a per-row logical flag frame
#'        (\code{flags}); otherwise just the cleaned frame. Default \code{FALSE}.
#'
#' @return A data frame, or when \code{return_flags = TRUE} a list with
#'        \code{data} and \code{flags}. The flag frame has logical columns
#'        \code{flag_negative}, \code{flag_above_max}, \code{flag_flatline},
#'        \code{flag_iqr_outlier}, \code{flag_met_bounds} and \code{flag_any}.
#' @export
nm_screen_aq_data <- function(df, target, date_col = "date",
                              min_value = 0, max_value = NULL,
                              negative_action = "nan",
                              flatline_window = 6L, bounds = NULL,
                              iqr_multiplier = NULL, group_col = NULL,
                              return_flags = FALSE) {
  if (!target %in% names(df)) {
    stop("Target column '", target, "' not found in DataFrame.")
  }
  if (!is.null(group_col) && !group_col %in% names(df)) {
    stop("Group column '", group_col, "' not found in DataFrame.")
  }
  if (!negative_action %in% c("nan", "clip", "drop", "keep")) {
    stop("`negative_action` must be 'nan', 'clip', 'drop', or 'keep', got '",
      negative_action, "'.")
  }
  if (!is.null(flatline_window) &&
    (is.logical(flatline_window) || as.integer(flatline_window) < 2L)) {
    stop("`flatline_window` must be an integer >= 2 or NULL.")
  }
  if (!is.null(iqr_multiplier) && as.numeric(iqr_multiplier) <= 0) {
    stop("`iqr_multiplier` must be positive or NULL.")
  }

  out <- as.data.frame(df)
  n <- nrow(out)
  flag_names <- c(
    "flag_negative", "flag_above_max", "flag_flatline",
    "flag_iqr_outlier", "flag_met_bounds", "flag_any"
  )
  if (n == 0L) {
    flags_empty <- as.data.frame(
      stats::setNames(replicate(length(flag_names), logical(0), simplify = FALSE),
        flag_names)
    )
    return(if (return_flags) list(data = out, flags = flags_empty) else out)
  }

  date_values <- NULL
  if (date_col %in% names(out) &&
    (inherits(out[[date_col]], "Date") || inherits(out[[date_col]], "POSIXt"))) {
    date_values <- out[[date_col]]
  }

  if (is.null(group_col)) {
    group_positions <- list(seq_len(n))
  } else {
    grp <- as.character(out[[group_col]])
    grp[is.na(grp)] <- "__normet_missing_group__"
    u <- unique(grp)
    codes <- match(grp, u)
    group_positions <- lapply(seq_along(u), function(code) which(codes == code))
  }

  vals <- .nm_phys_numeric(out[[target]])
  fin <- is.finite(vals)
  flag_neg <- if (is.null(min_value)) {
    rep(FALSE, n)
  } else {
    fin & vals < as.numeric(min_value)
  }
  flag_max <- if (is.null(max_value)) {
    rep(FALSE, n)
  } else {
    fin & vals > as.numeric(max_value)
  }

  flag_flat <- rep(FALSE, n)
  if (!is.null(flatline_window)) {
    w_min <- as.integer(flatline_window)
    for (positions in group_positions) {
      if (length(positions) < w_min) next
      pos_ord <- .nm_ordered_positions(positions, date_values)
      flag_flat[pos_ord] <- .nm_flatline_flags(pos_ord, vals, w_min)
    }
  }

  flag_iqr <- rep(FALSE, n)
  if (!is.null(iqr_multiplier)) {
    m <- as.numeric(iqr_multiplier)
    for (positions in group_positions) {
      base_valid <- positions[
        fin[positions] & !flag_neg[positions] & !flag_max[positions]
      ]
      v_base <- vals[base_valid]
      if (length(v_base) < 4L) next
      qs <- stats::quantile(v_base, c(0.25, 0.75), names = FALSE, type = 7)
      iqr <- qs[2] - qs[1]
      if (iqr > 0) {
        lo_t <- qs[1] - m * iqr
        hi_t <- qs[2] + m * iqr
        flag_iqr[positions] <- fin[positions] &
          (vals[positions] < lo_t | vals[positions] > hi_t)
      }
    }
  }

  flag_bounds <- rep(FALSE, n)
  if (!is.null(bounds)) {
    for (col in names(bounds)) {
      if (!col %in% names(out)) next
      b <- bounds[[col]]
      lo_b <- if (length(b) >= 1L && !is.na(b[1])) as.numeric(b[1]) else NULL
      hi_b <- if (length(b) >= 2L && !is.na(b[2])) as.numeric(b[2]) else NULL
      c_vals <- .nm_phys_numeric(out[[col]])
      c_fin <- is.finite(c_vals)
      bad <- rep(FALSE, n)
      if (!is.null(lo_b)) bad <- bad | (c_fin & c_vals < lo_b)
      if (!is.null(hi_b)) bad <- bad | (c_fin & c_vals > hi_b)
      if (any(bad)) {
        c_vals[bad] <- NA_real_
        out[[col]] <- c_vals
        flag_bounds <- flag_bounds | bad
      }
    }
  }

  t_clean <- vals
  t_clean[flag_max | flag_flat | flag_iqr] <- NA_real_
  if (identical(negative_action, "nan")) {
    t_clean[flag_neg] <- NA_real_
  } else if (identical(negative_action, "clip") && !is.null(min_value)) {
    t_clean[flag_neg] <- as.numeric(min_value)
  }
  out[[target]] <- t_clean

  if (identical(negative_action, "drop") && any(flag_neg)) {
    out <- out[!flag_neg, , drop = FALSE]
  }

  flag_any <- flag_neg | flag_max | flag_flat | flag_iqr | flag_bounds
  flags_df <- as.data.frame(stats::setNames(
    list(flag_neg, flag_max, flag_flat, flag_iqr, flag_bounds, flag_any),
    flag_names
  ))
  if (return_flags) {
    list(data = out, flags = flags_df)
  } else {
    out
  }
}
