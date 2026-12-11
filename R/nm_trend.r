# Trend analysis for environmental time-series
#
# Ported from Python normet analysis/trend.py. The deliverable of de-weathering is an
# emission-driven series, and the question every such analysis must answer next is: is
# that series trending, how fast, and can we say so honestly? Hourly air-quality records
# are strongly autocorrelated (diurnal and weekly structure carried through the model),
# and a plain Mann-Kendall test on such a series treats its 8760 hourly values as 8760
# independent draws -- inflating the significance of every trend it finds. This module
# ships the test with the corrections the data demand:
#
# - nm_mann_kendall  : S statistic with tie correction (Hirsch et al. 1982), including
#                      the seasonal variant of Hirsch, Slack & Smith (1982) for records
#                      that carry a repeating calendar structure: slots read off the
#                      time grid (a gap does not shift what follows it), each slot's S
#                      and variance summed, no whole-number-of-periods requirement.
# - nm_theil_sen     : robust median pair-wise slope with the analytic Sen (1968) 95 %
#                      confidence interval, in units of *per day* when the input is a
#                      datetime series, so hourly, daily and monthly records compare.
#                      With `seasonal_period` it is the seasonal Kendall slope: the
#                      median of the within-slot slopes, the cycle never entering a
#                      slope.
# - nm_infer_seasonal_period : the cycle a record's step implies (24 h a day, 7 days
#                      a week, 12 months a year).
# - nm_trend         : the entry point. Runs both, diagnoses serial correlation of the
#                      trend residuals, and -- when it finds a problem -- replaces the
#                      slope's error estimate with a moving-block bootstrap (block
#                      length long enough to keep the calendar structure together) and a
#                      Wald p-value computed from that bootstrap standard error. Under a
#                      seasonal test the cycle is removed (slot means about the seasonal
#                      slope) before the AR(1) check and the bootstrap.
# - nm_trend_breaks  : piecewise (segmented) trend, for records whose level or slope
#                      changes part-way through -- a policy year, a lockdown. Splits the
#                      record into up to max_segments linear segments, each reported with
#                      its own Theil-Sen slope and Sen interval; a split is accepted only
#                      when it beats the BIC penalty *and* the best possible split on
#                      moved-block resamples (the search multiplicity corrected), so a
#                      record with no change is reported as one regime, not as a break
#                      the grid happened to find.
#
# Nothing here resamples the *weather*; this is statistics on the series the user has
# already normalised.

# ---------------------------------------------------------------------------
# Input handling
# ---------------------------------------------------------------------------

#' Reduce a table to the trend's (value, time) pairs.
#'
#' `series` is a data frame or data.table with a `date` column and the values in
#' `value_col`, or a plain numeric vector (a positional record, tested on the
#' 0..n-1 grid and its slopes per *step* -- the record is not assumed hourly).
#' `value_col` may name "long-term", the separated long-term component of an emission
#' decomposition (`date_unix + emi_base`). Missing values are kept, to be dropped and
#' counted by the caller.
#'
#' @return A list: `y` the float values, `dates` POSIXct where the record carries
#'   calendar time, `positional` whether it does not, `name` the series' name.
#' @noRd
.nm_trend_input <- function(series, value_col = NULL, name = NULL) {
  positional <- FALSE
  if (is.data.frame(series) || data.table::is.data.table(series)) {
    if (is.null(value_col)) {
      stop("value_col is required when passing a data frame.", call. = FALSE)
    }
    if (identical(value_col, "long-term")) {
      for (col in c("date_unix", "emi_base")) {
        if (!col %in% names(series)) {
          stop(sprintf(
            "the table has no '%s' column: 'long-term' is the emission decomposition's separated long-term component.",
            col
          ), call. = FALSE)
        }
      }
      y <- as.numeric(series[["date_unix"]] + series[["emi_base"]])
    } else {
      if (!value_col %in% names(series)) {
        stop(sprintf("Column '%s' not in the table.", value_col), call. = FALSE)
      }
      y <- as.numeric(series[[value_col]])
    }
    if (!"date" %in% names(series)) {
      stop(
        "the table has no 'date' column: a positional series is passed as a numeric vector.",
        call. = FALSE
      )
    }
    dates <- .nm_trend_dates(series[["date"]])
    if (is.null(dates)) {
      positional <- TRUE
    } else {
      # A NaT index entry is a missing time, not a timestamp; drop it before
      # anything reads the grid (the py counterpart drops it in _to_series).
      keep <- !is.na(dates)
      y <- y[keep]
      dates <- dates[keep]
      # Sort by time, as py's s.sort_index() does.
      ord <- order(dates, method = "radix")
      y <- y[ord]
      dates <- dates[ord]
    }
  } else {
    y <- as.numeric(series)
    dates <- NULL
    positional <- TRUE
  }
  list(
    y = y,
    dates = dates,
    positional = positional,
    name = name %||% value_col %||% "series"
  )
}

#' A column's times as POSIXct, or NULL where it holds no calendar time.
#' @noRd
.nm_trend_dates <- function(d) {
  if (inherits(d, "POSIXct")) return(d)
  if (inherits(d, "Date")) return(as.POSIXct(d, tz = "UTC"))
  if (is.numeric(d) && all(d[!is.na(d)] >= 0) && any(d[!is.na(d)] > 1e12)) {
    return(as.POSIXct(d, origin = "1970-01-01", tz = "UTC"))
  }
  NULL
}

#' The time grid of the finite values, in days (datetime records) or original step
#' positions (positional records, gaps preserved: a missing row is a hole in the grid,
#' not a renumbering of what survives).
#' @noRd
.nm_trend_time_grid <- function(y, dates, positional) {
  finite <- is.finite(y)
  if (!positional && !is.null(dates)) {
    return(as.numeric(dates[finite]) / 86400)
  }
  which(finite) - 1L  # the 0-based positions, as normet-py's positional grid
}

#' The median spacing of a datetime series in days, or NULL where it cannot be said.
#' @noRd
.nm_trend_median_days <- function(y, dates, positional) {
  if (positional || is.null(dates) || length(y) < 2) return(NULL)
  finite <- is.finite(y)
  t <- as.numeric(dates[finite])
  if (length(t) < 2) return(NULL)
  deltas <- diff(t)
  deltas <- deltas[deltas > 0]
  if (!length(deltas)) return(NULL)
  med <- median(deltas) / 86400
  if (is.finite(med) && med > 0) med else NULL
}

#' Each value's step on the record's time grid, gaps counted rather than closed up.
#'
#' On a fixed-step grid (hourly, daily, an integer index) the step is the time
#' itself, so a missing value or a missing row leaves every later value in its
#' own slot. A calendar step (monthly: 28-31 days) is not a fixed length; there
#' the row position is used, which still counts a missing value as a step.
#' @noRd
.nm_trend_grid_positions <- function(dates, positional, y) {
  n <- length(y)
  if (n >= 2 && !positional && !is.null(dates)) {
    t <- as.numeric(dates)
    if (!any(is.na(t))) {
      d <- diff(t)
      step <- if (any(d > 0)) min(d[d > 0]) else 0
      if (step > 0 && !any((t - t[1]) %% step != 0)) {
        return((t - t[1]) / step)
      }
    }
  }
  seq_len(n) - 1L
}

#' The cycle a record's step implies: 24 h a day (or 48 half-hours), 7 days a week,
#' 12 months a year. NULL where the index is not dated, the step is a year or more,
#' or there are fewer than 15 observed values.
#' @noRd
.nm_infer_seasonal_period <- function(dates, n_observed = NULL, positional = FALSE) {
  if (positional || is.null(dates) || length(dates) < 2) return(NULL)
  n <- if (is.null(n_observed)) length(dates) else n_observed
  if (n < 15) return(NULL)
  med <- stats::median(diff(dates))
  if (is.na(med) || med <= 0) return(NULL)
  sec <- as.numeric(med, units = "secs")
  if (sec <= 86400 * 0.25) return(as.integer(max(2L, round(86400 / sec))))
  if (sec <= 86400 * 1.5) return(7L)
  if (sec <= 45 * 86400) return(12L)
  NULL
}

#' Infer the seasonal period implied by a series' time step
#'
#' Returns the repeating calendar cycle a record's median time step implies:
#' 24 for hourly (or 48 for half-hourly, etc.), 7 for daily, and 12 for
#' monthly records. Returns `NULL` when the input carries no calendar time,
#' the step is a year or more, or there are fewer than 15 observed values (a
#' record too short for the seasonal test).
#'
#' @param series A data frame with a `date` column, or a `POSIXct` / `Date`
#'   vector of timestamps.
#' @param value_col Optional value column name when `series` is a data frame;
#'   when given (and `n_observed` is `NULL`), the observed count is the number
#'   of finite entries in that column (`"long-term"` is also supported).
#' @param n_observed Optional observed value count override.
#' @return An integer seasonal period (e.g. `24L`, `7L`, `12L`), or `NULL`.
#' @export
nm_infer_seasonal_period <- function(series, value_col = NULL, n_observed = NULL) {
  if (is.data.frame(series) || data.table::is.data.table(series)) {
    if (!"date" %in% names(series)) return(NULL)
    dates <- .nm_trend_dates(series[["date"]])
    if (is.null(dates)) return(NULL)
    keep <- !is.na(dates)
    dates <- dates[keep]
    if (is.null(n_observed) && !is.null(value_col)) {
      if (identical(value_col, "long-term")) {
        for (col in c("date_unix", "emi_base")) {
          if (!col %in% names(series)) {
            stop(sprintf(
              "the table has no '%s' column: 'long-term' is the emission decomposition's separated long-term component.",
              col
            ), call. = FALSE)
          }
        }
        y <- as.numeric(series[["date_unix"]] + series[["emi_base"]])[keep]
      } else {
        if (!value_col %in% names(series)) {
          stop(sprintf("Column '%s' not in the table.", value_col), call. = FALSE)
        }
        y <- as.numeric(series[[value_col]])[keep]
      }
      n_observed <- sum(is.finite(y))
    }
  } else {
    dates <- .nm_trend_dates(series)
    if (is.null(dates)) return(NULL)
    dates <- dates[!is.na(dates)]
  }
  if (length(dates) < 2) return(NULL)
  dates <- sort(dates)
  .nm_infer_seasonal_period(dates, n_observed = n_observed, positional = FALSE)
}

#' Resolve the seasonal period: "auto" reads the cycle the record's step implies,
#' an integer is used as given, NULL is the classical test.
#' @noRd
.nm_resolve_seasonal_period <- function(dates, positional, y, seasonal_period) {
  if (is.null(seasonal_period)) return(NULL)
  if (length(seasonal_period) != 1L || is.na(seasonal_period) || is.logical(seasonal_period)) {
    stop("seasonal_period is an integer, 'auto' or NULL.", call. = FALSE)
  }
  if (is.character(seasonal_period)) {
    if (tolower(trimws(seasonal_period)) != "auto") {
      stop(sprintf(
        "seasonal_period is an integer, 'auto' or NULL, got '%s'.", seasonal_period
      ), call. = FALSE)
    }
    return(.nm_infer_seasonal_period(dates, sum(is.finite(y)), positional))
  }
  as.integer(seasonal_period)
}

#' A break point, spoken the way a report would: date to the minute, or step.
#' @noRd
.nm_fmt_index <- function(value) {
  if (inherits(value, "POSIXct")) format(value, "%Y-%m-%d %H:%M") else as.character(value)
}

# ---------------------------------------------------------------------------
# Mann-Kendall
# ---------------------------------------------------------------------------

#' S = sum over i<j of sign(y_j - y_i) within one group.
#'
#' Row by row: 3.8 billion pairs (a 10-year hourly record in one group) take tens of
#' seconds; O(n) in memory. For such records prefer the seasonal form, whose groups
#' stay smaller.
#' @noRd
.nm_mk_s_statistic <- function(group) {
  n <- length(group)
  if (n < 2) return(0)
  total <- 0
  for (i in seq_len(n - 1)) {
    total <- total + sum(sign(group[(i + 1):n] - group[i]))
  }
  total
}

#' Sum over tied value-groups of t(t-1)(2t+5).
#' @noRd
.nm_mk_tie_correction <- function(values) {
  counts <- as.numeric(table(values))
  t <- counts[counts > 1]
  if (!length(t)) return(0)
  sum(t * (t - 1) * (2 * t + 5))
}

#' The direction a Mann-Kendall test says: increasing or decreasing at the 5 % level,
#' else none.
#' @noRd
.nm_trend_direction <- function(test) {
  if (test$p < 0.05 && test$S > 0) "increasing"
  else if (test$p < 0.05 && test$S < 0) "decreasing"
  else "none"
}

#' Mann-Kendall trend test
#'
#' The Mann-Kendall test on one series: the S statistic with the tie correction of
#' Hirsch et al. (1982), its variance, the continuity-corrected z and the two-sided
#' p. Missing values are dropped and counted in `n`. With `seasonal_period` the
#' seasonal variant of Hirsch, Slack & Smith (1982): the S statistic is the sum of
#' the classical S computed within each slot of the cycle (for a 24-hour period, slot
#' m is every value recorded at hour m, ordered by day), the slots read off the time
#' grid so a gap does not shift what follows it, and the variance is the sum of each
#' slot's -- the slots need not hold equal counts. `seasonal_period = "auto"` takes
#' the cycle the record's step implies (see \code{\link{nm_infer_seasonal_period}}).
#'
#' @param series A data frame with a `date` column and a value column, or a numeric
#'   vector (positional).
#' @param value_col The value column where `series` is a data frame.
#' @param seasonal_period The repeating calendar period in steps of the record
#'   (24 hourly, 7 daily, 12 monthly), "auto", or NULL for the classical test.
#' @return An object of class `nm_trend_test`: `S`, `var_S`, `z`, `p`, `n`, `seasonal`
#'   and `n_periods` (the calendar groups, when seasonal).
#' @export
nm_mann_kendall <- function(series, value_col = NULL, seasonal_period = NULL) {
  tin <- .nm_trend_input(series, value_col)
  y <- tin$y
  x <- y[is.finite(y)]
  if (length(x) < 8) {
    stop(sprintf(
      "nm_mann_kendall needs at least 8 observed values, got %d (the test's normal approximation is the wrong tool before that).",
      length(x)
    ), call. = FALSE)
  }
  n_periods_out <- NULL
  period <- .nm_resolve_seasonal_period(tin$dates, tin$positional, y, seasonal_period)
  if (!is.null(period)) {
    if (period < 2) stop(sprintf("seasonal_period must be >= 2, got %d.", period), call. = FALSE)
    # Slots read off the time grid, not the row position: a missing value or a
    # missing row leaves every later value in its own slot.
    grid <- .nm_trend_grid_positions(tin$dates, tin$positional, y)
    slot <- grid %% period
    finite <- is.finite(y)
    S <- 0
    var_S <- 0
    for (m in seq_len(period)) {
      grp <- y[finite & (slot == (m - 1L))]
      S <- S + .nm_mk_s_statistic(grp)
      var_S <- var_S + (length(grp) * (length(grp) - 1) * (2 * length(grp) + 5) -
        .nm_mk_tie_correction(grp)) / 18
    }
    n_periods_out <- period
  } else {
    S <- .nm_mk_s_statistic(x)
    # Standard MK variance with tie correction (Hirsch et al. 1982):
    # Var(S) = [n(n-1)(2n+5) - sum_t t(t-1)(2t+5)] / 18.
    var_S <- (length(x) * (length(x) - 1) * (2 * length(x) + 5) -
      .nm_mk_tie_correction(x)) / 18
  }

  if (var_S <= 0) {
    # Every value identical: S is 0 and its variance is 0 by the same formula.
    # Report no trend rather than dividing by zero.
    return(.nm_trend_test(0, 0, 0, 1, length(x), FALSE, n_periods_out))
  }
  z <- if (S > 0) (S - 1) / sqrt(var_S) else if (S < 0) (S + 1) / sqrt(var_S) else 0
  p <- 2 * (1 - stats::pnorm(abs(z)))
  .nm_trend_test(S, var_S, z, p, length(x), !is.null(period), n_periods_out)
}

#' @noRd
.nm_trend_test <- function(S, var_S, z, p, n, seasonal = FALSE, n_periods = NULL) {
  structure(
    list(
      S = S, var_S = as.numeric(var_S), z = as.numeric(z), p = as.numeric(p),
      n = as.integer(n), seasonal = seasonal, n_periods = n_periods
    ),
    class = "nm_trend_test"
  )
}

# ---------------------------------------------------------------------------
# Theil-Sen
# ---------------------------------------------------------------------------

#' A Fenwick tree over positions 1..n: the rank counts the counting quantile keeps.
#' @noRd
.nm_fenwick <- function(n) {
  bit <- integer(n + 1L)
  list(
    add = function(i, delta = 1L) {
      while (i <= n) {
        bit[i] <- bit[i] + delta
        i <- i + (i & -i)
      }
      invisible(NULL)
    },
    query = function(i) {
      s <- 0L
      while (i > 0) {
        s <- s + bit[i]
        i <- i - (i & -i)
      }
      s
    }
  )
}

#' The k-th smallest of all pair-wise slopes of (x, y) (k from 1), without forming
#' them.
#'
#' For a threshold v the slope of the pair (i, j), i < j, is at most v when
#' y_j - v x_j <= y_i - v x_i, so the k-th order statistic of the slopes is the
#' smallest v with at least k pairs at or below it, found by a bisection against that
#' count (each count runs in O(n log n) over the sorted transformed values). The
#' bisection's limit is the step function's jump -- one of the pair-wise slopes
#' themselves.
#' @noRd
.nm_pairwise_order_stat <- function(x, y, k) {
  n <- length(y)
  gap <- min(diff(x))
  bound <- 2 * max(abs(y)) / gap
  count_le <- function(v) {
    w <- y - v * x
    ord <- order(w, method = "radix")
    rank <- integer(n)
    rank[ord] <- seq_len(n)
    bit <- .nm_fenwick(n)
    total <- 0L
    for (i in n:1) {
      total <- total + bit$query(rank[i])  # the later positions at rank <= rank[i]
      bit$add(rank[i])
    }
    total
  }
  lo <- -bound
  hi <- bound
  repeat {
    if (hi - lo <= 4 * .Machine$double.eps * max(1, abs(lo), abs(hi))) break
    mid <- (lo + hi) / 2
    if (count_le(mid) >= k) hi <- mid else lo <- mid
  }
  (lo + hi) / 2
}

#' The linearly interpolated (numpy type 7) median of all pair-wise slopes, without
#' forming them: a convex combination of two adjacent order statistics.
#' @noRd
.nm_pairwise_median <- function(x, y) {
  n <- length(y)
  m_pairs <- n * (n - 1) / 2
  h <- 0.5 * (m_pairs - 1)  # 0-based rank, numpy's linear interpolation
  j <- floor(h)
  g <- h - j
  if (g < 1e-12) {
    return(.nm_pairwise_order_stat(x, y, j + 1L))
  }
  (1 - g) * .nm_pairwise_order_stat(x, y, j + 1L) + g * .nm_pairwise_order_stat(x, y, j + 2L)
}

#' The Theil-Sen slope of (x, y), with the Sen (1968) 95 % interval.
#'
#' As scipy.stats.theilslopes: the slope is the median pair-wise slope, and the
#' interval's endpoints are two order statistics of the pair-wise slopes, the indices
#' from equation (2.6) of Sen (1968) -- the variance of S with the tie corrections of
#' the repeated x and y values, and the 95 % normal deviate. All pair-wise slopes are
#' computed where the record is small enough to hold them (at most 5 x 10^7 pairs);
#' above that, the three needed order statistics are selected directly by counting
#' (see .nm_pairwise_order_stat).
#' @noRd
.nm_theil_sen_fit <- function(x, y) {
  n <- length(y)
  nt <- n * (n - 1) / 2  # N in Sen (1968): the number of pair-wise slopes
  # Equation 2.6 in Sen (1968), as scipy writes it: the S variance with the tie
  # corrections of the repeated values (a single value's group contributes 0).
  xreps <- as.numeric(table(x))
  yreps <- as.numeric(table(y))
  sigsq <- (n * (n - 1) * (2 * n + 5) -
    sum(xreps * (xreps - 1) * (2 * xreps + 5)) -
    sum(yreps * (yreps - 1) * (2 * yreps + 5))) / 18
  sigma <- sqrt(pmax(0, sigsq))
  z <- qnorm(0.025)  # the 95 % normal deviate, negative as in scipy
  ru0 <- min(round((nt - z * sigma) / 2), nt - 1)  # 0-based index of the upper end
  rl0 <- max(round((nt + z * sigma) / 2) - 1, 0)  # 0-based index of the lower end
  if (nt <= 5e7) {
    slopes <- .nm_pairwise_slopes(x, y)
    medslope <- as.numeric(stats::quantile(slopes, probs = 0.5, type = 7))
    ord <- order(slopes, method = "radix")
    low <- slopes[ord[rl0 + 1L]]
    high <- slopes[ord[ru0 + 1L]]
    rm(slopes, ord)
  } else {
    medslope <- .nm_pairwise_median(x, y)
    low <- .nm_pairwise_order_stat(x, y, rl0 + 1L)
    high <- .nm_pairwise_order_stat(x, y, ru0 + 1L)
  }
  list(slope = medslope, ci_low = low, ci_high = high)
}

#' Every pair-wise slope of (x, y): x strictly increasing, both finite.
#' @noRd
.nm_pairwise_slopes <- function(x, y) {
  n <- length(y)
  m_pairs <- n * (n - 1) / 2
  out <- numeric(m_pairs)
  pos <- 1L
  for (i in seq_len(n - 1)) {
    take <- (y[(i + 1):n] - y[i]) / (x[(i + 1):n] - x[i])
    out[pos:(pos + length(take) - 1L)] <- take
    pos <- pos + length(take)
  }
  out
}

#' Normalise a slope's zero sign (py adds 0.0 to canonicalize -0.0).
#' @noRd
.nm_canonical_zero <- function(value) {
  value + 0.0
}

#' The seasonal Kendall slope (Hirsch, Slack & Smith 1982) and its Sen interval.
#'
#' The median of the slopes between values in the same slot of the cycle only,
#' so the cycle never enters a slope: a record that starts or ends part-way
#' through a cycle does not tilt it. The interval ranks those slopes with the
#' seasonal Mann-Kendall variance (the sum of each slot's), as the classical
#' Theil-Sen does with the classical one. NULL when the slopes would not fit in
#' memory (over 5 x 10^7 within-slot pairs).
#' @noRd
.nm_seasonal_theil_sen <- function(xtime, y, slot, period,
                                   max_pairs = getOption("normet.seasonal_sen_max_pairs", 5e7)) {
  sizes <- as.numeric(tabulate(slot + 1L, nbins = period))
  total_pairs <- sum(sizes * (sizes - 1) / 2)
  if (total_pairs > max_pairs) return(NULL)
  parts <- list()
  sigsq <- 0
  for (m in seq_len(period)) {
    sel <- slot == (m - 1L)
    xg <- xtime[sel]
    yg <- y[sel]
    n <- length(xg)
    if (n < 2) next
    ord <- order(xg, method = "radix")
    xg <- xg[ord]
    yg <- yg[ord]
    # Slopes between values in the same slot with distinct x (the classical
    # Theil-Sen pairs i < j with x_j > x_i). Because xg is sorted,
    # match(xg, xg) - 1L gives the exact count of entries strictly earlier
    # than xg[j] even when xg has tied timestamps.
    earlier <- match(xg, xg) - 1L
    for (j in 2:n) {
      k <- earlier[j]
      if (k == 0L) next
      parts[[length(parts) + 1L]] <- (yg[j] - yg[1:k]) / (xg[j] - xg[1:k])
    }
    nx <- as.numeric(table(xg))
    ny <- as.numeric(table(yg))
    sigsq <- sigsq + (n * (n - 1) * (2 * n + 5) -
      sum(nx * (nx - 1) * (2 * nx + 5)) -
      sum(ny * (ny - 1) * (2 * ny + 5))) / 18
  }
  if (!length(parts)) return(list(slope = NA_real_, ci_low = NA_real_, ci_high = NA_real_))
  slopes <- unlist(parts, use.names = FALSE)
  m_all <- length(slopes)
  z <- stats::qnorm(0.025)
  sigma <- sqrt(max(sigsq, 0))
  ru <- min(round((m_all - z * sigma) / 2), m_all - 1)
  rl <- max(round((m_all + z * sigma) / 2) - 1, 0)
  slopes <- sort(slopes, method = "radix")
  mid_lo <- (m_all - 1L) %/% 2L
  mid_hi <- m_all %/% 2L
  slope <- if (m_all %% 2L == 1L) slopes[mid_hi + 1L] else (slopes[mid_lo + 1L] + slopes[mid_hi + 1L]) / 2
  list(slope = slope, ci_low = slopes[rl + 1L], ci_high = slopes[ru + 1L])
}

#' Theil-Sen slope of a series against time
#'
#' The robust median pair-wise slope (as scipy.stats.theilslopes), with the analytic
#' Sen (1968) 95 % interval on the slope. The slope is per *day* where the record
#' carries calendar time -- so hourly, daily and monthly records compare -- and per
#' *step* for a positional one; `slope_per_year` is the day slope times 365.25, given
#' only where a per-year conversion is meaningful.
#'
#' With `seasonal_period` (an integer or "auto") it is the seasonal Kendall slope
#' that goes with the seasonal Mann-Kendall test: only values in the same slot of
#' the cycle are paired, so the cycle cannot bias the slope. Past 5 x 10^7
#' within-slot pairs the classical slope is returned and `seasonal_period` on the
#' result is NULL.
#'
#' @param series A data frame with a `date` column and a value column, or a numeric
#'   vector (positional).
#' @param value_col The value column where `series` is a data frame.
#' @param seasonal_period The repeating calendar period in steps of the record
#'   (24 hourly, 7 daily, 12 monthly), "auto", or NULL for the classical slope.
#' @return An object of class `nm_trend_slope`: `slope`, `ci_low`, `ci_high`, `n`,
#'   `time_unit` ("day" or "step"), `seasonal_period` (the cycle the slope is read
#'   against, or NULL) and, where temporal, the per-year figures.
#' @export
nm_theil_sen <- function(series, value_col = NULL, seasonal_period = NULL) {
  tin <- .nm_trend_input(series, value_col)
  y <- tin$y
  x <- y[is.finite(y)]
  if (length(x) < 4) {
    stop(sprintf("nm_theil_sen needs at least 4 observed values, got %d.", length(x)),
      call. = FALSE
    )
  }
  xtime <- .nm_trend_time_grid(y, tin$dates, tin$positional)
  period <- .nm_resolve_seasonal_period(tin$dates, tin$positional, y, seasonal_period)
  seasonal_out <- NULL
  if (!is.null(period)) {
    if (period < 2) stop(sprintf("seasonal_period must be >= 2, got %d.", period), call. = FALSE)
    grid <- .nm_trend_grid_positions(tin$dates, tin$positional, y)
    slot <- (grid %% period)[is.finite(y)]
    seasonal_out <- .nm_seasonal_theil_sen(xtime, x, slot, period)
  }
  if (!is.null(seasonal_out)) {
    fit <- seasonal_out
    seasonal_period_out <- period
  } else {
    fit <- .nm_theil_sen_fit(xtime, x)
    seasonal_period_out <- NULL
  }
  time_unit <- if (tin$positional) "step" else "day"
  out <- list(
    slope = .nm_canonical_zero(fit$slope),
    ci_low = .nm_canonical_zero(fit$ci_low),
    ci_high = .nm_canonical_zero(fit$ci_high),
    n = length(x), time_unit = time_unit,
    slope_per_year = NULL, ci_low_per_year = NULL, ci_high_per_year = NULL,
    seasonal_period = seasonal_period_out
  )
  if (!is.null(.nm_trend_median_days(y, tin$dates, tin$positional))) {
    days <- 365.25
    out$slope_per_year <- out$slope * days
    out$ci_low_per_year <- out$ci_low * days
    out$ci_high_per_year <- out$ci_high * days
  }
  structure(out, class = "nm_trend_slope")
}

# ---------------------------------------------------------------------------
# Serial-correlation diagnostic + block bootstrap
# ---------------------------------------------------------------------------

#' The record's level and trend kept, but each slot's mean departure from the
#' line of slope *slope* removed: the cycle is estimated about the trend, not
#' from raw slot means, so a slot observed mostly late in the record does not
#' take part of the trend with it.
#' @noRd
.nm_remove_slot_means <- function(y, xtime, slot, slope) {
  resid <- y - slope * xtime
  effect <- numeric(max(slot) + 1L)
  for (m in seq_along(effect)) {
    sel <- slot == (m - 1L)
    if (any(sel)) effect[m] <- mean(resid[sel])
  }
  y - effect[slot + 1L] + mean(resid)
}

#' ACF(1) of the OLS trend residuals and a large-sample p-value.
#'
#' acf1 = sum(r_t r_{t-1}) / sum(r_t^2) is the sample autocorrelation; p =
#' 2(1-Phi(|acf1| sqrt(n))), the sample ACF(1) being approximately N(0, 1/n) under a
#' no-autocorrelation null.
#' @noRd
.nm_ar1_residuals_acf <- function(y, x) {
  n <- length(y)
  if (n < 8) return(c(NA_real_, NA_real_))
  fit <- stats::lm(y ~ x)
  resid <- stats::residuals(fit)
  denom <- sum(resid^2)
  if (denom <= 0) return(c(0, 1))
  acf1 <- sum(resid[2:n] * resid[1:(n - 1)]) / denom
  z <- acf1 * sqrt(n)
  c(acf1, 2 * (1 - stats::pnorm(abs(z))))
}

#' Moving-block length: the longer of 3 n^(1/3) and one calendar week (sub-daily
#' records only), capped at n/3.
#' @noRd
.nm_default_block_length <- function(n, med_days = NULL) {
  length_ <- max(3L, as.integer(round(3 * n^(1 / 3))))
  if (!is.null(med_days) && med_days > 0 && med_days < 1) {
    # One calendar week, ceiled the way Python's -(-7 // med_days) ceils it:
    # CPython's float floor division is exact about the true quotient, so for
    # hourly points (med_days the double just under 1/24) a week is 169, not 168.
    length_ <- max(length_, .nm_week_ceil(med_days))
  }
  if (n >= 9) min(length_, n %/% 3) else 3L
}

#' The smallest integer k with k * md >= 7 in the exact real sense -- the value
#' CPython's -(-7 // md) gives, its float floor division using the true quotient
#' rather than the rounded one (Objects/floatobject.c).
#'
#' The IEEE quotient is within one of the answer, so the candidates around it are
#' tested by exact integer-times-double products: md is Dekker-split into a 27-bit
#' head and a 26-bit tail, each product exact for k below 2^26, and the sum is
#' compared with 7 by a TwoSum so the low bits decide the boundary.
#' @noRd
.nm_week_ceil <- function(md) {
  c1 <- 134217729  # 2^27 + 1, the Dekker splitting constant
  t <- c1 * md
  hi <- t - (t - md)
  lo <- md - hi
  ge7 <- function(k) {
    a <- k * hi  # exact: k below 2^26, hi 27 bits
    b <- k * lo  # exact: lo 26 bits
    s <- a + b
    bv <- s - a
    e <- (a - (s - bv)) + (b - bv)  # TwoSum: s + e is the exact product
    # Compare without the last addition, which would round s + e back onto 7:
    # s + e >= 7 holds iff s > 7, or s == 7 with e >= 0 (e < 0 is the case
    # 168 * the-double-just-under-1/24, a week of hourly points).
    s > 7 || (s == 7 && e >= 0)
  }
  k <- as.integer(floor(7 / md))
  if (k < 1L) k <- 1L
  while (k > 1L && ge7(k - 1L)) k <- k - 1L
  while (!ge7(k)) k <- k + 1L
  k
}

#' Ordinary-least-squares slope for one bootstrap replicate (O(n)).
#' @noRd
.nm_ols_slope <- function(x, y) {
  sx <- sum(x)
  sy <- sum(y)
  sxy <- sum(x * y)
  sxx <- sum(x * x)
  denom <- length(x) * sxx - sx * sx
  if (denom == 0) return(NA_real_)
  (length(x) * sxy - sx * sy) / denom
}

#' Block bootstrap of the trend slope.
#'
#' ``scheme="moving"`` (default) draws blocks of `block_length` contiguous points from
#' ``(x, y)`` with replacement and recomputes the slope -- the moving-block bootstrap,
#' which repairs serial correlation in the series. ``scheme="residual"`` fits the
#' Theil-Sen line once, then resamples contiguous blocks of its residuals and adds them
#' back to the fitted values, holding the time grid fixed: the residual block bootstrap,
#' which preserves the trend and resamples only its low-frequency noise (the protocol a
#' published monthly trend interval may state).
#'
#' ``estimator`` is the per-replicate slope: ``"ols"`` (default, O(n) and the only
#' practical one on a long record) or ``"theil-sen"`` (robust, O(n^2) per draw; meant
#' for a monthly or otherwise short series).
#' @noRd
.nm_block_bootstrap_slopes <- function(x, y, block_length, n_bootstrap, seed,
                                       scheme = "moving", estimator = "ols") {
  n <- length(x)
  n_starts <- n - block_length + 1L
  full <- n %/% block_length
  remain <- n - full * block_length
  fit <- resid <- NULL
  if (scheme == "residual") {
    base <- .nm_theil_sen_fit(x, y)
    # scipy.stats.theilslopes' intercept: median(y) - slope * median(x).
    base_intercept <- stats::median(y) - base$slope * stats::median(x)
    fit <- base_intercept + base$slope * x
    resid <- y - fit
  }
  .nm_with_local_seed(seed, function() {
    slopes <- numeric(n_bootstrap)
    for (b in seq_len(n_bootstrap)) {
      if (full > 0) {
        starts <- sample.int(n_starts, size = full, replace = TRUE) - 1L
        idx <- unlist(lapply(starts, function(s) s:(s + block_length - 1L)))
      } else {
        idx <- integer(0)
      }
      if (remain > 0 && n_starts > 0) {
        s0 <- sample.int(n_starts, 1L) - 1L
        idx <- c(idx, s0:(s0 + remain - 1L))
      }
      if (scheme == "residual") {
        xb <- x
        yb <- fit + resid[idx + 1L]
      } else {
        xb <- x[idx + 1L]
        yb <- y[idx + 1L]
      }
      if (estimator == "theil-sen") {
        slopes[b] <- .nm_theil_sen_fit(xb, yb)$slope
      } else {
        slopes[b] <- .nm_ols_slope(xb, yb)
      }
    }
    slopes
  })
}

# ---------------------------------------------------------------------------
# Piecewise (segmented) trend breaks
# ---------------------------------------------------------------------------

#' Cumulative sums of the five quantities an OLS fit on any sub-range needs: each
#' array is padded with a leading zero, so the OLS residual sum of squares of any
#' segment is O(1) from centred moments.
#' @noRd
.nm_prefix_sums <- function(x, y) {
  zero <- 0
  list(
    c(zero, cumsum(x)), c(zero, cumsum(y)),
    c(zero, cumsum(x * x)), c(zero, cumsum(y * y)), c(zero, cumsum(x * y))
  )
}

#' OLS residual sum of squares of the points (i, j] (1-based), from prefix sums.
#' @noRd
.nm_segment_sse <- function(pre, i, j) {
  m <- j - i
  if (m < 2) return(NA_real_)
  sx <- pre[[1]][j] - pre[[1]][i]
  sy <- pre[[2]][j] - pre[[2]][i]
  sxx <- pre[[3]][j] - pre[[3]][i]
  syy <- pre[[4]][j] - pre[[4]][i]
  sxy <- pre[[5]][j] - pre[[5]][i]
  sxx_c <- sxx - sx * sx / m
  if (sxx_c <= 1e-12) {
    # x (nearly) constant: only a mean is identifiable; the squared deviation of y
    # from its own mean is the attainable fit.
    return(max(0, syy - sy * sy / m))
  }
  syy_c <- syy - sy * sy / m
  sxy_c <- sxy - sx * sy / m
  max(0, syy_c - sxy_c * sxy_c / sxx_c)
}

#' BIC of a piecewise-linear fit: three parameters per segment (slope, intercept,
#' noise variance). -Inf for a perfect fit keeps the comparisons total: two perfect
#' fits tie, so an exact linear record stops at one segment.
#' @noRd
.nm_bic <- function(sse, n, n_segments) {
  if (sse <= 0) return(-Inf)
  n * log(sse / n) + 3 * n_segments * log(n)
}

#' Two-segment OLS SSE, for every candidate split at once: for each candidate c, the
#' SSE of (i, c] plus the SSE of [c, j).
#' @noRd
.nm_segment_sse_range <- function(pre, i, j, c) {
  # left pieces (i, c] + right pieces [c, j), both at once:
  sse_left <- function() {
    m <- c - i
    sx <- pre[[1]][c] - pre[[1]][i]
    sy <- pre[[2]][c] - pre[[2]][i]
    sxx <- pre[[3]][c] - pre[[3]][i]
    syy <- pre[[4]][c] - pre[[4]][i]
    sxy <- pre[[5]][c] - pre[[5]][i]
    sxx_c <- sxx - sx * sx / m
    syy_c <- syy - sy * sy / m
    sxy_c <- sxy - sx * sy / m
    pmax(0, syy_c - sxy_c * sxy_c / sxx_c)
  }
  sse_right <- function() {
    m <- j - c
    sx <- pre[[1]][j] - pre[[1]][c]
    sy <- pre[[2]][j] - pre[[2]][c]
    sxx <- pre[[3]][j] - pre[[3]][c]
    syy <- pre[[4]][j] - pre[[4]][c]
    sxy <- pre[[5]][j] - pre[[5]][c]
    sxx_c <- sxx - sx * sx / m
    syy_c <- syy - sy * sy / m
    sxy_c <- sxy - sx * sy / m
    pmax(0, syy_c - sxy_c * sxy_c / sxx_c)
  }
  sse_left() + sse_right()
}

#' Best single split of segment (i, j] by SSE reduction: (best_c, sse_before,
#' sse_after), best_c NULL where the segment is too short to split.
#' @noRd
.nm_scan_split <- function(pre, i, j, min_segment) {
  now <- .nm_segment_sse(pre, i, j)
  lo <- i + min_segment
  hi <- j - min_segment
  if (hi < lo) return(list(best_c = NULL, now = now, after = Inf))
  c <- lo:hi
  after <- .nm_segment_sse_range(pre, i, j, c)
  k <- which.min(after)
  list(best_c = as.integer(c[k]), now = now, after = as.numeric(after[k]))
}

#' Greedy forward segmentation: repeatedly split the worst segment, accepting a split
#' only when BIC says the extra parameters earn their keep.
#' @noRd
.nm_greedy_segments <- function(x, y, max_segments, min_segment) {
  n <- length(x)
  pre <- .nm_prefix_sums(x, y)
  total <- .nm_segment_sse(pre, 1L, n + 1L)
  segs <- list(c(1L, n + 1L))
  first_candidate <- NULL
  k <- 1L
  while (k < max_segments) {
    best_gain <- NULL
    best_cut <- NULL
    bic_now <- .nm_bic(total, n, k)
    for (ij in segs) {
      i <- ij[1]
      j <- ij[2]
      sc <- .nm_scan_split(pre, i, j, min_segment)
      if (is.null(sc$best_c)) next
      if (k == 1L && i == 1L) {
        # Positive pct = the split's SSE reduction, recorded even when the BIC gate
        # below rejects the split.
        first_candidate <- list(
          c = sc$best_c,
          pct = if (sc$now > 0) 100 * (sc$now - sc$after) / sc$now else 0
        )
      }
      gain <- sc$now - sc$after
      if (gain <= 0 || .nm_bic(total - gain, n, k + 1) >= bic_now) next
      if (is.null(best_gain) || gain > best_gain) {
        best_gain <- gain
        best_cut <- c(i, j, sc$best_c)
      }
    }
    if (is.null(best_cut) || is.null(best_gain)) break
    i <- best_cut[1]
    j <- best_cut[2]
    c <- best_cut[3]
    keep <- vapply(segs, function(sg) !identical(unname(sg[1:2]), c(i, j)), TRUE)
    segs <- c(segs[keep], list(c(i, c), c(c, j)))
    total <- total - best_gain
    k <- k + 1L
  }
  segs <- segs[order(vapply(segs, function(sg) sg[1], numeric(1)))]
  list(segments = segs, sse = total, n_segments = k, first_candidate = first_candidate)
}

#' Indices (1-based) of one moved-block resample of n points: full blocks, truncated
#' tail -- the same scheme as .nm_block_bootstrap_slopes.
#' @noRd
.nm_block_indices <- function(n, block_length) {
  n_starts <- n - block_length + 1L
  full <- n %/% block_length
  remain <- n - full * block_length
  idx <- if (full > 0) {
    starts <- sample.int(n_starts, size = full, replace = TRUE) - 1L
    unlist(lapply(starts, function(s) s:(s + block_length - 1L)))
  } else {
    integer(0)
  }
  if (remain > 0 && n_starts > 0) {
    s0 <- sample.int(n_starts, 1L) - 1L
    idx <- c(idx, s0:(s0 + remain - 1L))
  }
  idx + 1L
}

#' Block-bootstrap p-value for the best-split improvement.
#'
#' Each replicate re-runs the entire greedy search on a moved-block resample of the
#' (time, value) pairs and records how much pure-noise searching improved over that
#' replicate's single-segment fit; comparing the observed improvement against that null
#' distribution corrects for having looked at n-1 possible positions (and for the
#' autocorrelation, which the block sampling preserves).
#' @noRd
.nm_break_search_p <- function(x, y, max_segments, min_segment, improvement_obs,
                               block_length, n_bootstrap, seed) {
  n <- length(x)
  .nm_with_local_seed(seed, function() {
    ge <- 0L
    for (b in seq_len(n_bootstrap)) {
      idx <- .nm_block_indices(n, block_length)
      xb <- x[idx]
      yb <- y[idx]
      pre <- .nm_prefix_sums(xb, yb)
      sse_single_rep <- .nm_segment_sse(pre, 1L, n + 1L)
      greedy <- .nm_greedy_segments(xb, yb, max_segments, min_segment)
      if (sse_single_rep - greedy$sse >= improvement_obs - 1e-9) ge <- ge + 1L
    }
    (1 + ge) / (1 + n_bootstrap)
  })
}

#' Theil-Sen slope of one segment [i, j) (1-based) straight off the time grid.
#'
#' The fit goes on the time coordinates themselves, not on a re-sliced original series:
#' slicing a positional record would renumber its index (or leave the hole the trend
#' documents) and a datetime slice would re-run the whole input handling for no reason.
#' @noRd
.nm_segment_theil_sen <- function(xtime, y, i, j, positional) {
  fit <- .nm_theil_sen_fit(xtime[i:(j - 1L)], y[i:(j - 1L)])
  out <- list(
    slope = .nm_canonical_zero(fit$slope),
    ci_low = .nm_canonical_zero(fit$ci_low),
    ci_high = .nm_canonical_zero(fit$ci_high),
    n = j - i, time_unit = if (positional) "step" else "day",
    slope_per_year = NULL, ci_low_per_year = NULL, ci_high_per_year = NULL,
    seasonal_period = NULL
  )
  if (!positional) {
    out$slope_per_year <- out$slope * 365.25
    out$ci_low_per_year <- out$ci_low * 365.25
    out$ci_high_per_year <- out$ci_high * 365.25
  }
  structure(out, class = "nm_trend_slope")
}

#' Detect trend breaks: the segmented fit of a series
#'
#' Splits the record into at most `max_segments` linear segments, each reported with
#' its own Theil-Sen slope and Sen (1968) interval. The split comes from a full grid
#' search (the two-segment SSE of every candidate position is O(1) from prefix sums)
#' and is accepted only under a two-part gate: per round, the split must improve the
#' BIC over the current fit; and the SSE improvement of the final fit over the
#' single-segment fit must beat the same search re-run on moved-block resamples -- the
#' multiple-testing-corrected, autocorrelation-aware p is the one to quote. A record
#' that fails a gate is reported as one regime, with the best candidate cut and its
#' p kept so a report can say what was looked at.
#'
#' @param series A data frame with a `date` column and a value column, or a numeric
#'   vector (positional).
#' @param value_col The value column where `series` is a data frame. "long-term" is the
#'   emission decomposition's separated long-term component (date_unix + emi_base).
#' @param name A label for the one-line report; defaults to the column's.
#' @param max_segments Upper bound on segments (one split with the default).
#' @param min_segment Minimum points per segment; defaults to the longer of 28 and 5 %
#'   of the record.
#' @param alpha The threshold the bootstrap p-value must fall below for a break to be
#'   reported.
#' @param block_length Bootstrap block length in points; defaults to the same
#'   heuristic as \code{\link{nm_trend}}.
#' @param n_bootstrap Replicates of the search under the block-bootstrapped null.
#' @param seed The RNG seed; the result is reproducible.
#' @param object The fitted object (the `summary` method).
#' @param x The fitted object (the `format` and `print` methods).
#' @param ... Passed on to other methods.
#' @return An object of class `nm_trend_breaks`, with `summary()` (one row per segment)
#'   and a one-line `format()`.
#' @export
nm_trend_breaks <- function(series, value_col = NULL, name = NULL, max_segments = 2,
                            min_segment = NULL, alpha = 0.05, block_length = NULL,
                            n_bootstrap = 500, seed = 7654321) {
  tin <- .nm_trend_input(series, value_col)
  y <- tin$y
  finite <- is.finite(y)
  x <- y[finite]
  n <- length(x)
  n_dropped <- length(y) - n
  if (n < 40) {
    stop(sprintf(
      "nm_trend_breaks needs at least 40 observed values, got %d -- a split test on fewer is a statement about the noise, not the record.",
      n
    ), call. = FALSE)
  }
  max_segments <- as.integer(max_segments)
  if (max_segments < 2) stop(sprintf("max_segments must be at least 2, got %d.", max_segments),
    call. = FALSE
  )
  if (!(alpha > 0 && alpha < 1)) stop(sprintf("alpha must lie in (0, 1), got %s.", alpha),
    call. = FALSE
  )
  n_bootstrap <- as.integer(n_bootstrap)
  if (n_bootstrap < 50) {
    stop(sprintf(
      "n_bootstrap must be at least 50 (the p-value's resolution is 1/%d), got %d.",
      n_bootstrap, n_bootstrap
    ), call. = FALSE)
  }

  min_seg <- if (is.null(min_segment)) max(28L, as.integer(n %/% 20)) else as.integer(min_segment)
  if (min_seg < 2) stop(sprintf("min_segment must be at least 2, got %d.", min_seg),
    call. = FALSE
  )
  if (2 * min_seg > n) {
    stop(sprintf(
      "min_segment=%d leaves no room for two segments (%d > %d observed values); pass a smaller min_segment.",
      min_seg, 2 * min_seg, n
    ), call. = FALSE)
  }

  xtime <- .nm_trend_time_grid(y, tin$dates, tin$positional)
  dates <- if (is.null(tin$dates)) NULL else tin$dates[finite]
  time_unit <- if (tin$positional) "step" else "day"

  pre <- .nm_prefix_sums(xtime, x)
  sse_single <- .nm_segment_sse(pre, 1L, n + 1L)
  greedy <- .nm_greedy_segments(xtime, x, max_segments, min_seg)
  k <- greedy$n_segments
  sse_final <- greedy$sse
  bic_single <- .nm_bic(sse_single, n, 1)
  bic_final <- .nm_bic(sse_final, n, k)
  # The first round's best candidate is the reportable break: it exists whether or not
  # the BIC gate accepted it, so a record reported as one regime still says where the
  # search wanted to cut.
  best_break <- if (is.null(greedy$first_candidate)) NULL else
    if (is.null(dates)) as.numeric(greedy$first_candidate$c) else dates[greedy$first_candidate$c]
  best_split_pct <- if (is.null(greedy$first_candidate)) 0 else as.numeric(greedy$first_candidate$pct)

  result <- structure(
    list(
      name = name %||% tin$name, n = n, n_dropped = n_dropped, time_unit = time_unit,
      starts = NULL, ends = NULL, segments = list(), n_segments = 1L,
      best_break = best_break, best_split_pct = best_split_pct,
      sse_single = sse_single, sse_segmented = sse_final,
      improvement_pct = if (sse_single > 0) 100 * (1 - sse_final / sse_single) else 0,
      bic_single = bic_single, bic_segmented = bic_final,
      p_value = NULL, significant = FALSE, alpha = as.numeric(alpha),
      max_segments = max_segments, min_segment = min_seg,
      block_length = NULL, n_bootstrap = NULL, notes = character()
    ),
    class = "nm_trend_breaks"
  )

  whole <- function() {
    list(
      starts = if (is.null(dates)) 1L else dates[1],
      ends = if (is.null(dates)) n else dates[n],
      segments = list(nm_theil_sen(series, value_col))
    )
  }

  if (k == 1L) {
    result$notes <- c(
      result$notes,
      paste0(
        "No split passed the BIC gate; the record is one regime. The search's best ",
        "candidate cut is recorded (best_break=", .nm_fmt_index(best_break),
        ", best_split_pct=", sprintf("%.1f", best_split_pct), ")."
      )
    )
    w <- whole()
    result$segments <- w$segments
    result$starts <- w$starts
    result$ends <- w$ends
    return(result)
  }

  bl <- if (!is.null(block_length)) as.integer(block_length) else
    .nm_default_block_length(n, med_days = .nm_trend_median_days(y, tin$dates, tin$positional))
  bl <- max(1L, min(bl, n %/% 3))
  improvement_obs <- sse_single - sse_final
  p <- .nm_break_search_p(xtime, x, max_segments, min_seg, improvement_obs,
                          bl, n_bootstrap, seed)
  result$block_length <- bl
  result$n_bootstrap <- n_bootstrap
  result$p_value <- as.numeric(p)
  result$significant <- p < alpha

  if (!result$significant) {
    # The grid found a split and BIC liked it, but the search under the null found
    # splits just as good: report one regime and say why.
    result$notes <- c(
      result$notes,
      sprintf(
        paste0(
          "Best split at %s cuts the SSE by %.1f%%, but the same search on %d ",
          "block-bootstrapped resamples reaches an improvement at least that large ",
          "with p=%.3g >= alpha=%s: one regime reported, no break claimed."
        ),
        .nm_fmt_index(best_break), result$improvement_pct, n_bootstrap, p, alpha
      )
    )
    w <- whole()
    result$segments <- w$segments
    result$starts <- w$starts
    result$ends <- w$ends
    return(result)
  }

  segs <- greedy$segments
  result$n_segments <- k
  result$starts <- if (is.null(dates)) {
    vapply(segs, function(sg) as.numeric(sg[1]), numeric(1))
  } else {
    do.call(c, lapply(segs, function(sg) dates[sg[1]]))
  }
  result$ends <- if (is.null(dates)) {
    vapply(segs, function(sg) as.numeric(sg[2] - 1L), numeric(1))
  } else {
    do.call(c, lapply(segs, function(sg) dates[sg[2] - 1L]))
  }
  # Theil-Sen per segment, fit on the time grid directly so a positional record with
  # holes is neither renumbered nor misread, and the Sen interval / per-year units
  # follow the whole-record code path.
  result$segments <- lapply(segs, function(sg)
    .nm_segment_theil_sen(xtime, x, sg[1], sg[2], tin$positional))
  nbreaks <- k - 1L
  result$notes <- c(
    result$notes,
    sprintf(
      paste0(
        "%d break%s accepted: each passed the BIC gate and the block-bootstrap gate ",
        "(p=%.3g < alpha=%s, %d resamples, block length %d). Segment slopes are ",
        "Theil-Sen per segment; compare adjacent segments against their Sen ",
        "intervals rather than re-testing the split."
      ),
      nbreaks, if (nbreaks == 1L) "" else "s", p, alpha, n_bootstrap, bl
    )
  )
  result
}

# ---------------------------------------------------------------------------
# Entry point
# ---------------------------------------------------------------------------

#' Trend test, robust slope and honest error bars for one series
#'
#' Runs \code{\link{nm_mann_kendall}} and \code{\link{nm_theil_sen}}, then asks
#' whether the residuals of a linear fit are autocorrelated. If they are (which hourly
#' normalised almost always is), the Theil-Sen interval -- which assumes independent
#' sampling -- is supplemented with a moving-block bootstrap standard error, bootstrap
#' interval and a Wald p-value from that bootstrap SE. The Mann-Kendall p-value is
#' always the classical one: there is no equally standard autocorrelated variant, so
#' the result carries an explicit note rather than pretending it was corrected.
#'
#' A known asymmetry, documented rather than hidden: the bootstrap SE is estimated from
#' OLS replicate slopes (fast, O(n) per replicate), while the point estimate and the
#' classical interval are Theil-Sen. On a record riddled with extreme spikes the OLS
#' variance -- not the robust variance -- is what the bootstrap measures, so read
#' `p_wald_boot` as the corrected significance of the *OLS* trend.
#'
#' @param series A data frame with a `date` column and a value column, or a numeric
#'   vector (positional).
#' @param value_col The value column where `series` is a data frame. "long-term" is the
#'   emission decomposition's separated long-term component (date_unix + emi_base).
#' @param name A label for the one-line report; defaults to the column's.
#' @param seasonal_period The repeating calendar period in steps of the record
#'   (24 hourly, 7 daily, 12 monthly), `"auto"` for the cycle the record's step
#'   implies (see \code{\link{nm_infer_seasonal_period}}), or `NULL` for the
#'   classical test. Forwarded to both sub-tests: the seasonal Mann-Kendall
#'   test and the seasonal Kendall slope.
#' @param test_alpha The threshold at which the AR(1) diagnostic triggers the bootstrap.
#' @param block_length Bootstrap block length in points. Defaults to the longer of the
#'   Politis-Romano 3 n^(1/3) heuristic and one calendar week for sub-daily records.
#' @param n_bootstrap Bootstrap replicates.
#' @param seed The RNG seed; the bootstrap output is reproducible.
#' @param bootstrap_scheme One of `"moving"` or `"residual"`, default `"moving"`. How the block
#'   bootstrap resamples. `"moving"` draws contiguous blocks of the series and
#'   recomputes the slope, repairing serial correlation in the values themselves.
#'   `"residual"` holds the fitted Theil-Sen line and resamples blocks of its residuals,
#'   adding them back to the fitted values -- the trend is preserved and only its
#'   low-frequency noise is resampled (the monthly residual-block protocol).
#' @param replicate_estimator One of `"ols"` or `"theil-sen"`, default `"ols"`. Slope recomputed in
#'   each replicate. `"ols"` is O(n) per draw and the only practical choice on a long
#'   record; `"theil-sen"` is robust but O(n^2) per draw, meant for a monthly or
#'   otherwise short series.
#' @param object The fitted object (the `summary` method).
#' @param x The fitted object (the `format` and `print` methods).
#' @param ... Passed on to other methods.
#' @return An object of class `nm_trend_result`, with `summary()` (a two-column
#'   metric/value table) and a one-line `format()`.
#' @export
nm_trend <- function(series, value_col = NULL, name = NULL, seasonal_period = NULL,
                     test_alpha = 0.05, block_length = NULL, n_bootstrap = 1000,
                     seed = 7654321, bootstrap_scheme = "moving",
                     replicate_estimator = "ols") {
  tin <- .nm_trend_input(series, value_col)
  y <- tin$y
  finite <- is.finite(y)
  x <- y[finite]
  n_dropped <- length(y) - length(x)
  if (length(x) < 15) {
    stop(sprintf(
      "nm_trend() needs at least 15 observed values, got %d -- a trend test on fewer is a statement about the noise, not the trend.",
      length(x)
    ), call. = FALSE)
  }

  # The original series goes to both sub-tests (each re-runs the input handling); the
  # finite values' time grid and values go to the diagnostic and the bootstrap.
  test <- nm_mann_kendall(series, value_col, seasonal_period = seasonal_period)
  slope <- nm_theil_sen(series, value_col,
                       seasonal_period = if (test$seasonal) test$n_periods else NULL)
  xtime <- .nm_trend_time_grid(y, tin$dates, tin$positional)
  y_work <- x
  deseasonalised <- FALSE
  if (test$seasonal && !is.null(test$n_periods) && is.finite(slope$slope)) {
    # Under the seasonal model y = a + b t + s(slot) + e the AR(1) check and the
    # bootstrap are about e. Left in, a smooth cycle reads as strong lag-1
    # autocorrelation (it fired on every iid record) and inflates the replicate
    # slopes' spread, so the "corrected" p lost its power.
    grid <- .nm_trend_grid_positions(tin$dates, tin$positional, y)
    slot <- (grid %% test$n_periods)[finite]
    y_work <- .nm_remove_slot_means(x, xtime, slot, slope$slope)
    deseasonalised <- TRUE
  }
  acf <- .nm_ar1_residuals_acf(y_work, xtime)
  autocorrelated <- is.finite(acf[2]) && acf[2] < test_alpha

  result <- structure(
    list(
      name = name %||% tin$name, n = length(x), n_dropped = n_dropped,
      test = test, slope = slope,
      ar1_acf = acf[1], ar1_p = acf[2], ar_autocorrelated = autocorrelated,
      boot_slope_se = NULL, boot_ci_low = NULL, boot_ci_high = NULL,
      p_wald_boot = NULL, block_length = NULL, n_bootstrap = NULL,
      notes = character()
    ),
    class = "nm_trend_result"
  )
  if (deseasonalised) {
    result$notes <- c(
      result$notes,
      sprintf(
        "The %d-slot cycle (slot means about the seasonal slope) was removed before the AR(1) residual check and any block bootstrap.",
        test$n_periods
      )
    )
  }
  if (test$seasonal && is.null(slope$seasonal_period)) {
    result$notes <- c(
      result$notes,
      sprintf(
        "Too many within-season pairs for the seasonal Kendall slope; the slope is the classical Theil-Sen one (the cycle's %d slots pooled).",
        test$n_periods
      )
    )
  }
  scheme <- tolower(trimws(as.character(bootstrap_scheme)))
  if (!scheme %in% c("moving", "residual")) {
    stop(sprintf(
      "bootstrap_scheme must be 'moving' or 'residual', got '%s'.", bootstrap_scheme
    ), call. = FALSE)
  }
  estimator <- tolower(trimws(gsub("_", "-", as.character(replicate_estimator))))
  if (estimator == "theilsen") estimator <- "theil-sen"
  if (!estimator %in% c("ols", "theil-sen")) {
    stop(sprintf(
      "replicate_estimator must be 'ols' or 'theil-sen', got '%s'.", replicate_estimator
    ), call. = FALSE)
  }
  if (estimator == "theil-sen" && length(x) > 5000) {
    stop(sprintf(
      "a Theil-Sen replicate on %s points is O(n^2) -- seconds per draw, so hours over a default bootstrap; aggregate the series (e.g. monthly means), lower n_bootstrap, or use replicate_estimator='ols'.",
      formatC(length(x), format = "d", big.mark = ",")
    ), call. = FALSE)
  }
  # The moving-block bootstrap is the autocorrelation correction: without AR(1)
  # residuals the Theil-Sen interval stands.  A residual bootstrap is an explicit
  # request for that interval and runs whether or not the diagnostic fired.
  if (!autocorrelated && scheme == "moving") {
    result$notes <- c(
      result$notes,
      "AR(1) residual autocorrelation not significant; the Theil-Sen interval is used as-is."
    )
    return(result)
  }

  bl <- if (!is.null(block_length)) as.integer(block_length) else
    .nm_default_block_length(length(x),
      med_days = .nm_trend_median_days(y, tin$dates, tin$positional)
    )
  bl <- max(1L, min(bl, length(x) %/% 3))
  boots <- .nm_block_bootstrap_slopes(xtime, y_work, bl, as.integer(n_bootstrap), seed,
                                      scheme = scheme, estimator = estimator)
  finite_b <- is.finite(boots)
  if (sum(finite_b) < 10) {
    result$notes <- c(
      result$notes,
      sprintf(
        "only %d of %d bootstrap replicates were finite; no bootstrap interval reported.",
        sum(finite_b), n_bootstrap
      )
    )
    return(result)
  }

  b <- boots[finite_b]
  se <- stats::sd(b)
  q <- as.numeric(stats::quantile(b, probs = c(0.025, 0.975), type = 7))
  result$block_length <- bl
  result$n_bootstrap <- sum(finite_b)
  if (se > 0) {
    result$boot_slope_se <- se
    result$boot_ci_low <- q[1]
    result$boot_ci_high <- q[2]
    z_wald <- slope$slope / se
    result$p_wald_boot <- 2 * (1 - stats::pnorm(abs(z_wald)))
  }
  lead <- if (autocorrelated) {
    sprintf(
      "AR(1) residual autocorrelation %.2f (p=%.2g) < %s: ",
      result$ar1_acf, result$ar1_p, test_alpha
    )
  } else {
    sprintf(
      "AR(1) residual autocorrelation %.2f (p=%.2g) not significant; residual block bootstrap requested: ",
      result$ar1_acf, result$ar1_p
    )
  }
  result$notes <- c(
    result$notes,
    paste0(
      lead,
      sprintf(
        paste0(
          "%s block bootstrap (length %d, %d replicates, %s replicate slope) used for ",
          "the slope interval. The Mann-Kendall p-value above is the classical one ",
          "and is anti-conservative under this autocorrelation; read the bootstrap ",
          "p_wald as the corrected test."
        ),
        scheme, bl, sum(finite_b), estimator
      )
    )
  )
  result
}

# ---------------------------------------------------------------------------
# Summaries and one-line reports
# ---------------------------------------------------------------------------

#' @rdname nm_trend
#' @export
summary.nm_trend_result <- function(object, ...) {
  rows <- list(
    list("n", as.character(object$n)),
    list("n_missing_dropped", as.character(object$n_dropped)),
    list("MK_S", as.character(object$test$S)),
    list("MK_z", format(round(object$test$z, 3), trim = TRUE)),
    list("MK_p_two_sided", format(round(object$test$p, 5), trim = TRUE)),
    list("direction", .nm_trend_direction(object$test))
  )
  if (!is.null(object$slope$seasonal_period)) {
    rows <- c(rows, list(list(
      "slope_estimator",
      sprintf("seasonal Kendall (%d slots)", object$slope$seasonal_period)
    )))
  }
  rows <- c(rows, list(
    list(
      if (object$slope$time_unit == "day") "slope_per_day" else "slope_per_step",
      as.character(object$slope$slope)
    ),
    list(
      "slope_95ci",
      sprintf(
        "[%.4g, %.4g]%s",
        object$slope$ci_low, object$slope$ci_high,
        if (object$slope$time_unit == "day") " /day" else " /step"
      )
    ),
    list("ar1_residual_acf", format(round(object$ar1_acf, 3), trim = TRUE)),
    list("ar1_p", format(round(object$ar1_p, 5), trim = TRUE))
  ))
  if (object$ar_autocorrelated) {
    rows <- c(rows, list(
      list("bootstrap_SE",
           if (is.null(object$boot_slope_se)) "NA" else format(round(object$boot_slope_se, 4), trim = TRUE)),
      list(
        "bootstrap_95ci",
        if (is.null(object$boot_ci_low)) "NA" else
          sprintf("[%.4g, %.4g]", object$boot_ci_low, object$boot_ci_high)
      ),
      list(
        "p_wald_block_bootstrap",
        if (is.null(object$p_wald_boot)) "NA" else format(round(object$p_wald_boot, 5), trim = TRUE)
      ),
      list("block_length", as.character(object$block_length)),
      list("n_bootstrap", as.character(object$n_bootstrap))
    ))
  }
  data.frame(metric = vapply(rows, `[[`, character(1), 1),
             value = vapply(rows, `[[`, character(1), 2),
             stringsAsFactors = FALSE)
}

#' @rdname nm_trend
#' @export
format.nm_trend_result <- function(x, ...) {
  s <- x$slope
  unit <- if (s$time_unit == "day") "u/m3/day" else "u/step"
  line <- paste0(
    x$name, ": n=", x$n,
    if (x$n_dropped) sprintf(" (dropped %d missing)", x$n_dropped) else "",
    sprintf(" | MK p=%.3g (%s)", x$test$p, .nm_trend_direction(x$test)),
    sprintf(" | slope %.4g %s", s$slope, unit),
    sprintf(" | 95%% CI [%.4g, %.4g]", s$ci_low, s$ci_high)
  )
  if (x$ar_autocorrelated) {
    if (!is.null(x$boot_slope_se) && !is.null(x$p_wald_boot)) {
      line <- paste0(
        line,
        sprintf(
          " | AR(1) acf=%.2f -> block bootstrap: SE=%.4g, p=%.3g",
          x$ar1_acf, x$boot_slope_se, x$p_wald_boot
        )
      )
    } else {
      line <- paste0(
        line,
        sprintf(" | AR(1) acf=%.2f -> block bootstrap unavailable (see notes)", x$ar1_acf)
      )
    }
  }
  line
}

#' @rdname nm_trend_breaks
#' @export
summary.nm_trend_breaks <- function(object, ...) {
  per_year <- object$time_unit == "day"
  df <- data.frame(
    start = vapply(object$starts, .nm_fmt_index, character(1)),
    end = vapply(object$ends, .nm_fmt_index, character(1)),
    n = vapply(object$segments, function(s) as.character(s$n), character(1)),
    slope = vapply(object$segments, function(s) as.character(s$slope), character(1)),
    ci_low = vapply(object$segments, function(s) as.character(s$ci_low), character(1)),
    ci_high = vapply(object$segments, function(s) as.character(s$ci_high), character(1)),
    stringsAsFactors = FALSE
  )
  if (per_year) {
    df$slope_per_year <- vapply(object$segments, function(s) as.character(s$slope_per_year), character(1))
    df$ci_low_per_year <- vapply(object$segments, function(s) as.character(s$ci_low_per_year), character(1))
    df$ci_high_per_year <- vapply(object$segments, function(s) as.character(s$ci_high_per_year), character(1))
  }
  df
}

#' @rdname nm_trend_breaks
#' @export
format.nm_trend_breaks <- function(x, ...) {
  unit <- if (x$time_unit == "day") "u/m3/day" else "u/step"
  line <- paste0(x$name, ": n=", x$n)
  if (x$n_dropped) line <- paste0(line, sprintf(" (dropped %d missing)", x$n_dropped))
  if (x$n_segments > 1) {
    line <- paste0(
      line,
      sprintf(" | %d segments | break at %s", x$n_segments, .nm_fmt_index(x$best_break)),
      sprintf(" | SSE -%.1f%%", x$improvement_pct)
    )
    for (i in seq_along(x$segments)) {
      line <- paste0(line, sprintf(" | seg%d slope %.3g %s", i, x$segments[[i]]$slope, unit))
    }
    line <- paste0(line, sprintf(" | p=%.3g", x$p_value))
    if (!x$significant) line <- paste0(line, " (no break; single regime reported)")
  } else {
    seg <- x$segments[[1]]
    line <- paste0(
      line,
      sprintf(" | 1 segment | slope %.3g %s", seg$slope, unit),
      sprintf(" | 95%% CI [%.3g, %.3g]", seg$ci_low, seg$ci_high)
    )
    if (!is.null(x$best_break)) {
      ptxt <- if (is.null(x$p_value)) "" else sprintf(", p=%.3g", x$p_value)
      line <- paste0(
        line,
        sprintf(
          " | best cut at %s (SSE %.1f%% lower%s) -- not reported as a break",
          .nm_fmt_index(x$best_break), x$best_split_pct, ptxt
        )
      )
    }
  }
  line
}

#' @rdname nm_trend
#' @export
print.nm_trend_result <- function(x, ...) {
  cat(format(x), "\n")
  if (length(x$notes)) cat(paste0("  - ", x$notes, collapse = "\n  - "), "\n")
  invisible(x)
}

#' @rdname nm_trend_breaks
#' @export
print.nm_trend_breaks <- function(x, ...) {
  cat(format(x), "\n")
  if (length(x$notes)) cat(paste0("  - ", x$notes, collapse = "\n  - "), "\n")
  invisible(x)
}
