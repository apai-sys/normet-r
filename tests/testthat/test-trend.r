# Trend and segmented trend (nm_trend, nm_trend_breaks, nm_mann_kendall,
# nm_theil_sen). The deterministic statistics are pinned to the reference values
# computed by normet-py on the same fixture files (R and py agree to the last
# digit there); the block-bootstrap figures are checked by their properties,
# because R's global stream draws different replicates than numpy's (same math,
# different draws).

.nm_trend_df <- function(file) {
  df <- read.csv(test_path(file))
  df$date <- as.POSIXct(df$date, tz = "UTC")
  df
}

test_that("the mann-kendall test matches the reference (classical and seasonal)", {
  df <- .nm_trend_df("nm_trend_demo.csv")
  t <- nm_mann_kendall(df, value_col = "demo")
  expect_equal(t$S, 43054)
  expect_equal(t$var_S, 1.393041666666667e+07, tolerance = 1e-12)
  expect_equal(t$z, 1.153510005303948e+01, tolerance = 1e-12)
  expect_equal(t$p, 0)
  expect_equal(t$n, 500)
  expect_false(t$seasonal)

  # The seasonal (Sen 1968) variant on 480 hourly rows, period 24: the S is the
  # sum of the within-slot S, the variance the sum of the 24 slots' variances.
  df2 <- .nm_trend_df("nm_trend_demo2.csv")
  t2 <- nm_mann_kendall(df2, value_col = "d2", seasonal_period = 24)
  expect_equal(t2$S, -256)
  expect_equal(t2$var_S, 22800, tolerance = 1e-12)
  expect_equal(t2$z, -1.688778755257931, tolerance = 1e-12)
  expect_equal(t2$p, 9.126183657556930e-02, tolerance = 1e-12)
  expect_true(t2$seasonal)
  expect_equal(t2$n_periods, 24L)

  # A record that ends part-way through a cycle is tested as it is: the variance is
  # the sum of each slot's, so the slots need not hold equal counts.
  t3 <- nm_mann_kendall(rbind(df2, df2[1, ]), value_col = "d2", seasonal_period = 24)
  expect_true(t3$seasonal)
  expect_equal(t3$n_periods, 24L)
  expect_equal(t3$n, 481L)
})

test_that("nm_trend matches the reference on a clean hourly record", {
  res <- nm_trend(.nm_trend_df("nm_trend_demo.csv"), value_col = "demo", name = "demo")
  expect_equal(res$test$S, 43054)
  expect_equal(res$test$p, 0)
  # Theil-Sen slope with the Sen (1968) interval: order statistics of the sorted
  # pair-wise slopes, not a 1.96 * IQR shortcut.
  expect_equal(res$slope$slope, 4.834710420195992e-02, tolerance = 1e-12)
  expect_equal(res$slope$ci_low, 4.091180403806791e-02, tolerance = 1e-12)
  expect_equal(res$slope$ci_high, 5.592670233868577e-02, tolerance = 1e-12)
  # Per-year figures: the day slope times 365.25.
  expect_equal(res$slope$slope_per_year, 1.765877980976586e+01, tolerance = 1e-12)
  expect_equal(res$slope$ci_low_per_year, 1.494303642490430e+01, tolerance = 1e-12)
  expect_equal(res$slope$ci_high_per_year, 2.042722802920498e+01, tolerance = 1e-12)
  expect_equal(res$slope$time_unit, "day")
  expect_equal(res$n, 500)
  expect_equal(res$n_dropped, 0)
  # The residuals carry no AR(1) signal: the Theil-Sen interval stands as-is and
  # no bootstrap ran.
  expect_equal(res$ar1_acf, -2.155305119820414e-02, tolerance = 1e-12)
  expect_equal(res$ar1_p, 6.298479474425585e-01, tolerance = 1e-12)
  expect_false(res$ar_autocorrelated)
  expect_null(res$boot_slope_se)
  expect_true(grepl("increasing", format(res), fixed = TRUE))
})

test_that("nm_trend drops missing values and counts them", {
  df <- .nm_trend_df("nm_trend_demo.csv")
  drop <- c(7L, 100L, 300L, 499L)
  df$demo[drop] <- NA
  res <- nm_trend(df, value_col = "demo", name = "demo")
  expect_equal(res$n, 496)
  expect_equal(res$n_dropped, 4)
  # Dropping the values is the same as removing the rows: the statistic of the
  # remaining 496 values is the same either way.
  res2 <- nm_trend(df[-drop, ], value_col = "demo", name = "demo")
  expect_equal(res$test$S, res2$test$S)
  expect_equal(res$test$z, res2$test$z)
  expect_equal(res$slope$slope, res2$slope$slope)
})

test_that("a record too short is refused", {
  expect_error(nm_trend(1:10, name = "short"), "at least 15 observed values")
})

test_that("a positional vector is tested on the 0..n-1 grid, per step", {
  df <- .nm_trend_df("nm_trend_demo.csv")
  res <- nm_trend(df$demo, name = "positional")
  expect_equal(res$slope$time_unit, "step")
  # The same values, but the axis is in hours, not days: the step slope is the
  # day slope divided by 24, and per-day / per-year figures are not available.
  expect_equal(res$slope$slope, 4.834710420195992e-02 / 24, tolerance = 1e-12)
  expect_null(res$slope$slope_per_year)
})

test_that("an autocorrelated record takes the block-bootstrap path", {
  res <- nm_trend(.nm_trend_df("nm_trend_ar1.csv"), value_col = "ar1", name = "ar1",
                  n_bootstrap = 100)
  # The deterministic parts.
  expect_equal(res$test$S, 210518)
  expect_equal(res$slope$slope, 2.508661955666117e-02, tolerance = 1e-12)
  expect_equal(res$ar1_acf, 7.195775615955065e-01, tolerance = 1e-12)
  expect_true(res$ar_autocorrelated)
  # The week-long block: one calendar week, CPython's exact floor-division of the
  # 7-day quotient (169 for hourly, not the 168 a naive ceiling would give).
  expect_equal(res$block_length, 169L)
  # The bootstrap figures differ from py's draws, but not from the math: the SE is
  # finite, the interval brackets the slope, and a slope this large is significant
  # under either p.
  expect_true(is.finite(res$boot_slope_se) && res$boot_slope_se > 0)
  expect_true(res$boot_ci_low < res$slope$slope && res$slope$slope < res$boot_ci_high)
  expect_true(res$p_wald_boot > 0 && res$p_wald_boot < 0.05)
  # The classical MK p is anti-conservative here: the reading says so.
  expect_match(.nm_trend_reading(res, name = "ar1"), "bootstrap CI", fixed = TRUE)
})

test_that("the segmented test finds the two regimes and pins the deterministic part", {
  brk <- nm_trend_breaks(.nm_trend_df("nm_trend_breaks_demo.csv"), value_col = "v",
                         name = "two-regime", n_bootstrap = 100)
  expect_equal(brk$n_segments, 2L)
  expect_equal(brk$n, 480)
  expect_equal(brk$n_dropped, 0)
  expect_equal(brk$time_unit, "day")
  # Where it breaks: the regime change at 2024-01-09 00:00.
  expect_equal(brk$best_break, as.POSIXct("2024-01-09 00:00:00", tz = "UTC"))
  expect_equal(brk$best_split_pct, 7.937714048475485e+01, tolerance = 1e-6)
  expect_equal(brk$starts, as.POSIXct(c("2024-01-01 00:00:00", "2024-01-09 00:00:00"), tz = "UTC"))
  expect_equal(brk$ends, as.POSIXct(c("2024-01-08 23:00:00", "2024-01-20 23:00:00"), tz = "UTC"))
  # The fit the grid found. The SSE-derived quantities carry a tolerance of
  # 1e-6 rather than the 1e-12 the median-based ones below keep: SSE is a sum
  # over 480 residuals, and Windows accumulates it ~7e-8 (relative) differently
  # from mac/linux (MSVC's pairwise summation), so a tighter pin is red CI on
  # Windows without catching any regression -- a real change moves these by
  # orders of magnitude more. The median-based slopes below are exact on every
  # platform, so they keep the tight pin.
  expect_equal(brk$sse_single, 5.484440048993731, tolerance = 1e-6)
  expect_equal(brk$sse_segmented, 1.131048366501820, tolerance = 1e-6)
  expect_equal(brk$improvement_pct, 7.937714048475483e+01, tolerance = 1e-6)
  expect_equal(brk$bic_single, -2.127976771167126e+03, tolerance = 1e-6)
  expect_equal(brk$bic_segmented, -2.867265032166779e+03, tolerance = 1e-6)
  # The two segments, each with its own Theil-Sen slope and Sen interval.
  expect_equal(brk$segments[[1]]$n, 192L)
  expect_equal(brk$segments[[1]]$slope, 4.944000246864251e-02, tolerance = 1e-12)
  expect_equal(brk$segments[[1]]$ci_low, 4.672922278036513e-02, tolerance = 1e-12)
  expect_equal(brk$segments[[1]]$ci_high, 5.230180973179964e-02, tolerance = 1e-12)
  expect_equal(brk$segments[[2]]$n, 288L)
  expect_equal(brk$segments[[2]]$slope, -1.998919069805219e-02, tolerance = 1e-12)
  expect_equal(brk$segments[[2]]$ci_low, -2.166801123973501e-02, tolerance = 1e-12)
  expect_equal(brk$segments[[2]]$ci_high, -1.827602029072725e-02, tolerance = 1e-12)
  # The block is capped at a third of the record so a resample still holds a cut.
  expect_equal(brk$block_length, 160L)
  # The p is a property of R's draws, not py's: significant at 5 % on a break this
  # large, with a p in (0, 0.05].
  expect_true(brk$p_value > 0 && brk$p_value <= 0.05)
  expect_true(brk$significant)
  expect_equal(brk$alpha, 0.05)
  expect_match(format(brk), "2 segments", fixed = TRUE)
  expect_match(.nm_trend_breaks_reading(brk, name = "two-regime"), "break(s) at", fixed = TRUE)
})

test_that("flat noise stays one regime and says where the search wanted to cut", {
  set.seed(3)
  y <- rnorm(400, 0, 1)
  df <- data.frame(date = as.POSIXct("2024-01-01", tz = "UTC") + (0:399) * 3600, v = y)
  brk <- nm_trend_breaks(df, value_col = "v", name = "flat", n_bootstrap = 100)
  expect_equal(brk$n_segments, 1L)
  expect_false(brk$significant)
  expect_equal(length(brk$segments), 1L)
  expect_equal(brk$starts, as.POSIXct("2024-01-01 00:00:00", tz = "UTC"))
  expect_equal(brk$ends, as.POSIXct("2024-01-17 15:00:00", tz = "UTC"))
  expect_true(!is.null(brk$best_break))  # the candidate is recorded even when refused
  expect_match(paste(brk$notes, collapse = " "), "one regime", fixed = TRUE)
})

test_that("the segmented test's guards", {
  df <- .nm_trend_df("nm_trend_breaks_demo.csv")
  # min_segment leaves no room for two segments.
  expect_error(nm_trend_breaks(df, value_col = "v", min_segment = 300),
               "no room for two segments")
  # max_segments below 2 is a misuse.
  expect_error(nm_trend_breaks(df, value_col = "v", max_segments = 1), "max_segments")
})

test_that("the long-term component is read natively from the decomposition's columns", {
  df <- .nm_trend_df("nm_trend_breaks_demo.csv")
  df$date_unix <- as.numeric(df$date) - as.numeric(as.POSIXct("2024-01-01", tz = "UTC"))
  df$emi_base <- df$v - df$date_unix * 0.05  # some smooth long-term drift
  df$emi_base[1] <- df$emi_base[1] + 1e-9    # keep it off exact degeneracy
  brk <- nm_trend_breaks(df, value_col = "long-term", name = "lt")
  expect_equal(brk$name, "lt")
  expect_true(brk$n_segments >= 1L)
  # And a table without the decomposition's columns refuses the alias.
  expect_error(nm_trend_breaks(.nm_trend_df("nm_trend_breaks_demo.csv"), value_col = "long-term"),
               "no 'date_unix' column")
})

# ---------------------------------------------------------------------------
# Seasonal Mann-Kendall, seasonal Kendall slope, auto period & deseasonalising
# ---------------------------------------------------------------------------

.nm_seasonal_mk_by_hand <- function(values, slots, period) {
  S <- 0
  var_S <- 0
  for (m in seq_len(period) - 1L) {
    g <- values[is.finite(values) & (slots %% period == m)]
    n <- length(g)
    if (n >= 2) {
      for (i in seq_len(n - 1L)) {
        S <- S + sum(sign(g[(i + 1L):n] - g[i]))
      }
    }
    t_cnt <- as.numeric(table(g))
    t_cnt <- t_cnt[t_cnt > 1]
    tie_term <- if (length(t_cnt)) sum(t_cnt * (t_cnt - 1) * (2 * t_cnt + 5)) else 0
    var_S <- var_S + (n * (n - 1) * (2 * n + 5) - tie_term) / 18
  }
  list(S = S, var_S = var_S)
}

.nm_within_slot_slopes <- function(values, period) {
  out <- list()
  for (m in seq_len(period)) {
    idx <- seq(m, length(values), by = period)
    t <- as.numeric(idx - 1L)
    v <- values[idx]
    keep <- is.finite(v)
    t <- t[keep]
    v <- v[keep]
    if (length(v) >= 2) {
      for (i in seq_len(length(v) - 1L)) {
        out[[length(out) + 1L]] <- (v[(i + 1L):length(v)] - v[i]) /
          (t[(i + 1L):length(t)] - t[i])
      }
    }
  }
  unlist(out, use.names = FALSE)
}

test_that("nm_infer_seasonal_period infers the cycle implied by the time step", {
  hourly <- as.POSIXct("2020-01-01", tz = "UTC") + (0:47) * 3600
  half_hourly <- as.POSIXct("2020-01-01", tz = "UTC") + (0:95) * 1800
  daily <- seq(as.Date("2020-01-01"), by = "day", length.out = 30)
  monthly <- seq(as.Date("2020-01-01"), by = "month", length.out = 24)
  yearly <- seq(as.Date("2000-01-01"), by = "year", length.out = 20)

  expect_identical(nm_infer_seasonal_period(hourly), 24L)
  expect_identical(nm_infer_seasonal_period(half_hourly), 48L)
  expect_identical(nm_infer_seasonal_period(daily), 7L)
  expect_identical(nm_infer_seasonal_period(monthly), 12L)
  expect_null(nm_infer_seasonal_period(yearly))
  expect_null(nm_infer_seasonal_period(1:30))
  expect_null(nm_infer_seasonal_period(hourly[1:14]))

  df <- data.frame(date = hourly, v = c(rep(1, 14), rep(NA_real_, 34)))
  expect_null(nm_infer_seasonal_period(df, value_col = "v"))
  expect_identical(nm_infer_seasonal_period(df), 24L)

  expect_error(nm_mann_kendall(df$v[1:14], seasonal_period = "weekly"), "integer, 'auto' or NULL")
  expect_error(nm_mann_kendall(1:20, seasonal_period = NA), "integer, 'auto' or NULL")
})

test_that("seasonal Mann-Kendall accepts unequal slot counts", {
  y <- c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3)
  df <- data.frame(date = as.POSIXct("2020-01-01", tz = "UTC") + (0:9) * 3600, v = y)
  res <- nm_mann_kendall(df, value_col = "v", seasonal_period = 7)
  ref <- .nm_seasonal_mk_by_hand(y, 0:9, 7L)
  expect_equal(res$S, ref$S)
  expect_equal(res$var_S, ref$var_S, tolerance = 1e-12)
  expect_identical(res$n_periods, 7L)
  expect_true(res$seasonal)
})

test_that("seasonal Mann-Kendall slots do not shift across NA or dropped-row gaps", {
  set.seed(0)
  n <- 24L * 60L
  t_idx <- 0:(n - 1L)
  y <- (t_idx %% 24L) + rnorm(n, 0, 0.5)
  dates <- as.POSIXct("2020-01-01", tz = "UTC") + t_idx * 3600
  lost <- c(49:54, (n - 23L):(n - 6L))  # 6 h lost early, 18 h lost late

  y_na <- y
  y_na[lost] <- NA_real_
  ref <- .nm_seasonal_mk_by_hand(y_na, t_idx, 24L)

  res_na <- nm_mann_kendall(data.frame(date = dates, v = y_na), value_col = "v", seasonal_period = 24)
  res_drop <- nm_mann_kendall(data.frame(date = dates[-lost], v = y[-lost]), value_col = "v", seasonal_period = 24)

  expect_equal(res_na$S, ref$S)
  expect_equal(res_na$var_S, ref$var_S, tolerance = 1e-12)
  expect_gt(res_na$p, 0.05)

  expect_equal(res_drop$S, ref$S)
  expect_equal(res_drop$var_S, ref$var_S, tolerance = 1e-12)
  expect_gt(res_drop$p, 0.05)
})

test_that("seasonal Mann-Kendall slots monthly calendar records by row", {
  set.seed(2)
  dates <- seq(as.Date("2000-01-01"), by = "month", length.out = 12L * 8L)
  y <- 5 * cos(2 * pi * (0:(length(dates) - 1L)) / 12) + rnorm(length(dates), 0, 0.3)
  y[c(4L, 41L, 78L)] <- NA_real_
  res <- nm_mann_kendall(data.frame(date = dates, v = y), value_col = "v", seasonal_period = 12)
  ref <- .nm_seasonal_mk_by_hand(y, seq_along(dates) - 1L, 12L)
  expect_equal(res$S, ref$S)
  expect_equal(res$var_S, ref$var_S, tolerance = 1e-12)
})

test_that("seasonal Kendall slope matches the median of within-slot slopes (including tied x)", {
  set.seed(5)
  n <- 131L
  t_idx <- 0:(n - 1L)
  y <- 0.01 * t_idx + 3 * sin(2 * pi * t_idx / 12) + rnorm(n, 0, 1)
  y[sample.int(n, 13L)] <- NA_real_
  res <- nm_theil_sen(y, seasonal_period = 12)
  slopes <- .nm_within_slot_slopes(y, 12L)
  expect_identical(res$seasonal_period, 12L)
  expect_equal(res$slope, stats::median(slopes), tolerance = 1e-12)
  expect_lt(sum(slopes < res$ci_low), length(slopes) / 2)
  expect_gt(sum(slopes <= res$ci_high), length(slopes) / 2)

  # Tied timestamps within a slot: every duplicate at x_j must still pair with
  # all strictly earlier timestamps x_i < x_j in the same slot.
  base_date <- as.POSIXct("2020-01-01", tz = "UTC")
  # Two slots (period = 2): slot 0 has days 0, 2, 2, 4; slot 1 has days 1, 3, 5.
  d_tied <- base_date + c(0, 1, 2, 2, 3, 4, 5) * 86400
  v_tied <- c(10, 1, 14, 22, 3, 26, 5)
  df_tied <- data.frame(date = d_tied, v = v_tied)
  res_tied <- nm_theil_sen(df_tied, value_col = "v", seasonal_period = 2)
  # Slot 0 exact pairs with x_j > x_i (x in days):
  # (0->2): (14-10)/2 = 2, (22-10)/2 = 6; (0->4): (26-10)/4 = 4;
  # (2->4): (26-14)/2 = 6, (26-22)/2 = 2.
  # Slot 1 exact pairs: (1->3): 1, (1->5): 1, (3->5): 1.
  expected_slopes <- c(2, 6, 4, 6, 2, 1, 1, 1)
  expect_equal(res_tied$slope, stats::median(expected_slopes), tolerance = 1e-12)
})

test_that("nm_trend pairs the seasonal test with the seasonal Kendall slope", {
  set.seed(11)
  true_per_month <- 0.02
  n <- 12L * 6L + 5L
  t_idx <- 0:(n - 1L)
  dates <- seq(as.Date("2015-04-01"), by = "month", length.out = n)
  cycle <- 24 * ((t_idx %% 12L) < 3L) + 4 * sin(2 * pi * t_idx / 12)

  seasonal <- numeric(60)
  classical <- numeric(60)
  last_res <- NULL
  for (i in seq_along(seasonal)) {
    df <- data.frame(date = dates, v = true_per_month * t_idx + cycle + rnorm(n, 0, 1))
    res <- nm_trend(df, value_col = "v", seasonal_period = "auto",
                    block_length = 3, n_bootstrap = 50)
    expect_identical(res$slope$seasonal_period, 12L)
    expect_identical(res$test$n_periods, 12L)
    seasonal[i] <- res$slope$slope_per_year / 12
    classical[i] <- nm_theil_sen(df, value_col = "v")$slope_per_year / 12
    last_res <- res
  }
  expect_lt(abs(mean(seasonal) - true_per_month), 0.002)
  expect_gt(abs(mean(classical) - true_per_month), 0.005)
  expect_true("slope_estimator" %in% summary(last_res)$metric)
})

test_that("a seasonal cycle is not read as AR(1) autocorrelation while AR(1) noise is caught", {
  make_monthly_cycle <- function(noise) {
    n <- length(noise)
    t_idx <- 0:(n - 1L)
    data.frame(
      date = seq(as.Date("2010-01-01"), by = "month", length.out = n),
      v = 0.02 * t_idx + 6 * sin(2 * pi * t_idx / 12) + 3 * cos(4 * pi * t_idx / 12) + noise
    )
  }

  flagged <- logical(20)
  for (s in seq_len(20)) {
    set.seed(s)
    res <- nm_trend(make_monthly_cycle(rnorm(120, 0, 1)), value_col = "v",
                    seasonal_period = 12, n_bootstrap = 50)
    flagged[s] <- res$ar_autocorrelated
  }
  expect_lte(sum(flagged), 4L)

  set.seed(1)
  res0 <- nm_trend(make_monthly_cycle(rnorm(120, 0, 1)), value_col = "v",
                   seasonal_period = 12)
  expect_true(any(grepl("12-slot cycle", res0$notes, fixed = TRUE)))

  set.seed(1)
  e <- rnorm(120, 0, 1)
  noise <- numeric(120)
  noise[1] <- e[1]
  for (i in 2:120) noise[i] <- 0.7 * noise[i - 1L] + e[i]
  res_ar <- nm_trend(make_monthly_cycle(noise), value_col = "v",
                     seasonal_period = 12, n_bootstrap = 100)
  expect_true(res_ar$ar_autocorrelated)
  expect_true(!is.null(res_ar$boot_slope_se) && is.finite(res_ar$boot_slope_se))
})

test_that("seasonal slope falls back to classical Theil-Sen past max pairs and notes it", {
  old_opt <- options(normet.seasonal_sen_max_pairs = 10)
  on.exit(options(old_opt), add = TRUE)
  dates <- as.POSIXct("2020-01-01", tz = "UTC") + (0:47) * 3600
  df <- data.frame(date = dates, v = (0:47) + rep(0:23, 2))
  expect_null(nm_theil_sen(df, value_col = "v", seasonal_period = 24)$seasonal_period)
  res <- nm_trend(df, value_col = "v", seasonal_period = 24)
  expect_null(res$slope$seasonal_period)
  expect_true(any(grepl("classical Theil-Sen", res$notes, fixed = TRUE)))
})

test_that("nm_trend bootstrap does not clobber the caller's RNG state", {
  set.seed(42)
  before <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  res <- nm_trend(.nm_trend_df("nm_trend_ar1.csv"), value_col = "ar1", n_bootstrap = 25)
  expect_true(res$ar_autocorrelated)
  after <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  expect_identical(after, before)
})
