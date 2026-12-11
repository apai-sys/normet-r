# Mirrors normet-py's test_bands.py event-study tests (PR #62).

# 20 daily points before the cutoff, 10 after, with a +3 level shift and a
# little pre-period scatter well clear of the jump.
.es_frame <- function() {
  idx <- seq(as.Date("2023-01-01"), by = "day", length.out = 30)
  effect <- c(rep(0, 20), rep(3, 10))
  effect[seq(1, 20, by = 3)] <- 0.5
  data.frame(date = idx, effect = effect)
}

# The built data of the first layer of the given geom ("Line", "Point", "Ribbon").
.es_layer <- function(p, geom) {
  built <- ggplot2::ggplot_build(p)
  kinds <- vapply(p$layers, function(l) sub("^Geom", "", class(l$geom)[1]), character(1))
  i <- which(kinds == geom)[1]
  expect_false(is.na(i), info = paste("no", geom, "layer"))
  built$data[[i]]
}

.es_kinds <- function(p) vapply(p$layers, function(l) sub("^Geom", "", class(l$geom)[1]), character(1))

test_that("nm_plot_event_study splits the periods by event time", {
  p <- nm_plot_event_study(.es_frame(), "2023-01-21")
  kinds <- .es_kinds(p)
  # No band given: the two series and the two reference lines, nothing else drawn.
  expect_setequal(kinds, c("Line", "Point", "Hline", "Vline"))

  line <- .es_layer(p, "Line")
  pre <- line[line$x < 0, ]
  post <- line[line$x >= 0, ]
  expect_equal(nrow(pre), 20)
  expect_equal(nrow(post), 10)
  # Event time is a period count: pre runs -20..-1, post starts at 0.
  expect_equal(range(pre$x), c(-20, -1))
  expect_equal(range(post$x), c(0, 9))
  # The shift shows up where it was injected.
  expect_equal(post$y, rep(3, 10))
  expect_equal(head(line$y, 3), c(0.5, 0, 0))
})

test_that("nm_plot_event_study band starts at the cutoff", {
  band <- data.frame(p10 = rep(1, 10), p90 = rep(5, 10),
                     ci_lo = rep(0.5, 10), ci_hi = rep(5.5, 10))
  p <- nm_plot_event_study(list(treated = .es_frame()), "2023-01-21", band = band)
  ribbon <- .es_layer(p, "Ribbon")
  # ci_lo/ci_hi win over p10/p90 when both are present, and the band covers
  # only the post-period: x runs from event time 0 to 9.
  expect_equal(range(ribbon$x), c(0, 9))
  expect_equal(min(ribbon$ymin), 0.5)
  expect_equal(max(ribbon$ymax), 5.5)
})

test_that("nm_plot_event_study aligns a date-carrying band", {
  # A date-carrying band spans the whole window; only its post rows are drawn.
  band <- data.frame(date = .es_frame()$date, lower = 1, upper = 2)
  p <- nm_plot_event_study(.es_frame(), "2023-01-21", band = band)
  ribbon <- .es_layer(p, "Ribbon")
  expect_equal(range(ribbon$x), c(0, 9))
  expect_equal(unique(ribbon$ymin), 1)
})

test_that("nm_plot_event_study rejects bad input", {
  expect_error(nm_plot_event_study(data.frame(observed = 1), "2023-01-01"), "effect")
  expect_error(nm_plot_event_study(data.frame(effect = c(1, 2)), "2023-01-01"), "date")
  expect_error(
    nm_plot_event_study(.es_frame(), "2023-01-21", band = data.frame(low = 1)),
    "ci_lo"
  )
  expect_error(
    nm_plot_event_study(.es_frame(), "2023-01-21",
                        band = data.frame(date = as.Date("2020-01-01"), low = 1, high = 2)),
    "cover the post-period"
  )
})

test_that("nm_anomaly_scores isolation handles empty and constant inputs", {
  skip_if_not_installed("solitude")
  skip_if_not_installed("zoo")

  empty <- numeric(0)
  expect_equal(nm_anomaly_scores(empty, method = "isolation"), numeric(0))
  ev_empty <- nm_detect_events(empty, method = "isolation")
  expect_equal(nrow(ev_empty), 0L)

  for (val in c(0.3, 5.0)) {
    const <- rep(val, 50)
    sc <- nm_anomaly_scores(const, method = "isolation", seed = 1L)
    expect_length(sc, 50L)
    expect_true(all(sc == 0))
    expect_equal(nrow(nm_detect_events(const, method = "isolation", seed = 1L)), 0L)
  }
})

test_that("nm_detect_events isolation detects a spike/episode and honours k", {
  skip_if_not_installed("solitude")
  skip_if_not_installed("zoo")

  set.seed(42)
  dates <- seq(as.Date("2024-01-01"), by = "day", length.out = 60)
  s <- stats::rnorm(60, mean = 5, sd = 1)
  s[11] <- 200
  names(s) <- as.character(dates)

  sc <- nm_anomaly_scores(s, method = "isolation", seed = 7654321L)
  expect_length(sc, 60L)
  expect_gt(sc[11], 3.0)

  ev_spike <- nm_detect_events(s, method = "isolation", k = 3.0, seed = 7654321L)
  expect_gte(nrow(ev_spike), 1L)
  expect_true(any(ev_spike$start <= dates[11] & dates[11] <= ev_spike$end))

  # Single-spike sensitivity to threshold k.
  ev_hi_spike <- nm_detect_events(s, method = "isolation", k = max(sc) + 1.0, seed = 7654321L)
  expect_equal(nrow(ev_hi_spike), 0L)

  # Episode threshold sensitivity: k is applied uniformly to isolation scores.
  set.seed(7)
  ep <- stats::rnorm(250, mean = 0, sd = 1)
  ep[110:125] <- ep[110:125] + 10.0
  ev_lo <- nm_detect_events(ep, method = "isolation", k = 1.0, min_length = 2, seed = 7654321L)
  ev_mid <- nm_detect_events(ep, method = "isolation", k = 3.0, min_length = 2, seed = 7654321L)
  ev_hi <- nm_detect_events(ep, method = "isolation", k = 500.0, min_length = 2, seed = 7654321L)
  expect_gte(nrow(ev_mid), 1L)
  expect_gte(sum(ev_lo$n), sum(ev_mid$n))
  expect_gt(sum(ev_mid$n), sum(ev_hi$n))
  expect_equal(nrow(ev_hi), 0L)
})

# ---------------------------------------------------------------------------
# nm_hindsight_episode_counterfactual tests (pinned to normet-py main)
# ---------------------------------------------------------------------------

.hec_pinned_frame <- function() {
  idx <- seq(as.POSIXct("2024-04-01 00:00:00", tz = "UTC"), by = "hour", length.out = 10L)
  base <- c(10.0, 12.0, 11.0, 13.0, 14.0, 15.0, 16.0, 14.0, 12.0, 10.0)
  obs <- c(11.0, 12.5, 10.5, 13.5, 24.0, 30.0, 36.0, 28.0, 12.0, 10.0)
  data.frame(date = idx, observed = obs, factual = base, normalised = base * 0.9)
}

test_that("nm_hindsight_episode_counterfactual matches normet-py main pinned values", {
  df <- .hec_pinned_frame()
  ep_s <- df$date[5L]
  ep_e <- df$date[8L]

  # auto + zero (non-negative -> selects log1p)
  r_auto <- nm_hindsight_episode_counterfactual(
    df, ep_s, ep_e, coordinate = "auto", alternative_residual = "zero"
  )
  expect_s3_class(r_auto, "nm_hindsight_episode_result")
  expect_equal(r_auto$n_steps, 4L)
  expect_equal(r_auto$summary_metrics$coordinate, "log1p")
  expect_equal(r_auto$summary_metrics$baseline_col, "factual")
  expect_true(r_auto$summary_metrics$has_factual)
  expect_equal(r_auto$actual_mean, 29.5, tolerance = 1e-10)
  expect_equal(r_auto$counterfactual_mean, 14.75, tolerance = 1e-10)
  expect_equal(r_auto$attribution_abs, 14.75, tolerance = 1e-10)
  expect_equal(r_auto$attribution_pct, 100.0, tolerance = 1e-10)
  expect_equal(r_auto$summary_metrics$attribution_total, 59.0, tolerance = 1e-10)
  expect_equal(r_auto$summary_metrics$episode_residual_autocorr, 0.0580806778, tolerance = 1e-8)
  expect_equal(r_auto$trajectory$counterfactual, c(14.0, 15.0, 16.0, 14.0), tolerance = 1e-10)

  # raw + zero
  r_raw <- nm_hindsight_episode_counterfactual(
    df, ep_s, ep_e, coordinate = "raw", alternative_residual = "zero"
  )
  expect_equal(r_raw$summary_metrics$coordinate, "raw")
  expect_equal(r_raw$summary_metrics$episode_residual_autocorr, -0.1555427542, tolerance = 1e-8)
  expect_equal(r_raw$trajectory$counterfactual, c(14.0, 15.0, 16.0, 14.0), tolerance = 1e-10)

  # log1p + pre_mean
  r_lpm <- nm_hindsight_episode_counterfactual(
    df, ep_s, ep_e, coordinate = "log1p", alternative_residual = "pre_mean"
  )
  expect_equal(r_lpm$counterfactual_mean, 15.218640321, tolerance = 1e-8)
  expect_equal(r_lpm$attribution_abs, 14.281359679, tolerance = 1e-8)
  expect_equal(r_lpm$attribution_pct, 93.8412327102, tolerance = 1e-8)
  expect_equal(r_lpm$summary_metrics$attribution_total, 57.1254387159, tolerance = 1e-8)
  expect_equal(
    r_lpm$trajectory$counterfactual,
    c(14.4463241153, 15.4760790563, 16.5058339973, 14.4463241153),
    tolerance = 1e-8
  )

  # raw + pre_median
  r_rpm <- nm_hindsight_episode_counterfactual(
    df, ep_s, ep_e, coordinate = "raw", alternative_residual = "pre_median"
  )
  expect_equal(r_rpm$counterfactual_mean, 15.25, tolerance = 1e-10)
  expect_equal(r_rpm$attribution_abs, 14.25, tolerance = 1e-10)
  expect_equal(r_rpm$attribution_pct, 93.4426229508, tolerance = 1e-8)
  expect_equal(r_rpm$summary_metrics$attribution_total, 57.0, tolerance = 1e-10)
  expect_equal(r_rpm$trajectory$counterfactual, c(14.5, 15.5, 16.5, 14.5), tolerance = 1e-10)

  # raw + scalar alternative_residual
  r_sc <- nm_hindsight_episode_counterfactual(
    df, ep_s, ep_e, coordinate = "raw", alternative_residual = 1.5
  )
  expect_equal(r_sc$summary_metrics$alternative_residual, "custom")
  expect_equal(r_sc$counterfactual_mean, 16.25, tolerance = 1e-10)
  expect_equal(r_sc$attribution_abs, 13.25, tolerance = 1e-10)
  expect_equal(r_sc$attribution_pct, 81.5384615385, tolerance = 1e-8)
  expect_equal(r_sc$trajectory$counterfactual, c(15.5, 16.5, 17.5, 15.5), tolerance = 1e-10)

  # log1p + vector alternative_residual
  r_vec <- nm_hindsight_episode_counterfactual(
    df, ep_s, ep_e, coordinate = "log1p", alternative_residual = c(0.1, 0.2, 0.1, 0.0)
  )
  expect_equal(r_vec$counterfactual_mean, 16.4769783772, tolerance = 1e-8)
  expect_equal(r_vec$attribution_abs, 13.0230216228, tolerance = 1e-8)
  expect_equal(r_vec$attribution_pct, 79.037681088, tolerance = 1e-8)
  expect_equal(r_vec$summary_metrics$attribution_total, 52.092086491, tolerance = 1e-8)
  expect_equal(
    r_vec$trajectory$counterfactual,
    c(15.5775637711, 18.5424441306, 17.7879056073, 14.0),
    tolerance = 1e-8
  )
})

test_that("nm_hindsight_episode_counterfactual recovers synthetic +18 episode spike", {
  n <- 120L
  idx <- seq(as.POSIXct("2024-04-01 00:00:00", tz = "UTC"), by = "hour", length.out = n)
  baseline <- 30.0 + 4.0 * sin(2.0 * pi * (seq_len(n) - 1L) / 24.0)
  spike <- numeric(n)
  spike[73:96] <- 18.0
  noise <- normet:::.nm_with_local_seed(31L, function() stats::rnorm(n, mean = 0.0, sd = 0.3))
  obs <- baseline + spike + noise
  df <- data.frame(date = idx, observed = obs, factual = baseline, normalised = baseline)

  res_raw <- nm_hindsight_episode_counterfactual(
    df, idx[73L], idx[96L], coordinate = "raw", alternative_residual = "zero"
  )
  expect_equal(res_raw$n_steps, 24L)
  expect_lt(abs(res_raw$attribution_abs - 18.0), 0.5)
  expect_lt(res_raw$counterfactual_mean, res_raw$actual_mean)
  expect_equal(
    colnames(res_raw$trajectory),
    c("date", "actual", "counterfactual", "baseline", "difference", "disturbance_raw")
  )

  res_log <- nm_hindsight_episode_counterfactual(
    df, "2024-04-04 00:00:00", "2024-04-04 23:00:00",
    coordinate = "log1p", alternative_residual = "pre_mean"
  )
  expect_equal(res_log$n_steps, 24L)
  expect_lt(abs(res_log$attribution_abs - 18.0), 1.0)
})

test_that("nm_hindsight_episode_counterfactual handles auto-raw, normalised fallback, reindexing, and S3 methods", {
  df <- .hec_pinned_frame()

  # Negative value forces coordinate = "auto" to pick "raw"
  df_neg <- df
  df_neg$observed[1L] <- -2.0
  r_neg <- nm_hindsight_episode_counterfactual(df_neg, df_neg$date[5L], df_neg$date[8L])
  expect_equal(r_neg$summary_metrics$coordinate, "raw")

  # Fallback to normalised when factual is absent
  df_nofact <- df[, c("date", "observed", "normalised")]
  r_nf <- nm_hindsight_episode_counterfactual(
    df_nofact, df_nofact$date[5L], df_nofact$date[8L], coordinate = "raw"
  )
  expect_false(r_nf$summary_metrics$has_factual)
  expect_equal(r_nf$summary_metrics$baseline_col, "normalised")
  expect_equal(r_nf$trajectory$baseline, df_nofact$normalised[5:8])

  # Unsorted rows & Date column vs date-like row names
  dates <- seq(as.Date("2024-05-01"), by = "day", length.out = 6L)
  df_date_col <- data.frame(
    date = dates,
    observed = c(10, 12, 30, 32, 11, 10),
    factual = c(10, 11, 12, 13, 11, 10)
  )
  df_date_shuf <- df_date_col[c(6L, 3L, 1L, 5L, 4L, 2L), , drop = FALSE]
  r_date_col <- nm_hindsight_episode_counterfactual(
    df_date_shuf, "2024-05-03", "2024-05-04", coordinate = "raw"
  )
  expect_s3_class(r_date_col$episode_start, "Date")
  expect_equal(r_date_col$n_steps, 2L)
  expect_equal(r_date_col$attribution_abs, 18.5)

  df_d <- data.frame(
    observed = c(10, 12, 30, 32, 11, 10),
    factual = c(10, 11, 12, 13, 11, 10),
    row.names = as.character(dates)
  )
  df_d_shuf <- df_d[c(6L, 3L, 1L, 5L, 4L, 2L), , drop = FALSE]
  r_d <- nm_hindsight_episode_counterfactual(
    df_d_shuf, "2024-05-03", "2024-05-04", coordinate = "raw"
  )
  expect_s3_class(r_d$episode_start, "POSIXct")
  expect_equal(r_d$n_steps, 2L)
  expect_equal(r_d$attribution_abs, 18.5)

  # Named timestamp vector alternative_residual reindexes to episode dates
  alt_named <- stats::setNames(c(1.0, 2.0, 3.0), as.character(dates[c(1L, 3L, 4L)]))
  r_named <- nm_hindsight_episode_counterfactual(
    df_d, "2024-05-03", "2024-05-04", coordinate = "raw", alternative_residual = alt_named
  )
  expect_equal(r_named$trajectory$counterfactual, c(14.0, 16.0))

  # Dated data frame alternative_residual with partial overlap leaves missing step NA
  alt_df <- data.frame(date = dates[3L], resid = 2.0)
  r_alt_df <- nm_hindsight_episode_counterfactual(
    df_date_col, "2024-05-03", "2024-05-04", coordinate = "raw", alternative_residual = alt_df
  )
  expect_equal(r_alt_df$trajectory$counterfactual, c(14.0, NA_real_))
  expect_equal(r_alt_df$attribution_abs, 16.0)

  # No pre-episode rows -> pre_mean falls back to 0.0
  r_nopre <- nm_hindsight_episode_counterfactual(
    df_d, "2024-05-01", "2024-05-02", coordinate = "raw", alternative_residual = "pre_mean"
  )
  expect_equal(r_nopre$trajectory$counterfactual, c(10.0, 11.0))

  # print and summary S3 methods
  s3_tbl <- get(".__S3MethodsTable__.", envir = asNamespace("base"), inherits = FALSE)
  for (gen in c("print", "summary")) {
    mname <- paste0(gen, ".nm_hindsight_episode_result")
    if (!exists(mname, envir = s3_tbl, inherits = FALSE)) {
      fn <- get(mname, envir = asNamespace("normet"), inherits = FALSE)
      registerS3method(gen, "nm_hindsight_episode_result", fn, envir = asNamespace("base"))
    }
  }
  out_txt <- utils::capture.output(ret <- print(r_d))
  expect_identical(ret, r_d)
  expect_true(any(grepl("HindsightEpisodeResult", out_txt, fixed = TRUE)))
  sm <- summary(r_d)
  expect_s3_class(sm, "data.frame")
  expect_equal(nrow(sm), 1L)
  expect_equal(sm$attribution_abs, 18.5)
})

test_that("nm_hindsight_episode_counterfactual rejects invalid inputs", {
  df <- .hec_pinned_frame()
  expect_error(
    nm_hindsight_episode_counterfactual(df, df$date[5L], df$date[8L], coordinate = "sqrt"),
    "coordinate"
  )
  expect_error(
    nm_hindsight_episode_counterfactual(df[, c("observed", "factual")], df$date[5L], df$date[8L]),
    "date"
  )
  expect_error(
    nm_hindsight_episode_counterfactual(df[, c("date", "factual")], df$date[5L], df$date[8L]),
    "observed"
  )
  expect_error(
    nm_hindsight_episode_counterfactual(df[, c("date", "observed")], df$date[5L], df$date[8L]),
    "factual"
  )
  expect_error(
    nm_hindsight_episode_counterfactual(df, df$date[8L], df$date[5L]),
    "precedes"
  )
  expect_error(
    nm_hindsight_episode_counterfactual(df, "2025-01-01", "2025-01-02"),
    "No timestamps"
  )
  expect_error(
    nm_hindsight_episode_counterfactual(df, df$date[5L], df$date[8L], alternative_residual = "bogus"),
    "alternative_residual"
  )
  expect_error(
    nm_hindsight_episode_counterfactual(df, df$date[5L], df$date[8L], alternative_residual = c(1, 2)),
    "Length"
  )
})
