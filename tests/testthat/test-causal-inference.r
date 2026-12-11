library(normet)

# ---- helpers ---------------------------------------------------------------

.make_panel <- function(n_pre = 15, n_post = 5, n_donors = 3, seed = 42) {
  set.seed(seed)
  dates  <- seq(as.Date("2026-01-01"), by = "day", length.out = n_pre + n_post)
  units  <- c("Treated", paste0("Donor", seq_len(n_donors)))
  grid   <- expand.grid(date = dates, code = units, stringsAsFactors = FALSE)
  grid$poll <- rnorm(nrow(grid), mean = 10, sd = 1)
  grid
}

.make_scm_result <- function(effect_post = 2, n_pre = 20, n_post = 10) {
  dates  <- seq(as.Date("2026-01-01"), by = "day", length.out = n_pre + n_post)
  effect <- c(rnorm(n_pre, 0, 0.3), rep(effect_post, n_post))
  data.frame(date = dates, observed = 10 + effect, synthetic = 10, effect = effect)
}

# ---- nm_conformal_effect_interval ------------------------------------------

test_that("conformal interval returns correct structure", {
  res_df <- .make_scm_result(effect_post = 3)
  out <- nm_conformal_effect_interval(res_df, cutoff_date = "2026-01-21",
                                      n_perm = 200, random_state = 1)
  expect_named(out, c("att", "low", "high", "p_value", "n_post", "n_perm"))
  expect_true(is.numeric(out$att))
  expect_true(out$low <= out$att)
  expect_true(out$high >= out$att)
  expect_true(out$p_value >= 0 & out$p_value <= 1)
  expect_equal(out$n_post, 10L)
})

test_that("conformal interval detects large true effect (p < 0.1)", {
  res_df <- .make_scm_result(effect_post = 5, n_pre = 30, n_post = 10)
  out <- nm_conformal_effect_interval(res_df, cutoff_date = "2026-01-31",
                                      n_perm = 500, random_state = 7)
  expect_lt(out$p_value, 0.1)
})

test_that("conformal interval wraps list input (synthetic key)", {
  res_df  <- .make_scm_result()
  res_lst <- list(synthetic = res_df)
  out1 <- nm_conformal_effect_interval(res_df,  "2026-01-21", n_perm = 100, random_state = 1)
  out2 <- nm_conformal_effect_interval(res_lst, "2026-01-21", n_perm = 100, random_state = 1)
  expect_equal(out1$att, out2$att)
})

test_that("conformal interval errors on missing post-period", {
  res_df <- .make_scm_result(n_pre = 20, n_post = 5)
  expect_error(
    nm_conformal_effect_interval(res_df, cutoff_date = "2030-01-01"),
    "No post-period"
  )
})

test_that("conformal_effect_interval pins HAC Student-t interval and p-value consistency", {
  set.seed(2024)
  n_pre <- 60L
  n_post <- 40L
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = n_pre + n_post)
  eff <- c(stats::rnorm(n_pre, 0, 1), stats::rnorm(n_post, 0.8, 1))
  frame <- data.frame(date = dates, observed = 10 + eff, synthetic = 10, effect = eff)
  cutoff <- as.character(dates[n_pre + 1L])

  out <- nm_conformal_effect_interval(frame, cutoff_date = cutoff, ci_level = 0.95, circular = TRUE)
  post_eff <- eff[(n_pre + 1L):(n_pre + n_post)]
  se_hac <- nm_newey_west_se_mean(post_eff)$se
  t_crit <- stats::qt(0.975, df = n_post - 1L)
  p_exp <- 2 * stats::pt(abs(mean(post_eff)) / se_hac, df = n_post - 1L, lower.tail = FALSE)

  expect_equal(out$att, mean(post_eff), tolerance = 1e-12)
  expect_equal(out$low, mean(post_eff) - t_crit * se_hac, tolerance = 1e-12)
  expect_equal(out$high, mean(post_eff) + t_crit * se_hac, tolerance = 1e-12)
  expect_equal(out$p_value, p_exp, tolerance = 1e-12)
  # Interval and p-value are consistent: zero outside CI iff p < 0.05
  expect_identical(!(out$low <= 0 && 0 <= out$high), out$p_value < 0.05)

  # Width does not depend on a constant shift in the post-period effect
  frame_shifted <- frame
  frame_shifted$effect[(n_pre + 1L):(n_pre + n_post)] <- post_eff + 5.0
  out_shifted <- nm_conformal_effect_interval(frame_shifted, cutoff_date = cutoff, ci_level = 0.95)
  expect_equal(out_shifted$high - out_shifted$low, out$high - out$low, tolerance = 1e-12)
  expect_lt(out_shifted$p_value, 0.001)
})

test_that("conformal_effect_interval collapses on a noiseless step", {
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 200L)
  eff <- c(rep(0.0, 100L), rep(10.0, 100L))
  step <- data.frame(date = dates, effect = eff)
  out <- nm_conformal_effect_interval(step, cutoff_date = as.character(dates[101L]), n_perm = 200L)
  expect_equal(out$att, 10.0, tolerance = 1e-12)
  expect_equal(out$low, 10.0, tolerance = 1e-12)
  expect_equal(out$high, 10.0, tolerance = 1e-12)
  expect_equal(out$n_perm, 200L)
  expect_equal(out$p_value, 1.0 / 201.0, tolerance = 1e-12)
})

test_that("conformal_inference contiguous run selection handles bimodal p-value grids", {
  taus <- seq(-5, 5, by = 1)
  # Bimodal acceptance region: indices 2..4 (taus -4..-2) and indices 8..10 (taus 2..4)
  pvals <- c(0.01, 0.20, 0.40, 0.15, 0.01, 0.01, 0.02, 0.12, 0.50, 0.18, 0.01)

  # When att lies in the right mode, select the right mode and flag disconnected
  sel_right <- .nm_ci_select_run(taus, pvals, att = 3.0, alpha = 0.05)
  expect_false(sel_right$ci_connected)
  expect_equal(sel_right$chosen, 8:10)

  # When att lies in the left mode, select the left mode
  sel_left <- .nm_ci_select_run(taus, pvals, att = -3.0, alpha = 0.05)
  expect_false(sel_left$ci_connected)
  expect_equal(sel_left$chosen, 2:4)

  # When att lies in the gap between modes, select the nearest run by midpoint
  sel_near <- .nm_ci_select_run(taus, pvals, att = 0.5, alpha = 0.05)
  expect_false(sel_near$ci_connected)
  expect_equal(sel_near$chosen, 8:10)

  # Connected unimodal grid flags ci_connected = TRUE
  pvals_uni <- c(0.01, 0.02, 0.20, 0.60, 0.80, 0.50, 0.15, 0.02, 0.01, 0.01, 0.01)
  sel_uni <- .nm_ci_select_run(taus, pvals_uni, att = -1.0, alpha = 0.05)
  expect_true(sel_uni$ci_connected)
  expect_equal(sel_uni$chosen, 3:7)
})

test_that("nm_conformal_inference exposes ci_connected and preserves interior grid on expansion", {
  set.seed(17L)
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 50L)
  t_idx <- seq_len(50L) - 1
  base <- 20 + 2 * sin(t_idx / 8)
  df <- do.call(rbind, lapply(c("T", "D1", "D2", "D3"), function(u) {
    v <- base + stats::rnorm(50L, 0, 0.3)
    if (u == "T") v[36:50] <- v[36:50] + 4.0
    data.frame(date = dates, unit = u, value = v, stringsAsFactors = FALSE)
  }))

  # Normal call returns logical ci_connected and strictly increasing tau grid
  ci <- nm_conformal_inference(
    df, "date", "unit", "value", "T", as.character(dates[36L]),
    scm_backend = "ascm", grid_points = 9L, pointwise = FALSE
  )
  expect_true("ci_connected" %in% names(ci))
  expect_true(is.logical(ci$ci_connected) && length(ci$ci_connected) == 1L)
  expect_true(all(diff(ci$grid$tau) > 0))
  expect_gte(nrow(ci$grid), 9L)

  # Force outward expansion with pre-period spikes so initial endpoints remain
  # accepted; incremental expansion appends outer points (nrow > grid_points)
  # without discarding the interior points around att.
  set.seed(11L)
  df_exp <- do.call(rbind, lapply(c("T", "D1", "D2", "D3"), function(u) {
    v <- base + stats::rnorm(50L, 0, 0.05)
    if (u == "T") {
      v[10:14] <- v[10:14] + 15.0
      v[46:50] <- v[46:50] + 0.5
    }
    data.frame(date = dates, unit = u, value = v, stringsAsFactors = FALSE)
  }))
  ci_exp <- nm_conformal_inference(
    df_exp, "date", "unit", "value", "T", as.character(dates[46L]),
    scm_backend = "ascm", ci_level = 0.90, grid_points = 9L, pointwise = FALSE
  )
  expect_true(all(diff(ci_exp$grid$tau) > 0))
  expect_gt(nrow(ci_exp$grid), 9L)
  # Original midpoint (att) is preserved inside the expanded grid
  expect_lt(min(abs(ci_exp$grid$tau - ci_exp$att)), 1e-12)
})

# ---- nm_rmspe_ratio_test ---------------------------------------------------

.make_placebo_space <- function(treated_ratio = 3, n_donors = 5) {
  dates     <- seq(as.Date("2026-01-01"), by = "day", length.out = 30)
  cutoff    <- as.Date("2026-01-16")
  pre_mask  <- dates < cutoff
  post_mask <- !pre_mask

  make_eff <- function(ratio) {
    eff <- numeric(30)
    eff[pre_mask]  <- rnorm(sum(pre_mask),  0, 1)
    eff[post_mask] <- rnorm(sum(post_mask), 0, ratio)
    setNames(eff, as.character(dates))
  }

  treated_eff <- make_eff(treated_ratio)
  treated_df  <- data.frame(date = dates, effect = treated_eff)
  placebos <- lapply(seq_len(n_donors), function(i) {
    e <- make_eff(runif(1, 0.5, 1.5))
    data.frame(date = dates, effect = e)
  })
  names(placebos) <- paste0("Donor", seq_len(n_donors))
  list(treated = treated_df, placebos = placebos)
}

test_that("rmspe_ratio_test returns correct structure", {
  pbo <- .make_placebo_space()
  out <- nm_rmspe_ratio_test(pbo, "2026-01-16")
  expect_named(out, c("treated_ratio", "placebo_ratios", "p_value", "rank"))
  expect_true(is.numeric(out$treated_ratio))
  expect_true(is.numeric(out$p_value))
  expect_true(out$p_value >= 0 & out$p_value <= 1)
})

test_that("rmspe_ratio_test gives low p-value for clearly large treated ratio", {
  set.seed(42)
  pbo <- .make_placebo_space(treated_ratio = 10, n_donors = 20)
  out <- nm_rmspe_ratio_test(pbo, "2026-01-16")
  expect_lt(out$p_value, 0.15)
})

test_that("rmspe_ratio_test errors without treated key", {
  expect_error(nm_rmspe_ratio_test(list(placebos = list()), "2026-01-16"),
               "must contain 'treated'")
})

# ---- SCM variants ----------------------------------------------------------

test_that("nm_scm_abadie returns valid structure and sum-to-one weights", {
  grid <- .make_panel()
  out  <- nm_scm_abadie(grid, treated_unit = "Treated", cutoff_date = "2026-01-16")
  expect_named(out, c("synthetic", "weights"))
  expect_true(all(c("date", "observed", "synthetic", "effect") %in% colnames(out$synthetic)))
  expect_equal(sum(out$weights), 1, tolerance = 1e-5)
  expect_true(all(out$weights >= -1e-6))
})

test_that("nm_scm_abadie recovers a treated unit made of its donors", {
  # More donors than pre-period dates (as monthly panels have), the treated unit a
  # convex mix of three of them at levels above most: the simplex fit is exact.
  set.seed(3)
  dates <- seq(as.Date("2020-01-01"), by = "month", length.out = 30)
  donors <- sprintf("D%02d", 1:40)
  X <- sapply(seq_along(donors), function(j) 20 + j + 5 * sin(seq_along(dates) / (1 + j %% 4)) + rnorm(30))
  colnames(X) <- donors
  w_true <- setNames(rep(0, 40), donors)
  w_true[c("D38", "D39", "D40")] <- c(0.5, 0.3, 0.2)
  y <- as.numeric(X %*% w_true)
  grid <- rbind(
    data.frame(date = rep(dates, 40), code = rep(donors, each = 30), poll = as.numeric(X)),
    data.frame(date = dates, code = "T", poll = y)
  )
  out <- nm_scm_abadie(grid, treated_unit = "T", cutoff_date = dates[25])
  pre <- out$synthetic[out$synthetic$date < dates[25], ]
  expect_lt(sqrt(mean(pre$effect^2)), 0.05)
  expect_equal(unname(out$weights[c("D38", "D39", "D40")]), c(0.5, 0.3, 0.2), tolerance = 0.02)
})

test_that("nm_did_baseline returns plausible counterfactual", {
  grid <- .make_panel()
  out  <- nm_did_baseline(grid, treated_unit = "Treated", cutoff_date = "2026-01-16")
  expect_true("effect" %in% colnames(out$synthetic))
  expect_equal(sum(out$weights), 1, tolerance = 1e-5)
})

test_that("nm_scm_mcnnm returns synthetic column", {
  grid <- .make_panel()
  out  <- nm_scm_mcnnm(grid, treated_unit = "Treated", cutoff_date = "2026-01-16",
                        max_iter = 50)
  expect_true("synthetic" %in% names(out))
  expect_true("effect" %in% colnames(out$synthetic))
})

# ---- cache utilities -------------------------------------------------------

test_that("nm_cache_save and nm_cache_load roundtrip", {
  tmp  <- tempdir()
  key  <- "test_key_abc123"
  data <- list(x = 1:5, y = "hello")
  nm_cache_save(tmp, key, data)
  result <- nm_cache_load(tmp, key)
  expect_equal(result$x, data$x)
  expect_equal(result$y, data$y)
})

test_that("nm_cache_load returns NULL on miss", {
  expect_null(nm_cache_load(tempdir(), "nonexistent_key_xyz"))
})

test_that("nm_detect_backend identifies lightgbm by attribute", {
  m <- structure(list(), backend = "lightgbm")
  attr(m, "backend") <- "lightgbm"
  expect_equal(nm_detect_backend(m), "lightgbm")
})
