# Inference for Synthetic-Control Estimates
#
# Ported from Python normet causal/inference.py
# Provides:
#   nm_conformal_effect_interval - conformal prediction interval for ATT
#   nm_rmspe_ratio_test          - Abadie's RMSPE-ratio placebo test

NULL

.coerce_effect <- function(scm_result) {
  if (is.data.frame(scm_result)) {
    synth <- scm_result
  } else if (is.list(scm_result) && "synthetic" %in% names(scm_result)) {
    synth <- scm_result[["synthetic"]]
  } else {
    stop("Expected a data.frame or list with 'synthetic' key.")
  }
  if (!"effect" %in% colnames(synth)) stop("Effect column missing.")
  synth[, c("date", "effect")]
}

#' Conformal Effect Interval
#'
#' Student-t confidence interval and two-sided p-value for the average
#' post-period treatment effect using the Newey-West (1987) HAC standard
#' error of the post-period effect path.
#'
#' @param scm_result Data.frame or list. SCM output with an \code{effect}
#'        column in \code{synthetic}.
#' @param cutoff_date Character or Date. Treatment cutoff.
#' @param n_perm Integer. Maximum number of positions used for the noiseless
#'        fallback p-value bound. Default 1000.
#' @param ci_level Numeric. Confidence level. Default 0.95.
#' @param random_state Integer. Retained for backward compatibility. Default 7654321.
#' @param circular Logical. Retained for API parity with Python. Default TRUE.
#'
#' @return A list with \code{att}, \code{low}, \code{high}, \code{p_value},
#'         \code{n_post}, \code{n_perm}.
#' @export
nm_conformal_effect_interval <- function(scm_result, cutoff_date,
                                         n_perm = 1000, ci_level = 0.95,
                                         random_state = 7654321,
                                         circular = TRUE) {
  eff_df <- .coerce_effect(scm_result)
  dates <- as.Date(eff_df$date)
  eff_raw <- as.numeric(eff_df$effect)
  keep <- is.finite(eff_raw) & !is.na(dates)
  dates <- dates[keep]
  all_vals <- eff_raw[keep]
  cutoff_ts <- as.Date(cutoff_date)

  post_mask <- dates >= cutoff_ts
  n_post <- sum(post_mask)
  if (n_post == 0L) stop("No post-period observations.")
  if (length(all_vals) <= n_post) {
    stop("Need pre-period observations to build a null distribution.")
  }

  post_vals <- all_vals[post_mask]
  att <- mean(post_vals)
  n_positions <- max(1L, min(as.integer(n_perm), length(all_vals)))
  se <- nm_newey_west_se_mean(post_vals)$se
  if (n_post <= 2L || !is.finite(se)) {
    se <- if (n_post > 1L) stats::sd(post_vals) / sqrt(n_post) else 0.0
  }

  alpha <- 1.0 - as.numeric(ci_level)
  dof <- max(n_post - 1L, 1L)
  if (is.finite(se) && se > 0.0) {
    q <- stats::qt(1.0 - alpha / 2.0, df = dof) * se
    p_two_sided <- min(max(2.0 * stats::pt(abs(att) / se, df = dof, lower.tail = FALSE), 0.0), 1.0)
  } else {
    q <- 0.0
    p_two_sided <- 1.0 / (n_positions + 1.0)
  }

  list(
    att = as.numeric(att),
    low = as.numeric(att - q),
    high = as.numeric(att + q),
    p_value = as.numeric(p_two_sided),
    n_post = as.integer(n_post),
    n_perm = as.integer(n_positions)
  )
}

#' RMSPE Ratio Test
#'
#' Abadie's classical placebo significance heuristic: compare the treated
#' unit's post/pre RMSPE ratio against the placebo distribution from
#' \code{placebo_in_space}.
#'
#' @param placebo_space_out List. Output of \code{nm_placebo_in_space}.
#'        Must contain \code{treated} (data.frame with \code{effect}) and
#'        \code{placebos} (list of data.frames).
#' @param cutoff_date Character or Date. Treatment cutoff.
#'
#' @return A list with \code{treated_ratio}, \code{placebo_ratios}
#'         (named numeric), \code{p_value}, \code{rank}. \code{rank} is
#'         1-indexed from largest to smallest, with ties broken in favour
#'         of the treated unit (i.e. \code{rank = 1 + count of ratios
#'         strictly greater than treated_ratio}).
#' @export
nm_rmspe_ratio_test <- function(placebo_space_out, cutoff_date) {
  if (!"treated" %in% names(placebo_space_out)) {
    stop("`placebo_space_out` must contain 'treated'.")
  }
  cutoff_ts <- as.Date(cutoff_date)

  rmspe_ratio <- function(eff) {
    eff <- eff[is.finite(eff)]
    pre <- eff[as.Date(names(eff)) < cutoff_ts]
    post <- eff[as.Date(names(eff)) >= cutoff_ts]
    if (length(pre) == 0 || length(post) == 0) return(NA_real_)
    pre_rmspe <- sqrt(mean(pre^2))
    post_rmspe <- sqrt(mean(post^2))
    if (pre_rmspe > 0) post_rmspe / pre_rmspe else NA_real_
  }

  treated_df <- placebo_space_out[["treated"]]
  treated_eff <- stats::setNames(treated_df$effect, as.character(treated_df$date))
  treated_ratio <- rmspe_ratio(treated_eff)

  placebo_ratios <- c()
  for (nm in names(placebo_space_out[["placebos"]])) {
    p <- placebo_space_out[["placebos"]][[nm]]
    if ("effect" %in% colnames(p)) s <- p$effect
    else if (nm %in% colnames(p)) s <- p[[nm]]
    else s <- p[[1]]
    if (length(s) > 0) {
      s_named <- stats::setNames(as.numeric(s), as.character(p$date))
      r <- rmspe_ratio(s_named)
      if (is.finite(r)) placebo_ratios[nm] <- r
    }
  }

  all_ratios <- c(placebo_ratios, treated = treated_ratio)
  if (length(placebo_ratios) == 0 || all(!is.finite(placebo_ratios))) {
    return(list(treated_ratio = treated_ratio, placebo_ratios = placebo_ratios,
      p_value = NA_real_, rank = 1))
  }
  p_value <- (sum(placebo_ratios >= treated_ratio, na.rm = TRUE) + 1) /
    (sum(is.finite(placebo_ratios)) + 1)
  # Best rank among ties (matches Python's np.searchsorted-based formula):
  # rank = 1 + count of ratios strictly greater than treated_ratio.
  rank <- sum(all_ratios > treated_ratio, na.rm = TRUE) + 1

  list(treated_ratio = treated_ratio, placebo_ratios = placebo_ratios,
    p_value = p_value, rank = rank)
}

# The post-period statistic of CWZ (2021): |mean| for a location shift, or
# the L_q norm (mean(|u|^q))^(1/q) over finite residuals.
.nm_ci_stat_value <- function(v, statistic, q_norm) {
  fin <- v[is.finite(v)]
  if (length(fin) == 0L) return(NA_real_)
  if (identical(statistic, "mean")) return(abs(mean(fin)))
  (mean(abs(fin)^q_norm))^(1 / q_norm)
}

# Select a single contiguous run of accepted grid indices (p > alpha) and report
# whether the acceptance set is connected. When disconnected, prefer a run
# containing `att` (breaking ties by largest size), otherwise the run whose
# midpoint is closest to `att`.
.nm_ci_select_run <- function(taus, pvals, att, alpha) {
  accepted <- which(is.finite(pvals) & pvals > alpha)
  if (length(accepted) == 0L) {
    return(list(chosen = integer(0), ci_connected = TRUE))
  }
  breaks <- c(0L, which(diff(accepted) > 1L), length(accepted))
  runs <- lapply(seq_len(length(breaks) - 1L), function(k) {
    accepted[(breaks[k] + 1L):breaks[k + 1L]]
  })
  if (length(runs) == 1L) {
    return(list(chosen = runs[[1L]], ci_connected = TRUE))
  }
  containing <- Filter(function(r) {
    taus[r[1L]] <= att && att <= taus[r[length(r)]]
  }, runs)
  if (length(containing) > 0L) {
    lens <- vapply(containing, length, integer(1))
    chosen <- containing[[which.max(lens)]]
  } else {
    dists <- vapply(runs, function(r) {
      abs(0.5 * (taus[r[1L]] + taus[r[length(r)]]) - att)
    }, numeric(1))
    chosen <- runs[[which.min(dists)]]
  }
  list(chosen = chosen, ci_connected = FALSE)
}

#' Conformal Inference with Refitting (CWZ 2021)
#'
#' Inverts a conformal p-value into a confidence interval for the
#' post-period ATT while **refitting** the synthetic-control estimator at
#' every candidate null effect, so the weights' estimation error enters the
#' null distribution. At each \code{tau_0} the treated unit's post-period
#' outcomes are shifted by \code{-tau_0}, the estimator is refit on the
#' whole horizon (the cutoff is set beyond the last date, so there is no
#' treatment-boundary asymmetry), and the post-period residuals of that
#' fit are compared with their time permutations. Under stationary or
#' circularly exchangeable errors this gives exact finite-sample validity
#' (Chernozhukov, Wuthrich and Zhu, 2021).
#'
#' Unlike \code{\link{nm_conformal_effect_interval}}, which holds fitted
#' weights fixed, the refitting here costs one backend fit per grid point
#' and per bisection step. Every backend accepted by \code{\link{nm_run_scm}}
#' is refit through it; for \code{"sdid"} this means the backend is called
#' at each \code{tau_0} rather than reusing a fixed panel geometry, which
#' costs more fits but keeps one code path for all estimators.
#'
#' @param df A long-format panel with \code{date_col}, \code{unit_col} and
#'        \code{outcome_col}.
#' @param date_col,unit_col,outcome_col Column names in \code{df}.
#' @param treated_unit,cutoff_date The treated unit and treatment cutoff.
#' @param donors Optional donor pool.
#' @param scm_backend Estimator to refit. Default \code{"ascm"}.
#' @param null_effect The null ATT for the reported p-value. Default 0.
#' @param ci_level Confidence level in (0, 1). Default 0.95.
#' @param statistic \code{"mean"} tests \code{|mean(u_post)|};
#'        \code{"lp"} tests the L_q norm. Default \code{"mean"}.
#' @param q_norm Exponent q > 0 for \code{statistic = "lp"}. Default 1.
#' @param permutation \code{"circular"} (all T time shifts) or
#'        \code{"iid"} (random time permutations); the CWZ scheme.
#'        Default \code{"circular"}.
#' @param n_perm Number of permutations. For circular, defaults to all T
#'        shifts; for iid, 500.
#' @param grid_points Initial grid density for the inverted interval.
#'        Default 31.
#' @param pointwise Whether to compute the post-period pointwise conformal
#'        band from the full-horizon refit at \code{tau = att}. Default TRUE.
#' @param random_state Random seed for the permutation draws.
#' @param ... Further arguments passed to \code{\link{nm_run_scm}}.
#'
#' @return A list with \code{att}, \code{low}, \code{high}, \code{p_value}
#'         (for \code{null_effect}), \code{null_effect}, \code{ci_level},
#'         \code{n_pre}, \code{n_post}, \code{n_perm}, \code{permutation},
#'         \code{refit = TRUE}, \code{ci_connected} (logical: whether the
#'         accepted grid region is a single contiguous run), \code{grid}
#'         (data.frame of \code{tau} and \code{p_value}), and \code{pointwise}
#'         (a post-period data.frame with \code{date}, \code{effect},
#'         \code{lower}, \code{upper}, or NULL).
#' @references Chernozhukov, V., Wuthrich, K. and Zhu, Y. (2021).
#'   An exact and robust conformal inference method for counterfactual and
#'   synthetic controls. \emph{Journal of the American Statistical
#'   Association}, 116(536), 1847-1862.
#' @seealso \code{\link{nm_conformal_effect_interval}}.
#' @examples
#' \dontrun{
#' set.seed(1)
#' dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 80)
#' df <- expand.grid(date = dates, unit = c("T", paste0("D", 1:5)))
#' df$value <- rnorm(nrow(df)) + as.numeric(df$unit == "T") *
#'   (df$date >= as.Date("2023-02-20")) * 3
#' nm_conformal_inference(df, "date", "unit", "value", "T", "2023-02-20")
#' }
#' @export
nm_conformal_inference <- function(df, date_col, unit_col, outcome_col,
                                   treated_unit, cutoff_date, donors = NULL,
                                   scm_backend = "ascm", null_effect = 0.0,
                                   ci_level = 0.95, statistic = "mean",
                                   q_norm = 1.0, permutation = "circular",
                                   n_perm = NULL, grid_points = 31L,
                                   pointwise = TRUE, random_state = 7654321,
                                   ...) {
  stat_mode <- tolower(if (is.null(statistic)) "mean" else as.character(statistic)[1])
  if (!stat_mode %in% c("mean", "lp")) {
    stop(sprintf("statistic must be 'mean' or 'lp', got '%s'", statistic), call. = FALSE)
  }
  q_norm <- as.numeric(q_norm)
  if (is.na(q_norm) || q_norm <= 0) {
    stop(sprintf("q_norm must be positive, got %s", format(q_norm)), call. = FALSE)
  }
  perm_mode <- tolower(if (is.null(permutation)) "circular" else as.character(permutation)[1])
  if (!perm_mode %in% c("circular", "iid")) {
    stop(sprintf("permutation must be 'circular' or 'iid', got '%s'", permutation), call. = FALSE)
  }
  ci_level <- as.numeric(ci_level)
  if (!(ci_level > 0 && ci_level < 1)) {
    stop(sprintf("ci_level must be in (0, 1), got %s", format(ci_level)), call. = FALSE)
  }
  backend_eff <- tolower(if (is.null(scm_backend)) "ascm" else as.character(scm_backend)[1])

  d <- df
  dates_df <- as.Date(d[[date_col]])
  if (any(is.na(dates_df))) {
    stop(sprintf("Invalid timestamps in `%s`.", date_col), call. = FALSE)
  }
  d[[date_col]] <- dates_df
  cutoff_ts <- as.Date(cutoff_date)

  dots <- list(...)
  scm_args <- function(data, cut) {
    args <- c(list(
      df = data, date_col = date_col, unit_col = unit_col,
      outcome_col = outcome_col, treated_unit = treated_unit,
      cutoff_date = format(cut, "%Y-%m-%d"), donors = donors,
      scm_backend = backend_eff
    ), dots)
    if (is.null(args$verbose)) args$verbose <- FALSE
    do.call(nm_run_scm, args)
  }

  # 1. Unrestricted point fit to obtain the ATT and scale.
  unrest <- scm_args(d, cutoff_ts)
  if (!is.data.frame(unrest) || !"effect" %in% colnames(unrest)) {
    stop("The synthetic-control fit did not return an 'effect' column.", call. = FALSE)
  }
  eff_dates <- as.Date(unrest$date)
  ord <- order(eff_dates)
  dates_all <- eff_dates[ord]
  eff_all <- as.numeric(unrest$effect[ord])
  pre_mask <- dates_all < cutoff_ts
  post_mask <- !pre_mask
  n_pre <- sum(pre_mask)
  n_post <- sum(post_mask)
  if (n_pre < 3L || n_post < 1L) {
    stop(sprintf(
      "conformal_inference requires >=3 pre and >=1 post rows, got (%d, %d).",
      n_pre, n_post
    ), call. = FALSE)
  }
  eff_pre <- eff_all[pre_mask]
  eff_post <- eff_all[post_mask]
  att <- mean(eff_post, na.rm = TRUE)
  pre_rmse <- sqrt(mean(eff_pre^2, na.rm = TRUE))
  se_init <- .nm_newey_west_se_mean(eff_post)$se
  if (!is.finite(se_init) || se_init <= 0) {
    se_init <- stats::sd(eff_pre, na.rm = TRUE) / sqrt(max(n_post, 1L))
  }

  # The symmetric cutoff past the final timestamp: every backend estimates
  # on the whole horizon, so the null shift is not confounded with the
  # treatment boundary.
  max_dt <- max(dates_df)
  sym_cutoff <- max_dt + 2

  treated_idx <- which(as.character(d[[unit_col]]) == as.character(treated_unit) &
    dates_df >= cutoff_ts)
  y_treated_post <- as.numeric(d[[outcome_col]][treated_idx])

  refit_effect <- function(tau_0) {
    d_null <- d
    d_null[[outcome_col]][treated_idx] <- y_treated_post - as.numeric(tau_0)
    fit <- scm_args(d_null, sym_cutoff)
    if (!is.data.frame(fit) || !"effect" %in% colnames(fit)) {
      stop("The synthetic-control refit did not return an 'effect' column.", call. = FALSE)
    }
    as.numeric(fit$effect)[match(dates_all, as.Date(fit$date))]
  }

  Tt <- length(dates_all)
  post_pos <- which(post_mask)
  perm_spec <- .nm_with_local_seed(as.integer(random_state), function() {
    if (perm_mode == "circular") {
      if (is.null(n_perm) || as.integer(n_perm) >= Tt) {
        sh <- seq_len(Tt) - 1L
      } else if (as.integer(n_perm) <= 1L) {
        sh <- 0L
      } else {
        sh <- c(0L, sample.int(Tt - 1L, as.integer(n_perm) - 1L, replace = FALSE))
      }
      list(shifts = sh, n_perm_eff = length(sh), iid_perms = NULL)
    } else {
      n_p <- max(2L, if (is.null(n_perm)) 500L else as.integer(n_perm))
      perms <- c(list(seq_len(Tt)), lapply(seq_len(n_p - 1L), function(i) {
        sample.int(Tt, Tt, replace = FALSE)
      }))
      list(shifts = integer(0), n_perm_eff = n_p, iid_perms = perms)
    }
  })
  shifts <- perm_spec$shifts
  n_perm_eff <- perm_spec$n_perm_eff
  iid_perms <- perm_spec$iid_perms

  eval_null <- function(tau_0) {
    u <- refit_effect(tau_0)
    s_obs <- .nm_ci_stat_value(u[post_pos], stat_mode, q_norm)
    if (!is.finite(s_obs)) return(list(p = NA_real_, u = u))
    if (perm_mode == "circular") {
      u2 <- c(u, u)
      stats_arr <- vapply(shifts, function(sh) {
        .nm_ci_stat_value(u2[post_pos + sh], stat_mode, q_norm)
      }, numeric(1))
    } else {
      stats_arr <- vapply(iid_perms, function(p_idx) {
        .nm_ci_stat_value(u[p_idx][post_pos], stat_mode, q_norm)
      }, numeric(1))
    }
    fin <- stats_arr[is.finite(stats_arr)]
    if (length(fin) == 0L) return(list(p = NA_real_, u = u))
    list(p = mean(fin >= (s_obs - 1e-12)), u = u)
  }

  p_null <- eval_null(as.numeric(null_effect))$p

  # Invert the conformal p-value function to obtain [low, high].
  alpha <- 1 - ci_level
  scale <- max(se_init, pre_rmse / sqrt(max(n_post, 1L)),
    0.1 * max(abs(att), 1), 1e-2)
  half_span <- 4 * scale
  n_pts <- max(9L, as.integer(grid_points))
  cache <- new.env(hash = TRUE, parent = emptyenv())
  p_cached <- function(tau_val) {
    key <- sprintf("%.12f", as.numeric(tau_val))
    if (!exists(key, cache, inherits = FALSE)) {
      assign(key, eval_null(as.numeric(tau_val))$p, envir = cache)
    }
    get(key, envir = cache, inherits = FALSE)
  }

  taus <- seq(att - half_span, att + half_span, length.out = n_pts)
  pvals <- vapply(taus, p_cached, numeric(1))

  # Expand outward while an endpoint is still accepted and rejection is
  # possible at this permutation resolution, extending only the accepted
  # side(s) without discarding interior points.
  if (n_perm_eff > as.integer(ceiling(1 / max(alpha, 1e-12)))) {
    n_ext <- max(4L, n_pts %/% 2L)
    for (expand in 1:4) {
      expand_left <- is.finite(pvals[1L]) && pvals[1L] > alpha
      expand_right <- is.finite(pvals[length(pvals)]) && pvals[length(pvals)] > alpha
      if (!(expand_left || expand_right)) break
      half_span <- half_span * 2
      parts_t <- list()
      parts_p <- list()
      if (expand_left) {
        lt <- seq(att - half_span, taus[1L], length.out = n_ext + 1L)[seq_len(n_ext)]
        parts_t[[length(parts_t) + 1L]] <- lt
        parts_p[[length(parts_p) + 1L]] <- vapply(lt, p_cached, numeric(1))
      }
      parts_t[[length(parts_t) + 1L]] <- taus
      parts_p[[length(parts_p) + 1L]] <- pvals
      if (expand_right) {
        rt <- seq(taus[length(taus)], att + half_span, length.out = n_ext + 1L)[-1L]
        parts_t[[length(parts_t) + 1L]] <- rt
        parts_p[[length(parts_p) + 1L]] <- vapply(rt, p_cached, numeric(1))
      }
      taus <- unlist(parts_t, use.names = FALSE)
      pvals <- unlist(parts_p, use.names = FALSE)
    }
  }

  sel <- .nm_ci_select_run(taus, pvals, att, alpha)
  ci_connected <- sel$ci_connected
  chosen <- sel$chosen
  if (length(chosen) == 0L) {
    idx_max <- if (any(is.finite(pvals))) {
      which.max(ifelse(is.finite(pvals), pvals, -Inf))
    } else {
      min(length(taus), n_pts %/% 2L + 1L)
    }
    ci_low <- as.numeric(taus[idx_max])
    ci_high <- as.numeric(taus[idx_max])
  } else {
    lo_i <- chosen[1L]
    hi_i <- chosen[length(chosen)]
    ci_low <- as.numeric(taus[lo_i])
    ci_high <- as.numeric(taus[hi_i])

    if (lo_i > 1L) {
      a <- as.numeric(taus[lo_i - 1L])
      b <- as.numeric(taus[lo_i])
      for (it in 1:8) {
        mid <- 0.5 * (a + b)
        if (isTRUE(p_cached(mid) > alpha)) b <- mid else a <- mid
      }
      ci_low <- b
    }
    if (hi_i < length(taus)) {
      a <- as.numeric(taus[hi_i])
      b <- as.numeric(taus[hi_i + 1L])
      for (it in 1:8) {
        mid <- 0.5 * (a + b)
        if (isTRUE(p_cached(mid) > alpha)) a <- mid else b <- mid
      }
      ci_high <- a
    }
  }

  grid_df <- data.frame(tau = as.numeric(taus), p_value = as.numeric(pvals))

  pointwise_df <- NULL
  if (isTRUE(pointwise)) {
    u_att <- eval_null(att)$u
    fin_u <- abs(u_att[is.finite(u_att)])
    post_index <- dates_all[post_mask]
    if (length(fin_u) > 0L) {
      q_level <- min(1, ceiling((1 - alpha) * (length(fin_u) + 1)) / length(fin_u))
      q_pt <- as.numeric(stats::quantile(fin_u, q_level, names = FALSE, type = 7))
      lower <- eff_post - q_pt
      upper <- eff_post + q_pt
    } else {
      lower <- rep(NA_real_, length(eff_post))
      upper <- rep(NA_real_, length(eff_post))
    }
    pointwise_df <- data.frame(
      date = post_index, effect = eff_post,
      lower = as.numeric(lower), upper = as.numeric(upper)
    )
  }

  list(
    att = as.numeric(att),
    low = as.numeric(min(ci_low, ci_high)),
    high = as.numeric(max(ci_low, ci_high)),
    p_value = as.numeric(p_null),
    null_effect = as.numeric(null_effect),
    ci_level = ci_level,
    n_pre = as.integer(n_pre),
    n_post = as.integer(n_post),
    n_perm = as.integer(n_perm_eff),
    permutation = perm_mode,
    refit = TRUE,
    ci_connected = ci_connected,
    grid = grid_df,
    pointwise = pointwise_df
  )
}
