# World-Model Benchmark and Interaction-Sweep Harness
#
# Ported from Python normet world_model/benchmarks.py. Compares fixed-coordinate
# baselines against nm_fit_world_model() across synthetic benchmark families
# F1-F6 and sweeps the F6_interaction_dial additive-to-multiplicative coupling
# parameter interaction_lambda.
#
# Provides:
#   nm_benchmark_world_models     - compare baselines vs separable_wm on F1-F6
#   nm_benchmark_interaction_sweep - sweep interaction_lambda on F6_interaction_dial


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

.NM_WM_BENCH_METHOD_CFG <- list(
  raw_linear = list(
    backend = "separable",
    met_head = "linear",
    fixed_gamma = 1.0,
    learn_mixing = FALSE
  ),
  log1p_linear = list(
    backend = "separable",
    met_head = "linear",
    fixed_gamma = 0.0,
    learn_mixing = FALSE
  ),
  raw_gam = list(
    backend = "separable",
    met_head = "gam",
    fixed_gamma = 1.0,
    learn_mixing = FALSE
  ),
  log1p_gam = list(
    backend = "separable",
    met_head = "gam",
    fixed_gamma = 0.0,
    learn_mixing = FALSE
  ),
  separable_wm = list(
    backend = "separable",
    met_head = "gam",
    coordinate_order = "auto"
  ),
  torch_wm = list(
    backend = "torch",
    met_head = "gam"
  )
)


#' Build a World Model Configuration for a Named Benchmark Method
#' @noRd
.nm_wm_bench_config <- function(method, seed) {
  m <- as.character(method)[1L]
  if (!m %in% names(.NM_WM_BENCH_METHOD_CFG)) {
    stop(sprintf(
      "Unknown method '%s'; expected one of: %s.",
      m,
      paste(names(.NM_WM_BENCH_METHOD_CFG), collapse = ", ")
    ), call. = FALSE)
  }
  cfg_args <- c(.NM_WM_BENCH_METHOD_CFG[[m]], list(seed = as.integer(seed)[1L]))
  do.call(nm_world_model_config, cfg_args)
}


#' Evaluate a Single Method on a Synthetic Benchmark
#' @noRd
.nm_wm_eval_one_bench <- function(bm,
                                  method,
                                  n_samples,
                                  seed,
                                  normalise_method = "auto") {
  m <- as.character(method)[1L]
  seed_i <- as.integer(seed)[1L]
  ns_i <- as.integer(n_samples)[1L]

  cfg <- .nm_wm_bench_config(m, seed = seed_i)
  targets <- if (identical(bm$family, "F3_titration") && m %in% c("separable_wm", "torch_wm")) {
    c("O3", "NO2")
  } else {
    bm$target
  }

  wm <- nm_fit_world_model(
    bm$df,
    target_cols = targets,
    met_cols = bm$met_covariates,
    config = cfg
  )
  norm_res <- nm_wm_normalise(
    wm,
    bm$df,
    n_samples = ns_i,
    paired = TRUE,
    seed = seed_i,
    method = normalise_method
  )
  norm_frame <- nm_to_normet_frame(norm_res, species = bm$target)
  scores <- nm_evaluate_benchmark(
    bm,
    norm_frame,
    shuffle_control = TRUE,
    seed = seed_i
  )
  sim_diag <- nm_benchmark_interaction_diagnostics(
    bm,
    n_draws = min(128L, max(32L, ns_i)),
    seed = seed_i
  )
  gain <- norm_res$separability_gain
  gammas_v <- as.numeric(wm$fit_metadata$gammas)
  gammas_fmt <- paste(sprintf("%.3f", round(gammas_v, 3L)), collapse = ", ")

  data.frame(
    family = as.character(bm$family)[1L],
    method = m,
    met_head = as.character(wm$fit_metadata$met_head %||% wm$config$met_head)[1L],
    coordinate_order = as.character(wm$fit_metadata$coordinate_order %||% "warp_then_mix")[1L],
    gammas = gammas_fmt,
    optimal_gamma = as.numeric(gammas_v[1L]),
    nrmse_pct = as.numeric(scores$nrmse_pct),
    bias_pct = as.numeric(scores$bias_pct),
    event_recovery_pct = as.numeric(scores$event_recovery_pct),
    absorption_pct = as.numeric(scores$absorption_pct),
    wrf_linear = as.numeric(scores$wrf_linear),
    pearson_r = as.numeric(scores$pearson_r),
    cf_r2 = as.numeric(scores$cf_r2),
    factual_copy_r2 = as.numeric(scores$factual_copy_r2),
    shuffle_control_r2 = as.numeric(scores$shuffle_control_r2),
    sim_rho_raw = as.numeric(sim_diag$rho_raw),
    sim_rho_log = as.numeric(sim_diag$rho_log),
    mean_rho_lb_raw = as.numeric(gain$mean_rho_lb_raw),
    mean_rho_lb_latent = as.numeric(gain$mean_rho_lb_latent),
    rho_lb_reduction = as.numeric(gain$rho_lb_reduction),
    mean_rc_raw = as.numeric(gain$mean_rc_raw),
    mean_rc_latent = as.numeric(gain$mean_rc_latent),
    stringsAsFactors = FALSE
  )
}


#' Empty Benchmark Result Schema
#' @noRd
.nm_wm_empty_bench_df <- function(with_sweep_cols = FALSE) {
  base_df <- data.frame(
    family = character(0),
    method = character(0),
    met_head = character(0),
    coordinate_order = character(0),
    gammas = character(0),
    optimal_gamma = numeric(0),
    nrmse_pct = numeric(0),
    bias_pct = numeric(0),
    event_recovery_pct = numeric(0),
    absorption_pct = numeric(0),
    wrf_linear = numeric(0),
    pearson_r = numeric(0),
    cf_r2 = numeric(0),
    factual_copy_r2 = numeric(0),
    shuffle_control_r2 = numeric(0),
    sim_rho_raw = numeric(0),
    sim_rho_log = numeric(0),
    mean_rho_lb_raw = numeric(0),
    mean_rho_lb_latent = numeric(0),
    rho_lb_reduction = numeric(0),
    mean_rc_raw = numeric(0),
    mean_rc_latent = numeric(0),
    stringsAsFactors = FALSE
  )
  if (isTRUE(with_sweep_cols)) {
    return(cbind(
      data.frame(
        interaction_lambda = numeric(0),
        floor_clip_quantile = numeric(0),
        stringsAsFactors = FALSE
      ),
      base_df
    ))
  }
  base_df
}


# ---------------------------------------------------------------------------
# Exported API
# ---------------------------------------------------------------------------

#' Benchmark World-Model Methods Across Synthetic Families F1-F6
#'
#' Compares coordinate-fixed baselines (\code{"raw_linear"},
#' \code{"log1p_linear"}, \code{"raw_gam"}, \code{"log1p_gam"}) against
#' coordinate-discovering \code{"separable_wm"} across the synthetic benchmark
#' families produced by \code{\link{nm_make_synthetic_benchmark}}, reporting
#' ground-truth emission recovery metrics alongside simulator-level and
#' factual separability diagnostics.
#'
#' @param families Character vector of synthetic benchmark family names (or
#'   supported shorthands). Defaults to all six families \code{F1_additive}
#'   through \code{F6_interaction_dial}.
#' @param methods Character vector of world-model method identifiers to
#'   evaluate. Supported pure-R methods: \code{"raw_linear"},
#'   \code{"log1p_linear"}, \code{"raw_gam"}, \code{"log1p_gam"},
#'   \code{"separable_wm"}. Default
#'   \code{c("raw_linear", "log1p_linear", "separable_wm")}.
#' @param n_days Integer. Number of simulated days per benchmark. Default
#'   \code{45L}.
#' @param n_samples Integer. Number of Monte Carlo draws passed to
#'   \code{\link{nm_wm_normalise}} when \code{normalise_method = "mc"} (and
#'   used to size simulator interaction draws). Default \code{80L}.
#' @param noise_sd Numeric. Irreducible observation noise standard deviation.
#'   Default \code{1.2}.
#' @param seed Integer. Deterministic RNG seed. Default \code{7654321L}.
#' @param normalise_method Character. Normalisation integration mode passed to
#'   \code{\link{nm_wm_normalise}} (\code{"auto"}, \code{"exact"}, or
#'   \code{"mc"}). Default \code{"auto"}.
#'
#' @return A data frame with one row per \code{(family, method)} pair.
#' @export
nm_benchmark_world_models <- function(
    families = c(
      "F1_additive",
      "F2_multiplicative",
      "F3_titration",
      "F4_nonstationary",
      "F5_transport",
      "F6_interaction_dial"
    ),
    methods = c("raw_linear", "log1p_linear", "separable_wm"),
    n_days = 45L,
    n_samples = 80L,
    noise_sd = 1.2,
    seed = 7654321L,
    normalise_method = "auto") {
  fams <- as.character(families)
  meths <- as.character(methods)
  if (length(fams) == 0L || length(meths) == 0L) {
    return(.nm_wm_empty_bench_df(with_sweep_cols = FALSE))
  }

  n_days_i <- as.integer(n_days)[1L]
  n_samples_i <- as.integer(n_samples)[1L]
  noise_f <- as.numeric(noise_sd)[1L]
  seed_i <- as.integer(seed)[1L]

  rows <- list()
  for (fam in fams) {
    lam <- if (fam %in% c("F6_interaction_dial", "interaction_dial")) 0.6 else 0.5
    bm <- nm_make_synthetic_benchmark(
      family = fam,
      n_days = n_days_i,
      noise_sd = noise_f,
      interaction_lambda = lam,
      seed = seed_i
    )
    for (m in meths) {
      rows[[length(rows) + 1L]] <- .nm_wm_eval_one_bench(
        bm = bm,
        method = m,
        n_samples = n_samples_i,
        seed = seed_i,
        normalise_method = normalise_method
      )
    }
  }

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}


#' Sweep Interaction Coupling on the F6 Synthetic Benchmark
#'
#' Sweeps the additive-to-multiplicative coupling parameter
#' \code{interaction_lambda} on \code{"F6_interaction_dial"} (with optional
#' lower-tail floor clipping) and evaluates world-model coordinate discovery
#' and counterfactual recovery across methods.
#'
#' @param lambdas Numeric vector of \code{interaction_lambda} values between
#'   0 and 1. Default \code{c(0.0, 0.25, 0.5, 0.75, 1.0)}.
#' @param floor_clip_quantile Numeric scalar lower-tail clipping quantile
#'   between 0 and 1 (strictly less than 1). Default \code{0.0}.
#' @param n_days Integer. Number of simulated days per benchmark. Default
#'   \code{45L}.
#' @param n_samples Integer. Number of Monte Carlo draws passed to
#'   \code{\link{nm_wm_normalise}} when \code{normalise_method = "mc"} (and
#'   used to size simulator interaction draws). Default \code{80L}.
#' @param methods Character vector of world-model method identifiers to
#'   evaluate. Default
#'   \code{c("raw_linear", "log1p_linear", "separable_wm")}.
#' @param seed Integer. Deterministic RNG seed. Default \code{7654321L}.
#' @param normalise_method Character. Normalisation integration mode passed to
#'   \code{\link{nm_wm_normalise}} (\code{"auto"}, \code{"exact"}, or
#'   \code{"mc"}). Default \code{"auto"}.
#'
#' @return A data frame with leading columns \code{interaction_lambda},
#'   \code{floor_clip_quantile}, \code{family}, and \code{method}, followed by
#'   all benchmark accuracy and separability metrics.
#' @export
nm_benchmark_interaction_sweep <- function(
    lambdas = c(0.0, 0.25, 0.5, 0.75, 1.0),
    floor_clip_quantile = 0.0,
    n_days = 45L,
    n_samples = 80L,
    methods = c("raw_linear", "log1p_linear", "separable_wm"),
    seed = 7654321L,
    normalise_method = "auto") {
  lams <- as.numeric(lambdas)
  meths <- as.character(methods)
  if (length(lams) == 0L || length(meths) == 0L) {
    return(.nm_wm_empty_bench_df(with_sweep_cols = TRUE))
  }

  fcq <- as.numeric(floor_clip_quantile)[1L]
  n_days_i <- as.integer(n_days)[1L]
  n_samples_i <- as.integer(n_samples)[1L]
  seed_i <- as.integer(seed)[1L]

  rows <- list()
  for (lam in lams) {
    bm <- nm_make_synthetic_benchmark(
      family = "F6_interaction_dial",
      n_days = n_days_i,
      interaction_lambda = lam,
      floor_clip_quantile = fcq,
      noise_sd = 1.0,
      seed = seed_i
    )
    for (m in meths) {
      row_df <- .nm_wm_eval_one_bench(
        bm = bm,
        method = m,
        n_samples = n_samples_i,
        seed = seed_i,
        normalise_method = normalise_method
      )
      row_df$interaction_lambda <- lam
      row_df$floor_clip_quantile <- fcq
      rows[[length(rows) + 1L]] <- row_df
    }
  }

  out <- do.call(rbind, rows)
  lead <- c("interaction_lambda", "floor_clip_quantile", "family", "method")
  rest <- setdiff(names(out), lead)
  out <- out[, c(lead, rest), drop = FALSE]
  rownames(out) <- NULL
  out
}
