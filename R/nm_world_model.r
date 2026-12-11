# Separable Latent Atmospheric World Model
#
# Ported from Python normet world_model/latent_wm.py (pure-R backend =
# "separable", zero PyTorch dependency).
#
# Provides:
#   nm_world_model_config  - configuration object for the separable world model
#   nm_fit_world_model     - fit bijective separable coordinates & dynamics
#   nm_wm_encode           - map physical concentrations into latent space
#   nm_wm_decode           - map latent coordinates back to physical units
#   nm_wm_normalise        - exact quantile quadrature or MC de-weathering
#   nm_to_normet_frame     - standard observed/normalised/factual frame export
#   nm_wm_rollout          - trajectory What-If rollout with AR(1) & block UQ
#   nm_wm_audit            - raw vs latent counterfactual separability audit
#   nm_wm_operating_window - lead-horizon accuracy & separability profile
#   nm_wm_save / nm_wm_load - gzip-JSON persistence with pinned calendar design


# ---------------------------------------------------------------------------
# Internal helpers for nm_world_model objects
# ---------------------------------------------------------------------------

#' Validate World Model Configuration
#' @noRd
.nm_wm_validate_config <- function(cfg) {
  backend <- tolower(trimws(as.character(cfg$backend)[1L]))
  if (identical(backend, "torch")) {
    stop(
      paste0(
        "`backend = 'torch'` is not available in CRAN normet (zero PyTorch ",
        "dependency); CRAN normet ships pure-R `backend = 'separable'`."
      ),
      call. = FALSE
    )
  }
  if (!identical(backend, "separable")) {
    stop(sprintf(
      "`backend` must be 'separable', got '%s'.",
      as.character(cfg$backend)[1L]
    ), call. = FALSE)
  }
  cfg$backend <- backend

  met_head <- tolower(trimws(as.character(cfg$met_head)[1L]))
  if (!met_head %in% c("gam", "linear", "poly", "tree")) {
    stop(sprintf(
      "`met_head` must be one of 'gam', 'linear', 'poly', 'tree', got '%s'.",
      as.character(cfg$met_head)[1L]
    ), call. = FALSE)
  }
  cfg$met_head <- met_head

  coord_order <- tolower(trimws(as.character(cfg$coordinate_order)[1L]))
  if (!coord_order %in% c("auto", "warp_then_mix", "mix_then_warp")) {
    stop(sprintf(
      "`coordinate_order` must be one of 'auto', 'warp_then_mix', 'mix_then_warp', got '%s'.",
      as.character(cfg$coordinate_order)[1L]
    ), call. = FALSE)
  }
  cfg$coordinate_order <- coord_order

  bg_q <- as.numeric(cfg$bg_quantile)[1L]
  if (!is.finite(bg_q) || bg_q < 0.0 || bg_q >= 0.5) {
    stop(sprintf(
      "`bg_quantile` must lie in [0, 0.5), got %s.",
      as.character(cfg$bg_quantile)[1L]
    ), call. = FALSE)
  }
  cfg$bg_quantile <- bg_q

  cfg$n_knots <- max(2L, as.integer(cfg$n_knots)[1L])
  cfg$met_degree <- max(1L, as.integer(cfg$met_degree)[1L])
  cfg$met_interactions <- isTRUE(cfg$met_interactions)
  cfg$n_harmonics <- max(1L, as.integer(cfg$n_harmonics)[1L])
  cfg$lambda_rc <- as.numeric(cfg$lambda_rc)[1L]
  cfg$lambda_het <- as.numeric(cfg$lambda_het)[1L]
  cfg$lambda_reg <- as.numeric(cfg$lambda_reg)[1L]
  cfg$ar_persistence <- isTRUE(cfg$ar_persistence)
  cfg$carryover_min_phi <- as.numeric(cfg$carryover_min_phi)[1L]
  cfg$alphas <- as.numeric(cfg$alphas)
  if (length(cfg$alphas) == 0L || any(!is.finite(cfg$alphas))) {
    stop("`alphas` must be a non-empty vector of finite numbers.", call. = FALSE)
  }
  if (!is.null(cfg$fixed_gamma)) {
    cfg$fixed_gamma <- as.numeric(cfg$fixed_gamma)[1L]
  }
  cfg$learn_mixing <- isTRUE(cfg$learn_mixing)
  cfg$torch_epochs <- as.integer(cfg$torch_epochs)[1L]
  cfg$torch_lr <- as.numeric(cfg$torch_lr)[1L]
  cfg$torch_hidden <- as.integer(cfg$torch_hidden)[1L]
  cfg$device <- as.character(cfg$device)[1L]
  cfg$seed <- as.integer(cfg$seed)[1L]
  cfg
}


#' Require Fitted World Model
#' @noRd
.nm_wm_require_fitted <- function(model) {
  if (!inherits(model, "nm_world_model") || !isTRUE(model$is_fitted)) {
    stop("`model` must be a fitted 'nm_world_model' from nm_fit_world_model().", call. = FALSE)
  }
  invisible(TRUE)
}


#' Composite Separability Loss
#' @noRd
.nm_wm_sep_loss <- function(cfg, sep_vec, reg = 0.0) {
  cfg$lambda_rc * unname(sep_vec["rc"]) +
    cfg$lambda_het * unname(sep_vec["het"]) +
    0.10 * unname(sep_vec["fvu"]) +
    as.numeric(reg)
}


#' Filter Data Frame to Rows with All-Finite Target and Met Values
#' @noRd
.nm_wm_finite_subset <- function(df_s, species, met_cols) {
  Y_raw <- .nm_wm_numeric_matrix(df_s, species)
  valid <- rowSums(!is.finite(Y_raw)) == 0L
  if (length(met_cols) > 0L) {
    X_m <- .nm_wm_numeric_matrix(df_s, met_cols)
    valid <- valid & (rowSums(!is.finite(X_m)) == 0L)
  }
  list(
    df = df_s[valid, , drop = FALSE],
    Y = Y_raw[valid, , drop = FALSE],
    valid = valid
  )
}


#' Evaluate Pinned (or Legacy-Inferred) Calendar Basis for a Model
#' @noRd
.nm_wm_model_calendar_basis <- function(model, dates) {
  state <- if (!is.null(model$cal_basis)) {
    model$cal_basis
  } else {
    .nm_wm_legacy_calendar_basis(dates, model$n_cal, n_harmonics = model$config$n_harmonics)
  }
  .nm_wm_build_calendar_basis(dates, n_harmonics = model$config$n_harmonics, state = state)
}


#' Apply Per-Species Shifted Power Encode
#' @noRd
.nm_wm_apply_power_encode <- function(Y, gammas) {
  m_dim <- ncol(Y)
  out <- matrix(0.0, nrow = nrow(Y), ncol = m_dim)
  for (m in seq_len(m_dim)) {
    out[, m] <- .nm_wm_shifted_power(Y[, m], gammas[m])
  }
  out
}


#' Apply Per-Species Shifted Power Decode with Clamp Fraction
#' @noRd
.nm_wm_apply_power_decode <- function(Z, gammas) {
  m_dim <- ncol(Z)
  Y <- matrix(0.0, nrow = nrow(Z), ncol = m_dim)
  clamped <- 0L
  for (m in seq_len(m_dim)) {
    res <- .nm_wm_inv_shifted_power_checked(Z[, m], gammas[m])
    Y[, m] <- res$values
    clamped <- clamped + res$n_clamped
  }
  frac <- as.numeric(clamped) / as.numeric(max(length(Z), 1L))
  list(Y = Y, clamp_fraction = frac)
}


#' Subtract Background Offset (Non-Negative Excess)
#' @noRd
.nm_wm_subtract_bg <- function(Y, bg_offset) {
  if (length(bg_offset) > 0L && any(bg_offset != 0.0)) {
    pmax(sweep(Y, MARGIN = 2L, STATS = bg_offset, FUN = "-"), 0.0)
  } else {
    Y
  }
}


#' Add Background Offset
#' @noRd
.nm_wm_add_bg <- function(Y_exc, bg_offset) {
  if (length(bg_offset) > 0L && any(bg_offset != 0.0)) {
    sweep(Y_exc, MARGIN = 2L, STATS = bg_offset, FUN = "+")
  } else {
    Y_exc
  }
}


#' Encode Matrix Directly Using Fitted Model Parameters
#' @noRd
.nm_wm_encode_matrix <- function(model, Y_mat) {
  Y_exc <- .nm_wm_subtract_bg(Y_mat, model$bg_offset)
  if (identical(model$coord_order, "mix_then_warp")) {
    Z_pow <- .nm_wm_apply_power_encode(Y_exc %*% t(model$W), model$gammas)
    S <- sweep(sweep(Z_pow, MARGIN = 2L, STATS = model$z_mu, FUN = "-"),
               MARGIN = 2L, STATS = model$z_sd, FUN = "/")
  } else {
    Z_pow <- .nm_wm_apply_power_encode(Y_exc, model$gammas)
    Z_std <- sweep(sweep(Z_pow, MARGIN = 2L, STATS = model$z_mu, FUN = "-"),
                   MARGIN = 2L, STATS = model$z_sd, FUN = "/")
    S <- Z_std %*% t(model$W)
  }
  colnames(S) <- paste0("latent_", seq_len(ncol(S)) - 1L)
  S
}


#' Decode Latent Matrix Directly Using Fitted Model Parameters
#' @noRd
.nm_wm_decode_matrix <- function(model, S_mat) {
  if (identical(model$coord_order, "mix_then_warp")) {
    Z <- sweep(sweep(S_mat, MARGIN = 2L, STATS = model$z_sd, FUN = "*"),
               MARGIN = 2L, STATS = model$z_mu, FUN = "+")
    dec <- .nm_wm_apply_power_decode(Z, model$gammas)
    Y_exc <- dec$Y %*% t(model$W_inv)
    Y <- .nm_wm_add_bg(Y_exc, model$bg_offset)
    clamp_frac <- dec$clamp_fraction
  } else {
    Z_std <- S_mat %*% t(model$W_inv)
    Z <- sweep(sweep(Z_std, MARGIN = 2L, STATS = model$z_sd, FUN = "*"),
               MARGIN = 2L, STATS = model$z_mu, FUN = "+")
    dec <- .nm_wm_apply_power_decode(Z, model$gammas)
    Y <- .nm_wm_add_bg(dec$Y, model$bg_offset)
    clamp_frac <- dec$clamp_fraction
  }
  colnames(Y) <- model$species
  list(Y = Y, clamp_fraction = clamp_frac)
}


#' Build Meteorological Features for Fit or Prediction
#' @noRd
.nm_wm_build_met_features <- function(df, met_cols, cfg, fit_state = TRUE, state = NULL) {
  aug <- if (isTRUE(cfg$met_interactions) && length(met_cols) > 0L) {
    .nm_wm_augment_met_physics(df, met_cols)
  } else {
    list(df = df, cols = as.character(met_cols))
  }
  df_use <- aug$df
  cols_use <- aug$cols
  X_raw <- .nm_wm_numeric_matrix(df_use, cols_use)
  if (isTRUE(fit_state)) {
    head_des <- if (identical(cfg$met_head, "tree")) "gam" else cfg$met_head
    des <- .nm_wm_build_met_design(
      df_use,
      cols_use,
      met_head = head_des,
      degree = cfg$met_degree,
      n_knots = cfg$n_knots
    )
    return(list(X_des = des$X, X_raw = X_raw, state = des$state))
  }
  des <- .nm_wm_build_met_design(df_use, cols_use, state = state)
  list(X_des = des$X, X_raw = X_raw, state = state)
}


#' Predict Latent Calendar Baseline and Meteorological Action Components
#' @noRd
.nm_wm_predict_latent_components <- function(model, X_cal, X_met, X_met_raw = NULL) {
  m_dim <- length(model$species)
  n <- nrow(X_cal)
  if (identical(model$met_head_effective, "tree") && !is.null(model$tree_models)) {
    Z_cal <- .nm_wm_standardize_apply(X_cal, model$cal_stats$mu, model$cal_stats$sd)
    base_cal <- sweep(Z_cal %*% model$coef_cal, MARGIN = 2L, STATS = model$intercept, FUN = "+")
    if (!is.null(X_met_raw) && ncol(X_met_raw) > 0L) {
      X_clean <- X_met_raw
      X_clean[!is.finite(X_clean)] <- 0.0
      preds <- matrix(0.0, nrow = n, ncol = m_dim)
      for (j in seq_len(m_dim)) {
        preds[, j] <- as.numeric(stats::predict(model$tree_models[[j]], X_clean))
      }
      met_eff <- sweep(preds, MARGIN = 2L, STATS = model$tree_met_mean, FUN = "-")
      return(list(base = base_cal, met = met_eff))
    }
    return(list(base = base_cal, met = matrix(0.0, nrow = n, ncol = m_dim)))
  }
  X_full <- if (ncol(X_met) > 0L) cbind(X_cal, X_met) else X_cal
  X_std <- .nm_wm_standardize_apply(X_full, model$x_mu, model$x_sd)
  n_c <- model$n_cal
  base_cal <- sweep(
    X_std[, seq_len(n_c), drop = FALSE] %*% model$coef_cal,
    MARGIN = 2L,
    STATS = model$intercept,
    FUN = "+"
  )
  met_eff <- if (ncol(X_met) > 0L) {
    X_std[, seq.int(n_c + 1L, ncol(X_std)), drop = FALSE] %*% model$coef_met
  } else {
    matrix(0.0, nrow = n, ncol = m_dim)
  }
  list(base = base_cal, met = met_eff)
}


#' Resolve Per-Species Regional Background Offset
#' @noRd
.nm_wm_resolve_background_offset <- function(Y, species, X_cal, X_met, X_met_raw, cfg) {
  n <- nrow(Y)
  m_dim <- ncol(Y)
  spec <- cfg$background
  bg <- rep(0.0, m_dim)
  if (is.null(spec)) {
    return(bg)
  }
  q <- cfg$bg_quantile
  is_named_map <- (is.list(spec) || (is.atomic(spec) && !is.null(names(spec)) && length(spec) >= 1L &&
    any(names(spec) %in% species)))

  has_auto <- if (is.character(spec) && length(spec) == 1L && !is_named_map) {
    identical(spec, "auto")
  } else if (is_named_map) {
    any(vapply(spec, function(v) is.character(v) && length(v) == 1L && identical(v, "auto"), logical(1L)))
  } else {
    FALSE
  }

  proj <- if (has_auto && ncol(X_met) > 0L) {
    .nm_wm_build_fold_projector(
      X_cal,
      X_met,
      X_met_raw,
      .nm_wm_day_interleaved_folds(n, block_len = 24L, n_splits = 3L, embargo = 6L)
    )
  } else {
    NULL
  }

  g_cands <- if (!is.null(cfg$fixed_gamma)) {
    as.numeric(cfg$fixed_gamma)
  } else {
    c(0.0, 0.25, 0.5, 1.0)
  }

  for (j in seq_len(m_dim)) {
    sp <- species[j]
    sp_spec <- if (is_named_map) {
      if (sp %in% names(spec)) spec[[sp]] else 0.0
    } else {
      spec
    }
    if (is.null(sp_spec)) {
      bg[j] <- 0.0
    } else if (is.numeric(sp_spec) && length(sp_spec) == 1L) {
      val <- as.numeric(sp_spec)
      if (!is.finite(val) || val < 0.0) {
        stop(sprintf("`background` must be non-negative, got %s.", as.character(val)), call. = FALSE)
      }
      bg[j] <- val
    } else if (is.character(sp_spec) && length(sp_spec) == 1L && identical(sp_spec, "quantile")) {
      bg[j] <- max(0.0, as.numeric(stats::quantile(Y[, j], probs = q, names = FALSE, type = 7L)))
    } else if (is.character(sp_spec) && length(sp_spec) == 1L && identical(sp_spec, "auto")) {
      yj <- Y[, j]
      hi_bg <- max(0.0, as.numeric(
        stats::quantile(yj, probs = max(q, 0.15), names = FALSE, type = 7L)
      ))
      if (is.null(proj) || hi_bg <= 1e-9 || min(yj) < -1e-9) {
        next
      }
      best_l <- Inf
      best_b <- 0.0
      for (b_try in seq(from = 0.0, to = hi_bg, length.out = 7L)) {
        y_exc <- pmax(yj - b_try, 0.0)
        for (g_try in g_cands) {
          std_col <- .nm_wm_standardize_fit(matrix(.nm_wm_shifted_power(y_exc, g_try), ncol = 1L))$Z
          loss <- .nm_wm_sep_loss(cfg, .nm_wm_fast_oof_separability_proj(std_col, proj))
          if (is.finite(loss) && loss < best_l) {
            best_l <- loss
            best_b <- b_try
          }
        }
      }
      bg[j] <- best_b
    } else {
      stop(
        "`background` must be NULL, numeric, 'quantile', 'auto', or a named species mapping.",
        call. = FALSE
      )
    }
  }
  bg
}


#' Optimize Per-Species Shifted Box-Cox Exponents
#' @noRd
.nm_wm_optimize_single_gammas <- function(Y, proj, cfg, has_met) {
  m_dim <- ncol(Y)
  if (!is.null(cfg$fixed_gamma)) {
    fg <- as.numeric(cfg$fixed_gamma)
    return(vapply(seq_len(m_dim), function(j) {
      if (min(Y[, j]) >= -1e-9) fg else 1.0
    }, numeric(1L)))
  }
  gammas <- rep(1.0, m_dim)
  if (!isTRUE(has_met)) {
    return(gammas)
  }
  gamma_grid <- c(1.0, 0.75, 0.5, 0.25, 0.0)
  for (j in seq_len(m_dim)) {
    yj <- Y[, j]
    if (min(yj) < -1e-9) {
      next
    }
    loss_g <- function(g) {
      std_col <- .nm_wm_standardize_fit(matrix(.nm_wm_shifted_power(yj, g), ncol = 1L))$Z
      .nm_wm_sep_loss(cfg, .nm_wm_fast_oof_separability_proj(std_col, proj))
    }
    scores <- vapply(gamma_grid, loss_g, numeric(1L))
    best_idx <- which.min(scores)
    best_g <- gamma_grid[best_idx]
    lo_b <- max(0.0, best_g - 0.25)
    hi_b <- min(1.0, best_g + 0.25)
    if (hi_b > lo_b + 1e-6) {
      opt <- stats::optimize(f = loss_g, interval = c(lo_b, hi_b), tol = 1e-2)
      if (is.finite(opt$objective) && opt$objective < scores[best_idx] - 1e-4) {
        best_g <- as.numeric(opt$minimum)
      }
    }
    gammas[j] <- best_g
  }
  gammas
}


#' Format Normalised Result Columns
#' @noRd
.nm_wm_format_norm_df <- function(dates, species, Y_arr, mean_phys, Y_fact, q_arrays, quantiles) {
  cols <- list(date = dates)
  m_dim <- length(species)
  for (j in seq_len(m_dim)) {
    sp <- species[j]
    pref <- if (m_dim == 1L) "" else paste0(sp, "_")
    cols[[paste0(pref, "observed")]] <- as.numeric(Y_arr[, j])
    cols[[paste0(pref, "normalised")]] <- as.numeric(mean_phys[, j])
    cols[[paste0(pref, "factual")]] <- as.numeric(Y_fact[, j])
    if (!is.null(quantiles) && length(quantiles) > 0L) {
      for (q in quantiles) {
        qf <- as.numeric(q)
        q_key <- sprintf("q%03d", as.integer(round(1000.0 * qf)))
        cols[[paste0(pref, q_key)]] <- as.numeric(q_arrays[[q_key]][, j])
      }
    }
  }
  as.data.frame(cols, check.names = FALSE, stringsAsFactors = FALSE)
}


#' Mean Ignoring NaN/NA Safely
#' @noRd
.nm_wm_nanmean <- function(x) {
  vals <- as.numeric(x)
  fin <- is.finite(vals)
  if (!any(fin)) NaN else mean(vals[fin])
}


# ---------------------------------------------------------------------------
# Exported API
# ---------------------------------------------------------------------------

#' Configure a Separable Latent Atmospheric World Model
#'
#' Creates a validated configuration object for
#' \code{\link{nm_fit_world_model}} with defaults matching the separable world
#' model specification. CRAN \code{normet} ships the pure-R
#' \code{backend = "separable"} engine with zero PyTorch dependency.
#'
#' @param backend Character. Must be \code{"separable"}. Passing
#'   \code{"torch"} stops with an informative message explaining that CRAN
#'   \code{normet} ships \code{backend = "separable"}.
#' @param met_head Character. Meteorological action head: \code{"gam"}
#'   (default, truncated-power linear spline basis), \code{"linear"},
#'   \code{"poly"}, or \code{"tree"} (uses \code{lightgbm} when installed,
#'   falling back to \code{"gam"} with a warning otherwise).
#' @param n_knots Integer. Number of interior quantile knots per variable for
#'   \code{met_head = "gam"}. Default \code{6L}.
#' @param met_degree Integer. Polynomial degree for \code{met_head = "poly"}.
#'   Default \code{1L}.
#' @param met_interactions Logical. When \code{TRUE}, augment meteorological
#'   predictors with wind components, ventilation (\code{ws * blh}), and
#'   photochemical (\code{temp * ssrd}) interaction terms when available.
#'   Default \code{FALSE}.
#' @param n_harmonics Integer. Diurnal/annual harmonic order for the pinned
#'   calendar basis. Default \code{2L}.
#' @param coordinate_order Character. Multi-species coordinate composition:
#'   \code{"auto"} (default), \code{"warp_then_mix"}, or
#'   \code{"mix_then_warp"}.
#' @param lambda_rc Numeric. Weight on out-of-fold residual-confounding score
#'   in coordinate search. Default \code{1.0}.
#' @param lambda_het Numeric. Weight on heteroscedasticity excess in coordinate
#'   search. Default \code{2.0}.
#' @param lambda_reg Numeric. L2 regularisation weight on LU mixing parameters.
#'   Default \code{0.05}.
#' @param ar_persistence Logical. Estimate lag-1 AR persistence on latent
#'   training residuals for trajectory rollout carryover. Default \code{TRUE}.
#' @param carryover_min_phi Numeric. Minimum lag-1 autocorrelation required to
#'   activate pre-episode carryover during rollout. Default \code{0.15}.
#' @param alphas Numeric vector. Candidate ridge penalties for exact SVD
#'   leave-one-out cross-validation. Default \code{c(0.5, 2, 10, 50, 200)}.
#' @param fixed_gamma Optional numeric scalar. Pin the shifted Box-Cox exponent
#'   for all non-negative species instead of optimising it. Default \code{NULL}.
#' @param background Optional regional background offset specification:
#'   \code{NULL} (disabled), a non-negative numeric scalar, \code{"quantile"},
#'   \code{"auto"}, or a named vector/list per species. Default \code{NULL}.
#' @param bg_quantile Numeric in the half-open interval 0 to 0.5 used when
#'   \code{background = "quantile"} or \code{"auto"}. Default \code{0.05}.
#' @param learn_mixing Logical. Learn unit-determinant LU species mixing matrix
#'   when fitting multiple species. Default \code{TRUE}.
#' @param torch_epochs Integer. Retained for configuration parity. Default
#'   \code{250L}.
#' @param torch_lr Numeric. Retained for configuration parity. Default
#'   \code{0.02}.
#' @param torch_hidden Integer. Retained for configuration parity. Default
#'   \code{32L}.
#' @param device Character. Retained for configuration parity. Default
#'   \code{"auto"}.
#' @param seed Integer. Random seed for deterministic sampling and audits.
#'   Default \code{7654321L}.
#'
#' @return An S3 list of class \code{"nm_world_model_config"}.
#' @export
nm_world_model_config <- function(backend = "separable",
                                  met_head = "gam",
                                  n_knots = 6L,
                                  met_degree = 1L,
                                  met_interactions = FALSE,
                                  n_harmonics = 2L,
                                  coordinate_order = "auto",
                                  lambda_rc = 1.0,
                                  lambda_het = 2.0,
                                  lambda_reg = 0.05,
                                  ar_persistence = TRUE,
                                  carryover_min_phi = 0.15,
                                  alphas = c(0.5, 2.0, 10.0, 50.0, 200.0),
                                  fixed_gamma = NULL,
                                  background = NULL,
                                  bg_quantile = 0.05,
                                  learn_mixing = TRUE,
                                  torch_epochs = 250L,
                                  torch_lr = 2e-2,
                                  torch_hidden = 32L,
                                  device = "auto",
                                  seed = 7654321L) {
  cfg <- list(
    backend = backend,
    met_head = met_head,
    n_knots = n_knots,
    met_degree = met_degree,
    met_interactions = met_interactions,
    n_harmonics = n_harmonics,
    coordinate_order = coordinate_order,
    lambda_rc = lambda_rc,
    lambda_het = lambda_het,
    lambda_reg = lambda_reg,
    ar_persistence = ar_persistence,
    carryover_min_phi = carryover_min_phi,
    alphas = alphas,
    fixed_gamma = fixed_gamma,
    background = background,
    bg_quantile = bg_quantile,
    learn_mixing = learn_mixing,
    torch_epochs = torch_epochs,
    torch_lr = torch_lr,
    torch_hidden = torch_hidden,
    device = device,
    seed = seed
  )
  cfg <- .nm_wm_validate_config(cfg)
  structure(cfg, class = "nm_world_model_config")
}


#' Fit a Separable Latent Atmospheric World Model
#'
#' Discovers bijective shifted Box-Cox and (for multi-species fits) LU-mixed
#' latent coordinates that minimise out-of-fold meteorological residual
#' confounding and heteroscedasticity, then fits additive calendar-baseline
#' plus meteorological-action dynamics in latent space.
#'
#' @param df Data frame with a \code{"date"} timestamp column, target species
#'   columns, and meteorological covariate columns.
#' @param target_cols Character vector of one or more target species column
#'   names.
#' @param met_cols Character vector of meteorological predictor column names
#'   (may be empty).
#' @param config Optional \code{nm_world_model_config} object (or named list).
#'   Defaults to \code{\link{nm_world_model_config}()}.
#' @param ... Optional configuration overrides forwarded to
#'   \code{\link{nm_world_model_config}}.
#'
#' @return A fitted S3 object of class \code{"nm_world_model"}.
#' @export
nm_fit_world_model <- function(df,
                               target_cols,
                               met_cols,
                               config = NULL,
                               ...) {
  dots <- list(...)
  base_cfg <- if (is.null(config)) {
    nm_world_model_config()
  } else if (inherits(config, "nm_world_model_config")) {
    unclass(config)
  } else if (is.list(config)) {
    defaults <- unclass(nm_world_model_config())
    unknown_c <- setdiff(names(config), names(defaults))
    if (length(unknown_c) > 0L) {
      stop(sprintf(
        "Unknown world model config field(s): %s.",
        paste(sort(unknown_c), collapse = ", ")
      ), call. = FALSE)
    }
    utils::modifyList(defaults, config, keep.null = TRUE)
  } else {
    stop("`config` must be NULL, an 'nm_world_model_config', or a named list.", call. = FALSE)
  }
  if (length(dots) > 0L) {
    unknown_d <- setdiff(names(dots), names(base_cfg))
    if (length(unknown_d) > 0L) {
      stop(sprintf(
        "Unknown world model config override(s): %s.",
        paste(sort(unknown_d), collapse = ", ")
      ), call. = FALSE)
    }
    base_cfg <- utils::modifyList(base_cfg, dots, keep.null = TRUE)
  }
  cfg <- structure(.nm_wm_validate_config(base_cfg), class = "nm_world_model_config")

  df_s <- .nm_wm_ensure_datetime_frame(df)
  tcols <- as.character(target_cols)
  mcols <- as.character(met_cols)
  if (length(tcols) == 0L || anyNA(tcols) || any(!nzchar(tcols))) {
    stop("`target_cols` must be a non-empty character vector.", call. = FALSE)
  }
  req_cols <- unique(c(tcols, mcols))
  missing_cols <- setdiff(req_cols, names(df_s))
  if (length(missing_cols) > 0L) {
    stop(sprintf(
      "Column(s) not found in data frame: %s.",
      paste(missing_cols, collapse = ", ")
    ), call. = FALSE)
  }

  sub <- .nm_wm_finite_subset(df_s, tcols, mcols)
  df_tr <- sub$df
  Y <- sub$Y
  n <- nrow(Y)
  m_dim <- ncol(Y)
  if (n < 15L) {
    stop(sprintf(
      "Need at least 15 finite rows to fit nm_world_model, got %d.",
      n
    ), call. = FALSE)
  }

  dates_tr <- df_tr$date
  cal_basis <- .nm_wm_calendar_basis_state(dates_tr, n_harmonics = cfg$n_harmonics)
  X_cal <- .nm_wm_build_calendar_basis(dates_tr, state = cal_basis)
  met_feat <- .nm_wm_build_met_features(df_tr, mcols, cfg, fit_state = TRUE)
  X_met <- met_feat$X_des
  X_met_raw <- met_feat$X_raw
  met_design_state <- met_feat$state
  n_cal <- ncol(X_cal)

  bg_offset <- .nm_wm_resolve_background_offset(Y, tcols, X_cal, X_met, X_met_raw, cfg)
  Y_exc <- .nm_wm_subtract_bg(Y, bg_offset)

  folds <- .nm_wm_day_interleaved_folds(n, block_len = 24L, n_splits = 3L, embargo = 6L)
  proj <- .nm_wm_build_fold_projector(X_cal, X_met, X_met_raw, folds)
  has_met <- ncol(X_met) > 0L
  order_cfg <- cfg$coordinate_order
  best_loss <- Inf
  best_state <- NULL

  if (order_cfg %in% c("auto", "warp_then_mix") || m_dim == 1L || !isTRUE(cfg$learn_mixing)) {
    gammas_w <- .nm_wm_optimize_single_gammas(Y_exc, proj, cfg, has_met = has_met)
    Z_pow_w <- .nm_wm_apply_power_encode(Y_exc, gammas_w)
    std_w <- .nm_wm_standardize_fit(Z_pow_w)
    Zn_w <- std_w$Z
    z_mu_w <- std_w$mu
    z_sd_w <- std_w$sd

    if (m_dim >= 2L && isTRUE(cfg$learn_mixing) && has_met) {
      loss_wtm_fn <- function(theta) {
        t_c <- pmin(pmax(as.numeric(theta), -3.0), 3.0)
        W_try <- .nm_wm_lu_matrix(t_c, m_dim)
        .nm_wm_sep_loss(
          cfg,
          .nm_wm_fast_oof_separability_proj(Zn_w %*% t(W_try), proj),
          reg = cfg$lambda_reg * sum(t_c^2)
        )
      }
      theta0 <- rep(0.0, m_dim * (m_dim - 1L))
      l0 <- loss_wtm_fn(theta0)
      opt_res <- tryCatch(
        stats::optim(
          par = theta0,
          fn = loss_wtm_fn,
          method = "Nelder-Mead",
          control = list(maxit = 40L * m_dim, reltol = 1e-4)
        ),
        error = function(e) list(par = theta0, value = l0)
      )
      if (is.finite(opt_res$value) && opt_res$value < l0) {
        W_w <- .nm_wm_lu_matrix(pmin(pmax(opt_res$par, -3.0), 3.0), m_dim)
        loss_wtm <- as.numeric(opt_res$value)
      } else {
        W_w <- .nm_wm_lu_matrix(theta0, m_dim)
        loss_wtm <- l0
      }
    } else {
      W_w <- diag(1.0, nrow = m_dim, ncol = m_dim)
      loss_wtm <- .nm_wm_sep_loss(cfg, .nm_wm_fast_oof_separability_proj(Zn_w, proj))
    }
    best_loss <- loss_wtm
    best_state <- list(
      coord_order = "warp_then_mix",
      gammas = gammas_w,
      z_mu = z_mu_w,
      z_sd = z_sd_w,
      W = W_w
    )
  }

  if (order_cfg %in% c("auto", "mix_then_warp") &&
      m_dim >= 2L &&
      isTRUE(cfg$learn_mixing) &&
      is.null(cfg$fixed_gamma) &&
      has_met &&
      min(Y_exc) >= -1e-9) {
    n_params <- m_dim * (m_dim - 1L)
    Y_pos <- pmax(Y_exc, 0.0)
    eval_mtw <- function(theta) {
      t_pos <- pmin(pmax(as.numeric(theta), 0.0), 2.5)
      W_try <- .nm_wm_lu_matrix(t_pos, m_dim)
      C_mat <- Y_pos %*% t(W_try)
      Z_m <- matrix(0.0, nrow = n, ncol = m_dim)
      for (j in seq_len(m_dim)) {
        best_lj <- Inf
        best_col <- C_mat[, j]
        for (gc in c(1.0, 0.5, 0.0)) {
          col_p <- .nm_wm_shifted_power(C_mat[, j], gc)
          std_col <- .nm_wm_standardize_fit(matrix(col_p, ncol = 1L))$Z
          lj <- .nm_wm_sep_loss(cfg, .nm_wm_fast_oof_separability_proj(std_col, proj))
          if (is.finite(lj) && lj < best_lj) {
            best_lj <- lj
            best_col <- col_p
          }
        }
        Z_m[, j] <- best_col
      }
      loss_v <- .nm_wm_sep_loss(
        cfg,
        .nm_wm_fast_oof_separability_proj(.nm_wm_standardize_fit(Z_m)$Z, proj),
        reg = cfg$lambda_reg * sum(t_pos^2)
      )
      list(loss = as.numeric(loss_v), W = W_try)
    }

    z_eval <- eval_mtw(rep(0.0, n_params))
    opt_m <- tryCatch(
      stats::optim(
        par = rep(0.25, n_params),
        fn = function(th) eval_mtw(th)$loss,
        method = "Nelder-Mead",
        control = list(maxit = 30L * m_dim, reltol = 1e-4)
      ),
      error = function(e) list(par = rep(0.0, n_params), value = z_eval$loss)
    )
    opt_eval <- eval_mtw(opt_m$par)
    if (is.finite(opt_eval$loss) && opt_eval$loss < z_eval$loss) {
      loss_mtw <- opt_eval$loss
      W_m <- opt_eval$W
    } else {
      loss_mtw <- z_eval$loss
      W_m <- z_eval$W
    }
    if (identical(order_cfg, "mix_then_warp") || loss_mtw < best_loss - 1e-4) {
      C_best <- Y_pos %*% t(W_m)
      g_ref <- .nm_wm_optimize_single_gammas(C_best, proj, cfg, has_met = has_met)
      std_m <- .nm_wm_standardize_fit(.nm_wm_apply_power_encode(C_best, g_ref))
      best_state <- list(
        coord_order = "mix_then_warp",
        gammas = g_ref,
        z_mu = std_m$mu,
        z_sd = std_m$sd,
        W = W_m
      )
      best_loss <- loss_mtw
    }
  }

  coord_order <- best_state$coord_order
  gammas <- best_state$gammas
  z_mu <- best_state$z_mu
  z_sd <- best_state$z_sd
  W_f <- best_state$W

  cond_w <- .nm_wm_matrix_cond(W_f)
  if (!is.finite(cond_w) || cond_w > 1e6) {
    warning(sprintf(
      "World-model mixing matrix W is ill-conditioned (cond = %.3g); falling back to identity.",
      cond_w
    ), call. = FALSE)
    W_f <- diag(1.0, nrow = m_dim, ncol = m_dim)
    cond_w <- 1.0
  }
  W_inv <- solve(W_f)

  if (identical(coord_order, "mix_then_warp")) {
    S <- sweep(
      sweep(.nm_wm_apply_power_encode(Y_exc %*% t(W_f), gammas), MARGIN = 2L, STATS = z_mu, FUN = "-"),
      MARGIN = 2L,
      STATS = z_sd,
      FUN = "/"
    )
  } else {
    S <- sweep(
      sweep(.nm_wm_apply_power_encode(Y_exc, gammas), MARGIN = 2L, STATS = z_mu, FUN = "-"),
      MARGIN = 2L,
      STATS = z_sd,
      FUN = "/"
    ) %*% t(W_f)
  }

  met_head_effective <- cfg$met_head
  cal_stats <- list(mu = numeric(0), sd = numeric(0))
  tree_models <- NULL
  tree_met_mean <- rep(0.0, m_dim)
  coef_cal <- matrix(0.0, nrow = n_cal, ncol = m_dim)
  coef_met <- matrix(0.0, nrow = ncol(X_met), ncol = m_dim)
  intercept <- rep(0.0, m_dim)
  x_mu <- numeric(0)
  x_sd <- numeric(0)

  fit_ridge_path <- function() {
    X_full <- if (ncol(X_met) > 0L) cbind(X_cal, X_met) else X_cal
    rf <- .nm_wm_ridge_cv_fit(X_full, S, alphas = cfg$alphas)
    c_cal <- rf$coef[seq_len(n_cal), , drop = FALSE]
    c_met <- if (ncol(X_met) > 0L) {
      rf$coef[seq.int(n_cal + 1L, nrow(rf$coef)), , drop = FALSE]
    } else {
      matrix(0.0, nrow = 0L, ncol = m_dim)
    }
    list(
      coef_cal = c_cal,
      coef_met = c_met,
      intercept = rf$intercept,
      x_mu = rf$mu,
      x_sd = rf$sd
    )
  }

  if (identical(cfg$met_head, "tree")) {
    tr_res <- .nm_wm_fit_tree_head(S, X_cal, X_met_raw, seed = cfg$seed)
    if (isTRUE(tr_res$ok)) {
      cal_stats <- tr_res$cal_stats
      coef_cal <- tr_res$coef_cal
      intercept <- tr_res$intercept
      tree_models <- tr_res$tree_models
      tree_met_mean <- tr_res$tree_met_mean
    } else {
      met_head_effective <- "gam"
      rp <- fit_ridge_path()
      coef_cal <- rp$coef_cal
      coef_met <- rp$coef_met
      intercept <- rp$intercept
      x_mu <- rp$x_mu
      x_sd <- rp$x_sd
    }
  } else {
    rp <- fit_ridge_path()
    coef_cal <- rp$coef_cal
    coef_met <- rp$coef_met
    intercept <- rp$intercept
    x_mu <- rp$x_mu
    x_sd <- rp$x_sd
  }

  model <- structure(
    list(
      config = cfg,
      species = tcols,
      met_cols = mcols,
      coord_order = coord_order,
      met_head_effective = met_head_effective,
      n_cal = as.integer(n_cal),
      cal_basis = cal_basis,
      met_design_state = met_design_state,
      bg_offset = as.numeric(bg_offset),
      gammas = as.numeric(gammas),
      z_mu = as.numeric(z_mu),
      z_sd = as.numeric(z_sd),
      W = W_f,
      W_inv = W_inv,
      w_cond = as.numeric(cond_w),
      coef_cal = coef_cal,
      coef_met = coef_met,
      intercept = as.numeric(intercept),
      x_mu = as.numeric(x_mu),
      x_sd = as.numeric(x_sd),
      cal_stats = cal_stats,
      tree_models = tree_models,
      tree_met_mean = as.numeric(tree_met_mean),
      phi = rep(0.0, m_dim),
      train_resid_centered = matrix(0.0, nrow = n, ncol = m_dim),
      fit_metadata = list(),
      is_fitted = TRUE
    ),
    class = "nm_world_model"
  )

  comp_tr <- .nm_wm_predict_latent_components(model, X_cal, X_met, X_met_raw)
  base_tr <- comp_tr$base
  met_tr <- comp_tr$met
  R_tr <- .nm_wm_encode_matrix(model, Y) - (base_tr + met_tr)
  model$train_resid_centered <- sweep(R_tr, MARGIN = 2L, STATS = colMeans(R_tr), FUN = "-")

  phis <- rep(0.0, m_dim)
  if (isTRUE(cfg$ar_persistence) && n >= 16L) {
    for (j in seq_len(m_dim)) {
      a <- R_tr[seq_len(n - 1L), j]
      b <- R_tr[seq.int(2L, n), j]
      sd_a <- sqrt(mean((a - mean(a))^2))
      sd_b <- sqrt(mean((b - mean(b))^2))
      if (sd_a > 1e-12 && sd_b > 1e-12) {
        r_ab <- stats::cor(a, b)
        if (is.finite(r_ab)) {
          phis[j] <- min(max(r_ab, 0.0), 0.98)
        }
      }
    }
  }
  model$phi <- phis

  base_met_r2 <- 0.0
  if (ncol(X_met_raw) > 0L && n >= 10L) {
    xm <- X_met_raw
    xm[!is.finite(xm)] <- 0.0
    sst_b <- sum(sweep(base_tr, MARGIN = 2L, STATS = colMeans(base_tr), FUN = "-")^2)
    if (sst_b > 1e-12) {
      rf_bm <- .nm_wm_ridge_fit(xm, base_tr, alpha = 1.0)
      pred_bm <- .nm_wm_ridge_predict(xm, rf_bm$coef, rf_bm$intercept, rf_bm$mu, rf_bm$sd)
      base_met_r2 <- max(0.0, 1.0 - sum((base_tr - pred_bm)^2) / sst_b)
    }
  }

  model$fit_metadata <- list(
    n_train = as.integer(n),
    backend = cfg$backend,
    met_head = met_head_effective,
    coordinate_order = coord_order,
    gammas = as.numeric(gammas),
    bg_offset = as.numeric(bg_offset),
    latent_phi1 = as.numeric(phis),
    base_met_collinearity_r2 = as.numeric(base_met_r2),
    w_cond = as.numeric(cond_w)
  )
  model
}


#' Encode Physical Observations into Latent World-Model Coordinates
#'
#' Bijectively maps physical species concentrations from a data frame or numeric
#' matrix into the fitted model's separable latent coordinates.
#'
#' @param model A fitted \code{nm_world_model} from
#'   \code{\link{nm_fit_world_model}}.
#' @param df A data frame containing \code{model$species}, or a numeric matrix
#'   (or vector for single-species models) of physical observations.
#'
#' @return A numeric matrix of latent coordinates with columns
#'   \code{latent_0}, \code{latent_1}, ...
#' @export
nm_wm_encode <- function(model, df) {
  .nm_wm_require_fitted(model)
  m_dim <- length(model$species)
  if (is.data.frame(df)) {
    missing_sp <- setdiff(model$species, names(df))
    if (length(missing_sp) > 0L) {
      stop(sprintf(
        "Species column(s) not found in `df`: %s.",
        paste(missing_sp, collapse = ", ")
      ), call. = FALSE)
    }
    Y_mat <- .nm_wm_numeric_matrix(df, model$species)
  } else if (is.matrix(df)) {
    if (ncol(df) != m_dim) {
      stop(sprintf(
        "Expected %d column(s) for species (%s), got %d.",
        m_dim, paste(model$species, collapse = ", "), ncol(df)
      ), call. = FALSE)
    }
    Y_mat <- matrix(as.numeric(df), nrow = nrow(df), ncol = m_dim)
  } else {
    if (m_dim != 1L) {
      stop(sprintf(
        "Expected a data.frame or %d-column matrix for multi-species model.",
        m_dim
      ), call. = FALSE)
    }
    Y_mat <- matrix(as.numeric(df), ncol = 1L)
  }
  .nm_wm_encode_matrix(model, Y_mat)
}


#' Decode Latent Coordinates Back to Physical Concentrations
#'
#' Inversely maps separable latent coordinates back into physical species units.
#'
#' @param model A fitted \code{nm_world_model} from
#'   \code{\link{nm_fit_world_model}}.
#' @param z_lat A numeric matrix, data frame, or vector (for single-species
#'   models) of latent coordinates.
#' @param df Optional data frame (retained for API symmetry; if supplied, its
#'   row count is checked against \code{z_lat}). Default \code{NULL}.
#'
#' @return A numeric matrix of decoded physical concentrations with column
#'   names matching \code{model$species}.
#' @export
nm_wm_decode <- function(model, z_lat, df = NULL) {
  .nm_wm_require_fitted(model)
  m_dim <- length(model$species)
  if (is.data.frame(z_lat)) {
    lat_names <- paste0("latent_", seq_len(m_dim) - 1L)
    if (all(lat_names %in% names(z_lat))) {
      S_mat <- .nm_wm_numeric_matrix(z_lat, lat_names)
    } else if (ncol(z_lat) == m_dim) {
      S_mat <- as.matrix(z_lat)
      storage.mode(S_mat) <- "double"
    } else {
      stop(sprintf(
        "Expected %d latent column(s) in `z_lat`, got %d.",
        m_dim, ncol(z_lat)
      ), call. = FALSE)
    }
  } else if (is.matrix(z_lat)) {
    if (ncol(z_lat) != m_dim) {
      stop(sprintf(
        "Expected %d latent column(s) in `z_lat`, got %d.",
        m_dim, ncol(z_lat)
      ), call. = FALSE)
    }
    S_mat <- matrix(as.numeric(z_lat), nrow = nrow(z_lat), ncol = m_dim)
  } else {
    if (m_dim != 1L) {
      stop(sprintf(
        "Expected a %d-column matrix or data.frame for multi-species decode.",
        m_dim
      ), call. = FALSE)
    }
    S_mat <- matrix(as.numeric(z_lat), ncol = 1L)
  }
  if (!is.null(df) && is.data.frame(df) && nrow(df) != nrow(S_mat)) {
    stop(sprintf(
      "Row mismatch between `z_lat` (%d) and `df` (%d).",
      nrow(S_mat), nrow(df)
    ), call. = FALSE)
  }
  .nm_wm_decode_matrix(model, S_mat)$Y
}


#' Run Raw vs Latent Counterfactual Separability Audit
#'
#' Evaluates \code{\link{nm_counterfactual_separability_audit}} on factual
#' predictions in both raw concentration coordinates and learned separable
#' latent coordinates, returning the separability gain summary.
#'
#' @param model A fitted \code{nm_world_model}.
#' @param df Data frame with \code{"date"}, species, and meteorology columns.
#' @param nonlinear Logical. Include nonlinear residual-confounding check.
#'   Default \code{FALSE}.
#'
#' @return A list with \code{raw_audit}, \code{latent_audit}, and
#'   \code{separability_gain}.
#' @export
nm_wm_audit <- function(model, df, nonlinear = FALSE) {
  .nm_wm_require_fitted(model)
  df_s <- .nm_wm_ensure_datetime_frame(df)
  sub <- .nm_wm_finite_subset(df_s, model$species, model$met_cols)
  df_v <- sub$df
  Y <- sub$Y
  X_cal <- .nm_wm_model_calendar_basis(model, df_v$date)
  met_f <- .nm_wm_build_met_features(df_v, model$met_cols, model$config,
                                     fit_state = FALSE, state = model$met_design_state)
  S <- .nm_wm_encode_matrix(model, Y)
  comp <- .nm_wm_predict_latent_components(model, X_cal, met_f$X_des, met_f$X_raw)
  S_fact <- comp$base + comp$met
  Y_fact <- .nm_wm_decode_matrix(model, S_fact)$Y
  folds <- .nm_wm_day_interleaved_folds(nrow(df_v), block_len = 24L, n_splits = 3L, embargo = 6L)

  raw_sp <- list()
  lat_dim <- list()
  met_audit_names <- if (ncol(met_f$X_raw) == length(model$met_cols)) {
    model$met_cols
  } else {
    colnames(met_f$X_raw)
  }
  for (j in seq_along(model$species)) {
    sp <- model$species[j]
    raw_sp[[sp]] <- nm_counterfactual_separability_audit(
      y_obs = Y[, j],
      y_fact = Y_fact[, j],
      X_met = met_f$X_raw,
      folds = folds,
      nonlinear = isTRUE(nonlinear),
      met_names = met_audit_names,
      n_boot = 0L,
      seed = model$config$seed
    )
    lat_dim[[paste0("latent_", j - 1L)]] <- nm_counterfactual_separability_audit(
      y_obs = S[, j],
      y_fact = S_fact[, j],
      X_met = met_f$X_raw,
      folds = folds,
      nonlinear = isTRUE(nonlinear),
      met_names = met_audit_names,
      n_boot = 0L,
      seed = model$config$seed
    )
  }

  mean_key <- function(lst, key) {
    .nm_wm_nanmean(vapply(lst, function(v) as.numeric(v[[key]]), numeric(1L)))
  }
  raw_rho <- mean_key(raw_sp, "interaction_rho_lb_raw")
  lat_rho <- mean_key(lat_dim, "interaction_rho_lb_raw")

  list(
    raw_audit = raw_sp,
    latent_audit = lat_dim,
    separability_gain = list(
      mean_rho_lb_raw = raw_rho,
      mean_rho_lb_latent = lat_rho,
      rho_lb_reduction = if (is.finite(raw_rho) && is.finite(lat_rho)) raw_rho - lat_rho else NaN,
      mean_rc_raw = mean_key(raw_sp, "rc_score_linear"),
      mean_rc_latent = mean_key(lat_dim, "rc_score_linear"),
      mean_w2_raw = mean_key(raw_sp, "interaction_w2_lb_raw"),
      mean_w2_latent = mean_key(lat_dim, "interaction_w2_lb_raw")
    )
  )
}


#' Audit Predictive Accuracy and Separability Across Lead Horizons
#'
#' Evaluates multi-step AR(1)-persisted forecasts across rollout lead horizons
#' and reports RMSE, R-squared, residual confounding, interaction lower bounds,
#' and a boolean separability flag.
#'
#' @param model A fitted \code{nm_world_model}.
#' @param df Data frame with \code{"date"}, species, and meteorology columns.
#' @param horizons Integer vector of lead horizons in time steps. Default
#'   \code{c(1L, 6L, 12L, 24L, 48L, 72L)}.
#' @param max_rc Numeric. Maximum acceptable linear RC-score for
#'   \code{separable = TRUE}. Default \code{0.10}.
#' @param max_rho_lb Numeric. Maximum acceptable raw interaction lower bound
#'   for \code{separable = TRUE}. Default \code{0.15}.
#'
#' @return A data frame with one row per valid horizon.
#' @export
nm_wm_operating_window <- function(model,
                                   df,
                                   horizons = c(1L, 6L, 12L, 24L, 48L, 72L),
                                   max_rc = 0.10,
                                   max_rho_lb = 0.15) {
  .nm_wm_require_fitted(model)
  df_s <- .nm_wm_ensure_datetime_frame(df)
  sub <- .nm_wm_finite_subset(df_s, model$species, model$met_cols)
  df_v <- sub$df
  Yv <- sub$Y
  n <- nrow(df_v)
  X_cal <- .nm_wm_model_calendar_basis(model, df_v$date)
  met_f <- .nm_wm_build_met_features(df_v, model$met_cols, model$config,
                                     fit_state = FALSE, state = model$met_design_state)
  comp <- .nm_wm_predict_latent_components(model, X_cal, met_f$X_des, met_f$X_raw)
  S_fact <- comp$base + comp$met
  R_lat <- .nm_wm_encode_matrix(model, Yv) - S_fact

  met_audit_names <- if (ncol(met_f$X_raw) == length(model$met_cols)) {
    model$met_cols
  } else {
    colnames(met_f$X_raw)
  }

  rows <- list()
  for (h_raw in horizons) {
    h <- as.integer(h_raw)
    if (is.na(h) || h < 1L || h >= n - 15L) next
    idx_fut <- seq.int(h + 1L, n)
    idx_past <- seq_len(n - h)
    S_h <- S_fact[idx_fut, , drop = FALSE] +
      sweep(R_lat[idx_past, , drop = FALSE], MARGIN = 2L, STATS = model$phi^h, FUN = "*")
    yf <- .nm_wm_decode_matrix(model, S_h)$Y[, 1L]
    yo <- Yv[idx_fut, 1L]
    Xm_h <- met_f$X_raw[idx_fut, , drop = FALSE]
    mse <- mean((yo - yf)^2)
    var_y <- mean((yo - mean(yo))^2)
    if (ncol(Xm_h) > 0L) {
      audit_h <- nm_counterfactual_separability_audit(
        y_obs = yo,
        y_fact = yf,
        X_met = Xm_h,
        folds = .nm_wm_day_interleaved_folds(length(yo), block_len = 24L, n_splits = 3L, embargo = 6L),
        nonlinear = FALSE,
        met_names = met_audit_names,
        n_boot = 0L,
        seed = model$config$seed
      )
      rc <- as.numeric(audit_h$rc_score_linear)
      rho_raw <- as.numeric(audit_h$interaction_rho_lb_raw)
      rho_log <- as.numeric(audit_h$interaction_rho_lb_log)
    } else {
      rc <- 0.0
      rho_raw <- 0.0
      rho_log <- 0.0
    }
    rows[[length(rows) + 1L]] <- data.frame(
      horizon = h,
      n_obs = as.integer(length(yo)),
      rmse = sqrt(mse),
      r2 = if (var_y > 1e-12) 1.0 - mse / var_y else NaN,
      rc_score_linear = rc,
      interaction_rho_lb_raw = rho_raw,
      interaction_rho_lb_log = rho_log,
      separable = is.finite(rc) && rc <= max_rc && is.finite(rho_raw) && rho_raw <= max_rho_lb,
      stringsAsFactors = FALSE
    )
  }

  if (length(rows) == 0L) {
    return(data.frame(
      horizon = integer(0),
      n_obs = integer(0),
      rmse = numeric(0),
      r2 = numeric(0),
      rc_score_linear = numeric(0),
      interaction_rho_lb_raw = numeric(0),
      interaction_rho_lb_log = numeric(0),
      separable = logical(0),
      stringsAsFactors = FALSE
    ))
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}


#' De-Weather Species Using a Fitted Separable World Model
#'
#' Integrates out meteorological variability for all modelled species via exact
#' deterministic quantile quadrature (\code{method = "exact"}) or paired /
#' unpaired Monte Carlo resampling (\code{method = "mc"}).
#'
#' @param model A fitted \code{nm_world_model}.
#' @param df Data frame containing \code{"date"}, species, and meteorology.
#' @param n_samples Integer. Number of Monte Carlo draws when
#'   \code{method = "mc"}. Default \code{100L}.
#' @param paired Logical. Retain the observed latent residual at each timestamp
#'   when resampling weather. Default \code{TRUE}.
#' @param pool_df Optional meteorological pool data frame to integrate over.
#'   Defaults to \code{df}.
#' @param quantiles Optional numeric vector of quantiles in (0, 1) to compute
#'   (formatted as \code{q050}, \code{q500}, etc.). Default \code{NULL}.
#' @param seed Optional integer seed for Monte Carlo mode (defaults to
#'   \code{model$config$seed}). Ignored in deterministic exact mode.
#' @param method Character. \code{"auto"} (default, selects \code{"exact"} when
#'   exact quadrature applies), \code{"exact"}, or \code{"mc"}.
#' @param n_quad Integer. Number of midpoint quantile quadrature nodes for
#'   \code{method = "exact"}. Default \code{64L}.
#'
#' @return An S3 object of class \code{"nm_world_model_normalise"} containing
#'   \code{df}, \code{species}, \code{latent_audit}, \code{raw_audit},
#'   \code{separability_gain}, and \code{metadata}.
#' @export
nm_wm_normalise <- function(model,
                            df,
                            n_samples = 100L,
                            paired = TRUE,
                            pool_df = NULL,
                            quantiles = NULL,
                            seed = NULL,
                            method = "auto",
                            n_quad = 64L) {
  .nm_wm_require_fitted(model)
  method_norm <- tolower(trimws(as.character(method)[1L]))
  if (!method_norm %in% c("auto", "mc", "exact")) {
    stop(sprintf(
      "`method` must be 'auto', 'exact', or 'mc', got '%s'.",
      as.character(method)[1L]
    ), call. = FALSE)
  }

  df_s <- .nm_wm_ensure_datetime_frame(df)
  n <- nrow(df_s)
  m_dim <- length(model$species)
  pool_src <- if (is.null(pool_df)) {
    df_s
  } else if ("date" %in% names(pool_df)) {
    .nm_wm_ensure_datetime_frame(pool_df)
  } else {
    as.data.frame(pool_df, stringsAsFactors = FALSE)
  }

  Y_arr <- .nm_wm_numeric_matrix(df_s, model$species)
  fin_y <- rowSums(!is.finite(Y_arr)) == 0L
  X_cal <- .nm_wm_model_calendar_basis(model, df_s$date)
  met_f <- .nm_wm_build_met_features(df_s, model$met_cols, model$config,
                                     fit_state = FALSE, state = model$met_design_state)
  comp_fact <- .nm_wm_predict_latent_components(model, X_cal, met_f$X_des, met_f$X_raw)
  base_lat <- comp_fact$base
  met_fact <- comp_fact$met
  S_fact <- base_lat + met_fact
  Y_fact <- .nm_wm_decode_matrix(model, S_fact)$Y

  S_obs <- matrix(NA_real_, nrow = n, ncol = m_dim)
  if (any(fin_y)) {
    S_obs[fin_y, ] <- .nm_wm_encode_matrix(model, Y_arr[fin_y, , drop = FALSE])
  }

  met_pool_f <- .nm_wm_build_met_features(pool_src, model$met_cols, model$config,
                                          fit_state = FALSE, state = model$met_design_state)
  comp_pool <- .nm_wm_predict_latent_components(
    model,
    matrix(0.0, nrow = nrow(pool_src), ncol = model$n_cal),
    met_pool_f$X_des,
    met_pool_f$X_raw
  )
  met_pool <- comp_pool$met
  resid_lat <- S_obs - S_fact
  anchor_lat <- if (isTRUE(paired)) base_lat + resid_lat else base_lat

  can_exact <- (m_dim == 1L) || !identical(model$coord_order, "mix_then_warp")
  if (identical(method_norm, "auto")) {
    method_norm <- if (can_exact) "exact" else "mc"
  }

  q_vals <- if (is.null(quantiles)) numeric(0) else as.numeric(quantiles)
  q_keys <- vapply(q_vals, function(qf) sprintf("q%03d", as.integer(round(1000.0 * qf))), character(1L))
  q_arrays <- list()
  for (qk in q_keys) {
    q_arrays[[qk]] <- matrix(NA_real_, nrow = n, ncol = m_dim)
  }

  if (identical(method_norm, "exact")) {
    if (m_dim > 1L && identical(model$coord_order, "mix_then_warp")) {
      stop(
        "`method = 'exact'` requires single-species or coordinate_order = 'warp_then_mix'; use method = 'mc'.",
        call. = FALSE
      )
    }
    nq <- max(4L, as.integer(n_quad))
    ns_meta <- nq
    valid_a <- rowSums(!is.finite(anchor_lat)) == 0L
    n_valid <- sum(valid_a)
    quad_u <- (seq_len(nq) - 0.5) / as.numeric(nq)
    mean_phys <- matrix(NA_real_, nrow = n, ncol = m_dim)
    bg_vec <- if (length(model$bg_offset) == m_dim) model$bg_offset else rep(0.0, m_dim)

    if (n_valid > 0L) {
      if (identical(model$coord_order, "mix_then_warp")) {
        w_sign <- model$W_inv[1L, 1L]
        bg0 <- bg_vec[1L]
        z_a <- anchor_lat[, 1L] * model$z_sd[1L] + model$z_mu[1L]
        z_p <- met_pool[, 1L] * model$z_sd[1L]
        z_quad <- as.numeric(stats::quantile(z_p, probs = quad_u, na.rm = TRUE, names = FALSE, type = 7L))
        z_mat <- outer(z_a[valid_a], z_quad, "+")
        y_mat <- matrix(
          .nm_wm_inv_shifted_power(as.numeric(z_mat), model$gammas[1L]),
          nrow = n_valid,
          ncol = nq
        )
        mean_phys[valid_a, 1L] <- rowMeans(y_mat) * w_sign + bg0

        if (length(q_vals) > 0L) {
          z_sorted <- sort(z_p[is.finite(z_p)])
          for (qi in seq_along(q_vals)) {
            qf <- q_vals[qi]
            qk <- q_keys[qi]
            iq <- .nm_wm_interp_sorted_q(z_sorted, if (w_sign >= 0.0) qf else 1.0 - qf)
            c_lo <- .nm_wm_inv_shifted_power(z_a[valid_a] + iq$lo, model$gammas[1L])
            c_hi <- if (iq$hi == iq$lo) {
              c_lo
            } else {
              .nm_wm_inv_shifted_power(z_a[valid_a] + iq$hi, model$gammas[1L])
            }
            q_arrays[[qk]][valid_a, 1L] <- ((1.0 - iq$alpha) * c_lo + iq$alpha * c_hi) * w_sign + bg0
          }
        }
      } else {
        zn_a <- anchor_lat %*% t(model$W_inv)
        zn_p <- met_pool %*% t(model$W_inv)
        for (j in seq_len(m_dim)) {
          zn_quad_j <- as.numeric(
            stats::quantile(zn_p[, j], probs = quad_u, na.rm = TRUE, names = FALSE, type = 7L)
          )
          z_mat <- outer(zn_a[valid_a, j], zn_quad_j, "+") * model$z_sd[j] + model$z_mu[j]
          y_mat <- matrix(
            .nm_wm_inv_shifted_power(as.numeric(z_mat), model$gammas[j]),
            nrow = n_valid,
            ncol = nq
          )
          mean_phys[valid_a, j] <- rowMeans(y_mat) + bg_vec[j]
        }
        if (length(q_vals) > 0L) {
          for (j in seq_len(m_dim)) {
            zn_sorted <- sort(zn_p[is.finite(zn_p[, j]), j])
            for (qi in seq_along(q_vals)) {
              qf <- q_vals[qi]
              qk <- q_keys[qi]
              iq <- .nm_wm_interp_sorted_q(zn_sorted, qf)
              y_lo <- .nm_wm_inv_shifted_power(
                (zn_a[valid_a, j] + iq$lo) * model$z_sd[j] + model$z_mu[j],
                model$gammas[j]
              )
              y_hi <- if (iq$hi == iq$lo) {
                y_lo
              } else {
                .nm_wm_inv_shifted_power(
                  (zn_a[valid_a, j] + iq$hi) * model$z_sd[j] + model$z_mu[j],
                  model$gammas[j]
                )
              }
              q_arrays[[qk]][valid_a, j] <- (1.0 - iq$alpha) * y_lo + iq$alpha * y_hi + bg_vec[j]
            }
          }
        }
      }
    }
  } else {
    use_seed <- if (is.null(seed)) model$config$seed else as.integer(seed)
    ns <- max(2L, as.integer(n_samples))
    ns_meta <- ns
    n_pool <- nrow(pool_src)
    draws <- .nm_with_local_seed(use_seed, function() {
      arr <- array(NA_real_, dim = c(ns, n, m_dim))
      for (k in seq_len(ns)) {
        idx_p <- sample.int(n_pool, size = n, replace = TRUE)
        S_cf <- base_lat + met_pool[idx_p, , drop = FALSE]
        if (isTRUE(paired)) {
          S_k <- S_cf + resid_lat
          vk <- rowSums(!is.finite(S_k)) == 0L
          if (any(vk)) {
            arr[k, vk, ] <- .nm_wm_decode_matrix(model, S_k[vk, , drop = FALSE])$Y
          }
        } else {
          arr[k, , ] <- .nm_wm_decode_matrix(model, S_cf)$Y
        }
      }
      arr
    })
    mean_phys <- matrix(NA_real_, nrow = n, ncol = m_dim)
    for (j in seq_len(m_dim)) {
      mat_j <- matrix(draws[, , j], nrow = ns, ncol = n)
      mean_phys[, j] <- apply(mat_j, MARGIN = 2L, FUN = .nm_wm_nanmean)
      if (length(q_vals) > 0L) {
        for (qi in seq_along(q_vals)) {
          qf <- q_vals[qi]
          qk <- q_keys[qi]
          q_arrays[[qk]][, j] <- apply(mat_j, MARGIN = 2L, FUN = function(v) {
            fin <- is.finite(v)
            if (!any(fin)) NaN else as.numeric(stats::quantile(v[fin], probs = qf, names = FALSE, type = 7L))
          })
        }
      }
    }
  }

  audit_res <- nm_wm_audit(model, df_s)
  res_df <- .nm_wm_format_norm_df(df_s$date, model$species, Y_arr, mean_phys, Y_fact, q_arrays, q_vals)
  meta <- utils::modifyList(
    model$fit_metadata,
    list(n_samples = as.integer(ns_meta), paired = isTRUE(paired), method = method_norm)
  )
  structure(
    list(
      df = res_df,
      species = model$species,
      latent_audit = audit_res$latent_audit,
      raw_audit = audit_res$raw_audit,
      separability_gain = audit_res$separability_gain,
      metadata = meta
    ),
    class = "nm_world_model_normalise"
  )
}


#' Convert World-Model Normalisation Output to Standard normet Frame
#'
#' Extracts a \code{date/observed/normalised/factual} data frame (unprefixed
#' when one species is selected; prefixed \code{<species>_*} when multiple
#' species are selected) compatible with \code{\link{nm_evaluate_benchmark}}
#' and downstream analysis functions.
#'
#' @param x An \code{nm_world_model_normalise} object from
#'   \code{\link{nm_wm_normalise}}.
#' @param species Optional character vector of species to export. Defaults to
#'   all modelled species in \code{x$species}.
#'
#' @return A data frame containing \code{date} and the selected
#'   \code{observed}/\code{normalised}/\code{factual} (and optional quantile)
#'   columns.
#' @export
nm_to_normet_frame <- function(x, species = NULL) {
  if (!inherits(x, "nm_world_model_normalise")) {
    stop("`x` must be an 'nm_world_model_normalise' object from nm_wm_normalise().", call. = FALSE)
  }
  selected <- if (is.null(species)) as.character(x$species) else as.character(species)
  missing_sp <- setdiff(selected, x$species)
  if (length(missing_sp) > 0L) {
    stop(sprintf(
      "Species %s not found in modelled species (%s).",
      paste(missing_sp, collapse = ", "),
      paste(x$species, collapse = ", ")
    ), call. = FALSE)
  }
  df_in <- x$df
  all_names <- names(df_in)

  if (length(selected) == 1L) {
    sp <- selected[1L]
    if (length(x$species) == 1L && "normalised" %in% all_names) {
      q_cols <- all_names[grepl("^q[0-9]+$", all_names)]
      keep <- intersect(c("date", "observed", "normalised", "factual", q_cols), all_names)
      return(df_in[, keep, drop = FALSE])
    }
    pref <- paste0(sp, "_")
    out <- data.frame(
      date = df_in$date,
      observed = df_in[[paste0(pref, "observed")]],
      normalised = df_in[[paste0(pref, "normalised")]],
      factual = df_in[[paste0(pref, "factual")]],
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    q_pref <- paste0("^", gsub("([.|()\\^{}+$*?\\[\\]\\\\])", "\\\\\\1", pref), "q[0-9]+$")
    q_cols <- all_names[grepl(q_pref, all_names)]
    for (qc in q_cols) {
      out[[substring(qc, nchar(pref) + 1L)]] <- df_in[[qc]]
    }
    return(out)
  }

  cols <- list(date = df_in$date)
  for (sp in selected) {
    pref <- paste0(sp, "_")
    for (p in c("observed", "normalised", "factual")) {
      cname <- paste0(pref, p)
      if (cname %in% all_names) {
        cols[[cname]] <- df_in[[cname]]
      }
    }
    q_pref <- paste0("^", gsub("([.|()\\^{}+$*?\\[\\]\\\\])", "\\\\\\1", pref), "q[0-9]+$")
    q_cols <- all_names[grepl(q_pref, all_names)]
    for (qc in q_cols) {
      cols[[qc]] <- df_in[[qc]]
    }
  }
  as.data.frame(cols, check.names = FALSE, stringsAsFactors = FALSE)
}


#' Execute a Trajectory-Level What-If Counterfactual Rollout
#'
#' Simulates counterfactual concentration trajectories over \code{[start, end]}
#' under alternative weather scenarios, meteorological shifts, latent
#' disturbance scaling, pre-episode AR(1) residual carryover, precursor species
#' scaling, and optional moving-block bootstrap p10/p90 uncertainty bands.
#'
#' @param model A fitted \code{nm_world_model}.
#' @param df Data frame with \code{"date"}, species, and meteorology columns.
#' @param start Start timestamp (character, \code{Date}, or \code{POSIXct}).
#' @param end End timestamp (character, \code{Date}, or \code{POSIXct}).
#' @param weather_scenario Optional data frame supplying replacement
#'   meteorology for the rollout episode. Default \code{NULL}.
#' @param met_shifts Optional named list of shifts applied to meteorological
#'   columns: each entry may be a numeric scalar (additive shift), a 2-element
#'   list/vector \code{list("*", factor)} or \code{list("+", delta)}, or a
#'   named list \code{list(op = "*", value = factor)}. Default \code{NULL}.
#' @param disturbance_scale Numeric scalar multiplying observed episode latent
#'   disturbances (\code{1.0} preserves exact factual identity; \code{0.0}
#'   ablates episode disturbances). Default \code{1.0}.
#' @param species_scale Optional named numeric vector or list scaling target
#'   species during the episode (e.g. \code{c(NO2 = 0.65)}). Default
#'   \code{NULL}.
#' @param ar_carryover Logical. When \code{TRUE} and
#'   \code{disturbance_scale == 0}, decay the pre-episode latent residual tail
#'   via \code{phi^step} for dimensions with \code{phi >= carryover_min_phi}.
#'   Default \code{TRUE}.
#' @param n_boot Integer. Number of moving-block bootstrap draws for p10/p90
#'   bands (\code{0L} disables bootstrap bands). Default \code{0L}.
#' @param block_hours Integer. Block length (in time steps) for moving-block
#'   bootstrap. Default \code{24L}.
#' @param seed Optional integer seed for bootstrap draws (defaults to
#'   \code{model$config$seed}).
#'
#' @return An S3 object of class \code{"nm_world_model_rollout"}.
#' @export
nm_wm_rollout <- function(model,
                          df,
                          start,
                          end,
                          weather_scenario = NULL,
                          met_shifts = NULL,
                          disturbance_scale = 1.0,
                          species_scale = NULL,
                          ar_carryover = TRUE,
                          n_boot = 0L,
                          block_hours = 24L,
                          seed = NULL) {
  .nm_wm_require_fitted(model)
  df_s <- .nm_wm_ensure_datetime_frame(df)
  dates <- df_s$date
  ep_s <- .nm_wm_align_timestamp(start, dates)
  ep_e <- .nm_wm_align_timestamp(end, dates)
  if (ep_e < ep_s) {
    stop(sprintf(
      "`end` (%s) precedes `start` (%s).",
      format(ep_e), format(ep_s)
    ), call. = FALSE)
  }
  ep_mask <- (dates >= ep_s) & (dates <= ep_e)
  if (!any(ep_mask)) {
    stop("No timestamps fall inside the requested rollout window.", call. = FALSE)
  }

  df_ep <- df_s[ep_mask, , drop = FALSE]
  rownames(df_ep) <- NULL
  n_ep <- nrow(df_ep)
  m_dim <- length(model$species)
  Y_ep <- .nm_wm_numeric_matrix(df_ep, model$species)
  X_cal_ep <- .nm_wm_model_calendar_basis(model, df_ep$date)

  df_met_cf <- df_ep[, c("date", model$met_cols), drop = FALSE]
  if (!is.null(weather_scenario)) {
    ws_df <- as.data.frame(weather_scenario, stringsAsFactors = FALSE)
    if ("date" %in% names(ws_df)) {
      ws_df <- .nm_wm_ensure_datetime_frame(ws_df)
      pos <- match(as.numeric(df_ep$date), as.numeric(ws_df$date))
      if (!anyNA(pos)) {
        src <- ws_df[pos, , drop = FALSE]
      } else if (nrow(ws_df) >= n_ep) {
        src <- ws_df[seq_len(n_ep), , drop = FALSE]
      } else {
        stop("`weather_scenario` must overlap or match rollout length.", call. = FALSE)
      }
    } else if (nrow(ws_df) >= n_ep) {
      src <- ws_df[seq_len(n_ep), , drop = FALSE]
    } else {
      stop("`weather_scenario` must overlap or match rollout length.", call. = FALSE)
    }
    for (c_name in model$met_cols) {
      if (c_name %in% names(src)) {
        df_met_cf[[c_name]] <- suppressWarnings(as.numeric(src[[c_name]]))
      }
    }
  }

  if (!is.null(met_shifts) && length(met_shifts) > 0L) {
    shift_names <- names(met_shifts)
    if (is.null(shift_names) || any(!nzchar(shift_names))) {
      stop("`met_shifts` must be a named list or named numeric vector.", call. = FALSE)
    }
    for (col in shift_names) {
      if (!col %in% model$met_cols) {
        stop(sprintf(
          "Shift column '%s' not in met_cols (%s).",
          col, paste(model$met_cols, collapse = ", ")
        ), call. = FALSE)
      }
      cur <- suppressWarnings(as.numeric(df_met_cf[[col]]))
      spec <- met_shifts[[col]]
      if (is.list(spec)) {
        if (!is.null(spec$op) && !is.null(spec$value)) {
          op <- as.character(spec$op)[1L]
          val <- as.numeric(spec$value)[1L]
        } else if (length(spec) == 2L) {
          op <- as.character(spec[[1L]])[1L]
          val <- as.numeric(spec[[2L]])[1L]
        } else {
          stop(sprintf("Invalid `met_shifts` specification for '%s'.", col), call. = FALSE)
        }
        if (!op %in% c("*", "+")) {
          stop(sprintf("Unsupported met shift op '%s'; expected '*' or '+'.", op), call. = FALSE)
        }
        df_met_cf[[col]] <- if (identical(op, "*")) cur * val else cur + val
      } else if (is.character(spec) && length(spec) == 2L) {
        op <- spec[1L]
        val <- as.numeric(spec[2L])
        if (!op %in% c("*", "+")) {
          stop(sprintf("Unsupported met shift op '%s'; expected '*' or '+'.", op), call. = FALSE)
        }
        df_met_cf[[col]] <- if (identical(op, "*")) cur * val else cur + val
      } else if (is.numeric(spec) && length(spec) == 1L) {
        df_met_cf[[col]] <- cur + as.numeric(spec)
      } else {
        stop(sprintf("Invalid `met_shifts` specification for '%s'.", col), call. = FALSE)
      }
    }
  }

  met_ep_f <- .nm_wm_build_met_features(df_ep, model$met_cols, model$config,
                                        fit_state = FALSE, state = model$met_design_state)
  comp_ep <- .nm_wm_predict_latent_components(model, X_cal_ep, met_ep_f$X_des, met_ep_f$X_raw)
  base_ep <- comp_ep$base
  met_fact_ep <- comp_ep$met
  S_fact_ep <- base_ep + met_fact_ep
  R_ep <- .nm_wm_encode_matrix(model, Y_ep) - S_fact_ep

  met_cf_f <- .nm_wm_build_met_features(df_met_cf, model$met_cols, model$config,
                                        fit_state = FALSE, state = model$met_design_state)
  comp_cf <- .nm_wm_predict_latent_components(model, X_cal_ep, met_cf_f$X_des, met_cf_f$X_raw)
  met_cf_ep <- comp_cf$met

  d_scale <- as.numeric(disturbance_scale)[1L]
  S_cf_ep <- base_ep + met_cf_ep + d_scale * R_ep

  pre_mask <- dates < ep_s
  if (isTRUE(ar_carryover) && abs(d_scale) < 1e-9 && any(pre_mask)) {
    pre_tail_raw <- utils::tail(df_s[pre_mask, , drop = FALSE], 24L)
    pre_sub <- .nm_wm_finite_subset(pre_tail_raw, model$species, character(0))
    df_pre <- pre_sub$df
    Y_pre <- pre_sub$Y
    if (nrow(df_pre) > 0L) {
      X_cal_pre <- .nm_wm_model_calendar_basis(model, df_pre$date)
      met_pre_f <- .nm_wm_build_met_features(df_pre, model$met_cols, model$config,
                                             fit_state = FALSE, state = model$met_design_state)
      comp_pre <- .nm_wm_predict_latent_components(model, X_cal_pre, met_pre_f$X_des, met_pre_f$X_raw)
      r_tail <- .nm_wm_encode_matrix(model, Y_pre) - (comp_pre$base + comp_pre$met)
      k_tail <- min(6L, nrow(r_tail))
      r0 <- colMeans(r_tail[seq.int(nrow(r_tail) - k_tail + 1L, nrow(r_tail)), , drop = FALSE])
      steps <- as.numeric(seq_len(n_ep))
      for (j in seq_len(m_dim)) {
        phi_j <- model$phi[j]
        if (is.finite(phi_j) && phi_j >= model$config$carryover_min_phi) {
          S_cf_ep[, j] <- S_cf_ep[, j] + r0[j] * (phi_j^steps)
        }
      }
    }
  }

  if (!is.null(species_scale) && length(species_scale) > 0L) {
    sp_names <- names(species_scale)
    if (is.null(sp_names) || any(!nzchar(sp_names))) {
      stop("`species_scale` must be a named numeric vector or named list.", call. = FALSE)
    }
    missing_sp <- setdiff(sp_names, model$species)
    if (length(missing_sp) > 0L) {
      stop(sprintf(
        "Species %s not in modelled species (%s).",
        paste(missing_sp, collapse = ", "),
        paste(model$species, collapse = ", ")
      ), call. = FALSE)
    }
    Y_base <- .nm_wm_decode_matrix(model, S_fact_ep)$Y
    Y_scaled <- Y_base
    for (sp in sp_names) {
      idx_sp <- match(sp, model$species)
      fac <- as.numeric(species_scale[[sp]])[1L]
      Y_scaled[, idx_sp] <- pmax(0.0, Y_base[, idx_sp] * fac)
    }
    S_cf_ep <- S_cf_ep + (.nm_wm_encode_matrix(model, Y_scaled) - .nm_wm_encode_matrix(model, Y_base))
  }

  dec_cf <- .nm_wm_decode_matrix(model, S_cf_ep)
  Y_cf_ep <- dec_cf$Y
  clamp_frac <- dec_cf$clamp_fraction

  p10_df <- NULL
  p90_df <- NULL
  n_boot_i <- as.integer(n_boot)[1L]
  if (n_boot_i > 0L && nrow(model$train_resid_centered) >= 4L) {
    n_tr <- nrow(model$train_resid_centered)
    b_len <- max(1L, min(as.integer(block_hours)[1L], n_tr %/% 2L))
    nb <- max(10L, n_boot_i)
    n_blocks <- as.integer(ceiling(n_ep / b_len))
    use_seed <- if (is.null(seed)) model$config$seed else as.integer(seed)
    offsets <- seq_len(b_len) - 1L
    boot <- .nm_with_local_seed(use_seed, function() {
      arr <- array(NA_real_, dim = c(nb, n_ep, m_dim))
      for (bi in seq_len(nb)) {
        starts <- sample.int(n_tr - b_len + 1L, size = n_blocks, replace = TRUE)
        idx_b <- as.integer(outer(offsets, starts, "+"))[seq_len(n_ep)]
        S_b <- S_cf_ep + model$train_resid_centered[idx_b, , drop = FALSE]
        arr[bi, , ] <- .nm_wm_decode_matrix(model, S_b)$Y
      }
      arr
    })
    p10_mat <- matrix(NA_real_, nrow = n_ep, ncol = m_dim)
    p90_mat <- matrix(NA_real_, nrow = n_ep, ncol = m_dim)
    for (j in seq_len(m_dim)) {
      mat_j <- matrix(boot[, , j], nrow = nb, ncol = n_ep)
      p10_mat[, j] <- apply(mat_j, MARGIN = 2L, FUN = function(v) {
        as.numeric(stats::quantile(v, probs = 0.10, na.rm = TRUE, names = FALSE, type = 7L))
      })
      p90_mat[, j] <- apply(mat_j, MARGIN = 2L, FUN = function(v) {
        as.numeric(stats::quantile(v, probs = 0.90, na.rm = TRUE, names = FALSE, type = 7L))
      })
    }
    colnames(p10_mat) <- model$species
    colnames(p90_mat) <- model$species
    p10_df <- cbind(data.frame(date = df_ep$date), as.data.frame(p10_mat, check.names = FALSE))
    p90_df <- cbind(data.frame(date = df_ep$date), as.data.frame(p90_mat, check.names = FALSE))
  }

  colnames(Y_ep) <- model$species
  colnames(Y_cf_ep) <- model$species
  diff_mat <- Y_ep - Y_cf_ep
  colnames(diff_mat) <- model$species
  colnames(R_ep) <- paste0("latent_", seq_len(m_dim) - 1L)

  actual_df <- cbind(data.frame(date = df_ep$date), as.data.frame(Y_ep, check.names = FALSE))
  cf_df <- cbind(data.frame(date = df_ep$date), as.data.frame(Y_cf_ep, check.names = FALSE))
  diff_df <- cbind(data.frame(date = df_ep$date), as.data.frame(diff_mat, check.names = FALSE))
  lat_dist_df <- cbind(data.frame(date = df_ep$date), as.data.frame(R_ep, check.names = FALSE))

  gain <- nm_wm_audit(model, df_s)$separability_gain
  primary <- model$species[1L]
  m_act <- mean(actual_df[[primary]], na.rm = TRUE)
  m_cf <- mean(cf_df[[primary]], na.rm = TRUE)

  structure(
    list(
      start = df_ep$date[1L],
      end = df_ep$date[n_ep],
      species = model$species,
      actual = actual_df,
      counterfactual = cf_df,
      difference = diff_df,
      latent_disturbance = lat_dist_df,
      separability_certificate = list(
        latent_rc_score = gain$mean_rc_latent,
        latent_rho_lb = gain$mean_rho_lb_latent,
        raw_rho_lb = gain$mean_rho_lb_raw,
        rho_lb_reduction = gain$rho_lb_reduction,
        reliable = is.finite(gain$mean_rc_latent) &&
          gain$mean_rc_latent <= 0.12 &&
          is.finite(gain$mean_rho_lb_latent) &&
          gain$mean_rho_lb_latent <= 0.20
      ),
      summary_metrics = list(
        primary_species = primary,
        n_steps = as.integer(n_ep),
        mean_actual = m_act,
        mean_counterfactual = m_cf,
        mean_diff = m_act - m_cf,
        pct_change = 100.0 * (m_cf - m_act) / max(abs(m_act), 1e-12),
        peak_actual = max(actual_df[[primary]], na.rm = TRUE),
        peak_counterfactual = max(cf_df[[primary]], na.rm = TRUE),
        decode_clamp_fraction = clamp_frac
      ),
      counterfactual_p10 = p10_df,
      counterfactual_p90 = p90_df
    ),
    class = "nm_world_model_rollout"
  )
}


#' Save a Fitted World Model to a Gzip-Compressed JSON Archive
#'
#' Persists a fitted separable world model (GAM, linear, or polynomial head)
#' including its pinned fit-time calendar basis specification to a
#' gzip-compressed JSON file.
#'
#' @param model A fitted \code{nm_world_model}.
#' @param path Character file path for the archive (e.g. \code{"wm.json.gz"}).
#'
#' @return The file path, invisibly.
#' @export
nm_wm_save <- function(model, path) {
  .nm_wm_require_fitted(model)
  if (identical(model$met_head_effective, "tree") && !is.null(model$tree_models)) {
    stop(
      "JSON persistence supports pure-R GAM/linear/poly heads only (got met_head = 'tree').",
      call. = FALSE
    )
  }
  out_path <- as.character(path)[1L]
  parent_dir <- dirname(out_path)
  if (!dir.exists(parent_dir)) {
    dir.create(parent_dir, recursive = TRUE, showWarnings = FALSE)
  }
  cfg_d <- unclass(model$config)
  cfg_d$alphas <- .nm_wm_vec_to_json(cfg_d$alphas)
  if (is.atomic(cfg_d$background) && !is.null(names(cfg_d$background))) {
    cfg_d$background <- as.list(cfg_d$background)
  }

  fm <- model$fit_metadata
  fm_ser <- list(
    n_train = as.integer(fm$n_train),
    backend = as.character(fm$backend),
    met_head = as.character(fm$met_head),
    coordinate_order = as.character(fm$coordinate_order),
    gammas = .nm_wm_vec_to_json(fm$gammas),
    bg_offset = .nm_wm_vec_to_json(fm$bg_offset),
    latent_phi1 = .nm_wm_vec_to_json(fm$latent_phi1),
    base_met_collinearity_r2 = as.numeric(fm$base_met_collinearity_r2),
    w_cond = as.numeric(fm$w_cond %||% model$w_cond %||% 1.0)
  )

  payload <- list(
    version = 1L,
    config = cfg_d,
    species = as.list(as.character(model$species)),
    met_cols = as.list(as.character(model$met_cols)),
    coord_order = as.character(model$coord_order),
    met_design_state = .nm_wm_met_state_serde(model$met_design_state, encode = TRUE),
    n_cal = as.integer(model$n_cal),
    calendar_basis = .nm_wm_calendar_basis_serde(model$cal_basis, encode = TRUE),
    fit_metadata = fm_ser,
    bg_offset = .nm_wm_vec_to_json(model$bg_offset),
    gammas = .nm_wm_vec_to_json(model$gammas),
    z_mu = .nm_wm_vec_to_json(model$z_mu),
    z_sd = .nm_wm_vec_to_json(model$z_sd),
    W = .nm_wm_mat_to_json(model$W),
    W_inv = .nm_wm_mat_to_json(model$W_inv),
    coef_cal = .nm_wm_mat_to_json(model$coef_cal),
    coef_met = .nm_wm_mat_to_json(model$coef_met),
    intercept = .nm_wm_vec_to_json(model$intercept),
    x_mu = .nm_wm_vec_to_json(model$x_mu),
    x_sd = .nm_wm_vec_to_json(model$x_sd),
    phi = .nm_wm_vec_to_json(model$phi),
    train_resid_centered = .nm_wm_mat_to_json(model$train_resid_centered)
  )

  json_txt <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    digits = NA,
    null = "null",
    na = "null"
  )
  con <- gzfile(out_path, open = "wt", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  writeLines(json_txt, con = con, useBytes = FALSE)
  invisible(out_path)
}


#' Load a Fitted World Model from a Gzip-Compressed JSON Archive
#'
#' Reloads an \code{nm_world_model} saved with \code{\link{nm_wm_save}},
#' preserving the pinned fit-time calendar basis specification (and falling
#' back cleanly to inferred calendar width for legacy archives that omit
#' \code{calendar_basis}).
#'
#' @param path Character path to a gzip-JSON archive created by
#'   \code{\link{nm_wm_save}}.
#'
#' @return A fitted \code{nm_world_model} object.
#' @export
nm_wm_load <- function(path) {
  in_path <- as.character(path)[1L]
  if (!file.exists(in_path)) {
    stop(sprintf("World model archive not found: '%s'.", in_path), call. = FALSE)
  }
  con <- gzfile(in_path, open = "rt", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  raw_txt <- paste(readLines(con = con, warn = FALSE), collapse = "\n")
  payload <- jsonlite::fromJSON(raw_txt, simplifyVector = FALSE)

  ver <- as.integer(payload$version %||% -1L)
  if (!identical(ver, 1L)) {
    stop(sprintf("Unsupported world model archive version: %s.", as.character(ver)), call. = FALSE)
  }

  cfg_raw <- payload$config
  cfg_raw$alphas <- .nm_wm_vec_from_json(cfg_raw$alphas)
  defaults <- unclass(nm_world_model_config())
  cfg_merged <- utils::modifyList(defaults, cfg_raw, keep.null = TRUE)
  cfg <- structure(.nm_wm_validate_config(cfg_merged), class = "nm_world_model_config")

  species <- as.character(unlist(payload$species, use.names = FALSE))
  met_cols <- if (length(payload$met_cols) == 0L) {
    character(0)
  } else {
    as.character(unlist(payload$met_cols, use.names = FALSE))
  }
  m_dim <- length(species)

  bg_offset <- if (!is.null(payload$bg_offset)) {
    .nm_wm_vec_from_json(payload$bg_offset)
  } else {
    rep(0.0, m_dim)
  }

  fm_raw <- payload$fit_metadata %||% list()
  fm <- list(
    n_train = as.integer(fm_raw$n_train %||% 0L),
    backend = as.character(fm_raw$backend %||% cfg$backend),
    met_head = as.character(fm_raw$met_head %||% cfg$met_head),
    coordinate_order = as.character(fm_raw$coordinate_order %||% payload$coord_order),
    gammas = .nm_wm_vec_from_json(fm_raw$gammas %||% payload$gammas),
    bg_offset = .nm_wm_vec_from_json(fm_raw$bg_offset %||% bg_offset),
    latent_phi1 = .nm_wm_vec_from_json(fm_raw$latent_phi1 %||% payload$phi),
    base_met_collinearity_r2 = as.numeric(fm_raw$base_met_collinearity_r2 %||% 0.0),
    w_cond = as.numeric(fm_raw$w_cond %||% 1.0)
  )

  W_mat <- .nm_wm_mat_from_json(payload$W, ncol_default = m_dim)
  structure(
    list(
      config = cfg,
      species = species,
      met_cols = met_cols,
      coord_order = as.character(payload$coord_order),
      met_head_effective = as.character(fm$met_head),
      n_cal = as.integer(payload$n_cal),
      cal_basis = .nm_wm_calendar_basis_serde(payload$calendar_basis, encode = FALSE),
      met_design_state = .nm_wm_met_state_serde(payload$met_design_state, encode = FALSE),
      bg_offset = bg_offset,
      gammas = .nm_wm_vec_from_json(payload$gammas),
      z_mu = .nm_wm_vec_from_json(payload$z_mu),
      z_sd = .nm_wm_vec_from_json(payload$z_sd),
      W = W_mat,
      W_inv = .nm_wm_mat_from_json(payload$W_inv, ncol_default = m_dim),
      w_cond = fm$w_cond,
      coef_cal = .nm_wm_mat_from_json(payload$coef_cal, ncol_default = m_dim),
      coef_met = .nm_wm_mat_from_json(payload$coef_met, ncol_default = m_dim),
      intercept = .nm_wm_vec_from_json(payload$intercept),
      x_mu = .nm_wm_vec_from_json(payload$x_mu),
      x_sd = .nm_wm_vec_from_json(payload$x_sd),
      cal_stats = list(mu = numeric(0), sd = numeric(0)),
      tree_models = NULL,
      tree_met_mean = rep(0.0, m_dim),
      phi = .nm_wm_vec_from_json(payload$phi),
      train_resid_centered = .nm_wm_mat_from_json(payload$train_resid_centered, ncol_default = m_dim),
      fit_metadata = fm,
      is_fitted = TRUE
    ),
    class = "nm_world_model"
  )
}


# ---------------------------------------------------------------------------
# S3 Methods
# ---------------------------------------------------------------------------

#' Print a World Model Configuration
#'
#' @param x An \code{nm_world_model_config} object.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_world_model_config <- function(x, ...) {
  cat(sprintf(
    "<nm_world_model_config: backend='%s', met_head='%s', coordinate_order='%s'>\n",
    x$backend, x$met_head, x$coordinate_order
  ))
  cat(sprintf(
    "  n_knots=%d, n_harmonics=%d, learn_mixing=%s, ar_persistence=%s, seed=%d\n",
    x$n_knots, x$n_harmonics, as.character(x$learn_mixing),
    as.character(x$ar_persistence), x$seed
  ))
  invisible(x)
}


#' Print a Fitted Separable World Model
#'
#' @param x An \code{nm_world_model} object.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_world_model <- function(x, ...) {
  cat(sprintf(
    "<nm_world_model: %s (%s, met_head='%s')>\n",
    paste(x$species, collapse = ", "),
    x$coord_order,
    x$met_head_effective
  ))
  cat(sprintf(
    "  n_train=%d, n_cal=%d, met_cols=[%s]\n",
    as.integer(x$fit_metadata$n_train %||% 0L),
    as.integer(x$n_cal),
    paste(x$met_cols, collapse = ", ")
  ))
  cat(sprintf(
    "  gammas=[%s], phi1=[%s]\n",
    paste(sprintf("%.3f", x$gammas), collapse = ", "),
    paste(sprintf("%.3f", x$phi), collapse = ", ")
  ))
  invisible(x)
}


#' Summarize a Fitted Separable World Model
#'
#' @param object An \code{nm_world_model} object.
#' @param ... Unused.
#'
#' @return An S3 list of class \code{"summary.nm_world_model"}.
#' @export
summary.nm_world_model <- function(object, ...) {
  .nm_wm_require_fitted(object)
  sp_tbl <- data.frame(
    species = object$species,
    gamma = as.numeric(object$gammas),
    bg_offset = as.numeric(object$bg_offset),
    latent_phi1 = as.numeric(object$phi),
    stringsAsFactors = FALSE
  )
  out <- list(
    backend = object$config$backend,
    met_head = object$met_head_effective,
    coordinate_order = object$coord_order,
    n_train = as.integer(object$fit_metadata$n_train %||% 0L),
    n_cal = as.integer(object$n_cal),
    met_cols = object$met_cols,
    w_cond = as.numeric(object$w_cond %||% 1.0),
    base_met_collinearity_r2 = as.numeric(object$fit_metadata$base_met_collinearity_r2 %||% 0.0),
    species_table = sp_tbl
  )
  structure(out, class = "summary.nm_world_model")
}


#' Print Summary of a Fitted Separable World Model
#'
#' @param x A \code{summary.nm_world_model} object.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.summary.nm_world_model <- function(x, ...) {
  cat("Separable Latent Atmospheric World Model Summary\n")
  cat(sprintf(
    "  Backend: %s | Met head: %s | Coordinate order: %s\n",
    x$backend, x$met_head, x$coordinate_order
  ))
  cat(sprintf(
    "  Training rows: %d | Calendar cols: %d | Met cols: %d\n",
    x$n_train, x$n_cal, length(x$met_cols)
  ))
  cat(sprintf(
    "  Mixing cond(W): %.3g | Base-met collinearity R2: %.4f\n",
    x$w_cond, x$base_met_collinearity_r2
  ))
  print(x$species_table, row.names = FALSE)
  invisible(x)
}


#' Coerce World-Model Normalisation Result to a Data Frame
#'
#' @param x An \code{nm_world_model_normalise} object.
#' @param row.names Optional row names.
#' @param optional Logical. Passed to \code{\link[base]{as.data.frame}}.
#' @param ... Additional arguments passed to \code{\link[base]{as.data.frame}}.
#'
#' @return A data frame of normalised outputs.
#' @export
as.data.frame.nm_world_model_normalise <- function(x, row.names = NULL, optional = FALSE, ...) {
  as.data.frame(x$df, row.names = row.names, optional = optional, ...)
}


#' Print a World-Model Normalisation Result
#'
#' @param x An \code{nm_world_model_normalise} object.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_world_model_normalise <- function(x, ...) {
  sg <- x$separability_gain
  cat(sprintf(
    "<nm_world_model_normalise: %s (%d rows, method='%s', paired=%s)>\n",
    paste(x$species, collapse = ", "),
    nrow(x$df),
    as.character(x$metadata$method %||% "unknown"),
    as.character(x$metadata$paired %||% TRUE)
  ))
  cat(sprintf(
    "  rho_lb raw=%.4f -> latent=%.4f (reduction=%+.4f)\n",
    as.numeric(sg$mean_rho_lb_raw),
    as.numeric(sg$mean_rho_lb_latent),
    as.numeric(sg$rho_lb_reduction)
  ))
  invisible(x)
}


#' Print a World-Model Rollout Result
#'
#' @param x An \code{nm_world_model_rollout} object.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @export
print.nm_world_model_rollout <- function(x, ...) {
  sm <- x$summary_metrics
  cat(sprintf(
    "<nm_world_model_rollout: %s (%d steps, %s to %s)>\n",
    paste(x$species, collapse = ", "),
    as.integer(sm$n_steps),
    format(x$start, "%Y-%m-%d %H:%M", tz = "UTC"),
    format(x$end, "%Y-%m-%d %H:%M", tz = "UTC")
  ))
  cat(sprintf(
    "  %s: actual=%.3f, counterfactual=%.3f (%+.1f%%), reliable=%s\n",
    sm$primary_species,
    as.numeric(sm$mean_actual),
    as.numeric(sm$mean_counterfactual),
    as.numeric(sm$pct_change),
    as.character(x$separability_certificate$reliable)
  ))
  invisible(x)
}
