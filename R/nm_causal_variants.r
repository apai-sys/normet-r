# Alternative Synthetic-Control Estimators
#
# Ported from Python normet causal/variants.py
# Provides:
#   nm_scm_abadie  - classic Abadie/Diamond/Hainmueller SCM (simplex weights)
#   nm_did_baseline - difference-in-differences with donor-pool control
#   nm_scm_mcnnm   - Matrix Completion with Nuclear-Norm Minimisation
#   nm_scm_robust  - Robust SCM (HSVT de-noising; Amjad, Shah & Shen 2018)

NULL

.pivot_panel <- function(df, date_col, unit_col, outcome_col, treated_unit, donors) {
  dates <- sort(unique(df[[date_col]]))
  units <- sort(unique(df[[unit_col]]))
  mat <- matrix(NA, nrow = length(dates), ncol = length(units))
  rownames(mat) <- as.character(dates)
  colnames(mat) <- units
  r_idx <- match(df[[date_col]], dates)
  c_idx <- match(df[[unit_col]], units)
  mat[cbind(r_idx, c_idx)] <- df[[outcome_col]]

  if (!treated_unit %in% units) stop("Treated unit not found.")
  if (is.null(donors)) {
    donors <- setdiff(units, treated_unit)
  } else {
    donors <- intersect(donors, setdiff(units, treated_unit))
  }
  if (length(donors) == 0) stop("No valid donors.")
  list(panel = mat, donors = donors, dates = dates)
}

#' Weights summing to one that best reproduce y from X's columns
#'
#' \eqn{\min_w \|y - Xw\|^2} subject to \eqn{\sum w = 1} and, unless
#' \code{allow_negative}, \eqn{w \ge 0}: a quadratic programme, solved exactly
#' (normet-py's \code{solve_simplex_weights}). Uniform weights if it cannot be solved.
#'
#' @keywords internal
#' @noRd
.nm_simplex_weights <- function(X, y, allow_negative = FALSE) {
  J <- ncol(X)
  w0 <- rep(1 / J, J)
  Dmat <- 2 * crossprod(X)
  # More donors than pre-period rows leave crossprod(X) singular: a ridge scaled to
  # it makes the programme strictly convex without moving the fit.
  Dmat <- Dmat + 1e-8 * max(mean(diag(Dmat)), 1) * diag(J)
  dvec <- 2 * as.numeric(crossprod(X, y))
  Amat <- if (allow_negative) matrix(1, nrow = J, ncol = 1) else cbind(1, diag(J))
  bvec <- if (allow_negative) 1 else c(1, rep(0, J))
  w <- tryCatch(quadprog::solve.QP(Dmat, dvec, Amat, bvec, meq = 1)$solution,
    error = function(e) w0)
  if (!allow_negative) {
    w <- pmax(w, 0)  # the solver's -1e-17s
    s <- sum(w)
    w <- if (s > 0) w / s else w0
  }
  w
}

#' Classic Abadie SCM
#'
#' Classic Abadie/Diamond/Hainmueller SCM with simplex (sum-to-one,
#' non-negative) donor weights. Solves the constrained quadratic program.
#'
#' @inheritParams nm_scm
#' @param allow_negative_weights Logical. If TRUE, weights may be negative.
#'        Default FALSE.
#'
#' @return A list with \code{synthetic} (data.frame with \code{date},
#'         \code{observed}, \code{synthetic}, \code{effect}) and
#'         \code{weights} (named numeric vector).
#' @export
nm_scm_abadie <- function(df, date_col = "date", unit_col = "code",
                          outcome_col = "poll", treated_unit = NULL,
                          cutoff_date = NULL, donors = NULL,
                          allow_negative_weights = FALSE) {
  if (is.null(treated_unit) || is.null(cutoff_date)) {
    stop("`treated_unit` and `cutoff_date` are required.")
  }
  pd <- .pivot_panel(df, date_col, unit_col, outcome_col, treated_unit, donors)
  cutoff_ts <- as.Date(cutoff_date)
  pre_mask <- pd$dates < cutoff_ts
  if (sum(pre_mask) < 2) stop("Not enough pre-treatment rows.")

  X_pre <- pd$panel[pre_mask, pd$donors, drop = FALSE]
  y_pre <- pd$panel[pre_mask, treated_unit]
  complete <- complete.cases(X_pre) & is.finite(y_pre)
  X_pre <- X_pre[complete, , drop = FALSE]
  y_pre <- y_pre[complete]
  if (nrow(X_pre) < 2) stop("Not enough complete pre-treatment rows.")

  w <- .nm_simplex_weights(as.matrix(X_pre), as.numeric(y_pre), allow_negative_weights)
  names(w) <- pd$donors

  syn_full <- as.numeric(pd$panel[, pd$donors, drop = FALSE] %*% w)
  out <- data.frame(date = pd$dates, observed = pd$panel[, treated_unit],
    synthetic = syn_full)
  out$effect <- out$observed - out$synthetic
  list(synthetic = out, weights = w)
}

#' Difference-in-Differences Baseline
#'
#' Parallel-trends counterfactual using the donor pool as control.
#' Useful as a sanity check against more elaborate SCMs.
#'
#' @inheritParams nm_scm
#'
#' @return A list with \code{synthetic} and \code{weights} (uniform).
#' @export
nm_did_baseline <- function(df, date_col = "date", unit_col = "code",
                            outcome_col = "poll", treated_unit = NULL,
                            cutoff_date = NULL, donors = NULL) {
  if (is.null(treated_unit) || is.null(cutoff_date)) {
    stop("`treated_unit` and `cutoff_date` are required.")
  }
  pd <- .pivot_panel(df, date_col, unit_col, outcome_col, treated_unit, donors)
  cutoff_ts <- as.Date(cutoff_date)
  pre_mask <- pd$dates < cutoff_ts

  treated_pre <- mean(pd$panel[pre_mask, treated_unit], na.rm = TRUE)
  donor_pre <- mean(rowMeans(pd$panel[pre_mask, pd$donors, drop = FALSE], na.rm = TRUE), na.rm = TRUE)
  donor_mean_t <- rowMeans(pd$panel[, pd$donors, drop = FALSE], na.rm = TRUE)

  syn <- treated_pre + (donor_mean_t - donor_pre)
  out <- data.frame(date = pd$dates, observed = pd$panel[, treated_unit], synthetic = syn)
  out$effect <- out$observed - out$synthetic
  weights <- rep(1 / length(pd$donors), length(pd$donors))
  names(weights) <- pd$donors
  list(synthetic = out, weights = weights)
}

# Singular-value soft-thresholding of M by lam_ (with optional rank truncation).
.nm_soft_threshold_svd <- function(M, lam_, max_rank = NULL) {
  max_k <- min(nrow(M), ncol(M))
  if (!is.null(max_rank) && as.integer(max_rank) > 0L && as.integer(max_rank) < max_k) {
    k <- as.integer(max_rank)
    s <- svd(M, nu = k, nv = k)
    s_thr <- pmax(s$d[seq_len(k)] - lam_, 0)
  } else {
    s <- svd(M, nu = max_k, nv = max_k)
    s_thr <- pmax(s$d - lam_, 0)
  }
  s$u %*% (s_thr * t(s$v))
}

# Soft-Impute MC-NNM core with optional two-way fixed effects.
.nm_mcnnm_core <- function(Y_full, M_obs, lam_, max_iter = 300L, tol = 1e-5,
                           with_unit_fe = TRUE, with_time_fe = TRUE,
                           max_rank = NULL) {
  T_ <- nrow(Y_full)
  N <- ncol(Y_full)
  unit_fe <- rep(0, N)
  time_fe <- rep(0, T_)
  L <- matrix(0, T_, N)

  make_fe <- function() {
    fe <- matrix(0, T_, N)
    if (with_unit_fe) fe <- fe + matrix(unit_fe, nrow = T_, ncol = N, byrow = TRUE)
    if (with_time_fe) fe <- fe + matrix(time_fe, nrow = T_, ncol = N, byrow = FALSE)
    fe
  }

  for (it in seq_len(as.integer(max_iter))) {
    R <- Y_full - L
    if (with_unit_fe) {
      R <- R - matrix(time_fe, nrow = T_, ncol = N, byrow = FALSE)
      denom <- colSums(M_obs)
      numer <- colSums(ifelse(M_obs, R, 0), na.rm = TRUE)
      unit_fe <- ifelse(denom > 0, numer / pmax(denom, 1), 0)
      R <- R - matrix(unit_fe, nrow = T_, ncol = N, byrow = TRUE)
    }
    if (with_time_fe) {
      denom <- rowSums(M_obs)
      numer <- rowSums(ifelse(M_obs, R, 0), na.rm = TRUE)
      time_fe <- ifelse(denom > 0, numer / pmax(denom, 1), 0)
    }

    FE <- make_fe()
    target <- ifelse(M_obs, Y_full - FE, L)
    L_new <- .nm_soft_threshold_svd(target, lam_, max_rank = max_rank)

    diff_ <- sqrt(sum((L_new - L)^2)) / max(1, sqrt(sum(L^2)))
    L <- L_new
    if (diff_ < tol) break
  }

  L + make_fe()
}

# Select nuclear-norm penalty lam minimising held-out MSE over cv block/random folds.
.nm_mcnnm_cv_lambda <- function(Y_full, M_obs, lam_grid, cv = 3L,
                                max_iter = 300L, tol = 1e-5,
                                with_unit_fe = TRUE, with_time_fe = TRUE,
                                max_rank = NULL, random_state = 7654321L,
                                cv_strategy = "block", block_len = NULL,
                                pre_len = NULL) {
  strategy <- tolower(if (is.null(cv_strategy)) "block" else as.character(cv_strategy)[1L])
  if (!strategy %in% c("block", "random")) {
    stop(sprintf("cv_strategy must be 'block' or 'random', got '%s'", cv_strategy), call. = FALSE)
  }

  T_ <- nrow(M_obs)
  N <- ncol(M_obs)
  cv_int <- as.integer(cv)

  fold_masks <- .nm_with_local_seed(as.integer(random_state), function() {
    masks <- list()
    if (strategy == "block") {
      if (!is.null(block_len)) {
        B <- as.integer(block_len)
      } else if (!is.null(pre_len) && (T_ - as.integer(pre_len)) > 0L) {
        B <- min(T_ - as.integer(pre_len), max(1L, as.integer(pre_len) %/% max(cv_int, 2L)))
      } else {
        B <- T_ %/% max(cv_int * 2L, 4L)
      }
      B <- max(1L, min(B, max(1L, T_ %/% 2L)))

      cells <- list()
      for (s in seq.int(1L, T_, by = B)) {
        rows_b <- seq.int(s, min(s + B - 1L, T_))
        for (col_j in seq_len(N)) {
          obs_r <- rows_b[M_obs[rows_b, col_j]]
          if (length(obs_r) > 0L) {
            cells[[length(cells) + 1L]] <- list(rows = obs_r, col = col_j)
          }
        }
      }

      n_cells <- length(cells)
      if (n_cells >= cv_int) {
        perm <- sample.int(n_cells)
        base_sz <- n_cells %/% cv_int
        rem <- n_cells %% cv_int
        pos <- 1L
        for (f in seq_len(cv_int)) {
          sz <- base_sz + if (f <= rem) 1L else 0L
          grp <- perm[seq.int(pos, pos + sz - 1L)]
          pos <- pos + sz
          M_train <- M_obs
          for (idx_c in grp) {
            cell <- cells[[idx_c]]
            M_train[cell$rows, cell$col] <- FALSE
          }
          for (r in seq_len(T_)) {
            if (any(M_obs[r, ]) && !any(M_train[r, ])) {
              M_train[r, which(M_obs[r, ])[1L]] <- TRUE
            }
          }
          for (c_j in seq_len(N)) {
            if (any(M_obs[, c_j]) && !any(M_train[, c_j])) {
              M_train[which(M_obs[, c_j])[1L], c_j] <- TRUE
            }
          }
          if (any(M_obs & !M_train) && any(M_train)) {
            masks[[length(masks) + 1L]] <- M_train
          }
        }
      }
    }

    if (length(masks) == 0L) {
      obs_idx <- which(M_obs, arr.ind = TRUE)
      n_obs <- nrow(obs_idx)
      n_val <- max(1L, n_obs %/% cv_int)
      for (f in seq_len(cv_int)) {
        sel <- sample.int(n_obs, n_val, replace = FALSE)
        M_train <- M_obs
        M_train[obs_idx[sel, , drop = FALSE]] <- FALSE
        if (any(M_obs & !M_train) && any(M_train)) {
          masks[[length(masks) + 1L]] <- M_train
        }
      }
    }
    masks
  })

  errs <- numeric(length(lam_grid))
  n_used <- 0L
  for (M_train in fold_masks) {
    val_mask <- M_obs & !M_train
    if (!any(val_mask)) next
    y_val <- Y_full[val_mask]
    for (li in seq_along(lam_grid)) {
      Y_hat <- .nm_mcnnm_core(
        Y_full, M_train, as.numeric(lam_grid[li]),
        max_iter = max_iter, tol = tol,
        with_unit_fe = with_unit_fe, with_time_fe = with_time_fe,
        max_rank = max_rank
      )
      errs[li] <- errs[li] + mean((y_val - Y_hat[val_mask])^2)
    }
    n_used <- n_used + 1L
  }
  errs <- errs / max(n_used, 1L)
  list(lam = as.numeric(lam_grid[which.min(errs)]), errs = errs)
}

#' Matrix Completion with Nuclear-Norm Minimisation (MC-NNM)
#'
#' Implements the Athey et al. (2021) matrix completion method for
#' synthetic control. Treats the panel as low-rank with two-way fixed effects,
#' imputing masked post-treated entries.
#'
#' @inheritParams nm_scm
#' @param lam Numeric. Nuclear-norm regularisation strength. If NULL and
#'        \code{cv > 1}, selected by cross-validation over \code{lam_grid}
#'        (defaulting to 8 log-spaced values in \code{[1e-3, 1] * sigma_max});
#'        if \code{cv <= 1}, defaults to \code{0.1 * sigma_max}.
#' @param max_iter Integer. Maximum iterations. Default 300.
#' @param tol Numeric. Convergence tolerance. Default 1e-5.
#' @param with_unit_fe Logical. Include unit fixed effects. Default TRUE.
#' @param with_time_fe Logical. Include time fixed effects. Default TRUE.
#' @param cv Integer. Number of cross-validation folds when \code{lam} is
#'        NULL. Set \code{0L} to keep the \code{0.1 * sigma_max} heuristic.
#'        Default \code{3L}.
#' @param lam_grid Optional numeric vector of candidate \code{lam} values for
#'        cross-validation.
#' @param cv_strategy Character. Cross-validation holdout scheme:
#'        \code{"block"} (default) or \code{"random"}.
#' @param block_len Optional integer block length for \code{cv_strategy = "block"}.
#' @param max_rank Optional integer rank cap for SVD soft-thresholding.
#' @param random_state Optional integer random seed for CV fold splits. When
#'        NULL, uses \code{7654321L} locally without modifying the caller's RNG state.
#'
#' @return A list with \code{synthetic}, \code{weights} (filled with NaN),
#'         and \code{rank_lambda}.
#' @export
nm_scm_mcnnm <- function(df, date_col = "date", unit_col = "code",
                         outcome_col = "poll", treated_unit = NULL,
                         cutoff_date = NULL, donors = NULL,
                         lam = NULL, max_iter = 300, tol = 1e-5,
                         with_unit_fe = TRUE, with_time_fe = TRUE,
                         cv = 3L, lam_grid = NULL, cv_strategy = "block",
                         block_len = NULL, max_rank = NULL,
                         random_state = NULL) {
  if (is.null(treated_unit) || is.null(cutoff_date)) {
    stop("`treated_unit` and `cutoff_date` are required.")
  }
  pd <- .pivot_panel(df, date_col, unit_col, outcome_col, treated_unit, donors)
  cutoff_ts <- as.Date(cutoff_date)

  cols <- c(pd$donors, treated_unit)
  Y <- pd$panel[, cols, drop = FALSE]
  N <- ncol(Y)
  treated_idx <- N

  pre_mask <- pd$dates < cutoff_ts
  M_obs <- !is.na(Y)
  M_obs[!pre_mask, treated_idx] <- FALSE

  if (!any(M_obs)) stop("Observation mask is empty.")

  if (is.null(lam)) {
    Y0 <- Y
    Y0[!M_obs] <- 0
    sigma_max <- tryCatch(svd(Y0, nu = 0, nv = 0)$d[1L], error = function(e) 1)
    if (!is.finite(sigma_max) || sigma_max <= 0) sigma_max <- 1
    if (!is.null(cv) && as.integer(cv) > 1L) {
      grid <- if (is.null(lam_grid)) {
        exp(seq(log(1e-3 * sigma_max), log(sigma_max), length.out = 8L))
      } else {
        as.numeric(lam_grid)
      }
      cv_res <- .nm_mcnnm_cv_lambda(
        Y_full = Y, M_obs = M_obs, lam_grid = grid,
        cv = as.integer(cv), max_iter = max_iter, tol = tol,
        with_unit_fe = with_unit_fe, with_time_fe = with_time_fe,
        max_rank = max_rank,
        random_state = if (is.null(random_state)) 7654321L else as.integer(random_state),
        cv_strategy = cv_strategy, block_len = block_len,
        pre_len = sum(pre_mask)
      )
      lam <- cv_res$lam
    } else {
      lam <- 0.1 * sigma_max
    }
  }

  Y_hat <- .nm_mcnnm_core(
    Y, M_obs, as.numeric(lam),
    max_iter = max_iter, tol = tol,
    with_unit_fe = with_unit_fe, with_time_fe = with_time_fe,
    max_rank = max_rank
  )
  syn_treated <- Y_hat[, treated_idx]

  out <- data.frame(date = pd$dates,
    observed = pd$panel[, treated_unit],
    synthetic = syn_treated)
  out$effect <- out$observed - out$synthetic
  weights <- rep(NaN, length(pd$donors))
  names(weights) <- pd$donors
  list(synthetic = out, weights = weights, rank_lambda = as.numeric(lam))
}

#' Hard Singular-Value Thresholding (HSVT)
#'
#' Keep the top \code{rank} singular values (or the fewest values capturing
#' \code{energy} of the squared-singular-value spectrum) and zero the rest,
#' returning the de-noised matrix, the retained rank, and the full spectrum.
#' @noRd
.hsvt <- function(M, rank = NULL, energy = 0.95) {
  sv <- svd(M)
  s <- sv$d
  if (length(s) == 0) {
    return(list(M_hat = M, k = 0L, s = s))
  }
  if (!is.null(rank)) {
    k <- as.integer(min(max(as.integer(rank), 1L), length(s)))
  } else {
    e <- cumsum(s^2) / sum(s^2)
    k <- which(e >= energy)[1]
    if (is.na(k)) k <- length(s)
    k <- as.integer(min(max(k, 1L), length(s)))
  }
  s_keep <- s
  if (k < length(s)) s_keep[(k + 1L):length(s)] <- 0
  # U diag(s_keep) V^T  (s_keep scales the rows of t(V))
  m_hat <- sv$u %*% (s_keep * t(sv$v))
  list(M_hat = m_hat, k = k, s = s)
}

#' Robust Synthetic Control (Amjad, Shah & Shen 2018)
#'
#' De-noises the donor outcome matrix via hard singular-value thresholding
#' (HSVT), then learns unconstrained (optionally ridge-regularised) donor
#' weights by regressing the treated pre-period outcome on the de-noised
#' donors. The synthetic series is the de-noised donor matrix projected through
#' those weights. Unlike \code{nm_scm_abadie}, weights are \strong{not}
#' simplex-constrained — the SVD de-noising is what controls overfitting.
#'
#' @inheritParams nm_scm
#' @param rank Integer or NULL. Number of singular values to retain in HSVT.
#'        If NULL (default), chosen as the smallest rank capturing \code{energy}
#'        of the spectral energy.
#' @param energy Numeric. Target cumulative spectral energy for automatic rank
#'        selection (ignored when \code{rank} is given). Default 0.95.
#' @param alpha Numeric. Ridge penalty on donor weights (the intercept is never
#'        penalised). 0 gives ordinary least squares on the de-noised donors.
#'        Default 0.
#' @param rescale_missing Logical. Divide the recovered low-rank component by
#'        the observed fraction \code{p} to debias HSVT under (approximately)
#'        missing-at-random gaps. Default TRUE.
#' @param verbose Logical. Print an INFO log line with the retained rank.
#'        Default TRUE.
#'
#' @return A list with \code{synthetic} (data.frame with \code{date},
#'         \code{observed}, \code{synthetic}, \code{effect}), \code{weights}
#'         (named numeric vector), \code{rank} (integer), and \code{intercept}.
#' @export
nm_scm_robust <- function(df, date_col = "date", unit_col = "code",
                          outcome_col = "poll", treated_unit = NULL,
                          cutoff_date = NULL, donors = NULL,
                          rank = NULL, energy = 0.95, alpha = 0,
                          rescale_missing = TRUE, verbose = TRUE) {
  if (is.null(treated_unit) || is.null(cutoff_date)) {
    stop("`treated_unit` and `cutoff_date` are required.")
  }
  pd <- .pivot_panel(df, date_col, unit_col, outcome_col, treated_unit, donors)
  cutoff_ts <- as.Date(cutoff_date)
  pre_mask <- pd$dates < cutoff_ts

  X <- pd$panel[, pd$donors, drop = FALSE]   # (T, J)
  y <- as.numeric(pd$panel[, treated_unit])  # (T,)

  # De-noise the donor matrix: centre per donor, fill gaps with 0, HSVT,
  # debias by 1/p, then add the column means back.
  obs <- is.finite(X)
  col_mean <- vapply(seq_len(ncol(X)), function(j) {
    cj <- X[, j]
    if (any(is.finite(cj))) mean(cj[is.finite(cj)]) else 0
  }, numeric(1))
  Xc <- X
  for (j in seq_len(ncol(X))) {
    cj <- X[, j] - col_mean[j]
    cj[!is.finite(X[, j])] <- 0
    Xc[, j] <- cj
  }
  p <- if (rescale_missing) mean(obs) else 1
  if (!is.finite(p) || p <= 0) p <- 1
  hs <- .hsvt(Xc, rank = rank, energy = energy)
  X_hat <- sweep(hs$M_hat / p, 2, col_mean, "+")

  # Regress treated pre-period outcome on de-noised donors (with intercept).
  fit_rows <- pre_mask & is.finite(y)
  if (sum(fit_rows) < 2) stop("Not enough observed pre-treatment rows to fit robust SCM.")
  A <- cbind(1, X_hat[fit_rows, , drop = FALSE])  # (T_pre, J+1)
  b <- y[fit_rows]

  J <- length(pd$donors)
  if (!is.null(alpha) && alpha > 0) {
    # Ridge in closed form; do not penalise the intercept column.
    pen <- diag(J + 1) * alpha
    pen[1, 1] <- 0
    coef <- solve(crossprod(A) + pen, crossprod(A, b))
  } else {
    # Minimum-norm least squares via SVD (mirrors numpy.linalg.lstsq), robust
    # to the rank-deficiency introduced by HSVT de-noising.
    sv <- svd(A)
    tol <- max(dim(A)) * .Machine$double.eps * max(sv$d)
    d_inv <- ifelse(sv$d > tol, 1 / sv$d, 0)
    coef <- sv$v %*% (d_inv * crossprod(sv$u, b))
  }
  coef <- as.numeric(coef)
  intercept <- coef[1]
  w <- coef[-1]
  names(w) <- pd$donors

  syn <- intercept + as.numeric(X_hat %*% w)
  out <- data.frame(date = pd$dates,
    observed = as.numeric(pd$panel[, treated_unit]),
    synthetic = syn)
  out$effect <- out$observed - out$synthetic

  if (verbose) {
    log <- nm_get_logger("causal.scm_robust")
    log$info("Robust SCM | retained rank=%d | donors=%d | p_obs=%.3f", hs$k, J, p)
  }
  list(synthetic = out, weights = w, rank = as.integer(hs$k), intercept = intercept)
}
