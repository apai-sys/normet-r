# Ridge Augmented Synthetic Control (Ben-Michael, Feller & Rothstein 2021, JASA)
#
# Ported from Python normet causal/ascm.py. Fits simplex base weights on the
# pre-treatment period, then a ridge-augmented weight vector
# `w_aug = w_scm + delta(lambda)` whose penalty is chosen by contiguous
# time-blocked cross-validation of the pre-period.

NULL

#' Population standard deviation (ddof = 0)
#'
#' \code{stats::sd} divides by \code{n - 1}; the Python port standardises with
#' \code{numpy.std}, which divides by \code{n}. Used for the covariate
#' standardisation of \code{\link{nm_scm_ascm}} and for the fallback
#' \code{sigma} of \code{\link{nm_sdid}} so their numbers match.
#'
#' @keywords internal
#' @noRd
.nm_pop_sd <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  sqrt(mean((x - mean(x))^2))
}

#' Simplex weights with an optional ridge penalty
#'
#' \eqn{\min_w \|y - Xw\|^2 + \lambda \|w\|^2} subject to \eqn{\sum w = 1} and
#' \eqn{w \ge 0}, solved as a quadratic programme (normet-py's
#' \code{solve_simplex_weights_fast}, which solves the same objective with FISTA).
#' Uniform weights if the programme cannot be solved.
#'
#' @param X Numeric matrix of donor profiles (rows = observations, columns = donors).
#' @param y Numeric response vector.
#' @param l2_penalty Non-negative ridge penalty on the weights.
#'
#' @return A numeric vector of simplex weights.
#' @keywords internal
#' @noRd
.nm_simplex_weights_l2 <- function(X, y, l2_penalty = 0) {
  X <- as.matrix(X)
  storage.mode(X) <- "double"
  y <- as.numeric(y)
  J <- ncol(X)
  w0 <- rep(1 / J, J)
  Dmat <- 2 * (crossprod(X) + as.numeric(l2_penalty) * diag(J))
  # quadprog needs a positive-definite Dmat; with more donors than observations
  # (or more pre-dates than donors for the time weights) X'X is singular. The
  # same tiny ridge the package's other QP uses keeps the programme strictly
  # convex without moving the fit.
  Dmat <- Dmat + 1e-8 * max(mean(diag(Dmat)), 1) * diag(J)
  dvec <- 2 * as.numeric(crossprod(X, y))
  Amat <- cbind(1, diag(J))
  bvec <- c(1, rep(0, J))
  w <- tryCatch(quadprog::solve.QP(Dmat, dvec, Amat, bvec, meq = 1)$solution,
    error = function(e) w0)
  w <- pmax(w, 0)
  s <- sum(w)
  if (s > 0) w / s else w0
}

#' Ridge-augmented weights from one SVD of the centred donor matrix
#'
#' Closed-form \eqn{w_{scm} + \delta(\lambda)}: with \eqn{X_c = U S V^\top} the
#' ridge correction is \eqn{\delta = U \, \mathrm{diag}(s / (s^2 + \lambda)) \,
#' V^\top (x_1 - \bar x - X_c^\top w_{scm})}. An infinite penalty leaves the base
#' weights untouched.
#'
#' @keywords internal
#' @noRd
.nm_ascm_aug_weights <- function(X0, x1, w_scm, lambda) {
  if (is.infinite(lambda)) return(as.numeric(w_scm))
  x_mean <- colMeans(X0)
  Xc <- sweep(X0, 2, x_mean)
  imbalance <- (x1 - x_mean) - as.numeric(crossprod(Xc, w_scm))
  sv <- svd(Xc)
  s <- sv$d
  if (length(s) == 0) return(as.numeric(w_scm))
  shrink <- ifelse(s^2 + lambda > 0, s / (s^2 + lambda), 0)
  delta <- as.numeric(sv$u %*% (shrink * as.numeric(crossprod(sv$v, imbalance))))
  as.numeric(w_scm + delta)
}

#' Ridge Augmented Synthetic Control Method (ASCM)
#'
#' Ben-Michael, Feller & Rothstein (2021) ridge-augmented SCM for a single
#' treated unit. A simplex base SCM \code{w_scm} is fitted on the pre-treatment
#' period, then a single unique ridge-augmented weight vector
#' \code{w_aug = w_scm + delta(lambda)} with \code{sum(w_aug) == 1} is learned.
#' The penalty \code{lambda} is chosen by contiguous \strong{time-blocked}
#' cross-validation that holds out whole pre-period blocks (no self-regression
#' leakage, unlike the row-wise ridge of \code{\link{nm_scm}}).
#'
#' @param df Long data frame with columns for date, unit, and outcome.
#' @param date_col Name of the date column (coercible to Date).
#' @param unit_col Name of the unit identifier column.
#' @param outcome_col Name of the outcome column.
#' @param treated_unit The treated unit identifier. Required.
#' @param cutoff_date The intervention cutoff date (character or Date). Required.
#' @param donors Optional character vector of donor unit identifiers. If NULL,
#'        uses all non-treated units.
#' @param pre_covariates Optional character vector of covariate columns. Their
#'        unit means over the pre-period are standardised (population SD) and
#'        appended to the pre-treatment balance profile.
#' @param demean Logical. If TRUE, subtract each unit's pre-period mean before
#'        fitting and restore the level difference
#'        \code{intercept = mean(y_pre) - w_aug \%*\% mean(Y_0_pre)}
#'        (intercept-augmented ASCM, Doudchenko–Imbens style). Recommended when
#'        the treated unit lies outside the donors' convex hull. Default FALSE.
#' @param ridge_lambda Optional numeric ridge penalty \code{lambda >= 0};
#'        \code{Inf} recovers the base SCM weights. If NULL (default), the
#'        penalty is selected by time-blocked cross-validation over
#'        \code{lambda_grid}.
#' @param lambda_grid Optional numeric vector of candidate penalties for the
#'        cross-validation. The default is 24 log-spaced values from
#'        \code{1e-3 * s_max^2} to \code{1e3 * s_max^2} plus \code{Inf}.
#' @param cv_folds Integer number of contiguous pre-period time blocks for the
#'        cross-validation. Default 5.
#' @param one_se Logical. If TRUE (default), the one-standard-error rule picks
#'        the largest \code{lambda} within one SE of the minimum CV MSE
#'        (Ben-Michael et al. 2021, Section 4.2).
#' @param scm_l2_penalty Non-negative ridge penalty on the base simplex weights
#'        \code{w_scm}. Default 0.
#'
#' @return A list containing:
#' \describe{
#'   \item{synthetic}{A data frame with \code{date}, \code{observed},
#'     \code{synthetic} and \code{effect}.}
#'   \item{weights}{The ridge-augmented donor weights, named by donor.}
#'   \item{base_weights}{The simplex SCM weights, named by donor.}
#'   \item{ridge_lambda}{The ridge penalty used.}
#'   \item{intercept}{The level offset (0 unless \code{demean = TRUE}).}
#'   \item{l2_imbalance_base}{The L2 imbalance of the base weights.}
#'   \item{l2_imbalance_aug}{The L2 imbalance of the augmented weights.}
#'   \item{cv_mse}{The CV MSE per candidate \code{lambda} (named; empty when
#'     \code{ridge_lambda} was given).}
#' }
#'
#' @references
#' Ben-Michael, E., Feller, A. & Rothstein, J. (2021). The augmented synthetic
#' control method. \emph{Journal of the American Statistical Association},
#' 116(536), 1808--1823.
#'
#' @examples
#' \donttest{
#' res <- nm_scm_ascm(
#'   df = scm, date_col = "date", unit_col = "code", outcome_col = "NO2_dw",
#'   treated_unit = "MY1", cutoff_date = "2019-04-01"
#' )
#' head(res$synthetic)
#' }
#'
#' @export
nm_scm_ascm <- function(df, date_col = "date", unit_col = "code",
                         outcome_col = "poll", treated_unit = NULL,
                         cutoff_date = NULL, donors = NULL,
                         pre_covariates = NULL, demean = FALSE,
                         ridge_lambda = NULL, lambda_grid = NULL,
                         cv_folds = 5, one_se = TRUE, scm_l2_penalty = 0) {
  if (is.null(treated_unit) || is.null(cutoff_date)) {
    stop("Both `treated_unit` and `cutoff_date` must be provided.", call. = FALSE)
  }
  if (as.numeric(scm_l2_penalty) < 0) {
    stop(sprintf("scm_l2_penalty must be non-negative, got %s", scm_l2_penalty), call. = FALSE)
  }
  if (!is.null(ridge_lambda) && as.numeric(ridge_lambda) < 0) {
    stop(sprintf("ridge_lambda must be non-negative, got %s", ridge_lambda), call. = FALSE)
  }

  if (!date_col %in% names(df)) {
    stop(sprintf("`date_col` '%s' not found in df.", date_col), call. = FALSE)
  }
  df[[date_col]] <- as.Date(df[[date_col]])
  n_bad <- sum(is.na(df[[date_col]]))
  if (n_bad > 0) {
    stop(sprintf("%d rows have invalid %s values.", n_bad, date_col), call. = FALSE)
  }
  cutoff_ts <- as.Date(cutoff_date)

  log <- nm_get_logger("causal.scm_ascm")

  pd <- .pivot_panel(df, date_col, unit_col, outcome_col, treated_unit, donors)
  panel <- pd$panel
  donors <- pd$donors
  dates <- pd$dates

  pre_mask <- dates < cutoff_ts
  Y_pre_all <- panel[pre_mask, c(donors, treated_unit), drop = FALSE]
  Y_pre <- Y_pre_all[stats::complete.cases(Y_pre_all), , drop = FALSE]
  T_pre <- nrow(Y_pre)
  if (T_pre < 3) {
    stop(sprintf("Need at least 3 complete pre-treatment rows for scm_ascm, got %d.", T_pre),
      call. = FALSE)
  }

  cov_donors <- NULL
  cov_treated <- NULL
  if (!is.null(pre_covariates) && length(pre_covariates) > 0) {
    df_pre_cov <- df[df[[date_col]] < cutoff_ts, c(unit_col, pre_covariates), drop = FALSE]
    cov_agg <- stats::aggregate(df_pre_cov[, pre_covariates, drop = FALSE],
      by = list(unit = df_pre_cov[[unit_col]]),
      FUN = mean, na.rm = TRUE)
    cov_df <- cov_agg[match(c(donors, treated_unit), cov_agg$unit), , drop = FALSE]
    cov_df$unit <- c(donors, treated_unit)

    cov_mat <- as.matrix(cov_df[, pre_covariates, drop = FALSE])
    storage.mode(cov_mat) <- "double"
    if (anyNA(cov_mat)) {
      log$warn("Missing covariate means for some units; rows with NaN will be dropped.")
      keep <- stats::complete.cases(cov_mat)
      valid_units <- cov_df$unit[keep]
      donors <- donors[donors %in% valid_units]
      if (!(treated_unit %in% valid_units) || length(donors) == 0) {
        stop("Covariates removal left no valid donor/treated units.", call. = FALSE)
      }
      Y_pre <- panel[pre_mask, c(donors, treated_unit), drop = FALSE]
      Y_pre <- Y_pre[stats::complete.cases(Y_pre), , drop = FALSE]
      T_pre <- nrow(Y_pre)
      if (T_pre < 3) {
        stop("Not enough complete pre-treatment rows after covariate filtering.",
          call. = FALSE)
      }
      cov_mat <- as.matrix(cov_df[match(c(donors, treated_unit), cov_df$unit),
        pre_covariates, drop = FALSE])
      storage.mode(cov_mat) <- "double"
    }

    y_scale <- max(.nm_pop_sd(as.numeric(Y_pre)), 1e-8)
    cov_mu <- colMeans(cov_mat)
    cov_sd <- pmax(apply(cov_mat, 2, .nm_pop_sd), 1e-8)
    cov_scaled <- sweep(sweep(cov_mat, 2, cov_mu), 2, cov_sd, "/") * y_scale
    cov_donors <- cov_scaled[seq_along(donors), , drop = FALSE]
    cov_treated <- as.numeric(cov_scaled[length(donors) + 1, ])
  }

  Y0_pre <- as.matrix(Y_pre[, donors, drop = FALSE])
  storage.mode(Y0_pre) <- "double"
  y1_pre <- as.numeric(Y_pre[, treated_unit])

  # Design builder for a block of pre-treatment rows: rows are the dates;
  # with covariates their scaled values are appended after the time profile.
  build_design <- function(Y0_blk, y1_blk) {
    if (demean) {
      y1_mu <- mean(y1_blk)
      Y0_mu <- colMeans(Y0_blk)
      Y0_c <- sweep(Y0_blk, 2, Y0_mu)
      y1_c <- y1_blk - y1_mu
    } else {
      y1_mu <- 0
      Y0_mu <- rep(0, ncol(Y0_blk))
      Y0_c <- Y0_blk
      y1_c <- y1_blk
    }
    if (!is.null(cov_donors)) {
      scm_X <- rbind(Y0_c, t(cov_donors))
      scm_y <- c(y1_c, cov_treated)
      X0 <- cbind(t(Y0_c), cov_donors)
      x1 <- c(y1_c, cov_treated)
    } else {
      scm_X <- Y0_c
      scm_y <- y1_c
      X0 <- t(Y0_c)
      x1 <- y1_c
    }
    list(scm_X = scm_X, scm_y = scm_y, X0 = X0, x1 = x1,
      y1_mu = y1_mu, Y0_mu = Y0_mu)
  }

  des_full <- build_design(Y0_pre, y1_pre)
  w_scm <- .nm_simplex_weights_l2(des_full$scm_X, des_full$scm_y,
    l2_penalty = as.numeric(scm_l2_penalty))

  # Candidate lambda grid and leak-free blocked time CV.
  if (!is.null(ridge_lambda)) {
    lam_sel <- as.numeric(ridge_lambda)
    cv_mse <- stats::setNames(numeric(0), character(0))
  } else {
    if (is.null(lambda_grid)) {
      X0c <- sweep(des_full$X0, 2, colMeans(des_full$X0))
      s_vals <- svd(X0c, nu = 0, nv = 0)$d
      s2_max <- if (length(s_vals) > 0) s_vals[1]^2 else 0
      if (s2_max > 0) {
        grid <- c(exp(seq(log(1e-3 * s2_max), log(1e3 * s2_max), length.out = 24)), Inf)
      } else {
        grid <- Inf
      }
    } else {
      grid <- as.numeric(lambda_grid)
      if (length(grid) == 0) stop("lambda_grid must not be empty.", call. = FALSE)
      if (any(grid < 0)) {
        stop("All entries in lambda_grid must be >= 0.", call. = FALSE)
      }
    }

    K <- min(max(as.integer(cv_folds), 2L), T_pre)
    idx_all <- seq_len(T_pre)
    # np.array_split: the first T_pre %% K blocks take one extra row.
    sizes <- rep(T_pre %/% K, K)
    if (T_pre %% K > 0) sizes[seq_len(T_pre %% K)] <- sizes[seq_len(T_pre %% K)] + 1L
    blocks <- split(idx_all, rep(seq_len(K), sizes))
    blocks <- Filter(function(b) T_pre - length(b) >= 2, blocks)

    if (length(blocks) < 2) {
      lam_sel <- grid[length(grid)]
      cv_mse <- stats::setNames(rep(NaN, length(grid)), as.character(grid))
    } else {
      fold_mses <- matrix(NA_real_, nrow = length(blocks), ncol = length(grid))
      for (fi in seq_along(blocks)) {
        val_idx <- blocks[[fi]]
        tr_idx <- setdiff(idx_all, val_idx)
        des_k <- build_design(Y0_pre[tr_idx, , drop = FALSE], y1_pre[tr_idx])
        w_base_k <- .nm_simplex_weights_l2(des_k$scm_X, des_k$scm_y,
          l2_penalty = as.numeric(scm_l2_penalty))
        X0_k_mean <- colMeans(des_k$X0)
        Xc_k <- sweep(des_k$X0, 2, X0_k_mean)
        imb_k <- (des_k$x1 - X0_k_mean) - as.numeric(crossprod(Xc_k, w_base_k))
        sv_k <- svd(Xc_k)
        s_k <- sv_k$d
        vt_imb_k <- if (length(s_k) > 0) as.numeric(crossprod(sv_k$v, imb_k)) else numeric(0)

        Y0_val <- Y0_pre[val_idx, , drop = FALSE]
        y1_val <- y1_pre[val_idx]
        for (li in seq_along(grid)) {
          lam_cand <- grid[li]
          if (is.infinite(lam_cand) || length(s_k) == 0) {
            w_cand <- w_base_k
          } else {
            sh <- ifelse(s_k^2 + lam_cand > 0, s_k / (s_k^2 + lam_cand), 0)
            w_cand <- w_base_k + as.numeric(sv_k$u %*% (sh * vt_imb_k))
          }
          int_k <- if (demean) des_k$y1_mu - sum(des_k$Y0_mu * w_cand) else 0
          pred_val <- int_k + as.numeric(Y0_val %*% w_cand)
          fold_mses[fi, li] <- mean((y1_val - pred_val)^2)
        }
      }

      cv_mean <- colMeans(fold_mses)
      cv_se <- apply(fold_mses, 2, stats::sd) / sqrt(length(blocks))
      best_idx <- which.min(cv_mean)
      if (one_se) {
        thresh <- cv_mean[best_idx] + cv_se[best_idx]
        eligible <- which(cv_mean <= thresh)
        # Prefer the highest regularisation within 1 SE of the minimum.
        chosen_idx <- if (length(eligible) > 0) eligible[which.max(grid[eligible])] else best_idx
      } else {
        chosen_idx <- best_idx
      }
      lam_sel <- grid[chosen_idx]
      cv_mse <- stats::setNames(as.numeric(cv_mean), as.character(grid))
    }
  }

  w_aug <- .nm_ascm_aug_weights(des_full$X0, des_full$x1, w_scm, lam_sel)
  intercept <- if (demean) des_full$y1_mu - sum(des_full$Y0_mu * w_aug) else 0
  imb_base <- sqrt(sum((des_full$x1 - as.numeric(crossprod(des_full$X0, w_scm)))^2))
  imb_aug <- sqrt(sum((des_full$x1 - as.numeric(crossprod(des_full$X0, w_aug)))^2))

  syn_vals <- intercept + as.numeric(panel[, donors, drop = FALSE] %*% w_aug)
  out <- data.frame(
    date = dates,
    observed = as.numeric(panel[, treated_unit]),
    synthetic = syn_vals
  )
  out$effect <- out$observed - out$synthetic

  log$info("ASCM finished | pre T=%d | donors=%d | lambda=%.4g | imb %.3f->%.3f",
    T_pre, length(donors), lam_sel, imb_base, imb_aug)

  list(
    synthetic = out,
    weights = stats::setNames(as.numeric(w_aug), donors),
    base_weights = stats::setNames(as.numeric(w_scm), donors),
    ridge_lambda = lam_sel,
    intercept = intercept,
    l2_imbalance_base = imb_base,
    l2_imbalance_aug = imb_aug,
    cv_mse = cv_mse
  )
}
