# Synthetic Difference-in-Differences (Arkhangelsky et al. 2021, AER)
#
# Ported from Python normet causal/sdid.py. Jointly learns non-negative unit
# weights (simplex) and pre-treatment time weights (simplex) so the synthetic
# control tolerates a constant level offset and time-varying aggregate shocks.

NULL

#' SDID core: unit and time weights, intercept and ATT
#'
#' Learns unit weights \code{omega} matching the treated unit's pre-period path
#' on the donors' centred one, time weights \code{lam} matching the donors' post
#' period mean to their pre-period profiles, then reads the ATT off the
#' time-weighted post/pre difference. Internal: \code{\link{nm_sdid}} adds the
#' synthetic table and the placebo variance.
#'
#' @param Y_co_pre Donor outcomes over the complete pre-treatment rows.
#' @param y_tr_pre Treated outcome over the complete pre-treatment rows.
#' @param Y_co_post Donor outcomes over the post-treatment rows (gaps allowed).
#' @param y_tr_post Treated outcome over the post-treatment rows.
#' @param zeta_omega Optional non-negative L2 scale for the unit weights.
#' @param zeta_lambda Optional non-negative L2 scale for the time weights.
#'
#' @return A list with \code{omega}, \code{lam}, \code{mu}, \code{att},
#'         \code{zeta_omega} and \code{zeta_lambda}.
#' @keywords internal
#' @noRd
.nm_sdid_core <- function(Y_co_pre, y_tr_pre, Y_co_post, y_tr_post,
                          zeta_omega = NULL, zeta_lambda = NULL) {
  Y_co_pre <- as.matrix(Y_co_pre)
  storage.mode(Y_co_pre) <- "double"
  Y_co_post <- as.matrix(Y_co_post)
  storage.mode(Y_co_post) <- "double"
  y_tr_pre <- as.numeric(y_tr_pre)
  y_tr_post <- as.numeric(y_tr_post)

  T_pre <- nrow(Y_co_pre)
  J <- ncol(Y_co_pre)
  T_post <- max(1L, nrow(Y_co_post))
  if (J == 0 || T_pre < 2) {
    stop("SDID requires at least 1 donor and 2 pre-period rows.", call. = FALSE)
  }

  diffs <- Y_co_pre[-1, , drop = FALSE] - Y_co_pre[-T_pre, , drop = FALSE]
  sigma <- if (length(diffs) >= 2) stats::sd(as.numeric(diffs)) else .nm_pop_sd(as.numeric(Y_co_pre))
  sigma <- if (is.finite(sigma)) max(sigma, 1e-8) else 1e-8

  z_omega <- if (!is.null(zeta_omega)) as.numeric(zeta_omega) else (T_post^0.25) * sigma
  z_lam <- if (!is.null(zeta_lambda)) as.numeric(zeta_lambda) else 1e-6 * sigma

  # 1. Unit weights: match the treated pre-period path after centring both
  # sides, with an L2 dispersion penalty scaled by T_pre * zeta_omega^2.
  Y_co_c <- sweep(Y_co_pre, 2, colMeans(Y_co_pre))
  y_tr_c <- y_tr_pre - mean(y_tr_pre)
  omega <- .nm_simplex_weights_l2(Y_co_c, y_tr_c, l2_penalty = T_pre * z_omega^2)

  # 2. Time weights: match the post-period donor means on the donors' centred
  # pre-period profiles. An all-missing post-period column falls back to its
  # pre-period mean.
  y_co_post_mean <- colMeans(Y_co_post, na.rm = TRUE)
  if (any(!is.finite(y_co_post_mean))) {
    y_co_post_mean <- ifelse(is.finite(y_co_post_mean), y_co_post_mean,
      colMeans(Y_co_pre))
  }
  # X_t = Y_co_pre' is (J, T_pre); centring its columns is centring each
  # pre-date's donor profile by the donors' mean at that date.
  X_t_c <- sweep(t(Y_co_pre), 2, rowMeans(Y_co_pre))
  y_post_c <- y_co_post_mean - mean(y_co_post_mean)
  lam <- .nm_simplex_weights_l2(X_t_c, y_post_c, l2_penalty = J * z_lam^2)

  # 3. Time-weighted baseline offset mu makes lam . (y_tr_pre - Y_co_pre omega - mu) == 0.
  mu <- sum(lam * (y_tr_pre - as.numeric(Y_co_pre %*% omega)))
  post_diff <- y_tr_post - (mu + as.numeric(Y_co_post %*% omega))
  fin_post <- post_diff[is.finite(post_diff)]
  att <- if (length(fin_post) > 0) mean(fin_post) else NaN

  list(omega = omega, lam = lam, mu = mu, att = att,
    zeta_omega = z_omega, zeta_lambda = z_lam)
}

#' Synthetic Difference-in-Differences (SDID)
#'
#' Arkhangelsky et al. (2021) synthetic difference-in-differences for a single
#' treated unit. Jointly learns non-negative unit weights \code{omega} (simplex)
#' and pre-treatment time weights \code{lambda} (simplex), combining synthetic
#' control's local parallel trends with difference-in-differences' invariance to
#' constant level offsets and time-varying aggregate shocks.
#'
#' @param df Long data frame with columns for date, unit, and outcome.
#' @param date_col Name of the date column (coercible to Date).
#' @param unit_col Name of the unit identifier column.
#' @param outcome_col Name of the outcome column.
#' @param treated_unit The treated unit identifier. Required.
#' @param cutoff_date The intervention cutoff date (character or Date). Required.
#' @param donors Optional character vector of donor unit identifiers. If NULL,
#'        uses all non-treated units.
#' @param zeta_omega Optional non-negative L2 regularisation scale for the unit
#'        weights \code{omega}. Defaults to \code{T_post^0.25 * sigma}, where
#'        \code{sigma} is the SD of the pre-period donor first differences.
#' @param zeta_lambda Optional non-negative L2 regularisation scale for the time
#'        weights \code{lambda}. Defaults to \code{1e-6 * sigma}.
#' @param se_method Either \code{"none"} (default) or \code{"placebo"}. The
#'        placebo method needs at least 3 donors and estimates the ATT's
#'        standard error from leave-one-donor-out placebo ATTs
#'        (Arkhangelsky et al. 2021, Algorithm 4).
#'
#' @return A list containing:
#' \describe{
#'   \item{synthetic}{A data frame with \code{date}, \code{observed},
#'     \code{synthetic} and \code{effect}.}
#'   \item{weights}{The unit weights, named by donor.}
#'   \item{time_weights}{The pre-period time weights, named by date.}
#'   \item{att}{The average post-treatment effect on the treated unit.}
#'   \item{intercept}{The time-weighted baseline offset \code{mu}.}
#'   \item{zeta_omega, zeta_lambda}{The regularisation scales used.}
#'   \item{att_se, p_value}{The placebo standard error and two-sided p-value
#'     (present only when \code{se_method = "placebo"}).}
#' }
#'
#' @references
#' Arkhangelsky, D., Athey, S., Hirshberg, D. A., Imbens, G. W. & Wager, S.
#' (2021). Synthetic difference-in-differences. \emph{American Economic Review},
#' 111(12), 4088--4118.
#'
#' @examples
#' \donttest{
#' res <- nm_sdid(
#'   df = scm, date_col = "date", unit_col = "code", outcome_col = "NO2_dw",
#'   treated_unit = "MY1", cutoff_date = "2019-04-01"
#' )
#' head(res$synthetic)
#' }
#'
#' @export
nm_sdid <- function(df, date_col = "date", unit_col = "code",
                    outcome_col = "poll", treated_unit = NULL,
                    cutoff_date = NULL, donors = NULL,
                    zeta_omega = NULL, zeta_lambda = NULL,
                    se_method = "none") {
  if (is.null(treated_unit) || is.null(cutoff_date)) {
    stop("Both `treated_unit` and `cutoff_date` must be provided.", call. = FALSE)
  }
  se_mode <- if (is.null(se_method) || is.na(se_method) || !nzchar(se_method)) "none" else tolower(se_method)
  if (!se_mode %in% c("none", "placebo")) {
    stop(sprintf("se_method must be 'none' or 'placebo', got '%s'", se_method), call. = FALSE)
  }
  if (!is.null(zeta_omega) && as.numeric(zeta_omega) < 0) {
    stop(sprintf("zeta_omega must be non-negative, got %s", zeta_omega), call. = FALSE)
  }
  if (!is.null(zeta_lambda) && as.numeric(zeta_lambda) < 0) {
    stop(sprintf("zeta_lambda must be non-negative, got %s", zeta_lambda), call. = FALSE)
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

  log <- nm_get_logger("causal.sdid")

  pd <- .pivot_panel(df, date_col, unit_col, outcome_col, treated_unit, donors)
  panel <- pd$panel
  donors <- pd$donors
  dates <- pd$dates

  pre_mask <- dates < cutoff_ts
  post_mask <- !pre_mask

  pre_all <- panel[pre_mask, c(donors, treated_unit), drop = FALSE]
  pre_df <- pre_all[stats::complete.cases(pre_all), , drop = FALSE]
  if (nrow(pre_df) < 2) {
    stop("Need at least 2 complete pre-treatment rows for SDID.", call. = FALSE)
  }
  post_df <- panel[post_mask, c(donors, treated_unit), drop = FALSE]
  if (nrow(post_df) == 0) {
    stop("No post-treatment observations for SDID.", call. = FALSE)
  }

  Y_co_pre <- as.matrix(pre_df[, donors, drop = FALSE])
  y_tr_pre <- as.numeric(pre_df[, treated_unit])
  Y_co_post <- as.matrix(post_df[, donors, drop = FALSE])
  y_tr_post <- as.numeric(post_df[, treated_unit])

  core <- .nm_sdid_core(Y_co_pre, y_tr_pre, Y_co_post, y_tr_post,
    zeta_omega = zeta_omega, zeta_lambda = zeta_lambda)

  syn_full <- core$mu + as.numeric(panel[, donors, drop = FALSE] %*% core$omega)
  out <- data.frame(
    date = dates,
    observed = as.numeric(panel[, treated_unit]),
    synthetic = syn_full
  )
  out$effect <- out$observed - out$synthetic
  post_eff <- out$effect[post_mask]
  fin <- post_eff[is.finite(post_eff)]
  att <- if (length(fin) > 0) mean(fin) else NaN

  pre_dates <- dates[pre_mask][stats::complete.cases(pre_all)]
  result <- list(
    synthetic = out,
    weights = stats::setNames(as.numeric(core$omega), donors),
    time_weights = stats::setNames(as.numeric(core$lam), as.character(pre_dates)),
    att = att,
    intercept = core$mu,
    zeta_omega = core$zeta_omega,
    zeta_lambda = core$zeta_lambda
  )

  if (se_mode == "placebo") {
    J <- length(donors)
    if (J < 3) {
      log$warn("SDID placebo SE requires at least 3 donors; returning NaN.")
      result$att_se <- NaN
      result$p_value <- NaN
    } else {
      # Leave-one-donor-out placebos, each refitted with the same zeta rules.
      plc_atts <- numeric(0)
      for (j in seq_len(J)) {
        keep <- setdiff(seq_len(J), j)
        plc <- .nm_sdid_core(
          Y_co_pre[, keep, drop = FALSE], Y_co_pre[, j],
          Y_co_post[, keep, drop = FALSE], Y_co_post[, j],
          zeta_omega = zeta_omega, zeta_lambda = zeta_lambda
        )
        if (is.finite(plc$att)) plc_atts <- c(plc_atts, plc$att)
      }
      result$att_se <- if (length(plc_atts) >= 2) stats::sd(plc_atts) else NaN
      result$p_value <- if (length(plc_atts) > 0 && is.finite(att)) {
        (sum(abs(plc_atts) >= abs(att)) + 1) / (length(plc_atts) + 1)
      } else {
        NaN
      }
    }
  }

  log$info("SDID finished | T_pre=%d | T_post=%d | donors=%d | ATT=%.4f",
    nrow(Y_co_pre), nrow(Y_co_post), length(donors), att)

  result
}
