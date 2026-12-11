# Publication-Grade Diagnostic Visualisations for Separable World Models
#
# Ported from Python normet world_model/plotting.py using ggplot2,
# nm_theme_normet(), nm_colours, and optional patchwork (with a pure-ggplot2
# faceted two-panel fallback when patchwork is unavailable).
#
# Provides:
#   nm_plot_separability_landscape - OOF RC-score & rho_lb across Box-Cox gamma
#   nm_plot_rollout                - actual vs counterfactual trajectory rollout
#   nm_plot_jepa_anomalies         - two-panel observed + innovation z-score plot


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

#' Align Anomaly Scores to a Datetime-Sorted Data Frame
#' @noRd
.nm_wm_align_anomaly_scores <- function(df_orig, df_s, scores, row_order = NULL) {
  n <- nrow(df_s)
  if (is.data.frame(scores)) {
    cand_cols <- c("jepa_anomaly_score", "anomaly_score", "score", "z_score", "z")
    hit <- intersect(cand_cols, names(scores))
    sc_col <- if (length(hit) > 0L) {
      hit[1L]
    } else {
      num_cols <- setdiff(names(scores)[vapply(scores, is.numeric, logical(1L))], "date")
      if (length(num_cols) == 0L) {
        stop("`scores` data frame contains no numeric score column.", call. = FALSE)
      }
      num_cols[1L]
    }
    vals <- suppressWarnings(as.numeric(scores[[sc_col]]))
    if ("date" %in% names(scores)) {
      sc_dates <- .nm_wm_parse_timestamps(scores[["date"]])
      pos <- match(as.numeric(df_s[["date"]]), as.numeric(sc_dates))
      out <- rep(NA_real_, n)
      ok <- !is.na(pos)
      out[ok] <- vals[pos[ok]]
      return(out)
    }
    if (length(vals) != nrow(df_orig)) {
      stop(sprintf(
        "Length of `scores` (%d) must match `nrow(df)` (%d) when `date` is absent.",
        length(vals), nrow(df_orig)
      ), call. = FALSE)
    }
    return(if (!is.null(row_order)) vals[row_order] else vals)
  }
  vals <- suppressWarnings(as.numeric(scores))
  if (length(vals) != nrow(df_orig)) {
    stop(sprintf(
      "Length of `scores` (%d) must match `nrow(df)` (%d).",
      length(vals), nrow(df_orig)
    ), call. = FALSE)
  }
  if (!is.null(row_order)) vals[row_order] else vals
}


#' Align Optional Event Intervals to Reference Timestamps
#' @noRd
.nm_wm_align_event_intervals <- function(events, ref_dates) {
  if (is.null(events)) {
    return(NULL)
  }
  if (!is.data.frame(events)) {
    stop("`events` must be NULL or a data.frame with 'start' and 'end' columns.", call. = FALSE)
  }
  if (nrow(events) == 0L) {
    return(NULL)
  }
  if (!all(c("start", "end") %in% names(events))) {
    stop("`events` must contain 'start' and 'end' columns.", call. = FALSE)
  }
  n_ev <- nrow(events)
  starts <- vector("list", n_ev)
  ends <- vector("list", n_ev)
  for (i in seq_len(n_ev)) {
    starts[[i]] <- .nm_wm_align_timestamp(events[["start"]][i], ref_dates)
    ends[[i]] <- .nm_wm_align_timestamp(events[["end"]][i], ref_dates)
  }
  data.frame(
    start = do.call(c, starts),
    end = do.call(c, ends),
    stringsAsFactors = FALSE
  )
}


#' Build Two-Panel JEPA Anomaly Plot with Optional Patchwork Layout
#' @noRd
.nm_wm_build_jepa_plot <- function(df_s,
                                   value_col,
                                   sc_vec,
                                   ev_df,
                                   threshold,
                                   title,
                                   use_patchwork) {
  obs_vals <- suppressWarnings(as.numeric(df_s[[value_col]]))
  dates <- df_s[["date"]]
  thr <- as.numeric(threshold)[1L]
  plot_title <- title %||% "AC-JEPA meteorology-invariant anomaly detection"

  if (isTRUE(use_patchwork)) {
    top_df <- data.frame(date = dates, value = obs_vals, stringsAsFactors = FALSE)
    bot_df <- data.frame(date = dates, score = sc_vec, stringsAsFactors = FALSE)

    p_top <- ggplot2::ggplot(top_df, ggplot2::aes(x = .data$date, y = .data$value))
    if (!is.null(ev_df)) {
      p_top <- p_top + ggplot2::geom_rect(
        data = ev_df,
        mapping = ggplot2::aes(
          xmin = .data$start,
          xmax = .data$end,
          ymin = -Inf,
          ymax = Inf
        ),
        fill = nm_colours[["modelled"]],
        alpha = 0.14,
        inherit.aes = FALSE
      )
    }
    p_top <- p_top +
      ggplot2::geom_line(
        colour = nm_colours[["observed"]],
        linewidth = .pt_lw(1.0),
        na.rm = TRUE
      ) +
      .time_scale(dates) +
      ggplot2::labs(
        title = plot_title,
        x = NULL,
        y = .fl(value_col)
      ) +
      nm_theme_normet() +
      ggplot2::theme(axis.text.x = ggplot2::element_blank())

    p_bot <- ggplot2::ggplot(bot_df, ggplot2::aes(x = .data$date, y = .data$score))
    if (!is.null(ev_df)) {
      p_bot <- p_bot + ggplot2::geom_rect(
        data = ev_df,
        mapping = ggplot2::aes(
          xmin = .data$start,
          xmax = .data$end,
          ymin = -Inf,
          ymax = Inf
        ),
        fill = nm_colours[["modelled"]],
        alpha = 0.14,
        inherit.aes = FALSE
      )
    }
    p_bot <- p_bot +
      ggplot2::geom_line(
        colour = nm_colours[["modelled"]],
        linewidth = .pt_lw(1.0),
        na.rm = TRUE
      ) +
      ggplot2::geom_hline(
        yintercept = thr,
        colour = nm_colours[["reference"]],
        linetype = "dotted",
        linewidth = .pt_lw(0.9)
      ) +
      .time_scale(dates) +
      ggplot2::labs(
        x = NULL,
        y = "Innovation z",
        subtitle = sprintf("Innovation z-score (threshold = %.1f)", thr)
      ) +
      nm_theme_normet()

    return(patchwork::wrap_plots(p_top, p_bot, ncol = 1L))
  }

  # Pure-ggplot2 faceted two-panel fallback when patchwork is not installed
  panel_obs <- nm_formula(value_col, as = "unicode")
  panel_z <- sprintf("Innovation z (threshold = %.1f)", thr)
  panel_levels <- c(panel_obs, panel_z)

  long_df <- rbind(
    data.frame(
      date = dates,
      y_val = obs_vals,
      panel = factor(panel_obs, levels = panel_levels),
      series = "observed",
      stringsAsFactors = FALSE
    ),
    data.frame(
      date = dates,
      y_val = sc_vec,
      panel = factor(panel_z, levels = panel_levels),
      series = "score",
      stringsAsFactors = FALSE
    )
  )
  thr_df <- data.frame(
    panel = factor(panel_z, levels = panel_levels),
    yintercept = thr,
    stringsAsFactors = FALSE
  )

  p <- ggplot2::ggplot(
    long_df,
    ggplot2::aes(x = .data$date, y = .data$y_val, colour = .data$series)
  )
  if (!is.null(ev_df)) {
    ev_both <- rbind(
      transform(ev_df, panel = factor(panel_obs, levels = panel_levels)),
      transform(ev_df, panel = factor(panel_z, levels = panel_levels))
    )
    p <- p + ggplot2::geom_rect(
      data = ev_both,
      mapping = ggplot2::aes(
        xmin = .data$start,
        xmax = .data$end,
        ymin = -Inf,
        ymax = Inf
      ),
      fill = nm_colours[["modelled"]],
      alpha = 0.14,
      inherit.aes = FALSE
    )
  }
  p +
    ggplot2::geom_line(linewidth = .pt_lw(1.0), na.rm = TRUE) +
    ggplot2::geom_hline(
      data = thr_df,
      mapping = ggplot2::aes(yintercept = .data$yintercept),
      colour = nm_colours[["reference"]],
      linetype = "dotted",
      linewidth = .pt_lw(0.9),
      inherit.aes = FALSE
    ) +
    ggplot2::scale_colour_manual(
      values = c(
        observed = nm_colours[["observed"]],
        score = nm_colours[["modelled"]]
      ),
      guide = "none"
    ) +
    ggplot2::facet_wrap(~ .data$panel, ncol = 1L, scales = "free_y") +
    .time_scale(dates) +
    ggplot2::labs(title = plot_title, x = NULL, y = NULL) +
    nm_theme_normet()
}


# ---------------------------------------------------------------------------
# Exported API
# ---------------------------------------------------------------------------

#' Plot Factual Separability Landscape Across Shifted Box-Cox Coordinates
#'
#' Evaluates out-of-fold factual residual confounding (\code{RC-score}) and
#' meteorology-emission interaction lower bound (\code{rho_lb}) across a grid
#' of shifted Box-Cox exponents \code{gamma} and highlights the exponent
#' selected by the fitted \code{nm_world_model}.
#'
#' @param model A fitted \code{nm_world_model} from
#'   \code{\link{nm_fit_world_model}}.
#' @param df Data frame with \code{"date"}, target species, and meteorological
#'   columns.
#' @param species Optional character scalar selecting which modelled species to
#'   profile. Defaults to \code{model$species[1]}.
#' @param gammas Optional numeric vector of shifted Box-Cox exponents to
#'   evaluate. Defaults to 9 evenly spaced points from 0 to 1.
#' @param title Optional character plot title.
#'
#' @return A \code{ggplot} object.
#' @export
nm_plot_separability_landscape <- function(model,
                                           df,
                                           species = NULL,
                                           gammas = NULL,
                                           title = NULL) {
  .nm_wm_require_fitted(model)
  nm_require("ggplot2")

  df_s <- .nm_wm_ensure_datetime_frame(df)
  sp <- if (is.null(species)) model$species[1L] else as.character(species)[1L]
  if (!sp %in% model$species) {
    stop(sprintf(
      "Species '%s' not in fitted model (%s).",
      sp, paste(model$species, collapse = ", ")
    ), call. = FALSE)
  }
  if (!sp %in% names(df_s)) {
    stop(sprintf("Column '%s' not found in `df`.", sp), call. = FALSE)
  }

  Y <- suppressWarnings(as.numeric(df_s[[sp]]))
  met_f <- .nm_wm_build_met_features(
    df_s,
    model$met_cols,
    model$config,
    fit_state = FALSE,
    state = model$met_design_state
  )
  X_met <- met_f$X_des
  X_cal <- .nm_wm_model_calendar_basis(model, df_s[["date"]])

  fin <- is.finite(Y) & (if (ncol(X_met) > 0L) rowSums(!is.finite(X_met)) == 0L else TRUE)
  Yv <- Y[fin]
  Xmv <- X_met[fin, , drop = FALSE]
  Xcv <- X_cal[fin, , drop = FALSE]
  folds <- .nm_wm_day_interleaved_folds(length(Yv), block_len = 24L, n_splits = 3L, embargo = 6L)

  g_grid <- if (is.null(gammas)) {
    seq(from = 0.0, to = 1.0, length.out = 9L)
  } else {
    as.numeric(gammas)
  }
  if (length(g_grid) == 0L || any(!is.finite(g_grid))) {
    stop("`gammas` must be a non-empty vector of finite numbers.", call. = FALSE)
  }

  rc_scores <- numeric(length(g_grid))
  rho_scores <- numeric(length(g_grid))
  for (i in seq_along(g_grid)) {
    std_y <- .nm_wm_standardize_fit(
      matrix(.nm_wm_shifted_power(Yv, g_grid[i]), ncol = 1L)
    )$Z
    sep_i <- .nm_wm_fast_oof_separability(std_y, Xmv, Xcv, folds)
    rc_scores[i] <- as.numeric(sep_i$rc)
    rho_scores[i] <- as.numeric(sep_i$rho)
  }

  g_opt <- as.numeric(model$gammas[match(sp, model$species)])
  lab_rho <- "Interaction \u03c1_lb"
  lab_rc <- "RC-score (linear)"

  long_df <- rbind(
    data.frame(
      gamma = g_grid,
      score = rho_scores,
      metric = factor(lab_rho, levels = c(lab_rho, lab_rc)),
      stringsAsFactors = FALSE
    ),
    data.frame(
      gamma = g_grid,
      score = rc_scores,
      metric = factor(lab_rc, levels = c(lab_rho, lab_rc)),
      stringsAsFactors = FALSE
    )
  )

  col_map <- stats::setNames(
    c(nm_colours[["modelled"]], nm_colours[["observed"]]),
    c(lab_rho, lab_rc)
  )
  lty_map <- stats::setNames(c("solid", "dashed"), c(lab_rho, lab_rc))
  shp_map <- stats::setNames(c(16L, 15L), c(lab_rho, lab_rc))

  default_title <- sprintf(
    "Separability landscape \u2014 %s",
    nm_formula(sp, as = "unicode")
  )

  p <- ggplot2::ggplot(
    long_df,
    ggplot2::aes(
      x = .data$gamma,
      y = .data$score,
      colour = .data$metric,
      linetype = .data$metric,
      shape = .data$metric
    )
  ) +
    ggplot2::geom_line(linewidth = .pt_lw(1.1), na.rm = TRUE) +
    ggplot2::geom_point(size = 1.8, na.rm = TRUE) +
    ggplot2::geom_vline(
      xintercept = g_opt,
      colour = nm_colours[["secondary"]],
      linetype = "dotted",
      linewidth = .pt_lw(1.1)
    ) +
    ggplot2::scale_colour_manual(values = col_map, name = NULL) +
    ggplot2::scale_linetype_manual(values = lty_map, name = NULL) +
    ggplot2::scale_shape_manual(values = shp_map, name = NULL) +
    ggplot2::labs(
      title = title %||% default_title,
      subtitle = sprintf("Selected \u03b3* = %.2f", g_opt),
      x = "Shifted Box\u2013Cox \u03b3 (0 = log1p, 1 = linear)",
      y = "Factual violation score (lower = more separable)"
    ) +
    nm_theme_normet() +
    ggplot2::theme(legend.position = "top")

  attr(p, "landscape_data") <- data.frame(
    gamma = g_grid,
    rc_score = rc_scores,
    rho_lb = rho_scores,
    stringsAsFactors = FALSE
  )
  p
}


#' Plot Trajectory-Level What-If Counterfactual Rollout
#'
#' Visualises observed concentrations against a trajectory counterfactual
#' rollout from \code{\link{nm_wm_rollout}}, including an 80 percent moving-block
#' bootstrap ribbon when \code{counterfactual_p10} and
#' \code{counterfactual_p90} are available.
#'
#' @param rollout An \code{nm_world_model_rollout} object from
#'   \code{\link{nm_wm_rollout}}.
#' @param species Optional character scalar selecting which modelled species to
#'   plot. Defaults to \code{rollout$species[1]}.
#' @param title Optional character plot title.
#'
#' @return A \code{ggplot} object.
#' @export
nm_plot_rollout <- function(rollout, species = NULL, title = NULL) {
  if (!inherits(rollout, "nm_world_model_rollout")) {
    stop(
      "`rollout` must be an 'nm_world_model_rollout' object from nm_wm_rollout().",
      call. = FALSE
    )
  }
  nm_require("ggplot2")

  sp <- if (is.null(species)) rollout$species[1L] else as.character(species)[1L]
  if (!sp %in% rollout$species) {
    stop(sprintf(
      "Species '%s' not in rollout species (%s).",
      sp, paste(rollout$species, collapse = ", ")
    ), call. = FALSE)
  }

  dates <- rollout$actual[["date"]]
  act <- as.numeric(rollout$actual[[sp]])
  cf <- as.numeric(rollout$counterfactual[[sp]])

  lab_act <- "Actual (observed)"
  lab_cf <- "Counterfactual rollout"
  long_df <- rbind(
    data.frame(
      date = dates,
      value = act,
      series = factor(lab_act, levels = c(lab_act, lab_cf)),
      stringsAsFactors = FALSE
    ),
    data.frame(
      date = dates,
      value = cf,
      series = factor(lab_cf, levels = c(lab_act, lab_cf)),
      stringsAsFactors = FALSE
    )
  )

  p <- ggplot2::ggplot(
    long_df,
    ggplot2::aes(
      x = .data$date,
      y = .data$value,
      colour = .data$series,
      linetype = .data$series
    )
  )

  has_band <- !is.null(rollout$counterfactual_p10) && !is.null(rollout$counterfactual_p90)
  if (has_band) {
    band_df <- data.frame(
      date = dates,
      p10 = as.numeric(rollout$counterfactual_p10[[sp]]),
      p90 = as.numeric(rollout$counterfactual_p90[[sp]]),
      stringsAsFactors = FALSE
    )
    p <- p + ggplot2::geom_ribbon(
      data = band_df,
      mapping = ggplot2::aes(x = .data$date, ymin = .data$p10, ymax = .data$p90),
      fill = nm_colours[["modelled"]],
      alpha = 0.18,
      inherit.aes = FALSE
    )
  }

  cert <- rollout$separability_certificate
  rho_v <- as.numeric(cert$latent_rho_lb %||% NaN)
  rc_v <- as.numeric(cert$latent_rc_score %||% NaN)
  default_title <- sprintf(
    "Trajectory What-If rollout \u2014 %s (latent \u03c1=%.2f, RC=%.2f)",
    nm_formula(sp, as = "unicode"),
    rho_v,
    rc_v
  )

  col_map <- stats::setNames(
    c(nm_colours[["observed"]], nm_colours[["modelled"]]),
    c(lab_act, lab_cf)
  )
  lty_map <- stats::setNames(c("solid", "dashed"), c(lab_act, lab_cf))

  p +
    ggplot2::geom_line(linewidth = .pt_lw(1.1), na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = col_map, name = NULL) +
    ggplot2::scale_linetype_manual(values = lty_map, name = NULL) +
    .time_scale(dates) +
    ggplot2::labs(
      title = title %||% default_title,
      subtitle = if (has_band) "Shaded ribbon: 80% moving-block bootstrap band" else NULL,
      x = NULL,
      y = .fl(sp)
    ) +
    nm_theme_normet() +
    ggplot2::theme(legend.position = "top")
}


#' Plot Observed Series and Meteorology-Invariant AC-JEPA Anomaly Scores
#'
#' Draws a two-panel diagnostic figure comparing the observed concentration
#' series (top panel) against meteorology-invariant AC-JEPA innovation z-scores
#' with a dotted threshold line (bottom panel) and optional shaded event spans.
#' Uses \pkg{patchwork} when installed and falls back cleanly to a faceted
#' two-panel \pkg{ggplot2} figure otherwise.
#'
#' @param df Data frame with a \code{"date"} column and \code{value_col}.
#' @param scores Numeric vector aligned to \code{df} (or a data frame with
#'   optional \code{"date"} and a numeric score column such as
#'   \code{"jepa_anomaly_score"}).
#' @param value_col Character. Observed series column name in \code{df}.
#'   Default \code{"value"}.
#' @param events Optional data frame of detected anomaly intervals with
#'   \code{"start"} and \code{"end"} columns. Default \code{NULL}.
#' @param threshold Numeric scalar threshold drawn as a dotted reference line.
#'   Default \code{3.0}.
#' @param title Optional character plot title.
#'
#' @return A \code{patchwork} object (inheriting from \code{ggplot}) when
#'   \pkg{patchwork} is installed, or a faceted \code{ggplot} object otherwise.
#' @export
nm_plot_jepa_anomalies <- function(df,
                                   scores,
                                   value_col = "value",
                                   events = NULL,
                                   threshold = 3.0,
                                   title = NULL) {
  nm_require("ggplot2")
  if (!is.data.frame(df) || !"date" %in% names(df)) {
    stop("Input data frame must contain a 'date' column.", call. = FALSE)
  }
  raw_dates <- .nm_wm_parse_timestamps(df[["date"]])
  if (anyNA(raw_dates)) {
    stop("Input data frame contains NA timestamps.", call. = FALSE)
  }
  row_order <- if (length(raw_dates) > 1L && any(diff(as.numeric(raw_dates)) < 0.0)) {
    order(as.numeric(raw_dates))
  } else {
    NULL
  }
  df_s <- .nm_wm_ensure_datetime_frame(df)
  vcol <- as.character(value_col)[1L]
  if (!vcol %in% names(df_s)) {
    stop(sprintf("Column '%s' not found in `df`.", vcol), call. = FALSE)
  }
  sc_vec <- .nm_wm_align_anomaly_scores(df, df_s, scores, row_order = row_order)
  ev_df <- .nm_wm_align_event_intervals(events, df_s[["date"]])

  .nm_wm_build_jepa_plot(
    df_s = df_s,
    value_col = vcol,
    sc_vec = sc_vec,
    ev_df = ev_df,
    threshold = threshold,
    title = title,
    use_patchwork = requireNamespace("patchwork", quietly = TRUE)
  )
}
