# The evidence a normet analysis is judged by, written out as text
#
# Ported from Python normet agent/readings.py. An analyst chooses the target and
# its predictors from the table, judges a model by how well it predicts the rows
# it was not trained on, and reads a normalised series against the observed one.
# The window shows these as figures; a language model needs them as numbers.
# These functions say what is there and stop: no predictor is chosen and no
# result is judged here. Every number an assistant quotes should come from one
# of these readings (see nm_mcp_server()).

NULL

#' Time features normet adds to every model.
#' @noRd
.NM_TIME_FEATURES <- c("date_unix", "day_julian", "weekday", "hour")

#' Derived meteorological physics features added by `nm_add_met_physics_features()`.
#' @noRd
.NM_MET_PHYSICS_FEATURES <- c(
  "u_wind", "v_wind", "ventilation_coef", "vpd", "dewpoint_depression",
  "rh_derived", "stagnation_memory", "photochemical_dose",
  "wet_scavenging_memory", "radiative_cooling_flux", "mechanical_mixing_scale",
  "dtheta_dz", "bulk_richardson", "nocturnal_cooling_rate",
  "diurnal_temp_range", "hdd", "cdd", "shear_stability_proxy"
)

#' A number as text: `digits` significant figures, an em dash for missing.
#' @noRd
.nm_num <- function(x, digits = 4) {
  if (is.null(x) || length(x) != 1) return(paste(format(x), collapse = ", "))
  if (is.character(x) || is.factor(x)) return(as.character(x))
  v <- suppressWarnings(as.numeric(x))
  if (is.na(v) || !is.finite(v)) return("\u2014")
  if (v == 0) return("0")
  if (abs(v) >= 10^(digits + 2) || abs(v) < 10^-(digits - 1)) {
    return(sprintf(paste0("%.", digits - 1, "e"), v))
  }
  sprintf(paste0("%.", digits, "g"), v)
}

#' A whole number with thousands separators.
#' @noRd
.nm_count <- function(n) formatC(as.numeric(n), format = "d", big.mark = ",")

#' Rows as an aligned plain-text table: `rows` a list of lists (or vectors).
#' @noRd
.nm_text_table <- function(header, rows) {
  cell <- function(c) if (is.character(c)) c else .nm_num(c)
  cells <- c(list(as.character(header)), lapply(rows, function(r) vapply(as.list(r), cell, "")))
  widths <- vapply(seq_along(header), function(i) max(nchar(vapply(cells, `[`, "", i))), 0)
  # Padded by characters (formatC pads by bytes, and a dash or a superscript is two).
  pad <- function(r) paste0(r, strrep(" ", widths - nchar(r)))
  line <- function(r) sub("\\s+$", "", paste(pad(r), collapse = "  "))
  lines <- vapply(cells, line, "")
  dashes <- paste(strrep("-", widths), collapse = "  ")
  paste(c(lines[1], dashes, lines[-1]), collapse = "\n")
}

#' What a column's name says it is: "pollutant", "met" or "other".
#' @noRd
.nm_role <- function(column) {
  if (isTRUE(nm_is_pollutant(column))) return("pollutant")
  if (isTRUE(nm_is_met(column))) return("met")
  "other"
}

.nm_reading_dates <- function(df) {
  if (!"date" %in% names(df)) return(NULL)
  d <- df$date
  if (!length(d)) return(as.POSIXct(character(), tz = "UTC"))
  if (inherits(d, "Date")) return(as.POSIXct(d, tz = "UTC"))
  if (inherits(d, "POSIXct")) return(d)
  tryCatch(
    suppressWarnings(as.POSIXct(d, tz = "UTC")),
    error = function(e) as.POSIXct(rep(NA_real_, length(d)), origin = "1970-01-01", tz = "UTC")
  )
}

.nm_stamp <- function(t) format(t, "%Y-%m-%d %H:%M:%S")

#' The usual time step, in seconds: the median difference of the sorted dates.
#' @noRd
.nm_reading_step <- function(dates) {
  stamps <- sort(unique(as.numeric(dates[!is.na(dates)])))
  if (length(stamps) < 2) return(NULL)
  stats::median(diff(stamps))
}

#' A time step as one says it: "1h", "30min", "1 day", "7 days".
#' @noRd
.nm_human_step <- function(secs) {
  secs <- as.integer(round(secs))
  if (secs %% 86400 == 0) {
    days <- secs %/% 86400
    return(paste0(days, " day", if (days != 1) "s" else ""))
  }
  if (secs %% 3600 == 0) return(paste0(secs %/% 3600, "h"))
  if (secs %% 60 == 0) return(paste0(secs %/% 60, "min"))
  paste0(secs, "s")
}

#' The column naming units if `df` is a panel (dates repeated, one row per unit
#' and date), with how many units; NULL for a single series.
#' @noRd
.nm_panel_units <- function(df) {
  if (!nrow(df)) return(NULL)
  dates <- .nm_reading_dates(df)
  if (is.null(dates) || all(is.na(dates)) || !anyDuplicated(dates[!is.na(dates)])) return(NULL)
  for (col in names(df)) {
    if (col == "date" || is.numeric(df[[col]])) next
    n <- length(unique(df[[col]]))
    if (n > 1 && n < nrow(df) && !anyDuplicated(data.frame(d = dates, u = df[[col]]))) {
      return(list(column = col, n = n))
    }
  }
  NULL
}

.nm_safe_stat <- function(f, x) {
  x <- x[!is.na(x)]
  if (!length(x)) NA_real_ else f(x)
}

#' A table before anything is fitted: its size and span, the time step and gaps,
#' and each numeric column's role, missing values and range -- with `target`, each
#' column's correlation with it.
#' @noRd
.nm_data_reading <- function(df, target = NULL, name = "the table") {
  df <- as.data.frame(df)
  lines <- sprintf("%s: %s rows \u00d7 %d columns.", name, .nm_count(nrow(df)), ncol(df))
  dates <- .nm_reading_dates(df)
  if (!nrow(df)) {
    if (is.null(dates)) {
      lines <- c(lines, "No 'date' column: normet needs one, with the timestamp of each row.")
    }
    if (!is.null(target) && !target %in% names(df)) {
      lines <- c(lines, sprintf("No column '%s'.", target))
    }
    cols_desc <- if (ncol(df)) paste(names(df), collapse = ", ") else "none"
    lines <- c(lines, sprintf("No rows to type or summarise (columns: %s).", cols_desc))
    return(paste(lines, collapse = "\n"))
  }
  panel <- .nm_panel_units(df)
  if (is.null(dates)) {
    lines <- c(lines, "No 'date' column: normet needs one, with the timestamp of each row.")
  } else {
    bad <- sum(is.na(dates))
    ok <- dates[!is.na(dates)]
    if (!length(ok)) {
      lines <- c(lines, sprintf("Dates unavailable; %d unreadable.", bad))
    } else {
      lines <- c(lines, paste0(
        "Dates ", .nm_stamp(min(ok)), " to ", .nm_stamp(max(ok)),
        if (bad) sprintf("; %d unreadable.", bad) else "."
      ))
      if (!is.null(panel)) {
        lines <- c(lines, sprintf(
          "A panel: %d units in column '%s', one row per unit and date (a synthetic-control layout: the SCM tools, not do-all).",
          panel$n, panel$column
        ))
      } else {
        step <- .nm_reading_step(dates)
        if (!is.null(step) && step > 0) {
          span <- as.numeric(max(ok)) - as.numeric(min(ok))
          expected <- floor(span / step) + 1
          present <- length(unique(ok))
          dup <- sum(duplicated(dates))
          lines <- c(lines, paste0(
            "Usual step ", .nm_human_step(step), "; ", .nm_count(present), " of ",
            .nm_count(expected), " timestamps at that step present (",
            .nm_count(expected - present), " missing)",
            if (dup) sprintf("; %d duplicated.", dup) else "."
          ))
        }
      }
    }
  }
  numeric <- names(df)[vapply(df, is.numeric, TRUE) & names(df) != "date"]
  if (!is.null(target) && !target %in% names(df)) {
    lines <- c(lines, sprintf("No column '%s'.", target))
    target <- NULL
  }
  rows <- lapply(numeric, function(c) {
    s <- df[[c]]
    miss <- sum(is.na(s))
    row <- list(
      c,
      paste0(.nm_role(c), if (identical(c, target)) " (target)" else ""),
      sprintf("%s (%.1f%%)", .nm_count(miss), 100 * miss / max(length(s), 1)),
      .nm_safe_stat(min, s), .nm_safe_stat(stats::median, s), .nm_safe_stat(max, s)
    )
    if (!is.null(target)) {
      row <- c(row, list(if (identical(c, target)) "" else
        suppressWarnings(stats::cor(s, df[[target]], use = "pairwise.complete.obs"))))
    }
    row
  })
  header <- c("column", "role", "missing", "min", "median", "max")
  if (!is.null(target)) header <- c(header, paste("r with", target))
  if (length(rows)) lines <- c(lines, "", .nm_text_table(header, rows))
  other <- setdiff(names(df), c("date", numeric))
  if (length(other)) lines <- c(lines, paste0("\nNot numeric: ", paste(other, collapse = ", "), "."))
  lines <- c(lines, paste0(
    "\nRoles are read from the column names only. normet adds the time features (",
    paste(.NM_TIME_FEATURES, collapse = ", "), ") to every model itself."
  ))
  paste(lines, collapse = "\n")
}

#' modStats' columns an assistant is shown, in this order.
#' @noRd
.NM_READING_STATS <- c("n", "R2", "r", "RMSE", "MB", "NMB", "FAC2", "COE", "IOA")

#' How well a trained model predicts: nm_modStats() on the rows it was trained
#' on, the rows held out, and all -- and its features' importance.
#' @noRd
.nm_model_reading <- function(df_prep, model) {
  stats <- nm_modStats(df_prep, model)
  cols <- intersect(.NM_READING_STATS, names(stats))
  order <- c(testing = 0, training = 1, all = 2)
  rank <- unname(order[as.character(stats$set)])
  stats <- stats[order(ifelse(is.na(rank), 9, rank)), , drop = FALSE]
  rows <- lapply(seq_len(nrow(stats)), function(i) {
    c(list(as.character(stats$set[i])), lapply(cols, function(c) stats[[c]][i]))
  })
  lines <- c(
    "Model fit (nm_modStats; 'testing' is the rows held out of training):",
    "",
    .nm_text_table(c("set", cols), rows)
  )
  fi <- tryCatch(nm_feature_importance(model), error = function(e) NULL)
  if (is.data.frame(fi) && nrow(fi) && all(c("variable", "relative_importance") %in% names(fi))) {
    vals <- as.numeric(fi$relative_importance)
    total <- sum(vals)
    if (!is.finite(total) || total == 0) total <- 1
    top <- order(-vals)[seq_len(min(12, length(vals)))]
    lines <- c(
      lines, "",
      "Feature importance (the model's own, as a share of its total):",
      "",
      .nm_text_table(c("feature", "share"), lapply(top, function(i) {
        list(as.character(fi$variable[i]), sprintf("%.1f%%", 100 * vals[i] / total))
      }))
    )
  }
  paste(lines, collapse = "\n")
}

.nm_reading_dated <- function(result) {
  df <- as.data.frame(result)
  if (!"date" %in% names(df)) {
    stop("a result needs a 'date' column", call. = FALSE)
  }
  df$date <- .nm_reading_dates(df)
  df[order(df$date), , drop = FALSE]
}

#' A normalised series against the observed one: their means overall and by year
#' (or month, for a short record), and the meteorological part (observed -
#' normalised).
#' @noRd
.nm_normalised_reading <- function(result) {
  df <- .nm_reading_dated(result)
  if (!all(c("observed", "normalised") %in% names(df))) {
    stop("expected 'observed' and 'normalised' columns, found ",
         paste(names(df), collapse = ", "), call. = FALSE)
  }
  obs <- df$observed
  norm <- df$normalised
  met <- obs - norm
  m <- function(x) mean(x, na.rm = TRUE)
  s <- function(x) stats::sd(x, na.rm = TRUE)
  lines <- c(
    sprintf("%s rows, %s to %s.", .nm_count(nrow(df)), .nm_stamp(min(df$date, na.rm = TRUE)),
            .nm_stamp(max(df$date, na.rm = TRUE))),
    sprintf(paste0("Mean observed %s, mean normalised %s; meteorological part (observed \u2212 ",
                   "normalised): mean %s, standard deviation %s."),
            .nm_num(m(obs)), .nm_num(m(norm)), .nm_num(m(met)), .nm_num(s(met))),
    sprintf("Standard deviation: observed %s, normalised %s.", .nm_num(s(obs)), .nm_num(s(norm)))
  )
  years <- length(unique(format(df$date, "%Y")))
  word <- if (years >= 3) "year" else "month"
  key <- format(df$date, if (word == "year") "%Y" else "%Y-%m")
  periods <- sort(unique(key[!is.na(key)]))
  rows <- lapply(periods, function(p) {
    o <- m(obs[key %in% p])
    n <- m(norm[key %in% p])
    list(p, o, n, o - n)
  })
  lines <- c(lines, "", sprintf("Means by %s:", word), "",
             .nm_text_table(c(word, "observed", "normalised", "met part"), rows))
  other <- setdiff(names(df), c("date", "observed", "normalised"))
  if (length(other)) lines <- c(lines, paste0("\nAlso in the result: ", paste(other, collapse = ", "), "."))
  paste(lines, collapse = "\n")
}

#' Each component of a decomposition: its mean, spread and range.
#' @noRd
.nm_decomposition_reading <- function(result) {
  df <- as.data.frame(result)
  df$date <- NULL
  cols <- names(df)[vapply(df, is.numeric, TRUE)]
  rows <- lapply(cols, function(c) {
    x <- df[[c]]
    list(c, mean(x, na.rm = TRUE), stats::sd(x, na.rm = TRUE),
         .nm_safe_stat(min, x), .nm_safe_stat(max, x))
  })
  paste(c(
    sprintf("%s rows; %d components.", .nm_count(nrow(df)), length(cols)),
    "",
    .nm_text_table(c("component", "mean", "std", "min", "max"), rows)
  ), collapse = "\n")
}

#' A synthetic-control fit (nm_scm_diagnostics()): how closely the synthetic
#' unit follows the treated one before `cutoff`, and the effect after.
#' @noRd
.nm_scm_reading <- function(result, cutoff) {
  df <- .nm_reading_dated(result)
  d <- nm_scm_diagnostics(df, cutoff)
  get <- function(k) if (is.null(d[[k]])) NA else d[[k]]
  rows <- list(
    list("pre-period points", get("pre_n")),
    list("pre-period RMSE", get("pre_rmse")),
    list("pre-period MAE", get("pre_mae")),
    list("pre-period R\u00b2", get("pre_r2")),
    list("post-period points", get("post_n")),
    list("ATT (mean effect after the cutoff)", get("att")),
    list("cumulative effect", get("att_cum")),
    list("post-period RMSE", get("post_rmse"))
  )
  if (isTRUE(get("n_donors") > 0)) {
    rows <- c(rows, list(
      list("donors with weight", get("n_donors")),
      list("effective number of donors", get("effective_n_donors")),
      list("largest donor share", get("top_donor_share"))
    ))
  }
  cut <- as.POSIXct(as.character(cutoff), tz = "UTC")
  rows <- c(rows, list(list("treated unit's pre-period mean",
                            mean(df$observed[df$date < cut], na.rm = TRUE))))
  pt <- d[["pre_trend"]]
  if (is.null(pt)) pt <- list()
  rows <- c(rows, list(
    list("pre-trend p-value (slope)", if (is.null(pt$p_slope)) NA else pt$p_slope),
    list("pre-trend drift (final third vs rest)", if (is.null(pt$rmpe_drift)) NA else pt$rmpe_drift)
  ))
  lines <- c(
    sprintf("Synthetic control, cutoff %s (nm_scm_diagnostics):", cutoff),
    "",
    .nm_text_table(c("", "value"), rows)
  )
  if (!is.null(pt$verdict) && !is.na(pt$verdict) && nzchar(pt$verdict)) {
    lines <- c(lines, "", sprintf("pre-trend: %s", pt$verdict))
  }
  paste(lines, collapse = "\n")
}

#' Every unit's synthetic control in turn (nm_scm_all): the units, and the
#' distribution of their effects.
#' @noRd
.nm_scm_all_reading <- function(result) {
  df <- as.data.frame(result)
  if (!all(c("date", "observed", "synthetic", "effect") %in% names(df))) {
    stop("expected 'date', 'observed', 'synthetic', 'effect' columns", call. = FALSE)
  }
  unit_col <- setdiff(names(df), c("date", "observed", "synthetic", "effect"))[1]
  if (is.na(unit_col)) stop("the result carries no unit column", call. = FALSE)
  units <- unique(df[[unit_col]])
  eff <- df$effect[is.finite(df$effect)]
  lines <- c(
    sprintf("%s units, %s rows.", .nm_count(length(units)), .nm_count(nrow(df))),
    "",
    sprintf("Effect (observed \u2212 synthetic) over all units and dates: mean %s, median %s, sd %s.",
            .nm_num(mean(eff, na.rm = TRUE)), .nm_num(stats::median(eff, na.rm = TRUE)),
            .nm_num(stats::sd(eff, na.rm = TRUE)))
  )
  paste(lines, collapse = "\n")
}

#' A staggered design's summary (nm_run_scm_staggered): one row per treated unit
#' with its pre-period fit, effect and placebo p-value, then the pooled rows.
#' @noRd
.nm_staggered_reading <- function(result) {
  df <- as.data.frame(result)
  rows <- lapply(seq_len(nrow(df)), function(i) lapply(df, `[[`, i))
  lines <- c(
    sprintf("%d treated units, then the pooled rows.", max(nrow(df) - 2L, 0L)),
    "",
    .nm_text_table(names(df), rows)
  )
  paste(lines, collapse = "\n")
}

#' A placebo-in-space test (nm_placebo_in_space): the treated effect against the
#' distribution of the donors' placebo effects, and the p-value.
#' @noRd
.nm_placebo_space_reading <- function(pl, cutoff) {
  if (is.null(pl)) return("")
  lines <- character()
  if (!is.null(cutoff) && nzchar(cutoff)) lines <- c(lines, paste0("cutoff ", cutoff))
  if (!is.null(pl$p_value)) {
    lines <- c(lines, sprintf(
      "p-value (share of donor placebos at least as extreme as the treated effect): %s",
      .nm_num(pl$p_value, 4)
    ))
  }
  treated <- pl$treated
  if (is.data.frame(treated) && "effect" %in% names(treated) && !is.null(cutoff) && nzchar(cutoff)) {
    cut <- as.Date(cutoff)
    post <- treated$effect[treated$date >= cut]
    pre <- treated$effect[treated$date < cut]
    lines <- c(lines, sprintf(
      "Treated effect: pre-period mean %s (n=%s), post-period mean %s (n=%s).",
      .nm_num(mean(pre, na.rm = TRUE)), .nm_count(length(pre)),
      .nm_num(mean(post, na.rm = TRUE)), .nm_count(length(post))
    ))
  }
  n_pl <- length(pl$placebos %||% list())
  lines <- c(lines, sprintf("%s donor placebos ran.", .nm_count(n_pl)))
  paste(lines, collapse = "\n")
}

#' A placebo-in-time test (nm_placebo_in_time): the treated effect against the
#' effects found at the fake cutoffs, and the p-value.
#' @noRd
.nm_placebo_time_reading <- function(pl, cutoff) {
  if (is.null(pl)) return("")
  lines <- character()
  if (!is.null(cutoff) && nzchar(cutoff)) lines <- c(lines, paste0("cutoff ", cutoff))
  if (!is.null(pl$p_value)) {
    lines <- c(lines, sprintf(
      "p-value (share of placebo-cutoff effects at least as extreme as the treated effect): %s",
      .nm_num(pl$p_value, 4)
    ))
  }
  n_pl <- length(pl$placebos %||% list())
  lines <- c(lines, sprintf("%s placebo cutoffs ran.", .nm_count(n_pl)))
  if (is.null(pl$p_value)) {
    lines <- c(lines, "No valid placebo cutoffs: the record is too short to shift the cutoff.")
  }
  paste(lines, collapse = "\n")
}

#' Uncertainty bands on the effect (nm_uncertainty_bands): the effect with its
#' lower and upper bound, post-cutoff.
#' @noRd
.nm_uncertainty_reading <- function(result, cutoff) {
  df <- .nm_reading_dated(result)
  if (!all(c("effect", "low", "high") %in% names(df))) {
    stop("expected 'effect', 'low', 'high' columns", call. = FALSE)
  }
  lines <- character()
  if (!is.null(cutoff) && nzchar(cutoff)) {
    cut <- as.POSIXct(as.character(cutoff), tz = "UTC")
    post <- df[df$date >= cut, , drop = FALSE]
    if (nrow(post)) {
      lines <- c(lines, sprintf(
        "Post-%s effect: mean %s, band [%s, %s]; the effect lies inside its band on %s of %s dates.",
        cutoff, .nm_num(mean(post$effect, na.rm = TRUE)),
        .nm_num(min(post$low, na.rm = TRUE)), .nm_num(max(post$high, na.rm = TRUE)),
        .nm_count(sum(post$effect >= post$low & post$effect <= post$high, na.rm = TRUE)),
        .nm_count(nrow(post))
      ))
    }
  }
  paste(lines, collapse = "\n")
}

#' Leave-one-donor-out weight stability (nm_loo_weight_stability): how much the
#' weights and the effect move when each donor is held out.
#' @noRd
.nm_loo_reading <- function(result) {
  df <- as.data.frame(result)
  if (!nrow(df)) return("No leave-one-out refits could be run.")
  rows <- lapply(seq_len(nrow(df)), function(i) lapply(df, `[[`, i))
  lines <- c(
    sprintf("%d donors held out in turn.", nrow(df)),
    "",
    .nm_text_table(names(df), rows)
  )
  if ("effect_shift" %in% names(df)) {
    shifts <- df$effect_shift[is.finite(df$effect_shift)]
    if (length(shifts)) {
      lines <- c(lines, sprintf(
        "The effect moves by %s on average (largest %s) when a donor is held out.",
        .nm_num(mean(abs(shifts))), .nm_num(max(abs(shifts))))
      )
    }
  }
  paste(lines, collapse = "\n")
}

#' Effect bands from a placebo test (nm_effect_bands_space / _time): the effect
#' with its lower and upper bound, and where it lies outside them.
#' @noRd
.nm_bands_reading <- function(bands, heading) {
  df <- as.data.frame(bands)
  if (!all(c("lower", "upper") %in% names(df))) {
    stop("expected 'lower', 'upper' columns", call. = FALSE)
  }
  rows <- list(
    list("points", .nm_count(nrow(df))),
    list("band range", paste0("[", .nm_num(min(df$lower, na.rm = TRUE)), ", ", .nm_num(max(df$upper, na.rm = TRUE)), "]"))
  )
  if ("effect" %in% names(df)) {
    outside <- sum(df$effect < df$lower | df$effect > df$upper, na.rm = TRUE)
    rows <- c(rows, list(
      list("effect mean", mean(df$effect, na.rm = TRUE)),
      list("points outside the band", sprintf("%s of %s", .nm_count(outside), .nm_count(nrow(df))))
    ))
  }
  paste(c(heading, "", .nm_text_table(c("", "value"), rows)), collapse = "\n")
}

#' The uncertainty decomposition's summary (nm_decompose_uncertainty): the
#' median variance and share of the total attributed to each source.
#' @noRd
.nm_decomp_unc_reading <- function(result) {
  df <- as.data.frame(result)
  rows <- lapply(seq_len(nrow(df)), function(i) lapply(df, `[[`, i))
  lines <- c(
    "Of the total spread of the de-weathered estimate, the median share by source:",
    "",
    .nm_text_table(names(df), rows)
  )
  paste(lines, collapse = "\n")
}

#' A time-series cross-validation's scores, fold by fold, with their means.
#' @noRd
.nm_cv_reading <- function(scores) {
  df <- as.data.frame(scores)
  df$date <- NULL
  for (c in names(df)) {
    if (inherits(df[[c]], c("POSIXct", "Date"))) df[[c]] <- .nm_stamp(df[[c]])
    if (is.factor(df[[c]])) df[[c]] <- as.character(df[[c]])
  }
  numeric <- names(df)[vapply(df, is.numeric, TRUE)]
  rows <- lapply(seq_len(nrow(df)), function(i) lapply(df, `[[`, i))
  lines <- c(sprintf("%d folds.", nrow(df)), "", .nm_text_table(names(df), rows))
  means <- setdiff(numeric, "fold")
  if (length(means)) {
    lines <- c(lines, "", paste0("Means over the folds: ", paste(
      vapply(means, function(c) paste(c, .nm_num(mean(df[[c]], na.rm = TRUE))), ""),
      collapse = ", "
    ), "."))
  }
  paste(lines, collapse = "\n")
}

#' A trend test on a series (nm_trend result): its direction and the
#' Mann-Kendall test, the slope with its interval, and -- where the record is
#' autocorrelated -- the block-bootstrap interval and Wald p, which is the one
#' to quote (the classical MK p is anti-conservative there and says so).
#' @noRd
.nm_trend_reading <- function(res, name = "series") {
  t <- res$test
  s <- res$slope
  unit <- if (s$time_unit == "day") "per day" else "per step"
  rows <- list(
    c("series", res$name),
    c("rows used", res$n)
  )
  if (res$n_dropped) rows <- c(rows, list(c("missing dropped", res$n_dropped)))
  rows <- c(rows, list(
    c("direction (5%)", .nm_trend_direction(t)),
    c("Mann-Kendall S", t$S),
    c("MK z", .nm_num(t$z, 3)),
    c("MK p (two-sided, classical)", .nm_num(t$p, 4)),
    c(paste0("slope (", unit, ")"), .nm_num(s$slope, 4)),
    c(
      paste0("slope 95% CI (", unit, ")"),
      paste0("[", .nm_num(s$ci_low, 4), ", ", .nm_num(s$ci_high, 4), "]")
    )
  ))
  if (!is.null(s$slope_per_year)) {
    rows <- c(rows, list(c("slope per year", .nm_num(s$slope_per_year, 4))))
  }
  rows <- c(rows, list(
    c("AR(1) residual acf", .nm_num(res$ar1_acf, 3)),
    c("AR(1) p", .nm_num(res$ar1_p, 4))
  ))
  if (res$ar_autocorrelated) {
    if (!is.null(res$boot_slope_se)) {
      rows <- c(rows, list(
        c("bootstrap SE (block)", .nm_num(res$boot_slope_se, 4)),
        c(
          paste0("bootstrap 95% CI (", unit, ")"),
          paste0("[", .nm_num(res$boot_ci_low, 4), ", ", .nm_num(res$boot_ci_high, 4), "]")
        ),
        c("p (Wald on block bootstrap)", .nm_num(res$p_wald_boot, 4)),
        c("block length", res$block_length),
        c("bootstrap replicates", res$n_bootstrap)
      ))
      rows <- c(rows, list(c(
        "quote",
        paste0(
          res$name, ": ", .nm_trend_direction(t), " at 5%, slope ", .nm_num(s$slope, 4), " ", unit,
          " (bootstrap CI [", .nm_num(res$boot_ci_low, 4), ", ", .nm_num(res$boot_ci_high, 4), "], ",
          "p_wald ", .nm_num(res$p_wald_boot, 4), ")"
        )
      )))
    } else {
      rows <- c(rows, list(
        c("quote", "AR(1) detected but the block bootstrap was unavailable \u2014 see the notes")
      ))
    }
  }
  lines <- c(paste0("Trend test on ", name, " (nm_trend):"), "")
  lines <- c(lines, .nm_text_table(c("", "value"), rows))
  if (length(res$notes)) lines <- c(lines, "", res$notes)
  paste(lines, collapse = "\n")
}

#' A segmented trend test on a series (nm_trend_breaks result): where the trend
#' breaks, each segment with its own Theil-Sen slope and Sen (1968) interval,
#' and the block-bootstrap p of the search over every candidate position -- the
#' multiple-testing-corrected, autocorrelation-aware one to quote; the record's
#' reason for staying one regime where the gates refused a split.
#' @noRd
.nm_trend_breaks_reading <- function(res, name = "series") {
  unit <- if (res$time_unit == "day") "per day" else "per step"
  rows <- list(
    c("series", res$name),
    c("rows used", res$n),
    c("segments", res$n_segments)
  )
  if (res$n_dropped) rows <- c(rows, list(c("missing dropped", res$n_dropped)))
  header <- c("start", "end", "n", paste0("slope (", unit, ")"), "slope 95% CI", "slope per year")
  seg_rows <- lapply(seq_along(res$segments), function(i) {
    seg <- res$segments[[i]]
    c(
      .nm_fmt_index(res$starts[i]),
      .nm_fmt_index(res$ends[i]),
      seg$n,
      .nm_num(seg$slope, 4),
      paste0("[", .nm_num(seg$ci_low, 4), ", ", .nm_num(seg$ci_high, 4), "]"),
      if (!is.null(seg$slope_per_year)) .nm_num(seg$slope_per_year, 3) else "n/a"
    )
  })
  lines <- c(paste0("Segmented trend test on ", name, " (nm_trend_breaks):"), "")
  if (res$n_segments > 1L) {
    breaks <- paste(vapply(res$starts[-1L], .nm_fmt_index, ""), collapse = ", ")
    rows <- c(rows, list(
      c("break(s)", breaks),
      c("single-slope SSE", .nm_num(res$sse_single, 6)),
      c("segmented SSE", .nm_num(res$sse_segmented, 6)),
      c("SSE improvement", paste0(.nm_num(res$improvement_pct, 1), " %")),
      c("BIC (single / segmented)", paste0(" ", .nm_num(res$bic_single, 6), " / ", .nm_num(res$bic_segmented, 6))),
      c("p (block bootstrap of the search)", .nm_num(res$p_value, 4)),
      c("alpha", res$alpha)
    ))
    if (!is.null(res$n_bootstrap)) {
      rows <- c(rows, list(
        c("bootstrap replicates", res$n_bootstrap),
        c("block length", res$block_length)
      ))
    }
    lines <- c(lines, .nm_text_table(c("", "value"), rows))
    lines <- c(lines, "", .nm_text_table(header, seg_rows))
    lines <- c(lines, "", paste0(
      "Quote: ", res$n_segments, " segments, break(s) at ", breaks, "; ",
      "p=", .nm_num(res$p_value, 4), " (block bootstrap over ", res$n_bootstrap, " resamples ",
      "is the multiple-testing-corrected, autocorrelation-aware test -- the one ",
      "to quote). Each segment's Theil-Sen slope above, with its interval; ",
      "compare adjacent segments against their Sen intervals, do not re-test."
    ))
  } else {
    rows <- c(rows, list(
      c("single-slope SSE", .nm_num(res$sse_single, 6)),
      c("BIC (single / searched)", paste0(" ", .nm_num(res$bic_single, 6), " / ", .nm_num(res$bic_segmented, 6)))
    ))
    if (!is.null(res$p_value)) {
      rows <- c(rows, list(
        c("best candidate cut", if (!is.null(res$best_break)) .nm_fmt_index(res$best_break) else "n/a"),
        c("best candidate SSE improvement", paste0(.nm_num(res$best_split_pct, 1), " %")),
        c("p (block bootstrap of the search)", .nm_num(res$p_value, 4))
      ))
    }
    lines <- c(lines, .nm_text_table(c("", "value"), rows))
    # the notes say where the search wanted to cut and why it was refused
  }
  if (length(res$notes)) lines <- c(lines, "", res$notes)
  paste(lines, collapse = "\n")
}

#' Photochemical Ox-NOx de-weathering reading.
#' @noRd
.nm_ox_reading <- function(df) {
  df <- as.data.frame(df)
  srows <- list()
  for (sp in c("O3", "NO2", "Ox", "NOx", "NO")) {
    co <- paste0(sp, "_observed")
    cn <- paste0(sp, "_normalised")
    if (all(c(co, cn) %in% names(df))) {
      obs <- suppressWarnings(as.numeric(df[[co]]))
      norm <- suppressWarnings(as.numeric(df[[cn]]))
      srows[[length(srows) + 1L]] <- list(
        sp, mean(obs, na.rm = TRUE), mean(norm, na.rm = TRUE),
        mean(obs - norm, na.rm = TRUE)
      )
    }
  }
  if (!length(srows)) {
    stop("expected Ox-NOx species columns (e.g. O3_observed, O3_normalised), found ",
         paste(names(df), collapse = ", "), call. = FALSE)
  }
  dates <- .nm_reading_dates(df)
  ok_dates <- if (!is.null(dates)) dates[!is.na(dates)] else NULL
  hdr <- paste0(
    sprintf("Conserved Ox\u2013NOx deweathering: %s rows", .nm_count(nrow(df))),
    if (length(ok_dates)) sprintf(", %s to %s.", .nm_stamp(min(ok_dates)), .nm_stamp(max(ok_dates))) else "."
  )
  if (!nrow(df)) return(hdr)
  lines <- c(
    hdr, "",
    .nm_text_table(c("species", "mean observed", "mean normalised", "mean (obs - norm)"), srows)
  )
  extras <- character()
  if ("O3_titration_effect" %in% names(df)) {
    tit <- suppressWarnings(as.numeric(df$O3_titration_effect))
    extras <- c(extras, sprintf("mean O3 titration effect %s (std %s)",
                                .nm_num(mean(tit, na.rm = TRUE)), .nm_num(stats::sd(tit, na.rm = TRUE))))
  }
  if ("f_no2_normalised" %in% names(df)) {
    fn <- suppressWarnings(as.numeric(df$f_no2_normalised))
    extras <- c(extras, sprintf("mean normalised f_NO2 %s", .nm_num(mean(fn, na.rm = TRUE))))
  }
  if (length(extras)) lines <- c(lines, "", paste0(paste(extras, collapse = "; "), "."))
  paste(lines, collapse = "\n")
}

#' Precursor-conditioned regime de-weathering reading.
#' @noRd
.nm_regime_reading <- function(df) {
  df <- as.data.frame(df)
  if (!nrow(df)) {
    return(sprintf("Regime-conditioned deweathering: 0 rows \u00d7 %d columns.", ncol(df)))
  }
  text <- .nm_normalised_reading(df)
  extras <- character()
  if ("normalised_unconditioned" %in% names(df)) {
    u <- suppressWarnings(as.numeric(df$normalised_unconditioned))
    extras <- c(extras, sprintf("mean unconditioned normalised %s", .nm_num(mean(u, na.rm = TRUE))))
  }
  if ("precursor_regime_effect" %in% names(df)) {
    eff <- suppressWarnings(as.numeric(df$precursor_regime_effect))
    extras <- c(extras, sprintf("precursor regime effect: mean %s, std %s",
                                .nm_num(mean(eff, na.rm = TRUE)), .nm_num(stats::sd(eff, na.rm = TRUE))))
  }
  if (length(extras)) paste0(text, "\n", paste(extras, collapse = "; "), ".") else text
}

#' Exact Shapley main + pairwise interaction summary reading.
#' @noRd
.nm_shapley_interactions_reading <- function(df) {
  df <- as.data.frame(df)
  if (!all(c("term", "kind") %in% names(df))) return(.nm_decomposition_reading(df))
  if (!nrow(df)) return("Shapley interactions: 0 terms (no meteorological players).")
  cols <- intersect(c("term", "kind", "mean", "std", "mean_abs", "max_abs"), names(df))
  top <- utils::head(df, 25L)
  n_main <- sum(df$kind == "main", na.rm = TRUE)
  n_inter <- sum(df$kind == "interaction", na.rm = TRUE)
  hdr <- paste0(
    sprintf("Shapley interactions: %d main effect(s), %d pairwise interaction(s)", n_main, n_inter),
    if (nrow(df) > nrow(top)) sprintf(" (showing top %d)", nrow(top)) else "",
    ":"
  )
  rows <- lapply(seq_len(nrow(top)), function(i) lapply(cols, function(c) top[[c]][i]))
  paste(c(hdr, "", .nm_text_table(cols, rows)), collapse = "\n")
}

#' Synthetic benchmark reading (metadata, optional scores, and data summary).
#' @noRd
.nm_benchmark_reading <- function(df, metadata = NULL, scores = NULL) {
  lines <- character()
  if (is.list(metadata) && length(metadata)) {
    mrows <- lapply(names(metadata), function(k) list(k, metadata[[k]]))
    lines <- c(lines, "Synthetic benchmark:", "", .nm_text_table(c("setting", "value"), mrows), "")
  }
  if (is.list(scores) && length(scores)) {
    srows <- lapply(names(scores), function(k) list(k, scores[[k]]))
    lines <- c(lines, "Benchmark evaluation scores:", "", .nm_text_table(c("metric", "value"), srows), "")
  }
  lines <- c(lines, .nm_data_reading(df, name = "benchmark.csv"))
  paste(lines, collapse = "\n")
}

#' Meteorological physics features summary reading.
#' @noRd
.nm_met_features_reading <- function(df) {
  df <- as.data.frame(df)
  lines <- sprintf("Meteorological physics features: %s rows \u00d7 %d columns.",
                   .nm_count(nrow(df)), ncol(df))
  dates <- .nm_reading_dates(df)
  if (!is.null(dates) && nrow(df)) {
    ok <- dates[!is.na(dates)]
    if (length(ok)) lines <- c(lines, sprintf("Dates %s to %s.", .nm_stamp(min(ok)), .nm_stamp(max(ok))))
  }
  present <- intersect(.NM_MET_PHYSICS_FEATURES, names(df))
  present <- present[vapply(present, function(c) is.numeric(df[[c]]), TRUE)]
  if (!length(present)) {
    return(paste(c(lines, "No derived meteorological physics features were added."), collapse = "\n"))
  }
  if (!nrow(df)) {
    return(paste(c(lines, sprintf("Derived feature columns (0 rows): %s.", paste(present, collapse = ", "))),
                 collapse = "\n"))
  }
  rows <- lapply(present, function(c) {
    s <- suppressWarnings(as.numeric(df[[c]]))
    list(c, .nm_count(sum(!is.na(s))), mean(s, na.rm = TRUE), stats::sd(s, na.rm = TRUE),
         .nm_safe_stat(min, s), .nm_safe_stat(max, s))
  })
  paste(c(
    lines,
    sprintf("Derived features (%d): %s.", length(present), paste(present, collapse = ", ")),
    "",
    .nm_text_table(c("feature", "non-missing", "mean", "std", "min", "max"), rows)
  ), collapse = "\n")
}

#' Multi-site footprint inversion reading.
#' @noRd
.nm_inversion_reading <- function(summary, site_metrics = NULL, regions = NULL) {
  rows <- list()
  for (k in c("n_obs", "alpha", "spatial_alpha", "r2", "rmse")) {
    if (!is.null(summary[[k]])) rows[[length(rows) + 1L]] <- list(k, summary[[k]])
  }
  intercepts <- summary$intercepts
  if (length(intercepts)) {
    ic_names <- names(intercepts)
    ic_vals <- unlist(intercepts)
    rows[[length(rows) + 1L]] <- list("sites", length(ic_vals))
    if (!is.null(ic_names)) {
      rows[[length(rows) + 1L]] <- list(
        "intercepts",
        paste(sprintf("%s=%s", ic_names, vapply(ic_vals, .nm_num, "")), collapse = ", ")
      )
    }
  }
  if (is.data.frame(regions) && nrow(regions)) {
    rows[[length(rows) + 1L]] <- list("regions", nrow(regions))
  }
  lines <- c(
    "Multi-site footprint inversion (nm_invert_multisite_footprints):",
    "",
    .nm_text_table(c("", "value"), rows)
  )
  if (is.data.frame(site_metrics) && nrow(site_metrics)) {
    cols <- utils::head(names(site_metrics), 8L)
    top <- utils::head(site_metrics, 20L)
    srows <- lapply(seq_len(nrow(top)), function(i) lapply(cols, function(c) top[[c]][i]))
    lines <- c(lines, "", "Site metrics:", "", .nm_text_table(cols, srows))
  }
  paste(lines, collapse = "\n")
}

#' Anomalous events detection reading.
#' @noRd
.nm_events_reading <- function(df) {
  df <- as.data.frame(df)
  if (!nrow(df)) return("Events: 0 anomalous episodes detected.")
  total_steps <- if ("n" %in% names(df)) sum(suppressWarnings(as.numeric(df$n)), na.rm = TRUE) else nrow(df)
  top <- utils::head(df, 10L)
  preferred <- if ("max_surprise" %in% names(df)) {
    c("start", "end", "n", "direction", "max_surprise", "mean_residual")
  } else {
    c("start", "end", "n", "max_score", "mean_score")
  }
  cols <- intersect(preferred, names(df))
  if (!length(cols)) cols <- utils::head(names(df), 6L)
  rows <- lapply(seq_len(nrow(top)), function(i) {
    lapply(cols, function(c) {
      v <- top[[c]][i]
      if (c %in% c("start", "end")) substr(as.character(v), 1L, 16L) else v
    })
  })
  hdr <- paste0(
    sprintf("Detected events: %s episode(s) covering %s step(s)",
            .nm_count(nrow(df)), .nm_count(total_steps)),
    if (nrow(df) > nrow(top)) sprintf(" (showing top %d)", nrow(top)) else "",
    ":"
  )
  paste(c(hdr, "", .nm_text_table(cols, rows)), collapse = "\n")
}

#' Rolling meteorological normalisation reading.
#' @noRd
.nm_rolling_reading <- function(result) {
  df <- .nm_reading_dated(result)
  cols <- grep("^(window|rolling)_\\d+$", names(df), value = TRUE)
  if (!length(cols)) stop("a rolling result has window_01, window_02, ... columns", call. = FALSE)
  mat <- as.matrix(as.data.frame(lapply(df[cols], function(x) suppressWarnings(as.numeric(x)))))
  w_mean <- rowMeans(mat, na.rm = TRUE)
  w_mean[is.nan(w_mean)] <- NA_real_
  w_sd <- apply(mat, 1L, stats::sd, na.rm = TRUE)
  ok_dates <- df$date[!is.na(df$date)]
  lines <- c(
    sprintf("%d windows over %s rows%s", length(cols), .nm_count(nrow(df)),
            if (length(ok_dates)) sprintf(", %s to %s.", .nm_stamp(min(ok_dates)), .nm_stamp(max(ok_dates))) else "."),
    sprintf("Mean of the windows' normalised series %s; where windows overlap they differ by %s on average (standard deviation across them).",
            .nm_num(mean(w_mean, na.rm = TRUE)), .nm_num(mean(w_sd, na.rm = TRUE)))
  )
  if (length(ok_dates)) {
    years <- length(unique(format(ok_dates, "%Y")))
    word <- if (years >= 3L) "year" else "month"
    key <- format(df$date, if (word == "year") "%Y" else "%Y-%m")
    periods <- sort(unique(key[!is.na(key)]))
    rows <- lapply(periods, function(p) {
      idx <- key %in% p
      list(p, mean(w_mean[idx], na.rm = TRUE), mean(w_sd[idx], na.rm = TRUE))
    })
    lines <- c(lines, "", sprintf("By %s:", word), "",
               .nm_text_table(c(word, "windows' mean", "spread"), rows))
  }
  paste(lines, collapse = "\n")
}

#' Partial dependence reading.
#' @noRd
.nm_pdp_reading <- function(result) {
  df <- as.data.frame(result)
  val_col <- if ("value" %in% names(df)) "value" else if ("x" %in% names(df)) "x" else NULL
  mean_col <- if ("pdp_mean" %in% names(df)) "pdp_mean" else if ("mean" %in% names(df)) "mean" else NULL
  if (!"variable" %in% names(df) || is.null(val_col) || is.null(mean_col)) {
    stop("a PDP result needs 'variable', 'value' and 'pdp_mean' columns", call. = FALSE)
  }
  vars <- unique(as.character(df$variable))
  rows <- list()
  ranges <- numeric()
  for (v in vars) {
    g <- df[as.character(df$variable) == v & is.finite(df[[mean_col]]), , drop = FALSE]
    if (!nrow(g)) next
    i_lo <- which.min(g[[mean_col]])
    i_hi <- which.max(g[[mean_col]])
    rng <- g[[mean_col]][i_hi] - g[[mean_col]][i_lo]
    ranges <- c(ranges, rng)
    rows[[length(rows) + 1L]] <- list(
      v, rng, g[[val_col]][i_lo], g[[mean_col]][i_lo], g[[val_col]][i_hi], g[[mean_col]][i_hi]
    )
  }
  if (length(rows)) rows <- rows[order(-ranges)]
  paste(c(
    sprintf("Partial dependence of %d variables, widest range first: the predicted mean at the value where it is lowest and where it is highest.",
            length(rows)),
    "",
    .nm_text_table(c("variable", "range", "lowest at", "prediction", "highest at", "prediction"), rows)
  ), collapse = "\n")
}

#' Counterfactual separability & normalisation diagnostics reading.
#' @noRd
.nm_separability_reading <- function(diag, lang = "en") {
  zh <- identical(lang, "zh")
  wrf <- as.numeric(diag$wrf_linear)
  wrf_nl <- diag$wrf_nonlinear
  r2o <- as.numeric(diag$r2_met_observed_linear)
  r2n <- as.numeric(diag$r2_met_normalised_linear)
  has_nl <- !is.null(wrf_nl) && is.finite(as.numeric(wrf_nl))
  lines <- c(
    if (zh) {
      paste0(sprintf("\u6c14\u8c61\u53bb\u9664\u6bd4\uff08\u7ebf\u6027\uff09\uff1a%.3f", wrf),
             if (has_nl) sprintf("\uff1b\u975e\u7ebf\u6027\uff1a%.3f", as.numeric(wrf_nl)) else "")
    } else {
      paste0(sprintf("Weather removed (linear): %.3f", wrf),
             if (has_nl) sprintf("; nonlinear: %.3f", as.numeric(wrf_nl)) else "")
    },
    if (zh) {
      sprintf("\u6c14\u8c61\u53ef\u89e3\u91ca\u7684\u65b9\u5dee\uff1a\u89c2\u6d4b %.3f \u2192 \u5f52\u4e00\u5316\u540e %.3f", r2o, r2n)
    } else {
      sprintf("Variance the meteorology explains: observed %.3f \u2192 normalised %.3f", r2o, r2n)
    }
  )
  if (!is.null(diag$support_fraction) && is.finite(as.numeric(diag$support_fraction))) {
    extrap <- diag$extrapolation_rate
    has_ex <- !is.null(extrap) && is.finite(as.numeric(extrap))
    lines <- c(lines, if (zh) {
      paste0(sprintf("\u6c14\u8c61\u652f\u6491\uff1a%.3f", as.numeric(diag$support_fraction)),
             if (has_ex) sprintf("\uff1bkNN \u5916\u63a8\u7387 %.3f", as.numeric(extrap)) else "")
    } else {
      paste0(sprintf("Marginal support: %.3f", as.numeric(diag$support_fraction)),
             if (has_ex) sprintf("; kNN extrapolation rate %.3f", as.numeric(extrap)) else "")
    })
  }
  cf <- diag$counterfactual_diagnostics
  if (is.list(cf) && length(cf)) {
    key_labels <- c(
      rc_score_linear = if (zh) "RC \u5f97\u5206\uff08\u7ebf\u6027\uff09" else "RC score (linear)",
      rc_score_linear_upper95 = if (zh) "RC \u5f97\u5206 95% \u4e0a\u754c" else "RC score 95% upper bound",
      rc_score_last_block = if (zh) "\u6700\u540e\u4e00\u5757 RC \u5f97\u5206" else "RC score, last block",
      interaction_rho_lb_raw = if (zh) "\u4ea4\u4e92\u4e0b\u754c\uff08\u539f\u59cb\uff09" else "Interaction bound (raw)",
      interaction_rho_lb_log = if (zh) "\u4ea4\u4e92\u4e0b\u754c\uff08log\uff09" else "Interaction bound (log)",
      optimal_power_gamma = if (zh) "\u63a8\u8350\u5e42\u6b21" else "Recommended power",
      floor_saturation_rate = if (zh) "\u4e0b\u9650\u9971\u548c\u7387" else "Floor saturation",
      ceiling_saturation_rate = if (zh) "\u4e0a\u9650\u9971\u548c\u7387" else "Ceiling saturation",
      residual_fresh_share = if (zh) "\u975e\u6301\u7eed\u6b8b\u5dee\u5360\u6bd4" else "Non-persistent residual share"
    )
    shown_keys <- names(key_labels)[vapply(names(key_labels), function(k) !is.null(cf[[k]]), TRUE)]
    if (length(shown_keys)) {
      rows <- lapply(shown_keys, function(k) list(unname(key_labels[[k]]), cf[[k]]))
      lines <- c(lines, "", if (zh) "\u53cd\u4e8b\u5b9e\u53ef\u5206\u79bb\u6027\uff1a" else "Counterfactual separability:",
                 .nm_text_table(c("metric", "value"), rows))
    }
  } else {
    lines <- c(lines, if (zh) "\u6ca1\u6709\u53cd\u4e8b\u5b9e\u57fa\u7ebf\uff1a\u65e0\u6cd5\u8ba1\u7b97\u6b8b\u5dee\u53ef\u5206\u79bb\u6027\u3002"
               else "No factual baseline: the residual separability could not be computed.")
  }
  warns <- as.character(diag$warnings %||% character())
  if (length(warns)) {
    lines <- c(lines, "", if (zh) "\u9700\u8981\u6ce8\u610f\uff1a" else "Warnings:",
               paste0("  - ", warns), "",
               if (zh) "\u8bfb\u8d8b\u52bf\u524d\u5148\u5904\u7406\u4e0a\u9762\u8fd9\u4e9b\uff1a\u6b8b\u5dee\u91cc\u4ecd\u6709\u6c14\u8c61\u7ed3\u6784\u65f6\uff0c\u53cd\u4e8b\u5b9e\u4f1a\u5e26\u504f\u3002"
               else "Read the trend only after these: residual meteorological structure biases the counterfactual.")
  } else {
    lines <- c(lines, "", if (zh) "\u6ca1\u6709\u89e6\u53d1\u4efb\u4f55\u68c0\u67e5\uff1a\u5728\u8fd9\u6761\u8bb0\u5f55\u4e0a\uff0c\u53cd\u4e8b\u5b9e\u662f\u7ad9\u5f97\u4f4f\u7684\u3002"
               else "No check fired: on this record the counterfactual holds up.")
  }
  paste(lines, collapse = "\n")
}

#' Thermal mediation audit reading (`nm_audit_thermal_mediation` result).
#' @noRd
.nm_mediation_reading <- function(res) {
  rows <- list(
    list("target", as.character(res$target_col %||% "")),
    list("temperature column", sprintf("%s (%s)", as.character(res$temp_col %||% ""),
                                       as.character(res$temp_unit_detected %||% ""))),
    list("rows used", .nm_count(res$n_obs %||% 0L)),
    list("heating base (C)", res$heating_base_c),
    list("heating kink slope (+/- SE)", sprintf("%s +/- %s (z=%s, p=%s)",
                                                .nm_num(res$heating_kink_slope),
                                                .nm_num(res$heating_kink_se),
                                                .nm_num(res$heating_kink_z, 3),
                                                .nm_num(res$heating_kink_p_value, 4))),
    list("smooth direct T slope (+/- SE)", sprintf("%s +/- %s",
                                                   .nm_num(res$smooth_temp_slope),
                                                   .nm_num(res$smooth_temp_se))),
    list("HDD share of thermal variance", if (is.finite(res$hdd_variance_share %||% NA_real_))
         sprintf("%.1f%%", 100 * as.numeric(res$hdd_variance_share)) else "\u2014"),
    list("thermal signal R\u00b2", res$thermal_signal_r2)
  )
  if (!is.null(res$warm_kink_slope) && is.finite(as.numeric(res$warm_kink_slope))) {
    rows[[length(rows) + 1L]] <- list(
      sprintf("warm kink (T > %s C)", .nm_num(res$warm_base_c)),
      sprintf("%s +/- %s (p=%s)", .nm_num(res$warm_kink_slope),
              .nm_num(res$warm_kink_se), .nm_num(res$warm_kink_p_value, 4))
    )
  }
  if (!is.null(res$rdd_jump) && is.finite(as.numeric(res$rdd_jump))) {
    rows[[length(rows) + 1L]] <- list(
      "heating-switch RDD jump",
      sprintf("%s +/- %s (p=%s)", .nm_num(res$rdd_jump),
              .nm_num(res$rdd_se), .nm_num(res$rdd_p_value, 4))
    )
  }
  risk <- as.character(res$over_adjustment_risk %||% "unknown")
  rows[[length(rows) + 1L]] <- list("over-adjustment risk", risk)
  rec <- if (risk %in% c("high", "moderate")) {
    "Use path-specific deweathering (Estimand A or Estimand C with decouple_direct_thermal) rather than full thermal resampling."
  } else {
    "Low thermal mediation risk; standard full meteorological normalisation is acceptable."
  }
  lines <- c(
    "Thermal mediation audit (nm_audit_thermal_mediation):",
    "",
    .nm_text_table(c("", "value"), rows),
    "",
    paste0("Recommendation: ", rec)
  )
  warns <- as.character(res$warnings %||% character())
  if (length(warns)) lines <- c(lines, "", "Warnings:", paste0("  - ", warns))
  paste(lines, collapse = "\n")
}

#' Tracer-ratio normalisation reading (`nm_normalise_tracer_ratio` result or table + summary).
#' @noRd
.nm_tracer_reading <- function(res, summary = NULL) {
  if (inherits(res, "nm_tracer_ratio_result")) {
    df <- res$df
    meta <- as.list(summary(res))
    warns <- as.character(res$warnings %||% character())
  } else {
    df <- as.data.frame(res)
    meta <- summary
    warns <- character()
  }
  lines <- character()
  if (is.list(meta) && length(meta)) {
    rows <- list()
    if (!is.null(meta$target_col) && !is.null(meta$tracer_col)) {
      rows[[length(rows) + 1L]] <- list("target / tracer", paste0(meta$target_col, " / ", meta$tracer_col))
    }
    for (pair in list(
      c("target_bg_median", "target background (median)"),
      c("tracer_bg_median", "tracer background (median)"),
      c("reference_tracer_excess", "reference tracer excess"),
      c("masked_low_snr_fraction", "masked low-SNR share"),
      c("dispersion_wrf", "dispersion cancellation WRF"),
      c("trend_observed_per_year", "observed trend (/yr)"),
      c("trend_normalised_per_year", "normalised trend (/yr)"),
      c("trend_ratio_per_year", "ratio trend (/yr)")
    )) {
      val <- meta[[pair[1]]]
      if (!is.null(val) && is.finite(suppressWarnings(as.numeric(val)))) {
        v <- as.numeric(val)
        fmt <- if (pair[1] %in% c("masked_low_snr_fraction", "dispersion_wrf")) sprintf("%.1f%%", 100 * v) else v
        rows[[length(rows) + 1L]] <- list(pair[2], fmt)
      }
    }
    if (length(rows)) {
      lines <- c("Tracer-ratio deweathering (nm_normalise_tracer_ratio):", "",
                 .nm_text_table(c("", "value"), rows))
    }
  }
  if (is.data.frame(df) && nrow(df) && all(c("date", "observed", "normalised") %in% names(df))) {
    lines <- c(lines, if (length(lines)) "" else NULL, .nm_normalised_reading(df))
  }
  if (length(warns)) lines <- c(lines, "", "Warnings:", paste0("  - ", warns))
  paste(lines, collapse = "\n")
}

#' Diurnal well-mixed layer EIV audit reading (`nm_audit_diurnal_eiv` result).
#' @noRd
.nm_eiv_audit_reading <- function(res) {
  pct <- function(x) if (!is.null(x) && is.finite(as.numeric(x))) sprintf("%.1f%%", 100 * as.numeric(x)) else "\u2014"
  rows <- list(
    list("rows (day / night)", sprintf("%s (%s / %s)",
                                       .nm_count(res$n_obs %||% 0L),
                                       .nm_count(res$n_day %||% 0L),
                                       .nm_count(res$n_night %||% 0L))),
    list("full trend (/yr)", res$trend_full_per_year),
    list("afternoon anchor trend (/yr)", res$trend_day_anchor_per_year),
    list("night trend (/yr)", res$trend_night_per_year),
    list("paired night - day drift (/yr)", sprintf("%s +/- %s (p=%s)",
                                                   .nm_num(res$trend_night_minus_day_per_year),
                                                   .nm_num(res$trend_diff_se_per_year),
                                                   .nm_num(res$trend_diff_p_value, 4))),
    list("stability-proxy leakage R\u00b2 (day / night)", sprintf("%s / %s (ratio=%s)",
                                                                 pct(res$day_proxy_leakage_r2),
                                                                 pct(res$night_proxy_leakage_r2),
                                                                 .nm_num(res$leakage_ratio_night_over_day, 3))),
    list("stagnation divergence Spearman r", sprintf("%s (p=%s)",
                                                     .nm_num(res$stagnation_divergence_spearman, 3),
                                                     .nm_num(res$stagnation_divergence_p_value, 4))),
    list("severity", as.character(res$severity %||% "unknown"))
  )
  lines <- c("Diurnal BLH EIV audit (nm_audit_diurnal_eiv):", "",
             .nm_text_table(c("", "value"), rows))
  warns <- as.character(res$warnings %||% character())
  if (length(warns)) lines <- c(lines, "", "Warnings:", paste0("  - ", warns))
  paste(lines, collapse = "\n")
}

#' SIMEX attenuation-corrected deweathering reading.
#' @noRd
.nm_simex_reading <- function(res, summary = NULL) {
  if (inherits(res, "nm_simex_result")) {
    df <- res$df
    meta <- as.list(summary(res))
    warns <- as.character(res$warnings %||% character())
  } else {
    df <- as.data.frame(res)
    meta <- summary
    warns <- character()
  }
  lines <- character()
  if (is.list(meta) && length(meta)) {
    rows <- list()
    for (pair in list(
      c("noisy_vars", "perturbed covariates"),
      c("noise_mode", "noise mode"),
      c("extrapolant", "extrapolant"),
      c("trend_estimator", "trend estimator"),
      c("trend_naive_per_year", "naive trend (/yr)"),
      c("trend_simex_per_year", "SIMEX-debiased trend (/yr)"),
      c("trend_simex_se_per_year", "SIMEX SE (/yr)"),
      c("trend_simex_linear_per_year", "linear extrapolant (/yr)"),
      c("trend_correction_per_year", "EIV bias correction (/yr)"),
      c("attenuation_ratio", "attenuation ratio"),
      c("wrf_naive", "WRF (naive)"),
      c("wrf_simex", "WRF (SIMEX)")
    )) {
      val <- meta[[pair[1]]]
      if (!is.null(val) && !(is.numeric(val) && !is.finite(val))) {
        rows[[length(rows) + 1L]] <- list(pair[2], val)
      }
    }
    if (length(rows)) {
      lines <- c("SIMEX EIV debiasing (nm_simex_deweather):", "",
                 .nm_text_table(c("", "value"), rows))
    }
  }
  if (is.data.frame(df) && nrow(df) && all(c("date", "observed", "normalised") %in% names(df))) {
    lines <- c(lines, if (length(lines)) "" else NULL, .nm_normalised_reading(df))
  }
  if (length(warns)) lines <- c(lines, "", "Warnings:", paste0("  - ", warns))
  paste(lines, collapse = "\n")
}

#' Meteorological regression calibration reading (`nm_calibrate_met_errors` result).
#' @noRd
.nm_calibration_reading <- function(res) {
  rows <- list(
    list("column calibrated", sprintf("%s -> %s", as.character(res$met_col %||% ""),
                                      as.character(res$output_col %||% ""))),
    list("reference / model / mode", sprintf("%s / %s / %s",
                                             as.character(res$reference_col %||% ""),
                                             as.character(res$model_type %||% ""),
                                             as.character(res$noise_mode %||% ""))),
    list("validation rows", .nm_count(res$n_validation %||% 0L)),
    list("reliability (overall / day / night)", sprintf("%s / %s / %s",
                                                        .nm_num(res$reliability_overall, 3),
                                                        .nm_num(res$reliability_day, 3),
                                                        .nm_num(res$reliability_night, 3))),
    list("error SD (overall / day / night)", sprintf("%s / %s / %s (AR1 rho=%s)",
                                                     .nm_num(res$error_sd, 3),
                                                     .nm_num(res$error_sd_day, 3),
                                                     .nm_num(res$error_sd_night, 3),
                                                     .nm_num(res$error_autocorr, 3))),
    list("OOF RMSE (before -> after)", sprintf("%s -> %s", .nm_num(res$rmse_before), .nm_num(res$rmse_after))),
    list("OOF r (before -> after)", sprintf("%s -> %s", .nm_num(res$corr_before, 3), .nm_num(res$corr_after, 3))),
    list("bias (before -> after)", sprintf("%s -> %s", .nm_num(res$bias_before), .nm_num(res$bias_after)))
  )
  lines <- c("Meteorological regression calibration (nm_calibrate_met_errors):", "",
             .nm_text_table(c("", "value"), rows))
  warns <- as.character(res$warnings %||% character())
  if (length(warns)) lines <- c(lines, "", "Warnings:", paste0("  - ", warns))
  paste(lines, collapse = "\n")
}

#' Zero-sonde latent BLH RTS Kalman fusion reading (`nm_fuse_latent_blh` result).
#' @noRd
.nm_blh_reading <- function(res) {
  proxies <- as.character(res$proxy_cols %||% character())
  rows <- list(
    list("column fused", sprintf("%s -> %s", as.character(res$blh_col %||% ""),
                                 as.character(res$output_col %||% ""))),
    list("model / tau (hours)", sprintf("%s / %s", as.character(res$model_type %||% ""),
                                        .nm_num(res$kalman_tau_hours))),
    list("independent proxies", sprintf("%d (%s)", length(proxies), paste(proxies, collapse = ", "))),
    list("proxy IV OOF R\u00b2 (log)", if (is.finite(res$proxy_r2_oof %||% NA_real_))
         sprintf("%.1f%%", 100 * as.numeric(res$proxy_r2_oof)) else "\u2014"),
    list("log-BLH noise SD (day / night / signal)", sprintf("%s / %s / %s",
                                                            .nm_num(res$estimated_day_noise_sd, 3),
                                                            .nm_num(res$estimated_night_noise_sd, 3),
                                                            .nm_num(res$estimated_signal_sd, 3))),
    list("mean Kalman gain (day / night)", sprintf("%s / %s",
                                                   .nm_num(res$kalman_weight_day, 3),
                                                   .nm_num(res$kalman_weight_night, 3)))
  )
  lines <- c("Latent multi-proxy BLH fusion (nm_fuse_latent_blh):", "",
             .nm_text_table(c("", "value"), rows))
  warns <- as.character(res$warnings %||% character())
  if (length(warns)) lines <- c(lines, "", "Warnings:", paste0("  - ", warns))
  paste(lines, collapse = "\n")
}

#' World-model multi-species de-weathering reading.
#' @noRd
.nm_world_model_reading <- function(result, summary = NULL) {
  df <- as.data.frame(result)
  obs_cols <- grep("_observed$", names(df), value = TRUE)
  species <- sub("_observed$", "", obs_cols)
  if (!length(species)) return(.nm_data_reading(df, name = "the world-model output"))
  rows <- list()
  for (sp in species) {
    cn <- paste0(sp, "_normalised")
    if (!cn %in% names(df)) next
    obs <- suppressWarnings(as.numeric(df[[paste0(sp, "_observed")]]))
    norm <- suppressWarnings(as.numeric(df[[cn]]))
    ok <- is.finite(obs) & is.finite(norm)
    if (any(ok)) {
      base <- mean(obs[ok])
      nm_m <- mean(norm[ok])
      part <- nm_m - base
      chg <- if (abs(base) > 0) sprintf("%+.1f %%", 100 * part / base) else "\u2014"
      rows[[length(rows) + 1L]] <- list(sp, .nm_num(base), .nm_num(nm_m), .nm_num(part), chg)
    }
  }
  lines <- c(
    sprintf("World-model de-weathering: %s rows, %d species (%s).",
            .nm_count(nrow(df)), length(species), paste(species, collapse = ", ")),
    "",
    .nm_text_table(c("species", "mean observed", "mean normalised", "met part", "change"), rows)
  )
  gain <- if (is.list(summary)) summary$separability_gain else NULL
  if (is.list(gain) && length(gain)) {
    keep <- intersect(c("mean_rho_lb_raw", "mean_rho_lb_latent", "rho_lb_reduction",
                        "mean_rc_raw", "mean_rc_latent"), names(gain))
    if (length(keep)) {
      grows <- lapply(keep, function(k) list(k, .nm_num(gain[[k]])))
      lines <- c(lines, "", "Separability certificate (latent against raw):", "",
                 .nm_text_table(c("metric", "value"), grows))
      red <- suppressWarnings(as.numeric(gain$rho_lb_reduction))
      if (length(red) == 1L && is.finite(red) && red < 0) {
        lines <- c(lines, "rho_lb_reduction is negative: on this record the latent split did not beat raw chemistry \u2014 read any trend from it with that caveat.")
      }
    }
  }
  paste(lines, collapse = "\n")
}
