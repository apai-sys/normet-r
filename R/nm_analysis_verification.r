# Skill scores for probabilistic forecasts: CRPS and its pinball components
#
# Ported from Python normet analysis/verification.py. Point forecasts are verified
# by nm_Stats (FAC2, RMSE, ...). The question those cannot answer is the one every
# comparison with a baseline must settle: how much better is the forecast, in the
# spread it carries, than the climatology or persistence it is up against? The
# Continuous Ranked Probability Score (CRPS) scores a forecast's whole distribution
# against the observation; it is non-negative, in the same units as the quantity,
# and is the standard skill score for probabilistic forecasts (Gneiting and
# Raftery, 2005, Journal of the American Statistical Association 100:724).
#
# - nm_pinball_loss        : the quantile (pinball) loss at one quantile level --
#                            the elementary score the others are built from.
# - nm_crps_from_quantiles : the CRPS of a quantile forecast, by exact
#                            integration; the qNNN columns a normalise run returns
#                            (with quantiles) are its direct input.
# - nm_crps_from_samples   : the CRPS of ensemble samples, each sample carrying its
#                            rank as a quantile level. The wide table a normalise
#                            run returns with aggregate = FALSE is its direct input.
# - nm_crps_observed       : the point forecast's reference on a skill table: its
#                            MAE read as a normal's own MAE (sigma * sqrt(2/pi)), so
#                            the score is the sigma that would carry it -- the MAE
#                            times sqrt(pi/2) ~= 1.253 -- which puts model and
#                            baseline on one scale.
#
# The first three scores are comparable on equal records with the same units;
# nm_crps_observed is the reference a point forecast carries on the same record.

#' A point forecast's MAE read as a normal's own MAE (sigma * sqrt(2/pi)),
#' multiplied back to the sigma that would carry it: sqrt(pi/2).
#' @keywords internal
.NM_POINT_MASS_FACTOR <- sqrt(pi / 2.0)

#' Validate a quantile level and return it in (0, 1).
#' @noRd
.nm_quantile_level <- function(q, what = "quantile level") {
  level <- suppressWarnings(as.numeric(q))
  if (length(level) != 1L || is.na(level)) {
    stop(sprintf("%s %s is not a number.", what, deparse(q)), call. = FALSE)
  }
  if (!(level > 0 && level < 1)) {
    stop(sprintf("%s must be in (0, 1): got %s", what, deparse(level)), call. = FALSE)
  }
  level
}

#' The level a quantile column names: q025 -> 0.025, else itself.
#' @noRd
.nm_column_level <- function(name) {
  s <- as.character(name)
  if (grepl("^q[0-9]+$", s)) {
    return(as.integer(sub("^q", "", s)) / 1000)
  }
  .nm_quantile_level(name, sprintf("the quantile label '%s'", s))
}

#' The observation as a one-dimensional numeric vector.
#' @noRd
.nm_obs_array <- function(obs) {
  o <- if (is.data.frame(obs) || data.table::is.data.table(obs)) {
    if (ncol(obs) != 1L) stop("The observation must be one value per row.", call. = FALSE)
    as.numeric(obs[[1L]])
  } else {
    as.numeric(obs)
  }
  if (length(dim(o)) > 1L) {
    stop("The observation must be one value per row.", call. = FALSE)
  }
  o
}

#' One value per row, one column where a frame is passed.
#' @noRd
.nm_single_column <- function(x, what) {
  if (is.data.frame(x) || data.table::is.data.table(x)) {
    if (ncol(x) != 1L) {
      stop(sprintf("%s must be one value per row.", what), call. = FALSE)
    }
    return(as.numeric(x[[1L]]))
  }
  v <- as.numeric(x)
  if (length(dim(v)) > 1L) {
    stop(sprintf("%s must be one value per row.", what), call. = FALSE)
  }
  v
}

#' The quantile forecast as a (rows, levels) numeric matrix and its levels.
#'
#' A frame carries one column per level: its qNNN columns where quantiles is left
#' out, else the named columns. A matrix's columns are the levels, and then
#' quantiles must be given. One level is a point prediction, not a distribution to
#' score.
#' @noRd
.nm_levels_and_values <- function(preds, quantiles) {
  if (is.data.frame(preds) || data.table::is.data.table(preds)) {
    frame <- as.data.frame(preds)
    if (is.null(quantiles)) {
      names_ <- sort(grep("^q[0-9]+$", names(frame), value = TRUE))
      if (length(names_) < 2L) {
        stop(
          "A quantile frame needs its levels labelled qNNN (e.g. q025, q500, q975): ",
          "pass quantiles = to name them.",
          call. = FALSE
        )
      }
    } else {
      names_ <- as.character(quantiles)
      missing_ <- setdiff(names_, names(frame))
      if (length(missing_)) {
        stop(sprintf("No such column(s) in the frame: %s", paste(missing_, collapse = ", ")),
          call. = FALSE
        )
      }
    }
    levels_ <- vapply(names_, .nm_column_level, numeric(1))
    p <- as.matrix(frame[, names_, drop = FALSE])
  } else {
    # A bare vector is one level: a point prediction, not a distribution. (As a
    # matrix it would read as n rows of one level and ask for the levels it
    # cannot know; the vector case is the point-prediction error, as py's.)
    if (is.null(dim(preds))) {
      stop("One level is a point prediction: score it with nm_crps_observed.", call. = FALSE)
    }
    p <- as.matrix(preds)
    if (nrow(p) > 0 && ncol(p) == 0L) {
      stop("One level is a point prediction: score it with nm_crps_observed.", call. = FALSE)
    }
    if (length(dim(p)) != 2L) {
      stop("A quantile array needs a shape (rows, levels).", call. = FALSE)
    }
    if (is.null(quantiles)) {
      stop("An array of quantiles needs quantiles = to say what level each is.", call. = FALSE)
    }
    if (length(quantiles) != ncol(p)) {
      stop(sprintf("%d levels for a table of %d levels.", length(quantiles), ncol(p)),
        call. = FALSE
      )
    }
    levels_ <- vapply(quantiles, .nm_quantile_level, numeric(1))
  }
  if (nrow(p) == 0L) {
    stop("Nothing to score: the record is empty.", call. = FALSE)
  }
  if (length(unique(levels_)) != length(levels_)) {
    stop("The quantile levels repeat.", call. = FALSE)
  }
  list(p = p, levels = levels_)
}

#' One row's CRPS, exactly.
#'
#' The CDF is the piecewise-linear curve through the row's quantile points
#' (value, level): flat 0 below the smallest value, flat 1 above the largest, a
#' repeated value a vertical piece of measure zero, and the score is the integral
#' of (F - 1{x >= y})^2. On the break-point grid of the distinct values and y the
#' integrand is a quadratic per interval -- the indicator is constant on each,
#' since y is one of the break points -- and the pieces are integrated exactly,
#' tails and off-span observations included.
#' @noRd
.nm_row_crps <- function(vs, tv, y) {
  ord <- order(vs, method = "radix")  # stable, as numpy's kind = "stable"
  vs <- vs[ord]
  tv <- tv[ord]
  v <- unique(vs)  # the distinct values, in order
  inv <- match(vs, v)
  m <- length(v)
  u <- as.numeric(tapply(tv, inv, max))  # a value group's level: its highest
  grid <- sort(unique(c(v, y)))
  pos <- findInterval(grid, v)  # the largest v <= grid, 1-based (0 below all)
  if (m >= 2L) {
    i <- pmin(pmax(pos, 1L), m - 1L)
    denom <- v[i + 1L] - v[i]
    t <- ifelse(denom > 0, (grid - v[i]) / ifelse(denom > 0, denom, 1), 0)
    base <- u[i] + t * (u[i + 1L] - u[i])
  } else {
    base <- numeric(length(grid))
  }
  fr <- ifelse(
    grid >= v[m],
    1.0,
    ifelse(grid == v[1L], u[1L], ifelse(grid > v[1L], base, 0.0))
  )
  fl <- ifelse(grid <= v[1L], 0.0, ifelse(grid > v[m], 1.0, base))
  a <- fr[-length(fr)]  # each interval's CDF at its left end
  b <- fl[-1L]  # and its right end
  d <- diff(grid)
  ind <- as.numeric(grid[-length(grid)] >= y)  # 1{x >= y} on the interval
  c_ <- a - ind
  slope <- ifelse(d > 0, (b - a) / ifelse(d > 0, d, 1), 0.0)
  seg <- c_ * c_ * d + c_ * slope * d * d + (slope * slope * d * d * d) / 3.0
  sum(seg)
}

#' The CRPS of quantile forecasts p (rows x levels matrix) at levels against y
#' (one per row): the mean of the rows' exact scores.
#' @noRd
.nm_crps_rows <- function(p, levels, y) {
  n <- nrow(p)
  total <- 0.0
  for (i in seq_len(n)) {
    total <- total + .nm_row_crps(p[i, ], levels, y[i])
  }
  total / n
}

#' The quantile (pinball) loss of a forecast against the observation at one level
#'
#' For the residual r = obs - pred the loss is max(q r, (q-1) r): an under-forecast
#' costs q per unit short, an over-forecast 1 - q; the mean is lowest when the
#' forecast is the true q-quantile, and at q = 0.5 it is half the mean absolute
#' error. Non-finite rows are dropped, as the rest of the package scores them.
#'
#' @param preds The forecast's quantile column (or one sample of it); one value per
#'   row. A vector, or a one-column data frame.
#' @param obs The observation; one value per row, the same rows.
#' @param q The quantile level, in (0, 1), that preds forecasts.
#' @return The mean pinball loss over the finite rows, in the data's units.
#' @export
nm_pinball_loss <- function(preds, obs, q) {
  level <- .nm_quantile_level(q)
  p <- .nm_single_column(preds, "A single quantile's forecast")
  o <- .nm_obs_array(obs)
  if (length(p) != length(o)) {
    stop(sprintf("The forecast has %d rows and the observation %d.", length(p), length(o)),
      call. = FALSE
    )
  }
  mask <- is.finite(p) & is.finite(o)
  if (!any(mask)) {
    stop("Nothing to score: no finite forecast-observation row.", call. = FALSE)
  }
  r <- o[mask] - p[mask]
  mean(pmax(level * r, (level - 1) * r))
}

#' The CRPS of a quantile forecast against the observation
#'
#' The forecast's distribution is the CDF linearly interpolated through its
#' quantile points, and the score is the squared distance of that CDF from the
#' observation's, integrated exactly -- the continuous form the pinball sum is a
#' trapezoidal rule for (Gneiting and Raftery 2005, in the quantile form). A
#' frame's qNNN columns are its levels; a matrix's columns are the levels, named
#' by quantiles. With few levels the interpolation is coarse and the score reads
#' high: pass the levels the forecast actually carries.
#'
#' @param preds One value per level and per row, in any column order: a data frame
#'   (its qNNN columns the levels, or the columns named by quantiles), or a
#'   (rows, levels) matrix.
#' @param obs The observation, one per row of preds.
#' @param quantiles The levels the frame's columns (or the matrix's columns) carry,
#'   for when the frame's columns are not its qNNN names. Required for a matrix.
#' @return The CRPS over the finite rows, in the data's units.
#' @export
nm_crps_from_quantiles <- function(preds, obs, quantiles = NULL) {
  lv <- .nm_levels_and_values(preds, quantiles)
  p <- lv$p
  o <- .nm_obs_array(obs)
  if (nrow(p) != length(o)) {
    stop(sprintf("The quantiles have %d rows and the observation %d.", nrow(p), length(o)),
      call. = FALSE
    )
  }
  mask <- rowSums(!is.finite(p)) == 0 & is.finite(o)
  if (!any(mask)) {
    stop("Nothing to score: no finite forecast-observation row.", call. = FALSE)
  }
  .nm_crps_rows(p[mask, , drop = FALSE], lv$levels, o[mask])
}

#' The CRPS of ensemble samples against the observation
#'
#' Each sample carries its rank as a quantile level: a row's sorted samples stand
#' at the levels 1/(K+1), ..., K/(K+1), and the score is the same integral the
#' quantile one is. A frame's columns are the samples -- the wide table a
#' normalise run returns with aggregate = FALSE is its direct input; a matrix's
#' columns are the samples.
#'
#' @param samples The ensemble, one value per sample and per row: a data frame or a
#'   (rows, K) matrix.
#' @param obs The observation, one per row.
#' @return The CRPS over the finite rows, in the data's units.
#' @export
nm_crps_from_samples <- function(samples, obs) {
  if (is.data.frame(samples) || data.table::is.data.table(samples)) {
    s <- as.matrix(as.data.frame(samples))
  } else {
    s <- as.matrix(samples)
    if (is.null(dim(s))) s <- matrix(s, ncol = 1L)
  }
  if (length(dim(s)) != 2L) {
    stop("The ensemble needs a shape (rows, samples).", call. = FALSE)
  }
  if (ncol(s) < 2L) {
    stop("One sample is a point prediction: score it with nm_crps_observed.", call. = FALSE)
  }
  o <- .nm_obs_array(obs)
  if (nrow(s) != length(o)) {
    stop(sprintf("The samples have %d rows and the observation %d.", nrow(s), length(o)),
      call. = FALSE
    )
  }
  k <- ncol(s)
  levels_ <- (seq_len(k)) / (k + 1L)
  mask <- rowSums(!is.finite(s)) == 0 & is.finite(o)
  if (!any(mask)) {
    stop("Nothing to score: no finite sample-observation row.", call. = FALSE)
  }
  s <- s[mask, , drop = FALSE]
  s[] <- t(apply(s, 1, sort, method = "radix"))  # the rank is the order
  .nm_crps_rows(s, levels_, o[mask])
}

#' The CRPS reference for a point forecast: sqrt(pi/2) times its MAE
#'
#' A point forecast carries no distribution, so there is no ensemble score to
#' compute for it; what is needed on a skill table is a reference value on the same
#' scale as a spread score. The convention is to read the forecast's mean absolute
#' error as the normal distribution's own MAE -- a Gaussian of standard deviation
#' sigma has MAE sigma * sqrt(2/pi) -- and return the sigma that would carry it,
#' which is the MAE times sqrt(pi/2) ~= 1.253. Quote it as the point forecast's
#' CRPS: it reads about 25 % above its MAE, and a spread forecast's score against
#' it answers "is the spread worth its cost?" -- the value of the spread the spread
#' forecast actually carries, not an error in either number. (A point mass's own
#' CRPS is its MAE exactly; the factor is the normal-scale convention, not the
#' degenerate integral.)
#'
#' @param y_pred The point forecast; one value per row.
#' @param y_true The observation; one value per row, the same rows.
#' @return The point forecast's CRPS reference = sqrt(pi/2) * MAE over the finite
#'   rows, in the data's units.
#' @export
nm_crps_observed <- function(y_pred, y_true) {
  p <- .nm_single_column(y_pred, "The point forecast")
  o <- .nm_obs_array(y_true)
  if (length(p) != length(o)) {
    stop(sprintf("The forecast has %d rows and the observation %d.", length(p), length(o)),
      call. = FALSE
    )
  }
  mask <- is.finite(p) & is.finite(o)
  if (!any(mask)) {
    stop("Nothing to score: no finite forecast-observation row.", call. = FALSE)
  }
  .NM_POINT_MASS_FACTOR * mean(abs(o[mask] - p[mask]))
}

# ---------------------------------------------------------------------------
# Ensemble diagnostics: Fair CRPS, skill score, interval scores/coverage,
# randomized PIT and reliability curves (normet-py analysis/verification.py).
# ---------------------------------------------------------------------------

#' Validate an ensemble and align its finite rows with the observation.
#' @noRd
.nm_sample_matrix_and_obs <- function(samples, obs) {
  s <- if (is.data.frame(samples) || data.table::is.data.table(samples)) {
    as.matrix(as.data.frame(samples))
  } else {
    as.matrix(samples)
  }
  if (is.null(dim(s))) s <- matrix(s, ncol = 1L)
  if (length(dim(s)) != 2L) {
    stop("The ensemble needs a shape (rows, samples).", call. = FALSE)
  }
  if (ncol(s) < 2L) {
    stop("Ensemble diagnostics require at least 2 samples per row.", call. = FALSE)
  }
  storage.mode(s) <- "double"
  o <- .nm_obs_array(obs)
  if (nrow(s) != length(o)) {
    stop(sprintf("The samples have %d rows and the observation %d.", nrow(s), length(o)),
      call. = FALSE
    )
  }
  mask <- rowSums(is.finite(s)) == ncol(s) & is.finite(o)
  if (!any(mask)) {
    stop("Nothing to score: no finite sample-observation row.", call. = FALSE)
  }
  list(s = s[mask, , drop = FALSE], o = o[mask])
}

#' Unbiased (Fair) CRPS of Ensemble Samples
#'
#' The finite-ensemble-size correction of Ferro (2014): the within-ensemble
#' spread uses `1 / (K * (K - 1))` instead of the biased empirical `1 / K^2`,
#' so ensembles with different member counts can be compared directly.
#'
#' @param samples The ensemble, one value per sample and per row: a data frame
#'   or a (rows, K) matrix with at least two samples.
#' @param obs The observation, one per row.
#' @return The mean Fair CRPS over the finite rows, in the data's units.
#' @export
nm_fair_crps_from_samples <- function(samples, obs) {
  so <- .nm_sample_matrix_and_obs(samples, obs)
  s <- so$s
  o <- so$o
  k <- ncol(s)
  s_sorted <- t(apply(s, 1L, sort, method = "radix"))
  term_obs <- rowMeans(abs(s_sorted - o))
  weights <- 2.0 * seq_len(k) - k - 1.0
  term_pair <- rowSums(sweep(s_sorted, 2L, weights, "*")) / (k * (k - 1.0))
  mean(term_obs - term_pair)
}

#' Continuous Ranked Probability Skill Score
#'
#' `1 - CRPS_model / CRPS_reference`: positive when the model beats the
#' reference (climatology, persistence or another forecast).
#'
#' @param crps_model,crps_reference Finite CRPS values; the reference must
#'   be strictly positive.
#' @return The skill score.
#' @export
nm_crps_skill_score <- function(crps_model, crps_reference) {
  cm <- as.numeric(crps_model)[1]
  cr <- as.numeric(crps_reference)[1]
  if (!is.finite(cm) || !is.finite(cr)) {
    stop("Both `crps_model` and `crps_reference` must be finite floats.", call. = FALSE)
  }
  if (cr <= 0) {
    stop(sprintf("`crps_reference` must be strictly positive, got %s.", format(cr)),
      call. = FALSE
    )
  }
  1.0 - cm / cr
}

#' Winkler / Gneiting-Raftery Interval Score
#'
#' The proper score for a central `(1 - alpha)` prediction interval: the
#' interval width plus `2 / alpha` times the distance of observations that
#' fall outside it. Missing rows are dropped.
#'
#' @param lower,upper The interval bounds; one value per row.
#' @param obs The observation; one per row.
#' @param alpha The tail probability, in (0, 1). Default 0.1 (a 90 % interval).
#' @return The mean interval score.
#' @export
nm_interval_score <- function(lower, upper, obs, alpha = 0.1) {
  level <- .nm_quantile_level(alpha, "alpha")
  lo <- .nm_single_column(lower, "The interval's lower bound")
  hi <- .nm_single_column(upper, "The interval's upper bound")
  o <- .nm_obs_array(obs)
  if (!(length(lo) == length(hi) && length(lo) == length(o))) {
    stop(sprintf(
      "Length mismatch among lower (%d), upper (%d), and obs (%d).",
      length(lo), length(hi), length(o)
    ), call. = FALSE)
  }
  mask <- is.finite(lo) & is.finite(hi) & is.finite(o)
  if (!any(mask)) {
    stop("Nothing to score: no finite interval-observation row.", call. = FALSE)
  }
  lm <- lo[mask]
  hm <- hi[mask]
  om <- o[mask]
  if (any(lm > hm)) stop("Lower interval bound exceeds upper bound.", call. = FALSE)
  penalty <- (2.0 / level) * (pmax(lm - om, 0.0) + pmax(om - hm, 0.0))
  mean((hm - lm) + penalty)
}

#' Prediction Interval Coverage, Sharpness and Interval Score
#'
#' Evaluates one or more central prediction intervals: empirical coverage
#' against nominal, mean and median width, and the Winkler interval score.
#' Intervals come from explicit `lower`/`upper` arrays, from a prediction
#' frame's symmetric `qNNN` columns (paired automatically), or from explicit
#' `pairs`.
#'
#' @param preds A frame of quantile predictions with `qNNN` columns, or NULL
#'   when `lower`/`upper` are given.
#' @param obs The observation; one per row.
#' @param lower,upper Explicit interval bounds (with `alpha`).
#' @param alpha Tail probability for explicit bounds.
#' @param pairs A list of `c(lower_col, upper_col, alpha)` triples, or a
#'   three-column matrix/data frame, when `preds`'s columns are not `qNNN`.
#' @return A data frame with `interval`, `nominal_coverage`,
#'   `empirical_coverage`, `coverage_error`, `mean_width`, `median_width`,
#'   `interval_score` and `n`, one row per interval.
#' @export
nm_interval_coverage <- function(preds = NULL, obs = NULL, lower = NULL,
                                 upper = NULL, alpha = NULL, pairs = NULL) {
  if (is.null(obs)) stop("`obs` must be provided.", call. = FALSE)
  o <- .nm_obs_array(obs)
  rows <- list()

  eval_one <- function(name, lo_arr, hi_arr, a_val) {
    mask <- is.finite(lo_arr) & is.finite(hi_arr) & is.finite(o)
    if (!any(mask)) {
      stop(sprintf("Interval '%s' has no finite rows to evaluate.", name), call. = FALSE)
    }
    lm <- lo_arr[mask]
    hm <- hi_arr[mask]
    om <- o[mask]
    if (any(lm > hm)) {
      stop(sprintf("Lower bound exceeds upper bound in interval '%s'.", name),
        call. = FALSE
      )
    }
    emp <- mean(om >= lm & om <= hm)
    widths <- hm - lm
    if (is.null(a_val)) {
      nom <- NA_real_
      cov_err <- NA_real_
      iscore <- NA_real_
    } else {
      nom <- 1.0 - as.numeric(a_val)
      cov_err <- emp - nom
      iscore <- nm_interval_score(lm, hm, om, alpha = a_val)
    }
    data.frame(
      interval = name, nominal_coverage = nom, empirical_coverage = emp,
      coverage_error = cov_err, mean_width = mean(widths),
      median_width = stats::median(widths), interval_score = iscore,
      n = as.integer(sum(mask))
    )
  }

  if (!is.null(lower) && !is.null(upper)) {
    lo_a <- .nm_single_column(lower, "The interval's lower bound")
    hi_a <- .nm_single_column(upper, "The interval's upper bound")
    if (length(lo_a) != length(o) || length(hi_a) != length(o)) {
      stop("`lower`, `upper`, and `obs` must have the same length.", call. = FALSE)
    }
    if (!is.null(alpha)) .nm_quantile_level(alpha, "alpha")
    rows[[1L]] <- eval_one("custom", lo_a, hi_a, alpha)
  } else {
    if (is.null(preds) || !(is.data.frame(preds) || data.table::is.data.table(preds))) {
      stop("Pass a DataFrame to `preds` or explicit `lower`/`upper` arrays.",
        call. = FALSE
      )
    }
    if (nrow(preds) != length(o)) {
      stop(sprintf("`preds` has %d rows and `obs` has %d.", nrow(preds), length(o)),
        call. = FALSE
      )
    }
    spec_pairs <- list()
    if (!is.null(pairs)) {
      if (is.data.frame(pairs) || is.matrix(pairs)) {
        spec_pairs <- lapply(seq_len(nrow(pairs)), function(i) {
          list(as.character(pairs[i, 1L]), as.character(pairs[i, 2L]),
               .nm_quantile_level(pairs[i, 3L], "alpha"))
        })
      } else {
        spec_pairs <- lapply(pairs, function(p) {
          list(as.character(p[1L]), as.character(p[2L]),
               .nm_quantile_level(p[3L], "alpha"))
        })
      }
    } else {
      q_cols <- grep("^q[0-9]+$", names(preds), value = TRUE)
      info <- data.frame(
        level = vapply(q_cols, .nm_column_level, numeric(1)),
        col = q_cols, stringsAsFactors = FALSE
      )
      info <- info[order(info$level, method = "radix"), , drop = FALSE]
      by_level <- stats::setNames(info$col, as.character(round(info$level, 6)))
      used <- character(0)
      for (i in seq_len(nrow(info))) {
        lvl <- info$level[i]
        lo_col <- info$col[i]
        if (lo_col %in% used || lvl >= 0.5) next
        mate <- as.character(round(1.0 - lvl, 6))
        hi_col <- if (mate %in% names(by_level)) by_level[[mate]] else NULL
        if (!is.null(hi_col) && !identical(hi_col, lo_col)) {
          used <- c(used, lo_col, hi_col)
          spec_pairs[[length(spec_pairs) + 1L]] <- list(lo_col, hi_col, 2.0 * lvl)
        }
      }
    }
    if (length(spec_pairs) == 0) {
      stop("No symmetric quantile pairs or interval bounds found to evaluate.",
        call. = FALSE
      )
    }
    for (spec in spec_pairs) {
      lo_col <- spec[[1L]]
      hi_col <- spec[[2L]]
      a_val <- spec[[3L]]
      for (col in c(lo_col, hi_col)) {
        if (!col %in% names(preds)) {
          stop(sprintf("Column '%s' not found in `preds`.", col), call. = FALSE)
        }
      }
      lo_v <- .nm_numeric_column(preds[[lo_col]])
      hi_v <- .nm_numeric_column(preds[[hi_col]])
      rows[[length(rows) + 1L]] <- eval_one(
        paste0(lo_col, "..", hi_col), lo_v, hi_v, a_val
      )
    }
  }
  dplyr::bind_rows(rows)
}

#' Randomized PIT Uniformity Diagnostics
#'
#' The randomized Probability Integral Transform of a sample ensemble should
#' be uniform when the ensemble is calibrated. The returned histogram,
#' moments, Kolmogorov-Smirnov test and a discrete diagnosis
#' (`"well_calibrated"`, `"biased"`, `"under_dispersed"`,
#' `"over_dispersed"`) describe where it departs from uniformity.
#'
#' @param samples The ensemble, one value per sample and per row.
#' @param obs The observation, one per row.
#' @param n_bins Histogram bins over the unit interval. Default 10.
#' @param seed Seed for the randomized transform. The caller's RNG state is
#'   restored afterwards.
#' @return A list with `pit`, `counts`, `edges`, `mean`, `std`, `ks_stat`,
#'   `ks_pvalue` and `diagnosis`.
#' @export
nm_pit_diagnostics <- function(samples, obs, n_bins = 10L, seed = 7654321) {
  nb <- as.integer(n_bins)[1]
  if (is.na(nb) || nb < 2L) stop("`n_bins` must be at least 2.", call. = FALSE)
  so <- .nm_sample_matrix_and_obs(samples, obs)
  s <- so$s
  o <- so$o
  n <- nrow(s)
  k <- ncol(s)

  c_lt <- rowSums(s < o)
  c_eq <- rowSums(s == o)
  u <- .nm_with_local_seed(seed, function() stats::runif(n))
  pit_vals <- pmin(pmax((c_lt + u * (c_eq + 1.0)) / (k + 1.0), 0.0), 1.0)

  edges <- seq(0.0, 1.0, length.out = nb + 1L)
  counts <- graphics::hist(pit_vals, breaks = edges, plot = FALSE,
                           include.lowest = TRUE)$counts
  mean_p <- mean(pit_vals)
  std_p <- if (n > 1L) stats::sd(pit_vals) else 0.0
  ks_res <- suppressWarnings(stats::ks.test(pit_vals, "punif"))
  ks_stat <- as.numeric(ks_res$statistic)
  ks_pval <- as.numeric(ks_res$p.value)

  uniform_std <- 1.0 / sqrt(12.0)
  diag <- if (abs(mean_p - 0.5) > 0.08) {
    "biased"
  } else if (std_p > uniform_std + 0.035 && ks_pval < 0.05) {
    "under_dispersed"
  } else if (std_p < uniform_std - 0.035 && ks_pval < 0.05) {
    "over_dispersed"
  } else if (ks_pval >= 0.05 ||
             (abs(mean_p - 0.5) <= 0.05 && abs(std_p - uniform_std) <= 0.03)) {
    "well_calibrated"
  } else if (std_p > uniform_std) {
    "under_dispersed"
  } else {
    "over_dispersed"
  }

  list(
    pit = pit_vals, counts = counts, edges = edges, mean = mean_p,
    std = std_p, ks_stat = ks_stat, ks_pvalue = ks_pval, diagnosis = diag
  )
}

#' Binned Prediction Reliability and Conditional Bias
#'
#' Bins point predictions by quantile (default) or fixed-width value ranges
#' and reports each bin's observed mean, bias, RMSE and the 10th/90th
#' percentiles of the corresponding observations.
#'
#' @param y_pred The point forecast; one value per row.
#' @param y_true The observation; one per row.
#' @param n_bins Bins. Default 10 (at least 2).
#' @param strategy `"quantile"` (default) or `"uniform"` bin edges.
#' @return A data frame with `bin`, `n`, `pred_mean`, `obs_mean`, `bias`,
#'   `rmse`, `obs_p10` and `obs_p90`.
#' @export
nm_calibration_curve <- function(y_pred, y_true, n_bins = 10L,
                                 strategy = "quantile") {
  nb <- as.integer(n_bins)[1]
  if (is.na(nb) || nb < 2L) stop("`n_bins` must be at least 2.", call. = FALSE)
  if (!strategy %in% c("quantile", "uniform")) {
    stop(sprintf("`strategy` must be 'quantile' or 'uniform', got '%s'.", strategy),
      call. = FALSE
    )
  }
  p <- .nm_single_column(y_pred, "The forecast")
  o <- .nm_obs_array(y_true)
  if (length(p) != length(o)) {
    stop(sprintf("The forecast has %d rows and the observation %d.", length(p), length(o)),
      call. = FALSE
    )
  }
  mask <- is.finite(p) & is.finite(o)
  if (!any(mask)) {
    stop("Nothing to score: no finite forecast-observation row.", call. = FALSE)
  }
  pm <- p[mask]
  om <- o[mask]

  edges <- if (strategy == "quantile") {
    unique(stats::quantile(pm, probs = seq(0.0, 1.0, length.out = nb + 1L),
                           type = 7, names = FALSE))
  } else {
    unique(seq(min(pm), max(pm), length.out = nb + 1L))
  }

  one_row <- function(bin, p_b, o_b) {
    data.frame(
      bin = as.integer(bin), n = as.integer(length(p_b)),
      pred_mean = mean(p_b), obs_mean = mean(o_b), bias = mean(p_b - o_b),
      rmse = sqrt(mean((p_b - o_b)^2)),
      obs_p10 = as.numeric(stats::quantile(o_b, 0.1, type = 7, names = FALSE)),
      obs_p90 = as.numeric(stats::quantile(o_b, 0.9, type = 7, names = FALSE))
    )
  }

  if (length(edges) < 2L) {
    return(one_row(0L, pm, om))
  }

  bin_idx <- pmin(
    pmax(findInterval(pm, edges, left.open = TRUE) - 1L, 0L),
    length(edges) - 2L
  )
  rows <- list()
  for (k in 0L:(length(edges) - 2L)) {
    sel <- bin_idx == k
    if (!any(sel)) next
    rows[[length(rows) + 1L]] <- one_row(k, pm[sel], om[sel])
  }
  dplyr::bind_rows(rows)
}
