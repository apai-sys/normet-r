#' Prepare and Standardize Date Column in Panel Data
#' @description
#' Ensures the input data frame contains a valid datetime column,
#' converts it to POSIXct format (UTC) if needed, and renames it to "date".
#'
#' @param df A data frame containing at least one datetime-like column.
#' @param prefer Optional string specifying which column to prioritize as the date column.
#' @param verbose Logical flag to enable progress messages.
#'
#' @importFrom lubridate yday wday hour
#' @importFrom data.table as.data.table is.data.table setDT setorder setnames
#'
#' @return A data frame with a standardized "date" column of POSIXct type (UTC).
#'
#' @examples
#' df <- nm_process_date(my1, verbose = FALSE)
#' head(df$date)
#'
#' @export
nm_process_date <- function(df, prefer = NULL, verbose = TRUE) {
  # 1. Check if 'date' already exists and is valid
  if ("date" %in% names(df) && inherits(df$date, c("POSIXct", "Date"))) {
    # Keep a POSIXct column's own time zone (an absolute instant either way;
    # the label decides whether nm_add_date_variables(local_time = TRUE) has
    # a civil clock to read). Date columns and untagged times are UTC.
    tz <- attr(df$date, "tzone")
    if (inherits(df$date, "Date") || length(tz) == 0L || !nzchar(tz[1])) tz <- "UTC"
    df$date <- as.POSIXct(df$date, tz = tz)
    return(df)
  }

  # 2. Try rownames
  if (inherits(row.names(df), "POSIXct")) {
    df$date <- as.POSIXct(row.names(df), tz = "UTC")
    row.names(df) <- NULL
    if (verbose) message("Extracted date from rownames.")
    return(df)
  }

  # 3. Search for existing POSIXct/Date columns
  time_columns <- names(df)[sapply(df, function(x) inherits(x, c("POSIXct", "Date")))]

  # 4. If none found, try regex matching on strings
  if (length(time_columns) == 0) {
    # Look for patterns like YYYY-MM-DD or YYYY/MM/DD
    candidates <- names(df)[sapply(df, function(x) {
      if (!is.character(x) && !is.factor(x)) return(FALSE)
      # Check first non-NA value to speed up
      val <- na.omit(as.character(x))[1]
      if (is.na(val)) return(FALSE)
      return(grepl("^\\d{4}[-/]\\d{1,2}[-/]\\d{1,2}", val))
    })]

    for (c in candidates) {
      # Parse value by value: as.POSIXct() would drop the time from
      # "2020-01-31T13:00" and ignore a "+01:00" offset. Offsets are applied
      # each by its own, so dates across a daylight-saving change are UTC.
      try_date <- .to_datetime_coerced(df[[c]])

      # Check if conversion was successful (mostly valid dates)
      if (inherits(try_date, "POSIXct") && mean(is.na(try_date)) < 0.5) {
        df$date <- try_date
        if (verbose) message("Converted column '", c, "' to POSIXct (UTC) and set as 'date'.")
        return(df)
      }
    }
    stop("No datetime column found. Please provide a column with 'YYYY-MM-DD HH:MM:SS' format.")
  }

  # 5. Select based on preference
  chosen <- if (!is.null(prefer) && prefer %in% time_columns) prefer else time_columns[1]
  tz <- attr(df[[chosen]], "tzone")
  if (inherits(df[[chosen]], "Date") || length(tz) == 0L || !nzchar(tz[1])) tz <- "UTC"
  df$date <- as.POSIXct(df[[chosen]], tz = tz)

  return(df)
}


#' Check Data Validity
#'
#' Validates the target and (optionally) the requested covariates, then
#' restricts the table to \code{date}, the target (renamed \code{value}) and
#' the covariates that are present. Covariates listed but absent from the
#' table are dropped with a warning unless \code{strict_covariates = TRUE},
#' which raises an error naming them; the four generated calendar features
#' (\code{date_unix}, \code{day_julian}, \code{weekday}, \code{hour}) are
#' exempt from that check because \code{\link{nm_add_date_variables}} adds
#' them later.
#'
#' @keywords internal
nm_check_data <- function(dt, covariates, target, strict_covariates = FALSE) {
  log <- nm_get_logger("data.prepare.check")

  if (!data.table::is.data.table(dt)) data.table::setDT(dt)

  # 1. Check target column
  if (!target %in% names(dt)) {
    log$error("Target variable '%s' not found.", target)
    stop("Target variable not found.")
  }

  # 2. Check covariates. The generated calendar features are checked after
  #    preparation, not here: they do not exist in the raw table yet.
  if (isTRUE(strict_covariates)) {
    builtin_time <- c("date_unix", "day_julian", "weekday", "hour")
    missing_cov <- setdiff(setdiff(covariates, builtin_time), names(dt))
    if (length(missing_cov) > 0) {
      log$error("Requested covariate(s) not found: %s", paste(missing_cov, collapse = ", "))
      stop("Requested covariate(s) not found in data: ",
        paste(missing_cov, collapse = ", "),
        call. = FALSE
      )
    }
  } else {
    missing_vars <- setdiff(covariates, names(dt))
    if (length(missing_vars) > 0) {
      log$warn("Missing covariates excluded: %s", paste(missing_vars, collapse = ", "))
    }
  }
  present_covariates <- intersect(covariates, names(dt))
  if (length(present_covariates) == 0) {
    log$warn("No requested covariates found; proceeding with 'date' + target only.")
  }

  # 3. Select relevant columns (Safe Unique Selection)
  # Prevent error if 'date' or the target is accidentally included in
  # covariates. Parenthesise the variable: with a single column and
  # `with = FALSE`, data.table would otherwise read the symbol as a column name.
  selected_columns <- unique(c("date", target, present_covariates))
  dt <- dt[, (selected_columns), with = FALSE]

  # 4. Rename target to 'value'
  if (target != "value") {
    data.table::setnames(dt, old = target, new = "value")
  }

  # 5. Check date validity
  if (!"date" %in% names(dt)) stop("Input data must contain a 'date' column.")

  if (any(is.na(dt$date))) {
    log$error("`date` column contains NA values. Please clean the timeline.")
    stop("`date` contains NA.")
  }

  # 6. Ensure POSIXct (UTC)
  if (!inherits(dt$date, "POSIXct")) {
    dt[, date := as.POSIXct(date, tz = "UTC")]
  }

  return(dt)
}


# Median of the finite values of `x`, falling back to the finite values of
# `all_x` when the reference has none, and NULL when neither has any.
.nm_reference_median <- function(x, all_x) {
  fin <- x[is.finite(x)]
  if (length(fin) == 0L) fin <- all_x[is.finite(all_x)]
  if (length(fin) == 0L) NULL else stats::median(fin)
}


#' Impute Missing Values (data.table version)
#'
#' \code{nm_impute_values} handles missing values in a prepared frame. With
#' \code{dropna = TRUE} it drops rows whose target (\code{value}) is missing;
#' predictor gaps are handled by \code{strategy}:
#' \itemize{
#'   \item \code{"median"} (default) fills numeric gaps from the full-frame
#'     median and categorical gaps from the full-frame mode;
#'   \item \code{"train_median"} fits the same statistics on the
#'     \code{"training"} rows only, so held-out rows never leak into the fills;
#'   \item \code{"time_interp"} interpolates short interior gaps
#'     (\code{max_gap}) along the date-ordered series -- per contiguous run of
#'     one \code{set} label when \code{within_split = TRUE}, on the circle via
#'     \code{sin}/\code{cos} for \code{circular_cols} -- then fills whatever
#'     remains with training medians;
#'   \item \code{"none"} leaves predictor gaps intact for tree backends with
#'     native missing-value routing.
#' }
#'
#' @keywords internal
nm_impute_values <- function(dt, dropna = TRUE,
                             strategy = c("median", "train_median", "time_interp", "none"),
                             max_gap = 6, circular_cols = NULL,
                             within_split = TRUE) {
  strategy <- match.arg(strategy)
  if (!is.null(max_gap) && (!is.numeric(max_gap) || length(max_gap) != 1L || max_gap < 0)) {
    stop("`max_gap` must be a non-negative number or NULL.", call. = FALSE)
  }
  was_dt <- data.table::is.data.table(dt)
  out <- as.data.frame(dt)

  if (isTRUE(dropna) && "value" %in% names(out)) {
    out <- out[!is.na(out$value), , drop = FALSE]
    row.names(out) <- NULL
  }
  if (strategy == "none" || nrow(out) == 0L) {
    return(if (was_dt) data.table::as.data.table(out) else out)
  }

  has_train <- "set" %in% names(out) && any(out$set == "training")
  use_train <- has_train && strategy %in% c("train_median", "time_interp")
  ref_mask <- if (use_train) out$set == "training" else rep(TRUE, nrow(out))
  exclude_interp <- c("value", "date_unix", "day_julian", "hour")
  circular_set <- as.character(circular_cols %||% character(0))
  numeric_cols <- names(out)[vapply(out, is.numeric, logical(1))]

  if (strategy == "time_interp") {
    limit_val <- if (is.null(max_gap)) NULL else as.integer(max_gap)
    if (is.null(limit_val) || limit_val > 0) {
      ord <- order(out$date, method = "radix")
      n <- nrow(out)
      if (has_train && isTRUE(within_split)) {
        # Contiguous runs of one split label: a testing value can never fill
        # a training gap (or vice versa).
        labels <- as.character(out$set[ord])
        segments <- list()
        for (lab in unique(labels)) {
          segments <- c(segments, .nm_contiguous_runs(labels == lab))
        }
      } else {
        segments <- list(c(1L, n))
      }
      for (col in numeric_cols) {
        if (col %in% exclude_interp || !anyNA(out[[col]])) next
        vals <- as.numeric(out[[col]][ord])
        is_circ <- col %in% circular_set
        for (seg in segments) {
          a <- seg[1]
          b <- seg[2]
          if (b - a + 1L >= 3L) {
            vals[a:b] <- .nm_interp_segment(vals[a:b], limit_val, is_circ)
          }
        }
        out[[col]][ord] <- vals
      }
    }
  }

  for (col in numeric_cols) {
    if (!anyNA(out[[col]])) next
    med <- .nm_reference_median(as.numeric(out[[col]][ref_mask]), as.numeric(out[[col]]))
    if (is.null(med)) next
    if (is.integer(out[[col]]) && med != trunc(med)) {
      out[[col]] <- as.numeric(out[[col]])
    }
    out[[col]][is.na(out[[col]])] <- med
  }

  other_cols <- names(out)[vapply(
    out, function(x) is.character(x) || is.factor(x), logical(1)
  )]
  for (col in setdiff(other_cols, c("date", "set"))) {
    if (!anyNA(out[[col]])) next
    ref <- out[[col]][ref_mask]
    ref <- ref[!is.na(ref)]
    mode_val <- if (length(ref) > 0L) {
      nm_getmode(ref)
    } else {
      nm_getmode(out[[col]])
    }
    if (length(mode_val) == 0L || (length(mode_val) == 1L && is.na(mode_val))) next
    out[[col]][is.na(out[[col]])] <- mode_val
  }

  if (was_dt) data.table::as.data.table(out) else out
}


#' Add Date Variables
#'
#' \code{nm_add_date_variables} adds date-related features using data.table.
#'
#' Always computes and adds all four columns (\code{date_unix},
#' \code{day_julian}, \code{weekday}, \code{hour}), regardless of whether
#' any of them will actually be used to train a model -- they're opt-in,
#' not mandatory. \code{\link{nm_build_model}}/\code{\link{nm_train_model}}
#' only use whichever of these four end up in the caller's \code{predictors};
#' a subset (e.g. only \code{weekday} and \code{hour}, omitting
#' \code{date_unix}/\code{day_julian}) or none at all (training purely on
#' meteorology, traffic counts, or other non-temporal predictors) both
#' work -- just don't list the ones you don't want.
#' \code{\link{nm_decompose}}/\code{\link{nm_decom_emi}} adapt
#' automatically, producing a component only for whichever time variables
#' actually ended up in the model.
#'
#' @param dt A data.table (or data.frame) with a \code{date} column.
#' @param local_time Logical. If \code{FALSE} (default), \code{day_julian},
#'   \code{weekday} and \code{hour} are derived from UTC, so they agree with
#'   \code{date_unix}. If \code{TRUE}, they are derived from the column's
#'   own time zone (local civil time) while \code{date_unix} stays the
#'   absolute UTC epoch.
#'
#' @keywords internal
nm_add_date_variables <- function(dt, local_time = FALSE) {
  if (!data.table::is.data.table(dt)) data.table::setDT(dt)

  tz <- "UTC"
  if (isTRUE(local_time)) {
    tz_attr <- attr(dt$date, "tzone")
    if (length(tz_attr) >= 1L && nzchar(tz_attr[1])) tz <- tz_attr[1]
  }
  d_cal <- lubridate::with_tz(dt$date, tzone = tz)

  dt[, `:=`(
    date_unix = as.numeric(as.POSIXct(date)),
    day_julian = lubridate::yday(d_cal),

    # week_start = 1 ensures Monday=1, Sunday=7.
    weekday = factor(lubridate::wday(d_cal, label = TRUE, week_start = 1), ordered = FALSE),

    hour = lubridate::hour(d_cal)
  )]
  return(dt)
}


#' Convert Ordered Factors to Factors
#'
#' \code{nm_convert_ordered_to_factor} converts ordered factors to regular factors.
#'
#' @keywords internal
nm_convert_ordered_to_factor <- function(dt) {
  # Find ordered factors
  ordered_cols <- names(dt)[sapply(dt, is.ordered)]
  if (length(ordered_cols) > 0) {
    for (col in ordered_cols) {
      # Convert to standard factor
      dt[, (col) := factor(as.character(get(col)), ordered = FALSE)]
    }
  }
  return(dt)
}


#' Split Data into Training and Testing Sets
#'
#' \code{nm_split_into_sets} splits the data.table into training and testing sets.
#'
#' @param dt A data.table containing a column named `date`.
#' @param split_method Character string, one of
#' \code{c("random", "ts", "month_ts", "season_ts", "blocked")}.
#' **Note on 'season_ts'**: Uses Northern Hemisphere meteorological
#' seasons (Dec-Feb=DJF); December is grouped with the *following* year's
#' DJF block. **'month_ts'/'season_ts'** split *chronologically* within each
#' individual (year, month) or (meteorological year, season) instance: a
#' contiguous \code{1 - train_fraction} block of each block is held out as
#' testing, at a random position within the period (seeded by \code{seed},
#' reproducible). This combines "ts"'s within-block temporal ordering (a
#' contiguous block is held out, not randomly interleaved with training
#' rows from the same days) with full-record coverage (every block, across
#' every year, contributes training rows) -- avoiding the extrapolation
#' failure a single global "ts" cutoff causes for monotonic features such
#' as a Unix-time trend. **'blocked'** partitions the date-ordered record
#' into contiguous temporal blocks and holds out a seeded subset of whole
#' blocks as testing.
#'
#' **Note:** before this random-position placement, 'month_ts'/'season_ts'
#' held out a block at a *fixed relative position* within every period --
#' always the trailing \code{1 - train_fraction} -- which meant any calendar
#' window consistently falling in that trailing slice (e.g. late December,
#' with \code{train_fraction = 0.75}'s trailing ~8 days of a 31-day month) was
#' excluded from training in *every* year of the record, not just some of
#' them. That created a permanent blind spot: a decomposition or
#' feature-importance step built on such a model could systematically fail
#' to represent whatever real signal lived in that window (observed
#' directly in practice: a genuine, network-corroborated holiday-period
#' activity drop was absent from the recovered components under the old
#' fixed-trailing \code{"month_ts"} but present under \code{"random"}).
#' Randomising the window's start position per period (via \code{seed})
#' removes that permanent alignment -- a given calendar window is no
#' longer excluded in every year. This doesn't make a *single* run immune
#' to coincidentally missing a specific window in some subset of years
#' (the window position is still fixed once \code{seed} is fixed, just no
#' longer calendar-anchored); \code{"random"} remains the safest default
#' for data with a recurring feature you must not systematically lose from
#' training.
#' @param train_fraction Numeric fraction (0–1) of rows per group to assign to training.
#' @param seed Integer random seed for reproducibility.
#' @param embargo Integer. When \code{> 0}, up to \code{embargo} training
#'   rows immediately before and after every contiguous testing block are
#'   relabelled \code{"embargo"}, so adjacent autocorrelated timestamps never
#'   straddle the train/test boundary.
#'
#' @return The input data.table with an added column `set` ("training",
#'   "testing", or "embargo").
#' @keywords internal
nm_split_into_sets <- function(dt, split_method = c("random", "ts", "month_ts", "season_ts", "blocked"),
                               train_fraction = 0.75, seed = 123, embargo = 0) {
  split_method <- match.arg(split_method)
  emb <- as.integer(embargo %||% 0)
  if (is.na(emb) || emb < 0L) stop("`embargo` must be >= 0.", call. = FALSE)
  set.seed(seed)

  data.table::setorder(dt, date)

  # Marks `idx` (ascending == chronological) "training" outside a random
  # contiguous test window of size `length(idx) - floor(train_fraction*length(idx))`.
  # See @param split_method above for why a random (not fixed-trailing)
  # position matters.
  mark_random_window_training <- function(dt, idx) {
    n <- length(idx)
    cut <- floor(train_fraction * n)
    test_len <- n - cut
    max_start <- max(n - test_len, 0L)
    start <- if (max_start > 0L) sample.int(max_start + 1L, 1L) - 1L else 0L
    train_positions <- setdiff(seq_len(n), seq.int(start + 1L, start + test_len))
    if (length(train_positions) > 0) dt[idx[train_positions], set := "training"]
  }

  if (split_method == "random") {
    train_idx <- sample(seq_len(nrow(dt)), size = floor(train_fraction * nrow(dt)))
    dt[, set := "testing"]
    dt[train_idx, set := "training"]

  } else if (split_method == "ts") {
    n <- nrow(dt)
    cut <- floor(train_fraction * n)
    dt[, set := ifelse(seq_len(n) <= cut, "training", "testing")]

  } else if (split_method == "month_ts") {
    # Chronological split within each individual (year, month) instance:
    # a contiguous (1 - train_fraction) block, at a random position (seeded), is
    # held out as testing; the rest of the month is training.
    dt[, ym_temp := format(date, "%Y-%m")]
    dt[, set := "testing"]

    for (ym in unique(dt$ym_temp)) {
      idx <- which(dt$ym_temp == ym)  # ascending order == chronological, dt is sorted
      mark_random_window_training(dt, idx)
    }
    dt[, ym_temp := NULL]

  } else if (split_method == "season_ts") {
    # Chronological split within each individual (meteorological year,
    # season) instance: a contiguous (1 - fraction) block, at a random
    # position (seeded), is held out as testing. December is assigned to
    # the following year's DJF block so each DJF group is a single
    # contiguous Dec-Jan-Feb span.
    season_map <- c("DJF", "DJF", "MAM", "MAM", "MAM", "JJA", "JJA", "JJA", "SON", "SON", "SON", "DJF")
    month_int <- as.integer(format(dt$date, "%m"))
    dt[, season_temp := season_map[month_int]]
    dt[, season_year_temp := as.integer(format(dt$date, "%Y"))]
    dt[month_int == 12L, season_year_temp := season_year_temp + 1L]
    dt[, sy_key_temp := paste(season_year_temp, season_temp, sep = "_")]
    dt[, set := "testing"]

    for (k in unique(dt$sy_key_temp)) {
      idx <- which(dt$sy_key_temp == k)  # ascending order == chronological, dt is sorted
      mark_random_window_training(dt, idx)
    }
    dt[, c("season_temp", "season_year_temp", "sy_key_temp") := NULL]

  } else if (split_method == "blocked") {
    # Whole contiguous temporal blocks: the record is cut into roughly equal
    # pieces and a seeded subset of the blocks is held out. Mirrors
    # split_into_sets(..., "blocked") in normet-py.
    n <- nrow(dt)
    if (n <= 1L || train_fraction >= 1.0) {
      dt[, set := "training"]
    } else if (train_fraction <= 0.0) {
      dt[, set := "testing"]
    } else {
      n_blocks <- min(n, max(4L, min(10L, n %/% 24L)))
      sizes <- rep(n %/% n_blocks, n_blocks)
      sizes[seq_len(n %% n_blocks)] <- sizes[seq_len(n %% n_blocks)] + 1L
      blocks <- split(seq_len(n), rep(seq_len(n_blocks), sizes))
      n_test <- max(1L, min(n_blocks - 1L,
        as.integer(round((1 - train_fraction) * n_blocks))
      ))
      test_ids <- sample.int(n_blocks, n_test) - 1L
      labels <- rep("training", n)
      for (bid in test_ids) labels[blocks[[bid + 1L]]] <- "testing"
      dt[, set := labels]
    }
  }

  if (emb > 0L && nrow(dt) > 0L) {
    labels <- as.character(dt$set)
    n <- length(labels)
    is_test <- labels == "testing"
    i <- 1L
    while (i <= n) {
      if (!is_test[i]) {
        i <- i + 1L
        next
      }
      start <- i
      while (i <= n && is_test[i]) i <- i + 1L
      stop_at <- i
      before <- if (start > 1L) max(1L, start - emb):(start - 1L) else integer(0)
      after <- if (stop_at <= n) stop_at:min(n, stop_at + emb - 1L) else integer(0)
      for (k in c(before, after)) {
        if (labels[k] == "training") labels[k] <- "embargo"
      }
    }
    n_train <- sum(labels == "training")
    if (n_train == 0L) {
      stop(sprintf(
        "`embargo=%d` excludes all training rows across %d samples.", emb, n
      ), call. = FALSE)
    }
    # A scattered ("random") test set purges `emb` rows on both sides of
    # every single test row, so the purges overlap. Refuse a catastrophic
    # purge here (where the cause is clear) and warn when more than half
    # of the record is lost.
    if (split_method == "random") {
      n_test <- sum(labels == "testing")
      if (n_train < max(20L, n %/% 20L)) {
        stop(sprintf(
          paste0(
            "`embargo=%d` leaves only %d of %d rows for training: with ",
            "split_method='random' each test row purges its neighbours too, so the ",
            "embargoes overlap. Use a contiguous split ('ts', 'blocked', 'month_ts') ",
            "for purging, or a smaller embargo."
          ),
          emb, n_train, n
        ), call. = FALSE)
      }
      if (n_train < n %/% 2L) {
        warning(sprintf(
          paste0(
            "`embargo=%d` with split_method='random' purges %d of %d rows and ",
            "leaves %d for training; a contiguous split ('ts', 'blocked', 'month_ts') ",
            "purges only the block boundaries."
          ),
          emb, n - n_train - n_test, n, n_train
        ), call. = FALSE)
      }
    }
    dt[, set := labels]
  }

  return(dt)
}



#' Prepare Data for Model Training
#'
#' @description
#' `nm_prepare_data` is a high-level wrapper that performs a complete data preparation pipeline.
#' It handles date standardization, feature selection, missing value treatment,
#' automatic generation of time-based features, and data splitting.
#'
#' @param df The raw input data frame.
#' @param target A string indicating the target variable name (e.g., pollutant concentration).
#' @param covariates A character vector of external predictor columns (e.g., meteorological variables).
#'   \strong{Note:} Do NOT include time variables (e.g., "weekday", "day_julian") here, as they are
#'   automatically generated and added by this function.
#' @param dropna If TRUE, rows whose target is missing are dropped before
#'   splitting. Predictor gaps are handled by \code{impute}.
#' @param split_method A string for the data splitting strategy (e.g., "random").
#'   See \code{\link{nm_split_into_sets}} for the exact mechanics -- in
#'   particular, \code{"month_ts"}/\code{"season_ts"} hold out a contiguous
#'   block at a randomised (seeded) position within every period, rather
#'   than always the trailing slice; read that function's note for why
#'   that matters and its remaining caveats before choosing them over
#'   \code{"random"}.
#' @param train_fraction A numeric value for the training fraction of the split (default 0.75).
#' @param seed An integer for the random seed to ensure reproducibility.
#' @param verbose Should the function print log messages?
#' @param impute Missing-value strategy for predictors, applied after the
#'   split: \code{"median"} (full-frame median/mode, the default and the
#'   historical behaviour), \code{"train_median"} (training rows only),
#'   \code{"time_interp"} (short interior gaps interpolated along the
#'   date-ordered series, then training medians) or \code{"none"} (leave
#'   gaps for a tree backend's native missing-value routing). See
#'   \code{\link{nm_impute_values}}.
#' @param max_gap Maximum consecutive missing steps filled by
#'   \code{impute = "time_interp"}; longer gaps fall back to training medians.
#'   \code{NULL} removes the limit.
#' @param embargo Integer. Adjacent training rows marked \code{"embargo"}
#'   around each contiguous testing block (useful for autocorrelated hourly
#'   series). Default 0.
#' @param circular_cols Angular degree columns (e.g. \code{"wd"})
#'   interpolated through \code{sin}/\code{cos} when
#'   \code{impute = "time_interp"}.
#' @param deduplicate How to handle duplicate timestamps in \code{date} after
#'   dropping missing targets: \code{NULL} (default) keeps them and warns;
#'   \code{"raise"} errors; \code{"first"}/\code{"last"} keeps one row;
#'   \code{"mean"} averages numeric columns and keeps the first non-missing
#'   value of the others per timestamp.
#' @param strict_covariates If TRUE, error when a requested non-calendar
#'   covariate is absent from \code{df}; otherwise missing covariates are
#'   dropped with a warning.
#' @param local_time If TRUE, derive \code{day_julian}/\code{weekday}/\code{hour}
#'   from the date column's local civil time instead of UTC; \code{date_unix}
#'   is always the absolute UTC epoch.
#'
#' @return A prepared data frame ready for model training, including the new time features and a 'set' column.
#'
#' @examples
#' covariates <- c("ws", "wd", "temp", "RH", "blh", "ssrd")
#' df_prep <- nm_prepare_data(
#'   my1[1:200, c("date", "NO2", covariates)],
#'   target = "NO2", covariates = covariates, verbose = FALSE
#' )
#' head(df_prep)
#'
#' @export
nm_prepare_data <- function(df, target, covariates, dropna = TRUE,
                            split_method = "random", train_fraction = 0.75,
                            seed = 7654321, verbose = FALSE,
                            impute = c("median", "train_median", "time_interp", "none"),
                            max_gap = 6, embargo = 0, circular_cols = NULL,
                            deduplicate = NULL, strict_covariates = FALSE,
                            local_time = FALSE) {

  log <- nm_get_logger("data.prepare")
  nm_require("data.table", hint = "install.packages('data.table')")
  nm_require("lubridate", hint = "install.packages('lubridate')")
  impute <- match.arg(impute)
  if (!is.null(deduplicate) &&
    !deduplicate %in% c("mean", "first", "last", "raise")) {
    stop("Unknown `deduplicate` mode ", sQuote(deduplicate),
      "; expected NULL or 'mean'/'first'/'last'/'raise'.",
      call. = FALSE
    )
  }

  if (verbose) log$info("Starting data preparation pipeline...")

  # 1. Standardize date
  df_processed_date <- nm_process_date(df, verbose = verbose)
  dt <- data.table::as.data.table(df_processed_date)

  # 2. Check and clean columns
  dt <- nm_check_data(
    dt, covariates = covariates, target = target,
    strict_covariates = strict_covariates
  )

  # 3. Drop rows with a missing target (the predictors are imputed below)
  if (isTRUE(dropna) && "value" %in% names(dt)) {
    before <- nrow(dt)
    dt <- dt[!is.na(value)]
    dropped <- before - nrow(dt)
    if (dropped > 0 && verbose) log$info("Dropped %d rows with NA in target.", dropped)
  }

  # 4. Duplicate timestamps
  if (nrow(dt) > 0 && anyDuplicated(dt$date) > 0L) {
    n_dup <- sum(duplicated(dt$date))
    if (identical(deduplicate, "raise")) {
      stop(sprintf("Found %d duplicate timestamp(s) in `date`.", n_dup), call. = FALSE)
    }
    if (identical(deduplicate, "first")) {
      dt <- dt[!duplicated(date)]
    } else if (identical(deduplicate, "last")) {
      dt <- dt[!duplicated(date, fromLast = TRUE)]
    } else if (identical(deduplicate, "mean")) {
      dt <- .nm_deduplicate_mean(dt)
    } else {
      log$warn(
        "Detected %d duplicate timestamp(s) in `date`; consider passing `deduplicate='mean'`.",
        n_dup
      )
    }
    if (verbose) log$info("Deduplicated `date` (%s).", deduplicate %||% "kept")
  }

  # 5. Date features
  dt <- nm_add_date_variables(dt, local_time = local_time)
  dt <- nm_convert_ordered_to_factor(dt)

  # 6. Split, then impute within the split
  dt <- nm_split_into_sets(
    dt,
    split_method = split_method, train_fraction = train_fraction,
    seed = seed, embargo = embargo
  )
  dt <- nm_impute_values(
    dt, dropna = FALSE, strategy = impute, max_gap = max_gap,
    circular_cols = circular_cols,
    within_split = split_method != "random"
  )

  if (verbose) {
    n_train <- dt[set == "training", .N]
    n_test <- dt[set == "testing", .N]
    n_emb <- dt[set == "embargo", .N]
    log$info(
      "Data prep complete: %d rows (%d training, %d testing, %d embargo).",
      nrow(dt), n_train, n_test, n_emb
    )
  }

  return(as.data.frame(dt))
}


# Collapse duplicate timestamps: numeric columns averaged, other columns
# keep their first non-missing value per timestamp (pandas groupby.agg
# semantics with deduplicate="mean").
.nm_deduplicate_mean <- function(dt) {
  dv <- as.data.frame(dt)
  dates_u <- sort(unique(dv$date))
  grp <- match(dv$date, dates_u)
  first_pos <- match(dates_u, dv$date)
  out <- dv[first_pos, , drop = FALSE]
  row.names(out) <- NULL
  numeric_cols <- names(dv)[vapply(dv, is.numeric, logical(1))]
  numeric_cols <- setdiff(numeric_cols, "date")
  for (col in numeric_cols) {
    means <- vapply(split(as.numeric(dv[[col]]), grp), function(x) {
      mean(x, na.rm = TRUE)
    }, numeric(1))
    out[[col]] <- as.numeric(means)
  }
  other_cols <- setdiff(names(dv), c("date", numeric_cols))
  for (col in other_cols) {
    picked <- lapply(split(dv[[col]], grp), function(x) {
      j <- which(!is.na(x))
      if (length(j) > 0L) x[j[1L]] else x[NA_integer_]
    })
    out[[col]] <- do.call(c, unname(picked))
  }
  data.table::as.data.table(out[, names(dv), drop = FALSE])
}


#' Helper function to get mode
#' @keywords internal
nm_getmode <- function(v) {
  uniqv <- unique(v[!is.na(v)])
  if (length(uniqv) == 0) return(NA)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}


#' Replace a Frame's Target with Its log1p
#'
#' \code{nm_log1p_target} replaces \code{target} with \code{log1p(target)},
#' for a log-scale fit.
#'
#' A pollutant that ranges from sub-unit to hundreds of \eqn{\mu g/m^3}
#' spends most of its variance in its high hours, so a model fitted on the
#' raw scale buys accuracy there at the expense of the low values -- and
#' those are the ones a policy or a health assessment reads. Fitting on
#' \code{log1p} makes errors count in relative rather than absolute terms: a
#' fixed relative miss maps to a bounded error at every level (its weight
#' grows from half a relative unit at level 1 toward the full unit), while
#' its absolute error grows without bound. The transform also keeps the
#' target non-negative by construction when the result is back-transformed.
#'
#' @param df A data frame carrying \code{target}; already prepared (dates
#'   parsed, target named \code{"value"}) -- this is the step between
#'   \code{\link{nm_prepare_data}} and the split-aware fit.
#' @param target Character. Column to transform, in place on a copy.
#'   Default \code{"value"}.
#'
#' @return A copy of \code{df} with \code{target} replaced by its \code{log1p}.
#'
#' @export
nm_log1p_target <- function(df, target = "value") {
  if (!target %in% colnames(df)) {
    stop(sprintf("`log1p_target`: column '%s' not found.", target), call. = FALSE)
  }
  values <- suppressWarnings(as.numeric(df[[target]]))
  negative <- values < 0
  negative[is.na(negative)] <- FALSE  # NA is not negative: prepare has imputed or dropped it
  if (any(negative)) {
    n_bad <- sum(negative)
    worst <- min(values[negative])
    stop(
      sprintf(
        paste0(
          "`log_transform` needs non-negative '%s', but %d rows are negative (min %s). ",
          "Log-scale normalisation cannot represent them; drop or floor those rows ",
          "first, or leave `log_transform=FALSE`."
        ),
        target, n_bad, formatC(worst, format = "g")
      ),
      call. = FALSE
    )
  }
  out <- df
  out[[target]] <- log1p(values)
  out
}


#' Invert nm_log1p_target on Every Numeric Column
#'
#' \code{nm_expm1_columns} applies \code{expm1} to every numeric column of a
#' data frame, inverting \code{\link{nm_log1p_target}}.
#'
#' Applied to the whole result, not just the point estimate, because every
#' column is a value of the same target -- the observations, the normalised
#' series and each quantile. \code{expm1} is monotone, so a quantile of the
#' log space is the quantile of the original space, and the back-transform
#' cannot produce a negative concentration.
#'
#' @param df A data frame whose numeric columns hold log1p-scale values.
#'
#' @return A copy of \code{df} with every numeric column passed through
#'   \code{expm1}. Non-numeric columns (dates, labels) are untouched.
#'
#' @export
nm_expm1_columns <- function(df) {
  out <- df
  numeric <- vapply(out, is.numeric, logical(1))
  if (any(numeric)) {
    for (nm in names(out)[numeric]) {
      out[[nm]] <- expm1(as.numeric(out[[nm]]))
    }
  }
  out
}
