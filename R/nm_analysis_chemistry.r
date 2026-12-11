# Conserved Ox-NOx photochemistry and chemical-regime-conditioned deweathering.
#
# Ported from normet-py's analysis/chemistry.py. Single-species meteorological
# normalisation breaks down on coupled secondary pollutants (nonlinear NOx
# titration / regime switching): when NOx emissions drop, reduced NO titration
# raises O3 even at fixed meteorology, and a single-species model attributes
# part of that photochemical repartitioning to weather. These routines enforce
# stoichiometric conservation and condition the response on deweathered
# primary precursors.

# IUPAC standard molar masses (g/mol) for mass <-> molar-equivalent conversion.
.nm_chem_molar_mass <- c(O3 = 48.0000, NO2 = 46.0055, NO = 30.0061)

# Per-species divisor turning concentration columns into moles:
# "ug_m3" -> mol m^-3 (molar_mass * 1e6), "ppb" -> 1 (already molar).
.nm_chem_molar_scale <- function(units) {
  if (identical(units, "ug_m3")) {
    return(.nm_chem_molar_mass * 1e6)
  }
  if (identical(units, "ppb")) {
    return(c(O3 = 1.0, NO2 = 1.0, NO = 1.0))
  }
  nm_error_config(sprintf("`units` must be 'ug_m3' or 'ppb', got '%s'.", as.character(units)[1]))
}

#' Molar Conservation Error of an Ox-NOx Deweathered Species Frame
#'
#' Computes the largest absolute violation of the photochemical conservation
#' identities (\eqn{\mathrm{O_x} = \mathrm{O_3} + \mathrm{NO_2}} and
#' \eqn{\mathrm{NO_x} = \mathrm{NO} + \mathrm{NO_2}}) directly from the
#' returned species frame, reported in molar units (\code{mol m^-3} when
#' \code{units = "ug_m3"}, or \code{ppb} when \code{units = "ppb"}). When the
#' frame's \code{Ox_normalised} and \code{NOx_normalised} columns are exact
#' constituent sums and optional molar references \code{ox_mol}/\code{nox_mol}
#' match the molar totals, the residual is zero to floating-point round-off;
#' perturbing any constituent or total column raises the error proportionally.
#'
#' @param df Data frame carrying at least \code{O3_normalised} and
#'   \code{NO2_normalised} (typically the \code{$species} element returned by
#'   \code{\link{nm_normalise_ox_invariant}}).
#' @param units Character. One of \code{"ug_m3"} (default) or \code{"ppb"}.
#' @param ox_mol Optional numeric vector of reference deweathered molar
#'   \eqn{\mathrm{O_x}} totals (in \code{mol m^-3} for \code{"ug_m3"}, or
#'   \code{ppb} for \code{"ppb"}).
#' @param nox_mol Optional numeric vector of reference deweathered molar
#'   \eqn{\mathrm{NO_x}} totals (same molar units).
#'
#' @return Numeric scalar giving the maximum absolute molar conservation
#'   residual across all checked identities (\code{NaN} if no finite rows exist).
#' @export
nm_ox_conservation_error <- function(df, units = "ug_m3",
                                     ox_mol = NULL, nox_mol = NULL) {
  mw <- .nm_chem_molar_scale(units)
  if (!is.data.frame(df)) {
    nm_error_data("`df` must be a data.frame with species columns.")
  }
  missing_cols <- setdiff(c("O3_normalised", "NO2_normalised"), names(df))
  if (length(missing_cols) > 0L) {
    nm_error_data(sprintf(
      "`df` is missing the column(s) %s; expected the frame `nm_normalise_ox_invariant` returns.",
      paste(missing_cols, collapse = ", ")
    ))
  }

  o3_mass <- .nm_chem_as_numeric(df[["O3_normalised"]])
  no2_mass <- .nm_chem_as_numeric(df[["NO2_normalised"]])
  o3_moles <- o3_mass / mw[["O3"]]
  no2_moles <- no2_mass / mw[["NO2"]]
  has_no_col <- "NO_normalised" %in% names(df)
  no_mass <- if (has_no_col) .nm_chem_as_numeric(df[["NO_normalised"]]) else NULL
  no_moles <- if (has_no_col) no_mass / mw[["NO"]] else NULL

  residuals <- list()
  if ("Ox_normalised" %in% names(df)) {
    residuals[[length(residuals) + 1L]] <-
      (.nm_chem_as_numeric(df[["Ox_normalised"]]) - (o3_mass + no2_mass)) / mw[["O3"]]
  }
  if ("NOx_normalised" %in% names(df) && !is.null(no_moles)) {
    residuals[[length(residuals) + 1L]] <-
      (.nm_chem_as_numeric(df[["NOx_normalised"]]) - (no2_mass + no_mass)) / mw[["NO2"]]
  }
  if (!is.null(ox_mol)) {
    residuals[[length(residuals) + 1L]] <- (o3_moles + no2_moles) - as.numeric(ox_mol)
  }
  if (!is.null(nox_mol)) {
    nox_sum <- if (is.null(no_moles)) no2_moles else no2_moles + no_moles
    residuals[[length(residuals) + 1L]] <- nox_sum - as.numeric(nox_mol)
  }

  worst <- NaN
  for (res in residuals) {
    fin <- abs(res[is.finite(res)])
    if (length(fin) > 0L) {
      m <- max(fin)
      worst <- if (is.nan(worst)) m else max(worst, m)
    }
  }
  as.numeric(worst)
}

# Coerce a column the way pandas' to_numeric(errors = "coerce") does.
.nm_chem_as_numeric <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  suppressWarnings(as.numeric(x))
}

# Call a sibling engine by name, dropping arguments its current signature does
# not take (the DML port is developed alongside this file).
.nm_chem_call_engine <- function(name, args) {
  fn <- get(name, envir = asNamespace("normet"), mode = "function")
  fmls <- names(formals(fn))
  if (!"..." %in% fmls) args <- args[intersect(names(args), fmls)]
  do.call(fn, args)
}

# Validate the deweathering engine name shared by both estimators.
.nm_chem_check_method <- function(method) {
  if (!method %in% c("dml", "crossfit", "standard")) {
    nm_error_config(sprintf(
      "`method` must be 'dml', 'crossfit', or 'standard', got '%s'.", method
    ))
  }
  invisible(method)
}

# Deweather one scalar column and return list(result, date, estimate).
#
# `result` is the engine's full output frame; `date` and `estimate` are the
# aligned series the callers intersect and reindex (the R stand-in for
# normet-py's `(result_df, aligned_estimate_series)`).
.nm_chem_deweather_series <- function(df, target_col, covariates, variables_resample,
                                      method, backend, model_config, cutoff_days,
                                      n_splits, embargo, n_samples, log_transform,
                                      use_paired, seed, n_cores, verbose) {
  paired_mode <- if (isTRUE(log_transform)) "log_ratio" else "additive"
  if (method == "dml") {
    args <- list(
      df = df, target = target_col, covariates = covariates,
      variables_resample = variables_resample, backend = backend,
      model_config = model_config, cutoff_days = cutoff_days,
      n_splits = n_splits, embargo = embargo, paired = paired_mode,
      n_samples = n_samples, log_transform = log_transform,
      sampling = "balanced", seed = seed, n_cores = n_cores, verbose = verbose
    )
    res <- .nm_chem_call_engine("nm_dml_normalise", args)$normalised
  } else if (method == "crossfit") {
    res <- nm_crossfit_normalise(
      df = df, target = target_col, covariates = covariates,
      variables_resample = variables_resample, backend = backend,
      model_config = model_config, n_splits = n_splits, embargo = embargo,
      paired = paired_mode, n_samples = n_samples, log_transform = log_transform,
      sampling = "balanced", seed = seed, n_cores = n_cores, verbose = verbose
    )$normalised
  } else {
    build <- nm_build_model(
      df = df, target = target_col, backend = backend, covariates = covariates,
      model_config = model_config, seed = seed, verbose = verbose,
      log_transform = isTRUE(log_transform)
    )
    res <- nm_normalise(
      build$df_prep, build$model, resample_vars = variables_resample,
      n_samples = n_samples,
      paired = if (isTRUE(log_transform)) "log_ratio" else TRUE,
      sampling = "balanced", seed = seed, n_cores = n_cores, verbose = verbose,
      log_transform = isTRUE(log_transform)
    )
  }
  col <- if (isTRUE(use_paired) && "paired" %in% names(res)) "paired" else "normalised"
  list(result = res, date = res$date, estimate = as.numeric(res[[col]]))
}

# Common timestamps of two date vectors, sorted and class-preserving.
.nm_chem_common_dates <- function(a, b) {
  sort(unique(a[a %in% b]))
}

# Mean by timestamp, the R counterpart of pandas' groupby("date").mean().
.nm_chem_date_means <- function(work, cols, values) {
  src <- data.table::data.table(date = work$date)
  for (i in seq_along(cols)) data.table::set(src, j = cols[i], value = values[[i]])
  out <- src[, lapply(.SD, function(v) mean(v, na.rm = TRUE)), by = date]
  data.table::setDF(out)
  out
}

#' Conserved Ox-NOx Photochemical Coordinate Deweathering
#'
#' Solves the nonlinear NOx-titration leakage of single-species deweathering
#' by transforming \eqn{(\mathrm{O_3}, \mathrm{NO_2}, \mathrm{NO})} into the
#' conserved odd-oxygen \eqn{\mathrm{O_x} = \mathrm{O_3} + \mathrm{NO_2}} and
#' \eqn{\mathrm{NO_x} = \mathrm{NO} + \mathrm{NO_2}} molar coordinates,
#' deweathering those totals independently, then repartitioning \eqn{\mathrm{O_x}}
#' through a meteorology-marginalised photochemical fraction
#' \eqn{f_{\mathrm{NO_2}} = \mathrm{NO_2}/\mathrm{O_x}} evaluated at the
#' deweathered \eqn{\mathrm{NO_x}} emission regime. The repartition is clipped
#' to \eqn{[0, \min(\mathrm{O_x}, \mathrm{NO_x})]}, so the returned species
#' satisfy the conservation identity exactly.
#'
#' @param df Input data frame carrying \code{date} (a \code{POSIXct}/\code{Date}
#'   column, a date-like character column, or date-like row names), the species
#'   columns and the meteorological/calendar covariates.
#' @param o3_col Character. Column name for \eqn{\mathrm{O_3}}. Default
#'   \code{"O3"}.
#' @param no2_col Character. Column name for \eqn{\mathrm{NO_2}}. Default
#'   \code{"NO2"}.
#' @param no_col Character or \code{NULL}. Optional column name for
#'   \eqn{\mathrm{NO}}; when \code{NULL} or absent from \code{df},
#'   \eqn{\mathrm{NO_x}} defaults to \eqn{\mathrm{NO_2}}. Default \code{"NO"}.
#' @param covariates Character vector of meteorological and calendar covariates.
#'   Required and non-empty.
#' @param variables_resample Character vector of variables to marginalise over;
#'   defaults to the non-time covariates.
#' @param unit One of \code{"ug_m3"} (default) or \code{"ppb"}: the
#'   concentration units of the species columns. \code{"ug_m3"} converts to
#'   molar equivalents with the standard molar masses; \code{"ppb"} is already
#'   molar and passes through unchanged.
#' @param method Deweathering engine: \code{"dml"} (default), \code{"crossfit"}
#'   or \code{"standard"}.
#' @param backend Regression backend for training and photochemical
#'   partitioning. Default \code{"lightgbm"}.
#' @param model_config Optional backend configuration list, forwarded to
#'   \code{\link{nm_train_model}}.
#' @param cutoff_days Positive smoothness bandwidth (days) for the DML
#'   nuisance baseline. Default 30.
#' @param n_splits Number of contiguous temporal blocks for the dml/crossfit
#'   engines. Default 5.
#' @param embargo Rows excluded on both sides of each out-of-fold validation
#'   block. Default 24.
#' @param n_samples Resampling draws per timestamp. Default 300.
#' @param log_transform Fit and normalise on the \code{log1p} scale. Default
#'   \code{FALSE}.
#' @param use_paired Use the anomaly-preserving \code{paired} series when the
#'   engine returns one. Default \code{TRUE}.
#' @param seed Random seed. The \eqn{\mathrm{NO_x}} engine uses
#'   \code{seed + 101}, the partition model \code{seed + 202} and its
#'   normalisation \code{seed + 303}. Default 7654321.
#' @param n_cores Workers for the resampling. Default \code{NULL}.
#' @param verbose Emit progress logs. Default \code{FALSE}.
#'
#' @return A list of class \code{nm_ox_invariant_result} with elements:
#'   \describe{
#'     \item{species}{Data frame (one row per common timestamp) with columns
#'       \code{O3_observed}, \code{O3_normalised}, \code{NO2_observed},
#'       \code{NO2_normalised}, \code{Ox_observed}, \code{Ox_normalised},
#'       \code{NOx_observed}, \code{NOx_normalised}, \code{O3_titration_effect},
#'       \code{f_no2_normalised} and, when NO is present, \code{NO_observed}
#'       and \code{NO_normalised}.}
#'     \item{ox_result, nox_result}{The engine output frames for the
#'       \eqn{\mathrm{O_x}} and \eqn{\mathrm{NO_x}} deweathering.}
#'     \item{titration_reallocation}{Data frame with \code{date} and
#'       \code{O3_titration_effect}: the climatological-minus-deweathered
#'       photochemical fraction repartitioned into \eqn{\mathrm{O_3}} mass.}
#'     \item{unit, method}{The requested unit and engine.}
#'     \item{conservation_max_err}{Maximum absolute violation of the clipped
#'       repartition identity, in molar units (near zero).}
#'   }
#' @export
nm_normalise_ox_invariant <- function(df, o3_col = "O3", no2_col = "NO2",
                                      no_col = "NO", covariates,
                                      variables_resample = NULL,
                                      unit = "ug_m3", method = "dml",
                                      backend = "lightgbm", model_config = NULL,
                                      cutoff_days = 30.0, n_splits = 5,
                                      embargo = 24L, n_samples = 300,
                                      log_transform = FALSE, use_paired = TRUE,
                                      seed = 7654321, n_cores = NULL,
                                      verbose = FALSE) {
  if (!unit %in% c("ug_m3", "ppb")) {
    nm_error_config(sprintf("`unit` must be 'ug_m3' or 'ppb', got '%s'.", unit))
  }
  .nm_chem_check_method(method)
  if (missing(covariates) || length(covariates) == 0) {
    nm_error_config("`covariates` must be non-empty.")
  }

  work <- nm_process_date(as.data.frame(df))
  if (!"date" %in% names(work)) {
    nm_error_data("`df` must contain a 'date' column or DatetimeIndex.")
  }
  for (req in c(o3_col, no2_col)) {
    if (!req %in% names(work)) {
      nm_error_data(sprintf("Required species column '%s' not found in `df`.", req))
    }
  }
  has_no <- !is.null(no_col) && no_col %in% names(work)

  cov_list <- as.character(covariates)
  res_list <- if (is.null(variables_resample)) {
    cov_list[!vapply(cov_list, .nm_is_time_feature, logical(1))]
  } else {
    as.character(variables_resample)
  }

  mw_o3 <- if (unit == "ug_m3") .nm_chem_molar_mass[["O3"]] else 1.0
  mw_no2 <- if (unit == "ug_m3") .nm_chem_molar_mass[["NO2"]] else 1.0
  mw_no <- if (unit == "ug_m3") .nm_chem_molar_mass[["NO"]] else 1.0

  # Negatives are clipped at zero, as concentrations below the detection
  # floor are physically impossible; NaN survives as NaN.
  o3_obs <- pmax(.nm_chem_as_numeric(work[[o3_col]]), 0.0)
  no2_obs <- pmax(.nm_chem_as_numeric(work[[no2_col]]), 0.0)
  o3_mol <- o3_obs / mw_o3
  no2_mol <- no2_obs / mw_no2
  ox_mol <- o3_mol + no2_mol
  if (has_no) {
    no_obs <- pmax(.nm_chem_as_numeric(work[[no_col]]), 0.0)
    no_mol <- no_obs / mw_no
    nox_mol <- no2_mol + no_mol
  } else {
    no_obs <- rep(0.0, length(o3_obs))
    no_mol <- rep(0.0, length(o3_mol))
    nox_mol <- no2_mol
  }

  work_chem <- work
  work_chem[["nm_Ox_mol"]] <- ox_mol
  work_chem[["nm_NOx_mol"]] <- nox_mol

  ox <- .nm_chem_deweather_series(
    work_chem, "nm_Ox_mol",
    covariates = cov_list, variables_resample = res_list,
    method = method, backend = backend, model_config = model_config,
    cutoff_days = cutoff_days, n_splits = n_splits, embargo = embargo,
    n_samples = n_samples, log_transform = log_transform,
    use_paired = use_paired, seed = seed, n_cores = n_cores, verbose = verbose
  )
  nox <- .nm_chem_deweather_series(
    work_chem, "nm_NOx_mol",
    covariates = cov_list, variables_resample = res_list,
    method = method, backend = backend, model_config = model_config,
    cutoff_days = cutoff_days, n_splits = n_splits, embargo = embargo,
    n_samples = n_samples, log_transform = log_transform,
    use_paired = use_paired, seed = seed + 101, n_cores = n_cores, verbose = verbose
  )

  common <- .nm_chem_common_dates(ox$date, nox$date)
  ox_dew <- pmax(as.numeric(ox$estimate[match(common, ox$date)]), 0.0)
  nox_dew <- pmax(as.numeric(nox$estimate[match(common, nox$date)]), 0.0)

  # Fit the photochemical odd-oxygen partitioning model:
  # f_NO2 = NO2_mol / Ox_mol in [0, 1], on meteorology plus the two molar
  # totals.
  f_no2_obs <- pmin(pmax(no2_mol / pmax(ox_mol, 1e-6), 0.0), 1.0)
  work_part <- work_chem
  work_part[["nm_f_no2"]] <- f_no2_obs
  part_covs_base <- cov_list[!cov_list %in% c("date_unix", "year")]
  part_covs <- unique(c(part_covs_base, "nm_Ox_mol", "nm_NOx_mol"))
  df_part <- nm_prepare_data(
    work_part,
    target = "nm_f_no2", covariates = part_covs, dropna = TRUE,
    split_method = "ts", train_fraction = 1.0, seed = seed,
    impute = "train_median", verbose = FALSE
  )
  part_model <- nm_train_model(
    df = df_part, target = "value", covariates = part_covs,
    model_config = model_config, backend = backend,
    seed = seed + 202, verbose = FALSE
  )

  # Hold the deweathered totals fixed and marginalise the meteorology, then
  # repeat with NOx climatological (its mean deweathered level) to separate
  # the emission-regime repartitioning from the meteorological one.
  df_part_dew <- df_part[match(common, df_part$date), , drop = FALSE]
  df_part_dew[["nm_Ox_mol"]] <- ox_dew
  df_part_dew[["nm_NOx_mol"]] <- nox_dew
  part_res_vars <- res_list[res_list %in% part_covs & !res_list %in% c("nm_Ox_mol", "nm_NOx_mol")]

  f_dew_df <- nm_normalise(
    df_part_dew, part_model, resample_vars = part_res_vars,
    n_samples = n_samples, sampling = "balanced", seed = seed + 303,
    n_cores = n_cores, verbose = FALSE
  )
  f_dew <- pmin(pmax(as.numeric(f_dew_df$normalised[match(common, f_dew_df$date)]), 0.0), 1.0)

  df_part_clim <- df_part_dew
  df_part_clim[["nm_NOx_mol"]] <- if (all(is.na(nox_dew))) NaN else mean(nox_dew, na.rm = TRUE)
  f_clim_df <- nm_normalise(
    df_part_clim, part_model, resample_vars = part_res_vars,
    n_samples = n_samples, sampling = "balanced", seed = seed + 303,
    n_cores = n_cores, verbose = FALSE
  )
  f_clim <- pmin(pmax(as.numeric(f_clim_df$normalised[match(common, f_clim_df$date)]), 0.0), 1.0)

  cap <- pmin(ox_dew, nox_dew)
  no2_mol_dew <- pmin(pmax(f_dew * ox_dew, 0.0), cap)
  o3_mol_dew <- pmax(0.0, ox_dew - no2_mol_dew)
  no_mol_dew <- pmax(0.0, nox_dew - no2_mol_dew)

  # Convert each deweathered constituent back to its own mass units so that
  # Ox = O3 + NO2 and NOx = NO2 + NO hold as exact constituent sums.
  o3_mass_dew <- o3_mol_dew * mw_o3
  no2_mass_dew <- no2_mol_dew * mw_no2
  no_mass_dew <- no_mol_dew * mw_no

  titration <- (f_clim - f_dew) * ox_dew * mw_o3
  titration_df <- data.frame(date = common, O3_titration_effect = as.numeric(titration))

  obs_mean <- .nm_chem_date_means(
    work,
    c("O3_observed", "NO2_observed", "NO_observed"),
    list(o3_obs, no2_obs, no_obs)
  )
  obs_pos <- match(common, obs_mean$date)
  o3_obs_g <- obs_mean$O3_observed[obs_pos]
  no2_obs_g <- obs_mean$NO2_observed[obs_pos]
  no_obs_g <- obs_mean$NO_observed[obs_pos]

  species <- data.frame(
    date = common,
    O3_observed = o3_obs_g,
    O3_normalised = o3_mass_dew,
    NO2_observed = no2_obs_g,
    NO2_normalised = no2_mass_dew,
    Ox_observed = o3_obs_g + no2_obs_g,
    Ox_normalised = o3_mass_dew + no2_mass_dew,
    NOx_observed = if (has_no) no2_obs_g + no_obs_g else no2_obs_g,
    NOx_normalised = if (has_no) no2_mass_dew + no_mass_dew else no2_mass_dew,
    O3_titration_effect = as.numeric(titration),
    f_no2_normalised = f_dew
  )
  if (has_no) {
    species[["NO_observed"]] <- no_obs_g
    species[["NO_normalised"]] <- no_mass_dew
  }

  # Measure conservation directly on the returned frame against the molar
  # deweathered reference totals (scaled to mol m^-3 when unit == "ug_m3").
  micro_to_mol <- if (unit == "ug_m3") 1e-6 else 1.0
  cons_err <- nm_ox_conservation_error(
    species,
    units = unit,
    ox_mol = ox_dew * micro_to_mol,
    nox_mol = if (has_no) nox_dew * micro_to_mol else NULL
  )

  structure(
    list(
      species = species,
      ox_result = ox$result,
      nox_result = nox$result,
      titration_reallocation = titration_df,
      unit = unit,
      method = method,
      conservation_max_err = cons_err
    ),
    class = "nm_ox_invariant_result"
  )
}


#' Regime-Conditioned Deweathering of a Secondary Pollutant
#'
#' Deweathers a secondary pollutant (e.g. \eqn{\mathrm{O_3}} or
#' \eqn{\mathrm{PM_{2.5}}}) conditioned on deweathered primary emission
#' tracers, separating meteorological effects from precursor-driven chemical
#' shifts. Each precursor is deweathered independently of the secondary
#' target; the target is then fitted on meteorology plus precursors and
#' marginalised over meteorology while the precursors are held at their
#' deweathered emission-driven trajectories. A second, unconditioned
#' deweathering gives the precursor-regime effect as the difference of the
#' two normalised series.
#'
#' @param df Input data frame carrying \code{date} (or date-like row names),
#'   the target, the precursor columns and the covariates.
#' @param target Character. The secondary pollutant column to deweather.
#' @param precursors Character vector of primary tracer column names defining
#'   the chemical regime (e.g. \code{"NOx"}, \code{"CO"}).
#' @param covariates Character vector of meteorological and calendar
#'   covariates. Must contain predictors outside \code{precursors}.
#' @param variables_resample Character vector of variables to marginalise over;
#'   defaults to the non-time covariates outside \code{precursors}.
#' @param method Deweathering engine: \code{"dml"} (default), \code{"crossfit"}
#'   or \code{"standard"}.
#' @param backend Regression backend. Default \code{"lightgbm"}.
#' @param model_config Optional backend configuration list, forwarded to the
#'   engines.
#' @param cutoff_days Positive smoothness bandwidth (days) for the DML
#'   nuisance baseline. Default 30.
#' @param n_splits Number of contiguous temporal blocks for the dml/crossfit
#'   engines. Default 5.
#' @param embargo Rows excluded on both sides of each out-of-fold validation
#'   block. Default 24.
#' @param n_samples Resampling draws per timestamp. Default 300.
#' @param log_transform Fit and normalise on the \code{log1p} scale. Default
#'   \code{FALSE}.
#' @param use_paired Use the anomaly-preserving \code{paired} series when the
#'   engine returns one. Default \code{TRUE}.
#' @param seed Random seed. Precursor \code{i} (1-based) uses
#'   \code{seed + 17 * i}, the conditioned target \code{seed + 500} and the
#'   unconditioned target \code{seed + 600}. Default 7654321.
#' @param n_cores Workers for the resampling. Default \code{NULL}.
#' @param verbose Emit progress logs. Default \code{FALSE}.
#'
#' @return A list of class \code{nm_regime_conditioned_result} with elements:
#'   \describe{
#'     \item{normalised}{The conditioned target's engine output frame, with
#'       \code{normalised_unconditioned} and \code{precursor_regime_effect}
#'       appended.}
#'     \item{precursors}{Data frame of the deweathered precursor
#'       trajectories (one column per precursor).}
#'     \item{precursor_regime_effect}{Data frame with \code{date} and
#'       \code{precursor_regime_effect}: the conditioned-minus-unconditioned
#'       normalised series.}
#'     \item{method, target}{The requested engine and target column.}
#'     \item{precursor_names}{The deduplicated precursor column names.}
#'   }
#' @export
nm_normalise_regime_conditioned <- function(df, target, precursors, covariates,
                                            variables_resample = NULL,
                                            method = "dml", backend = "lightgbm",
                                            model_config = NULL, cutoff_days = 30.0,
                                            n_splits = 5, embargo = 24L,
                                            n_samples = 300, log_transform = FALSE,
                                            use_paired = TRUE, seed = 7654321,
                                            n_cores = NULL, verbose = FALSE) {
  .nm_chem_check_method(method)
  prec_list <- unique(as.character(precursors))
  if (length(prec_list) == 0 || any(!nzchar(prec_list))) {
    nm_error_config("`precursors` must contain at least one column name.")
  }
  if (missing(covariates) || length(covariates) == 0) {
    nm_error_config("`covariates` must be non-empty.")
  }

  work <- nm_process_date(as.data.frame(df))
  if (!"date" %in% names(work) || !target %in% names(work)) {
    nm_error_data(sprintf("`df` must contain 'date' and target column '%s'.", target))
  }
  missing_p <- prec_list[!prec_list %in% names(work)]
  if (length(missing_p) > 0) {
    nm_error_data(sprintf(
      "Precursor column(s) absent from `df`: %s", paste(missing_p, collapse = ", ")
    ))
  }

  cov_list <- as.character(covariates)
  prec_covs <- cov_list[!cov_list %in% prec_list]
  if (length(prec_covs) == 0) {
    nm_error_config("`covariates` must contain predictors outside `precursors`.")
  }

  met_res <- if (is.null(variables_resample)) {
    prec_covs[!vapply(prec_covs, .nm_is_time_feature, logical(1))]
  } else {
    vr <- as.character(variables_resample)
    vr[!vr %in% prec_list]
  }

  prec_frames <- vector("list", length(prec_list))
  for (i in seq_along(prec_list)) {
    p_dew <- .nm_chem_deweather_series(
      work, prec_list[i],
      covariates = prec_covs, variables_resample = met_res,
      method = method, backend = backend, model_config = model_config,
      cutoff_days = cutoff_days, n_splits = n_splits, embargo = embargo,
      n_samples = n_samples, log_transform = log_transform,
      use_paired = use_paired, seed = seed + 17 * i,
      n_cores = n_cores, verbose = verbose
    )
    frame <- data.frame(date = p_dew$date, estimate = p_dew$estimate)
    names(frame)[2] <- prec_list[i]
    prec_frames[[i]] <- frame
  }
  prec_df <- Reduce(function(a, b) merge(a, b, by = "date", all = TRUE), prec_frames)
  prec_df <- prec_df[order(prec_df$date), , drop = FALSE]
  row.names(prec_df) <- NULL

  sec_covs <- unique(c(cov_list, prec_list))
  # Replace precursor inputs with their deweathered trajectories before
  # marginalising meteorology so meteorology changes do not feed through
  # precursors.
  work_sec <- work
  for (p_col in prec_list) {
    mapped <- prec_df[[p_col]][match(work$date, prec_df$date)]
    orig <- .nm_chem_as_numeric(work[[p_col]])
    work_sec[[p_col]] <- ifelse(is.finite(mapped), mapped, orig)
  }

  cond <- .nm_chem_deweather_series(
    work_sec, target,
    covariates = sec_covs, variables_resample = met_res,
    method = method, backend = backend, model_config = model_config,
    cutoff_days = cutoff_days, n_splits = n_splits, embargo = embargo,
    n_samples = n_samples, log_transform = log_transform,
    use_paired = use_paired, seed = seed + 500, n_cores = n_cores, verbose = verbose
  )
  uncond <- .nm_chem_deweather_series(
    work, target,
    covariates = prec_covs, variables_resample = met_res,
    method = method, backend = backend, model_config = model_config,
    cutoff_days = cutoff_days, n_splits = n_splits, embargo = embargo,
    n_samples = n_samples, log_transform = log_transform,
    use_paired = use_paired, seed = seed + 600, n_cores = n_cores, verbose = verbose
  )

  common <- .nm_chem_common_dates(cond$date, uncond$date)
  cond_pos <- match(common, cond$date)
  regime_eff <- as.numeric(cond$estimate[cond_pos]) -
    as.numeric(uncond$estimate[match(common, uncond$date)])

  out_df <- cond$result[cond_pos, , drop = FALSE]
  row.names(out_df) <- NULL
  out_df[["normalised_unconditioned"]] <- as.numeric(uncond$estimate[match(common, uncond$date)])
  out_df[["precursor_regime_effect"]] <- regime_eff

  structure(
    list(
      normalised = out_df,
      precursors = prec_df[match(common, prec_df$date), , drop = FALSE],
      precursor_regime_effect = data.frame(
        date = common, precursor_regime_effect = regime_eff
      ),
      method = method,
      target = target,
      precursor_names = prec_list
    ),
    class = "nm_regime_conditioned_result"
  )
}


#' Print a Conserved Ox-NOx Result
#'
#' @param x An \code{nm_ox_invariant_result} from
#'   \code{\link{nm_normalise_ox_invariant}}.
#' @param ... Ignored.
#'
#' @return Invisibly \code{x}.
#' @export
print.nm_ox_invariant_result <- function(x, ...) {
  cat(sprintf(
    "nm_ox_invariant_result: method=%s, unit=%s, %d timestamps\n",
    x$method, x$unit, nrow(x$species)
  ))
  tit <- as.numeric(x$titration_reallocation$O3_titration_effect)
  tit_mean <- if (any(is.finite(tit))) mean(tit, na.rm = TRUE) else NA_real_
  cat(sprintf(
    "  conservation_max_err=%s, mean O3 titration reallocation=%s\n",
    format(x$conservation_max_err, digits = 4), format(tit_mean, digits = 4)
  ))
  invisible(x)
}


#' Print a Regime-Conditioned Result
#'
#' @param x An \code{nm_regime_conditioned_result} from
#'   \code{\link{nm_normalise_regime_conditioned}}.
#' @param ... Ignored.
#'
#' @return Invisibly \code{x}.
#' @export
print.nm_regime_conditioned_result <- function(x, ...) {
  eff <- as.numeric(x$precursor_regime_effect$precursor_regime_effect)
  eff_mean <- if (any(is.finite(eff))) mean(eff, na.rm = TRUE) else NA_real_
  cat(sprintf(
    "nm_regime_conditioned_result: target=%s, precursors=%s, method=%s\n",
    x$target, paste(x$precursor_names, collapse = ", "), x$method
  ))
  cat(sprintf(
    "  normalised: %d timestamps; mean precursor regime effect=%s\n",
    nrow(x$normalised), format(eff_mean, digits = 4)
  ))
  invisible(x)
}
