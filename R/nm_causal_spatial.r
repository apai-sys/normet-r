# Spatial Diagnostics for a Donor Pool
#
# Ported from Python normet causal/spatial.py.
# A synthetic control borrows its counterfactual from a weighted pool of
# donor units, and the weights say nothing about *where* those donors sit
# relative to the treated unit. This module is that reading: each donor's
# distance and compass bearing from the treated unit, and the pool's centroid
# offset and sector coverage.
#
# It is a diagnostic, not a fitter: nothing here changes the weights, and no
# distance or bearing is fed back into the fit.

NULL

# Compass labels for the 8-sector default, in bearing order (N at 0 degrees).
.NM_SECTOR_LABELS_8 <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")

#' Great-Circle Distance (Haversine)
#'
#' Distance in km between two sets of coordinates on the sphere of radius
#' 6371 km. Elementwise and vectorised; the operation broadcasts like the
#' Python original.
#'
#' @param lat1,lon1,lat2,lon2 Numeric vectors of coordinates in degrees.
#' @return A numeric vector of distances in km.
#' @export
nm_haversine <- function(lat1, lon1, lat2, lon2) {
  r1 <- as.numeric(lat1); r2 <- as.numeric(lat2)
  l1 <- as.numeric(lon1); l2 <- as.numeric(lon2)
  R <- 6371.0
  phi1 <- pi / 180 * r1; phi2 <- pi / 180 * r2
  dphi <- pi / 180 * (r2 - r1)
  dlambda <- pi / 180 * (l2 - l1)
  a <- sin(dphi / 2)^2 + cos(phi1) * cos(phi2) * sin(dlambda / 2)^2
  c <- 2 * atan2(sqrt(a), sqrt(1 - a))
  R * c
}

#' Initial Great-Circle Bearing
#'
#' Compass bearing in degrees from (lat1, lon1) to (lat2, lon2): 0 is true
#' north, 90 east, 180 south, 270 west, always in [0, 360). The forward
#' (initial) azimuth -- over long arcs the great circle curves away from it.
#' Elementwise and vectorised, like the Python original.
#'
#' @param lat1,lon1,lat2,lon2 Numeric vectors of coordinates in degrees.
#' @return A numeric vector of bearings in degrees, in [0, 360).
#' @export
nm_bearing <- function(lat1, lon1, lat2, lon2) {
  r1 <- pi / 180 * as.numeric(lat1); r2 <- pi / 180 * as.numeric(lat2)
  l1 <- pi / 180 * as.numeric(lon1); l2 <- pi / 180 * as.numeric(lon2)
  dlambda <- l2 - l1
  y <- sin(dlambda) * cos(r2)
  x <- cos(r1) * sin(r2) - sin(r1) * cos(r2) * cos(dlambda)
  theta <- atan2(y, x)
  ((theta + 2 * pi) %% (2 * pi)) * 180 / pi
}

.nm_sector_label <- function(bearing_deg, n_sectors) {
  if (!is.finite(bearing_deg)) return(NA_character_)
  n_sec <- as.integer(n_sectors)
  width <- 360.0 / n_sec
  idx <- as.integer(floor(((as.numeric(bearing_deg) %% 360.0) + width / 2.0) / width)) %% n_sec
  if (n_sec == 8L) {
    return(.NM_SECTOR_LABELS_8[idx + 1L])
  }
  as.character(idx)
}

.nm_unit_coordinates <- function(df, unit_col, lat_col, lon_col) {
  if (!(lat_col %in% colnames(df)) || !(lon_col %in% colnames(df))) {
    stop(sprintf("`df` must contain the coordinate columns '%s' and '%s'.", lat_col, lon_col),
      call. = FALSE)
  }
  coords <- df[, c(unit_col, lat_col, lon_col), drop = FALSE]
  coords[[lat_col]] <- suppressWarnings(as.numeric(coords[[lat_col]]))
  coords[[lon_col]] <- suppressWarnings(as.numeric(coords[[lon_col]]))
  keep <- is.finite(coords[[lat_col]]) & is.finite(coords[[lon_col]])
  coords <- coords[keep, , drop = FALSE]
  if (nrow(coords) == 0) {
    stop(sprintf("No unit in `df` has finite '%s'/'%s' values.", lat_col, lon_col), call. = FALSE)
  }
  coords <- as.data.frame(coords, stringsAsFactors = FALSE)
  units <- coords[[unit_col]]
  lat_med <- tapply(coords[[lat_col]], units, stats::median, na.rm = TRUE)
  lon_med <- tapply(coords[[lon_col]], units, stats::median, na.rm = TRUE)
  out <- data.frame(
    .unit = names(lat_med),
    .lat = as.numeric(lat_med[names(lat_med)]),
    .lon = as.numeric(lon_med[names(lon_med)]),
    stringsAsFactors = FALSE
  )
  out
}

#' Donor Spatial Summary
#'
#' Each donor's distance and compass bearing from the treated unit. A donor's
#' coordinates are read as the median of its rows, so a station whose log
#' repeats the same fix (or drifts a metre) is read once.
#'
#' @param df A data.frame with \code{unit_col}, \code{lat_col} and
#'   \code{lon_col} columns (a long-format panel).
#' @param donors Character vector of donor units to place.
#' @param treated_unit The treated unit the bearings and distances are taken from.
#' @param unit_col,lat_col,lon_col Column names in \code{df}.
#' @param n_sectors Compass sectors the bearing is divided into (8 = N/NE/E/...).
#' @param weights Optional named numeric vector of donor weights; when given a
#'   \code{weight} column is added to the table.
#' @return A data.frame indexed by \code{donor} with columns \code{donor},
#'   \code{distance_km}, \code{bearing_deg}, \code{sector} (and \code{weight}
#'   when given). A donor with no coordinate gets a row of \code{NA}s and
#'   sector \code{"?"}.
#' @export
nm_donor_spatial_summary <- function(df, donors, treated_unit,
                                     unit_col = "unit", lat_col = "lat", lon_col = "lon",
                                     n_sectors = 8L, weights = NULL) {
  coords <- .nm_unit_coordinates(df, unit_col, lat_col, lon_col)
  if (!treated_unit %in% coords$.unit) {
    stop(sprintf("`treated_unit` '%s' has no coordinate in `df`.", treated_unit), call. = FALSE)
  }
  tlat <- as.numeric(coords$.lat[coords$.unit == treated_unit])
  tlon <- as.numeric(coords$.lon[coords$.unit == treated_unit])

  idx <- match(donors, coords$.unit)
  dist <- rep(NA_real_, length(donors))
  brg <- rep(NA_real_, length(donors))
  hit <- !is.na(idx)
  if (any(hit)) {
    dlat <- coords$.lat[idx[hit]]
    dlon <- coords$.lon[idx[hit]]
    dist[hit] <- as.numeric(nm_haversine(tlat, tlon, dlat, dlon))
    brg[hit] <- as.numeric(nm_bearing(tlat, tlon, dlat, dlon))
  }
  sector <- ifelse(hit, vapply(brg, .nm_sector_label, character(1), n_sectors = n_sectors), "?")

  out <- data.frame(
    donor = donors,
    distance_km = dist,
    bearing_deg = brg,
    sector = sector,
    stringsAsFactors = FALSE
  )
  if (!is.null(weights)) {
    w <- as.numeric(weights)
    names(w) <- names(weights)  # the coercion drops them; the donor names are the point
    if (is.null(names(w))) {
      out$weight <- rep(NA_real_, length(donors))
    } else {
      out$weight <- ifelse(
        out$donor %in% names(w),
        as.numeric(w[match(out$donor, names(w))]),
        NA_real_
      )
    }
  }
  rownames(out) <- out$donor
  out
}

#' Pool-Level Spatial Summary
#'
#' The pool-level reading behind a \code{nm_donor_spatial_summary} table: the
#' centroid offset and bearing from the treated unit, and the sector coverage.
#'
#' @param donor_df The output of \code{nm_donor_spatial_summary}.
#' @param n_donors The pool's intended size (\code{length(donors)}). When it
#'   exceeds the number of placed donors, the gap is reported as missing fixes.
#' @param n_sectors The sector count the table was built with.
#' @return A list with \code{centroid_offset_km}, \code{centroid_bearing_deg},
#'   \code{sector_coverage} (a named integer vector, bearing order),
#'   \code{sector_fraction}, \code{n_donors_placed} and \code{n_donors_missing}.
#' @export
nm_spatial_summary <- function(donor_df, n_donors = NULL, n_sectors = 8L) {
  placed <- donor_df[is.finite(donor_df$distance_km), , drop = FALSE]
  n_placed <- nrow(placed)
  n_missing <- if (is.null(n_donors)) 0L else max(as.integer(n_donors) - n_placed, 0L)

  if (n_placed == 0L) {
    return(list(
      centroid_offset_km = NA_real_,
      centroid_bearing_deg = NA_real_,
      sector_coverage = integer(0),
      sector_fraction = 0.0,
      n_donors_placed = 0L,
      n_donors_missing = n_missing
    ))
  }

  rad <- placed$bearing_deg * pi / 180
  d <- placed$distance_km
  east <- mean(d * sin(rad))
  north <- mean(d * cos(rad))
  centroid_km <- sqrt(east^2 + north^2)
  centroid_brg <- ((atan2(east, north) + 2 * pi) %% (2 * pi)) * 180 / pi

  counts <- table(placed$sector)
  # Sort sectors by their smallest member's bearing (the table's order), not
  # alphabetically: N must come before S, not after.
  sector_min <- tapply(placed$bearing_deg, placed$sector, min)
  sectors <- names(sector_min)[order(as.numeric(sector_min))]
  sector_fraction <- if (n_sectors > 0) length(sectors) / n_sectors else NA_real_

  list(
    centroid_offset_km = centroid_km,
    centroid_bearing_deg = centroid_brg,
    sector_coverage = stats::setNames(as.integer(counts[sectors]), sectors),
    sector_fraction = sector_fraction,
    n_donors_placed = n_placed,
    n_donors_missing = n_missing
  )
}

#' Screen Donor Units for Spatial Proximity and Transport Spillover
#'
#' Combines the geometric screen (a donut-hole distance band and optional
#' compass-sector exclusions) with the Lagrangian screen of
#' \code{\link{nm_screen_donor_transport}} when \code{endpoints} is given.
#' A donor dropped for any reason is named in the result's \code{reasons}.
#'
#' @param df A long-format panel with the treated unit and the donors.
#' @param donors Character vector of candidate donor units.
#' @param treated_unit The treated unit.
#' @param unit_col,lat_col,lon_col Column names in \code{df}.
#' @param min_distance_km,max_distance_km Optional distance band (km); a
#'   donor closer than the minimum or farther than the maximum is dropped.
#' @param exclude_sectors Optional compass sectors to exclude.
#' @param n_sectors Compass sectors used to label each donor. Default 8.
#' @param endpoints Optional trajectory endpoints for transport screening.
#' @param transport_mode,transport_radius_km,max_exposure_frac,blh_coupled,site_col
#'   Forwarded to \code{\link{nm_screen_donor_transport}}.
#' @param transport_kwargs Optional named list of further arguments for it.
#'
#' @return A list with \code{kept_donors}, \code{dropped_donors},
#'   \code{reasons} (a named list, only donors with a reason) and
#'   \code{summary}, the \code{\link{nm_donor_spatial_summary}} table with a
#'   \code{kept}, \code{drop_reason} and, when screened, \code{hit_frac},
#'   \code{mean_footprint}, \code{role} and \code{transport_flagged} column.
#' @seealso \code{\link{nm_donut_hole_sensitivity}}.
#' @export
nm_screen_donors <- function(df, donors, treated_unit,
                             unit_col = "unit", lat_col = "lat", lon_col = "lon",
                             min_distance_km = NULL, max_distance_km = NULL,
                             exclude_sectors = NULL, n_sectors = 8L,
                             endpoints = NULL, transport_mode = "donor_back",
                             transport_radius_km = 50.0, max_exposure_frac = 0.10,
                             blh_coupled = TRUE, site_col = "site",
                             transport_kwargs = NULL) {
  if (!is.null(min_distance_km) && as.numeric(min_distance_km) < 0) {
    stop(sprintf("min_distance_km must be >= 0, got %s", format(min_distance_km)),
      call. = FALSE)
  }
  if (!is.null(max_distance_km) && as.numeric(max_distance_km) <= 0) {
    stop(sprintf("max_distance_km must be > 0, got %s", format(max_distance_km)),
      call. = FALSE)
  }
  if (!is.null(min_distance_km) && !is.null(max_distance_km) &&
    as.numeric(min_distance_km) > as.numeric(max_distance_km)) {
    stop("min_distance_km cannot exceed max_distance_km.", call. = FALSE)
  }

  summary <- nm_donor_spatial_summary(
    df, donors, treated_unit,
    unit_col = unit_col, lat_col = lat_col, lon_col = lon_col,
    n_sectors = n_sectors
  )
  excl_sec <- if (is.null(exclude_sectors)) character(0) else as.character(exclude_sectors)
  reasons <- stats::setNames(vector("list", length(donors)), as.character(donors))
  for (d in as.character(donors)) reasons[[d]] <- character(0)

  for (d in as.character(donors)) {
    row <- match(d, summary$donor)
    dist <- if (is.na(row)) NA_real_ else as.numeric(summary$distance_km[row])
    sec <- if (is.na(row)) "?" else as.character(summary$sector[row])
    if (!is.null(min_distance_km) && is.finite(dist) && dist < as.numeric(min_distance_km)) {
      reasons[[d]] <- c(reasons[[d]], "within_donut")
    }
    if (!is.null(max_distance_km) && is.finite(dist) && dist > as.numeric(max_distance_km)) {
      reasons[[d]] <- c(reasons[[d]], "beyond_max_distance")
    }
    if (length(excl_sec) > 0L && sec %in% excl_sec) {
      reasons[[d]] <- c(reasons[[d]], "excluded_sector")
    }
  }

  if (!is.null(endpoints)) {
    coords <- .nm_unit_coordinates(df, unit_col, lat_col, lon_col)
    t_idx <- match(treated_unit, coords$.unit)
    if (is.na(t_idx)) {
      stop(sprintf("`treated_unit` '%s' has no coordinate in `df`.", treated_unit),
        call. = FALSE)
    }
    tlat <- as.numeric(coords$.lat[t_idx])
    tlon <- as.numeric(coords$.lon[t_idx])
    placed <- as.character(donors)[as.character(donors) %in% coords$.unit]
    donor_coords <- data.frame(
      unit = placed,
      lat = vapply(placed, function(d) {
        as.numeric(coords$.lat[match(d, coords$.unit)])
      }, numeric(1)),
      lon = vapply(placed, function(d) {
        as.numeric(coords$.lon[match(d, coords$.unit)])
      }, numeric(1)),
      stringsAsFactors = FALSE
    )
    tr_args <- list(
      endpoints = endpoints, treated_lat = tlat, treated_lon = tlon,
      donors = donor_coords, mode = transport_mode, unit_col = "unit",
      lat_col = "lat", lon_col = "lon", site_col = site_col,
      radius_km = transport_radius_km, blh_coupled = blh_coupled,
      max_exposure_frac = max_exposure_frac
    )
    if (length(transport_kwargs) > 0L) {
      tr_args[names(transport_kwargs)] <- transport_kwargs
    }
    tr <- do.call(nm_screen_donor_transport, tr_args)
    if (nrow(tr) > 0L) {
      tr_idx <- match(as.character(donors), tr$unit)
      summary$hit_frac <- tr$hit_frac[tr_idx]
      summary$mean_footprint <- tr$mean_footprint[tr_idx]
      summary$role <- tr$role[tr_idx]
      flagged <- tr$flagged[tr_idx]
      flagged[is.na(flagged)] <- FALSE
      summary$transport_flagged <- as.logical(flagged)
      for (d in as.character(donors)) {
        i <- match(d, as.character(donors))
        if (isTRUE(summary$transport_flagged[i])) {
          reasons[[d]] <- c(reasons[[d]], "transport_spillover")
        }
      }
    } else {
      summary$hit_frac <- NA_real_
      summary$mean_footprint <- NA_real_
      summary$role <- NA_character_
      summary$transport_flagged <- rep(FALSE, nrow(summary))
    }
  }

  kept <- as.character(donors)[vapply(as.character(donors),
    function(d) length(reasons[[d]]) == 0L, logical(1))]
  dropped <- setdiff(as.character(donors), kept)
  summary$kept <- vapply(summary$donor, function(d) {
    identical(d, character(0)) || length(reasons[[d]]) == 0L
  }, logical(1))
  summary$drop_reason <- vapply(summary$donor, function(d) {
    paste(reasons[[d]], collapse = ",")
  }, character(1))

  list(
    kept_donors = kept,
    dropped_donors = dropped,
    reasons = reasons[lengths(reasons) > 0L],
    summary = summary
  )
}

# Fit one donor-pool specification with the backend's own output shape, so
# `nm_scm_diagnostics()` can read its weights (a bare `nm_run_scm()` result
# carries only the synthetic table).
.nm_fit_donor_backend <- function(backend, df, date_col, unit_col, outcome_col,
                                  treated_unit, cutoff_date, donors, dots) {
  if (identical(backend, "mlscm")) {
    args <- c(list(
      df = df, date_col = date_col, unit_col = unit_col,
      outcome_col = outcome_col, treated_unit = treated_unit,
      cutoff_date = cutoff_date, donors = donors, scm_backend = "mlscm"
    ), dots)
    if (is.null(args$verbose)) args$verbose <- FALSE
    return(do.call(nm_run_scm, args))
  }
  fn <- switch(backend,
    ascm = nm_scm_ascm,
    sdid = nm_sdid,
    scm = nm_scm,
    abadie = nm_scm_abadie,
    did = nm_did_baseline,
    mcnnm = nm_scm_mcnnm,
    robust = nm_scm_robust
  )
  args <- c(list(
    df = df, date_col = date_col, unit_col = unit_col,
    outcome_col = outcome_col, treated_unit = treated_unit,
    cutoff_date = cutoff_date, donors = donors
  ), dots)
  if (!("verbose" %in% names(formals(fn)))) args$verbose <- NULL
  if (is.null(args$verbose) && "verbose" %in% names(formals(fn))) args$verbose <- FALSE
  do.call(fn, args)
}

#' Donut-Hole and Transport Sensitivity of the SCM Effect
#'
#' Refits the chosen synthetic-control estimator after excluding donors
#' closer than each radius in \code{radii_km} and, when \code{endpoints} is
#' given, after the trajectory screen of \code{\link{nm_screen_donors}}.
#' One row per specification reports the fit's ATT and pre-period quality;
#' the per-specification fits are attached as \code{attr(, "fits")}.
#'
#' @param df A long-format panel.
#' @param date_col,unit_col,outcome_col Column names in \code{df}.
#' @param treated_unit The treated unit.
#' @param cutoff_date The treatment cutoff.
#' @param donors Optional donor vector; defaults to every other unit.
#' @param lat_col,lon_col Coordinate columns in \code{df}.
#' @param radii_km Donut-hole radii to try; 0 is the full pool. Default
#'   \code{c(0, 25, 50, 100)}.
#' @param endpoints Optional trajectory endpoints for the transport spec.
#' @param transport_mode,transport_radius_km,max_exposure_frac,blh_coupled,site_col
#'   Forwarded to \code{\link{nm_screen_donors}}.
#' @param scm_backend The estimator to refit. Default \code{"ascm"}.
#' @param min_donors A specification with fewer kept donors is reported with
#'   missing statistics instead of being fitted. Default 3.
#' @param ... Further arguments passed to \code{\link{nm_run_scm}}.
#'
#' @return A data.frame with one row per specification: \code{spec},
#'   \code{radius_km}, \code{transport_screened}, \code{n_donors},
#'   \code{n_dropped}, \code{att}, \code{att_cum}, \code{pre_rmse},
#'   \code{pre_r2}, \code{pre_trend_p} and \code{effective_n_donors}.
#' @seealso \code{\link{nm_screen_donors}}.
#' @export
nm_donut_hole_sensitivity <- function(df, date_col = "date", unit_col = "unit",
                                      outcome_col = "value", treated_unit,
                                      cutoff_date, donors = NULL,
                                      lat_col = "lat", lon_col = "lon",
                                      radii_km = c(0, 25, 50, 100),
                                      endpoints = NULL, transport_mode = "donor_back",
                                      transport_radius_km = 50.0,
                                      max_exposure_frac = 0.10, blh_coupled = TRUE,
                                      site_col = "site", scm_backend = "ascm",
                                      min_donors = 3L, ...) {
  all_units <- sort(unique(as.character(df[[unit_col]])))
  base_donors <- if (is.null(donors)) {
    setdiff(all_units, as.character(treated_unit))
  } else {
    setdiff(as.character(donors), as.character(treated_unit))
  }
  if (length(base_donors) == 0L) {
    stop("No valid donor units available for sensitivity analysis.", call. = FALSE)
  }
  backend_eff <- tolower(if (is.null(scm_backend)) "ascm" else scm_backend)
  if (!backend_eff %in% c("ascm", "sdid", "scm", "abadie", "did", "mcnnm", "robust", "mlscm")) {
    stop(sprintf("Unsupported scm_backend: %s", scm_backend), call. = FALSE)
  }

  specs <- list()
  seen <- character(0)
  for (r in as.numeric(radii_km)) {
    name <- if (r <= 0) "all" else sprintf("donut>=%gkm", r)
    if (!name %in% seen) {
      specs[[length(specs) + 1L]] <- list(name = name, radius = if (r > 0) r else NULL,
        transport = FALSE)
      seen <- c(seen, name)
    }
  }
  if (!is.null(endpoints)) {
    specs[[length(specs) + 1L]] <- list(name = "transport_screened", radius = NULL,
      transport = TRUE)
  }

  rows <- list()
  fits <- list()
  for (spec in specs) {
    scr <- nm_screen_donors(
      df, base_donors, treated_unit,
      unit_col = unit_col, lat_col = lat_col, lon_col = lon_col,
      min_distance_km = spec$radius,
      endpoints = if (spec$transport) endpoints else NULL,
      transport_mode = transport_mode,
      transport_radius_km = transport_radius_km,
      max_exposure_frac = max_exposure_frac,
      blh_coupled = blh_coupled, site_col = site_col
    )
    kept <- scr$kept_donors
    n_dropped <- length(scr$dropped_donors)
    if (length(kept) < as.integer(min_donors)) {
      rows[[length(rows) + 1L]] <- data.frame(
        spec = spec$name,
        radius_km = if (is.null(spec$radius)) 0 else as.numeric(spec$radius),
        transport_screened = spec$transport, n_donors = length(kept),
        n_dropped = n_dropped, att = NA_real_, att_cum = NA_real_,
        pre_rmse = NA_real_, pre_r2 = NA_real_, pre_trend_p = NA_real_,
        effective_n_donors = NA_real_, stringsAsFactors = FALSE
      )
      next
    }
    fit <- .nm_fit_donor_backend(
      backend_eff, df,
      date_col = date_col, unit_col = unit_col, outcome_col = outcome_col,
      treated_unit = treated_unit, cutoff_date = cutoff_date, donors = kept,
      dots = list(...)
    )
    diag <- nm_scm_diagnostics(fit, cutoff_date)
    fits[[spec$name]] <- fit
    rows[[length(rows) + 1L]] <- data.frame(
      spec = spec$name,
      radius_km = if (is.null(spec$radius)) 0 else as.numeric(spec$radius),
      transport_screened = spec$transport, n_donors = length(kept),
      n_dropped = n_dropped, att = as.numeric(diag$att),
      att_cum = as.numeric(diag$att_cum), pre_rmse = as.numeric(diag$pre_rmse),
      pre_r2 = as.numeric(diag$pre_r2),
      pre_trend_p = as.numeric(diag$pre_trend$p_slope),
      effective_n_donors = as.numeric(diag$effective_n_donors),
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, rows)
  attr(out, "fits") <- fits
  out
}
