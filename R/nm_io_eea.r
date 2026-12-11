# European Environment Agency (EEA) Parquet Download & Station-Discovery Adapter
#
# Fetches hourly air-quality measurements from the EEA Parquet download API
# (POST .../ParquetFile/dynamic) and discovers per-station Parquet histories
# via the EEA ArcGIS monitoring-stations map service.

NULL

.NM_EEA_DOWNLOAD_API <- paste0(
  "https://eeadmz1-downloads-api-appservice.azurewebsites.net/",
  "ParquetFile/dynamic"
)
.NM_EEA_DATASET <- 1L
.NM_EEA_STATIONS_MAP <- paste0(
  "https://air.discomap.eea.europa.eu/arcgis/rest/services/AirQuality/",
  "AirQualityDownloadServiceEUMonitoringStations/MapServer/0/query"
)
.NM_EEA_ARCGIS_PAGE <- 2000L
.NM_EEA_MISSING_BULK <- -99.0
.NM_EEA_MISSING_BLOB <- -999.0
.NM_EEA_BLOB_LINE <- 'href="([^"]+\\.parquet)"[^>]*>([^<]*)</a>[^()]*\\((\\d{4})\\s*-\\s*(\\d{4})\\)'
.NM_EEA_TIDY_COLS <- c(
  "date", "site", "country", "pollutant", "value", "unit", "aggregation", "validity"
)

#' EEA Pollutant Codes
#'
#' Named integer vector mapping pollutant names to EEA/EIONET codes.
#' @export
nm_eea_pollutant_codes <- c(
  "PM2.5"    = 6001L,
  "PM10"     = 5L,
  "NO2"      = 8L,
  "O3"       = 7L,
  "SO2"      = 1L,
  "CO"       = 10L,
  "NO"       = 20L,
  "NOXasNO2" = 9L
)

.NM_EEA_NOTATION_BY_ANCHOR <- c(
  "pm2.5"      = "PM2.5",
  "pm10"       = "PM10",
  "no2"        = "NO2",
  "no"         = "NO",
  "nox as no2" = "NOXasNO2",
  "o3"         = "O3",
  "so2"        = "SO2",
  "co"         = "CO"
)

.eea_resolve_notation <- function(pollutant,
                                  codes = nm_eea_pollutant_codes,
                                  aliases = .NM_EEA_NOTATION_BY_ANCHOR) {
  if ((is.numeric(pollutant) || is.integer(pollutant)) && !is.logical(pollutant) &&
      length(pollutant) == 1L && is.finite(pollutant)) {
    idx <- match(as.integer(pollutant), unname(codes))
    if (!is.na(idx)) return(names(codes)[idx])
  } else if (!is.logical(pollutant) && length(pollutant) == 1L && !is.na(pollutant)) {
    key <- tolower(gsub("\\s+", " ", trimws(as.character(pollutant))))
    idx <- match(key, tolower(names(codes)))
    if (!is.na(idx)) return(names(codes)[idx])
    if (!is.null(aliases) && key %in% names(aliases)) {
      return(unname(aliases[[key]]))
    }
  }
  stop("Unknown pollutant '", pollutant, "'. Known: ",
       paste(names(codes), collapse = ", "), call. = FALSE)
}

.eea_resolve_code <- function(pollutant) {
  as.integer(nm_eea_pollutant_codes[[.eea_resolve_notation(pollutant)]])
}

.eea_month_windows <- function(year_from, year_to) {
  y0 <- as.integer(year_from)[1L]
  y1 <- as.integer(year_to)[1L]
  if (is.na(y0) || is.na(y1) || y0 > y1) {
    stop("`year_from` must be an integer <= `year_to`.", call. = FALSE)
  }
  starts <- seq.Date(
    as.Date(sprintf("%04d-01-01", y0)),
    as.Date(sprintf("%04d-12-01", y1)),
    by = "month"
  )
  lapply(starts, function(s) {
    end_d <- seq.Date(s, by = "month", length.out = 2L)[2L] - 1L
    c(
      start = paste0(format(s, "%Y-%m-%d"), "T00:00:00"),
      end   = paste0(format(end_d, "%Y-%m-%d"), "T23:59:59")
    )
  })
}

.eea_tidy <- function(raw_df, country) {
  raw_df <- as.data.frame(raw_df, stringsAsFactors = FALSE)
  n <- nrow(raw_df)
  if (n == 0L) return(data.frame())

  start_col <- raw_df[["Start"]]
  dates <- if (inherits(start_col, "POSIXt")) {
    t <- as.POSIXct(start_col)
    attr(t, "tzone") <- "UTC"
    t
  } else {
    .to_datetime_coerced(as.character(start_col))
  }

  values <- suppressWarnings(as.numeric(raw_df[["Value"]]))
  values[values %in% c(.NM_EEA_MISSING_BULK, .NM_EEA_MISSING_BLOB)] <- NA_real_

  pol_raw <- raw_df[["Pollutant"]]
  pol_num <- suppressWarnings(as.integer(as.numeric(pol_raw)))
  code_to_name <- stats::setNames(names(nm_eea_pollutant_codes),
                                  as.character(unname(nm_eea_pollutant_codes)))
  pol_key <- as.character(pol_num)
  pol_mapped <- ifelse(
    !is.na(pol_num) & pol_key %in% names(code_to_name),
    unname(code_to_name[pol_key]),
    as.character(pol_raw)
  )

  data.frame(
    date        = dates,
    site        = as.character(raw_df[["Samplingpoint"]]),
    country     = rep(toupper(as.character(country)[1L]), n),
    pollutant   = as.character(pol_mapped),
    value       = values,
    unit        = as.character(raw_df[["Unit"]]),
    aggregation = as.character(raw_df[["AggType"]]),
    validity    = suppressWarnings(as.integer(as.numeric(raw_df[["Validity"]]))),
    stringsAsFactors = FALSE
  )
}

.eea_is_parquet_bytes <- function(raw_bytes) {
  is.raw(raw_bytes) && length(raw_bytes) >= 4L &&
    identical(raw_bytes[1:4], charToRaw("PAR1"))
}

.eea_notation_for_anchor <- function(text) {
  key <- tolower(gsub("\\s+", " ", trimws(as.character(text))))
  if (key %in% names(.NM_EEA_NOTATION_BY_ANCHOR)) {
    unname(.NM_EEA_NOTATION_BY_ANCHOR[[key]])
  } else {
    NULL
  }
}

.eea_list_features <- function(country) {
  nm_require("httr2", hint = "install.packages('httr2')")
  nm_require("jsonlite", hint = "install.packages('jsonlite')")
  ctry <- toupper(as.character(country)[1L])
  rows <- list()
  offset <- 0L
  repeat {
    req <- httr2::request(.NM_EEA_STATIONS_MAP)
    req <- httr2::req_url_query(
      req,
      where             = paste0("CountryCode='", ctry, "'"),
      outFields         = "*",
      f                 = "geojson",
      outSR             = "4326",
      resultOffset      = offset,
      resultRecordCount = .NM_EEA_ARCGIS_PAGE
    )
    req <- httr2::req_timeout(req, seconds = 120)
    resp <- tryCatch(
      httr2::req_perform(req),
      error = function(e) {
        stop("EEA stations query failed: ", conditionMessage(e), call. = FALSE)
      }
    )
    parsed <- jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = FALSE)
    feats <- parsed$features
    if (is.null(feats) || length(feats) == 0L) break
    rows <- c(rows, feats)
    offset <- offset + length(feats)
    if (length(feats) < .NM_EEA_ARCGIS_PAGE) break
  }
  rows
}

.eea_parse_feature <- function(f, country) {
  a <- f$properties %||% f$attributes %||% list()
  code <- a$AirQualityStationEoICode %||% a$AirQualityStation %||% ""
  if (!is.character(code) || !nzchar(trimws(code))) return(NULL)
  code <- as.character(code)[1L]

  g <- f$geometry %||% list()
  coords <- g$coordinates
  if (!is.null(coords) && length(coords) >= 2L) {
    lon <- suppressWarnings(as.numeric(coords[[1L]]))
    lat <- suppressWarnings(as.numeric(coords[[2L]]))
  } else {
    lon <- suppressWarnings(as.numeric(g$x %||% NA_real_))
    lat <- suppressWarnings(as.numeric(g$y %||% NA_real_))
  }
  if (!is.finite(lat) || !is.finite(lon)) return(NULL)

  pollutants <- list()
  years <- list()
  popup <- as.character(a$PopupInfo %||% "")[1L]
  if (nzchar(popup)) {
    m_all <- gregexpr(.NM_EEA_BLOB_LINE, popup, perl = TRUE)
    hits <- regmatches(popup, m_all)[[1L]]
    for (hit in hits) {
      parts <- regmatches(hit, regexec(.NM_EEA_BLOB_LINE, hit, perl = TRUE))[[1L]]
      if (length(parts) >= 5L) {
        norm <- .eea_notation_for_anchor(parts[3L])
        if (!is.null(norm) && is.null(pollutants[[norm]])) {
          pollutants[[norm]] <- parts[2L]
          years[[norm]] <- c(as.integer(parts[4L]), as.integer(parts[5L]))
        }
      }
    }
  }

  site_name <- a$AQStationName %||% code
  if (!is.character(site_name) || !nzchar(trimws(site_name))) site_name <- code

  list(
    site       = as.character(site_name)[1L],
    code       = code,
    site_type  = "",
    country    = toupper(as.character(country)[1L]),
    lat        = lat,
    lon        = lon,
    pollutants = pollutants,
    years      = years
  )
}

#' Download Air-Quality Data from the EEA
#'
#' Queries the EEA Parquet download service (\code{POST .../ParquetFile/dynamic})
#' in monthly windows for the requested country, pollutant, and year range,
#' masks \code{-99}/\code{-999} missing-value sentinels to \code{NA}, and
#' concatenates the results into a single tidy \code{data.frame}.
#'
#' @param country Character. ISO-2 country code (e.g. \code{"GB"}, \code{"DE"}).
#' @param pollutant Character or integer. Pollutant name (\code{"PM2.5"},
#'   \code{"PM10"}, \code{"NO2"}, \code{"NO"}, \code{"NOXasNO2"}, \code{"O3"},
#'   \code{"SO2"}, \code{"CO"}, or spelling alias such as \code{"NOX as NO2"})
#'   or integer EIONET code.
#' @param year_from,year_to Integer. Inclusive year range.
#' @param station Character. Optional case-insensitive station substring filter
#'   applied to \code{site} (e.g. \code{"GB0001A"}). If \code{NULL}, all
#'   stations in \code{country} are returned.
#' @param source Character. EEA dataflow source. One of \code{"All"},
#'   \code{"E1a"}, \code{"E2a"}. Default \code{"All"}.
#' @param output Character. Retained for 0.3.x backwards compatibility; the EEA
#'   API now returns Parquet exclusively. Emits a warning if set to a value
#'   other than \code{"TEXT"}.
#' @param keep_columns Character vector. Restrict returned columns to this
#'   subset. Defaults to the standard tidy column set.
#'
#' @return \code{data.frame} with columns \code{date} (UTC \code{POSIXct}),
#'   \code{site}, \code{country}, \code{pollutant}, \code{value}, \code{unit},
#'   \code{aggregation}, \code{validity} (or the requested \code{keep_columns}).
#'   Sorted by \code{(site, date)}. Empty \code{data.frame} if no rows are
#'   returned.
#' @export
nm_fetch_eea_data <- function(country,
                              pollutant,
                              year_from,
                              year_to,
                              station      = NULL,
                              source       = "All",
                              output       = "TEXT",
                              keep_columns = NULL) {
  if (!missing(output) && !identical(as.character(output)[1L], "TEXT")) {
    warning(
      "`output` is deprecated: the EEA API now returns Parquet exclusively; ",
      "ignoring `output = '", output, "'`.",
      call. = FALSE
    )
  }

  nm_require("httr2", hint = "install.packages('httr2')")
  nm_require("arrow", hint = "install.packages('arrow')")
  log <- nm_get_logger("io.eea")

  notation <- .eea_resolve_notation(pollutant)
  windows <- .eea_month_windows(year_from, year_to)
  ctry <- toupper(as.character(country)[1L])

  log$info(
    "Querying EEA Parquet service for %s %s %d-%d (%d monthly request(s))",
    ctry, notation, as.integer(year_from), as.integer(year_to), length(windows)
  )

  frames <- list()
  for (w in windows) {
    body <- list(
      countries     = list(ctry),
      cities        = list(),
      pollutants    = list(notation),
      dataset       = .NM_EEA_DATASET,
      dateTimeStart = unname(w[["start"]]),
      dateTimeEnd   = unname(w[["end"]]),
      compress      = FALSE
    )
    if (!is.null(source) && nzchar(source) && toupper(as.character(source)[1L]) != "ALL") {
      body$source <- as.character(source)[1L]
    }

    req <- httr2::request(.NM_EEA_DOWNLOAD_API)
    req <- httr2::req_body_json(req, data = body, auto_unbox = TRUE)
    req <- httr2::req_timeout(req, seconds = 300)
    resp <- tryCatch(
      httr2::req_perform(req),
      error = function(e) {
        stop("EEA download request failed: ", conditionMessage(e), call. = FALSE)
      }
    )

    raw_bytes <- if (httr2::resp_has_body(resp)) httr2::resp_body_raw(resp) else raw(0)
    if (.eea_is_parquet_bytes(raw_bytes)) {
      raw_df <- as.data.frame(arrow::read_parquet(raw_bytes))
      if (nrow(raw_df) > 0L) {
        frames[[length(frames) + 1L]] <- .eea_tidy(raw_df, ctry)
      }
    }
  }

  if (length(frames) == 0L) {
    log$warn("EEA returned no rows for %s %s %d-%d.",
             ctry, notation, as.integer(year_from), as.integer(year_to))
    return(data.frame())
  }

  df <- do.call(rbind, frames)
  if (!is.null(station) && nzchar(as.character(station)[1L])) {
    needle <- tolower(as.character(station)[1L])
    df <- df[grepl(needle, tolower(df$site), fixed = TRUE), , drop = FALSE]
  }
  if (nrow(df) == 0L) {
    rownames(df) <- NULL
    return(df)
  }

  df <- df[order(df$site, df$date), , drop = FALSE]
  cols <- if (!is.null(keep_columns)) {
    keep_columns
  } else {
    intersect(.NM_EEA_TIDY_COLS, colnames(df))
  }
  df <- df[, cols, drop = FALSE]
  rownames(df) <- NULL
  df
}

#' List EEA Air-Quality Monitoring Stations
#'
#' Queries the EEA ArcGIS monitoring-stations map service for \code{country},
#' paginating across all feature pages and parsing each station's per-pollutant
#' Parquet archive links.
#'
#' @param country Character. ISO-2 country code (e.g. \code{"GB"}, \code{"DE"}).
#' @param pollutants Optional character vector of pollutant notations to filter
#'   by (e.g. \code{c("PM2.5", "O3")}). Stations reporting none of the
#'   requested pollutants are dropped.
#'
#' @return \code{data.frame} with columns \code{site}, \code{code},
#'   \code{site_type}, \code{country}, \code{pollutants}, \code{n},
#'   \code{from}, \code{to}, \code{lat}, \code{lon}, and \code{links} (a JSON
#'   mapping pollutant notation to \code{url}, \code{from}, \code{to}), sorted
#'   by \code{n} descending then \code{site} ascending.
#' @export
nm_list_eea_stations <- function(country, pollutants = NULL) {
  nm_require("jsonlite", hint = "install.packages('jsonlite')")
  pol_list <- if (!is.null(pollutants) && length(pollutants) > 0L) {
    vapply(as.character(pollutants), function(p) {
      tryCatch(.eea_resolve_notation(p), error = function(e) p)
    }, character(1), USE.NAMES = FALSE)
  } else {
    character(0)
  }

  feats <- .eea_list_features(country)
  rows <- list()
  for (f in feats) {
    p <- .eea_parse_feature(f, country)
    if (is.null(p)) next
    have <- pol_list[pol_list %in% names(p$pollutants)]
    if (length(pol_list) > 0L && length(have) == 0L) next

    links_list <- stats::setNames(
      lapply(names(p$pollutants), function(k) {
        list(url = p$pollutants[[k]], from = p$years[[k]][1L], to = p$years[[k]][2L])
      }),
      names(p$pollutants)
    )
    links_json <- if (length(links_list) > 0L) {
      as.character(jsonlite::toJSON(links_list, auto_unbox = TRUE))
    } else {
      "{}"
    }

    rows[[length(rows) + 1L]] <- data.frame(
      site       = p$site,
      code       = p$code,
      site_type  = p$site_type,
      country    = p$country,
      pollutants = if (length(have) > 0L) paste(have, collapse = ", ") else "see links",
      n          = if (length(have) > 0L) length(have) else length(p$pollutants),
      from       = "",
      to         = "",
      lat        = p$lat,
      lon        = p$lon,
      links      = links_json,
      stringsAsFactors = FALSE
    )
  }

  if (length(rows) == 0L) return(data.frame())
  df <- do.call(rbind, rows)
  df <- df[order(-df$n, df$site), , drop = FALSE]
  rownames(df) <- NULL
  df
}

#' Download One EEA Station's Full Parquet History
#'
#' Resolves \code{station} in \code{country} via the EEA ArcGIS map service,
#' downloads the station's Parquet blob for \code{pollutant}, masks
#' \code{-99}/\code{-999} missing-value sentinels to \code{NA}, and attaches
#' the station name and coordinates.
#'
#' @param station Character. EEA station EoI code (e.g. \code{"GB0777A"},
#'   \code{"DEUB044"}). Case-insensitive.
#' @param country Character. ISO-2 country code (e.g. \code{"GB"}, \code{"DE"}).
#' @param pollutant Character or integer. Pollutant name (\code{"PM2.5"},
#'   \code{"PM10"}, \code{"NO2"}, \code{"NO"}, \code{"NOXasNO2"}, \code{"O3"},
#'   \code{"SO2"}, \code{"CO"}, or alias \code{"NOX as NO2"}) or EIONET integer
#'   code.
#'
#' @return \code{data.frame} with columns \code{date}, \code{site},
#'   \code{country}, \code{pollutant}, \code{value}, \code{unit},
#'   \code{aggregation}, \code{validity}, \code{lat}, and \code{lon}.
#' @export
nm_fetch_eea_station <- function(station, country, pollutant) {
  nm_require("httr2", hint = "install.packages('httr2')")
  nm_require("arrow", hint = "install.packages('arrow')")

  notation <- .eea_resolve_notation(pollutant)
  ctry <- toupper(as.character(country)[1L])
  target_code <- toupper(as.character(station)[1L])

  site_name <- ""
  links <- list()
  lat <- NA_real_
  lon <- NA_real_
  found <- FALSE

  for (f in .eea_list_features(ctry)) {
    p <- .eea_parse_feature(f, ctry)
    if (!is.null(p) && toupper(p$code) == target_code) {
      site_name <- p$site
      links <- p$pollutants
      lat <- p$lat
      lon <- p$lon
      found <- TRUE
      break
    }
  }

  if (!found || length(links) == 0L) {
    stop(sprintf("No EEA station '%s' found for country '%s'.", station, country), call. = FALSE)
  }

  url <- links[[notation]]
  if (is.null(url) || !nzchar(url)) {
    avail <- if (length(links) > 0L) paste(names(links), collapse = ", ") else "none"
    stop(
      sprintf("EEA station %s (%s) reports no %s blob. Its pollutants: %s.",
              station, site_name, notation, avail),
      call. = FALSE
    )
  }

  req <- httr2::req_timeout(httr2::request(url), seconds = 300)
  resp <- tryCatch(
    httr2::req_perform(req),
    error = function(e) {
      stop("EEA station blob download failed: ", conditionMessage(e), call. = FALSE)
    }
  )

  raw_bytes <- if (httr2::resp_has_body(resp)) httr2::resp_body_raw(resp) else raw(0)
  if (!.eea_is_parquet_bytes(raw_bytes)) return(data.frame())
  raw_df <- as.data.frame(arrow::read_parquet(raw_bytes))
  if (nrow(raw_df) == 0L) return(data.frame())

  df <- .eea_tidy(raw_df, ctry)
  df <- df[df$pollutant == notation, , drop = FALSE]
  if (nrow(df) == 0L) {
    rownames(df) <- NULL
    return(df)
  }
  df$site <- if (nzchar(site_name)) site_name else as.character(station)[1L]
  df$lat <- lat
  df$lon <- lon
  df <- df[, c(.NM_EEA_TIDY_COLS, "lat", "lon"), drop = FALSE]
  rownames(df) <- NULL
  df
}
