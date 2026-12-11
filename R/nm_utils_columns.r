# Column-name classifiers for meteorological variables and pollutants.
#
# Ported from Python normet utils/columns.py.

.NM_MET_NAMES <- c(
  "ws", "wd", "u10", "v10", "ws10", "wd10", "wspd", "wdir", "wspm",
  "wind_speed", "windspeed", "wind_speed_10m",
  "wind_dir", "winddir", "wind_direction", "wind_direction_10m",
  "t2m", "temp", "temperature", "temperature_2m", "air_temp", "air_temperature",
  "d2m", "dewp", "dewpoint", "dew_point", "dew_point_2m",
  "rh", "rh2m", "humidity", "relative_humidity", "relative_humidity_2m",
  "blh", "pblh", "boundary_layer_height", "mixdepth",
  "sp", "msl", "slp", "pres", "pressure", "surface_pressure", "atmos_pres",
  "ssr", "ssrd", "srad", "solar", "shortwave_radiation",
  "tcc", "cloud", "cloud_cover", "ceil_hgt", "visibility",
  "tp", "rain", "rainfall", "precip", "precipitation"
)

.NM_POLLUTANTS <- c(
  "PM2.5", "PM25", "PM2_5", "PM10",
  "NO2", "NO", "NOX", "NOXASNO2",
  "O3", "SO2", "CO", "NH3", "BC", "OX"
)

.NM_MET_SUFFIXES <- c("_era5")
.NM_POLLUTANT_SUFFIXES <- c(
  "_obs", "_observed", "_dw", "_conc", "_ugm3", "_ug_m3", "_ppb", "_ppm"
)

.nm_strip_column_suffix <- function(names_lower, suffixes) {
  out <- names_lower
  for (i in seq_along(out)) {
    nm <- out[i]
    for (suf in suffixes) {
      if (endsWith(nm, suf)) {
        out[i] <- substr(nm, 1L, nchar(nm) - nchar(suf))
        break
      }
    }
  }
  out
}

#' Classify whether column name(s) denote meteorological variables
#'
#' Recognises canonical meteorological column names (Open-Meteo, ERA5/CDS, and
#' station conventions), stripping known source suffixes such as `_era5`.
#'
#' @param column Character vector of column name(s).
#' @return Logical vector of the same length as `column`.
#' @export
nm_is_met <- function(column) {
  stems <- .nm_strip_column_suffix(tolower(as.character(column)), .NM_MET_SUFFIXES)
  stems %in% .NM_MET_NAMES
}

#' Classify whether column name(s) denote air-quality pollutants
#'
#' Recognises canonical pollutant names (`NO2`, `PM2.5`, `O3`, `NO`, `NOX`,
#' `NOXASNO2`, `SO2`, `CO`, `NH3`, `BC`, `OX`, etc.), stripping measurement or
#' unit suffixes (`_obs`, `_observed`, `_dw`, `_conc`, `_ugm3`, `_ug_m3`,
#' `_ppb`, `_ppm`).
#'
#' @param column Character vector of column name(s).
#' @return Logical vector of the same length as `column`.
#' @export
nm_is_pollutant <- function(column) {
  stems <- .nm_strip_column_suffix(tolower(as.character(column)), .NM_POLLUTANT_SUFFIXES)
  toupper(stems) %in% .NM_POLLUTANTS
}
