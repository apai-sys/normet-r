# European Environment Agency (EEA) Parquet adapter -- offline mocked tests.
#
# All HTTP calls are intercepted via httr2::local_mocked_responses(); nothing
# here touches the network.

.eea_parquet_bytes <- function(pollutant_code = 8L,
                               values = c(3.2, -99.0, -999.0, 4.4),
                               site = "GB/GB_SamplingPoint_61464") {
  n <- length(values)
  df <- data.frame(
    Samplingpoint = rep(site, n),
    Pollutant     = rep(as.integer(pollutant_code), n),
    Start         = sprintf("2020-01-01 %02d:00:00", seq_len(n) - 1L),
    End           = sprintf("2020-01-01 %02d:00:00", seq_len(n)),
    Value         = as.numeric(values),
    Unit          = rep("ug.m-3", n),
    AggType       = rep("hour", n),
    Validity      = ifelse(values %in% c(-99, -999), -1L, 1L),
    stringsAsFactors = FALSE
  )
  tf <- tempfile(fileext = ".parquet")
  on.exit(unlink(tf), add = TRUE)
  arrow::write_parquet(df, tf)
  readBin(tf, what = "raw", n = file.info(tf)$size)
}

.eea_mock_feature <- function(code, name, lon, lat, rich = TRUE, country = "GB") {
  lines <- character(0)
  if (isTRUE(rich)) {
    lines <- c(
      ' - Fine particulate matter (PM2.5): <a href="https://blob/PM25.parquet">PM2.5</a>, ug/m<sup>3</sup>, (2013 - 2019)',
      ' - Nitrogen dioxide (air): <a href="https://blob/NO2.parquet">NO2</a>, ug/m<sup>3</sup>, (2013 - 2019)',
      ' - Nitrogen monoxide (air): <a href="https://blob/NO.parquet">NO</a>, ug/m<sup>3</sup>, (2014 - 2019)',
      ' - Nitrogen oxides (air): <a href="https://blob/NOX.parquet">NOX as NO2</a>, ug/m<sup>3</sup>, (2015 - 2018)',
      ' - Benzene (air): <a href="" style="color: Blue;">C6H6</a>, ug/m<sup>3</sup>, (2014 - 2017)',
      ' - Benzo(a)pyrene in PM10: <a href="https://blob/BaP.parquet">BaP in PM10</a>, ng/m<sup>3</sup>, (2013 - 2019)'
    )
  }
  lines <- c(
    lines,
    ' - Ozone (air): <a href="https://blob/O3.parquet">O3</a>, ug/m<sup>3</sup>, (2016 - 2020)'
  )
  popup <- paste0(
    "<p> Air Quality Station:<strong>x</strong></p>",
    paste0("<p>", lines, " </p>", collapse = "")
  )
  list(
    type = "Feature",
    properties = list(
      AirQualityStationEoICode = code,
      AQStationName = name,
      CountryCode = country,
      PopupInfo = popup
    ),
    geometry = list(type = "Point", coordinates = list(lon, lat))
  )
}

test_that("EEA pollutant codes include NO, NOXasNO2, and spelling aliases", {
  expect_equal(unname(nm_eea_pollutant_codes[["NO"]]), 20L)
  expect_equal(unname(nm_eea_pollutant_codes[["NOXasNO2"]]), 9L)
  expect_equal(.eea_resolve_notation("NO"), "NO")
  expect_equal(.eea_resolve_notation("no"), "NO")
  expect_equal(.eea_resolve_notation(20L), "NO")
  expect_equal(.eea_resolve_notation("NOXasNO2"), "NOXasNO2")
  expect_equal(.eea_resolve_notation("noxasno2"), "NOXasNO2")
  expect_equal(.eea_resolve_notation("NOX as NO2"), "NOXasNO2")
  expect_equal(.eea_resolve_notation("  nox   as  no2 "), "NOXasNO2")
  expect_equal(.eea_resolve_notation(9L), "NOXasNO2")
  expect_equal(.eea_resolve_code("nox as no2"), 9L)
  expect_error(.eea_resolve_notation("XYZ"), "Unknown pollutant")
})

test_that("nm_fetch_eea_data posts to Parquet API, masks -99/-999 sentinels, and warns on non-default output", {
  skip_if_not_installed("arrow")

  blob <- .eea_parquet_bytes(pollutant_code = 8L, values = c(12.5, -99.0, -999.0, 18.0))
  seen_bodies <- list()
  seen_urls <- character(0)

  httr2::local_mocked_responses(function(req) {
    seen_urls <<- c(seen_urls, req$url)
    seen_bodies[[length(seen_bodies) + 1L]] <<- req$body$data
    # Return Parquet bytes for January only; empty body for other months.
    if (identical(req$body$data$dateTimeStart, "2020-01-01T00:00:00")) {
      httr2::response(status_code = 200L, body = blob)
    } else {
      httr2::response(status_code = 200L, body = raw(0))
    }
  })

  df <- nm_fetch_eea_data("gb", "no2", 2020, 2020)
  expect_equal(length(seen_urls), 12L)
  expect_true(all(seen_urls == .NM_EEA_DOWNLOAD_API))
  expect_equal(seen_bodies[[1L]]$countries, list("GB"))
  expect_equal(seen_bodies[[1L]]$pollutants, list("NO2"))
  expect_equal(seen_bodies[[1L]]$dataset, 1L)
  expect_equal(nrow(df), 4L)
  expect_equal(unique(df$pollutant), "NO2")
  expect_equal(unique(df$country), "GB")
  expect_equal(sum(is.na(df$value)), 2L)
  expect_equal(df$value[!is.na(df$value)], c(12.5, 18.0))
  expect_s3_class(df$date, "POSIXct")
  expect_equal(attr(df$date, "tzone"), "UTC")

  # Station substring filter and keep_columns
  df_sub <- nm_fetch_eea_data("GB", "NO2", 2020, 2020,
                              station = "samplingpoint_61464",
                              keep_columns = c("date", "value"))
  expect_equal(colnames(df_sub), c("date", "value"))
  expect_equal(nrow(df_sub), 4L)

  # Non-default output parameter emits deprecation warning but still works
  expect_warning(
    nm_fetch_eea_data("GB", "NO2", 2020, 2020, output = "CSV"),
    "deprecated"
  )
})

test_that("nm_fetch_eea_data returns empty data.frame when service yields no Parquet rows", {
  skip_if_not_installed("arrow")

  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 200L, body = raw(0))
  })
  df <- nm_fetch_eea_data("GB", "O3", 2020, 2020)
  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), 0L)
})

test_that("nm_list_eea_stations parses popup blobs, filters pollutants, and paginates", {
  feats <- list(
    .eea_mock_feature("GB0777A", "Liverpool Speke", -2.84, 53.35, rich = TRUE),
    .eea_mock_feature("GB0742A", "Inverness", -4.24, 57.48, rich = FALSE)
  )
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(type = "FeatureCollection", features = feats))
  })

  df <- nm_list_eea_stations("gb", pollutants = c("PM2.5", "O3"))
  expect_equal(df$code, c("GB0777A", "GB0742A"))
  expect_equal(df$pollutants, c("PM2.5, O3", "O3"))
  expect_equal(df$lat[1L], 53.35, tolerance = 1e-6)
  expect_equal(df$lon[1L], -2.84, tolerance = 1e-6)

  links <- jsonlite::fromJSON(df$links[df$code == "GB0777A"])
  expect_setequal(names(links), c("PM2.5", "NO2", "NO", "NOXasNO2", "O3"))
  expect_true(endsWith(links[["PM2.5"]]$url, "PM25.parquet"))
  expect_equal(c(links[["PM2.5"]]$from, links[["PM2.5"]]$to), c(2013L, 2019L))
  expect_equal(c(links[["NOXasNO2"]]$from, links[["NOXasNO2"]]$to), c(2015L, 2018L))

  # Pagination across ArcGIS pages
  local_mocked_bindings(.NM_EEA_ARCGIS_PAGE = 2L)
  paged_feats <- lapply(1:3, function(i) {
    .eea_mock_feature(sprintf("GB000%dA", i), sprintf("Station %d", i), 0.0, 50.0, rich = FALSE)
  })
  seen_offsets <- integer(0)
  httr2::local_mocked_responses(function(req) {
    m <- regmatches(req$url, regexec("resultOffset=(\\d+)", req$url))[[1L]]
    off <- as.integer(m[2L])
    seen_offsets <<- c(seen_offsets, off)
    slice <- if (off < length(paged_feats)) {
      paged_feats[(off + 1L):min(length(paged_feats), off + 2L)]
    } else {
      list()
    }
    httr2::response_json(body = list(type = "FeatureCollection", features = slice))
  })

  df_all <- nm_list_eea_stations("GB")
  expect_equal(seen_offsets, c(0L, 2L))
  expect_equal(nrow(df_all), 3L)
})

test_that("nm_fetch_eea_station downloads station blobs for NO, NOXasNO2, aliases, and errors cleanly", {
  skip_if_not_installed("arrow")

  feats <- list(
    .eea_mock_feature("DEUB044", "Bremen", 8.8, 53.1, rich = TRUE, country = "DE"),
    .eea_mock_feature("DEUB099", "O3 Only", 9.0, 52.0, rich = FALSE, country = "DE")
  )
  blobs <- list(
    "https://blob/NO.parquet"  = .eea_parquet_bytes(20L, c(5.0, 6.0, -999.0), "DE/SP_1"),
    "https://blob/NOX.parquet" = .eea_parquet_bytes(9L,  c(15.0, -99.0, 20.0), "DE/SP_1"),
    "https://blob/NO2.parquet" = .eea_parquet_bytes(8L,  c(10.0, -99.0, -999.0, 14.0), "DE/SP_1")
  )

  httr2::local_mocked_responses(function(req) {
    if (grepl("/query", req$url, fixed = TRUE)) {
      return(httr2::response_json(body = list(type = "FeatureCollection", features = feats)))
    }
    httr2::response(status_code = 200L, body = blobs[[req$url]])
  })

  cases <- list(
    list(q = "NO",          exp = "NO",       n_na = 1L),
    list(q = "no",          exp = "NO",       n_na = 1L),
    list(q = 20L,           exp = "NO",       n_na = 1L),
    list(q = "NOXasNO2",    exp = "NOXasNO2", n_na = 1L),
    list(q = "noxasno2",    exp = "NOXasNO2", n_na = 1L),
    list(q = "NOX as NO2",  exp = "NOXasNO2", n_na = 1L),
    list(q = 9L,            exp = "NOXasNO2", n_na = 1L),
    list(q = "no2",         exp = "NO2",      n_na = 2L)
  )

  for (cs in cases) {
    df <- nm_fetch_eea_station("deub044", country = "DE", pollutant = cs$q)
    expect_equal(unique(df$pollutant), cs$exp, info = as.character(cs$q))
    expect_equal(unique(df$site), "Bremen")
    expect_equal(unique(df$lat), 53.1)
    expect_equal(unique(df$lon), 8.8)
    expect_equal(sum(is.na(df$value)), cs$n_na, info = as.character(cs$q))
    expect_s3_class(df$date, "POSIXct")
  }

  expect_error(
    nm_fetch_eea_station("DEUB099", country = "DE", pollutant = "PM2.5"),
    "no PM2.5 blob"
  )
  expect_error(
    nm_fetch_eea_station("DE9999", country = "DE", pollutant = "NO2"),
    "No EEA station"
  )
  expect_error(
    nm_fetch_eea_station("DEUB044", country = "DE", pollutant = "XYZ"),
    "Unknown pollutant"
  )
})
