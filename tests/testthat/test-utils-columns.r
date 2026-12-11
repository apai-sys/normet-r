# Column-name classifiers for meteorological variables and pollutants.
# Mirrors normet-py's tests/test_columns.py.

test_that("nm_is_met recognises canonical meteorological names and _era5 suffix", {
  met_names <- c(
    "ws", "wd", "t2m", "temp", "RH", "blh", "ssrd",
    "atmos_pres", "air_temp", "dew_point", "wind_speed", "cloud_cover",
    "PRES", "ws_era5", "WS_ERA5", "temp_era5", "blh_era5"
  )
  expect_true(all(nm_is_met(met_names)))
  expect_false(any(nm_is_pollutant(met_names)))
})

test_that("nm_is_pollutant recognises canonical pollutant names and suffixes", {
  pollutant_names <- c(
    "PM2.5", "pm25", "PM2_5", "PM10", "NO2", "NO", "NOx", "NOXasNO2",
    "O3", "SO2", "CO", "NH3", "BC", "Ox",
    "NO2_obs", "NO2_observed", "PM2.5_dw", "O3_conc",
    "so2_ugm3", "pm10_ug_m3", "o3_ppb", "co_ppm"
  )
  expect_true(all(nm_is_pollutant(pollutant_names)))
  expect_false(any(nm_is_met(pollutant_names)))
})

test_that("nm_is_met and nm_is_pollutant reject non-matching and substring-only names", {
  other <- c("species", "count", "concentration", "lon", "spd_limit", "date", "site")
  expect_false(any(nm_is_met(other)))
  expect_false(any(nm_is_pollutant(other)))
  expect_identical(nm_is_met("cloud_cover"), TRUE)
  expect_identical(nm_is_pollutant("cloud_cover"), FALSE)
})

test_that("nm_is_met and nm_is_pollutant handle vectorised and empty inputs", {
  cols <- c("NO2", "ws_era5", "species", "PM2.5_dw", "count", "cloud_cover")
  expect_identical(nm_is_met(cols), c(FALSE, TRUE, FALSE, FALSE, FALSE, TRUE))
  expect_identical(nm_is_pollutant(cols), c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_identical(nm_is_met(character(0)), logical(0))
  expect_identical(nm_is_pollutant(character(0)), logical(0))
})

test_that("my1 example dataset columns are classified accurately", {
  cols <- setdiff(colnames(my1), "date")
  expect_true(nm_is_pollutant(cols[1L]))
  expect_true(all(nm_is_met(cols[-1L])))
})
