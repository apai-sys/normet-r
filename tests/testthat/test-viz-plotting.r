# Synthetic results shaped as nm_decompose's and nm_rolling's, so no model is trained.
.hours <- function(n) as.POSIXct("2020-01-01", tz = "UTC") + (seq_len(n) - 1) * 3600

test_that("a decomposition's stack leaves out the total its parts add up to", {
  set.seed(1)
  n <- 48
  emi <- data.frame(date = .hours(n), observed = rnorm(n, 50), emi_base = 30,
                    date_unix = rnorm(n), day_julian = rnorm(n), weekday = rnorm(n),
                    hour = rnorm(n), emi_noise = rnorm(n))
  emi$emi_total <- rowSums(emi[c("emi_base", "date_unix", "day_julian", "weekday", "hour",
                                 "emi_noise")])
  stacked <- levels(ggplot2::ggplot_build(nm_plot_decomposition_stack(emi))$plot$data$variable)
  expect_false("emi_total" %in% stacked)
  expect_setequal(stacked, c("emi_base", "date_unix", "day_julian", "weekday", "hour", "emi_noise"))

  met <- data.frame(date = .hours(n), emi_total = rnorm(n, 40), ws = rnorm(n), temp = rnorm(n),
                    met_base = 1, met_noise = rnorm(n))
  met$met_total <- rowSums(met[c("ws", "temp", "met_base", "met_noise")])
  met$observed <- met$emi_total + met$met_total
  stacked <- levels(nm_plot_decomposition_stack(met)$data$variable)
  expect_setequal(stacked, c("emi_total", "ws", "temp", "met_base", "met_noise"))
  # Asked for, a column is still left out as it is told.
  stacked <- levels(nm_plot_decomposition_stack(met, exclude = c("observed", "ws"))$data$variable)
  expect_true(all(c("met_total", "emi_total") %in% stacked))
  expect_false("ws" %in% stacked)
})

test_that("nm_plot_rolling draws the windows' mean, their spread and the observed series", {
  n <- 72
  rolled <- data.frame(date = .hours(n),
                       window_01 = c(1:48, rep(NA, 24)),
                       window_02 = c(rep(NA, 24), 1:48 + 2))
  df_prep <- data.frame(date = .hours(n), value = seq_len(n) * 1.5)
  p <- nm_plot_rolling(rolled, data = df_prep)
  expect_s3_class(p, "ggplot")
  d <- p$data[!is.na(p$data$date), ]
  expect_equal(d$rolling_mean[1], 1)             # one window: its own value
  expect_true(is.na(d$band_low[1]))              # and no spread
  expect_equal(d$rolling_mean[30], (30 + 6 + 2) / 2)
  expect_false(is.na(d$band_low[30]))            # two overlap: a band
  expect_equal(d$observed, df_prep$value)
  expect_equal(p$labels$title, "Rolling normalisation — mean of 2 windows")
  expect_no_error(ggplot2::ggplot_build(p))
  # Without the table: no observed series, the windows still drawn.
  expect_false("observed" %in% colnames(nm_plot_rolling(rolled)$data))
  expect_error(nm_plot_rolling(data.frame(date = .hours(3), x = 1:3)), "window")

  old <- options(normet.lang = "zh")
  on.exit(options(old))
  expect_equal(nm_plot_rolling(rolled)$labels$title,
               "滚动归一化——2 个窗口的均值")
})

test_that("nm_plot_pdp_grid treats date_unix as continuous, hour as discrete, and formats axes", {
  pdp_df <- rbind(
    data.frame(
      variable = "date_unix",
      value = seq(1577836800, 1593561600, length.out = 20),
      pdp_mean = seq(20, 30, length.out = 20),
      pdp_lower = seq(18, 28, length.out = 20),
      pdp_upper = seq(22, 32, length.out = 20)
    ),
    data.frame(
      variable = "hour",
      value = 0:23,
      pdp_mean = sin((0:23) / 4) * 5 + 25,
      pdp_lower = sin((0:23) / 4) * 5 + 23,
      pdp_upper = sin((0:23) / 4) * 5 + 27
    ),
    data.frame(
      variable = "weekday",
      value = 0:6,
      pdp_mean = c(24, 25, 26, 25, 24, 20, 19),
      pdp_lower = c(22, 23, 24, 23, 22, 18, 17),
      pdp_upper = c(26, 27, 28, 27, 26, 22, 21)
    ),
    data.frame(
      variable = "month",
      value = 1:12,
      pdp_mean = cos((1:12) / 2) * 3 + 25,
      pdp_lower = cos((1:12) / 2) * 3 + 23,
      pdp_upper = cos((1:12) / 2) * 3 + 27
    ),
    data.frame(
      variable = "wd",
      value = seq(0, 360, length.out = 19),
      pdp_mean = seq(15, 25, length.out = 19),
      pdp_lower = seq(14, 24, length.out = 19),
      pdp_upper = seq(16, 26, length.out = 19)
    )
  )

  p <- nm_plot_pdp_grid(pdp_df, cols = 3)
  expect_s3_class(p, "ggplot")

  # date_unix and wd are continuous; hour, weekday, month are discrete.
  disc_by_var <- tapply(p$data$.discrete, as.character(p$data$variable), unique)
  expect_false(unname(disc_by_var["date_unix"]))
  expect_false(unname(disc_by_var["wd"]))
  expect_true(unname(disc_by_var["hour"]))
  expect_true(unname(disc_by_var["weekday"]))
  expect_true(unname(disc_by_var["month"]))

  # Ribbon layer is drawn from pdp_lower / pdp_upper, line for continuous, step+point for discrete.
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomRibbon" %in% geoms)
  expect_true("GeomLine" %in% geoms)
  expect_true("GeomStep" %in% geoms)
  expect_true("GeomPoint" %in% geoms)

  built <- ggplot2::ggplot_build(p)
  expect_equal(length(built$layout$panel_params), 5L)
  panel_vars <- as.character(built$layout$layout$variable)
  get_lbls <- function(v) {
    lbls <- built$layout$panel_params[[which(panel_vars == v)]]$x$get_labels()
    lbls[!is.na(lbls)]
  }
  expect_true(all(grepl("^2020-", get_lbls("date_unix"))))
  expect_equal(get_lbls("hour"), c("0", "6", "12", "18", "23"))
  expect_equal(get_lbls("weekday"), c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"))
  expect_equal(get_lbls("month"), c("Jan", "Apr", "Jul", "Oct"))
  expect_equal(get_lbls("wd"), paste0(c(0, 90, 180, 270, 360), "\u00b0"))
})

test_that("nm_plot_polar handles all-calm wind records without error", {
  calm <- data.frame(
    ws = rep(0, 24),
    wd = seq(0, 345, length.out = 24),
    NO2 = seq(10, 33, length.out = 24)
  )
  p <- nm_plot_polar(calm, target = "NO2")
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("nm_plot_wind_rose and nm_plot_pollution_rose render polar frequency charts", {
  set.seed(42)
  n <- 120
  df <- data.frame(
    ws = abs(rnorm(n, mean = 3.5, sd = 1.8)),
    wd = runif(n, 0, 360),
    NO2 = abs(rnorm(n, mean = 30, sd = 12))
  )

  pw <- nm_plot_wind_rose(df, n_sectors = 16L)
  expect_s3_class(pw, "ggplot")
  expect_s3_class(pw$coordinates, "CoordPolar")
  expect_equal(sum(pw$data$share), 100, tolerance = 1e-8)
  expect_no_error(ggplot2::ggplot_build(pw))

  pw_custom <- nm_plot_wind_rose(df, n_sectors = 8L, breaks = c(0, 2, 4, 6))
  expect_equal(nlevels(pw_custom$data$band), 4L)
  expect_no_error(ggplot2::ggplot_build(pw_custom))

  pp <- nm_plot_pollution_rose(df, target = "NO2", n_sectors = 12L)
  expect_s3_class(pp, "ggplot")
  expect_s3_class(pp$coordinates, "CoordPolar")
  expect_equal(sum(pp$data$share), 100, tolerance = 1e-8)
  expect_no_error(ggplot2::ggplot_build(pp))

  expect_error(nm_plot_pollution_rose(df), "target")
  expect_error(nm_plot_wind_rose(data.frame(ws = NA_real_, wd = NA_real_)), "No rows")
})
