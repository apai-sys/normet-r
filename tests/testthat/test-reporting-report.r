# Mirrors normet-py's PR #63 addition to tests/test_report.py: the
# log-scale note in the HTML report.

test_that("nm_generate_html: the log-scale note appears only when the flag is on", {
  # A run whose config carries log_transform = TRUE gets a scale note with
  # the low-value share; a linear run's report is exactly what it was before.
  dates <- seq(as.Date("2024-01-01"), by = "day", length.out = 20)
  observed <- c(seq(0.1, 0.9, length.out = 10), seq(2.0, 80.0, length.out = 10))
  result <- data.frame(date = dates, observed = observed, normalised = observed * 1.1)

  log_run <- nm_make_run(result = result, kind = "normalise", seed = 7,
    config = list(log_transform = TRUE)
  )
  f_log <- file.path(tempdir(), "nm_log_report.html")
  nm_generate_html(log_run, f_log)
  content <- paste(readLines(f_log, warn = FALSE), collapse = "")
  expect_true(grepl("Log-scale fit", content, fixed = TRUE))
  expect_true(grepl("log1p(value)", content, fixed = TRUE))
  expect_true(grepl("50%", content, fixed = TRUE))  # 10 of 20 observations sit below 1

  lin_run <- nm_make_run(result = result, kind = "normalise", seed = 7,
    config = list(backend = "lightgbm")
  )
  f_lin <- file.path(tempdir(), "nm_lin_report.html")
  nm_generate_html(lin_run, f_lin)
  lin <- paste(readLines(f_lin, warn = FALSE), collapse = "")
  expect_false(grepl("Log-scale fit", lin, fixed = TRUE))
  expect_false(grepl("nm-note", lin, fixed = TRUE))

  f_zh <- file.path(tempdir(), "nm_log_zh_report.html")
  nm_generate_html(log_run, f_zh, lang = "zh")
  zh <- paste(readLines(f_zh, warn = FALSE), collapse = "")
  expect_true(grepl("对数尺度拟合", zh, fixed = TRUE))
  unlink(c(f_log, f_lin, f_zh))
})

test_that("HTML and Markdown reports render non-data.frame list and S3 results cleanly", {
  scm_like <- structure(
    list(
      pre_rmse = 0.123,
      synthetic = data.frame(
        date = as.Date(c("2024-01-01", "2024-01-02")),
        observed = c(10.0, 12.0),
        synthetic = c(10.5, 11.5)
      ),
      weights = c(D1 = 0.6, D2 = 0.4),
      empty_df = data.frame()
    ),
    class = "nm_scm_bundle"
  )
  run <- nm_make_run(result = scm_like, kind = "scm", seed = 42)

  f_html <- tempfile(fileext = ".html")
  f_md <- tempfile(fileext = ".md")
  on.exit(unlink(c(f_html, f_md)), add = TRUE)

  nm_generate_html(run, f_html)
  html_txt <- paste(readLines(f_html, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_true(grepl("<dt>pre_rmse</dt><dd>0.123</dd>", html_txt, fixed = TRUE))
  expect_true(grepl("<h3>synthetic</h3>", html_txt, fixed = TRUE))
  expect_true(grepl("<table class=\"nm-tbl\"", html_txt, fixed = TRUE))
  expect_true(grepl("<h3>weights</h3>", html_txt, fixed = TRUE))
  expect_true(grepl("&quot;D1&quot;: 0.6", html_txt, fixed = TRUE))
  expect_true(grepl("<h3>empty_df</h3>", html_txt, fixed = TRUE))

  nm_report_to_markdown(run, f_md)
  md_txt <- paste(readLines(f_md, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_true(grepl("- **pre_rmse**: `0.123`", md_txt, fixed = TRUE))
  expect_true(grepl("### synthetic", md_txt, fixed = TRUE))
  expect_true(grepl("### weights", md_txt, fixed = TRUE))
  expect_true(grepl('"D1": 0.6', md_txt, fixed = TRUE))
  expect_true(grepl("### empty_df", md_txt, fixed = TRUE))
  expect_true(grepl("*(empty)*", md_txt, fixed = TRUE))
})

test_that("HTML and Markdown reports render missing values and metadata as em dash without double-escaping", {
  df <- data.frame(
    flt = c(1.23456, NA_real_),
    nan = c(2.5, NaN),
    chr = c("x", NA_character_),
    dt = as.Date(c("2021-01-01", NA)),
    lgl = c(TRUE, NA),
    stringsAsFactors = FALSE
  )
  run <- nm_make_run(result = df, kind = "normalise", seed = NULL)
  run$metadata$user <- ""

  f_html <- tempfile(fileext = ".html")
  f_md <- tempfile(fileext = ".md")
  on.exit(unlink(c(f_html, f_md)), add = TRUE)

  nm_generate_html(run, f_html)
  html_txt <- paste(readLines(f_html, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_false(grepl("&amp;mdash;", html_txt, fixed = TRUE))
  expect_true(grepl("<td>1.235</td>", html_txt, fixed = TRUE))
  expect_equal(
    lengths(regmatches(html_txt, gregexpr("<td>\u2014</td>", html_txt, fixed = TRUE))),
    5L
  )
  expect_true(grepl("<dt>seed</dt><dd>\u2014</dd>", html_txt, fixed = TRUE))
  expect_true(grepl("<dt>user</dt><dd>\u2014</dd>", html_txt, fixed = TRUE))

  nm_report_to_markdown(run, f_md)
  md_txt <- paste(readLines(f_md, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_true(grepl("- **seed**: `\u2014`", md_txt, fixed = TRUE))
  expect_true(grepl("- **user**: `\u2014`", md_txt, fixed = TRUE))
  expect_true(grepl("| \u2014 |", md_txt, fixed = TRUE))
  expect_false(grepl("| NA |", md_txt, fixed = TRUE))
})

test_that("nm_generate_html embeds valid extra_images in order and warns on unsupported or missing files", {
  skip_if_not_installed("base64enc")

  png_path <- tempfile(fileext = ".png")
  svg_path <- tempfile(fileext = ".svg")
  pdf_path <- tempfile(fileext = ".pdf")
  missing_path <- file.path(tempdir(), "does_not_exist_normet_img.png")
  out_path <- tempfile(fileext = ".html")
  on.exit(unlink(c(png_path, svg_path, pdf_path, out_path)), add = TRUE)

  png_raw <- base64enc::base64decode(paste0(
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAE",
    "hQGAhKmMIQAAAABJRU5ErkJggg=="
  ))
  writeBin(png_raw, png_path)
  writeLines('<svg xmlns="http://www.w3.org/2000/svg"></svg>', svg_path)
  writeBin(charToRaw("%PDF-1.4"), pdf_path)

  run <- nm_make_run(
    result = data.frame(x = 1:3, y = 4:6),
    kind = "custom",
    seed = 1
  )

  warns <- character(0)
  withCallingHandlers(
    nm_generate_html(
      run,
      out_path,
      extra_images = c(png_path, pdf_path, missing_path, svg_path)
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_equal(length(warns), 2L)
  expect_true(any(grepl(basename(pdf_path), warns, fixed = TRUE)))
  expect_true(any(grepl("not found", warns, fixed = TRUE)))

  html_txt <- paste(readLines(out_path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_true(grepl("data:image/png;base64,", html_txt, fixed = TRUE))
  expect_true(grepl("data:image/svg+xml;base64,", html_txt, fixed = TRUE))
  expect_false(grepl("data:application/pdf", html_txt, fixed = TRUE))

  pos_png <- regexpr(basename(png_path), html_txt, fixed = TRUE)[1]
  pos_svg <- regexpr(basename(svg_path), html_txt, fixed = TRUE)[1]
  expect_gt(pos_png, 0L)
  expect_gt(pos_svg, pos_png)
})
