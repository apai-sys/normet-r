# normet for an AI agent: the readings, the tools, the jobs and the MCP server.

agent_in <- function() {
  home <- tempfile("normet-mcp-")
  .nm_agent(home, roots = c(home, tempdir()))
}

test_that("numbers and tables are written as normet-py writes them", {
  expect_equal(.nm_num(3160000), "3.160e+06")
  expect_equal(.nm_num(104000), "1.04e+05")
  expect_equal(.nm_num(0.002885), "0.002885")
  expect_equal(.nm_num(0.0001801), "1.801e-04")
  expect_equal(.nm_num(NA), "—")
  expect_equal(.nm_num(0), "0")
  tab <- .nm_text_table(c("set", "R²"), list(list("testing", 0.5), list("all", NA)))
  expect_equal(strsplit(tab, "\n")[[1]], c("set      R²", "-------  ---", "testing  0.5", "all      —"))
})

test_that("a table's reading says its span, its step and each column's role", {
  a <- agent_in()
  said <- .nm_agent_inspect_data(a, example = "my1", target = "NO2")
  expect_match(said, "my1.csv: 5,793 rows × 11 columns.", fixed = TRUE)
  expect_match(said, "Usual step 1h; 5,793 of 5,856 timestamps at that step present (63 missing).", fixed = TRUE)
  expect_match(said, "NO2         pollutant (target)", fixed = TRUE)
  expect_match(said, "ws          met                 0 (0.0%)  0.1032     4.001      14.23      0.002885",
               fixed = TRUE)
  panel <- .nm_agent_inspect_data(a, example = "scm")
  expect_match(panel, "A panel: 104 units in column 'code'", fixed = TRUE)
})

test_that("files outside the folders allowed are refused", {
  a <- agent_in()
  expect_error(.nm_agent_path(a, "/definitely/not/allowed.csv"), "outside the folders normet may use")
  expect_error(.nm_agent_inspect_data(a), "give one of data=")
  expect_error(nm_agent_tool("normet_inspect_data", list(example = "nope"), home = a$store$home),
               "no example 'nope'")
})

test_that("a job's script is the R it runs", {
  a <- agent_in()
  # Queued behind one that is running, so this one does not start.
  blocker <- .nm_job_submit(a$store, "cv", "Sys.sleep(60)")
  on.exit(.nm_job_cancel(a$store, blocker$id), add = TRUE)
  said <- .nm_agent_start_do_all(a, "NO2", c("ws", "wd"), example = "my1", n_samples = 5)
  id <- sub("^Started job (\\S+) .*", "\\1", strsplit(said, "\n")[[1]][1])
  expect_match(said, "queued, 1 ahead of it", fixed = TRUE)
  script <- readLines(file.path(a$store$root, id, "job.R"))
  expect_true("library(normet)" %in% script)
  expect_true(any(grepl('covariates = c("ws", "wd", "date_unix", "day_julian", "weekday", "hour")',
                        script, fixed = TRUE)))
  expect_true(any(grepl('resample_vars = c("ws", "wd")', script, fixed = TRUE)))
  expect_silent(parse(text = script))
  # Cancelled while it waits: it never starts.
  expect_match(.nm_agent_cancel_job(a, id), ": cancelled.", fixed = TRUE)
  expect_equal(.nm_job_state(a$store, id), "cancelled")
})

test_that("a running job is stopped, and the next starts", {
  a <- agent_in()
  first <- .nm_job_submit(a$store, "cv", "Sys.sleep(60)")
  second <- .nm_job_submit(a$store, "cv", "writeLines('ran', 'out.txt')")
  deadline <- Sys.time() + 30
  while (is.null(.nm_read_json(file.path(first$folder, "started.json"))) && Sys.time() < deadline) {
    Sys.sleep(0.2)
  }
  expect_equal(.nm_job_state(a$store, first$id), "running")
  expect_equal(.nm_job_cancel(a$store, first$id)$state, "cancelled")
  done <- .nm_job_wait(a$store, second$id, timeout = 60)
  expect_equal(done$state, "done")
  expect_equal(readLines(file.path(second$folder, "out.txt")), "ran")
})

test_that("a do-all job runs, and its status reads the model and the series", {
  skip_if_not_installed("lightgbm")
  a <- agent_in()
  data <- file.path(a$store$home, "my1_short.csv")
  dir.create(dirname(data), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(my1[1:1500, ], data)
  said <- .nm_agent_start_do_all(a, "NO2", c("ws", "wd", "temp"), data = data, n_samples = 3)
  id <- sub("^Started job (\\S+) .*", "\\1", strsplit(said, "\n")[[1]][1])
  job <- .nm_job_wait(a$store, id, timeout = 600)
  status <- .nm_agent_job_status(a, id)
  expect_equal(job$state, "done", info = status)
  expect_match(status, "Model fit (nm_modStats; 'testing' is the rows held out of training):", fixed = TRUE)
  expect_match(status, "Means by month:", fixed = TRUE)
  run <- file.path(job$folder, "run.rds")
  fig <- .nm_agent_figure(a, run, "importance")
  expect_identical(fig$png[1:4], as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  expect_match(.nm_agent_figure(a, file.path(job$folder, "normalised.csv"), "normalised")$caption, "daily means")
  expect_match(.nm_agent_write_report(a, run), "^Wrote .*run_report.html")
  # The run's metadata as JSON beside it (normet_version a version, written as text).
  meta <- jsonlite::fromJSON(file.path(job$folder, "run.meta.json"))
  expect_equal(meta$normet_version, as.character(utils::packageVersion("normet")))
  expect_match(.nm_agent_list_jobs(a), id, fixed = TRUE)
})

test_that("the trend tools read a result table, with py's defaults and refusals", {
  a <- agent_in()
  df <- read.csv(test_path("nm_trend_demo.csv"))
  df$date <- as.POSIXct(df$date, tz = "UTC")
  names(df)[2] <- "observed"
  tab <- file.path(a$store$home, "tab.csv")
  dir.create(dirname(tab), recursive = TRUE, showWarnings = FALSE)
  write.csv(df, tab, row.names = FALSE)
  out <- .nm_mcp_call(a, "normet_trend", list(path = tab, n_bootstrap = 50))
  expect_match(out$text, "Trend test on observed (nm_trend):", fixed = TRUE)
  expect_match(out$text, "Mann-Kendall S", fixed = TRUE)

  # breaks: 'long-term' is the default, computed natively from the decomposition's
  # date_unix + emi_base, so the table goes to the test as it is.
  set.seed(11)
  dec <- df
  dec$date_unix <- as.numeric(dec$date)
  dec$emi_base <- rnorm(nrow(dec))
  dtab <- file.path(a$store$home, "decomp.csv")
  write.csv(dec, dtab, row.names = FALSE)
  out2 <- .nm_mcp_call(a, "normet_trend_breaks", list(path = dtab, n_bootstrap = 50))
  expect_match(out2$text, "Segmented trend test on long-term (nm_trend_breaks):", fixed = TRUE)

  # The refusals, in py's wording.
  expect_error(.nm_mcp_call(a, "normet_trend", list(path = dtab, column = "nope")),
               "has no 'nope' column")
  raw <- dec[, c("date", "observed")]
  names(raw)[2] <- "value"
  rtab <- file.path(a$store$home, "raw.csv")
  write.csv(raw, rtab, row.names = FALSE)
  expect_error(.nm_mcp_call(a, "normet_trend", list(path = rtab)),
               "no trendable column")
  expect_error(.nm_mcp_call(a, "normet_trend_breaks", list(path = rtab, column = "emission")),
               "has no 'emi_total' column")
})

test_that("the SCM diagnostics tools read a result table, and refuse without a cutoff", {
  a <- agent_in()
  # A small synthetic-control result table: date, observed, synthetic, effect.
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 60)
  set.seed(3)
  syn <- data.frame(
    date = dates,
    observed = sin(seq_len(60) / 7) + rnorm(60, sd = 0.05),
    synthetic = sin(seq_len(60) / 7),
    stringsAsFactors = FALSE
  )
  syn$effect <- syn$observed - syn$synthetic
  tab <- file.path(a$store$home, "scm.csv")
  dir.create(dirname(tab), recursive = TRUE, showWarnings = FALSE)
  write.csv(syn, tab, row.names = FALSE)

  out <- .nm_mcp_call(a, "normet_scm_diagnostics", list(path = tab, cutoff = "2023-03-01"))
  expect_match(out$text, "Synthetic control, cutoff 2023-03-01 (nm_scm_diagnostics):", fixed = TRUE)
  expect_match(out$text, "ATT (mean effect after the cutoff)", fixed = TRUE)

  out2 <- .nm_mcp_call(a, "normet_pre_trend_test", list(path = tab, cutoff = "2023-03-01"))
  expect_match(out2$text, "Pre-trend test, cutoff 2023-03-01 (nm_pre_trend_test):", fixed = TRUE)
  expect_match(out2$text, "RMSPE drift", fixed = TRUE)

  out3 <- .nm_mcp_call(a, "normet_conformal_interval",
                       list(path = tab, cutoff = "2023-03-01", n_perm = 100))
  expect_match(out3$text, "Conformal effect interval, cutoff 2023-03-01", fixed = TRUE)
  expect_match(out3$text, "p-value (two-sided)", fixed = TRUE)

  # The refusals: the readings are against the cutoff the SCM was run with.
  expect_error(.nm_mcp_call(a, "normet_scm_diagnostics", list(path = tab)), "give cutoff=")
  expect_error(.nm_mcp_call(a, "normet_pre_trend_test", list(path = tab)), "give cutoff=")
  expect_error(.nm_mcp_call(a, "normet_conformal_interval", list(path = tab)), "give cutoff=")
})

test_that("the effect-bands tools read a placebo result", {
  a <- agent_in()
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 60)
  set.seed(5)
  eff <- sin(seq_len(60) / 7) + rnorm(60, sd = 0.05)
  treated <- data.frame(date = dates, effect = eff, stringsAsFactors = FALSE)
  placebos <- lapply(1:5, function(i) {
    data.frame(date = dates, effect = eff + rnorm(60, sd = 0.1), unit = paste0("D", i),
               stringsAsFactors = FALSE)
  })
  rds <- file.path(a$store$home, "placebo_space.rds")
  dir.create(dirname(rds), recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(treated = treated, placebos = placebos, p_value = 0.2, ref_band = NULL), rds)

  out <- .nm_mcp_call(a, "normet_effect_bands_space", list(path = rds))
  expect_match(out$text, "Effect bands from the donor placebos (nm_effect_bands_space, quantile, level 0.95):", fixed = TRUE)
  expect_match(out$text, "points outside the band", fixed = TRUE)

  # The time variant aligns to event time: its placebos are named by the fake cutoff.
  plc_time <- lapply(1:5, function(i) {
    data.frame(date = dates[1:20], effect = eff[1:20] + rnorm(20, sd = 0.1),
               stringsAsFactors = FALSE)
  })
  names(plc_time) <- paste0("2023-0", 1:5, "-15")
  saveRDS(list(treated = treated, placebos = plc_time, p_value = 0.2,
               ref_band_event_time = NULL, placebo_stats = numeric()),
          file.path(a$store$home, "placebo_time.rds"))
  out2 <- .nm_mcp_call(a, "normet_effect_bands_time", list(path = file.path(a$store$home, "placebo_time.rds")))
  expect_match(out2$text, "by event time (nm_effect_bands_time, quantile, level 0.95):", fixed = TRUE)
})

test_that("the new SCM and multisite tools write the R their jobs run", {
  a <- agent_in()
  # Queued behind one that is running, so none of these starts.
  blocker <- .nm_job_submit(a$store, "cv", "Sys.sleep(60)")
  on.exit(.nm_job_cancel(a$store, blocker$id), add = TRUE)

  start_and_check <- function(name, args, marker) {
    said <- .nm_mcp_call(a, name, args)
    id <- sub("^Started job (\\S+) .*", "\\1", strsplit(said$text, "\n")[[1]][1])
    script <- readLines(file.path(a$store$root, id, "job.R"))
    expect_true(any(grepl(marker, script, fixed = TRUE)))
    expect_silent(parse(text = script))
    expect_match(.nm_agent_cancel_job(a, id), ": cancelled.", fixed = TRUE)
    invisible(NULL)
  }

  start_and_check("normet_start_scm_all", list(
    cutoff = "2019-04-01", example = "scm", unit_col = "code", outcome_col = "NO2_dw"
  ), "nm_scm_all(df")

  start_and_check("normet_start_scm_staggered", list(
    treated_units = c("MY1", "ABD"), cutoff_dates = c("2019-04-01", "2020-04-01"),
    example = "scm", unit_col = "code", outcome_col = "NO2_dw"
  ), "nm_run_scm_staggered(df")

  start_and_check("normet_start_placebo_space", list(
    treated = "MY1", cutoff = "2019-04-01", example = "scm", unit_col = "code", outcome_col = "NO2_dw"
  ), "nm_placebo_in_space(df")

  start_and_check("normet_start_placebo_time", list(
    treated = "MY1", cutoff = "2019-04-01", example = "scm", unit_col = "code", outcome_col = "NO2_dw"
  ), "nm_placebo_in_time(df")

  start_and_check("normet_start_uncertainty_bands", list(
    treated = "MY1", cutoff = "2019-04-01", example = "scm", unit_col = "code", outcome_col = "NO2_dw",
    method = "bootstrap", b = 50
  ), "nm_uncertainty_bands(df")

  start_and_check("normet_start_loo_stability", list(
    treated = "MY1", cutoff = "2019-04-01", example = "scm", unit_col = "code", outcome_col = "NO2_dw"
  ), "nm_loo_weight_stability(df")

  start_and_check("normet_start_do_all_multisite", list(
    site_col = "site", target = "NO2", covariates = c("ws", "wd"), example = "my1"
  ), "nm_do_all_multisite(df")

  start_and_check("normet_start_decompose_multisite", list(
    site_col = "site", target = "NO2", covariates = c("ws", "wd"), example = "my1"
  ), "nm_decompose_multisite(df")

  start_and_check("normet_start_decompose_uncertainty", list(
    target = "NO2", covariates = c("ws", "wd"), example = "my1", n_models = 2, n_samples = 3
  ), "nm_decompose_uncertainty(df")
})

test_that("the server speaks MCP over stdio", {
  home <- tempfile("normet-mcp-")
  msgs <- c(
    '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"t","version":"0"}}}',
    '{"jsonrpc":"2.0","method":"notifications/initialized"}',
    '{"jsonrpc":"2.0","id":2,"method":"tools/list"}',
    '{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"normet_inspect_data","arguments":{"example":"my1","target":"NO2"}}}',
    '{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"normet_inspect_data","arguments":{"example":"nope"}}}',
    '{"jsonrpc":"2.0","id":5,"method":"prompts/get","params":{"name":"deweather_workflow","arguments":{"data":"my1"}}}',
    '{"jsonrpc":"2.0","id":6,"method":"no/such"}',
    'not json'
  )
  input <- tempfile(fileext = ".jsonl")
  writeLines(msgs, input)
  out <- textConnection("said", "w", local = TRUE)
  nm_mcp_server(home = home, roots = home, input = file(input), output = out)
  close(out)
  replies <- lapply(said, jsonlite::fromJSON, simplifyVector = FALSE)
  expect_length(replies, 7)  # the notification is not answered
  expect_equal(replies[[1]]$result$protocolVersion, "2025-06-18")
  expect_equal(replies[[1]]$result$serverInfo$name, "normet")
  names <- vapply(replies[[2]]$result$tools, `[[`, "", "name")
  expect_setequal(names, c(
    "normet_list_examples", "normet_inspect_data", "normet_start_do_all", "normet_start_decompose",
    "normet_start_scm", "normet_start_scm_all", "normet_start_scm_staggered",
    "normet_start_placebo_space", "normet_start_placebo_time", "normet_start_uncertainty_bands",
    "normet_start_loo_stability", "normet_start_do_all_multisite", "normet_start_decompose_multisite",
    "normet_start_decompose_uncertainty", "normet_scm_diagnostics", "normet_conformal_interval",
    "normet_pre_trend_test", "normet_effect_bands_space", "normet_effect_bands_time",
    "normet_start_cv", "normet_job_status", "normet_cancel_job",
    "normet_list_jobs", "normet_read_run", "normet_read_result", "normet_trend",
    "normet_trend_breaks", "normet_figure", "normet_write_report",
    "normet_start_normalise_ox", "normet_start_normalise_regime",
    "normet_start_shapley_interactions", "normet_make_benchmark",
    "normet_make_met_features", "normet_invert_multisite", "normet_start_events",
    "normet_start_normalise_path", "normet_start_normalise_tracer",
    "normet_start_simex_deweather", "normet_audit_mediation", "normet_audit_eiv",
    "normet_calibrate_met", "normet_fuse_blh", "normet_start_world_model"
  ))
  status <- replies[[2]]$result$tools[[which(names == "normet_job_status")]]$inputSchema
  expect_equal(status$required, list("job_id"))
  expect_false(replies[[3]]$result$isError)
  expect_match(replies[[3]]$result$content[[1]]$text, "5,793 rows", fixed = TRUE)
  expect_true(replies[[4]]$result$isError)
  expect_match(replies[[5]]$result$messages[[1]]$content$text, "De-weathering my1 with normet", fixed = TRUE)
  expect_equal(replies[[6]]$error$code, -32601)
  expect_equal(replies[[7]]$error$code, -32700)
})

test_that("advisory running.lock prevents PID reuse, hides lock files, and tracks live child", {
  skip_if_not_installed("filelock")
  a <- agent_in()
  store <- a$store

  # (1) Synthetic dead job whose recorded PID was reused by this live R process,
  # with an unlocked running.lock: must be reported as failed, hidden from files,
  # and cancelled without signalling Sys.getpid().
  dead_id <- "20200101-000000.000001-dead"
  dead_dir <- file.path(store$root, dead_id)
  dir.create(dead_dir, recursive = TRUE)
  .nm_write_json(file.path(dead_dir, "job.json"), list(
    id = dead_id, kind = "cv", label = "stale", script = "job.R",
    command = "Rscript job.R", folder = dead_dir, submitted = as.numeric(Sys.time()) - 3600
  ))
  .nm_write_json(file.path(dead_dir, "started.json"), list(
    pid = Sys.getpid(), started = as.numeric(Sys.time()) - 3500
  ))
  file.create(file.path(dead_dir, "running.lock"))
  # A stale lock is old by definition: backdate it, so the reader does not
  # mistake it for a runner still between creating the file and locking it.
  Sys.setFileTime(file.path(dead_dir, "running.lock"), Sys.time() - 3600)
  file.create(file.path(dead_dir, "running.lock.part"))
  writeLines("artifact", file.path(dead_dir, "out.csv"))

  expect_equal(.nm_job_state(store, dead_id), "failed")
  st_dead <- .nm_job_status(store, dead_id)
  expect_false(any(basename(st_dead$files) %in% c("running.lock", "running.lock.part")))
  expect_true("out.csv" %in% basename(st_dead$files))

  cancelled <- .nm_job_cancel(store, dead_id)
  expect_equal(cancelled$state, "cancelled")

  # Prune dry-run and actual removal of cancelled job.
  pr_dry <- .nm_job_prune(store, dry_run = TRUE)
  expect_true(dead_id %in% pr_dry$removed)
  expect_true(dir.exists(dead_dir))
  pr_real <- .nm_job_prune(store, dry_run = FALSE)
  expect_true(dead_id %in% pr_real$removed)
  expect_false(dir.exists(dead_dir))

  # (2) Live child holding running.lock -> running until SIGKILLed -> failed.
  live <- .nm_job_submit(store, "cv", "Sys.sleep(60)")
  deadline <- Sys.time() + 120  # a loaded CI runner starts the child slowly
  while (!file.exists(file.path(live$folder, "running.lock")) && Sys.time() < deadline) {
    Sys.sleep(0.1)
  }
  expect_true(file.exists(file.path(live$folder, "running.lock")))
  expect_equal(.nm_job_state(store, live$id), "running")
  st_live <- .nm_job_status(store, live$id)
  expect_false(any(basename(st_live$files) %in% c("running.lock", "running.lock.part")))

  started_live <- .nm_read_json(file.path(live$folder, "started.json"))
  .nm_kill(started_live$pid, tools::SIGKILL)
  deadline2 <- Sys.time() + 10
  while (.nm_job_state(store, live$id) == "running" && Sys.time() < deadline2) {
    Sys.sleep(0.1)
  }
  expect_equal(.nm_job_state(store, live$id), "failed")
  if (.Platform$OS.type == "windows") {
    # Rscript -e leaves its temporary script behind when SIGKILLed; clear the
    # droppings so R CMD check's detritus scan stays clean.
    unlink(Sys.glob(file.path(Sys.getenv("TMPDIR", tempdir()), "Rscript[0-9a-f]*")))
  }
})

test_that("0-row CSV and all-NA date tables are read without warnings", {
  a <- agent_in()
  empty_csv <- file.path(a$store$home, "empty.csv")
  dir.create(dirname(empty_csv), recursive = TRUE, showWarnings = FALSE)
  writeLines("date,NO2,ws", empty_csv)
  said_empty <- expect_no_warning(.nm_agent_inspect_data(a, data = empty_csv, target = "NO2"))
  expect_match(said_empty, "0 rows", fixed = TRUE)
  expect_match(said_empty, "No rows to type or summarise", fixed = TRUE)

  na_df <- data.frame(
    date = c("not-a-date", "also-bad", ""),
    NO2 = c(10, 20, 30),
    ws = c(1.5, 2.5, 3.5),
    stringsAsFactors = FALSE
  )
  said_na <- expect_no_warning(.nm_data_reading(na_df, target = "NO2", name = "bad_dates.csv"))
  expect_match(said_na, "Dates unavailable; 3 unreadable.", fixed = TRUE)

  na_posix <- data.frame(
    date = as.POSIXct(c(NA, NA, NA), tz = "UTC"),
    NO2 = c(10, 20, 30),
    ws = c(1.5, 2.5, 3.5),
    stringsAsFactors = FALSE
  )
  said_posix <- expect_no_warning(.nm_data_reading(na_posix, target = "NO2", name = "na_dates.csv"))
  expect_match(said_posix, "Dates unavailable; 3 unreadable.", fixed = TRUE)
})

test_that("column role classification uses shared nm_is_met and nm_is_pollutant", {
  expect_equal(.nm_role("temp_era5"), "met")
  expect_equal(.nm_role("NO2_dw"), "pollutant")
  expect_equal(.nm_role("temperature_2m"), "met")
  expect_equal(.nm_role("cloud_cover"), "met")
  expect_equal(.nm_role("custom_flag"), "other")
})

test_that("every MCP tool schema matches its function formals, unknown args error, and toolset works", {
  tools_all <- .nm_mcp_tools(toolset = "all")
  expect_equal(length(tools_all), 44L)
  for (t in tools_all) {
    prop_names <- names(t$schema$properties) %||% character()
    formal_names <- setdiff(names(formals(t$fn)), "agent")
    expect_setequal(prop_names, formal_names)
    req <- as.character(unclass(t$schema$required))
    expect_true(all(req %in% prop_names), info = sprintf("tool %s required subset", t$name))
  }

  tools_core <- .nm_mcp_tools(toolset = "core")
  expect_equal(length(tools_core), 14L)
  expect_setequal(vapply(tools_core, `[[`, "", "name"), .NM_MCP_CORE_TOOLS)
  expect_error(.nm_mcp_tools(toolset = "bogus"), "unknown toolset")

  a <- agent_in()
  expect_error(
    .nm_mcp_call(a, "normet_inspect_data", list(example = "my1", nonexistent_arg = 123)),
    "unknown argument"
  )

  # Server with toolset = "core" exposes only the 14 core tools.
  home <- tempfile("normet-mcp-core-")
  input <- tempfile(fileext = ".jsonl")
  writeLines('{"jsonrpc":"2.0","id":1,"method":"tools/list"}', input)
  out <- textConnection("said_core", "w", local = TRUE)
  nm_mcp_server(home = home, roots = home, input = file(input), output = out, toolset = "core")
  close(out)
  reply <- jsonlite::fromJSON(said_core, simplifyVector = FALSE)
  core_names <- vapply(reply$result$tools, `[[`, "", "name")
  expect_setequal(core_names, .NM_MCP_CORE_TOOLS)
})

test_that("normet_trend accepts seasonal = 'auto'", {
  a <- agent_in()
  df <- read.csv(test_path("nm_trend_demo.csv"))
  df$date <- as.POSIXct(df$date, tz = "UTC")
  names(df)[2] <- "observed"
  tab <- file.path(a$store$home, "trend_auto.csv")
  dir.create(dirname(tab), recursive = TRUE, showWarnings = FALSE)
  write.csv(df, tab, row.names = FALSE)

  out <- .nm_mcp_call(a, "normet_trend", list(path = tab, seasonal = "auto", n_bootstrap = 50))
  expect_match(out$text, "Trend test on observed (nm_trend):", fixed = TRUE)
  expect_match(out$text, "Mann-Kendall S", fixed = TRUE)
})

test_that("normet_read_result reads placebo_space.rds cleanly without CSV parsing", {
  a <- agent_in()
  dates <- seq(as.Date("2023-01-01"), by = "day", length.out = 40)
  set.seed(17)
  eff <- rnorm(40, sd = 0.2)
  treated <- data.frame(date = dates, effect = eff, stringsAsFactors = FALSE)
  placebos <- lapply(1:3, function(i) {
    data.frame(date = dates, effect = rnorm(40, sd = 0.2), unit = paste0("D", i),
               stringsAsFactors = FALSE)
  })
  rds <- file.path(a$store$home, "placebo_space.rds")
  dir.create(dirname(rds), recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(treated = treated, placebos = placebos, p_value = 0.25), rds)

  out <- .nm_mcp_call(a, "normet_read_result",
                      list(path = rds, kind = "placebo_space", cutoff = "2023-01-25"))
  expect_match(out$text, "p-value", fixed = TRUE)
  expect_match(out$text, "3 donor placebos ran", fixed = TRUE)
})

test_that("new synchronous MCP tools run and produce readings", {
  a <- agent_in()
  dir.create(a$store$home, recursive = TRUE, showWarnings = FALSE)

  # 1. normet_make_benchmark
  bench_dir <- file.path(a$store$home, "bench_out")
  out_bench <- .nm_mcp_call(a, "normet_make_benchmark",
                            list(family = "F1_additive", n_days = 15, seed = 7, out_dir = bench_dir))
  expect_match(out_bench$text, "Synthetic benchmark:", fixed = TRUE)
  expect_true(file.exists(file.path(bench_dir, "benchmark.csv")))
  expect_true(file.exists(file.path(bench_dir, "metadata.json")))

  # 2. normet_make_met_features
  met_csv <- file.path(a$store$home, "met_in.csv")
  met_out <- file.path(a$store$home, "met_enriched.csv")
  set.seed(42)
  n <- 240L
  dates <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"), by = "hour", length.out = n)
  hr <- as.numeric(format(dates, "%H"))
  t2m <- 12 + 6 * sin(2 * pi * (hr - 8) / 24) + rnorm(n, sd = 1.5)
  ws <- pmax(0.5, 3 + 1.5 * sin(2 * pi * hr / 24) + rnorm(n, sd = 0.6))
  wd <- (seq_len(n) * 15) %% 360
  blh_true <- pmax(80, 450 + 350 * sin(2 * pi * (hr - 8) / 24) + 50 * ws + rnorm(n, sd = 30))
  blh <- pmax(50, blh_true * exp(rnorm(n, sd = 0.15)))
  rh <- pmin(98, pmax(20, 70 - 15 * sin(2 * pi * (hr - 8) / 24) + rnorm(n, sd = 5)))
  no2 <- pmax(1, 35 + 1.8 * pmax(0, 15 - t2m) - 0.02 * blh_true - 2 * ws + rnorm(n, sd = 2))
  df_syn <- data.frame(
    date = dates, NO2 = no2, observed = no2,
    normalised = no2 + 0.01 * blh + rnorm(n, sd = 1),
    t2m = t2m, ws = ws, wd = wd, blh = blh, blh_sonde = blh_true, rh = rh,
    stringsAsFactors = FALSE
  )
  data.table::fwrite(df_syn, met_csv)

  out_feat <- .nm_mcp_call(a, "normet_make_met_features", list(
    input_path = met_csv, include_memory = TRUE, include_stability = TRUE, out_path = met_out
  ))
  expect_match(out_feat$text, "Meteorological physics features:", fixed = TRUE)
  expect_match(out_feat$text, "ventilation_coef", fixed = TRUE)
  expect_true(file.exists(met_out))

  # 3. normet_audit_mediation
  out_med <- .nm_mcp_call(a, "normet_audit_mediation", list(
    target = "NO2", data = met_csv, temp_col = "t2m", dispersion_vars = c("ws", "blh")
  ))
  expect_match(out_med$text, "Thermal mediation audit (nm_audit_thermal_mediation):", fixed = TRUE)
  expect_match(out_med$text, "over-adjustment risk", fixed = TRUE)

  # 4. normet_audit_eiv
  out_eiv <- .nm_mcp_call(a, "normet_audit_eiv", list(path = met_csv))
  expect_match(out_eiv$text, "Diurnal BLH EIV audit (nm_audit_diurnal_eiv):", fixed = TRUE)
  expect_match(out_eiv$text, "severity", fixed = TRUE)

  # 5. normet_calibrate_met
  cal_out <- file.path(a$store$home, "blh_cal.csv")
  out_cal <- .nm_mcp_call(a, "normet_calibrate_met", list(
    input_path = met_csv, met_col = "blh", reference_col = "blh_sonde",
    conditioning_cols = c("ws", "t2m"), out_path = cal_out
  ))
  expect_match(out_cal$text, "Meteorological regression calibration (nm_calibrate_met_errors):", fixed = TRUE)
  expect_true(file.exists(cal_out))

  # 6. normet_fuse_blh
  fuse_out <- file.path(a$store$home, "blh_fused.csv")
  out_fuse <- .nm_mcp_call(a, "normet_fuse_blh", list(
    input_path = met_csv, blh_col = "blh", ws_col = "ws", temp_col = "t2m", out_path = fuse_out
  ))
  expect_match(out_fuse$text, "Latent multi-proxy BLH fusion (nm_fuse_latent_blh):", fixed = TRUE)
  expect_true(file.exists(fuse_out))

  # 7. normet_invert_multisite
  fp_dates <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"), by = "day", length.out = 30)
  set.seed(99)
  fp_a <- data.frame(date = fp_dates, north = runif(30, 0, 2), south = runif(30, 0, 2))
  fp_b <- data.frame(date = fp_dates, north = runif(30, 0, 2), south = runif(30, 0, 2))
  ser_df <- rbind(
    data.frame(date = fp_dates, site = "S1", value = 5 + 3 * fp_a$north + 1.5 * fp_a$south + rnorm(30, sd = 0.2)),
    data.frame(date = fp_dates, site = "S2", value = 4 + 3 * fp_b$north + 1.5 * fp_b$south + rnorm(30, sd = 0.2))
  )
  fp_a_csv <- file.path(a$store$home, "fp_s1.csv")
  fp_b_csv <- file.path(a$store$home, "fp_s2.csv")
  ser_csv <- file.path(a$store$home, "inv_series.csv")
  inv_dir <- file.path(a$store$home, "inv_out")
  data.table::fwrite(fp_a, fp_a_csv)
  data.table::fwrite(fp_b, fp_b_csv)
  data.table::fwrite(ser_df, ser_csv)
  out_inv <- .nm_mcp_call(a, "normet_invert_multisite", list(
    footprints = list(S1 = fp_a_csv, S2 = fp_b_csv),
    series = ser_csv, unit_col = "site", value_col = "value",
    n_bootstrap = 20, seed = 7, out_dir = inv_dir
  ))
  expect_match(out_inv$text, "Multi-site footprint inversion (nm_invert_multisite_footprints):", fixed = TRUE)
  expect_true(file.exists(file.path(inv_dir, "summary.json")))
  out_inv_read <- .nm_mcp_call(a, "normet_read_result", list(
    path = file.path(inv_dir, "summary.json"), kind = "invert_multisite"
  ))
  expect_match(out_inv_read$text, "Multi-site footprint inversion", fixed = TRUE)
})

test_that("new async normet_start_* tools and expanded do_all/scm flags generate valid job.R", {
  a <- agent_in()
  blocker <- .nm_job_submit(a$store, "cv", "Sys.sleep(60)")
  on.exit(.nm_job_cancel(a$store, blocker$id), add = TRUE)

  start_and_check <- function(name, args, markers) {
    said <- .nm_mcp_call(a, name, args)
    id <- sub("^Started job (\\S+) .*", "\\1", strsplit(said$text, "\n")[[1]][1])
    script <- readLines(file.path(a$store$root, id, "job.R"))
    for (mk in markers) {
      expect_true(any(grepl(mk, script, fixed = TRUE)),
                  info = sprintf("%s missing marker: %s", name, mk))
    }
    expect_silent(parse(text = script))
    expect_match(.nm_agent_cancel_job(a, id), ": cancelled.", fixed = TRUE)
    invisible(NULL)
  }

  # Expanded normet_start_do_all flags
  start_and_check("normet_start_do_all", list(
    target = "NO2", covariates = c("ws", "wd"), example = "my1",
    normalise_method = "dml", method = "fast", n_strata = 80,
    control_variates = TRUE, block_mode = "markov", block_hours = 24,
    dml_cutoff_days = 60, log_transform = TRUE, paired = TRUE, n_cores = 2
  ), c("normalise_method = \"dml\"", "method = \"fast\"", "control_variates = TRUE",
       "block_mode = \"markov\"", "block_hours = 24"))

  # Expanded normet_start_scm backends
  start_and_check("normet_start_scm", list(
    treated = "MY1", cutoff = "2019-04-01", example = "scm",
    unit_col = "code", outcome_col = "NO2_dw", backend = "sdid"
  ), c("nm_run_scm(df", "scm_backend = \"sdid\""))

  start_and_check("normet_start_scm", list(
    treated = "MY1", cutoff = "2019-04-01", example = "scm",
    unit_col = "code", outcome_col = "NO2_dw", backend = "jepa",
    covariates = c("ws", "temp")
  ), c("scm_backend = \"jepa\"", "met_cols = c(\"ws\", \"temp\")"))

  start_and_check("normet_start_normalise_ox", list(
    o3_col = "O3", no2_col = "NO2", covariates = c("ws", "wd"), example = "my1"
  ), c("nm_normalise_ox_invariant(df", "ox_species.csv"))

  start_and_check("normet_start_normalise_regime", list(
    target = "O3", precursors = c("NO2", "NO"), covariates = c("ws", "wd"), example = "my1"
  ), c("nm_normalise_regime_conditioned(df", "regime_normalised.csv"))

  start_and_check("normet_start_shapley_interactions", list(
    target = "NO2", covariates = c("ws", "wd", "temp"), example = "my1",
    groups = list(wind = c("ws", "wd"), thermal = c("temp"))
  ), c("nm_shapley_interactions(df", "interactions.csv", "wind = c(\"ws\", \"wd\")"))

  start_and_check("normet_start_events", list(
    value_col = "NO2", method = "iqr", example = "my1", k = 3, min_length = 2
  ), c("nm_detect_events(df", "events.csv"))

  start_and_check("normet_start_normalise_path", list(
    target = "NO2", dispersion_vars = c("ws", "wd"), thermal_vars = c("temp"),
    example = "my1", decouple_direct_thermal = TRUE, heating_base_c = 16
  ), c("nm_normalise_path_conditional(df", "decouple_direct_thermal = TRUE", "path_normalised.csv"))

  start_and_check("normet_start_normalise_tracer", list(
    target = "NO2", tracer_col = "CO", example = "my1", reference_excess = "median"
  ), c("nm_normalise_tracer_ratio(df", "tracer_normalised.csv"))

  start_and_check("normet_start_simex_deweather", list(
    target = "NO2", covariates = c("ws", "blh"),
    noise_sd = list(blh = 0.25), example = "my1", error_autocorr = 0.5
  ), c("nm_simex_deweather(df", "simex_normalised.csv", "blh = 0.25"))

  start_and_check("normet_start_world_model", list(
    targets = c("NO2", "O3"), met_vars = c("ws", "temp"),
    example = "my1", background = "quantile", paired = TRUE
  ), c("nm_world_model_config(", "nm_fit_world_model(df", "nm_wm_normalise(wm, df", "world_model.csv"))
})
