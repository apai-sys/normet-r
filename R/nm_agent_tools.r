# The tools an assistant drives normet with
#
# Ported from Python normet agent/tools.py. Each returns text -- normet's own
# readings (nm_agent_readings.r) -- or, for a figure, its caption and a PNG. A
# job's tool writes an R script and starts it (nm_agent_jobs.r), returning at
# once; its status is asked for after, and once it has ended its status carries
# the readings of what it wrote. nm_mcp_server() serves them over MCP; the R GUI's
# Assistant calls them through nm_agent_tool().
#
# Files are read and written only under the folders allowed: $NORMET_MCP_ROOTS
# (folders separated as PATH separates them), the user's home folder where it is
# not set, and the jobs' own folder.

NULL

#' The examples normet ships, by the name a tool takes them by: the data set and
#' what it is.
#' @noRd
.NM_AGENT_EXAMPLES <- list(
  my1 = c("my1", paste0(
    "Hourly NO2 and meteorology at London Marylebone Road (MY1), Jan\u2013Aug 2020: ",
    "a single site, for do-all, decompose and cv (target NO2)."
  )),
  my1_pm25 = c("my1_pm25", "Hourly PM2.5 and meteorology at MY1, Jan\u2013Aug 2020 (target pm25)."),
  scm = c("scm", paste0(
    "Monthly de-weathered NO2 at 104 UK sites, 2016\u20132021 (unit column 'code', ",
    "outcomes NO2_obs / NO2_dw): a panel for synthetic control, e.g. the ULEZ at MY1."
  ))
)

#' The figures a tool draws: kind -> what it shows and what it is drawn from.
#' @noRd
.NM_AGENT_FIGURES <- c(
  normalised = "observed and normalised series, daily means (a run or a normalised CSV)",
  model = "observed against predicted on the held-out rows (a run)",
  importance = "the model's feature importance (a run)",
  decomposition = "each component of a decomposition over time (a decomposition CSV)",
  scm = "the treated unit against its synthetic control (an SCM CSV; cutoff marks the date)"
)

#' What each job writes, read back once it has ended.
#' @noRd
.NM_AGENT_OUTPUTS <- c(do_all = "normalised.csv", decompose = "decomposition.csv",
                       scm = "scm.csv", cv = "cv.csv",
                       scm_all = "scm_all.csv", staggered = "staggered.csv",
                       placebo_space = "placebo_space.csv", placebo_time = "placebo_time.csv",
                       uncertainty = "uncertainty.csv", loo = "loo_stability.csv",
                       do_all_multisite = "normalised.csv",
                       decompose_multisite = "decomposition.csv",
                       decomp_unc = "uncertainty_decomp_summary.csv",
                       normalise_ox = "ox_species.csv",
                       normalise_regime = "regime_normalised.csv",
                       shapley_interactions = "interactions.csv",
                       events = "events.csv",
                       normalise_path = "path_normalised.csv",
                       normalise_tracer = "tracer_normalised.csv",
                       simex_deweather = "simex_normalised.csv",
                       world_model = "world_model.csv")

.nm_cut <- function(text, limit = 4000) {
  if (nchar(text) <= limit) text else paste0("\u2026", substr(text, nchar(text) - limit + 1, nchar(text)))
}

#' normet's tools over one job store and one set of allowed folders.
#' @noRd
.nm_agent <- function(home = NULL, roots = NULL) {
  store <- .nm_job_store(home)
  if (is.null(roots)) {
    env <- Sys.getenv("NORMET_MCP_ROOTS", "")
    roots <- Filter(nzchar, strsplit(env, .Platform$path.sep, fixed = TRUE)[[1]])
    if (!length(roots)) roots <- "~"
  }
  roots <- normalizePath(path.expand(roots), winslash = "/", mustWork = FALSE)
  structure(list(store = store, roots = roots), class = "nm_agent")
}

.nm_agent_allowed <- function(agent, path) {
  real <- normalizePath(path, winslash = "/", mustWork = FALSE)
  for (root in c(agent$roots, normalizePath(agent$store$home, winslash = "/", mustWork = FALSE))) {
    root <- sub("/+$", "", root)
    if (real == root || startsWith(real, paste0(root, "/"))) return(TRUE)
  }
  FALSE
}

#' `given` as an absolute path inside the allowed folders, or an error saying so.
#' @noRd
.nm_agent_path <- function(agent, given, must_exist = TRUE) {
  p <- path.expand(as.character(given))
  # A file not yet written is found by its folder (a link in it resolved, as /var on macOS).
  p <- if (file.exists(p)) normalizePath(p, winslash = "/") else
    file.path(normalizePath(dirname(p), winslash = "/", mustWork = FALSE), basename(p))
  if (!.nm_agent_allowed(agent, p)) {
    stop(sprintf("%s is outside the folders normet may use (%s); set NORMET_MCP_ROOTS to allow another",
                 p, paste(agent$roots, collapse = .Platform$path.sep)), call. = FALSE)
  }
  if (must_exist && !file.exists(p)) stop(sprintf("no file %s", p), call. = FALSE)
  p
}

.nm_agent_list_examples <- function(agent) {
  paste(vapply(names(.NM_AGENT_EXAMPLES), function(n) paste0(n, ": ", .NM_AGENT_EXAMPLES[[n]][2]), ""),
        collapse = "\n")
}

#' An example written as a CSV in the store's folder (once), its path.
#' @noRd
.nm_agent_example_path <- function(agent, name) {
  if (!name %in% names(.NM_AGENT_EXAMPLES)) {
    stop(sprintf("no example '%s'; the examples are %s", name,
                 paste(names(.NM_AGENT_EXAMPLES), collapse = ", ")), call. = FALSE)
  }
  folder <- file.path(agent$store$home, "examples")
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(folder, paste0(name, ".csv"))
  if (!file.exists(path)) {
    env <- new.env()
    utils::data(list = .NM_AGENT_EXAMPLES[[name]][1], package = "normet", envir = env)
    data.table::fwrite(get(.NM_AGENT_EXAMPLES[[name]][1], envir = env), paste0(path, ".part"))
    file.rename(paste0(path, ".part"), path)
  }
  path
}

.nm_agent_source <- function(agent, data = NULL, example = NULL) {
  if (is.null(data) == is.null(example)) {
    stop("give one of data=<path of a table> or example=<name>", call. = FALSE)
  }
  if (!is.null(example)) .nm_agent_example_path(agent, example) else .nm_agent_path(agent, data)
}

#' A table as normet reads one: its dates read where it has a date column.
#' @noRd
.nm_agent_table <- function(path) {
  df <- as.data.frame(nm_read_table(path))
  if ("date" %in% names(df)) {
    tryCatch(df <- as.data.frame(nm_read_time_series(path)), error = function(e) NULL)
  }
  df
}

# -- the data -----------------------------------------------------------------------

.nm_agent_inspect_data <- function(agent, data = NULL, example = NULL, target = NULL) {
  path <- .nm_agent_source(agent, data, example)
  .nm_data_reading(.nm_agent_table(path), target, name = basename(path))
}

# -- the trend (synchronous: it is statistics on a table, it is no job) --------------

.nm_agent_trend <- function(agent, path, column = NULL, seasonal = NULL,
                            n_bootstrap = 1000, seed = 7654321, name = NULL) {
  df <- .nm_agent_table(.nm_agent_path(agent, path))
  if (is.null(column)) {
    column <- intersect(c("emi_total", "met_total", "normalised", "observed"), names(df))
    if (!length(column)) {
      stop(sprintf(
        "%s has no trendable column in it: give column=<one it has>", basename(path)
      ), call. = FALSE)
    }
    column <- column[1]
  }
  if (!column %in% names(df)) {
    stop(sprintf("%s has no '%s' column", basename(path), column), call. = FALSE)
  }
  series <- if ("date" %in% names(df)) {
    d <- df[, c("date", column), drop = FALSE]
    names(d)[2] <- column
    d
  } else {
    df[[column]]
  }
  sp <- if (is.null(seasonal)) {
    NULL
  } else if (is.character(seasonal) && length(seasonal) == 1L &&
             tolower(trimws(seasonal)) == "auto") {
    "auto"
  } else if (is.character(seasonal) && length(seasonal) == 1L &&
             grepl("^[0-9]+$", trimws(seasonal))) {
    as.integer(trimws(seasonal))
  } else {
    as.integer(seasonal)
  }
  res <- nm_trend(
    series, value_col = if ("date" %in% names(df)) column else NULL,
    name = name %||% column,
    seasonal_period = sp,
    n_bootstrap = as.integer(n_bootstrap), seed = seed
  )
  .nm_trend_reading(res, name = name %||% column)
}

# -- the SCM diagnostics (synchronous: statistics on a result table, no job) -------

.nm_agent_scm_diagnostics <- function(agent, path, cutoff = NULL) {
  df <- .nm_agent_table(.nm_agent_path(agent, path))
  if (is.null(cutoff) || !nzchar(cutoff)) {
    stop("the diagnostics are read against the cutoff the SCM was run with: give cutoff=", call. = FALSE)
  }
  .nm_scm_reading(df, cutoff)
}

.nm_agent_conformal_interval <- function(agent, path, cutoff = NULL, n_perm = 1000, ci_level = 0.95,
                                         seed = 7654321) {
  df <- .nm_agent_table(.nm_agent_path(agent, path))
  if (is.null(cutoff) || !nzchar(cutoff)) {
    stop("the interval is read against the cutoff the SCM was run with: give cutoff=", call. = FALSE)
  }
  res <- nm_conformal_effect_interval(df, cutoff, n_perm = as.integer(n_perm),
                                      ci_level = ci_level, random_state = seed)
  rows <- list(
    list("ATT (mean effect after the cutoff)", res$att),
    list(sprintf("conformal %s%% interval", 100 * ci_level),
         paste0("[", .nm_num(res$low), ", ", .nm_num(res$high), "]")),
    list("p-value (two-sided)", res$p_value),
    list("post-period points", res$n_post),
    list("permutations", res$n_perm)
  )
  paste(c(
    sprintf("Conformal effect interval, cutoff %s (nm_conformal_effect_interval):", cutoff),
    "",
    .nm_text_table(c("", "value"), rows)
  ), collapse = "\n")
}

.nm_agent_pre_trend_test <- function(agent, path, cutoff = NULL, alpha = 0.05) {
  df <- .nm_agent_table(.nm_agent_path(agent, path))
  if (is.null(cutoff) || !nzchar(cutoff)) {
    stop("the test is read against the cutoff the SCM was run with: give cutoff=", call. = FALSE)
  }
  res <- nm_pre_trend_test(df, cutoff, alpha = alpha)
  rows <- list(
    list("pre-period points", res$n_periods),
    list("slope (residuals vs period index)", res$slope),
    list("p (two-sided t-test)", res$p_slope),
    list("RMSPE drift (final third vs rest)", res$rmpe_drift)
  )
  paste(c(
    sprintf("Pre-trend test, cutoff %s (nm_pre_trend_test):", cutoff),
    "",
    .nm_text_table(c("", "value"), rows),
    "",
    res$verdict
  ), collapse = "\n")
}

#' The placebo result a bands tool reads: the RDS the placebo jobs save
#' (`placebo_space.rds` / `placebo_time.rds`), found by the given path with or
#' without its extension.
#' @noRd
.nm_agent_placebo_result <- function(agent, path) {
  p <- .nm_agent_path(agent, path, must_exist = FALSE)
  if (!grepl("\\.rds$", p, ignore.case = TRUE)) {
    p_alt <- sub("\\.csv$", ".rds", p, ignore.case = TRUE)
    if (identical(p_alt, p)) p_alt <- paste0(p, ".rds")
    p <- p_alt
  }
  p <- .nm_agent_path(agent, p, must_exist = TRUE)
  pl <- .nm_read_rds(p)
  if (is.null(pl)) stop(sprintf("no placebo result at %s", p), call. = FALSE)
  pl
}

.nm_agent_effect_bands_space <- function(agent, path, level = 0.95, method = "quantile") {
  pl <- .nm_agent_placebo_result(agent, path)
  bands <- nm_effect_bands_space(pl, level = level, method = method, verbose = FALSE)
  .nm_bands_reading(bands, sprintf("Effect bands from the donor placebos (nm_effect_bands_space, %s, level %s):", method, level))
}

.nm_agent_effect_bands_time <- function(agent, path, level = 0.95, method = "quantile", horizon = NULL) {
  pl <- .nm_agent_placebo_result(agent, path)
  bands <- nm_effect_bands_time(pl, level = level, method = method, horizon = horizon)$bands
  .nm_bands_reading(bands, sprintf("Effect bands from the placebo cutoffs, by event time (nm_effect_bands_time, %s, level %s):", method, level))
}

.nm_agent_trend_breaks <- function(agent, path, column = NULL, segments = 2,
                                   n_bootstrap = 500, seed = 7654321, name = NULL) {
  df <- .nm_agent_table(.nm_agent_path(agent, path))
  column <- if (is.null(column)) "long-term" else column
  if (column == "long-term") {
    for (col in c("date_unix", "emi_base")) {
      if (!col %in% names(df)) {
        stop(sprintf(
          "%s has no '%s' column: it is not an emission decomposition, so it has no separated long-term component; give column=<one it has>",
          basename(path), col
        ), call. = FALSE)
      }
    }
    col_name <- "long-term"
  } else {
    column <- if (column == "emission") "emi_total" else column
    if (!column %in% names(df)) {
      stop(sprintf("%s has no '%s' column", basename(path), column), call. = FALSE)
    }
    col_name <- column
  }
  # "long-term" is computed natively by nm_trend_breaks (date_unix + emi_base), so
  # the table goes to it as it is; without a date column the record is positional.
  series <- if ("date" %in% names(df)) {
    df
  } else if (col_name == "long-term") {
    as.numeric(df$date_unix + df$emi_base)
  } else {
    df[[col_name]]
  }
  res <- nm_trend_breaks(
    series, value_col = if ("date" %in% names(df)) col_name else NULL,
    name = name %||% col_name,
    max_segments = as.integer(segments),
    n_bootstrap = as.integer(n_bootstrap), seed = seed
  )
  .nm_trend_breaks_reading(res, name = name %||% col_name)
}

# -- jobs ---------------------------------------------------------------------------

#' A value as R writes it in a script.
#' @noRd
.nm_r_literal <- function(x) {
  if (is.null(x)) return("NULL")
  if (is.list(x)) {
    if (is.null(names(x))) {
      x <- unlist(x)
    } else {
      # Use syntactically valid bare names where safe, else quoted names.
      keys <- ifelse(make.names(names(x)) == names(x), names(x),
                     vapply(names(x), function(k) paste(deparse(k, width.cutoff = 500L), collapse = ""), ""))
      parts <- vapply(seq_along(x), function(i) {
        paste0(keys[i], " = ", .nm_r_literal(x[[i]]))
      }, "")
      return(paste0("list(", paste(parts, collapse = ", "), ")"))
    }
  }
  if (is.numeric(x)) x <- as.numeric(x)  # 5, not 5L
  paste(deparse(x, width.cutoff = 500L), collapse = "")
}

#' Normalize a named list of character vectors (e.g. groups, reanalysis_cols).
#' @noRd
.nm_named_chr_list <- function(x) {
  if (is.null(x)) return(NULL)
  if (!is.list(x) || is.null(names(x)) || !length(x)) {
    stop("expected a non-empty named object/list", call. = FALSE)
  }
  out <- lapply(x, .nm_names)
  out[!vapply(out, is.null, TRUE)]
}

#' Normalize a named numeric list/vector (e.g. noise_sd).
#' @noRd
.nm_named_num_vec <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.list(x)) {
    if (is.null(names(x)) || !length(x)) stop("expected a non-empty named numeric object/list", call. = FALSE)
    vals <- vapply(x, function(v) as.numeric(v)[1L], numeric(1L))
    return(stats::setNames(vals, names(x)))
  }
  if (is.numeric(x) && !is.null(names(x))) return(x)
  stop("expected a named numeric vector or object", call. = FALSE)
}

#' Save an optional CSV inside allowed roots and append its path to `summary`.
#' @noRd
.nm_agent_save_optional_csv <- function(agent, df, out_path, tag, summary) {
  if (is.null(out_path) || !nzchar(as.character(out_path))) return(summary)
  dest <- .nm_agent_path(agent, out_path, must_exist = FALSE)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(df, dest)
  paste0(summary, sprintf("\nWrote %s: %s", tag, dest))
}

.nm_agent_optional_json <- function(agent, path) {
  if (!file.exists(path) || !.nm_agent_allowed(agent, path)) return(NULL)
  .nm_read_json(path)
}

.nm_agent_optional_table <- function(agent, path) {
  if (!file.exists(path) || !.nm_agent_allowed(agent, path)) return(NULL)
  .nm_agent_table(path)
}

#' `target <- fn(args...)`, its arguments wrapped under the bracket at 88 columns.
#' @noRd
.nm_r_call <- function(target, fn, positional = character(), named = list()) {
  named <- named[!vapply(named, is.null, TRUE)]
  parts <- c(positional, vapply(names(named), function(k) paste(k, "=", .nm_r_literal(named[[k]])), ""))
  head <- paste0(target, " <- ", fn, "(")
  indent <- strrep(" ", nchar(head))
  lines <- character()
  line <- head
  for (i in seq_along(parts)) {
    piece <- paste0(parts[i], if (i < length(parts)) "," else ")")
    fresh <- line == head || line == indent
    if (!fresh && nchar(line) + 1 + nchar(piece) > 88) {
      lines <- c(lines, line)
      line <- paste0(indent, piece)
    } else {
      line <- paste0(line, if (fresh) "" else " ", piece)
    }
  }
  if (!length(parts)) line <- paste0(line, ")")
  paste(c(lines, line), collapse = "\n")
}

#' A list of names, as a tool may be given one: a JSON array, or one string of
#' names separated by commas.
#' @noRd
.nm_names <- function(x) {
  if (is.null(x)) return(NULL)
  x <- as.character(unlist(x))
  if (length(x) == 1) x <- trimws(strsplit(x, ",", fixed = TRUE)[[1]])
  x <- x[nzchar(x)]
  if (length(x)) x else NULL
}

.nm_agent_start <- function(agent, kind, code, label) {
  job <- .nm_job_submit(agent$store, kind, code, label = label %||% "")
  paste0(
    sprintf("Started job %s (%s): %s", job$id, kind, job$state),
    if (isTRUE(job$ahead > 0)) sprintf(", %d ahead of it", job$ahead) else "",
    sprintf(".\nCommand (run from %s): %s\nAsk normet_job_status for how it goes.", job$folder, job$command)
  )
}

.nm_read_line <- function(path) {
  sprintf("df <- nm_read_time_series(%s)", .nm_r_literal(path))
}

.nm_agent_start_do_all <- function(agent, target, covariates, data = NULL, example = NULL,
                                   resample_vars = NULL, backend = NULL, n_samples = NULL,
                                   split_method = NULL, train_fraction = NULL, seed = NULL,
                                   label = "",
                                   normalise_method = NULL, method = NULL, n_strata = NULL,
                                   control_variates = FALSE, block_mode = NULL,
                                   block_hours = NULL, dml_cutoff_days = NULL,
                                   log_transform = FALSE, paired = FALSE, n_cores = NULL) {
  covariates <- .nm_names(covariates)
  if (is.null(covariates)) stop("give the covariates (predictor columns) to train on", call. = FALSE)
  if (!is.null(normalise_method) && !normalise_method %in% c("standard", "dml")) {
    stop("normalise_method is 'standard' or 'dml'", call. = FALSE)
  }
  if (!is.null(method) && !method %in% c("auto", "fast", "quantized", "exact", "mc")) {
    stop("method is 'auto', 'fast', 'quantized', 'exact', or 'mc'", call. = FALSE)
  }
  if (!is.null(n_strata) && as.integer(n_strata) < 2L) {
    stop("n_strata must be >= 2", call. = FALSE)
  }
  if (!is.null(block_mode) && !block_mode %in% c("independent", "markov")) {
    stop("block_mode is 'independent' or 'markov'", call. = FALSE)
  }
  if (identical(block_mode, "markov") && (is.null(block_hours) || as.integer(block_hours) <= 1L)) {
    stop("block_mode='markov' needs block_hours > 1", call. = FALSE)
  }
  src <- .nm_agent_source(agent, data, example)
  covs <- union(covariates, .NM_TIME_FEATURES)
  config <- list(
    target = target, covariates = covs, resample_vars = .nm_names(resample_vars) %||% covariates,
    backend = backend %||% "lightgbm", n_samples = n_samples, split_method = split_method,
    train_fraction = train_fraction, seed = seed,
    normalise_method = normalise_method, method = method, n_strata = n_strata,
    control_variates = if (isTRUE(control_variates)) TRUE else NULL,
    block_mode = block_mode, block_hours = block_hours,
    dml_cutoff_days = dml_cutoff_days,
    log_transform = if (isTRUE(log_transform)) TRUE else NULL,
    paired = if (isTRUE(paired)) TRUE else NULL,
    n_cores = n_cores
  )
  code <- c(
    "# Train a model and normalise it: the time features are added to the covariates,",
    "# the meteorology alone resampled. The settings once: the call reads them, the run",
    "# keeps them.",
    .nm_read_line(src),
    .nm_r_call("config", "list", character(), config),
    "res <- do.call(nm_do_all, c(list(df), config))",
    "data.table::fwrite(res$res, \"normalised.csv\")",
    "",
    "# The run: its result and the data it was trained on, the model saved beside it.",
    "nm_save_model(res$model, path = \"run_model\", filename = \"model\", verbose = FALSE)",
    "run <- nm_make_run(res$res, kind = \"do_all\", config = config, df = df, df_prep = res$df_prep)",
    "nm_save_run(run, \"run\")"
  )
  .nm_agent_start(agent, "do_all", code, label)
}

.nm_agent_start_decompose <- function(agent, target, covariates, method = "emission", data = NULL,
                                      example = NULL, backend = NULL, n_samples = NULL, seed = NULL,
                                      label = "") {
  method <- method %||% "emission"
  if (!method %in% c("emission", "meteorology")) stop("method is 'emission' or 'meteorology'", call. = FALSE)
  covariates <- .nm_names(covariates)
  if (is.null(covariates)) stop("give the covariates (predictor columns) to train on", call. = FALSE)
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Decompose: the time features are added to the covariates.",
    .nm_read_line(src),
    .nm_r_call("dec", "nm_decompose", "df = df", list(
      method = method, target = target, covariates = union(covariates, .NM_TIME_FEATURES),
      backend = backend %||% "lightgbm", n_samples = n_samples, seed = seed
    )),
    "data.table::fwrite(dec, \"decomposition.csv\")"
  )
  .nm_agent_start(agent, "decompose", code, label)
}

.nm_agent_start_scm <- function(agent, treated, cutoff, data = NULL, example = NULL, donors = NULL,
                                date_col = NULL, unit_col = NULL, outcome_col = NULL, backend = NULL,
                                label = "",
                                covariates = NULL, resample_vars = NULL,
                                spillover_exposure = NULL) {
  backend_val <- tolower(backend %||% "scm")
  valid_backends <- c("scm", "ascm", "sdid", "abadie", "robust", "mcnnm", "did",
                      "mlscm", "bayesian", "bayes", "deweathered", "transport", "jepa")
  if (!backend_val %in% valid_backends) {
    stop(sprintf("unsupported SCM backend '%s'", backend_val), call. = FALSE)
  }
  covs <- .nm_names(covariates)
  res_vars <- .nm_names(resample_vars)
  if (backend_val == "jepa" && is.null(covs)) {
    stop("backend='jepa' needs covariates (meteorological columns)", call. = FALSE)
  }
  if (backend_val == "transport" && (is.null(spillover_exposure) || !nzchar(as.character(spillover_exposure)))) {
    stop("backend='transport' needs spillover_exposure (column name in the table)", call. = FALSE)
  }
  src <- .nm_agent_source(agent, data, example)
  call_args <- list(
    date_col = date_col %||% "date", unit_col = unit_col %||% "ID", outcome_col = outcome_col %||% "value",
    treated_unit = treated, cutoff_date = as.character(cutoff), donors = .nm_names(donors),
    scm_backend = backend_val
  )
  if (backend_val == "deweathered") {
    call_args$covariates <- covs
    call_args$variables_resample <- res_vars
  } else if (backend_val == "transport") {
    call_args$spillover_exposure <- spillover_exposure
  } else if (backend_val == "jepa") {
    call_args$met_cols <- covs
  }
  code <- c(
    "# A synthetic control of the treated unit, its effect after the cutoff.",
    .nm_read_line(src),
    .nm_r_call("sc", "nm_run_scm", "df", call_args),
    "data.table::fwrite(sc, \"scm.csv\")"
  )
  .nm_agent_start(agent, "scm", code, label)
}

.nm_agent_start_scm_all <- function(agent, cutoff, data = NULL, example = NULL, donors = NULL,
                                    date_col = NULL, unit_col = NULL, outcome_col = NULL,
                                    backend = "scm", label = "") {
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# A synthetic control for every unit in the panel in turn (the others its donors).",
    .nm_read_line(src),
    .nm_r_call("sc", "nm_scm_all", "df", list(
      date_col = date_col %||% "date", unit_col = unit_col %||% "ID", outcome_col = outcome_col %||% "value",
      cutoff_date = as.character(cutoff), donors = .nm_names(donors), scm_backend = backend %||% "scm"
    )),
    "data.table::fwrite(sc, \"scm_all.csv\")"
  )
  .nm_agent_start(agent, "scm_all", code, label)
}

.nm_agent_start_scm_staggered <- function(agent, treated_units, cutoff_dates, data = NULL, example = NULL,
                                          donors = NULL, date_col = NULL, unit_col = NULL,
                                          outcome_col = NULL, backend = "scm", post_agg = "mean",
                                          label = "") {
  treated_units <- .nm_names(treated_units)
  if (is.null(treated_units)) stop("give the treated units", call. = FALSE)
  cutoff_dates <- .nm_names(cutoff_dates)
  if (is.null(cutoff_dates)) stop("give a cutoff date for each treated unit", call. = FALSE)
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# A staggered design: each treated unit its own synthetic control at its own cutoff,",
    "# the other treated units kept out of every run's donor pool.",
    .nm_read_line(src),
    .nm_r_call("st", "nm_run_scm_staggered", "df", list(
      date_col = date_col %||% "date", unit_col = unit_col %||% "ID", outcome_col = outcome_col %||% "value",
      treated_units = treated_units, cutoff_dates = cutoff_dates, donors = .nm_names(donors),
      scm_backend = backend %||% "scm", post_agg = post_agg %||% "mean"
    )),
    "data.table::fwrite(st, \"staggered.csv\")"
  )
  .nm_agent_start(agent, "staggered", code, label)
}

.nm_agent_start_placebo_space <- function(agent, treated, cutoff, data = NULL, example = NULL, donors = NULL,
                                          date_col = NULL, unit_col = NULL, outcome_col = NULL,
                                          backend = "scm", post_agg = "mean", label = "") {
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Placebo-in-space: each donor in turn takes the treated unit's role; the p-value is the",
    "# share of the placebos at least as extreme as the treated effect.",
    .nm_read_line(src),
    .nm_r_call("pl", "nm_placebo_in_space", "df", list(
      date_col = date_col %||% "date", unit_col = unit_col %||% "ID", outcome_col = outcome_col %||% "value",
      treated_unit = treated, cutoff_date = as.character(cutoff), donors = .nm_names(donors),
      scm_backend = backend %||% "scm", post_agg = post_agg %||% "mean"
    )),
    "data.table::fwrite(pl$treated, \"placebo_space.csv\")",
    "saveRDS(pl, \"placebo_space.rds\")"
  )
  .nm_agent_start(agent, "placebo_space", code, label)
}

.nm_agent_start_placebo_time <- function(agent, treated, cutoff, data = NULL, example = NULL, donors = NULL,
                                         date_col = NULL, unit_col = NULL, outcome_col = NULL,
                                         backend = "scm", post_agg = "mean", min_pre_period = NULL,
                                         placebo_every = NULL, label = "") {
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Placebo-in-time: the cutoff shifted to fake positions before the true one; the p-value",
    "# is the share of the placebo effects at least as extreme as the treated effect.",
    .nm_read_line(src),
    .nm_r_call("pl", "nm_placebo_in_time", "df", list(
      date_col = date_col %||% "date", unit_col = unit_col %||% "ID", outcome_col = outcome_col %||% "value",
      treated_unit = treated, cutoff_date = as.character(cutoff), donors = .nm_names(donors),
      scm_backend = backend %||% "scm", post_agg = post_agg %||% "mean",
      min_pre_period = min_pre_period, placebo_every = placebo_every
    )),
    "data.table::fwrite(pl$treated, \"placebo_time.csv\")",
    "saveRDS(pl, \"placebo_time.rds\")"
  )
  .nm_agent_start(agent, "placebo_time", code, label)
}

.nm_agent_start_uncertainty_bands <- function(agent, treated, cutoff, data = NULL, example = NULL,
                                              donors = NULL, date_col = NULL, unit_col = NULL,
                                              outcome_col = NULL, backend = "scm", method = "jackknife",
                                              b = NULL, seed = NULL, donor_frac = NULL,
                                              time_block_days = NULL, ci_level = NULL, label = "") {
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Uncertainty bands for the effect: jackknife (each donor held out in turn) or bootstrap",
    "# (donor subsamples, B replications).",
    .nm_read_line(src),
    .nm_r_call("ub", "nm_uncertainty_bands", "df", list(
      date_col = date_col %||% "date", unit_col = unit_col %||% "ID", outcome_col = outcome_col %||% "value",
      treated_unit = treated, cutoff_date = as.character(cutoff), donors = .nm_names(donors),
      scm_backend = backend %||% "scm", method = method %||% "jackknife",
      B = b, seed = seed, donor_frac = donor_frac, time_block_days = time_block_days,
      ci_level = ci_level
    )),
    "eff <- ub$treated",
    "eff$low <- as.numeric(ub$low[as.character(eff$date)])",
    "eff$high <- as.numeric(ub$high[as.character(eff$date)])",
    "data.table::fwrite(eff, \"uncertainty.csv\")"
  )
  .nm_agent_start(agent, "uncertainty", code, label)
}

.nm_agent_start_loo_stability <- function(agent, treated, cutoff, data = NULL, example = NULL, donors = NULL,
                                          date_col = NULL, unit_col = NULL, outcome_col = NULL, label = "") {
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Leave-one-donor-out weight stability: the SCM refit with each donor held out, the drift",
    "# of the remaining weights and the shift of the effect.",
    .nm_read_line(src),
    .nm_r_call("loo", "nm_loo_weight_stability", "df", list(
      date_col = date_col %||% "date", unit_col = unit_col %||% "ID", outcome_col = outcome_col %||% "value",
      treated_unit = treated, cutoff_date = as.character(cutoff), donors = .nm_names(donors)
    )),
    "data.table::fwrite(loo, \"loo_stability.csv\")"
  )
  .nm_agent_start(agent, "loo", code, label)
}

.nm_agent_start_do_all_multisite <- function(agent, site_col, target, covariates, data = NULL, example = NULL,
                                             backend = NULL, n_samples = NULL, split_method = NULL,
                                             train_fraction = NULL, seed = NULL, label = "") {
  covariates <- .nm_names(covariates)
  if (is.null(covariates)) stop("give the covariates (predictor columns) to train on", call. = FALSE)
  src <- .nm_agent_source(agent, data, example)
  covs <- union(covariates, .NM_TIME_FEATURES)
  code <- c(
    "# do-all per site: one model and its normalised series for each value of the site column.",
    .nm_read_line(src),
    .nm_r_call("res", "nm_do_all_multisite", "df", list(
      site_col = site_col, target = target, covariates = covs,
      backend = backend %||% "lightgbm", n_samples = n_samples, split_method = split_method,
      train_fraction = train_fraction, seed = seed
    )),
    "data.table::fwrite(res, \"normalised.csv\")"
  )
  .nm_agent_start(agent, "do_all_multisite", code, label)
}

.nm_agent_start_decompose_multisite <- function(agent, site_col, target, covariates, method = "emission",
                                                data = NULL, example = NULL, backend = NULL, n_samples = NULL,
                                                seed = NULL, label = "") {
  method <- method %||% "emission"
  if (!method %in% c("emission", "meteorology")) stop("method is 'emission' or 'meteorology'", call. = FALSE)
  covariates <- .nm_names(covariates)
  if (is.null(covariates)) stop("give the covariates (predictor columns) to train on", call. = FALSE)
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# decompose per site: one decomposition for each value of the site column.",
    .nm_read_line(src),
    .nm_r_call("dec", "nm_decompose_multisite", "df", list(
      site_col = site_col, method = method, target = target,
      covariates = union(covariates, .NM_TIME_FEATURES),
      backend = backend %||% "lightgbm", n_samples = n_samples, seed = seed
    )),
    "data.table::fwrite(dec, \"decomposition.csv\")"
  )
  .nm_agent_start(agent, "decompose_multisite", code, label)
}

.nm_agent_start_decompose_uncertainty <- function(agent, target, covariates, data = NULL, example = NULL,
                                                  backend = "lightgbm", n_samples = NULL, n_models = NULL,
                                                  split_method = NULL, train_fraction = NULL, seed = NULL,
                                                  label = "") {
  covariates <- .nm_names(covariates)
  if (is.null(covariates)) stop("give the covariates (predictor columns) to train on", call. = FALSE)
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Uncertainty decomposition: of the total spread of the de-weathered estimate, how much",
    "# is the met resampling and how much the model form (n_models members, the same",
    "# n_samples met draws each).",
    .nm_read_line(src),
    .nm_r_call("unc", "nm_decompose_uncertainty", "df", list(
      target = target, covariates = covariates, backend = backend %||% "lightgbm",
      n_samples = n_samples, n_models = n_models, split_method = split_method,
      train_fraction = train_fraction, seed = seed
    )),
    "data.table::fwrite(summary(unc), \"uncertainty_decomp_summary.csv\")",
    "data.table::fwrite(as.data.frame(unc), \"uncertainty_decomp.csv\")"
  )
  .nm_agent_start(agent, "decomp_unc", code, label)
}

.nm_agent_start_cv <- function(agent, target, covariates, data = NULL, example = NULL, n_splits = NULL,
                               gap = NULL, backend = NULL, label = "") {
  covariates <- .nm_names(covariates)
  if (is.null(covariates)) stop("give the covariates (predictor columns) to train on", call. = FALSE)
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Time-series cross-validation: trained on the past, scored on the next block.",
    .nm_read_line(src),
    .nm_r_call("cv", "nm_cv_score", "df", list(
      target = target, covariates = union(covariates, .NM_TIME_FEATURES),
      backend = backend %||% "lightgbm", n_splits = n_splits, gap = gap
    )),
    "data.table::fwrite(cv, \"cv.csv\")"
  )
  .nm_agent_start(agent, "cv", code, label)
}

# -- chemistry, causal physics, benchmark, features, events, world model ------------

.nm_agent_start_normalise_ox <- function(agent, o3_col, no2_col, covariates, data = NULL,
                                         example = NULL, no_col = "NO", resample_vars = NULL,
                                         unit = NULL, method = NULL, backend = NULL,
                                         n_samples = NULL, cutoff_days = NULL, seed = NULL,
                                         label = "") {
  covariates <- .nm_names(covariates)
  if (is.null(covariates)) stop("give the meteorological covariates to deweather against", call. = FALSE)
  no_c <- if (is.null(no_col) || !nzchar(as.character(no_col)) || tolower(as.character(no_col)) == "none") {
    NULL
  } else {
    as.character(no_col)
  }
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Conserved Ox = O3 + NO2 photochemical de-weathering.",
    .nm_read_line(src),
    .nm_r_call("res", "nm_normalise_ox_invariant", "df", list(
      o3_col = o3_col, no2_col = no2_col, no_col = no_c,
      covariates = union(covariates, .NM_TIME_FEATURES),
      variables_resample = .nm_names(resample_vars) %||% covariates,
      unit = unit, method = method, backend = backend, n_samples = n_samples,
      cutoff_days = cutoff_days, seed = seed
    )),
    "data.table::fwrite(res$species, \"ox_species.csv\")",
    "if (!is.null(res$ox_result)) data.table::fwrite(res$ox_result, \"ox_components.csv\")",
    "if (!is.null(res$nox_result)) data.table::fwrite(res$nox_result, \"nox_components.csv\")"
  )
  .nm_agent_start(agent, "normalise_ox", code, label)
}

.nm_agent_start_normalise_regime <- function(agent, target, precursors, covariates, data = NULL,
                                             example = NULL, resample_vars = NULL, method = NULL,
                                             backend = NULL, n_samples = NULL, cutoff_days = NULL,
                                             seed = NULL, label = "") {
  precursors <- .nm_names(precursors)
  if (is.null(precursors)) stop("give the primary precursor columns that define the regime", call. = FALSE)
  covariates <- .nm_names(covariates)
  if (is.null(covariates)) stop("give the meteorological covariates to deweather against", call. = FALSE)
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Precursor-conditioned regime de-weathering.",
    .nm_read_line(src),
    .nm_r_call("res", "nm_normalise_regime_conditioned", "df", list(
      target = target, precursors = precursors,
      covariates = union(covariates, .NM_TIME_FEATURES),
      variables_resample = .nm_names(resample_vars) %||% covariates,
      method = method, backend = backend, n_samples = n_samples,
      cutoff_days = cutoff_days, seed = seed
    )),
    "data.table::fwrite(res$normalised, \"regime_normalised.csv\")",
    "if (!is.null(res$precursors)) data.table::fwrite(res$precursors, \"regime_precursors.csv\")"
  )
  .nm_agent_start(agent, "normalise_regime", code, label)
}

.nm_agent_start_shapley_interactions <- function(agent, target, covariates, data = NULL,
                                                 example = NULL, backend = NULL, n_samples = NULL,
                                                 groups = NULL, seed = NULL, label = "") {
  covariates <- .nm_names(covariates)
  if (is.null(covariates)) stop("give the covariates to attribute", call. = FALSE)
  grp <- if (is.null(groups)) NULL else .nm_named_chr_list(groups)
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Exact Shapley main effects and pairwise meteorological interactions.",
    .nm_read_line(src),
    .nm_r_call("res", "nm_shapley_interactions", "df", list(
      target = target, covariates = union(covariates, .NM_TIME_FEATURES),
      backend = backend %||% "lightgbm", n_samples = n_samples,
      groups = grp, seed = seed
    )),
    "data.table::fwrite(res$summary, \"interactions.csv\")",
    "data.table::fwrite(res$decomposition, \"interactions_decomp.csv\")"
  )
  .nm_agent_start(agent, "shapley_interactions", code, label)
}

.nm_agent_start_events <- function(agent, value_col, method = "iqr", data = NULL, example = NULL,
                                   k = NULL, min_length = NULL, stl_period = NULL, seed = NULL,
                                   label = "") {
  method <- method %||% "iqr"
  if (!method %in% c("iqr", "isolation", "stl_residual")) {
    stop(sprintf("method must be 'iqr', 'isolation', or 'stl_residual', got '%s'", method),
         call. = FALSE)
  }
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Anomalous episode / structural event detection.",
    .nm_read_line(src),
    .nm_r_call("ev", "nm_detect_events", "df", list(
      value_col = value_col, method = method, k = k, min_length = min_length,
      stl_period = stl_period, seed = seed
    )),
    "data.table::fwrite(ev, \"events.csv\")"
  )
  .nm_agent_start(agent, "events", code, label)
}

.nm_agent_start_normalise_path <- function(agent, target, dispersion_vars, thermal_vars,
                                           data = NULL, example = NULL, activity_vars = NULL,
                                           method = NULL, backend = NULL, conditional_k = NULL,
                                           stratify_by = NULL, n_samples = NULL,
                                           log_transform = FALSE, paired = FALSE,
                                           compute_full_reference = TRUE,
                                           decouple_direct_thermal = FALSE, temp_col = NULL,
                                           heating_base_c = NULL, include_warm_kink = FALSE,
                                           cooling_base_c = NULL, smooth_degree = NULL,
                                           seed = NULL, label = "") {
  dispersion_vars <- .nm_names(dispersion_vars)
  if (is.null(dispersion_vars)) stop("give the pure dispersion covariates to resample", call. = FALSE)
  thermal_vars <- .nm_names(thermal_vars)
  if (is.null(thermal_vars)) stop("give the thermal/radiative covariates to condition on", call. = FALSE)
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Conditional path-specific thermal mediation normalisation (Estimand A/B/C).",
    .nm_read_line(src),
    .nm_r_call("res", "nm_normalise_path_conditional", "df", list(
      target = target, dispersion_vars = dispersion_vars, thermal_vars = thermal_vars,
      activity_vars = .nm_names(activity_vars), method = method, backend = backend,
      conditional_k = conditional_k, stratify_by = .nm_names(stratify_by),
      n_samples = n_samples,
      log_transform = if (isTRUE(log_transform)) TRUE else NULL,
      paired = if (isTRUE(paired)) TRUE else NULL,
      compute_full_reference = if (isFALSE(compute_full_reference)) FALSE else NULL,
      decouple_direct_thermal = if (isTRUE(decouple_direct_thermal)) TRUE else NULL,
      temp_col = temp_col, heating_base_c = heating_base_c,
      include_warm_kink = if (isTRUE(include_warm_kink)) TRUE else NULL,
      cooling_base_c = cooling_base_c, smooth_degree = smooth_degree, seed = seed
    )),
    "data.table::fwrite(res$df, \"path_normalised.csv\")",
    "writeLines(utils::capture.output(print(res)), \"path_summary.txt\")"
  )
  .nm_agent_start(agent, "normalise_path", code, label)
}

.nm_agent_start_normalise_tracer <- function(agent, target, tracer_col, data = NULL,
                                             example = NULL, target_bg = NULL, tracer_bg = NULL,
                                             bg_quantile = NULL, min_tracer_excess = NULL,
                                             reference_excess = NULL, chem_vars = NULL,
                                             dispersion_vars = NULL, label = "") {
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Conservative co-emitted tracer-ratio ventilation-cancelling normalisation.",
    .nm_read_line(src),
    .nm_r_call("res", "nm_normalise_tracer_ratio", "df", list(
      target = target, tracer_col = tracer_col, target_bg = target_bg,
      tracer_bg = tracer_bg, bg_quantile = bg_quantile,
      min_tracer_excess = min_tracer_excess, reference_tracer_excess = reference_excess,
      chem_vars = .nm_names(chem_vars), dispersion_vars = .nm_names(dispersion_vars)
    )),
    "data.table::fwrite(res$df, \"tracer_normalised.csv\")",
    "jsonlite::write_json(as.list(summary(res)), \"tracer_summary.json\", auto_unbox = TRUE, pretty = TRUE)"
  )
  .nm_agent_start(agent, "normalise_tracer", code, label)
}

.nm_agent_start_simex_deweather <- function(agent, target, covariates, noise_sd = NULL,
                                            reanalysis_cols = NULL, data = NULL, example = NULL,
                                            noise_mode = NULL, diurnal_night_multiplier = NULL,
                                            error_autocorr = NULL, error_tau_hours = NULL,
                                            lambdas = NULL, n_sim = NULL, extrapolant = NULL,
                                            trend_estimator = NULL, method = NULL, backend = NULL,
                                            n_samples = NULL, log_transform = FALSE,
                                            paired = FALSE, seed = NULL, label = "") {
  covariates <- .nm_names(covariates)
  if (is.null(covariates)) stop("give the meteorological covariates", call. = FALSE)
  if (is.null(noise_sd) && is.null(reanalysis_cols)) {
    stop("provide noise_sd or reanalysis_cols for at least one covariate", call. = FALSE)
  }
  nsd <- if (is.null(noise_sd)) NULL else as.list(.nm_named_num_vec(noise_sd))
  rcols <- if (is.null(reanalysis_cols)) NULL else .nm_named_chr_list(reanalysis_cols)
  lam <- if (is.null(lambdas)) NULL else as.numeric(unlist(lambdas))
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Model-agnostic SIMEX EIV debiasing with optional correlated error.",
    .nm_read_line(src),
    .nm_r_call("res", "nm_simex_deweather", "df", list(
      target = target, covariates = covariates, noise_sd = nsd, reanalysis_cols = rcols,
      noise_mode = noise_mode, diurnal_night_multiplier = diurnal_night_multiplier,
      error_autocorr = error_autocorr, error_tau_hours = error_tau_hours,
      lambdas = lam, n_sim = n_sim, extrapolant = extrapolant,
      trend_estimator = trend_estimator, method = method, backend = backend,
      n_samples = n_samples,
      log_transform = if (isTRUE(log_transform)) TRUE else NULL,
      paired = if (isTRUE(paired)) TRUE else NULL,
      seed = seed
    )),
    "data.table::fwrite(res$df, \"simex_normalised.csv\")",
    "data.table::fwrite(res$curve, \"simex_curve.csv\")",
    "jsonlite::write_json(as.list(summary(res)), \"simex_summary.json\", auto_unbox = TRUE, pretty = TRUE)"
  )
  .nm_agent_start(agent, "simex_deweather", code, label)
}

.nm_agent_start_world_model <- function(agent, targets, met_vars, data = NULL, example = NULL,
                                        met_head = NULL, model_backend = NULL, background = NULL,
                                        bg_quantile = NULL, n_samples = NULL, paired = TRUE,
                                        seed = NULL, label = "") {
  targets <- .nm_names(targets)
  if (is.null(targets)) stop("give the target column(s) to de-weather", call. = FALSE)
  met_vars <- .nm_names(met_vars)
  if (is.null(met_vars)) stop("give the meteorological covariates to condition on", call. = FALSE)
  src <- .nm_agent_source(agent, data, example)
  code <- c(
    "# Separable latent world-model multi-species de-weathering.",
    .nm_read_line(src),
    .nm_r_call("cfg", "nm_world_model_config", character(), list(
      backend = model_backend %||% "separable",
      met_head = met_head %||% "gam",
      background = background,
      bg_quantile = bg_quantile,
      seed = seed
    )),
    .nm_r_call("wm", "nm_fit_world_model", "df", list(
      target_cols = targets, met_cols = met_vars, config = quote(cfg)
    )),
    .nm_r_call("res", "nm_wm_normalise", c("wm", "df"), list(
      n_samples = n_samples, paired = isTRUE(paired), seed = seed
    )),
    "data.table::fwrite(res$df, \"world_model.csv\")",
    "jsonlite::write_json(list(separability_gain = res$separability_gain, species = res$species), \"world_model_summary.json\", auto_unbox = TRUE, pretty = TRUE)"
  )
  .nm_agent_start(agent, "world_model", code, label)
}

# -- synchronous tools: benchmark, met physics, inversion, audits, calibration ------

.nm_agent_make_benchmark <- function(agent, family = "F1_additive", n_days = 180, seed = 42,
                                     evaluate = NULL, col = NULL, out_dir = NULL) {
  b <- nm_make_synthetic_benchmark(
    family = family %||% "F1_additive",
    n_days = as.integer(n_days %||% 180L),
    seed = as.integer(seed %||% 42L)
  )
  scores <- NULL
  if (!is.null(evaluate) && nzchar(as.character(evaluate))) {
    res_df <- .nm_agent_table(.nm_agent_path(agent, evaluate))
    scores <- nm_evaluate_benchmark(b, res_df, col = col %||% "normalised")
  }
  meta <- c(list(family = b$family), b$metadata)
  text <- .nm_benchmark_reading(b$df, metadata = meta, scores = scores)
  if (!is.null(out_dir) && nzchar(as.character(out_dir))) {
    dest <- .nm_agent_path(agent, out_dir, must_exist = FALSE)
    dir.create(dest, recursive = TRUE, showWarnings = FALSE)
    data.table::fwrite(b$df, file.path(dest, "benchmark.csv"))
    data.table::fwrite(b$truth, file.path(dest, "truth.csv"))
    .nm_write_json(file.path(dest, "metadata.json"), meta)
    if (!is.null(scores)) .nm_write_json(file.path(dest, "scores.json"), scores)
    text <- paste0(text, sprintf("\nWrote benchmark: %s", dest))
  }
  text
}

.nm_agent_make_met_features <- function(agent, input_path, include_memory = FALSE,
                                        include_stability = FALSE, upper_temp_col = NULL,
                                        upper_height_m = NULL, net_lw_col = NULL,
                                        group_col = NULL, residence_tau_hours = NULL,
                                        temp_unit = NULL, out_path = NULL) {
  df <- .nm_agent_table(.nm_agent_path(agent, input_path))
  out <- nm_add_met_physics_features(
    df,
    temp_unit = temp_unit %||% "auto",
    include_memory = isTRUE(include_memory),
    residence_tau_hours = residence_tau_hours,
    group_col = group_col,
    include_stability = isTRUE(include_stability),
    upper_temp_col = upper_temp_col,
    upper_height_m = upper_height_m %||% 100,
    net_lw_col = net_lw_col
  )
  .nm_agent_save_optional_csv(agent, out, out_path, "met features table", .nm_met_features_reading(out))
}

.nm_agent_invert_multisite <- function(agent, footprints, series, date_col = NULL, unit_col = NULL,
                                       value_col = NULL, region_cols = NULL, spatial_alpha = NULL,
                                       spatial_scale_km = NULL, n_bootstrap = NULL, seed = NULL,
                                       out_dir = NULL) {
  if (!is.list(footprints) || is.null(names(footprints)) || !length(footprints)) {
    stop("give at least one site -> footprint table path in footprints", call. = FALSE)
  }
  fp_by_site <- lapply(footprints, function(p) .nm_agent_table(.nm_agent_path(agent, as.character(p))))
  names(fp_by_site) <- names(footprints)
  ser_df <- .nm_agent_table(.nm_agent_path(agent, series))
  ucol <- unit_col %||% intersect(c("site", "ID", "code", "unit"), names(ser_df))[1L]
  if (!is.null(ucol) && !is.na(ucol) && ucol %in% names(ser_df)) {
    ser_by_site <- split(ser_df, as.character(ser_df[[ucol]]))
  } else if (length(fp_by_site) == 1L) {
    ser_by_site <- stats::setNames(list(ser_df), names(fp_by_site))
  } else {
    stop("multi-site series table needs unit_col (e.g. 'site', 'ID', 'code')", call. = FALSE)
  }
  res <- nm_invert_multisite_footprints(
    footprints_by_site = fp_by_site,
    series_by_site = ser_by_site,
    value_col = value_col,
    date_col = date_col %||% "date",
    region_cols = .nm_names(region_cols),
    spatial_alpha = spatial_alpha %||% 0,
    spatial_scale_km = spatial_scale_km %||% 100,
    n_bootstrap = as.integer(n_bootstrap %||% 200L),
    seed = as.integer(seed %||% 7654321L)
  )
  summary_obj <- list(
    n_obs = res$n_obs, alpha = res$alpha, spatial_alpha = res$spatial_alpha,
    r2 = res$r2, rmse = res$rmse, intercepts = as.list(res$intercepts)
  )
  text <- .nm_inversion_reading(summary_obj, site_metrics = res$site_metrics, regions = res$regions)
  if (!is.null(out_dir) && nzchar(as.character(out_dir))) {
    dest <- .nm_agent_path(agent, out_dir, must_exist = FALSE)
    dir.create(dest, recursive = TRUE, showWarnings = FALSE)
    .nm_write_json(file.path(dest, "summary.json"), summary_obj)
    data.table::fwrite(res$site_metrics, file.path(dest, "site_metrics.csv"))
    data.table::fwrite(res$regions, file.path(dest, "regions.csv"))
    data.table::fwrite(res$contributions, file.path(dest, "contributions.csv"))
    text <- paste0(text, sprintf("\nWrote inversion: %s", dest))
  }
  text
}

.nm_agent_audit_mediation <- function(agent, target, data = NULL, example = NULL, temp_col = "t2m",
                                      dispersion_vars = NULL, heating_base_c = NULL,
                                      include_warm_kink = FALSE, cooling_base_c = 24,
                                      smooth_degree = 1, log_transform = FALSE,
                                      switch_dates = NULL, rdd_window_days = 14) {
  df <- .nm_agent_table(.nm_agent_source(agent, data, example))
  res <- nm_audit_thermal_mediation(
    df, target = target, temp_col = temp_col %||% "t2m",
    dispersion_vars = .nm_names(dispersion_vars),
    heating_base_c = heating_base_c,
    include_warm_kink = isTRUE(include_warm_kink),
    cooling_base_c = cooling_base_c %||% 24,
    smooth_degree = as.integer(smooth_degree %||% 1L),
    log_transform = isTRUE(log_transform),
    switch_dates = .nm_names(switch_dates),
    rdd_window_days = rdd_window_days %||% 14
  )
  .nm_mediation_reading(res)
}

.nm_agent_audit_eiv <- function(agent, path, met_path = NULL, normalised_col = "normalised",
                                observed_col = "observed", stability_proxy_cols = NULL,
                                blh_col = "blh", ws_col = "ws", temp_col = "t2m",
                                day_hours = NULL, night_hours = NULL) {
  df_norm <- .nm_agent_table(.nm_agent_path(agent, path))
  df_met <- if (!is.null(met_path) && nzchar(as.character(met_path))) {
    .nm_agent_table(.nm_agent_path(agent, met_path))
  } else {
    NULL
  }
  res <- nm_audit_diurnal_eiv(
    df_norm = df_norm, df_met = df_met,
    normalised_col = normalised_col %||% "normalised",
    observed_col = observed_col %||% "observed",
    stability_proxy_cols = .nm_names(stability_proxy_cols),
    blh_col = blh_col %||% "blh",
    ws_col = ws_col %||% "ws",
    temp_col = temp_col %||% "t2m",
    day_hours = if (is.null(day_hours)) c(13L, 14L, 15L, 16L) else as.integer(unlist(day_hours)),
    night_hours = if (is.null(night_hours)) c(22L, 23L, 0L, 1L, 2L, 3L, 4L, 5L) else as.integer(unlist(night_hours))
  )
  .nm_eiv_audit_reading(res)
}

.nm_agent_calibrate_met <- function(agent, input_path, met_col = "blh", reference_col = NULL,
                                    reference_path = NULL, conditioning_cols = NULL,
                                    model_type = "ridge", log_positive = TRUE,
                                    replace = FALSE, out_path = NULL) {
  df <- .nm_agent_table(.nm_agent_path(agent, input_path))
  ref_df <- if (!is.null(reference_path) && nzchar(as.character(reference_path))) {
    .nm_agent_table(.nm_agent_path(agent, reference_path))
  } else {
    NULL
  }
  res <- nm_calibrate_met_errors(
    df = df, met_col = met_col %||% "blh", reference_col = reference_col,
    reference_df = ref_df, conditioning_cols = .nm_names(conditioning_cols),
    model_type = model_type %||% "ridge", log_positive = isTRUE(log_positive),
    replace = isTRUE(replace)
  )
  .nm_agent_save_optional_csv(agent, res$df, out_path, "calibrated table", .nm_calibration_reading(res))
}

.nm_agent_fuse_blh <- function(agent, input_path, blh_col = "blh", proxy_cols = NULL,
                               ws_col = "ws", temp_col = "t2m", model_type = "ridge",
                               kalman_tau_hours = 4, day_noise_fraction = 0.15,
                               night_noise_ratio = NULL, replace = FALSE,
                               output_col = NULL, out_path = NULL) {
  df <- .nm_agent_table(.nm_agent_path(agent, input_path))
  res <- nm_fuse_latent_blh(
    df = df, blh_col = blh_col %||% "blh", proxy_cols = .nm_names(proxy_cols),
    ws_col = ws_col %||% "ws", temp_col = temp_col %||% "t2m",
    model_type = model_type %||% "ridge",
    kalman_tau_hours = as.numeric(kalman_tau_hours %||% 4),
    day_noise_fraction = as.numeric(day_noise_fraction %||% 0.15),
    night_noise_ratio = night_noise_ratio,
    output_col = output_col, replace = isTRUE(replace)
  )
  .nm_agent_save_optional_csv(agent, res$df, out_path, "fused BLH table", .nm_blh_reading(res))
}

.nm_agent_cutoff_of <- function(job) {
  script <- file.path(job$folder, "job.R")
  if (!file.exists(script)) return(NULL)
  text <- paste(readLines(script, warn = FALSE), collapse = "\n")
  m <- regmatches(text, regexpr("cutoff_date = \"[^\"]+\"", text))
  if (length(m)) sub("cutoff_date = \"([^\"]+)\"", "\\1", m) else NULL
}

.nm_agent_readings_of <- function(agent, job) {
  folder <- job$folder
  kind <- job$kind
  if (kind == "do_all" && file.exists(file.path(folder, "run.rds"))) {
    return(.nm_agent_read_run(agent, file.path(folder, "run.rds")))
  }
  if (kind == "scm_all") {
    out <- file.path(folder, "scm_all.csv")
    if (!file.exists(out)) return("")
    return(.nm_scm_all_reading(.nm_agent_table(out)))
  }
  if (kind == "staggered") {
    out <- file.path(folder, "staggered.csv")
    if (!file.exists(out)) return("")
    return(.nm_staggered_reading(.nm_agent_table(out)))
  }
  if (kind == "placebo_space") {
    rds <- file.path(folder, "placebo_space.rds")
    if (!file.exists(rds)) return("")
    return(.nm_placebo_space_reading(.nm_read_rds(rds), .nm_agent_cutoff_of(job)))
  }
  if (kind == "placebo_time") {
    rds <- file.path(folder, "placebo_time.rds")
    if (!file.exists(rds)) return("")
    return(.nm_placebo_time_reading(.nm_read_rds(rds), .nm_agent_cutoff_of(job)))
  }
  if (kind == "uncertainty") {
    out <- file.path(folder, "uncertainty.csv")
    if (!file.exists(out)) return("")
    return(.nm_uncertainty_reading(.nm_agent_table(out), .nm_agent_cutoff_of(job)))
  }
  if (kind == "loo") {
    out <- file.path(folder, "loo_stability.csv")
    if (!file.exists(out)) return("")
    return(.nm_loo_reading(.nm_agent_table(out)))
  }
  if (kind == "decomp_unc") {
    out <- file.path(folder, "uncertainty_decomp_summary.csv")
    if (!file.exists(out)) return("")
    return(.nm_decomp_unc_reading(.nm_agent_table(out)))
  }
  out <- file.path(folder, .NM_AGENT_OUTPUTS[[kind]] %||% "")
  if (!file.exists(out) || dir.exists(out)) return("")
  .nm_agent_read_result(agent, out, kind, cutoff = .nm_agent_cutoff_of(job))
}

.nm_read_rds <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) NULL)
}

.nm_agent_job_status <- function(agent, job_id) {
  store <- agent$store
  .nm_job_pump(store)
  job <- .nm_job_status(store, job_id)
  lines <- c(
    paste0(
      sprintf("Job %s (%s%s): %s", job$id, job$kind,
              if (nzchar(job$label %||% "")) paste0(", ", job$label) else "", job$state),
      if (!is.null(job$elapsed_s)) sprintf(" after %s s", job$elapsed_s) else "",
      if (isTRUE(job$ahead > 0)) sprintf(", %d ahead of it", job$ahead) else "",
      "."
    ),
    sprintf("Command (run from %s): %s", job$folder, job$command)
  )
  if (job$state == "failed") {
    err <- trimws(.nm_job_text(store, job_id, "stderr.txt", tail = 3000))
    out <- trimws(.nm_job_text(store, job_id, "stdout.txt", tail = 1500))
    said <- if (nzchar(err)) err else if (nzchar(out)) out else "(nothing printed)"
    lines <- c(lines, "", "It failed. Its last output:", .nm_cut(said))
  } else if (job$state == "done") {
    lines <- c(lines, "", "Files:", paste0("  ", unlist(job$files)))
    said <- tryCatch(.nm_agent_readings_of(agent, job), error = function(e) {
      sprintf("(could not read its output: %s)", conditionMessage(e))
    })
    if (nzchar(said)) lines <- c(lines, "", said)
  } else if (job$state == "running") {
    tail <- trimws(.nm_job_text(store, job_id, "stderr.txt", tail = 600))
    if (nzchar(tail)) lines <- c(lines, "", "Latest log lines:", tail)
  }
  paste(lines, collapse = "\n")
}

.nm_agent_cancel_job <- function(agent, job_id) {
  job <- .nm_job_cancel(agent$store, job_id)
  sprintf("Job %s: %s.", job$id, job$state)
}

.nm_agent_list_jobs <- function(agent, limit = 20) {
  .nm_job_pump(agent$store)
  ids <- rev(.nm_job_ids(agent$store))
  ids <- utils::head(ids, max(1, as.integer(limit %||% 20)))
  if (!length(ids)) return("No jobs yet.")
  rows <- lapply(ids, function(id) {
    job <- .nm_job_status(agent$store, id)
    list(id, job$kind, job$state, if (nzchar(job$label %||% "")) job$label else substr(job$command, 1, 60))
  })
  .nm_text_table(c("id", "kind", "state", "label / command"), rows)
}

# -- results ------------------------------------------------------------------------

#' A saved do-all run (`run.rds`), with its model put back from the folder saved
#' beside it (`run_model/`).
#' @noRd
.nm_agent_run <- function(agent, run) {
  p <- .nm_agent_path(agent, if (grepl("\\.rds$", run)) run else paste0(run, ".rds"))
  r <- nm_load_run(p)
  model_dir <- paste0(sub("\\.rds$", "", p), "_model")
  if (dir.exists(model_dir)) {
    backend <- r$metadata$config$backend %||% "lightgbm"
    r$model <- nm_load_model(path = model_dir, filename = "model", backend = backend, verbose = FALSE)
  }
  r
}

.nm_agent_read_run <- function(agent, run) {
  r <- .nm_agent_run(agent, run)
  parts <- character()
  cfg <- r$metadata$config %||% list()
  said <- cfg[intersect(c("target", "covariates", "backend", "n_samples", "split_method"), names(cfg))]
  said <- said[!vapply(said, is.null, TRUE)]
  if (length(said)) parts <- c(parts, paste("Run:", jsonlite::toJSON(said, auto_unbox = TRUE)))
  if (!is.null(r$model) && !is.null(r$df_prep)) parts <- c(parts, .nm_model_reading(r$df_prep, r$model))
  if (is.data.frame(r$result)) parts <- c(parts, .nm_normalised_reading(r$result))
  paste(parts, collapse = "\n\n")
}

.nm_agent_read_result <- function(agent, path, kind, cutoff = NULL) {
  if (kind == "placebo_space") {
    return(.nm_placebo_space_reading(.nm_agent_placebo_result(agent, path), cutoff))
  }
  if (kind == "placebo_time") {
    return(.nm_placebo_time_reading(.nm_agent_placebo_result(agent, path), cutoff))
  }
  full <- .nm_agent_path(agent, path)
  parent <- dirname(full)
  if (kind == "invert_multisite") {
    if (grepl("\\.json$", full, ignore.case = TRUE)) {
      summary <- .nm_read_json(full)
      if (!is.list(summary)) stop("expected a JSON object in inversion summary", call. = FALSE)
      return(.nm_inversion_reading(
        summary,
        site_metrics = .nm_agent_optional_table(agent, file.path(parent, "site_metrics.csv")),
        regions = .nm_agent_optional_table(agent, file.path(parent, "regions.csv"))
      ))
    }
    return(.nm_data_reading(.nm_agent_table(full), name = basename(full)))
  }
  if (kind == "world_model") {
    return(.nm_world_model_reading(
      .nm_agent_table(full),
      .nm_agent_optional_json(agent, file.path(parent, "world_model_summary.json"))
    ))
  }
  df <- .nm_agent_table(full)
  if (kind %in% c("normalised", "do_all", "do_all_multisite")) return(.nm_normalised_reading(df))
  if (kind == "normalise_path") {
    text <- .nm_normalised_reading(df)
    side <- file.path(parent, "path_summary.txt")
    if (file.exists(side) && .nm_agent_allowed(agent, side)) {
      hdr <- trimws(paste(readLines(side, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
      if (nzchar(hdr)) text <- paste0(hdr, "\n\n", text)
    }
    return(text)
  }
  if (kind == "normalise_tracer") {
    return(.nm_tracer_reading(df, summary = .nm_agent_optional_json(agent, file.path(parent, "tracer_summary.json"))))
  }
  if (kind == "simex_deweather") {
    return(.nm_simex_reading(df, summary = .nm_agent_optional_json(agent, file.path(parent, "simex_summary.json"))))
  }
  if (kind %in% c("decomposition", "decompose", "decompose_multisite")) {
    return(.nm_decomposition_reading(df))
  }
  if (kind == "scm") {
    if (is.null(cutoff) || !nzchar(cutoff)) {
      stop("an SCM result is read against its cutoff date: give cutoff=", call. = FALSE)
    }
    return(.nm_scm_reading(df, cutoff))
  }
  if (kind == "cv") return(.nm_cv_reading(df))
  if (kind == "scm_all") return(.nm_scm_all_reading(df))
  if (kind == "staggered") return(.nm_staggered_reading(df))
  if (kind == "uncertainty") return(.nm_uncertainty_reading(df, cutoff))
  if (kind == "loo") return(.nm_loo_reading(df))
  if (kind == "decomp_unc") return(.nm_decomp_unc_reading(df))
  if (kind == "normalise_ox") return(.nm_ox_reading(df))
  if (kind == "normalise_regime") return(.nm_regime_reading(df))
  if (kind == "shapley_interactions") return(.nm_shapley_interactions_reading(df))
  if (kind == "benchmark") {
    return(.nm_benchmark_reading(
      df,
      metadata = .nm_agent_optional_json(agent, file.path(parent, "metadata.json")),
      scores = .nm_agent_optional_json(agent, file.path(parent, "scores.json"))
    ))
  }
  if (kind == "met_features") return(.nm_met_features_reading(df))
  if (kind == "events") return(.nm_events_reading(df))
  if (kind == "rolling") return(.nm_rolling_reading(df))
  if (kind == "pdp") return(.nm_pdp_reading(df))
  stop(paste(
    "kind is normalised, decomposition, scm, cv, scm_all, staggered, placebo_space,",
    "placebo_time, uncertainty, loo, decomp_unc, normalise_ox, normalise_regime,",
    "normalise_path, normalise_tracer, simex_deweather, shapley_interactions,",
    "benchmark, met_features, invert_multisite, events, world_model, rolling or pdp"
  ), call. = FALSE)
}

#' One of the figures in .NM_AGENT_FIGURES: its caption and the PNG's bytes.
#' @noRd
.nm_agent_figure <- function(agent, source, kind, cutoff = NULL, dpi = 100) {
  if (!kind %in% names(.NM_AGENT_FIGURES)) {
    stop(sprintf("kind is one of %s", paste(names(.NM_AGENT_FIGURES), collapse = ", ")), call. = FALSE)
  }
  from_run <- kind %in% c("model", "importance") || grepl("\\.rds$", source)
  if (from_run) {
    drawn <- .nm_draw_run(.nm_agent_run(agent, source), kind)
  } else {
    drawn <- .nm_draw_table(.nm_agent_table(.nm_agent_path(agent, source)), kind, cutoff)
  }
  png <- tempfile(fileext = ".png")
  on.exit(unlink(png), add = TRUE)
  ggplot2::ggsave(png, drawn$plot, width = drawn$width, height = drawn$height,
                  dpi = max(as.numeric(dpi %||% 100), 150), bg = "white")
  list(caption = drawn$caption, png = readBin(png, "raw", file.size(png)))
}

.nm_daily <- function(df, cols) {
  day <- as.Date(df$date)
  out <- stats::aggregate(df[cols], by = list(date = day), FUN = mean, na.rm = TRUE)
  out$date <- as.POSIXct(out$date)
  out
}

.nm_normalised_plot <- function(d) {
  long <- rbind(
    data.frame(date = d$date, value = d$observed, series = "observed"),
    data.frame(date = d$date, value = d$normalised, series = "normalised")
  )
  long$series <- factor(long$series, c("observed", "normalised"))
  ggplot2::ggplot(long, ggplot2::aes(.data$date, .data$value, colour = .data$series,
                                     linewidth = .data$series, alpha = .data$series)) +
    ggplot2::geom_line() +
    ggplot2::scale_colour_manual(values = c(observed = nm_colours[["observed"]],
                                            normalised = nm_colours[["modelled"]]), name = NULL) +
    ggplot2::scale_linewidth_manual(values = c(observed = .pt_lw(0.8), normalised = .pt_lw(1.2)),
                                    guide = "none") +
    ggplot2::scale_alpha_manual(values = c(observed = 0.6, normalised = 1), guide = "none") +
    ggplot2::scale_x_datetime(expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = NULL) +
    nm_theme_normet() +
    ggplot2::theme(legend.position = "top", legend.justification = "right")
}

.nm_draw_run <- function(run, kind) {
  if (kind == "normalised") {
    d <- .nm_daily(.nm_reading_dated(run$result), c("observed", "normalised"))
    return(list(plot = .nm_normalised_plot(d), width = 6.5, height = 3.2,
                caption = "Observed and meteorologically normalised series (daily means)."))
  }
  if (kind == "model") {
    test <- run$df_prep[run$df_prep$set == "testing", , drop = FALSE]
    if (!nrow(test)) test <- run$df_prep
    pred <- nm_predict(run$model, test)
    d <- data.frame(observed = test$value, predicted = as.numeric(pred))
    lim <- range(c(d$observed, d$predicted), na.rm = TRUE)
    plot <- ggplot2::ggplot(d, ggplot2::aes(.data$observed, .data$predicted)) +
      ggplot2::geom_point(size = 0.6, alpha = 0.35, colour = nm_colours[["observed"]], stroke = 0) +
      ggplot2::geom_abline(slope = 1, intercept = 0, colour = nm_colours[["ink"]],
                           linewidth = .pt_lw(0.7), linetype = "dashed") +
      ggplot2::coord_equal(xlim = lim, ylim = lim) +
      nm_theme_normet()
    return(list(plot = plot, width = 4.5, height = 4.2, caption = sprintf(
      "Observed against predicted on %s held-out rows; dashed: 1:1.", .nm_count(nrow(test)))))
  }
  if (kind == "importance") {
    fi <- tryCatch(nm_feature_importance(run$model), error = function(e) NULL)
    if (!is.data.frame(fi) || !nrow(fi)) stop("this run's model does not report feature importance", call. = FALSE)
    fi <- fi[order(-fi$relative_importance), , drop = FALSE][seq_len(min(15, nrow(fi))), ]
    fi$variable <- factor(fi$variable, rev(fi$variable))
    plot <- ggplot2::ggplot(fi, ggplot2::aes(.data$relative_importance, .data$variable)) +
      ggplot2::geom_col(fill = nm_colours[["component"]], width = 0.65) +
      ggplot2::labs(x = NULL, y = NULL) +
      nm_theme_normet() +
      ggplot2::theme(axis.ticks.y = ggplot2::element_blank())
    return(list(plot = plot, width = 6.5, height = 3.2, caption = "The model's feature importance (largest 15)."))
  }
  .nm_draw_table(run$result, kind, NULL)
}

.nm_draw_table <- function(df, kind, cutoff) {
  df <- .nm_reading_dated(df)
  if (kind == "normalised") {
    return(list(plot = .nm_normalised_plot(.nm_daily(df, c("observed", "normalised"))),
                width = 6.5, height = 3.2,
                caption = "Observed and meteorologically normalised series (daily means)."))
  }
  if (kind == "decomposition") {
    cols <- setdiff(names(df)[vapply(df, is.numeric, TRUE)], "date")
    long <- do.call(rbind, lapply(cols, function(c) data.frame(date = df$date, value = df[[c]], component = c)))
    long$component <- factor(long$component, cols)
    plot <- ggplot2::ggplot(long, ggplot2::aes(.data$date, .data$value)) +
      ggplot2::geom_line(linewidth = .pt_lw(0.6), colour = nm_colours[["component"]]) +
      ggplot2::facet_grid(component ~ ., scales = "free_y", switch = "y") +
      ggplot2::scale_x_datetime(expand = c(0, 0)) +
      ggplot2::labs(x = NULL, y = NULL) +
      nm_theme_normet() +
      ggplot2::theme(strip.placement = "outside")
    return(list(plot = plot, width = 8, height = 1.4 * max(length(cols), 1) + 0.6,
                caption = sprintf("The decomposition's %d components.", length(cols))))
  }
  if (kind == "scm") {
    long <- rbind(
      data.frame(date = df$date, value = df$observed, series = "treated (observed)"),
      data.frame(date = df$date, value = df$synthetic, series = "synthetic control")
    )
    long$series <- factor(long$series, c("treated (observed)", "synthetic control"))
    plot <- ggplot2::ggplot(long, ggplot2::aes(.data$date, .data$value, colour = .data$series,
                                               linetype = .data$series)) +
      ggplot2::geom_line(linewidth = .pt_lw(1.2), na.rm = TRUE) +
      ggplot2::scale_colour_manual(values = c(nm_colours[["observed"]], nm_colours[["modelled"]]), name = NULL) +
      ggplot2::scale_linetype_manual(values = c("solid", "dashed"), name = NULL) +
      ggplot2::labs(x = NULL, y = NULL) +
      nm_theme_normet() +
      ggplot2::theme(legend.position = "top", legend.justification = "left")
    if (!is.null(cutoff) && nzchar(cutoff)) {
      plot <- plot + ggplot2::geom_vline(xintercept = as.POSIXct(as.character(cutoff), tz = "UTC"),
                                         colour = nm_colours[["ink"]], linetype = "dotted",
                                         linewidth = .pt_lw(0.7))
    }
    return(list(plot = plot, width = 6.5, height = 3.2, caption = paste0(
      "The treated unit and its synthetic control",
      if (!is.null(cutoff) && nzchar(cutoff)) sprintf("; dotted: %s.", cutoff) else "."
    )))
  }
  stop(sprintf("a '%s' figure is drawn from a run (run.rds)", kind), call. = FALSE)
}

.nm_agent_write_report <- function(agent, run, out = NULL) {
  r <- .nm_agent_run(agent, run)
  base <- sub("\\.rds$", "", run)
  target <- .nm_agent_path(agent, out %||% paste0(base, "_report.html"), must_exist = FALSE)
  path <- nm_generate_html(r, target)
  sprintf("Wrote %s.", path %||% target)
}
