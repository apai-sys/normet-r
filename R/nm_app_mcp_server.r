# normet as an MCP server, over stdio
#
# Ported from Python normet mcp_server.py (normet-mcp): the same tools, prompts and
# resources, by the same names, served by R with no SDK -- MCP's JSON-RPC, one
# message a line on stdin and stdout.

NULL

.NM_MCP_INSTRUCTIONS <- paste(
  "normet removes the effect of weather from air-quality time series (meteorological",
  "normalisation, or de-weathering) and estimates the effect of interventions with",
  "synthetic control. This is normet's R package.",
  "",
  "Work as an analyst's assistant, in this order: look at the data (normet_inspect_data,",
  "with the target), train a model and normalise (normet_start_do_all), read how well the",
  "model predicts the held-out rows and what the normalised series shows (normet_job_status",
  "once the job is done, or normet_read_run), then decompose (normet_start_decompose) or,",
  "for a panel of sites and an intervention date, run a synthetic control (normet_start_scm).",
  "",
  "Jobs return an id at once; ask normet_job_status until the job has ended. A job is an R",
  "script (job.R in its folder), which runs again as it is.",
  "",
  "Where you help most is choosing what to model and judging the result. Recommend, with",
  "your reasons and how sure you are; the user decides.",
  "- The predictors: propose the target and the meteorological covariates from the table's",
  "  readings (roles, missing values, correlation with the target), say what you left out",
  "  and why, and ask the user to confirm before starting a job.",
  "- The model: judge it on the 'testing' rows (R2, RMSE, FAC2); say plainly where it is",
  "  weak, and what would test it further (normet_start_cv).",
  "- The result: describe what the normalised series and its meteorological part show,",
  "  by year or month as the reading gives them; do not claim a trend or a cause the",
  "  numbers do not show. A trend is what normet_trend says (Mann-Kendall, Theil-Sen",
  "  slope, the block-bootstrap-corrected p where the record is autocorrelated):",
  "  quote the corrected p it names, not the classical one.",
  "- A synthetic control: propose the treated unit, the cutoff and the donor pool; judge",
  "  the pre-period fit before reading the effect. normet_start_scm's backend chooses",
  "  the estimator ('scm' the default, 'ascm', 'sdid', 'abadie', 'robust', 'mcnnm', 'did',",
  "  'mlscm', 'bayesian', 'deweathered', 'transport', 'jepa'); the diagnostics",
  "  (normet_scm_diagnostics) and the placebo tests (normet_start_placebo_space,",
  "  normet_start_placebo_time) say whether the effect holds up. For several treated units",
  "  with their own cutoffs, normet_start_scm_staggered. For causal-physics checks,",
  "  use normet_audit_mediation and normet_audit_eiv.",
  "Quote normet's numbers as the tools give them; do not compute or invent others.",
  sep = "\n"
)

.NM_MCP_WORKFLOW <- paste(
  "De-weathering %s with normet:",
  "",
  "1. normet_inspect_data with the target: the table's span and step, gaps, each column's",
  "   role, missing values and correlation with the target. PROPOSE the covariates",
  "   (meteorological columns) with your reasons; ask the user to confirm.",
  "2. normet_start_do_all with the confirmed target and covariates. Watch it with",
  "   normet_job_status.",
  "3. Read the model's fit on the 'testing' rows and the normalised series' means by year or",
  "   month. Say what they show and where the model is weak. normet_figure draws them.",
  "4. If the user wants the change split by time scale or by meteorological variable,",
  "   normet_start_decompose (method 'emission' or 'meteorology').",
  "5. If the user asks whether the tested series is increasing or decreasing and how fast,",
  "   normet_trend on the result table (its emi_total or met_total).",
  "6. normet_write_report for the run.",
  "",
  "Quote numbers only as the tools give them.",
  sep = "\n"
)

#' The protocol versions this server speaks, newest first.
#' @noRd
.NM_MCP_VERSIONS <- c("2025-06-18", "2025-03-26", "2024-11-05")

#' Focused core tool subset exposed when `toolset = "core"`.
#' @noRd
.NM_MCP_CORE_TOOLS <- c(
  "normet_list_examples",
  "normet_inspect_data",
  "normet_start_do_all",
  "normet_start_decompose",
  "normet_start_scm",
  "normet_start_cv",
  "normet_job_status",
  "normet_cancel_job",
  "normet_list_jobs",
  "normet_read_run",
  "normet_read_result",
  "normet_trend",
  "normet_figure",
  "normet_write_report"
)

.nm_obj <- function(x = list()) if (length(x)) x else structure(list(), names = character())

.p_str <- function(d) list(type = "string", description = d)
.p_strs <- function(d) list(type = "array", items = list(type = "string"), description = d)
.p_int <- function(d) list(type = "integer", description = d)
.p_ints <- function(d) list(type = "array", items = list(type = "integer"), description = d)
.p_num <- function(d) list(type = "number", description = d)
.p_nums <- function(d) list(type = "array", items = list(type = "number"), description = d)
.p_bool <- function(d) list(type = "boolean", description = d)
.p_obj <- function(d) list(type = "object", description = d)
.p_str_or_num <- function(d) list(type = c("string", "number"), description = d)
.p_int_or_str <- function(d) list(type = c("integer", "string"), description = d)
.p_bg <- function(d) list(type = c("number", "string", "object"), description = d)

.nm_tool <- function(name, description, fn, properties = list(), required = character()) {
  list(name = name, description = description, fn = fn,
       schema = list(type = "object", properties = .nm_obj(properties), required = I(required)))
}

.nm_validate_toolset <- function(toolset) {
  if (!is.character(toolset) || length(toolset) != 1L || is.na(toolset) ||
      !toolset %in% c("all", "core")) {
    stop(sprintf("unknown toolset '%s'; expected 'all' or 'core'",
                 paste(as.character(toolset), collapse = ", ")), call. = FALSE)
  }
  toolset
}

#' normet's tools: name, description, input schema and what each calls.
#' @noRd
.nm_mcp_tools <- function(toolset = "all") {
  toolset <- .nm_validate_toolset(toolset)
  data_props <- list(
    example = .p_str("An example's name (normet_list_examples)."),
    data = .p_str("Path of a CSV/Parquet/Feather table with a 'date' column.")
  )
  label <- list(label = .p_str("A label to know the job by."))
  tools <- list(
    .nm_tool("normet_list_examples",
             "The example tables normet ships, with what each is for. Give a tool example=<name> to use one.",
             .nm_agent_list_examples),
    .nm_tool("normet_inspect_data", paste(
      "A table before anything is fitted: rows and columns, the dates' span, usual step and",
      "missing timestamps, whether it is a panel of units, and each numeric column's role",
      "(pollutant, met, other -- read from its name), missing values, range and, with",
      "target=<column>, its correlation with the target. Give example=<name> or data=<path of",
      "a CSV/Parquet/Feather table with a 'date' column>."
    ), .nm_agent_inspect_data, c(data_props, list(target = .p_str("The column to be modelled.")))),
    .nm_tool("normet_start_do_all", paste(
      "Start a job: train a model of `target` on `covariates` (the user's choice; normet adds",
      "the time features itself) and normalise it by resampling the meteorology",
      "(`resample_vars`, all covariates by default) n_samples times (normet's default 300).",
      "Supports `normalise_method` ('standard' or 'dml'), `method` ('auto', 'fast',",
      "'quantized', 'exact', 'mc'), `n_strata`, `control_variates`, `block_mode`",
      "('independent' or 'markov'), `block_hours`, `dml_cutoff_days`, `log_transform`,",
      "`paired`, and `n_cores`. backend: 'lightgbm' (the default) or 'h2o' (H2O AutoML;",
      "needs Java); split_method: 'random', 'ts', 'month_ts', 'season_ts'; train_fraction:",
      "share of rows trained on (0.75). Writes normalised.csv and the run (run.rds, its model",
      "in run_model/); poll normet_job_status, which reads them once done."
    ), .nm_agent_start_do_all, c(list(
      target = .p_str("The column to model."),
      covariates = .p_strs("The predictor columns (meteorology).")
    ), data_props, list(
      resample_vars = .p_strs("The covariates resampled to normalise (all by default)."),
      backend = .p_str("'lightgbm' or 'h2o'."),
      n_samples = .p_int("Resamples of the meteorology (300)."),
      split_method = .p_str("'random', 'ts', 'month_ts' or 'season_ts'."),
      train_fraction = .p_num("Share of rows trained on (0.75)."),
      seed = .p_int("Random seed."),
      normalise_method = .p_str("'standard' (default) or 'dml'."),
      method = .p_str("Integration method: 'auto', 'fast', 'quantized', 'exact', or 'mc'."),
      n_strata = .p_int("Quantization strata (>= 2) for fast/quantized integration."),
      control_variates = .p_bool("Use control variates to reduce Monte Carlo variance."),
      block_mode = .p_str("Block resampling mode: 'independent' or 'markov'."),
      block_hours = .p_int("Block length in hours for temporal block resampling."),
      dml_cutoff_days = .p_num("Temporal cutoff in days for DML orthogonalisation."),
      log_transform = .p_bool("Model on log scale before back-transforming."),
      paired = .p_bool("Use paired factual/counterfactual meteorological draws."),
      n_cores = .p_int("Number of CPU cores for training/normalisation.")
    ), label), c("target", "covariates")),
    .nm_tool("normet_start_decompose", paste(
      "Start a job: decompose `target`. method 'emission' splits the normalised series into",
      "time scales (trend, seasonal, weekly, diurnal); 'meteorology' splits observed -",
      "normalised into each meteorological variable's part. Trains its own model on",
      "`covariates`. Writes decomposition.csv; poll normet_job_status."
    ), .nm_agent_start_decompose, c(list(
      target = .p_str("The column to model."),
      covariates = .p_strs("The predictor columns (meteorology)."),
      method = .p_str("'emission' (default) or 'meteorology'.")
    ), data_props, list(
      backend = .p_str("'lightgbm' or 'h2o'."),
      n_samples = .p_int("Resamples of the meteorology."),
      seed = .p_int("Random seed.")
    ), label), c("target", "covariates")),
    .nm_tool("normet_start_scm", paste(
      "Start a job: a synthetic control of the `treated` unit from the donor pool (`donors`,",
      "every other unit by default) in a panel (one row per unit and date: date_col 'date',",
      "unit_col 'ID', outcome_col 'value' by default; the scm example uses unit_col='code',",
      "outcome_col='NO2_dw'), and its effect after `cutoff` (YYYY-MM-DD). backend chooses",
      "the estimator: 'scm' (default), 'ascm' (augmented SCM), 'sdid' (synthetic DiD),",
      "'abadie' (classic simplex SCM), 'robust' (HSVT-denoised), 'mcnnm' (matrix completion),",
      "'did' (difference-in-differences), 'mlscm' (machine learning, exploratory), 'bayesian'",
      "(Bayesian SCM), 'deweathered' (joint deweathering + SCM using `covariates` and",
      "`resample_vars`), 'transport' (spillover-adjusted SCM using `spillover_exposure`), or",
      "'jepa' (latent meteorological SCM using `covariates`). Writes scm.csv; poll",
      "normet_job_status, which reads the pre-period fit and the effect."
    ), .nm_agent_start_scm, c(list(
      treated = .p_str("The treated unit."),
      cutoff = .p_str("The intervention date, YYYY-MM-DD.")
    ), data_props, list(
      donors = .p_strs("The donor units (every other unit by default)."),
      date_col = .p_str("The date column ('date')."),
      unit_col = .p_str("The unit column ('ID')."),
      outcome_col = .p_str("The outcome column ('value')."),
      backend = .p_str("'scm', 'ascm', 'sdid', 'abadie', 'robust', 'mcnnm', 'did', 'mlscm', 'bayesian', 'deweathered', 'transport', or 'jepa'."),
      covariates = .p_strs("Meteorological covariates (for 'deweathered' or 'jepa' backends)."),
      resample_vars = .p_strs("Covariates to resample (for 'deweathered' backend)."),
      spillover_exposure = .p_str("Exposure column name in the table (for 'transport' backend).")
    ), label), c("treated", "cutoff")),
    .nm_tool("normet_start_scm_all", paste(
      "Start a job: a synthetic control for every unit in the panel in turn (each with the",
      "others as donors) at the common `cutoff` -- the reference distribution a treated",
      "unit's effect is judged against. backend 'scm' (the default) or 'mlscm'. Writes",
      "scm_all.csv; poll normet_job_status."
    ), .nm_agent_start_scm_all, c(list(
      cutoff = .p_str("The intervention date, YYYY-MM-DD.")
    ), data_props, list(
      donors = .p_strs("The donor pool (every other unit by default)."),
      date_col = .p_str("The date column ('date')."),
      unit_col = .p_str("The unit column ('ID')."),
      outcome_col = .p_str("The outcome column ('value')."),
      backend = .p_str("'scm' or 'mlscm'.")
    ), label), "cutoff"),
    .nm_tool("normet_start_scm_staggered", paste(
      "Start a job: a staggered design -- several `treated_units`, each with its own cutoff",
      "(`cutoff_dates`, aligned with the units or a named unit->date mapping), each fitted",
      "with the other treated units kept out of its donor pool. One row per unit with its",
      "pre-period fit, effect and placebo p-value, then pooled 'mean' and 'median' rows.",
      "Writes staggered.csv; poll normet_job_status."
    ), .nm_agent_start_scm_staggered, c(list(
      treated_units = .p_strs("The treated units."),
      cutoff_dates = .p_strs("Their cutoff dates, YYYY-MM-DD, aligned with treated_units.")
    ), data_props, list(
      donors = .p_strs("The donor pool (every non-treated unit by default)."),
      date_col = .p_str("The date column ('date')."),
      unit_col = .p_str("The unit column ('ID')."),
      outcome_col = .p_str("The outcome column ('value')."),
      backend = .p_str("The SCM backend ('scm' the default)."),
      post_agg = .p_str("'mean' (the default) or 'sum'.")
    ), label), c("treated_units", "cutoff_dates")),
    .nm_tool("normet_start_placebo_space", paste(
      "Start a job: the placebo-in-space test of an SCM -- each donor in turn takes the",
      "`treated` unit's role at `cutoff`, and the p-value is the share of the placebo",
      "effects at least as extreme as the treated effect. Writes placebo_space.csv (the",
      "treated effect) and the full result; poll normet_job_status, which reads the",
      "p-value."
    ), .nm_agent_start_placebo_space, c(list(
      treated = .p_str("The treated unit."),
      cutoff = .p_str("The intervention date, YYYY-MM-DD.")
    ), data_props, list(
      donors = .p_strs("The donor units (every other unit by default)."),
      date_col = .p_str("The date column ('date')."),
      unit_col = .p_str("The unit column ('ID')."),
      outcome_col = .p_str("The outcome column ('value')."),
      backend = .p_str("The SCM backend ('scm' the default)."),
      post_agg = .p_str("'mean' (the default) or 'sum'.")
    ), label), c("treated", "cutoff")),
    .nm_tool("normet_start_placebo_time", paste(
      "Start a job: the placebo-in-time test of an SCM -- the cutoff shifted to fake",
      "positions before the true `cutoff` (`min_pre_period` dates of pre-period, one every",
      "`placebo_every` dates), the p-value the share of those effects at least as extreme",
      "as the treated effect. Writes placebo_time.csv and the full result; poll",
      "normet_job_status, which reads the p-value."
    ), .nm_agent_start_placebo_time, c(list(
      treated = .p_str("The treated unit."),
      cutoff = .p_str("The intervention date, YYYY-MM-DD.")
    ), data_props, list(
      donors = .p_strs("The donor units (every other unit by default)."),
      date_col = .p_str("The date column ('date')."),
      unit_col = .p_str("The unit column ('ID')."),
      outcome_col = .p_str("The outcome column ('value')."),
      backend = .p_str("The SCM backend ('scm' the default)."),
      post_agg = .p_str("'mean' (the default) or 'sum'."),
      min_pre_period = .p_int(paste(
        "Minimum pre-period before a fake cutoff, in observations (dates), not days;",
        "lower it for monthly data (30).")),
      placebo_every = .p_int("Step between fake cutoffs, in observations (7).")
    ), label), c("treated", "cutoff")),
    .nm_tool("normet_start_uncertainty_bands", paste(
      "Start a job: uncertainty bands on an SCM's effect by `method` -- 'jackknife' (the",
      "default: each donor held out in turn) or 'bootstrap' (`b` replications of donor",
      "subsamples of `donor_frac`, optionally in `time_block_days`-day blocks). Writes",
      "uncertainty.csv with the effect and its lower/upper bound; poll normet_job_status."
    ), .nm_agent_start_uncertainty_bands, c(list(
      treated = .p_str("The treated unit."),
      cutoff = .p_str("The intervention date, YYYY-MM-DD.")
    ), data_props, list(
      donors = .p_strs("The donor units (every other unit by default)."),
      date_col = .p_str("The date column ('date')."),
      unit_col = .p_str("The unit column ('ID')."),
      outcome_col = .p_str("The outcome column ('value')."),
      backend = .p_str("The SCM backend ('scm' the default)."),
      method = .p_str("'jackknife' (the default) or 'bootstrap'."),
      b = .p_int("Bootstrap replications (200)."),
      seed = .p_int("Random seed."),
      donor_frac = .p_num("Share of donors per bootstrap replication (0.8)."),
      time_block_days = .p_int("Bootstrap block length in days (simple sampling when omitted)."),
      ci_level = .p_num("Confidence level (0.95).")
    ), label), c("treated", "cutoff")),
    .nm_tool("normet_start_loo_stability", paste(
      "Start a job: leave-one-donor-out weight stability of an SCM -- the fit refit with",
      "each donor held out, the drift of the remaining weights and the shift of the",
      "effect. Writes loo_stability.csv; poll normet_job_status."
    ), .nm_agent_start_loo_stability, c(list(
      treated = .p_str("The treated unit."),
      cutoff = .p_str("The intervention date, YYYY-MM-DD.")
    ), data_props, list(
      donors = .p_strs("The donor units (every other unit by default)."),
      date_col = .p_str("The date column ('date')."),
      unit_col = .p_str("The unit column ('ID')."),
      outcome_col = .p_str("The outcome column ('value').")
    ), label), c("treated", "cutoff")),
    .nm_tool("normet_start_do_all_multisite", paste(
      "Start a job: do-all per site -- one model and its normalised series for each value",
      "of `site_col` in the table. Writes normalised.csv with the site column; poll",
      "normet_job_status."
    ), .nm_agent_start_do_all_multisite, c(list(
      site_col = .p_str("The site/station identifier column."),
      target = .p_str("The column to model."),
      covariates = .p_strs("The predictor columns (meteorology).")
    ), data_props, list(
      backend = .p_str("'lightgbm' (the default) or 'h2o'."),
      n_samples = .p_int("Resamples of the meteorology (300)."),
      split_method = .p_str("'random', 'ts', 'month_ts' or 'season_ts'."),
      train_fraction = .p_num("Share of rows trained on (0.75)."),
      seed = .p_int("Random seed.")
    ), label), c("site_col", "target", "covariates")),
    .nm_tool("normet_start_decompose_multisite", paste(
      "Start a job: decompose per site -- one decomposition for each value of `site_col`.",
      "method 'emission' (the default) or 'meteorology'. Writes decomposition.csv with the",
      "site column; poll normet_job_status."
    ), .nm_agent_start_decompose_multisite, c(list(
      site_col = .p_str("The site/station identifier column."),
      target = .p_str("The column to model."),
      covariates = .p_strs("The predictor columns (meteorology)."),
      method = .p_str("'emission' (the default) or 'meteorology'.")
    ), data_props, list(
      backend = .p_str("'lightgbm' (the default) or 'h2o'."),
      n_samples = .p_int("Resamples of the meteorology."),
      seed = .p_int("Random seed.")
    ), label), c("site_col", "target", "covariates")),
    .nm_tool("normet_start_decompose_uncertainty", paste(
      "Start a job: attribute a de-weathered estimate's total spread to its source --",
      "`n_models` members (each on its own seed) predict on the same `n_samples` met",
      "draws, and the per-date variance splits into weather, model form and interaction.",
      "Writes uncertainty_decomp_summary.csv (the median variance and share by source);",
      "poll normet_job_status."
    ), .nm_agent_start_decompose_uncertainty, c(list(
      target = .p_str("The column to model."),
      covariates = .p_strs("The predictor columns (meteorology).")
    ), data_props, list(
      backend = .p_str("'lightgbm' (the default) or 'h2o'."),
      n_samples = .p_int("Met resamples per member (300)."),
      n_models = .p_int("Ensemble members (10)."),
      split_method = .p_str("'ts' (the default) so only the model form varies."),
      train_fraction = .p_num("Share of rows trained on (0.75)."),
      seed = .p_int("Random seed (the shared weather seed).")
    ), label), c("target", "covariates")),
    .nm_tool("normet_scm_diagnostics", paste(
      "The diagnostics of an SCM result table (scm.csv or any table with date, observed,",
      "synthetic, effect): the pre-period fit (RMSE, MAE, R\u00b2), the post-period effect",
      "(ATT, cumulative), the donor-weight concentration and the pre-trend test -- whether",
      "the pre-period was parallel. Not a job: it reads the table at once."
    ), .nm_agent_scm_diagnostics, list(
      path = .p_str("Path of the SCM result table."),
      cutoff = .p_str("The cutoff the SCM was run with, YYYY-MM-DD.")
    ), c("path", "cutoff")),
    .nm_tool("normet_conformal_interval", paste(
      "A conformal prediction interval for the average post-period effect of an SCM result",
      "table (its effect column): the ATT with its finite-sample interval and p-value from",
      "`n_perm` sub-samples. Not a job: it reads the table at once."
    ), .nm_agent_conformal_interval, list(
      path = .p_str("Path of the SCM result table."),
      cutoff = .p_str("The cutoff the SCM was run with, YYYY-MM-DD."),
      n_perm = .p_int("Permutations (1000)."),
      ci_level = .p_num("Confidence level (0.95)."),
      seed = .p_int("Random seed.")
    ), c("path", "cutoff")),
    .nm_tool("normet_pre_trend_test", paste(
      "Whether an SCM's pre-period was parallel (its observed minus synthetic before",
      "`cutoff`): the OLS slope of the pre-period residuals with its p-value, and the",
      "RMSPE drift of the final third against the rest, with a verdict. Not a job: it",
      "reads the table at once."
    ), .nm_agent_pre_trend_test, list(
      path = .p_str("Path of the SCM result table."),
      cutoff = .p_str("The cutoff the SCM was run with, YYYY-MM-DD."),
      alpha = .p_num("Significance level for the verdict (0.05).")
    ), c("path", "cutoff")),
    .nm_tool("normet_effect_bands_space", paste(
      "Uncertainty bands on an SCM's effect from a placebo-in-space result (the",
      "placebo_space.rds a normet_start_placebo_space job saves): the effect with the",
      "placebo distribution's `level` bands, by `method` 'quantile' (the default) or",
      "'std'. Not a job: it reads the result at once."
    ), .nm_agent_effect_bands_space, list(
      path = .p_str("Path of the placebo-in-space result (placebo_space.rds or placebo_space.csv)."),
      level = .p_num("Confidence level (0.95)."),
      method = .p_str("'quantile' (the default) or 'std'.")
    ), "path"),
    .nm_tool("normet_effect_bands_time", paste(
      "Uncertainty bands on an SCM's effect from a placebo-in-time result (the",
      "placebo_time.rds a normet_start_placebo_time job saves), aligned to event time:",
      "the effect bands by `method` 'quantile' (the default) or 'std', over `horizon`",
      "event-time steps (the shortest placebo segment by default). Not a job: it reads",
      "the result at once."
    ), .nm_agent_effect_bands_time, list(
      path = .p_str("Path of the placebo-in-time result (placebo_time.rds or placebo_time.csv)."),
      level = .p_num("Confidence level (0.95)."),
      method = .p_str("'quantile' (the default) or 'std'."),
      horizon = .p_int("Event-time window length (the shortest segment by default).")
    ), "path"),
    .nm_tool("normet_start_cv", paste(
      "Start a job: time-series cross-validation of a model of `target` on `covariates` --",
      "trained on the past, scored on the next block, n_splits times (5), `gap` rows between",
      "them. Writes cv.csv; poll normet_job_status."
    ), .nm_agent_start_cv, c(list(
      target = .p_str("The column to model."),
      covariates = .p_strs("The predictor columns (meteorology).")
    ), data_props, list(
      n_splits = .p_int("Folds (5)."),
      gap = .p_int("Rows between the training rows and the scored block (0)."),
      backend = .p_str("'lightgbm' or 'h2o'.")
    ), label), c("target", "covariates")),
    .nm_tool("normet_job_status", paste(
      "Where a job is (queued, running, done, failed, cancelled). Once done: the files it",
      "wrote and normet's readings of them -- for do-all, the model's fit on the training and",
      "held-out rows, its feature importance and the normalised series' means by year or",
      "month. Jobs run one at a time, in the order started."
    ), .nm_agent_job_status, list(job_id = .p_str("The job's id.")), "job_id"),
    .nm_tool("normet_cancel_job", "Stop a job: one waiting never starts, one running is stopped.",
             .nm_agent_cancel_job, list(job_id = .p_str("The job's id.")), "job_id"),
    .nm_tool("normet_list_jobs", "The latest jobs, newest first: id, kind, state, label or command.",
             .nm_agent_list_jobs, list(limit = .p_int("How many (20)."))),
    .nm_tool("normet_read_run", paste(
      "A saved do-all run (its run.rds): what it was asked, the model's fit (nm_modStats on",
      "the training, held-out and all rows), its feature importance and the normalised series",
      "against the observed."
    ), .nm_agent_read_run, list(run = .p_str("Path of the run (run.rds).")), "run"),
    .nm_tool("normet_read_result", paste(
      "A result table or archive read as `kind` says: 'normalised', 'decomposition', 'scm'",
      "(with the `cutoff` it was run with), 'cv', 'scm_all', 'staggered', 'placebo_space',",
      "'placebo_time', 'uncertainty', 'loo', 'decomp_unc', 'normalise_ox',",
      "'normalise_regime', 'normalise_path', 'normalise_tracer', 'simex_deweather',",
      "'shapley_interactions', 'benchmark', 'met_features', 'invert_multisite', 'events',",
      "'world_model', 'rolling', or 'pdp'."
    ), .nm_agent_read_result, list(
      path = .p_str("Path of the result CSV, RDS, or JSON file."),
      kind = .p_str(paste(
        "'normalised', 'decomposition', 'scm', 'cv', 'scm_all', 'staggered',",
        "'placebo_space', 'placebo_time', 'uncertainty', 'loo', 'decomp_unc',",
        "'normalise_ox', 'normalise_regime', 'normalise_path', 'normalise_tracer',",
        "'simex_deweather', 'shapley_interactions', 'benchmark', 'met_features',",
        "'invert_multisite', 'events', 'world_model', 'rolling', or 'pdp'."
      )),
      cutoff = .p_str("An SCM result's cutoff, YYYY-MM-DD.")
    ), c("path", "kind")),
    .nm_tool("normet_trend", paste(
      "The trend test of one column of a table (a decomposition's emi_total or met_total,",
      "a normalised table's normalised, a raw table's target -- `column` names it where it",
      "has to): Mann-Kendall, Theil-Sen slope with its interval, and the block-",
      "bootstrap-corrected interval and p where the record is autocorrelated. `seasonal` is",
      "the repeating calendar period in steps of the record (24 hourly, 7 daily, 12",
      "monthly), or 'auto' to infer it, else leave it out. Run once a table is made; it is",
      "not a job."
    ), .nm_agent_trend, list(
      path = .p_str("Path of the table."),
      column = .p_str("The column (its first of emi_total, met_total, normalised, observed by default)."),
      seasonal = .p_int_or_str("The repeating calendar period in steps (24 hourly, 7 daily), or 'auto'."),
      n_bootstrap = .p_int("Bootstrap replicates (1000)."),
      seed = .p_int("Random seed."),
      name = .p_str("What the series is called in the reading.")
    ), "path"),
    .nm_tool("normet_trend_breaks", paste(
      "Whether a column's trend breaks (nm_trend_breaks): where, each segment's Theil-Sen",
      "slope with its interval, and the block-bootstrap p of the search over every",
      "candidate position -- the one to quote. `column` names the column; 'long-term' (the",
      "default) is the emission decomposition's separated long-term component (cycles",
      "already taken out, the cleaner input), 'emission' its emi_total. `segments` 2 to 4.",
      "Run once a table is made; it is not a job."
    ), .nm_agent_trend_breaks, list(
      path = .p_str("Path of the table."),
      column = .p_str("'long-term' (the default) or 'emission', or a column it has."),
      segments = .p_int("Segments searched (2)."),
      n_bootstrap = .p_int("Bootstrap replicates (500)."),
      seed = .p_int("Random seed."),
      name = .p_str("What the series is called in the reading.")
    ), "path"),
    .nm_tool("normet_figure", paste0(
      "One of normet's figures, as an image, of a run (run.rds) or a result table. kind: ",
      paste(sprintf("%s (%s)", names(.NM_AGENT_FIGURES), .NM_AGENT_FIGURES), collapse = "; "), "."
    ), .nm_agent_figure, list(
      source = .p_str("A run (run.rds) or a result table."),
      kind = .p_str(paste(names(.NM_AGENT_FIGURES), collapse = ", ")),
      cutoff = .p_str("An SCM result's cutoff, YYYY-MM-DD."),
      dpi = .p_int("Resolution (at least 150).")
    ), c("source", "kind")),
    .nm_tool("normet_write_report",
             "The HTML report of a saved do-all run, with its provenance: written beside the run, or to `out`.",
             .nm_agent_write_report, list(
               run = .p_str("Path of the run (run.rds)."),
               out = .p_str("Where to write the report.")
             ), "run"),
    .nm_tool("normet_start_normalise_ox", paste(
      "Start a job: conserved photochemical Ox = O3 + NO2 de-weathering (nm_normalise_ox_invariant).",
      "Writes ox_species.csv (plus ox_components.csv and nox_components.csv); poll normet_job_status."
    ), .nm_agent_start_normalise_ox, c(list(
      o3_col = .p_str("Ozone column name."),
      no2_col = .p_str("NO2 column name."),
      covariates = .p_strs("Meteorological predictor columns.")
    ), data_props, list(
      no_col = .p_str("Optional NO column name ('NO' by default, or 'none')."),
      resample_vars = .p_strs("Meteorological variables to resample (covariates by default)."),
      unit = .p_str("Concentration unit ('ug_m3' or 'ppb')."),
      method = .p_str("De-weathering method ('dml' or 'standard')."),
      backend = .p_str("ML backend ('lightgbm' or 'h2o')."),
      n_samples = .p_int("Meteorological resamples (300)."),
      cutoff_days = .p_num("DML temporal cutoff in days (30)."),
      seed = .p_int("Random seed.")
    ), label), c("o3_col", "no2_col", "covariates")),
    .nm_tool("normet_start_normalise_regime", paste(
      "Start a job: precursor-stratified regime de-weathering (nm_normalise_regime_conditioned).",
      "Writes regime_normalised.csv and regime_precursors.csv; poll normet_job_status."
    ), .nm_agent_start_normalise_regime, c(list(
      target = .p_str("Secondary target column to de-weather."),
      precursors = .p_strs("Primary precursor columns defining the chemical regime."),
      covariates = .p_strs("Meteorological predictor columns.")
    ), data_props, list(
      resample_vars = .p_strs("Meteorological variables to resample (covariates by default)."),
      method = .p_str("De-weathering method ('dml' or 'standard')."),
      backend = .p_str("ML backend ('lightgbm' or 'h2o')."),
      n_samples = .p_int("Meteorological resamples (300)."),
      cutoff_days = .p_num("DML temporal cutoff in days (30)."),
      seed = .p_int("Random seed.")
    ), label), c("target", "precursors", "covariates")),
    .nm_tool("normet_start_shapley_interactions", paste(
      "Start a job: exact Shapley main effects and pairwise meteorological interactions",
      "(nm_shapley_interactions). Writes interactions.csv and interactions_decomp.csv;",
      "poll normet_job_status."
    ), .nm_agent_start_shapley_interactions, c(list(
      target = .p_str("The column to model."),
      covariates = .p_strs("The meteorological predictor columns.")
    ), data_props, list(
      backend = .p_str("ML backend ('lightgbm' or 'h2o')."),
      n_samples = .p_int("Meteorological resamples (300)."),
      groups = .p_obj("Optional named mapping of group name -> array of covariate names."),
      seed = .p_int("Random seed.")
    ), label), c("target", "covariates")),
    .nm_tool("normet_make_benchmark", paste(
      "Generate a synthetic ground-truth de-weathering benchmark dataset (nm_make_synthetic_benchmark)",
      "and optionally score a normalised result table against the ground truth (nm_evaluate_benchmark).",
      "Synchronous."
    ), .nm_agent_make_benchmark, list(
      family = .p_str("Benchmark family ('F1_additive' through 'F6_interaction_dial')."),
      n_days = .p_int("Number of days to simulate (180)."),
      seed = .p_int("Random seed (42)."),
      evaluate = .p_str("Optional path of a normalised result table to score against ground truth."),
      col = .p_str("Column name to score in `evaluate` ('normalised' by default)."),
      out_dir = .p_str("Optional folder to save benchmark.csv, truth.csv, metadata.json, scores.json.")
    )),
    .nm_tool("normet_make_met_features", paste(
      "Build physical meteorological features (wind u/v, ventilation, VPD, optional stagnation",
      "memory and stability proxies) via nm_add_met_physics_features. Synchronous."
    ), .nm_agent_make_met_features, list(
      input_path = .p_str("Path of the input table."),
      include_memory = .p_bool("Add stagnation, photochemical dose, and wet-scavenging memory features."),
      include_stability = .p_bool("Add cooling rate, DTR, HDD/CDD, and shear stability proxies."),
      upper_temp_col = .p_str("Optional upper-air temperature column for lapse rate / Richardson number."),
      upper_height_m = .p_num("Height in metres for `upper_temp_col` (100)."),
      net_lw_col = .p_str("Optional net longwave radiation column for radiative cooling flux."),
      group_col = .p_str("Optional site/group column for panel tables."),
      residence_tau_hours = .p_num("Base residence timescale in hours for memory features (12)."),
      temp_unit = .p_str("Temperature unit: 'auto', 'C', or 'K'."),
      out_path = .p_str("Optional path to write the enriched CSV table.")
    ), "input_path"),
    .nm_tool("normet_invert_multisite", paste(
      "Run joint multi-site spatial-temporal footprint emission inversion",
      "(nm_invert_multisite_footprints). Synchronous."
    ), .nm_agent_invert_multisite, list(
      footprints = .p_obj("Named mapping of site name -> footprint table CSV path."),
      series = .p_str("Path of the receptor concentration panel table."),
      date_col = .p_str("Date column name ('date')."),
      unit_col = .p_str("Site/unit column name in `series` ('site', 'ID', or 'code')."),
      value_col = .p_str("Concentration column name in `series`."),
      region_cols = .p_strs("Optional subset of region columns in the footprint tables."),
      spatial_alpha = .p_num("Spatial Laplacian regularisation weight (0)."),
      spatial_scale_km = .p_num("Spatial correlation length scale in km (100)."),
      n_bootstrap = .p_int("Block bootstrap replicates (200)."),
      seed = .p_int("Random seed."),
      out_dir = .p_str("Optional folder to write summary.json, site_metrics.csv, regions.csv, contributions.csv.")
    ), c("footprints", "series")),
    .nm_tool("normet_start_events", paste(
      "Start a job: detect anomalous episodes / structural events (nm_detect_events) using",
      "'iqr', 'isolation', or 'stl_residual'. Writes events.csv; poll normet_job_status."
    ), .nm_agent_start_events, c(list(
      value_col = .p_str("Column to scan for anomalous episodes."),
      method = .p_str("Detection method: 'iqr' (default), 'isolation', or 'stl_residual'.")
    ), data_props, list(
      k = .p_num("Threshold multiplier (3)."),
      min_length = .p_int("Minimum consecutive steps for an episode (1)."),
      stl_period = .p_int("Seasonal period for 'stl_residual'."),
      seed = .p_int("Random seed.")
    ), label), "value_col"),
    .nm_tool("normet_start_normalise_path", paste(
      "Start a job: path-specific thermal mediation normalisation (nm_normalise_path_conditional,",
      "Estimand A/B/C with optional `decouple_direct_thermal` for T->E->Y heating/BVOC separation).",
      "Writes path_normalised.csv and path_summary.txt; poll normet_job_status."
    ), .nm_agent_start_normalise_path, c(list(
      target = .p_str("The target pollutant column."),
      dispersion_vars = .p_strs("Pure dispersion covariates to resample."),
      thermal_vars = .p_strs("Thermal/radiative covariates to condition on.")
    ), data_props, list(
      activity_vars = .p_strs("Optional front-door activity mediator columns to hold fixed."),
      method = .p_str("Normalisation method ('standard' or 'dml')."),
      backend = .p_str("ML backend ('lightgbm' or 'h2o')."),
      conditional_k = .p_int("Number of kNN thermal neighbours."),
      stratify_by = .p_strs("Optional columns to stratify resampling pools by."),
      n_samples = .p_int("Meteorological resamples (200)."),
      log_transform = .p_bool("Model on log scale before back-transforming."),
      paired = .p_bool("Use paired factual/counterfactual meteorological draws."),
      compute_full_reference = .p_bool("Also compute Estimand B full-normalisation reference (TRUE)."),
      decouple_direct_thermal = .p_bool("Compute Estimand C decoupling direct thermal kinetics from HDD/CDD kink."),
      temp_col = .p_str("Temperature column name for thermal kink decoupling."),
      heating_base_c = .p_num("Heating degree-day base temperature in C."),
      include_warm_kink = .p_bool("Include a warm-side CDD/volatilisation kink."),
      cooling_base_c = .p_num("Cooling base temperature in C (24)."),
      smooth_degree = .p_int("Polynomial degree for smooth direct thermal curve (1)."),
      seed = .p_int("Random seed.")
    ), label), c("target", "dispersion_vars", "thermal_vars")),
    .nm_tool("normet_start_normalise_tracer", paste(
      "Start a job: conservative co-emitted tracer-ratio (CO/BC) ventilation-cancelling",
      "normalisation (nm_normalise_tracer_ratio). Writes tracer_normalised.csv and",
      "tracer_summary.json; poll normet_job_status."
    ), .nm_agent_start_normalise_tracer, c(list(
      target = .p_str("Target pollutant column."),
      tracer_col = .p_str("Conservative co-emitted tracer column (e.g. CO or BC).")
    ), data_props, list(
      target_bg = .p_str_or_num("Target background specification ('quantile' or numeric value)."),
      tracer_bg = .p_str_or_num("Tracer background specification ('quantile' or numeric value)."),
      bg_quantile = .p_num("Rolling background quantile (0.05)."),
      min_tracer_excess = .p_num("Minimum tracer excess threshold for SNR masking."),
      reference_excess = .p_str_or_num("Reference tracer excess ('median' or numeric value)."),
      chem_vars = .p_strs("Optional chemical covariates for secondary adjustment."),
      dispersion_vars = .p_strs("Optional dispersion columns for WRF cancellation diagnostic.")
    ), label), c("target", "tracer_col")),
    .nm_tool("normet_start_simex_deweather", paste(
      "Start a job: SIMEX attenuation-corrected de-weathering (nm_simex_deweather) with",
      "optional AR(1)/OU correlated reanalysis error. Writes simex_normalised.csv,",
      "simex_curve.csv, and simex_summary.json; poll normet_job_status."
    ), .nm_agent_start_simex_deweather, c(list(
      target = .p_str("The target pollutant column."),
      covariates = .p_strs("Meteorological predictor columns.")
    ), list(
      noise_sd = .p_obj("Named mapping of noisy covariate -> error SD."),
      reanalysis_cols = .p_obj("Named mapping of covariate -> array of reanalysis ensemble columns.")
    ), data_props, list(
      noise_mode = .p_str("'multiplicative' (default) or 'additive'."),
      diurnal_night_multiplier = .p_num("Nocturnal noise multiplier (1)."),
      error_autocorr = .p_num("AR(1) lag-1 error autocorrelation (0)."),
      error_tau_hours = .p_num("OU correlation timescale in hours."),
      lambdas = .p_nums("SIMEX noise inflation grid (default 0, 0.5, 1, 1.5, 2)."),
      n_sim = .p_int("Monte Carlo replications per lambda (8)."),
      extrapolant = .p_str("'quadratic' (default) or 'linear'."),
      trend_estimator = .p_str("'theil_sen' (default) or 'ols'."),
      method = .p_str("De-weathering engine ('world_model', 'standard', or 'dml')."),
      backend = .p_str("ML backend ('lightgbm' or 'h2o')."),
      n_samples = .p_int("Meteorological resamples (100)."),
      log_transform = .p_bool("Model on log scale."),
      paired = .p_bool("Use paired meteorological draws."),
      seed = .p_int("Random seed.")
    ), label), c("target", "covariates")),
    .nm_tool("normet_audit_mediation", paste(
      "Audit thermal bidirectional causality (T->E->Y heating/cooling kink mediation) via",
      "nm_audit_thermal_mediation and recommend Estimand A/C vs standard normalisation.",
      "Synchronous."
    ), .nm_agent_audit_mediation, c(list(
      target = .p_str("Target pollutant column.")
    ), data_props, list(
      temp_col = .p_str("Temperature column name ('t2m')."),
      dispersion_vars = .p_strs("Dispersion covariates to control for."),
      heating_base_c = .p_num("Heating base temperature in C (auto-searched if omitted)."),
      include_warm_kink = .p_bool("Also test a warm-side CDD/volatilisation kink."),
      cooling_base_c = .p_num("Warm-kink base temperature in C (24)."),
      smooth_degree = .p_int("Polynomial degree for smooth direct thermal effect (1)."),
      log_transform = .p_bool("Audit on log scale."),
      switch_dates = .p_strs("Optional heating-season switch dates (YYYY-MM-DD) for RDD."),
      rdd_window_days = .p_num("Half-window in days around switch dates (14).")
    )), "target"),
    .nm_tool("normet_audit_eiv", paste(
      "Audit diurnal reanalysis BLH errors-in-variables (nocturnal proxy leakage and",
      "night-vs-day trend divergence) via nm_audit_diurnal_eiv. Synchronous."
    ), .nm_agent_audit_eiv, list(
      path = .p_str("Path of the normalised result table."),
      met_path = .p_str("Optional path of the meteorology table (if separate from `path`)."),
      normalised_col = .p_str("Normalised column name ('normalised')."),
      observed_col = .p_str("Observed column name ('observed')."),
      stability_proxy_cols = .p_strs("Optional stability proxy column names."),
      blh_col = .p_str("Boundary-layer height column name ('blh')."),
      ws_col = .p_str("Wind speed column name ('ws')."),
      temp_col = .p_str("Temperature column name ('t2m')."),
      day_hours = .p_ints("Afternoon well-mixed anchor hours (13, 14, 15, 16)."),
      night_hours = .p_ints("Nocturnal hours (22, 23, 0, 1, 2, 3, 4, 5).")
    ), "path"),
    .nm_tool("normet_calibrate_met", paste(
      "Calibrate noisy reanalysis meteorology against ground/sonde reference observations",
      "(nm_calibrate_met_errors). Synchronous."
    ), .nm_agent_calibrate_met, list(
      input_path = .p_str("Path of the input meteorology table."),
      met_col = .p_str("Reanalysis meteorology column to calibrate ('blh')."),
      reference_col = .p_str("Reference observation column name."),
      reference_path = .p_str("Optional separate CSV path containing reference observations."),
      conditioning_cols = .p_strs("Conditioning meteorological columns."),
      model_type = .p_str("Calibration model: 'ridge' (default) or 'lightgbm'."),
      log_positive = .p_bool("Calibrate on log scale for strictly positive variables (TRUE)."),
      replace = .p_bool("Replace `met_col` in place rather than adding a calibrated column."),
      out_path = .p_str("Optional path to write the calibrated CSV table.")
    ), "input_path"),
    .nm_tool("normet_fuse_blh", paste(
      "Fuse reanalysis BLH with diurnal/stability proxies via zero-sonde RTS Kalman smoother",
      "(nm_fuse_latent_blh). Synchronous."
    ), .nm_agent_fuse_blh, list(
      input_path = .p_str("Path of the input meteorology table."),
      blh_col = .p_str("Reanalysis BLH column name ('blh')."),
      proxy_cols = .p_strs("Independent stability/meteorological proxy columns."),
      ws_col = .p_str("Wind speed column name ('ws')."),
      temp_col = .p_str("Temperature column name ('t2m')."),
      model_type = .p_str("Proxy model: 'ridge' (default) or 'lightgbm'."),
      kalman_tau_hours = .p_num("AR(1) persistence timescale in hours (4)."),
      day_noise_fraction = .p_num("Daytime reanalysis noise variance fraction (0.15)."),
      night_noise_ratio = .p_num("Optional explicit night-to-day noise variance ratio."),
      replace = .p_bool("Replace `blh_col` in place rather than adding a new column."),
      output_col = .p_str("Optional name for the fused BLH output column."),
      out_path = .p_str("Optional path to write the fused BLH CSV table.")
    ), "input_path"),
    .nm_tool("normet_start_world_model", paste(
      "Start a job: physical separable latent world-model multi-species de-weathering",
      "(nm_fit_world_model + nm_wm_normalise, with optional background floor C_bg).",
      "Writes world_model.csv and world_model_summary.json; poll normet_job_status."
    ), .nm_agent_start_world_model, c(list(
      targets = .p_strs("Target species column(s) to de-weather jointly."),
      met_vars = .p_strs("Meteorological covariates to condition on.")
    ), data_props, list(
      met_head = .p_str("Meteorological head: 'gam' (default), 'spline', or 'linear'."),
      model_backend = .p_str("World-model backend: 'separable' (default)."),
      background = .p_bg("Optional background floor: numeric, 'quantile', 'none', or per-species object."),
      bg_quantile = .p_num("Quantile level when background='quantile' (0.05)."),
      n_samples = .p_int("Meteorological resamples (100)."),
      paired = .p_bool("Use paired factual/counterfactual draws (TRUE)."),
      seed = .p_int("Random seed.")
    ), label), c("targets", "met_vars"))
  )
  if (toolset == "core") {
    tools <- Filter(function(t) t$name %in% .NM_MCP_CORE_TOOLS, tools)
  }
  tools
}

#' Call one of normet's tools, as an assistant does
#'
#' The tools \code{\link{nm_mcp_server}} serves, called in this R session: what the
#' R GUI's Assistant asks of normet. A job's tool writes an R script and starts it in
#' an R process of its own, returning at once.
#'
#' @param name The tool's name, e.g. \code{"normet_inspect_data"}.
#' @param args A named list of its arguments.
#' @param home Where jobs are kept: \code{$NORMET_MCP_HOME}, or \code{mcp-r}
#'   under \code{tools::R_user_dir("normet", "data")}.
#' @param roots The folders files may be read and written in:
#'   \code{$NORMET_MCP_ROOTS}, or the home folder.
#' @return A list: \code{text}, what the tool says (normet's readings), and for a
#'   figure \code{png}, its bytes.
#' @seealso \code{\link{nm_mcp_server}}
#' @examples
#' cat(nm_agent_tool("normet_list_examples", home = tempfile("normet-mcp-"))$text)
#' @export
nm_agent_tool <- function(name, args = list(), home = NULL, roots = NULL) {
  .nm_mcp_call(.nm_agent(home, roots), name, args)
}

.nm_mcp_call <- function(agent, name, args, toolset = "all") {
  tools <- .nm_mcp_tools(toolset = toolset)
  tool <- Filter(function(t) identical(t$name, name), tools)
  if (!length(tool)) stop(sprintf("no tool '%s'", name), call. = FALSE)
  fn <- tool[[1]]$fn
  args <- args %||% list()
  if (length(args)) {
    arg_names <- names(args)
    allowed <- setdiff(names(formals(fn)), "agent")
    if (is.null(arg_names) || any(!nzchar(arg_names))) {
      stop(sprintf("all arguments to '%s' must be named", name), call. = FALSE)
    }
    unknown <- setdiff(arg_names, allowed)
    if (length(unknown)) {
      stop(sprintf("unknown argument(s) for '%s': %s", name, paste(unknown, collapse = ", ")),
           call. = FALSE)
    }
  }
  args <- lapply(args, function(a) {
    if (is.list(a) && is.null(names(a))) unlist(a) else a
  })
  value <- do.call(fn, c(list(agent), args))
  if (is.list(value)) list(text = value$caption, png = value$png) else list(text = value, png = NULL)
}

.nm_mcp_result <- function(id, result) list(jsonrpc = "2.0", id = id, result = result)
.nm_mcp_error <- function(id, code, message) {
  list(jsonrpc = "2.0", id = id, error = list(code = code, message = message))
}

#' One message answered: the reply, or NULL for a notification.
#' @noRd
.nm_mcp_handle <- function(msg, agent, toolset = "all") {
  id <- msg$id
  method <- msg$method %||% ""
  params <- msg$params %||% list()
  if (is.null(id)) return(NULL)  # a notification: nothing is said back
  if (method == "initialize") {
    asked <- params$protocolVersion %||% ""
    return(.nm_mcp_result(id, list(
      protocolVersion = if (asked %in% .NM_MCP_VERSIONS) asked else .NM_MCP_VERSIONS[1],
      capabilities = list(tools = .nm_obj(), resources = .nm_obj(), prompts = .nm_obj()),
      serverInfo = list(name = "normet", version = as.character(utils::packageVersion("normet"))),
      instructions = .NM_MCP_INSTRUCTIONS
    )))
  }
  if (method == "ping") return(.nm_mcp_result(id, .nm_obj()))
  if (method == "tools/list") {
    return(.nm_mcp_result(id, list(tools = lapply(.nm_mcp_tools(toolset = toolset), function(t) {
      list(name = t$name, description = t$description, inputSchema = t$schema)
    }))))
  }
  if (method == "tools/call") {
    said <- tryCatch(.nm_mcp_call(agent, params$name %||% "", params$arguments, toolset = toolset),
                     error = function(e) e)
    if (inherits(said, "error")) {
      return(.nm_mcp_result(id, list(
        content = list(list(type = "text", text = conditionMessage(said))), isError = TRUE
      )))
    }
    content <- list(list(type = "text", text = said$text))
    if (!is.null(said$png)) {
      content <- c(content, list(list(type = "image", data = jsonlite::base64_enc(said$png),
                                      mimeType = "image/png")))
    }
    return(.nm_mcp_result(id, list(content = content, isError = FALSE)))
  }
  if (method == "resources/list") {
    return(.nm_mcp_result(id, list(resources = list(list(
      uri = "normet://examples", name = "examples", description = "normet's example tables",
      mimeType = "text/plain"
    )))))
  }
  if (method == "resources/templates/list") {
    return(.nm_mcp_result(id, list(resourceTemplates = list(list(
      uriTemplate = "normet://jobs/{job_id}/command", name = "job-command",
      description = "A job's R script (job.R), which runs again as it is from its folder",
      mimeType = "text/plain"
    )))))
  }
  if (method == "resources/read") {
    uri <- params$uri %||% ""
    text <- tryCatch({
      if (uri == "normet://examples") {
        .nm_agent_list_examples(agent)
      } else if (grepl("^normet://jobs/[^/]+/command$", uri)) {
        job_id <- sub("^normet://jobs/([^/]+)/command$", "\\1", uri)
        paste(readLines(file.path(.nm_job_folder(agent$store, job_id), "job.R"), warn = FALSE),
              collapse = "\n")
      } else {
        stop(sprintf("no resource %s", uri), call. = FALSE)
      }
    }, error = function(e) e)
    if (inherits(text, "error")) return(.nm_mcp_error(id, -32002, conditionMessage(text)))
    return(.nm_mcp_result(id, list(contents = list(list(uri = uri, mimeType = "text/plain", text = text)))))
  }
  if (method == "prompts/list") {
    return(.nm_mcp_result(id, list(prompts = list(list(
      name = "deweather_workflow",
      description = "De-weathering a pollutant's series, with the user choosing the predictors and judging the model",
      arguments = list(list(name = "data", description = "The table, as the user names it", required = FALSE))
    )))))
  }
  if (method == "prompts/get") {
    if (!identical(params$name, "deweather_workflow")) {
      return(.nm_mcp_error(id, -32602, sprintf("no prompt '%s'", params$name %||% "")))
    }
    what <- params$arguments$data %||% "the table given"
    return(.nm_mcp_result(id, list(
      description = "De-weathering a pollutant's series",
      messages = list(list(role = "user", content = list(type = "text", text = sprintf(.NM_MCP_WORKFLOW, what))))
    )))
  }
  .nm_mcp_error(id, -32601, sprintf("method not found: %s", method))
}

#' normet as an MCP server
#'
#' Serves normet's tools to an AI agent -- Claude Desktop, Claude Code or any other
#' MCP client -- over stdio on this machine, as normet-py's \code{normet-mcp} does:
#' the examples and a table's readings; do-all, decompose, SCM and cross-validation
#' started as jobs (each an R script, \code{job.R}, run by Rscript in a folder of its
#' own under \code{$NORMET_MCP_HOME}, \code{mcp-r} under
#' \code{tools::R_user_dir("normet", "data")} by default) and
#' watched, cancelled, read; a run's figures and report.
#'
#' The models are trained here and the tables stay here: a tool gives the model
#' normet's readings, small tables and figures -- never the data. Files are read and
#' written under \code{$NORMET_MCP_ROOTS} (folders separated as PATH separates them;
#' the home folder where unset). Register it with, for example:
#'
#' \preformatted{claude mcp add normet -- Rscript -e "normet::nm_mcp_server()"}
#'
#' It reads one JSON-RPC message a line until its input ends. What R prints while a
#' tool runs goes to stderr: stdout is the protocol's.
#'
#' @param home Where jobs are kept (see above).
#' @param roots The folders files may be read and written in (see above).
#' @param input,output The connections the protocol is read from and written to
#'   (stdin and stdout).
#' @param toolset Which toolset to expose: \code{"all"} (default, every tool) or
#'   \code{"core"} (the focused core subset).
#' @return Invisibly \code{NULL}, once the input has ended.
#' @seealso \code{\link{nm_agent_tool}}
#' @export
nm_mcp_server <- function(home = NULL, roots = NULL, input = file("stdin"), output = stdout(),
                          toolset = "all") {
  toolset <- .nm_validate_toolset(toolset)
  agent <- .nm_agent(home, roots)
  if (!isOpen(input)) {
    open(input, "r")
    on.exit(close(input), add = TRUE)
  }
  send <- function(reply) {
    cat(jsonlite::toJSON(reply, auto_unbox = TRUE, null = "null", digits = NA), "\n",
        sep = "", file = output)
    flush(output)
  }
  repeat {
    line <- readLines(input, n = 1, warn = FALSE, encoding = "UTF-8")
    if (!length(line)) break
    if (!nzchar(trimws(line))) next
    msg <- tryCatch(jsonlite::fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.list(msg)) {
      send(.nm_mcp_error(NULL, -32700, "parse error"))
      next
    }
    # Whatever R prints while answering goes to stderr.
    sink(stderr())
    reply <- tryCatch(.nm_mcp_handle(msg, agent, toolset = toolset),
                      error = function(e) .nm_mcp_error(msg$id, -32603, conditionMessage(e)))
    sink()
    if (!is.null(reply)) send(reply)
  }
  invisible(NULL)
}
