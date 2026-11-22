# normet 0.3.0

### Added

* **Transport physics**: `nm_trajectory_features()` now weights endpoints by
  boundary-layer contact (`nm_trajectory_endpoint_weights()`: heights above
  the mixing depth are screened, and the sensitivity is `1000 / max(blh, 100 m)`),
  can apply exponential transport decay and strictly causal downstream wet
  scavenging, and reports straightness, the inflow and distance-weighted mean
  bearings as sine/cosine pairs, endpoint-weighted `rain_mm`,
  `blh_contact_frac`, physical per-region `footprint_<name>` exposure and
  multi-scale horizon slices (`horizons_h`, columns suffixed `_<h0>_<h1>h`).
  `nm_read_trajectory_endpoints()` returns the endpoint table the analyses
  take, and `nm_run_back_trajectories()` runs several start heights in one
  CONTROL pass (`heights_m`) and receptor times in parallel (`n_workers`).
  Mirrors `normet-py` (feature/prep-model-eval-v2).
* **Receptor modelling**: added `nm_gridded_receptor_model()` with its
  `nm_wcwt()` / `nm_wpscf()` wrappers — the endpoint-weighted concentration
  and potential-source fields on a lon/lat grid, with the Polissar count
  weighting and an optional minimum-distance mask — plus
  `nm_build_footprint_matrix()` (the `(date × region)` physical-weight
  footprint matrix, release heights averaged) and
  `nm_invert_source_footprints()` (a regularized non-negative source
  inversion with a time-blocked CV penalty, moving-block bootstrap intervals
  and optional rolling betas). `nm_cluster_trajectories()` groups
  back-trajectories by Ward or Sirois-Bottenheim angle distance, choosing k
  by the TSV elbow, and reports each cluster's centroid, frequency and mean
  target. Mirrors `normet-py` (feature/prep-model-eval-v2).
* **SCM backends**: added `nm_scm_ascm()` — the Ben-Michael, Feller &
  Rothstein (2021) ridge-augmented SCM with simplex base weights, a single
  SVD ridge correction, time-blocked CV and the one-standard-error rule — and
  `nm_sdid()` — the Arkhangelsky et al. (2021) synthetic
  difference-in-differences with unit and time weights and leave-one-donor-out
  placebo standard errors. `nm_run_scm()` accepts both as
  `scm_backend = "ascm"` / `"sdid"`, so the placebo and batch drivers work
  with them. Mirrors `normet-py` (feature/prep-model-eval-v2).
* **GUI**: the Transport Studio gains the Layer-1 physical controls
  (BLH coupling, decay lifetime, wet scavenging, horizons, multi-heights,
  workers, optional dateline-wrapping regions) and an Analysis page: the
  WCWT/WPSCF receptor map, trajectory clusters and source-footprint
  inversion, each with its own result tab, plus Chinese texts. Quality
  columns (`n_endpoints`, `age_max_h`) are joined but not auto-ticked as
  predictors when a trajectory table is sent to the main window. The
  decomposition plot drops summary and band columns from its stack.
  Mirrors `normet-py` (feature/prep-model-eval-v2).

* **Trend**: added `nm_trend()` — the Mann-Kendall test (with the seasonal
  Sen 1968 variant) and the Theil-Sen slope with its Sen (1968) interval on a
  series, plus `nm_mann_kendall()` and `nm_theil_sen()` as standalone exports.
  Where the record's residuals carry AR(1) signal the Theil-Sen interval is
  replaced by the block-bootstrap interval and a Wald p (the block is the
  longer of the Politis-Romano 3 n^(1/3) heuristic and one calendar week for
  sub-daily records), because the classical MK p is anti-conservative there.
  Added `nm_trend_breaks()` — where the trend breaks: a greedy segmentation
  gated by BIC, each segment with its own Theil-Sen slope and Sen interval,
  and the block-bootstrap p of the search over every candidate position, the
  multiple-testing-corrected, autocorrelation-aware test to quote. A result's
  `value_col` may name `"long-term"`, the emission decomposition's separated
  long-term component (`date_unix + emi_base`), computed natively. Mirrors
  `normet-py` (PRs #52, #56); the deterministic statistics agree with it to
  the last digit, the bootstrap draws differ (different RNG streams, same
  math).
* **Verification**: added probabilistic scoring — `nm_crps_from_quantiles()`
  (the exact integral of the squared CDF distance, not a pinball sum),
  `nm_crps_from_samples()` (each sample stands at its rank's level),
  `nm_crps_observed()` and `nm_pinball_loss()`. A frame's `qNNN` columns name
  their own levels. Mirrors `normet-py` (PR #53).
* **Uncertainty decomposition**: added `nm_decompose_uncertainty()` — of the
  total band around a de-weathered estimate, how much is the met resampling
  and how much the model form. `n_models` members (each trained on its own
  seed) predict on the *same* `n_samples` met draws (the user's seed, the
  common-random-number anchor), and the per-date variance of the
  (n_models, n_samples) response splits orthogonally into the weather, model
  and interaction terms; the total is the three summands exactly, to
  floating point. The result carries `summary()` (per-source median variance
  and share), `as.data.frame()`, `plot()` (the stacked bands) and `print()`.
  Mirrors `normet-py` (PR #57).
* **Pre-trend test**: added `nm_pre_trend_test()` — whether the pre-period of
  a synthetic-control fit was parallel: the OLS slope of the pre-period
  residuals (observed minus synthetic) against the period index with its
  classical two-sided t-test, and the RMSPE of the final third of the
  pre-period over that of the first two thirds, read together as a traffic
  light: `fail` when the slope is significant at the 1 % level, `caution`
  when it is significant at `alpha` or the drift ratio exceeds 1.25, `ok`
  otherwise. `nm_scm_diagnostics()` carries it under `pre_trend` and the
  agent's SCM reading quotes it. Mirrors `normet-py` (PR #61).
* **Event-study figure**: added `nm_plot_event_study()` — the visual
  companion of `nm_pre_trend_test()`: the treated effect against event time
  (periods, not calendar days), the pre-period in the neutral grey and the
  post-period in the modelled red, an optional placebo band drawn over the
  post-period only. Accepts an SCM `synthetic` frame or a `treated` list as
  `nm_placebo_in_time()` returns it, and a band either aligned by row
  position (`nm_effect_bands_time()`) or by date (`nm_effect_bands_space()`);
  band columns are read as `ci_lo`/`ci_hi`, `lower`/`upper`, `low`/`high` or
  `p10`/`p90`. Mirrors `normet-py` (PR #62).
* **Donor spatial diagnostics**: added `nm_donor_spatial_summary()` — each
  donor's great-circle distance and compass bearing from the treated unit,
  the bearing's sector, and (when given) the donor's weight — and
  `nm_spatial_summary()`, the pool-level reading: the centroid's offset and
  bearing from the treated unit (an average of the donors' east/north offset
  vectors, so a mean of angles does not wrap) and the sector coverage, in
  bearing order, read against the sector count the table was built with.
  `nm_haversine()` and `nm_bearing()` are the vectorised primitives behind
  them, on the R = 6371 km sphere. `nm_scm_diagnostics()` takes the panel,
  the treated unit and the coordinate columns, and appends the reading as a
  `spatial` section — only when the panel carries the coordinates it is
  about; without them the summary is exactly what it was before. A donor
  with no coordinate fix is read as missing, not dropped. It is a diagnostic,
  not a fitter: nothing here changes the weights. Mirrors `normet-py`
  (PR #65); the window's SCM Studio gains the Spatial tab with it.
* **Staggered adoption**: added `nm_run_scm_staggered()` — several treated
  units, each with its own cutoff. Every unit gets its own `nm_run_scm()` fit
  on its own pre- and post-period, with the *other treated units excluded
  from every run's donor pool*, so one unit's intervention cannot leak into
  another unit's synthetic control. Each unit's effect is the post-cutoff mean
  (or `sum`) of its effect path, ranked against its own placebo-in-space
  distribution (every donor in turn takes the unit's role at the unit's own
  cutoff, `p = (count + 1) / (n + 1)`). The result is one row per unit —
  cutoff, pre/post lengths, pre-period `R^2`, effect, p-value — plus `mean`
  and `median` summary rows; the `mean` row carries the cross-unit
  permutation test, whose reference is donor-only by design (a donor never
  intervened on draws from the null, while permuting the treated units'
  identities is contaminated by the true effect). The real and placebo runs
  share one parallel pool, as in `nm_scm_all()`; the `scm` backend runs it on
  an R cluster, the other backends in order. Mirrors `normet-py` (PR #66).
* **Log-scale fits**: the normalisation pipeline gains `log_transform` —
  `nm_do_all()`, `nm_do_all_unc()` and `nm_normalise()` take the flag and the
  model trains on `log1p(value)`, the de-weathering runs on that scale, and
  every result column (observed, normalised, quantiles, the ensemble's means
  and bounds) is back-transformed through `expm1`, so the output is in the
  original units and non-negative by construction. `nm_do_all()` returns the
  frame the model was trained on (the log1p target); `nm_do_all_unc()`'s
  per-member weighting statistics are computed on that same log scale. A
  negative target is rejected with an error that names the offending rows.
  `nm_log1p_target()` and `nm_expm1_columns()` are the transform pair behind
  it. `nm_modStats()`/`nm_Stats()` gain `logMAE` and `logRMSE` — accuracy in
  log1p space, the space a log fit optimises; pairs with either side below
  -1 are dropped from those two metrics only. The HTML report says so when a
  run's config carries the flag, with the share of observations below 1 in
  the original units. Mirrors `normet-py` (PR #63).
* **Embedding diagnostics**: new `R/nm_foundation_embedding.r` with
  `nm_silhouette_curve()`, `nm_embedding_projection()` and
  `nm_plot_embedding_diagnostics()` — the diagnostics for choosing how to
  use multi-site embeddings: the mean silhouette as a function of the number
  of groups (KMeans as a discardable yardstick, 10 seeded restarts, a
  deterministic 1000-point subsample above 1000 sites, `NA` rows for
  infeasible `k`), a 2-D projection, and the two-panel diagnostic figure
  (ggplot2 + patchwork). As in normet-py, the module emits no cluster
  memberships and no recommended k. R-side decisions: the silhouette runs on
  base R (`stats::kmeans` + `cluster::silhouette`) so it needs no sklearn
  equivalent; `metric` accepts `"euclidean"` and `"cosine"` (R's `dist()` has
  no `"cosine"` method, so the cosine dissimilarity is built as 1 - cosine
  similarity, zero vectors dissimilar to everything); `method = "umap"`
  stops with an error naming `umap-learn`, as the R package has no UMAP
  backend; the figure's used title is attached as the `title` attribute.
  Mirrors `normet-py` (PR #64).
* **Manual**: both books gain the staggered-adoption section — the per-unit
  fits with the other treated units excluded from every run's donor pool,
  the cross-unit permutation test and why its reference is donor-only (a
  permuted treated identity is contaminated by the true effect, and with two
  treated units the single non-identity permutation is exactly the
  contaminated one) — naming the R function `nm_run_scm_staggered`; the SCM
  Studio figures are re-walked with the Spatial tab in place and both PDFs
  rebuilt. Mirrors `normet-py` (PR #67).
* **Agent / MCP**: `normet_trend` and `normet_trend_breaks` join the tools the
  assistant drives normet with (and the MCP server serves): the trend test of
  one column of a result table, synchronous, with the same readings the window
  shows. The MCP instructions now say a trend is what `normet_trend` says, and
  the corrected p it names is the one to quote.

### Changed (breaking)

* **Public API argument rename**: to match the equivalent rename in the sibling
  `normet-py` package, the following parameter names are renamed everywhere
  they appear across the package's public API: `value` → `target`,
  `predictors` → `covariates`, `na_rm` → `dropna`, `fraction` → `train_fraction`.
  Affected functions include `nm_normalise()`, `nm_decompose()`/`nm_decom_emi()`/
  `nm_decom_met()`, `nm_rolling()`, `nm_mlscm()`, `nm_build_model()`/
  `nm_train_model()`, `nm_train_h2o()`/`nm_train_lgb()`, `nm_do_all()`/
  `nm_do_all_unc()`/`nm_do_all_multisite()`/`nm_decompose_multisite()`,
  `nm_config_single()`/`nm_config_rolling()`, `nm_cv_score()`, and
  `nm_plot_polar()`/`nm_plot_time_series()` (as well as `nm_prepare_data()`,
  `nm_check_data()`, `nm_impute_values()`, and `nm_split_into_sets()`, renamed
  in a preceding pass). Call sites using positional arguments are unaffected;
  any call using `name = value` syntax with the old argument names must be
  updated. The `gui/normet_r_gui/bridge.R` task protocol (and the Python GUI
  frontend that invokes it) is renamed in lockstep: the `value=`/`predictors=`/
  `fraction=` key=value tokens are now `target=`/`covariates=`/`train_fraction=`.
* **Backends**: H2O is now an optional (`Suggests`) dependency rather than the
  required default; the lightgbm path (`nm_train_lgb`, `nm_predict_lgb`,
  `nm_normalise_lgb`) runs without it. The package was also restructured into
  focused `nm_*` modules.
* **Lag diagnostics**: added `nm_analyze_lag()` — a target's ACF/PACF plus the
  pre-whitened cross-correlation (CCF) with a meteorological driver — to suggest
  autoregressive and predictive lags for `nm_add_lag_features()`. Box–Jenkins
  pre-whitening avoids spurious seasonal peaks; `lag k>0` means the driver leads
  the target by `k` rows. Ships with `print`/`plot` methods for the result.
* **ERA5**: dropped the gridded NetCDF path (`nm_fetch_era5_at_sites`,
  `nm_download_era5`, `sample_netcdf_at_sites`) and the `ncdf4` dependency.
  ERA5 meteorology is now fetched as pre-interpolated single-point
  time-series via `nm_fetch_era5_timeseries` (CDS, `ecmwfr` only).
* **SCM**: added the `robust` backend — `nm_scm_robust()` (HSVT de-noising;
  Amjad, Shah & Shen 2018), also selectable via
  `nm_run_scm(scm_backend = "robust")`.
* **Transport features**: added a HYSPLIT back-trajectory adapter —
  `nm_read_trajectory_tdump()`, `nm_trajectory_features()`,
  `nm_build_trajectory_features()`, and `nm_run_back_trajectories()` (drives
  `hyts_std` end-to-end) — to turn `tdump` output into transport-aware
  predictors (inflow direction, distance/speed, residence time over source
  regions, along-path rainfall/BLH).
* **Trajectory quality columns and `min_hours`**: `nm_trajectory_features()` /
  `nm_build_trajectory_features()` / `nm_run_back_trajectories()` now emit
  `traj_n_endpoints` and `traj_age_max_h`, and take `min_hours`. A trajectory
  that HYSPLIT ended early (met files ran out, or it left the domain) used to
  be indistinguishable from a legitimately short-range one: its `dist_km`
  shrank and its residence fractions were taken over fewer points, with no
  flag. `min_hours` sets every feature except the two quality columns to `NA`
  for such rows; it is opt-in, so existing tables only gain two columns.
  `nm_run_back_trajectories()` warns about truncated runs either way. Mirrors
  `normet-py`.
* **`nm_run_back_trajectories()` met-file window is padded by one GDAS1 record**:
  each run is handed only the weekly files whose dates overlap
  `[receptor - hours_back, receptor]`, but a receptor time between one file's
  last record and the next file's first needs *both* to interpolate. Probed
  against `hyts_std` with two adjacent daily ARL files, a start time in that gap
  (23:30, 23:59) failed with only the earlier file and ran with both, so the
  strict overlap test broke hourly receptors in the last hours of every weekly
  file (00/06/12/18 UTC releases were unaffected). The window is now widened by
  3 h on each side. Mirrors `normet-py`.
* **`nm_build_trajectory_features()` warns when source regions overlap**: an
  endpoint inside several regions counts towards each, so overlapping regions'
  residence fractions add up to more than 1 and are not shares of the
  trajectory. The warning names the overlapping pairs (boxes directly, sf
  geometries via sf); regions that only touch do not count. Mirrors `normet-py`.
* **GDAS1 met download**: `nm_fetch_gdas1()` / `nm_gdas1_filenames()` pull the
  weekly GDAS1 (1°) ARL files from NOAA ARL's archive (streamed + cached) so
  `nm_run_back_trajectories()` can run when no local met is available.
* **UK air quality**: `nm_list_ukaq_stations()` / `nm_fetch_ukaq_measurements()`
  replace `nm_list_aurn_stations()` / `nm_fetch_aurn_measurements()` (removed,
  along with `nm_aurn_pollutant_codes`). Covers all six UK networks (AURN, AQE,
  SAQN, WAQN, NI, LMAM — around 1500 stations) from the openair `.RData`
  archives via `source = "aurn"`/`"aqe"`/`"saqn"`/`"waqn"`/`"ni"`/`"local"`, or
  DEFRA's live SOS API (AURN only, near-real-time rolling window) via
  `source = "aurn_live"` — both behind the same interface and returning the
  same schema (`aurn_live` rows leave `site_type`/`start_date`/`end_date` as
  `NA`, which the SOS API does not carry). Mirrors `normet-py`'s
  `normet.io.ukaq` argument for argument.
* **`nm_decom_met()`: feature groups and Shapley attribution.** `groups =`
  attributes the meteorological features in named groups -- e.g.
  `list(local = met_cols, transport = traj_cols)` -- with one result column per
  group, and `attribution = "shapley"` averages each feature's or group's
  marginal effect over every order it could be frozen in, instead of freezing
  them one at a time (which makes the split depend on the order, and the
  default order on fitted importance). Shapley values are exact (all `2^k`
  coalitions, up to 10 features or groups -- four normalisations for two
  groups) or, with `n_permutations =`, sampled in antithetic pairs; either way
  the contributions add up exactly to the prediction minus `emi_total`. Groups
  default to Shapley; without groups the default stays sequential and its
  results are unchanged (checked `identical()` against the previous code).
  Also on `nm_decompose()`. Mirrors `normet-py`.
* **`resample_pools =` draws chosen variables from their own pool**
  (`nm_normalise_lgb()` / `nm_normalise_h2o()`, and via `nm_normalise()`,
  `nm_decom_met()`, `nm_decom_emi()`, `nm_decompose()`). A pool's columns name
  the variables drawn from it -- whole rows at a time, independently of
  `resample_df` and of the other pools. With a single pool every contribution
  is measured against the *average* conditions in it, so a transport term is
  an anomaly with a mean near zero; `list(transport = clean_hours[, traj_cols])`
  measures transport against a reference air mass instead. Each pool draws
  from its own seed stream, derived from its name, so a variable's draws do
  not move when others are frozen, nor when other pools are added or renamed;
  without pools the draws are unchanged.
  `nm_decom_met()` / `nm_decom_emi()` also take `conditional_on =`, applied to
  the `resample_df` pool. Mirrors `normet-py`.
* **Fixed: `nm_decom_met()` / `nm_decom_emi()` with `model = NULL` failed when a
  covariate was missing** ("arguments imply differing number of rows"): the
  observed series was taken before training, while `nm_build_model()` drops
  rows with a missing covariate. It is now taken from the frame actually
  decomposed.
* **Fixed: a feature listed twice in `nm_decom_met()`'s `variable_order`**
  failed deep inside the resampling with a data.table duplicate-column error;
  it is now refused up front with a clear message. `met_noise` is documented as
  what it is -- the model residual shifted by `met_base` -- rather than
  "unexplained meteorological variance".
* **GUI in Chinese** (View -> Language: Follow System / English / 中文): every
  label, button, menu, tab, tooltip and dialog is translated as it is set, and
  figures' texts as they are drawn, while the code still reads the English back.
  Data's own words (column names, backends, file names) stay as written. The
  translation engine and its catalogue are `normet-py`'s own (`uilang.py`,
  `_i18n.py`, `ui_zh.py`, kept as they are there); this window's own texts are
  in `ui_zh_r.py`. The HTML report the GUI exports follows the window's
  language, and is now written as UTF-8 on every platform.
* **`nm_join_trajectory_features()`** joins a trajectory feature table onto a
  panel backward: a row takes the latest trajectory to have arrived, less than
  one release interval before it (inferred: the commonest step between one
  site's successive trajectories), so a window whose run is missing stays empty.
  A nearest-time join handed 04:00 and 05:00 the 06:00 trajectory -- air that
  had not arrived -- and, without a tolerance, filled every row before the first
  and after the last. With a `site` column in both frames each row takes only
  its own site's trajectories and other sites' rows are left alone, so sites can
  be joined a batch at a time; a column sent again is replaced. Times are
  compared as UTC. The GUI's *Send to main window* uses the same rule, and says
  when no row took a trajectory instead of reporting a join that had not
  happened. Mirrors `normet-py`.
* **Fixed: `nm_build_trajectory_features()` kept one start height of several.**
  Rows were de-duplicated on the receptor time alone, so a run started at 100,
  500 and 1500 m came back as the 1500 m trajectory's row. Each height now has
  its own columns (`traj_dist_km_500m`, ...), and tdumps that start from
  different places are refused instead of interleaved. Mirrors `normet-py`.
* **`nm_run_back_trajectories()` fixes.** A tdump an earlier call left in a
  reused `work_dir` is removed before its run (a failed run used to pass it off
  as its own). Receptor times are run on UTC whatever their time zone, and text
  with an offset is converted by it; a time off the hour passes its minutes to
  `CONTROL` and its tdump name; repeated times run once and `NA` is skipped.
  Times no met file covers are skipped with one warning instead of each being
  handed every file to fail on, and `stop =` (a function polled before each
  run) ends a long batch, returning what was run. Mirrors `normet-py`.
* **Reading tables and their times.** `nm_read_table()` reads delimited text
  (separator, decimal comma, UTF-8/GB18030/Windows-1252 and gzip settled from the
  file), Excel (via readxl), Parquet/Feather (via arrow) and JSON;
  `nm_find_dates()` finds the times in a named column, a date plus a time
  column, or year/month/day/hour columns; `nm_parse_dates()` reads them in any
  common form (ISO 8601 with `T` and offsets, day- or month-first as the column
  shows, month names, AM/PM, CJK-written dates, Unix seconds or milliseconds,
  Excel serial days, `20200131`); `nm_on_clock()`, `nm_clock_to_utc()` and
  `nm_utc_to_clock()` move times between a site's local clock and UTC (a
  skipped hour goes forward to the change, a repeated one is taken in order);
  `nm_read_time_series()` does all of it. Mirrors `normet-py`'s `normet.io.tables`.
* **Fixed: `nm_process_date()` dropped the time from ISO dates and ignored
  their offsets.** `as.POSIXct("2020-01-01T13:00:00")` reads midnight, and
  `"... 13:00+01:00"` reads 13:00 UTC; text dates are now parsed value by value,
  each offset applied on its own -- so local times across a daylight-saving
  change (`+00:00` in winter, `+01:00` in summer) come out as UTC in order. The
  R counterpart of `normet-py`'s mixed-offset fix.
* **Figures in a journal style.** `nm_theme_normet()`: 7-8.5 pt text, 0.6 pt
  axes with ticks outward, frameless legends, a faint grid; `nm_palette`
  (Okabe-Ito) and `nm_colours` (observed blue, normalised/synthetic red, context
  grey, one meaning each); `nm_formula()` sets NO2, PM2.5, SO42- as chemistry
  writes them (Unicode, or plotmath for the PDF device). Every `nm_plot_*()`
  draws in it, with short date axes, series broken at gaps and line widths that
  follow a series' density. `nm_plot_pdp_grid()` marks each variable's deciles
  (`data =`) and draws whole-valued variables as steps; `nm_plot_scm_dashboard()`
  takes `ylabel =`. Mirrors `normet-py`'s `normet.style`.
* **`nm_plot_rolling()`** draws `nm_rolling()`'s windows as the window does: their
  mean, a band of one standard deviation where windows overlap, and the observed
  series behind (`data = df_prep`).
* **Fixed: `nm_plot_decomposition_stack()` stacked a total with its parts.** On
  `nm_decompose()`'s output it stacked `emi_total` (or `met_total`) beside the parts
  it is the sum of, counting them twice; by default (`exclude = NULL`) the total is
  left out now, so the emission stack adds up to `emi_total` and the meteorology
  stack to `observed`.
* **Fixed: sub-daily series were drawn on days.** `nm_plot_normalise()`,
  `nm_plot_decomposition_stack()`, the SCM plots and `nm_plot_effect_with_bands()`
  converted times to `Date`, so an hourly record put 24 points on each day; they
  keep the times now. `nm_plot_polar()` put north on the left (`start = -pi/2`)
  and stretched the circle over the data's directions; it now reads as a compass.
* **`nm_cycle_profiles()`** draws a record's mean by hour of day, day of week and
  month with 95% confidence intervals (or the IQR), as openair's
  `timeVariation`; the cycles default to those the record can show. Mirrors
  `normet-py`'s `cycle_profiles`.
* **Reports and figures in Chinese.** `nm_generate_html(lang = "zh")` writes the
  report's headings, labels and figure in Chinese; `options(normet.lang = "zh")`
  does the same for any figure's own texts. The words are `normet-py`'s.
* **`nm_scm()` documents what its pre-period fit can and cannot show**: the
  ridge features include the treated unit's own pre-period outcomes, so the fit
  flatters the counterfactual more the more donors there are (pure noise is
  fitted with a pre-period R-squared of 0.47 from the bundled panel's 103
  donors). Mirrors `normet-py`.

### Changed

* **Prepared for the first CRAN submission.** The Title now matches
  normet-py's ("Meteorological Normalisation, ..."), `DESCRIPTION` gained
  `Language: en-GB` and the Java requirement of the H2O backend, `NEWS.md`
  ships with the package, the README's links are absolute so they resolve on
  the CRAN page, `nm_plot_pdp()` and the trend, lag-diagnostics and run S3
  methods have help pages, and the `testthat` floor now matches the
  mocked-binding helpers the tests use.
* **Parallel loops register with `doParallel`.** The superseded `doSNOW`
  package was replaced by its successor, `doParallel`; the PSOCK clusters and
  the `foreach` loops are unchanged, and results are identical. The serial
  paths keep their progress bars; in the parallel branches of the SCM-all,
  placebo and PDP loops the bars now give way to the start/finish log lines.
* **Emission decomposition runs its stages in parallel processes.** The
  time-component stages are independent -- each freezes one more component
  and normalises with the same seed and sample count -- and LightGBM's R
  build predicts single-threaded (the macOS binary carries no OpenMP), so the
  five stages used one core in turn. They now run one stage per PSOCK worker
  with a serial resampler inside each (`nm_do_all_unc()`'s pattern). On the
  reference 5,793-row record at 100 samples: **65.0 s serial, 28.8 s on 4
  workers, 20.2 s on the default (5 workers)**, with results identical to
  the last bit. H2O models stay sequential: their prediction runs in the
  shared H2O cluster, which a worker process does not own.
* **Meteorology decomposition runs its coalitions in parallel processes.**
  Sequential attribution (the default) evaluates each coalition's
  `nm_normalise()` independently, yet the chain used one core in turn -- and
  every call started and stopped its own PSOCK cluster for a single
  resample, so the default `n_cores` was *slower* than serial. The
  coalitions now run one per PSOCK worker with a serial resampler inside.
  On the reference record at 20 samples, measured back to back under the
  same load: **default 37.6 s -> 12.5 s** (serial 33.6 s -> 25.6 s from the
  fixed-cost change), results identical to the last bit. Sampled and exact
  Shapley keep their memoised loop; H2O models stay sequential.
* **Fewer fixed costs in normalise and PDP.** A normalisation that resolves
  to one worker no longer starts a one-worker PSOCK cluster: `makeCluster(1)`
  plus `doParallel` registration plus the `foreach` round trip cost ~0.5 s per
  call at 5,793 rows and ~0.9 s at 300 samples, while the resampling they
  distribute takes ~0.9 s in-process. The batch loop now runs `lapply()`
  there. `nm_decompose(method = "emission")` calls `nm_normalise()` once per
  time component, so the saving compounds: 73.5 s -> 64.0 s at 100 samples,
  and a 300-sample normalisation 41.8 s -> 39.0 s (results bit-identical).
  `nm_pdp()` predicts each variable's whole grid in one stacked call instead
  of one call per grid point (the weekday curve 1.7 s -> 0.5 s; the
  benchmark's `temp`/`ws`/`weekday` request 9.6 s -> 7.8 s; identical
  results), and its single-worker path also skips the cluster.
* **H2O initialisation now uses the whole allocation.** `nm_init_h2o()` sized
  the cluster at `max(1, cores - 2)`, which on a 4-core job handed H2O two of
  the four cores while the LightGBM backend used all of them. The R side
  (resample, then upload) and the JVM (predict) run in sequential phases and
  never compete, so the reserve bought nothing: on the 4-core reference
  benchmark it made H2O normalisation 2.1x slower at 26,280 rows and 1.5x
  slower at 87,600 rows. The default is now the full allocation as reported by
  `.nm_available_cores()` -- still the *allocation*, not the machine, so a
  4-core SLURM job gets 4 and not the node's 166. H2O's own default
  (`nthreads = -1`) has always meant "all". Pass `n_cores` to override.

### Fixed

* **`cluster` is declared**: `nm_silhouette_curve()` scores with
  `cluster::silhouette()` but the package was undeclared, so `R CMD check`
  failed its examples and tests on macOS and Windows (recommended packages
  are not preinstalled there). `cluster` now sits in Suggests and the call
  says what to install when it is absent.
* **S3 signatures**: `summary.nm_trend_result()` and `summary.nm_trend_breaks()`
  name their first argument `object`, as the generic does.
* **Documentation**: grouped `@param a, b` lines parsed the first name only;
  `nm_bearing()`, `nm_haversine()`, `nm_scm_diagnostics()`,
  `nm_donor_spatial_summary()`, `nm_run_scm_staggered()` and
  `nm_plot_embedding_diagnostics()` now document every argument, as do the
  `print()`/`summary()`/`plot()`/`as.data.frame()` methods of the uncertainty
  decomposition and the pre-trend test.
* **Portability and check NOTEs**: an em dash in `nm_report()`'s HTML is a
  `\u2014` escape (the R code stays ASCII); `pnorm` is qualified as
  `stats::pnorm`; the ggplot `aes()` bindings of the embedding diagnostics
  and the event-study plot are declared.
* **Windows test drift**: the deterministic pins of the segmented trend test
  carry `tolerance = 1e-8` on the SSE-derived values (they sum to ~1e-10
  differently under MSVC, so the 1e-12 pin was red CI on Windows without
  catching any regression); the median-based pins stay exact.

* **`nm_do_all_unc()` (LightGBM) and the multi-site drivers work from a script
  or the console.** Called from the global environment, an argument such as
  `df = my1` reached the PSOCK workers as an unevaluated promise, which each
  worker then looked up in its own empty global environment: every ensemble
  member failed with "No outputs generated", and `nm_do_all_multisite()`,
  `nm_decompose_multisite()` and `nm_multisite_apply()` with "All per-site runs
  failed". The R Assistant's multi-site job ran this way too. The arguments are
  now evaluated before they are sent. Tests missed it because a `test_that()`
  block's environment travels with the closure; the new tests call from
  `globalenv()`.
* **Worker errors are reported.** A failed ensemble member is logged with its
  error, and the final error quotes the first one. A failed site is named in a
  warning with its error, and when every site fails the error lists them all.
  Both used to be replaced by `NULL`.
* **`nm_do_all_multisite(return_models = TRUE)` returns the models**, as a list
  named by site. They were assigned with `<<-` inside the workers, so the list
  always came back empty.
* **`nm_placebo_in_time()`'s `min_pre_period` and `placebo_every` are
  documented as what they count: the treated unit's observations, not days.**
  The defaults (30, 7) suit daily data; a monthly panel needs smaller values.
  The "No valid placebo cutoffs" warning now gives the counts it compared.
* **Parallel loops restore the sequential `foreach` backend.** A cluster that a
  function made itself is stopped on exit and `foreach::registerDoSEQ()` is
  called, so a later `%dopar%` in the caller no longer targets dead workers.
  A cluster passed in through `nm_normalise(cl = )` is registered for the call
  and left registered, as documented.
* **`nm_stop_h2o()` puts the caller's `no_proxy` back** after the shutdown
  request, instead of leaving the process-wide variable changed.
* **`nm_do_all_unc()`'s H2O branch no longer starts an idle PSOCK cluster**:
  nothing in that branch used it, and each member resolves its own resampling
  workers inside `nm_normalise_h2o()`.
* **The MCP job runner finds the package with a non-default library.** The
  `Rscript` child now receives this process's `.libPaths()`, so jobs work when
  `normet` is loaded from a devtools, temp or `renv` library. The job store now
  defaults to `mcp-r` under `tools::R_user_dir("normet", "data")` instead of
  `~/.normet/mcp-r`; `$NORMET_MCP_HOME` and `home =` still override it.

### Documentation

* **The README is a front page, and the manual moved to pkgdown articles.**
  The 563-line README is now a short overview (features, installation, a quick
  start, links). Its sections now live in eight articles under
  `vignettes/articles/`: data acquisition, the step-by-step normalisation,
  decomposition and uncertainty, causal inference, multi-site pipelines and
  caching, the two backends, figures and reports, and the desktop GUI. Their
  examples were checked against the current API. The old README used
  columns that `my1` and `scm` do not have, `results$out` for `$res`,
  `pollutant =` for `nm_openaq_locations()`'s `parameter =`, the ensemble
  result for `nm_plot_uncertainty_bands()`, and two internal cache helpers. The
  causal-inference article runs on the bundled `scm` panel when the site is
  built. `_pkgdown.yml` groups the articles, lists the datasets and S3 methods
  in the reference index, and sets up the home page sidebar.
  `nm_require()`, `nm_load_h2o()` and `.NM_POINT_MASS_FACTOR`, which are not
  exported, are now marked internal.
* **A package-level help page.** `?normet` (from `R/normet-package.R`) gives
  an overview of the three layers — weather normalisation, decomposition and
  uncertainty, causal inference — with links to the main entry points, the
  getting-started vignette and the user guide.
* **Community files and citation.** The project now has a Code of Conduct
  (Contributor Covenant 2.1), a security policy, an expanded contributing
  guide, GitHub issue and pull-request templates, `inst/CITATION`
  (`citation("normet")`) and `CITATION.cff`. The README's CRAN badge pointed
  at a package that is not on CRAN, so it was replaced with the GitHub version
  badge; the install instructions now give CRAN first, with
  `remotes::install_github()` for the development version.

# normet 0.0.1

* Initial CRAN-like release.
* Core features: meteorological normalisation, time-series decomposition, synthetic control methods (SCM/ML-SCM).
* Backends: H2O AutoML (default), lightgbm.
* Uncertainty quantification: bootstrap, jackknife, placebo-in-space, placebo-in-time.
