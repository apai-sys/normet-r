# normet 0.3.1

### Added

* **Deterministic fast-track normalisation**: `nm_normalise()`,
  `nm_normalise_lgb()`, `nm_normalise_h2o()`, `nm_normalise_auto()`,
  `nm_crossfit_normalise()`, `nm_dml_normalise()`, `nm_decompose()`,
  `nm_decom_emi()`, `nm_decom_met()`, `nm_rolling()`, `nm_do_all()` and
  `nm_do_all_unc()` gain `method = "auto" | "fast" | "quantized" | "mc"`,
  `n_strata = 160L` (tail-refined piecewise-constant edges with concentration-
  scale representative bias correction and exact constant-model pinning), and
  `return_discretisation_band = FALSE`. `nm_do_all()` also adds
  `normalise_method = "standard" | "dml"`, and `nm_long_term_series()` extracts
  the separated long-term component from a decomposition table.
* **Causal-physics suite (thermal mediation, EIV & stability)**:
  `nm_add_met_physics_features()` gains `include_stability = FALSE` (nocturnal
  cooling rate, diurnal temperature range, shear stability, HDD/CDD,
  `dtheta_dz`, bulk Richardson, radiative cooling flux, mechanical mixing
  scale). New exports `nm_normalise_path_conditional()` (Estimands A/B/C),
  `nm_audit_thermal_mediation()` (RKD/HDD/CDD + switch RDD with Andrews HAC),
  `nm_normalise_tracer_ratio()`, `nm_calibrate_met_errors()`,
  `nm_simex_deweather()`, `nm_audit_diurnal_eiv()`, and `nm_fuse_latent_blh()`
  (pure-R 1-D RTS Kalman smoother). `nm_diagnose_normalisation()` integrates
  `nm_counterfactual_separability_audit()` alongside automatic thermal-mediation
  and diurnal-EIV audits.
* **Pure-R World Model stack**: `nm_world_model_config()`,
  `nm_fit_world_model()`, `nm_wm_encode()`, `nm_wm_decode()`,
  `nm_wm_normalise()`, `nm_to_normet_frame()`, `nm_wm_rollout()`,
  `nm_wm_audit()`, `nm_wm_operating_window()`, `nm_wm_save()`, `nm_wm_load()`,
  Action-Conditioned JEPA (`nm_fit_latent_jepa()`, `nm_jepa_predict_latents()`,
  `nm_jepa_anomaly_scores()`, `nm_detect_jepa_events()`,
  `nm_jepa_select_donors()`, `nm_jepa_scm()`), hierarchical multi-site world
  models (`nm_fit_multisite_world_model()`, `nm_wm_multisite_decompose()`,
  `nm_wm_local_anomaly_scores()`, `nm_wm_regional_what_if()`), world-model
  plots (`nm_plot_separability_landscape()`, `nm_plot_rollout()`,
  `nm_plot_jepa_anomalies()`), and world-model benchmarks
  (`nm_benchmark_world_models()`, `nm_benchmark_interaction_sweep()`).
* **Trend, HAC, scoring, calibration & utilities**: `nm_infer_seasonal_period()`
  and `seasonal_period = "auto"` with grid-slot Hirsch–Slack–Smith seasonal
  Mann-Kendall, seasonal Kendall slope (`nm_theil_sen(seasonal_period = ...)`),
  and deseasonalised AR(1)/block-bootstrap residuals; centralised zero-LAPACK
  HAC helpers `nm_newey_west_se_mean()` and `nm_newey_west_se_slope()` with
  corrected Andrews (1991) Bartlett bandwidth; `nm_ox_conservation_error()`;
  `nm_hindsight_episode_counterfactual()`; `nm_adaptive_conformal_calibrate()`;
  `nm_benchmark_interaction_diagnostics()` + `F6_interaction_dial` +
  `shuffle_control`; `nm_is_met()` / `nm_is_pollutant()`; `nm_api_stability()`
  / `nm_list_apis_by_stability()`; `nm_plot_wind_rose()` /
  `nm_plot_pollution_rose()`; Okabe-Ito `nm_colours`; EEA Parquet API with
  `nm_list_eea_stations()` / `nm_fetch_eea_station()`; `extra_images` in
  `nm_generate_html()`; `n_cores` on `nm_build_model()` / `nm_train_model()` /
  `nm_train_lgb()` / `nm_cv_score()`; and 44-tool `nm_mcp_server()` with
  `toolset = "all" | "core"` and OS file-locked job runner (`Suggests: filelock`).
* **Statistical & robustness fixes**: exact MAE `nm_crps_observed()`, exact
  constituent mass sums in `nm_normalise_ox_invariant()`, IQR-standardised
  Isolation Forest scores with uniform `k` threshold, observed-only harmonic
  fitting + out-of-sample validation + `1e-3` floor + `residual_carryover`,
  HAC rewrite of `nm_conformal_effect_interval()`, mid-pre-period
  `nm_honest_did_bounds(method = "smoothness")`, centred compass sectors,
  3-fold CV default `lam` in `nm_scm_mcnnm()`, 1–2 donor support in `nm_scm()`,
  missing-exposure and `ok_t` fixes in `nm_transport_adjusted_scm()`,
  incremental expansion + `ci_connected` in `nm_conformal_inference()`, zero
  floor on `log1p` back-transforms, leak-free `nm_cv_score(impute = "median")`,
  `subset` filtering in grouped `nm_modStats()`, random-split `embargo` guard,
  non-finite `sample_weight` cleaning, quantile-name collision check,
  non-covariate `conditional_on` forwarding, `"set"` in normalise cache key,
  direct-file / auto-discovery `nm_load_model()`, non-`data.frame` report
  rendering without `&amp;mdash;` double-escaping, `nm_plot_pdp_grid()`
  continuous detection and variable-aware axes, and `.nm_cosine_diss()`
  dimension/zero-norm fixes.
* **Normalise v2**: `nm_normalise_lgb()` and `nm_normalise_h2o()` gain
  `conditional_on` (filter the resampling pool by a condition), `conditional_k`
  (draw only among a row's k nearest neighbours in the fixed numeric
  covariates), `stratify_by` (draw within calendar strata — `month`, `season`,
  `hour`, `weekday` or a column), `sampling = "balanced"` (every position in
  the pool is visited before any is repeated, so a full cycle reproduces the
  population mean exactly), `block_hours` (contiguous pool blocks),
  `paired = "additive" | "ratio" | "log_ratio"` (append `factual`,
  `weather_effect` and an anomaly-preserving `paired` series),
  `return_mc_se` (per-date Monte Carlo standard error) and log-scale
  back-transform modes `back_transform = "geometric" | "arithmetic" |
  "smearing"`. `nm_compute_duan_smearing()` exports Duan's factor;
  `nm_generate_resampled()` gains the stratified, kNN and block draws, and a
  pool's draws are keyed by a hash of its name so they do not move when other
  variables or pools change. Mirrors `normet-py`
  (feature/prep-model-eval-v2).
* **Cross-fitting**: `nm_crossfit_normalise()` fits and normalises each
  blocked time-series fold out of sample, with an embargo, leak-free per-fold
  imputation (`train_median`, `time_interp`, `none`), per-fold lightgbm or
  H2O models, OOF metrics and Duan smearing factors. `nm_blocked_time_cv()`
  exposes the underlying contiguous-block split.
* **Diagnostics**: `nm_diagnose_normalisation()` reports the weather-removal
  fraction (linear and nonlinear), per-variable Spearman attenuation and
  sign-flip over-correction flags, marginal and kNN support, MC standard
  errors and residual (train/test overfit) diagnostics;
  `nm_support_audit()` reports marginal range support and the pool-internal
  kNN extrapolation envelope. Mirrors `normet-py`
  (feature/prep-model-eval-v2).
* `FNN` is suggested for the kNN paths; without it the same distances are
  computed by a brute-force fallback.
* **Decomposition v2**: `nm_decompose()`, `nm_decom_emi()` and
  `nm_decom_met()` gain `stratify_by` (resample within calendar-aware
  strata, each calendar variable active only once its time feature is
  frozen), `conditional_k` (on-manifold kNN resampling), `scale =
  "multiplicative"` (LMDI log-scale contributions with `{component}_factor`
  columns), `log_transform`, and on the meteorological path
  `include_diagnostics` (`predicted`, `met_explained`, `residual`) and
  `return_uncertainty` (paired per-seed Monte Carlo SEs combined with the
  permutation-sampling SE; point estimates unchanged). `nm_decom_emi()`
  adds `exact_base`: the fully resampled base is one analytic mean
  prediction over the reference pool, so `emi_noise` is exactly zero.
  New exports: `nm_decom_emi_shapley()` (exact or antithetic-sampled event
  Shapley with second-order interactions), `nm_shapley_interactions()`
  (Grabisch–Roubens main effects and pairwise terms over the 2^k
  coalitions, with closure against `met_explained`),
  `nm_decom_met_treeshap()` (LightGBM TreeSHAP, with optional feature
  groups), `nm_compare_attributions()`, `nm_cross_fit_decompose()`
  (blocked/embargoed out-of-sample decomposition with training-only
  imputation), `nm_suggest_met_groups()` and `MET_PHYSICAL_GROUPS`.
  Mirrors `normet-py` (feature/prep-model-eval-v2).
* **PDP/ALE v2**: `nm_pdp()` and `nm_pdp_h2o()` accept `log_transform`
  and the three `back_transform` modes (with `smearing_factor`), and
  `nm_ale()` adds accumulated local effects with quantile bins, local
  finite differences and bin-count-weighted centring. Mirrors `normet-py`
  (feature/prep-model-eval-v2).
* **Rolling v2**: `nm_rolling()` takes floor-day window bounds, a
  window-local pool by default (or an external `resample_df`), forwards
  the normalise-v2 options, can refit a model per window
  (`refit_per_window`, `min_pool_rows`), reads the `paired` series when
  present and adds `rolling_mean`, `rolling_std` and `n_windows` with
  `include_summary`. Mirrors `normet-py` (feature/prep-model-eval-v2).
* **Metrics v2**: `nm_Stats()` and `nm_modStats()` gain the extended skill
  scores `NSE`/`R2_oos`, `KGE`, `NRMSE`, `FB`/`FE`, `MG`/`VG`, `Spearman`,
  `slope`/`intercept`; `effective_n` adjusts the correlation p-value for
  lag-1 autocorrelation, and `nm_modStats()` adds `by` grouping
  (`season`/`month`/`hour`/`weekday`/`year`/`day_of_year` or a column,
  with `weekday_start`), a custom `predictor`, and a log-fit path
  (`log_transform`, `back_transform`, `smearing_factor`).
  `nm_exceedance_stats()` reports the contingency table and upper-tail
  scores at a threshold; `nm_compare_models()` compares two models with a
  circular moving-block bootstrap interval and a Newey-West
  Diebold-Mariano test. `nm_cv_score()` gains `strategy =
  "walk_forward" | "blocked"`, `embargo`, fold-local predictor imputation
  (`train_median`, `time_interp`; the validation target is never
  imputed), log-scale fitting with arithmetic/smearing inversion,
  `include_pooled` and `return_oof`. Mirrors `normet-py`
  (feature/prep-model-eval-v2).
* **Probabilistic verification v2**: `nm_fair_crps_from_samples()` (the
  unbiased Ferro 2014 ensemble CRPS), `nm_crps_skill_score()`,
  `nm_interval_score()` (Winkler / Gneiting-Raftery),
  `nm_interval_coverage()` (explicit bounds, symmetric quantile pairs or
  `qNNN` columns), `nm_pit_diagnostics()` (randomized PIT, histogram,
  KS test and calibration diagnosis) and `nm_calibration_curve()`
  (quantile or uniform bins with conditional bias). Mirrors `normet-py`
  (feature/prep-model-eval-v2).
* **Preparation v2**: `nm_prepare_data()` and `nm_build_model()` gain
  `deduplicate` (`"raise"`, `"first"`, `"last"`, `"mean"`; the default
  keeps duplicate timestamps with a warning), `strict_covariates` (an
  absent non-calendar covariate is an error rather than a dropped column),
  `impute = "time_interp"` with `max_gap` and `circular_cols` (angular
  degrees interpolated through `sin`/`cos`), and split-local imputation:
  statistics come from the training rows only, and interpolation never
  crosses from testing into training. `nm_add_date_variables()` derives
  calendar features from UTC by default, or from the date column's civil
  time with `local_time = TRUE`; `date_unix` is always the UTC epoch.
  `nm_check_data()` gains `strict_covariates`; `nm_impute_values()` gains
  the split-aware strategies. Mirrors `normet-py`
  (feature/prep-model-eval-v2).
* **Feature engineering v2**: `nm_add_lag_features()`,
  `nm_add_rolling_features()` and `nm_analyze_lag()` take `freq`, placing
  rows on a complete date grid so a missing timestamp yields `NA` instead
  of a shift over unequal spacing; lag diagnostics use pairwise-complete
  ACF/PACF, and the pre-whitening filter's AR order is selected by the
  same AIC search as `normet-py`'s statsmodels call.
  `nm_add_met_physics_features()` derives `u_wind`/`v_wind`,
  `ventilation_coef`, `vpd`, `dewpoint_depression` and `rh_derived`
  (Magnus), detecting Kelvin input; `nm_screen_aq_data()` flags negative
  and above-max values, flatlined runs, out-of-bounds MET variables
  (`DEFAULT_MET_BOUNDS`) and IQR outliers, on the whole frame or per
  `group_col`. Mirrors `normet-py` (feature/prep-model-eval-v2).
* **Model evaluation v2**: `nm_model_feature_names()` returns the
  predictors in training order; `nm_predict()` gains
  `strict_features`. `nm_permutation_importance()` measures held-out
  block-permutation importance under RMSE/MGE/MAE/NSE/R2, with the log
  back-transform options. `nm_save_model()` writes a JSON metadata
  sidecar beside the model recording the normet version, backend, save
  time, feature order and caller metadata; `nm_load_model_metadata()`
  reads it, and `nm_load_model(return_metadata = TRUE)` returns both.
  `nm_train_lgb()` gains `objective` (regression/l1/huber/fair/tweedie/
  poisson/quantile) with its CV metric, `alpha`, `tweedie_variance_power`,
  blocked CV (`cv_strategy`, `cv_embargo`), `sample_weight` and
  `native_nan`; `deterministic = TRUE` pins LightGBM's own seeds.
  `nm_train_model()` / `nm_build_model()` forward the preparation and
  weight options, and H2O rejects sample weights explicitly. Mirrors
  `normet-py` (feature/prep-model-eval-v2).
* **Pipeline v2**: `nm_do_all()` gains the preparation options and
  `cross_fit` (leak-free blocked out-of-fold normalisation through
  `nm_crossfit_normalise()`). `nm_do_all_unc()` gains
  `unc_method = "block_bootstrap" | "crossfit_ensemble"`, `block_length`,
  seed-keyed member weighting (`weighted_method`), `ci_method =
  "quantile" | "student_t"` and normalise-v2 forwarding, so weather
  uncertainty can be drawn from circular blocks or from out-of-fold
  members. `nm_do_all_multisite()` gains `reference_pool` (a data frame,
  or `"pooled"` for one regional baseline built from every site) and
  `on_error = "warn" | "raise"`, and reports failed sites. Mirrors
  `normet-py` (feature/prep-model-eval-v2).
* **Donor screening v2**: `nm_screen_donor_transport()` screens a donor
  pool with back-trajectories — in `"donor_back"` mode a donor whose own
  trajectories pass over the treated receptor at a BLH-coupled height is a
  downwind spillover; in `"treated_back"` mode a donor lying under the
  treated unit's coupled inflow is upwind. `nm_screen_donors()` combines
  that screen with the donut-hole distance band and optional compass-sector
  exclusions, returning kept and dropped donors with their reasons and a
  spatial summary; `nm_donut_hole_sensitivity()` refits the chosen SCM
  backend across donut radii and the transport-screened pool, reporting the
  ATT, pre-period quality and effective donor count per specification with
  the fits attached. `nm_is_trajectory_qc_column()` and
  `TRAJ_QC_SUFFIXES` expose the trajectory quality-column test. Mirrors
  `normet-py` (feature/prep-model-eval-v2).
* **Honest DiD and conformal inference v2**: `nm_honest_did_bounds()`
  implements the Rambachan-Roth (2023) sensitivity bounds for
  parallel-trend violations under the `"relative_magnitude"`,
  `"level_magnitude"` and `"smoothness"` restrictions, with Newey-West
  HAC standard errors, Imbens-Manski uniform intervals and exact breakdown
  values where zero enters the identified set and the robust interval.
  `nm_pre_trend_test()` gains `se_type = "hac"` (with `maxlags`), keeping
  `"ols"` as the default so existing verdicts are unchanged.
  `nm_conformal_inference()` adds the Chernozhukov-Wuthrich-Zhu (2021)
  refitting conformal interval: the backend is refit at every candidate
  null effect on the full horizon, with circular or iid time permutations,
  grid-plus-bisection inversion and an optional pointwise band. Mirrors
  `normet-py` (feature/prep-model-eval-v2).
* **Harmonic counterfactual v2**: `nm_harmonic_counterfactual()` specifies
  a calendar counterfactual with a 168-cell day-of-week x hour
  interaction, a linear trend, annual Fourier harmonics, an optional
  bank-holiday indicator and optional standardised (and squared)
  covariates; `nm_harmonic_fit()` selects the Ridge penalty by time-blocked
  cross-validation and can measure a held-out validation tail,
  `nm_harmonic_predict()` extrapolates the BAU baseline, and
  `nm_harmonic_evaluate()` reports the intervention impact with parametric
  or moving-block bootstrap p10/p90 bounds, a HAC net-impact standard error
  and a `summary_metrics` table. Mirrors `normet-py`
  (feature/prep-model-eval-v2).
* **Transport and causal plots**: `nm_plot_receptor_grid()` (WPSCF/WCWT
  field with receptor and optional region outlines),
  `nm_plot_trajectory_clusters()` (cluster centroids plus vertical profile
  or TSV elbow), `nm_plot_footprint_inversion()` (ranked contributions
  with intervals, rolling intensities or fit series),
  `nm_plot_shapley_interactions()` (main effects on the diagonal, pairwise
  interactions off it) and `nm_plot_honest_did()` (identified set and
  robust interval across `M`, with the breakdown marked). Mirrors
  `normet-py` (feature/prep-model-eval-v2).

* **Transport physics**: `nm_trajectory_features()` now weights endpoints by
  boundary-layer contact (`nm_trajectory_endpoint_weights()`: heights above
  the mixing depth are screened, and the sensitivity is `1000 / max(blh, 100 m)`),
  can apply exponential transport decay and strictly causal downstream wet
  scavenging, and reports straightness, the inflow and distance-weighted mean
  bearings as sine/cosine pairs, endpoint-weighted `rain_mm`,
  `blh_contact_frac`, physical per-region `footprint_<name>` exposure and
  multi-scale horizon slices (`horizons_h`, columns suffixed `_<h0>_<h1>h`).
  These Layer-1 descriptors are opt-in: `physics = FALSE` omits them (and the
  physical weighting) while keeping the path, height, residence,
  rainfall-sum and boundary-layer-mean columns. `nm_read_trajectory_endpoints()`
  returns the endpoint table the analyses take, removing duplicates on the
  whole trajectory (start coordinates and id, not just the arrival time and
  release height), so two receptors' timestamp-named tdump files both
  survive. `nm_run_back_trajectories()` runs several start heights in one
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
* **DML deweathering**: `nm_dml_normalise()` is a partially linear
  double-machine-learning normaliser: a DCT-II cosine "slow trend" of the
  target (cutoff-days harmonic count, ridge penalty) is removed in blocked,
  embargoed folds, the meteorological signal is fitted on the residual by the
  lightgbm or H2O backend with `date_unix`/`year` excluded from its features,
  and a global smooth baseline is fitted on the out-of-fold residuals. The
  result (`nm_dml_result`) carries the normalised series (`observed`,
  `normalised`, `paired`, optional quantiles and MC standard errors),
  out-of-fold metrics, the fold models and the smearing factors, and forwards
  the normalise-v2 options. Mirrors `normet-py` (PR #10); R's RNG and backend
  differ, so results are reproducible but not draw-identical to Python.
* **Normalise options**: `nm_normalise_lgb()`, `nm_normalise_h2o()` and
  `nm_normalise()` gain `control_variates` (a zero-mean ridge linear control
  variate on the resampled covariates, with the per-stratum conditional
  expectation when `stratify_by` is set) and `block_mode =
  "independent" | "markov"` (a Markov bridge between contiguous pool blocks).
  Both default off and leave existing results unchanged. Mirrors `normet-py`
  (PR #10).
* **Conserved Ox-NOx chemistry**: `nm_normalise_ox_invariant()` deweathers
  Ox (O3 + NO2) and NOx (NO + NO2, or NO2 when NO is absent) in molar
  coordinates, fits an f_NO2 partition model, and reports the conserved
  species, the titration reallocation and the conservation error
  (`nm_ox_invariant_result`); `nm_normalise_regime_conditioned()` adds the
  precursor-regime effect and the unconditioned comparator
  (`nm_regime_conditioned_result`). Both take `unit = "ug_m3" | "ppb"` and
  `method = "dml" | "crossfit" | "standard"`. Mirrors `normet-py` (PR #10).
* **Memory meteorology features**: `nm_add_met_physics_features()` gains
  `include_memory = TRUE` with `residence_tau_hours`, `ssrd_col` and
  `precip_col`, adding the causal-EMA `stagnation_memory`,
  `photochemical_dose` and `wet_scavenging_memory` features, and `group_col`
  to restart the memory state at each site of a panel; default
  (`FALSE`) leaves the existing feature set unchanged. Mirrors `normet-py`
  (PR #10, PR #12).
* **Causal coupling**: `nm_deweathered_scm()` deweathers every unit in the
  panel (DML, cross-fit or standard engine), fits the chosen SCM backend on
  the deweathered panel, and splits the uncertainty into meteorological
  resampling and SCM matching (`se_total = hypot(se_met, se_scm)`, with the
  met variance share); `nm_transport_adjusted_scm()` estimates a
  spillover coefficient from post-period within-timestamp donor contrasts
  against footprint exposure (Newey-West HAC standard error) and reports the
  naive and debiased ATT. Sub-daily panels keep their own timeline; the
  timestamp-resolving backends use their fitted path, daily backends are
  broadcast. Mirrors `normet-py` (PR #10).
* **Multi-receptor inversion**: `nm_invert_multisite_footprints()` fits
  shared region coefficients across sites with per-site intercepts, optional
  spatial smoothing, automatic ridge selection, non-negativity and a
  moving-block bootstrap (`nm_multisite_inversion_result`); its default
  series order prefers a deweathered `normalised`/`emi_total` column over
  `observed`. Mirrors `normet-py` (PR #10).
* **Synthetic benchmarks**: `nm_make_synthetic_benchmark()` generates the
  F1-F5 ground-truth families (additive, multiplicative, Ox-NOx titration,
  non-stationary trend break and transport) with synoptic meteorology and
  known emission truth; `nm_evaluate_benchmark()` scores a result with
  NRMSE, bias, event recovery, absorption, WRF and Pearson correlation. R's
  RNG differs from numpy, so the tests assert structural identities and
  perfect-truth recovery. Mirrors `normet-py` (PR #10).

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

* **`block_mode = "markov"` needs `block_hours > 1`**: with `NULL` or `1`
  the Markov bridge never engages, so the setting was a silent no-op equal
  to independent resampling. `nm_normalise()`, `nm_do_all()`,
  `nm_do_all_unc()` and `nm_crossfit_normalise()` now refuse it;
  `nm_do_all_unc()` and `nm_crossfit_normalise()` also gain the
  `block_mode`/`control_variates` pass-through they lacked. Mirrors
  `normet-py`'s remaining-todo audit (PR #15). The window's SCM design frame
  now carries the meteorological covariates and the spillover exposure the
  staged backends read, and the conserved-Ox NO selector offers an explicit
  "(none)" entry, as normet-py's does (PR #15).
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
* **The job lock holds on Windows.** `running.lock` was taken on a `.part`
  file and renamed into place, which is atomic on POSIX but fails on Windows,
  where an open handle blocks the rename: live jobs carried no advisory lock
  and the PID-reuse guard was inert there. The lock is now taken on the final
  name, and a reader that finds it unlocked and younger than the start grace
  falls back to the PID checks instead of calling the job dead.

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
