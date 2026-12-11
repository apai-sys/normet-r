# API Stability Classification for normet
#
# Ported from Python normet core/stability.py.
# Maps normet-r's exported APIs to explicit stability tiers:
#   - "stable":       supported public scientific, causal, IO, and plotting APIs
#   - "experimental": newer or research-stage surfaces whose signature/defaults
#                     may evolve (mirrors normet-py experimental modules such as
#                     counterfactual.harmonic and foundation.calibration)
#   - "internal":     exported infrastructure/plumbing helpers (logging, cache,
#                     hashing, condition constructors, low-level guards)

NULL

.NM_STABILITY_TIERS <- c("stable", "experimental", "internal")

.NM_STABLE_APIS <- c(
  # Core constants & column/feature helpers
  "DEFAULT_MET_BOUNDS",
  "MET_PHYSICAL_GROUPS",
  "TRAJ_QC_SUFFIXES",
  "nm_is_met",
  "nm_is_pollutant",
  "nm_is_trajectory_qc_column",
  # Core primitives & stability introspection
  "nm_api_stability",
  "nm_list_apis_by_stability",
  "nm_newey_west_se_mean",
  "nm_newey_west_se_slope",
  # Data preparation & feature engineering
  "nm_process_date",
  "nm_prepare_data",
  "nm_log1p_target",
  "nm_expm1_columns",
  "nm_cyclical_encode",
  "nm_wind_to_uv",
  "nm_add_lag_features",
  "nm_add_rolling_features",
  "nm_analyze_lag",
  "nm_add_met_physics_features",
  "nm_screen_aq_data",
  # Model training, prediction, persistence & interpretation
  "nm_build_model",
  "nm_train_model",
  "nm_predict",
  "nm_save_model",
  "nm_load_model",
  "nm_load_model_metadata",
  "nm_train_lgb",
  "nm_predict_lgb",
  "nm_init_h2o",
  "nm_train_h2o",
  "nm_predict_h2o",
  "nm_stop_h2o",
  "nm_extract_features",
  "nm_extract_features_h2o",
  "nm_feature_importance",
  "nm_feature_importance_h2o",
  "nm_model_feature_names",
  "nm_permutation_importance",
  "nm_pdp",
  "nm_ale",
  "nm_plot_pdp",
  # Cross-validation & evaluation metrics
  "nm_time_series_cv",
  "nm_blocked_time_cv",
  "nm_cv_score",
  "nm_Stats",
  "nm_modStats",
  "nm_modStats_grouped",
  "nm_exceedance_stats",
  "nm_compare_models",
  # Normalisation, decomposition, rolling & diagnostics
  "nm_normalise",
  "nm_normalise_h2o",
  "nm_normalise_lgb",
  "nm_normalise_auto",
  "nm_normalise_ext",
  "nm_crossfit_normalise",
  "nm_dml_normalise",
  "nm_compute_duan_smearing",
  "nm_rolling",
  "nm_decompose",
  "nm_decom_emi",
  "nm_decom_met",
  "nm_decom_emi_shapley",
  "nm_decom_met_treeshap",
  "nm_compare_attributions",
  "nm_shapley_interactions",
  "nm_cross_fit_decompose",
  "nm_suggest_met_groups",
  "nm_support_audit",
  "nm_diagnose_normalisation",
  # Pipelines & workflows
  "nm_do_all",
  "nm_do_all_unc",
  "nm_multisite_apply",
  "nm_do_all_multisite",
  "nm_decompose_multisite",
  "nm_config_single",
  "nm_config_unc",
  "nm_config_rolling",
  "nm_run_workflow",
  # Analysis: trends, events, chemistry, transport, uncertainty, verification
  "nm_infer_seasonal_period",
  "nm_mann_kendall",
  "nm_theil_sen",
  "nm_trend_breaks",
  "nm_trend",
  "nm_anomaly_scores",
  "nm_detect_events",
  "nm_hindsight_episode_counterfactual",
  "nm_ox_conservation_error",
  "nm_normalise_ox_invariant",
  "nm_normalise_regime_conditioned",
  "nm_gridded_receptor_model",
  "nm_wpscf",
  "nm_wcwt",
  "nm_build_footprint_matrix",
  "nm_invert_source_footprints",
  "nm_invert_multisite_footprints",
  "nm_cluster_trajectories",
  "nm_screen_donor_transport",
  "nm_decompose_uncertainty",
  "nm_pinball_loss",
  "nm_crps_from_quantiles",
  "nm_crps_from_samples",
  "nm_crps_observed",
  "nm_fair_crps_from_samples",
  "nm_crps_skill_score",
  "nm_interval_score",
  "nm_interval_coverage",
  "nm_pit_diagnostics",
  "nm_calibration_curve",
  # Causal inference & SCM
  "nm_prepare_panel",
  "nm_scm",
  "nm_run_scm",
  "nm_scm_all",
  "nm_scm_abadie",
  "nm_scm_ascm",
  "nm_scm_mcnnm",
  "nm_scm_robust",
  "nm_did_baseline",
  "nm_sdid",
  "nm_bayesian_scm",
  "nm_run_scm_staggered",
  "nm_deweathered_scm",
  "nm_transport_adjusted_scm",
  "nm_scm_diagnostics",
  "nm_loo_weight_stability",
  "nm_conformal_effect_interval",
  "nm_rmspe_ratio_test",
  "nm_conformal_inference",
  "nm_placebo_in_space",
  "nm_placebo_in_time",
  "nm_pre_trend_test",
  "nm_honest_did_bounds",
  "nm_haversine",
  "nm_bearing",
  "nm_donor_spatial_summary",
  "nm_spatial_summary",
  "nm_screen_donors",
  "nm_donut_hole_sensitivity",
  "nm_effect_bands_space",
  "nm_effect_bands_time",
  "nm_uncertainty_bands",
  "nm_plot_effect_with_bands",
  "nm_plot_uncertainty_bands",
  "nm_plot_event_study",
  # IO: tables, trajectories & environmental data fetchers
  "nm_table_suffixes",
  "nm_read_table",
  "nm_parse_dates",
  "nm_find_dates",
  "nm_on_clock",
  "nm_clock_to_utc",
  "nm_utc_to_clock",
  "nm_read_time_series",
  "nm_read_trajectory_tdump",
  "nm_load_source_regions",
  "nm_trajectory_endpoint_weights",
  "nm_trajectory_features",
  "nm_read_trajectory_endpoints",
  "nm_build_trajectory_features",
  "nm_join_trajectory_features",
  "nm_run_back_trajectories",
  "nm_eea_pollutant_codes",
  "nm_fetch_eea_data",
  "nm_list_eea_stations",
  "nm_fetch_eea_station",
  "nm_era5_aq_variables_default",
  "nm_fetch_era5_timeseries",
  "nm_arl_gdas1_base_url",
  "nm_gdas1_filenames",
  "nm_fetch_gdas1",
  "nm_openaq_locations",
  "nm_fetch_openaq_measurements",
  "nm_openaq_sensors",
  "nm_fetch_openmeteo_timeseries",
  "nm_ukaq_sources",
  "nm_list_ukaq_stations",
  "nm_fetch_ukaq_measurements",
  # Provenance, reporting & visualisation
  "nm_make_run",
  "nm_save_run",
  "nm_load_run",
  "nm_generate_html",
  "nm_report_to_markdown",
  "nm_plot_polar",
  "nm_plot_wind_rose",
  "nm_plot_pollution_rose",
  "nm_plot_pdp_grid",
  "nm_plot_decomposition_stack",
  "nm_plot_scm_dashboard",
  "nm_plot_normalise",
  "nm_plot_rolling",
  "nm_plot_bayesian_scm",
  "nm_plot_time_series",
  "nm_cycle_profiles",
  "nm_plot_receptor_grid",
  "nm_plot_trajectory_clusters",
  "nm_plot_footprint_inversion",
  "nm_plot_shapley_interactions",
  "nm_plot_honest_did",
  "nm_palette",
  "nm_colours",
  "nm_theme_normet",
  "nm_formula"
)

.NM_EXPERIMENTAL_APIS <- c(
  # Counterfactual harmonic models (normet.counterfactual.harmonic)
  "nm_harmonic_counterfactual",
  "nm_harmonic_fit",
  "nm_harmonic_predict",
  "nm_harmonic_evaluate",
  # Foundation calibration & embedding diagnostics (normet.foundation.*)
  "nm_adaptive_conformal_calibrate",
  "nm_silhouette_curve",
  "nm_embedding_projection",
  "nm_plot_embedding_diagnostics",
  # Research-stage SCM, synthetic benchmarks, and tool/server bridges
  "nm_mlscm",
  "nm_make_synthetic_benchmark",
  "nm_evaluate_benchmark",
  "nm_agent_tool",
  "nm_mcp_server"
)

.NM_INTERNAL_APIS <- c(
  # Condition constructors & experimental warning helper
  "nm_error",
  "nm_error_data",
  "nm_error_model",
  "nm_error_config",
  "nm_warn_experimental",
  # Logging, caching & hashing infrastructure
  "nm_get_logger",
  "nm_enable_default_logging",
  "nm_make_cache",
  "nm_dataframe_hash",
  "nm_config_hash",
  "nm_model_hash",
  # Low-level input validation assertions & process watchdog
  "nm_require_column",
  "nm_require_not_empty",
  "nm_require_no_nan_in",
  "nm_require_no_duplicates",
  "nm_h2o_watchdog"
)

.nm_api_stability_map <- function() {
  stats::setNames(
    c(
      rep("stable", length(.NM_STABLE_APIS)),
      rep("experimental", length(.NM_EXPERIMENTAL_APIS)),
      rep("internal", length(.NM_INTERNAL_APIS))
    ),
    c(.NM_STABLE_APIS, .NM_EXPERIMENTAL_APIS, .NM_INTERNAL_APIS)
  )
}


#' Query the Stability Tier of a normet API
#'
#' Return the API stability classification (\code{"stable"},
#' \code{"experimental"}, or \code{"internal"}) for a registered \code{normet}
#' function or constant, consistent with the stability taxonomy in
#' \code{normet-py}.
#'
#' Unexported package helpers beginning with \code{"."} that exist in the
#' \code{normet} namespace are classified as \code{"internal"}. Unknown or
#' unregistered names return \code{NULL}.
#'
#' @param name Character scalar naming a \code{normet} API symbol (e.g.
#'        \code{"nm_normalise"}, \code{"nm_harmonic_evaluate"}, or
#'        \code{"nm_get_logger"}).
#'
#' @return Character scalar: one of \code{"stable"}, \code{"experimental"}, or
#'         \code{"internal"}, or \code{NULL} if \code{name} is not registered.
#' @export
nm_api_stability <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) {
    stop("`name` must be a single non-empty character string.", call. = FALSE)
  }
  reg <- .nm_api_stability_map()
  if (name %in% names(reg)) {
    return(unname(reg[[name]]))
  }
  if (startsWith(name, ".")) {
    ns <- tryCatch(asNamespace("normet"), error = function(e) NULL)
    if (!is.null(ns) && exists(name, envir = ns, inherits = FALSE)) {
      return("internal")
    }
  }
  NULL
}


#' List normet APIs by Stability Tier
#'
#' Return sorted \code{normet} API symbol names belonging to a given stability
#' tier, or all tiers as a named list when \code{tier = NULL}.
#'
#' @param tier Optional character scalar: one of \code{"stable"},
#'        \code{"experimental"}, \code{"internal"}, or \code{NULL} (default)
#'        to return a named list of all three tiers.
#'
#' @return If \code{tier} is specified, a sorted character vector of API names
#'         in that tier. If \code{tier} is \code{NULL}, a named list with
#'         elements \code{stable}, \code{experimental}, and \code{internal},
#'         each a sorted character vector.
#' @export
nm_list_apis_by_stability <- function(tier = NULL) {
  if (is.null(tier)) {
    return(list(
      stable = sort(.NM_STABLE_APIS),
      experimental = sort(.NM_EXPERIMENTAL_APIS),
      internal = sort(.NM_INTERNAL_APIS)
    ))
  }
  if (!is.character(tier) || length(tier) != 1L || is.na(tier) ||
      !tier %in% .NM_STABILITY_TIERS) {
    stop(
      sprintf(
        "Unknown stability tier '%s'; expected one of 'stable', 'experimental', 'internal', or NULL.",
        paste(as.character(tier), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  switch(
    tier,
    stable = sort(.NM_STABLE_APIS),
    experimental = sort(.NM_EXPERIMENTAL_APIS),
    internal = sort(.NM_INTERNAL_APIS)
  )
}
