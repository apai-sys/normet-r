# Tests for R/nm_core_stability.r
# Consistent with normet-py main:src/normet/core/stability.py

test_that("nm_list_apis_by_stability returns complete, disjoint, sorted tiers", {
  all_tiers <- nm_list_apis_by_stability()
  expect_type(all_tiers, "list")
  expect_equal(names(all_tiers), c("stable", "experimental", "internal"))

  for (tier in c("stable", "experimental", "internal")) {
    syms <- nm_list_apis_by_stability(tier)
    expect_identical(syms, all_tiers[[tier]])
    expect_gt(length(syms), 0L)
    expect_identical(syms, sort(unique(syms)))
  }

  # Pairwise disjoint
  expect_length(intersect(all_tiers$stable, all_tiers$experimental), 0L)
  expect_length(intersect(all_tiers$stable, all_tiers$internal), 0L)
  expect_length(intersect(all_tiers$experimental, all_tiers$internal), 0L)

  # Every registered symbol exists in the normet namespace and round-trips
  ns <- asNamespace("normet")
  for (tier in names(all_tiers)) {
    for (sym in all_tiers[[tier]]) {
      expect_true(exists(sym, envir = ns, inherits = FALSE), info = paste("missing symbol:", sym))
      expect_identical(nm_api_stability(sym), tier)
    }
  }
})

test_that("nm_api_stability matches normet-py main stability taxonomy", {
  # Core stable APIs (mirrors normet-py _STABLE_MODULES & API_GROUPS)
  stable_expected <- c(
    "nm_normalise",
    "nm_do_all",
    "nm_decompose",
    "nm_rolling",
    "nm_theil_sen",
    "nm_gridded_receptor_model",
    "nm_cluster_trajectories",
    "nm_run_scm",
    "nm_conformal_inference",
    "nm_deweathered_scm",
    "nm_decompose_uncertainty",
    "nm_diagnose_normalisation",
    "nm_normalise_ox_invariant",
    "nm_crps_from_samples",
    "nm_hindsight_episode_counterfactual",
    "nm_newey_west_se_mean",
    "nm_api_stability",
    "nm_list_apis_by_stability"
  )
  for (sym in stable_expected) {
    expect_identical(nm_api_stability(sym), "stable", info = sym)
  }

  # Experimental APIs (mirrors normet-py _EXPERIMENTAL_MODULES + experimental SCM)
  experimental_expected <- c(
    "nm_harmonic_counterfactual",
    "nm_harmonic_fit",
    "nm_harmonic_predict",
    "nm_harmonic_evaluate",
    "nm_adaptive_conformal_calibrate",
    "nm_silhouette_curve",
    "nm_embedding_projection",
    "nm_plot_embedding_diagnostics",
    "nm_mlscm",
    "nm_make_synthetic_benchmark",
    "nm_evaluate_benchmark"
  )
  for (sym in experimental_expected) {
    expect_identical(nm_api_stability(sym), "experimental", info = sym)
  }

  # Internal infrastructure helpers
  internal_expected <- c(
    "nm_error",
    "nm_error_data",
    "nm_error_model",
    "nm_error_config",
    "nm_warn_experimental",
    "nm_get_logger",
    "nm_enable_default_logging",
    "nm_make_cache",
    "nm_dataframe_hash",
    "nm_require_column",
    "nm_h2o_watchdog"
  )
  for (sym in internal_expected) {
    expect_identical(nm_api_stability(sym), "internal", info = sym)
  }
})

test_that("nm_api_stability handles dot-prefixed internals, unknowns, and invalid inputs", {
  expect_identical(nm_api_stability(".nm_conformal_threshold"), "internal")
  expect_null(nm_api_stability("nm_nonexistent_symbol"))
  expect_null(nm_api_stability(".nm_nonexistent_internal"))

  expect_error(nm_api_stability(character(0)), "character")
  expect_error(nm_api_stability(c("nm_normalise", "nm_do_all")), "character")
  expect_error(nm_api_stability(NA_character_), "character")
  expect_error(nm_api_stability(""), "character")
  expect_error(nm_api_stability(123), "character")

  expect_error(nm_list_apis_by_stability("deprecated"), "Unknown stability tier")
  expect_error(nm_list_apis_by_stability(c("stable", "experimental")), "Unknown stability tier")
  expect_error(nm_list_apis_by_stability(42), "Unknown stability tier")
})
