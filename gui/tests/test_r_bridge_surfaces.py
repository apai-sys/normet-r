"""The window's R bridge for normet-py's v3 surfaces: engines, benchmarks, SCM backends.

These are the R-own modules (``nm/_r.py``, ``nm/causal``, ``nm/eval``) behind PR #12's
GUI: each takes normet-py's keyword arguments, maps them to the R function's, and
returns normet-py's shape. The R arithmetic itself is covered by the package's own
tests; here the mapping is pinned without spawning R, and the benchmark path is
checked against R once.
"""

from __future__ import annotations

import numpy as np
import pandas as pd
import pytest

from normet_r_gui import _rpc
from normet_r_gui.nm import _r
from normet_r_gui.nm.causal import deweathered_scm, transport_adjusted_scm
from normet_r_gui.nm.eval.benchmarks import evaluate_benchmark, make_synthetic_benchmark

needs_r = pytest.mark.skipif(not _rpc.rscript(), reason="Rscript not found")


@pytest.fixture()
def calls(monkeypatch):
    """Record ``_rpc.call`` (and answer with the test's payload)."""

    def install(payload):
        seen: list[tuple[str, tuple, dict]] = []

        def fake(fn, *args, **kwargs):
            seen.append((fn, args, kwargs))
            return payload

        monkeypatch.setattr(_rpc, "call", fake)
        return seen

    return install


def _frame(**cols) -> pd.DataFrame:
    out = pd.DataFrame(cols)
    if "date" not in out.columns:
        out.insert(0, "date", pd.to_datetime(["2020-01-01"] * len(out)))
    return out


def test_normalise_forwards_the_resampling_options(calls):
    seen = calls(_frame(observed=[1.0], normalised=[0.5]))
    out = _r.normalise(
        _frame(value=[1.0]),
        "model",
        variables_resample=["ws"],
        control_variates=True,
        block_mode="markov",
        block_hours=6,
    )
    fn, _, kw = seen[0]
    assert fn == "nm_normalise"
    assert kw["control_variates"] is True
    assert kw["block_mode"] == "markov" and kw["block_hours"] == 6
    assert isinstance(out.index, pd.DatetimeIndex)


def test_met_physics_features_forward_the_memory_and_the_site(calls):
    payload = _frame(value=[1.0], u_wind=[0.5], v_wind=[0.5], vpd=[0.2])
    seen = calls(payload)
    out = _r.add_met_physics_features(
        _frame(value=[1.0], ws=[1.0], wd=[180.0]),
        include_memory=True,
        group_col="site",
    )
    fn, args, kw = seen[0]
    assert fn == "nm_add_met_physics_features"
    assert kw["include_memory"] is True and kw["group_col"] == "site"
    assert "u_wind" in out.columns


def test_dml_normalise_returns_normet_pys_result(calls):
    seen = calls(
        {
            "normalised": _frame(observed=[1.0], normalised=[0.5], fold=[1]),
            "oof_metrics": pd.DataFrame({"fold": ["all"], "rmse": [0.1]}),
            "n_splits": 3,
        }
    )
    out = _r.dml_normalise(
        _frame(value=[1.0]),
        "value",
        covariates=["ws", "day_julian"],
        variables_resample=["ws"],
        cutoff_days=12.0,
        n_splits=3,
        n_samples=50,
    )
    fn, _, kw = seen[0]
    assert fn == "nm_dml_normalise"
    assert kw["covariates"] == ["ws", "day_julian"]
    assert kw["cutoff_days"] == 12.0 and kw["n_splits"] == 3
    assert isinstance(out.normalised.index, pd.DatetimeIndex)
    assert out.oof_metrics["fold"].tolist() == ["all"]


def test_ox_engine_returns_its_species_frame(calls):
    species = _frame(O3_observed=[1.0], O3_normalised=[0.2], NO2_observed=[2.0])
    seen = calls({"species": species, "conservation_max_err": 1e-12})
    out = _r.normalise_ox_invariant(
        _frame(O3=[1.0], NO2=[2.0], NO=[0.5]),
        o3_col="O3",
        no2_col="NO2",
        no_col="",
        covariates=["ws"],
        unit="ppb",
        method="crossfit",
    )
    fn, _, kw = seen[0]
    assert fn == "nm_normalise_ox_invariant"
    assert kw["no_col"] == "" and kw["unit"] == "ppb" and kw["method"] == "crossfit"
    assert list(out.species.columns)[:2] == ["O3_observed", "O3_normalised"]
    assert out.conservation_max_err == pytest.approx(1e-12)
    # The window's "(none)" reaches the bridge as None; R's default is "NO",
    # so the empty-string sentinel must be sent explicitly (a None kwarg is
    # dropped before the request is written).
    _r.normalise_ox_invariant(
        _frame(O3=[1.0], NO2=[2.0], NO=[0.5]), no_col=None, covariates=["ws"]
    )
    assert seen[1][2]["no_col"] == ""


def test_regime_engine_returns_the_conditioned_series(calls):
    seen = calls({"normalised": _frame(observed=[1.0], normalised=[0.5])})
    out = _r.normalise_regime_conditioned(
        _frame(O3=[1.0], NO2=[2.0]),
        "O3",
        ["NO2"],
        covariates=["ws", "NO2"],
        variables_resample=["ws"],
    )
    fn, args, kw = seen[0]
    assert fn == "nm_normalise_regime_conditioned"
    assert args[1] == "O3" and args[2] == ["NO2"]
    assert isinstance(out.normalised.index, pd.DatetimeIndex)


def test_shapley_interactions_returns_the_summary(calls):
    seen = calls(
        {
            "decomposition": _frame(observed=[1.0], emi_total=[0.1], met_total=[0.4]),
            "summary": pd.DataFrame({"term": ["ws"], "mean": [0.1], "mean_abs": [0.2]}),
        }
    )
    out = _r.shapley_interactions(
        _frame(observed=[1.0], value=[1.0]),
        "model",
        covariates=["ws"],
        groups={"met": ["ws"]},
        n_samples=10,
    )
    fn, args, kw = seen[0]
    assert fn == "nm_shapley_interactions"
    assert args[0] is not None and kw["model"] == "model"
    assert kw["groups"] == {"met": ["ws"]}
    assert out.summary["term"].tolist() == ["ws"]


def test_deweathered_scm_returns_the_att_and_bands(calls):
    seen = calls(
        {
            "synthetic": _frame(observed=[1.0], synthetic=[0.9], se_total=[0.1]),
            "att": -2.5,
            "att_se_total": 0.7,
        }
    )
    out = deweathered_scm(
        _frame(code=["MY1", "ABD"], value=[1.0, 2.0]),
        unit_col="code",
        treated_unit="MY1",
        cutoff_date="2020-01-01",
        donors=["ABD"],
        covariates=["ws"],
        deweather_method="standard",
    )
    fn, _, kw = seen[0]
    assert fn == "nm_deweathered_scm"
    assert kw["unit_col"] == "code" and kw["treated_unit"] == "MY1"
    assert kw["covariates"] == ["ws"] and kw["deweather_method"] == "standard"
    assert out.att == pytest.approx(-2.5)
    assert out.att_se_total == pytest.approx(0.7)
    assert "se_total" in out.synthetic.columns


def test_transport_scm_takes_a_column_name_or_a_frame(calls):
    payload = {"synthetic": _frame(observed=[1.0], synthetic_naive=[0.9]), "att_naive": -2.0,
               "att_debiased": -1.5}
    seen = calls(payload)
    df = _frame(code=["MY1", "ABD"], value=[1.0, 2.0], exposure=[0.0, 1.0])
    transport_adjusted_scm(
        df, unit_col="code", treated_unit="MY1", cutoff_date="2020-01-01",
        donors=["ABD"], spillover_exposure="exposure",
    )
    assert seen[0][2]["spillover_exposure"] == "exposure"
    wide = pd.DataFrame({"date": pd.to_datetime(["2020-01-01"]), "ABD": [0.0]})
    transport_adjusted_scm(
        df, unit_col="code", treated_unit="MY1", cutoff_date="2020-01-01",
        donors=["ABD"], spillover_exposure=wide,
    )
    assert isinstance(seen[1][2]["spillover_exposure"], pd.DataFrame)


def test_multisite_inversion_joins_each_sites_series(calls):
    contributions = _frame(site=["MY1"], observed=[1.0], predicted=[0.8])
    seen = calls(
        {
            "regions": pd.DataFrame({"region": ["eu"], "mean_contribution": [0.9]}),
            "site_metrics": pd.DataFrame({"site": ["MY1"], "rmse": [0.2]}),
            "contributions": contributions,
            "r2": 0.9,
            "rmse": 0.2,
            "n_obs": 12,
            "alpha": 0.5,
        }
    )
    out = _r.invert_multisite_footprints(
        {"MY1": _frame(eu=[0.1])},
        {"MY1": _frame(value=[1.0])},
        value_col="value",
        region_cols=["eu"],
    )
    fn, args, kw = seen[0]
    assert fn == "nm_invert_multisite_footprints"
    fps, series = args
    assert list(fps) == ["MY1"] and "date" in fps["MY1"].columns
    assert "value" in series["MY1"].columns and kw["value_col"] == "value"
    assert out.regions["region"].tolist() == ["eu"]
    assert out.n_obs == 12


def test_benchmark_bridge_maps_the_truth(calls):
    seen = calls(
        {
            "family": "F1_additive",
            "df": _frame(value=[1.0]),
            "truth": _frame(observed=[1.0], emission_true=[0.9], event_mask=[False]),
            "covariates": ["ws"],
            "met_covariates": ["ws", "blh"],
            "target": "value",
            "metadata": {"n_days": 7},
        }
    )
    bm = make_synthetic_benchmark("F1_additive", n_days=7, seed=3)
    fn, _, kw = seen[0]
    assert fn == "nm_make_synthetic_benchmark"
    assert kw["family"] == "F1_additive" and kw["n_days"] == 7 and kw["seed"] == 3
    assert bm.met_covariates == ["ws", "blh"] and bm.metadata["n_days"] == 7

    scored = calls({"nrmse_pct": 12.5, "pearson_r": 0.8})
    scores = evaluate_benchmark(
        bm, pd.DataFrame({"normalised": [1.0]}, index=pd.DatetimeIndex(["2020-01-01"]))
    )
    fn, args, kw = scored[0]
    assert fn == "nm_evaluate_benchmark"
    assert set(args[0]) == {"truth", "df", "met_covariates"}
    assert kw["col"] == "normalised"
    assert scores["nrmse_pct"] == pytest.approx(12.5)


@needs_r
def test_the_benchmark_menu_scores_a_perfect_estimate():
    bm = make_synthetic_benchmark("F1_additive", n_days=10, seed=1)
    perfect = pd.DataFrame(
        {"normalised": bm.truth["emission_true"].to_numpy()},
        index=pd.to_datetime(bm.truth["date"]),
    )
    scores = evaluate_benchmark(bm, perfect)
    assert scores["nrmse_pct"] == pytest.approx(0.0, abs=1e-8)
    assert scores["pearson_r"] == pytest.approx(1.0)
    assert np.isfinite(scores["absorption_pct"])


def test_n_cores_and_fast_track_options_forward_to_r(calls):
    seen = calls({"df_prep": _frame(value=[1.0]), "model": _rpc.RObject("/m", {"backend": "lightgbm"})})
    _r.build_model(_frame(NO2=[1.0], ws=[2.0]), "NO2", covariates=["ws"], n_cores=4)
    assert seen[0][0] == "nm_build_model" and seen[0][2]["n_cores"] == 4

    seen = calls(pd.DataFrame({"fold": [1], "R2": [0.8]}))
    _r.cv_score(_frame(value=[1.0], ws=[2.0]), "value", covariates=["ws"], n_cores=2)
    assert seen[0][0] == "nm_cv_score" and seen[0][2]["n_cores"] == 2

    seen = calls(_frame(observed=[1.0], normalised=[0.5]))
    _r.normalise(
        _frame(value=[1.0]),
        "model",
        variables_resample=["ws"],
        method="fast",
        n_strata=80,
        return_discretisation_band=True,
    )
    kw = seen[0][2]
    assert kw["method"] == "fast" and kw["n_strata"] == 80 and kw["return_discretisation_band"] is True

    seen = calls(_frame(observed=[1.0], emi_total=[0.5]))
    _r.decompose(_frame(value=[1.0]), "model", normalise_method="fast", n_strata=64)
    assert seen[0][2]["normalise_method"] == "fast" and seen[0][2]["n_strata"] == 64

    seen = calls(_frame(window_01=[0.5]))
    _r.rolling(_frame(value=[1.0]), "model", method="fast", n_strata=64)
    assert seen[0][2]["method"] == "fast" and seen[0][2]["n_strata"] == 64


def test_f6_benchmark_and_shuffle_control_forward_to_r(calls):
    seen = calls(
        {
            "family": "F6_interaction_dial",
            "df": _frame(value=[1.0]),
            "truth": _frame(observed=[1.0], emission_true=[0.9]),
            "covariates": ["ws"],
            "met_covariates": ["ws"],
            "target": "value",
            "metadata": {"n_days": 14},
        }
    )
    bm = make_synthetic_benchmark(
        "F6_interaction_dial", n_days=14, seed=5, interaction_lambda=0.7, floor_clip_quantile=0.1
    )
    kw = seen[0][2]
    assert kw["family"] == "F6_interaction_dial"
    assert kw["interaction_lambda"] == pytest.approx(0.7)
    assert kw["floor_clip_quantile"] == pytest.approx(0.1)

    scored = calls({"nrmse_pct": 8.0, "shuffle_nrmse_pct": 25.0})
    out = evaluate_benchmark(
        bm,
        pd.DataFrame({"normalised": [1.0]}, index=pd.DatetimeIndex(["2020-01-01"])),
        shuffle_control=True,
    )
    assert scored[0][2]["shuffle_control"] is True
    assert out["shuffle_nrmse_pct"] == pytest.approx(25.0)


def test_diagnostics_and_causal_physics_bridges_forward_and_wrap_summary(calls):
    seen = calls(
        {
            "wrf_linear": 0.9,
            "wrf_nonlinear": 0.85,
            "r2_met_observed_linear": 0.7,
            "r2_met_normalised_linear": 0.05,
            "variable_correlations": pd.DataFrame({"variable": ["ws"], "spearman_observed": [-0.5]}),
            "counterfactual_diagnostics": {"rc_score_linear": 0.02},
            "warnings": [],
        }
    )
    diag = _r.diagnose_normalisation(_frame(observed=[1.0], normalised=[0.8]), _frame(ws=[2.0]), met_cols=["ws"])
    assert seen[0][0] == "nm_diagnose_normalisation"
    assert diag.wrf_linear == pytest.approx(0.9)
    assert isinstance(diag.variable_correlations, pd.DataFrame)

    seen = calls({"df": _frame(blh=[500.0], blh_cal=[520.0]), "output_col": "blh_cal", "__summary__": "Calibrated"})
    cal = _r.calibrate_met_errors(_frame(blh=[500.0], ref=[520.0]), met_col="blh", reference_col="ref")
    assert seen[0][0] == "nm_calibrate_met_errors"
    assert cal.output_col == "blh_cal" and cal.summary() == "Calibrated"

    seen = calls({"df": _frame(blh=[500.0], blh_latent=[480.0]), "output_col": "blh_latent", "__summary__": "Fused"})
    fused = _r.fuse_latent_blh(_frame(blh=[500.0], ws=[2.0], t2m=[10.0]))
    assert seen[0][0] == "nm_fuse_latent_blh" and fused.summary() == "Fused"

    seen = calls({"over_adjustment_risk": "low", "__summary__": "Thermal Mediation Audit"})
    med = _r.audit_thermal_mediation(_frame(value=[1.0], t2m=[10.0]), target="value", temp_col="t2m")
    assert seen[0][0] == "nm_audit_thermal_mediation" and "Thermal Mediation Audit" in med.summary()

    seen = calls({"severity": "low", "__summary__": "Diurnal Well-Mixed Layer EIV Audit"})
    eiv = _r.audit_diurnal_eiv(_frame(observed=[1.0], normalised=[0.8]), _frame(blh=[500.0]))
    assert seen[0][0] == "nm_audit_diurnal_eiv" and "Diurnal Well-Mixed Layer EIV Audit" in eiv.summary()


def test_world_model_and_jepa_bridges_shape_results(calls):
    from normet_r_gui.nm.world_model import (
        LatentJEPA,
        MultisiteWorldModel,
        WorldModelConfig,
        fit_world_model,
        jepa_scm,
    )

    handle = _rpc.RObject("/wm.rds", {"class": ["nm_world_model"]})
    seen = calls(handle)
    wm = fit_world_model(_frame(NO2=[10.0], ws=[2.0]), ["NO2"], ["ws"], config=WorldModelConfig(background="auto"))
    assert seen[0][0] == "nm_fit_world_model"
    assert seen[0][2]["config"]["background"] == "auto"

    seen = calls(
        {
            "df": _frame(NO2_observed=[10.0], NO2_normalised=[8.0], NO2_factual=[9.5]),
            "species": ["NO2"],
        }
    )
    nf = wm.normalise(_frame(NO2=[10.0], ws=[2.0]), n_samples=10).to_normet_frame("NO2")
    assert seen[0][0] == "nm_wm_normalise"
    assert list(nf.columns) == ["observed", "normalised", "factual"]
    assert isinstance(nf.index, pd.DatetimeIndex)

    seen = calls(_rpc.RObject("/jepa.rds", {"class": ["nm_latent_jepa"]}))
    jepa = LatentJEPA(seed=1).fit(_frame(NO2=[10.0], ws=[2.0]), ["NO2"], ["ws"])
    assert seen[0][0] == "nm_fit_latent_jepa"
    seen = calls([1.2])
    sc = jepa.anomaly_scores(_frame(NO2=[10.0], ws=[2.0]).set_index("date"))
    assert seen[0][0] == "nm_jepa_anomaly_scores" and sc.name == "score"

    seen = calls(
        {
            "synthetic": _frame(observed=[10.0], synthetic=[9.0], effect=[1.0]),
            "weights": {"D1": 0.6, "D2": 0.4},
            "att": 1.0,
            "att_hac_se": 0.2,
            "att_pct": 10.0,
            "pre_rmspe": 0.5,
        }
    )
    jr = jepa_scm(
        _frame(ID=["T", "D1"], value=[10.0, 9.0], ws=[2.0, 2.0]),
        treated_unit="T",
        cutoff_date="2020-01-01",
        donors=["D1"],
        met_cols=["ws"],
    )
    assert seen[0][0] == "nm_jepa_scm" and jr.att == pytest.approx(1.0)

    seen = calls(_rpc.RObject("/ms.rds", {"class": ["nm_multisite_world_model"]}))
    ms = MultisiteWorldModel(n_regional_factors=1).fit(
        _frame(site=["A", "B"], value=[10.0, 9.0], ws=[2.0, 2.0]), unit_col="site", met_cols=["ws"]
    )
    assert seen[0][0] == "nm_fit_multisite_world_model"
    seen = calls(
        {
            "observed": _frame(A=[10.0], B=[9.0]),
            "deweathered": _frame(A=[8.0], B=[7.0]),
            "regional_component": _frame(A=[5.0], B=[5.0]),
            "local_component": _frame(A=[3.0], B=[2.0]),
            "regional_factors": _frame(regional_1=[1.0]),
            "site_loadings": pd.DataFrame({"site": ["A", "B"], "regional_1": [0.7, 0.7]}),
            "variance_explained": pd.DataFrame({"factor": ["regional_1"], "variance_ratio": [0.8]}),
        }
    )
    dec = ms.decompose()
    assert list(dec.site_loadings.index) == ["A", "B"]
    assert isinstance(dec.observed.index, pd.DatetimeIndex)
