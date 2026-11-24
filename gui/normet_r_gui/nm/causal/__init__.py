"""Synthetic control for the window: the R package's estimators and inference, in
normet-py's shapes.

The estimators, the placebo tests, the uncertainty bands and the batch over every unit
are R's (``nm_scm``, ``nm_scm_ascm``, ``nm_sdid``, ``nm_scm_abadie``,
``nm_placebo_in_space`` …), and so is the leave-one-donor-out refit
(``nm_loo_weight_stability``). What is arithmetic on
their results -- the diagnostics (``scm_diagnostics``, ``pre_trend_test``), the conformal
interval and RMSPE-ratio test (``conformal_effect_interval``, ``rmspe_ratio_test``) and
the bands drawn from a placebo test's effects
(``effect_bands_space``/``effect_bands_time``) -- and the figures are normet-py's own,
copied (``diagnostics.py``, ``prediagnostics.py``, ``inference.py``, ``bands.py``).
"""

from __future__ import annotations

from types import SimpleNamespace
from typing import Any

import pandas as pd

from ... import _rpc
from .. import _r
from .bands import (  # noqa: F401 - arithmetic and figures, normet-py's own
    effect_bands_space,
    effect_bands_time,
    plot_effect_with_bands,
    plot_event_study,
    plot_uncertainty_bands,
)
from .diagnostics import scm_diagnostics  # noqa: F401
from .inference import (  # noqa: F401 - arithmetic on R's results, normet-py's own
    conformal_effect_interval,
    rmspe_ratio_test,
)
from .prediagnostics import PreTrend, pre_trend_test  # noqa: F401
from .spatial import (  # noqa: F401 - arithmetic on coordinates, normet-py's own
    bearing,
    donor_spatial_summary,
    haversine,
    spatial_summary,
)


def _design(df: Any, date_col: str, unit_col: str, outcome_col: str, treated_unit: Any,
            cutoff_date: Any, donors: Any) -> dict[str, Any]:
    return {
        "date_col": date_col,
        "unit_col": unit_col,
        "outcome_col": outcome_col,
        "treated_unit": treated_unit,
        "cutoff_date": str(pd.Timestamp(cutoff_date).date()) if cutoff_date is not None else None,
        "donors": [str(d) for d in donors] if donors is not None else None,
    }


def _estimator(r_name: str, *keep: str):
    """A normet-py estimator over R's *r_name*; *keep* are the options passed on."""

    def fit(df: pd.DataFrame, date_col: str = "date", unit_col: str = "code",
            outcome_col: str = "poll", treated_unit: Any = None, cutoff_date: Any = None,
            donors: Any = None, **kwargs: Any) -> dict[str, Any]:
        res = _rpc.call(
            r_name,
            df,
            **_design(df, date_col, unit_col, outcome_col, treated_unit, cutoff_date, donors),
            **{k: kwargs[k] for k in keep if kwargs.get(k) is not None},
        )
        return _r._scm_result(res)

    fit.__name__ = r_name
    fit.__doc__ = f"``{r_name}``: ``synthetic`` (observed, synthetic, effect) and ``weights``."
    return fit


scm = _estimator("nm_scm", "allow_negative_weights", "alphas")
scm_ascm = _estimator(
    "nm_scm_ascm",
    "pre_covariates",
    "demean",
    "ridge_lambda",
    "lambda_grid",
    "cv_folds",
    "one_se",
    "scm_l2_penalty",
)
sdid = _estimator("nm_sdid", "se_method")
scm_abadie = _estimator("nm_scm_abadie", "allow_negative_weights")
did_baseline = _estimator("nm_did_baseline")
scm_mcnnm = _estimator("nm_scm_mcnnm", "lam", "max_iter", "tol")
scm_robust = _estimator("nm_scm_robust", "rank", "energy")


def mlscm(df: pd.DataFrame, date_col: str, outcome_col: str, unit_col: str, treated_unit: Any,
          donors: Any, cutoff_date: Any, backend: str = "lightgbm",
          model_config: dict[str, Any] | None = None, seed: int = 7_654_321,
          **_: Any) -> pd.DataFrame:
    """``nm_mlscm``: the synthetic table (observed, synthetic, effect), indexed by date."""
    res = _rpc.call(
        "nm_mlscm",
        df,
        **_design(df, date_col, unit_col, outcome_col, treated_unit, cutoff_date, donors),
        backend=backend,
        model_config=model_config,
        seed=seed,
        verbose=False,
    )
    out = _r._scm_result(res)
    return out["synthetic"]


def _mlscm_fit(df: pd.DataFrame, **kwargs: Any) -> dict[str, Any]:
    return {"synthetic": mlscm(df, **kwargs), "weights": None}


#: The estimators by the name the SCM Studio offers them under.
BACKENDS = {
    "scm": scm,
    "ascm": scm_ascm,
    "sdid": sdid,
    "mlscm": _mlscm_fit,
    "abadie": scm_abadie,
    "did": did_baseline,
    "mcnnm": scm_mcnnm,
    "robust": scm_robust,
}


def bayesian_scm(df: pd.DataFrame, date_col: str = "date", unit_col: str = "code",
                 outcome_col: str = "poll", treated_unit: Any = None, cutoff_date: Any = None,
                 donors: Any = None, draws: int = 1000, **kwargs: Any) -> dict[str, Any]:
    """``nm_bayesian_scm``: ``synthetic`` with its credible bands, ``weights``."""
    res = _rpc.call(
        "nm_bayesian_scm",
        df,
        **_design(df, date_col, unit_col, outcome_col, treated_unit, cutoff_date, donors),
        draws=int(draws),
        verbose=False,
        **{k: kwargs[k] for k in ("burnin", "ci_level", "seed") if kwargs.get(k) is not None},
    )
    return _r._scm_result(res)


def deweathered_scm(df: pd.DataFrame, date_col: str = "date", unit_col: str = "ID",
                    outcome_col: str = "value", treated_unit: Any = None,
                    cutoff_date: Any = None, donors: Any = None,
                    covariates: Any = None, variables_resample: Any = None,
                    deweather_method: str = "dml", scm_backend: str = "ascm",
                    **kwargs: Any) -> Any:
    """``nm_deweathered_scm``: ``synthetic`` (with its ``se_met``/``se_scm``
    bands) plus the ATT and its total, meteorological and matching errors."""
    res = _rpc.call(
        "nm_deweathered_scm",
        df,
        **_design(df, date_col, unit_col, outcome_col, treated_unit, cutoff_date, donors),
        covariates=list(covariates) if covariates else None,
        variables_resample=list(variables_resample) if variables_resample else None,
        deweather_method=str(deweather_method),
        scm_backend=str(scm_backend),
        verbose=False,
        **{
            k: kwargs[k]
            for k in (
                "ml_backend",
                "model_config",
                "cutoff_days",
                "n_splits",
                "n_samples",
                "n_scm_draws",
                "block_length",
                "confidence_level",
                "seed",
                "n_cores",
            )
            if kwargs.get(k) is not None
        },
    )
    return SimpleNamespace(
        synthetic=_r._dated(res.get("synthetic")),
        att=_r._float_or_nan(res.get("att")),
        att_se_total=_r._float_or_nan(res.get("att_se_total")),
        att_se_met=_r._float_or_nan(res.get("att_se_met")),
        att_se_scm=_r._float_or_nan(res.get("att_se_scm")),
        att_ci_low=_r._float_or_nan(res.get("att_ci_low")),
        att_ci_high=_r._float_or_nan(res.get("att_ci_high")),
        att_p_value=_r._float_or_nan(res.get("att_p_value")),
        met_variance_share=_r._float_or_nan(res.get("met_variance_share")),
        deweathered_panel=_r._dated(res.get("deweathered_panel")),
        unit_diagnostics=res.get("unit_diagnostics"),
    )


def transport_adjusted_scm(df: pd.DataFrame, date_col: str = "date",
                           unit_col: str = "ID", outcome_col: str = "value",
                           treated_unit: Any = None, cutoff_date: Any = None,
                           donors: Any = None, spillover_exposure: Any = None,
                           scm_backend: str = "ascm", **kwargs: Any) -> Any:
    """``nm_transport_adjusted_scm``: ``synthetic`` (naive and decontaminated)
    and the ATT before and after the spillover correction.

    *spillover_exposure* is either a column name in *df* or a wide frame
    indexed by date with one column per donor, as normet-py takes it.
    """
    exposure: Any = (
        spillover_exposure.copy()
        if isinstance(spillover_exposure, pd.DataFrame)
        else str(spillover_exposure)
    )
    res = _rpc.call(
        "nm_transport_adjusted_scm",
        df,
        **_design(df, date_col, unit_col, outcome_col, treated_unit, cutoff_date, donors),
        spillover_exposure=exposure,
        scm_backend=str(scm_backend),
        **({"scm_kwargs": kwargs["scm_kwargs"]} if kwargs.get("scm_kwargs") is not None else {}),
    )
    return SimpleNamespace(
        synthetic=_r._dated(res.get("synthetic")),
        gamma=_r._float_or_nan(res.get("gamma")),
        gamma_se=_r._float_or_nan(res.get("gamma_se")),
        gamma_p_value=_r._float_or_nan(res.get("gamma_p_value")),
        att_naive=_r._float_or_nan(res.get("att_naive")),
        att_debiased=_r._float_or_nan(res.get("att_debiased")),
        spillover_bias=_r._float_or_nan(res.get("spillover_bias")),
        weights=res.get("weights"),
    )


def _inference_options(kwargs: dict[str, Any]) -> dict[str, Any]:
    out = {k: kwargs[k] for k in ("scm_backend", "model_config", "post_agg") if kwargs.get(k) is not None}
    if kwargs.get("backend") is not None and kwargs.get("scm_backend") == "mlscm":
        # An ML-SCM's own model backend: R's inference functions pass it on to
        # nm_run_scm through `...`, and start H2O only when it is h2o.
        out["backend"] = kwargs["backend"]
    return out


def placebo_in_space(df: pd.DataFrame, date_col: str, unit_col: str, outcome_col: str,
                     treated_unit: Any, cutoff_date: Any, donors: Any = None,
                     **kwargs: Any) -> dict[str, Any]:
    """``nm_placebo_in_space``: treated, placebos (by unit), p_value, ref_band."""
    out = _rpc.call(
        "nm_placebo_in_space",
        df,
        **_design(df, date_col, unit_col, outcome_col, treated_unit, cutoff_date, donors),
        verbose=False,
        **_inference_options(kwargs),
    )
    return _r._dated_all(out)


def placebo_in_time(df: pd.DataFrame, date_col: str, unit_col: str, outcome_col: str,
                    treated_unit: Any, cutoff_date: Any, donors: Any = None,
                    min_pre_period: int | None = None, placebo_every: int | None = None,
                    **kwargs: Any) -> dict[str, Any]:
    """``nm_placebo_in_time``: the true cutoff's effect and each fake cutoff's."""
    out = _rpc.call(
        "nm_placebo_in_time",
        df,
        **_design(df, date_col, unit_col, outcome_col, treated_unit, cutoff_date, donors),
        min_pre_period=min_pre_period,
        placebo_every=placebo_every,
        verbose=False,
        **_inference_options(kwargs),
    )
    return _r._dated_all(out)


def uncertainty_bands(df: pd.DataFrame, date_col: str, unit_col: str, outcome_col: str,
                      treated_unit: Any, cutoff_date: Any, donors: Any = None,
                      method: str = "jackknife", B: int = 200, **kwargs: Any) -> dict[str, Any]:  # noqa: N803
    """``nm_uncertainty_bands``: treated, low, high (by date), and the draws."""
    out = _rpc.call(
        "nm_uncertainty_bands",
        df,
        **_design(df, date_col, unit_col, outcome_col, treated_unit, cutoff_date, donors),
        method=method,
        B=int(B),
        verbose=False,
        **_inference_options(kwargs),
    )
    out = _r._dated_all(out)
    for key in ("low", "high"):
        if key in out and not isinstance(out[key], pd.Series):
            out[key] = _r._series(out[key], name=key)
    return out


def scm_all(df: pd.DataFrame, date_col: str, outcome_col: str, unit_col: str, donors: Any,
            cutoff_date: Any, **kwargs: Any) -> pd.DataFrame:
    """``nm_scm_all``: every unit treated in turn."""
    out = _rpc.call(
        "nm_scm_all",
        df,
        date_col=date_col,
        outcome_col=outcome_col,
        unit_col=unit_col,
        donors=[str(d) for d in donors] if donors is not None else None,
        cutoff_date=str(pd.Timestamp(cutoff_date).date()),
        verbose=False,
        **_inference_options(kwargs),
    )
    return out


def loo_weight_stability(df: pd.DataFrame, *, date_col: str, unit_col: str,
                         outcome_col: str, treated_unit: str, cutoff_date: str,
                         donors: list[str], **scm_kwargs: Any) -> pd.DataFrame:
    """``nm_loo_weight_stability``: the weights and the ATT when each donor drops.

    R refits the classic SCM per held-out donor (the copied ``diagnostics.py``
    cannot: its LOO refits through a ``.scm`` module the R tree does not have);
    the drift columns come back in normet-py's own shape.
    """
    return _rpc.call(
        "nm_loo_weight_stability",
        df,
        **_design(df, date_col, unit_col, outcome_col, treated_unit, cutoff_date, donors),
        **_inference_options(scm_kwargs),
    )
