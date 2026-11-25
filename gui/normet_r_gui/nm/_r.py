"""normet-py's analysis functions, each the normet R package's, called through Rscript.

Every function takes what normet-py's takes -- the same names, so the window's calls
are normet-py's own -- passes the R function the arguments it has (named as R names
them), and hands back what normet-py's hands back: a table indexed by ``date``, a
``(df_prep, model)`` pair, an SCM result's ``synthetic`` table and ``weights`` series.
Arguments R has no counterpart for (normet-py's own tuning) are left out; the docstring
of each says which.
"""

from __future__ import annotations

import logging
import threading
from collections.abc import Iterable, Mapping
from pathlib import Path
from types import SimpleNamespace
from typing import Any

import numpy as np
import pandas as pd

from .. import _rpc
from .._rpc import RObject
from .analysis import (
    FootprintInversionResult,
    ReceptorGridResult,
    TrajectoryClusterResult,
    TrendBreaks,
    TrendResult,
    TrendSlope,
    TrendTest,
    UncDecomposition,
)

log = logging.getLogger(__name__)

#: The backends the R package trains with; normet-py's flaml has no R counterpart.
BACKENDS = ("lightgbm", "h2o")

_h2o = {"used": False}


def used_h2o() -> bool:
    """Whether an H2O cluster was started (its JVM outlives each R call)."""
    return _h2o["used"]


def _note_backend(backend: Any) -> None:
    if isinstance(backend, str) and backend.startswith("h2o"):
        _h2o["used"] = True


# -- shapes ------------------------------------------------------------------------------


def _dated(df: Any) -> Any:
    """A table with its ``date`` column as its index, as normet-py's results are."""
    if isinstance(df, pd.DataFrame) and "date" in df.columns:
        out = df.set_index(pd.DatetimeIndex(pd.to_datetime(df["date"]), name="date"))
        return out.drop(columns="date")
    return df


def _series(values: Any, name: str | None = None) -> pd.Series:
    """A named vector from R (a dict, a list) as a Series; dates for keys where they are."""
    if isinstance(values, pd.Series):
        return values
    if isinstance(values, Mapping):
        keys = list(values.keys())
        idx: Any = keys
        try:
            parsed = pd.to_datetime(keys, errors="raise")
            idx = pd.DatetimeIndex(parsed, name="date")
        except (ValueError, TypeError):
            pass
        return pd.Series(list(values.values()), index=idx, name=name, dtype=float)
    if values is None:
        return pd.Series(dtype=float, name=name)
    return pd.Series(np.atleast_1d(values), name=name, dtype=float)


def _dated_all(obj: Any) -> Any:
    """Every table in a result (a dict of tables, tables of tables) indexed by date."""
    if isinstance(obj, pd.DataFrame):
        return _dated(obj)
    if isinstance(obj, dict):
        return {k: _dated_all(v) for k, v in obj.items()}
    if isinstance(obj, list):
        return [_dated_all(v) for v in obj]
    return obj


def _scm_result(res: Any) -> dict[str, Any]:
    """An estimator's result as normet-py's: ``synthetic`` (indexed by date: observed,
    synthetic, effect) and ``weights`` (a Series named weight, by donor) at least."""
    if isinstance(res, pd.DataFrame):
        res = {"synthetic": res}
    out = dict(res)
    out["synthetic"] = _dated(out.get("synthetic"))
    w = out.get("weights")
    if w is not None and not isinstance(w, pd.Series):
        out["weights"] = pd.Series(w if isinstance(w, Mapping) else {}, name="weight", dtype=float)
    if isinstance(out.get("weights"), pd.Series):
        out["weights"].name = "weight"
    if "alpha" in out and isinstance(out["alpha"], Mapping):
        out["alpha"] = {pd.Timestamp(k): v for k, v in out["alpha"].items()}
    return out


def _kept(kwargs: dict[str, Any], *names: str) -> dict[str, Any]:
    return {k: kwargs[k] for k in names if kwargs.get(k) is not None}


def _floats(values: Any) -> np.ndarray:
    """A numeric vector from R as a float array: JSON's ``null`` (R's NA) as NaN."""
    if values is None:
        return np.asarray([], dtype=float)
    if isinstance(values, np.ndarray):
        return values.astype(float, copy=False)
    items = values if isinstance(values, (list, tuple)) else [values]
    return np.asarray([np.nan if v is None else float(v) for v in items], dtype=float)


def _matrix(values: Any) -> np.ndarray:
    """A matrix from R (row-major nested lists, NA as ``null``) as a float array."""
    if values is None:
        return np.asarray([], dtype=float)
    rows = values if isinstance(values, (list, tuple)) else [values]
    return np.asarray(
        [
            [np.nan if v is None else float(v) for v in (row if isinstance(row, (list, tuple)) else [row])]
            for row in rows
        ],
        dtype=float,
    )


def _frame(value: Any) -> pd.DataFrame:
    """A table from R, as a DataFrame (empty when R gave none)."""
    return value if isinstance(value, pd.DataFrame) else pd.DataFrame()


def _float_or_nan(value: Any) -> float:
    """A scalar from R as a float; JSON's ``null`` (R's NA/NaN) as NaN."""
    return float("nan") if value is None else float(value)


# -- the version -------------------------------------------------------------------------


_checked: dict[str, Any] = {}
_check_lock = threading.Lock()


def r_check() -> dict[str, Any]:
    """normet's and R's versions, and which backends load: asked of R once (R → Check R
    environment asks again, after ``r_check.cache_clear()``)."""
    with _check_lock:  # the warm-up and the status bar ask together: R answers once
        if "state" not in _checked:
            _checked["state"] = _rpc.call(".gui_check")
        return _checked["state"]


r_check.cache_clear = _checked.clear  # type: ignore[attr-defined]


def r_version() -> str:
    try:
        return str(r_check()["normet"])
    except Exception:  # noqa: BLE001 - R not there yet: the window still opens
        return "(R not found)"


# -- a model -----------------------------------------------------------------------------


class RModel(RObject):
    """A model trained in R, saved in the session's folder: what normet-py's models
    answer to (``feature_names``, ``feature_importance()``, ``predict``)."""

    @classmethod
    def of(cls, obj: RObject) -> RModel:
        return cls(obj.path, dict(obj.info))

    def feature_importance(self) -> list[float]:
        """Each feature's importance, in ``feature_names``' order (total gain for a
        LightGBM booster)."""
        fi = _rpc.call(".gui_importance", self)
        if fi is None or not len(fi):
            return [0.0 for _ in self.feature_names]
        by = dict(zip(fi["variable"].astype(str), fi["relative_importance"].astype(float), strict=False))
        return [float(by.get(f, 0.0)) for f in self.feature_names]

    def predict(self, newdata: pd.DataFrame) -> np.ndarray:
        return ml_predict(self, newdata)


def _model(obj: Any) -> RModel:
    return obj if isinstance(obj, RModel) else RModel.of(obj)


# -- training ----------------------------------------------------------------------------


def prepare_data(
    df: pd.DataFrame,
    target: str,
    covariates: list[str],
    dropna: bool = True,
    split_method: str = "random",
    train_fraction: float = 0.75,
    seed: int = 7654321,
) -> pd.DataFrame:
    """``nm_prepare_data``: the target as ``value``, the time features, a ``set`` column."""
    return _rpc.call(
        "nm_prepare_data",
        df,
        target=target,
        covariates=list(covariates),
        dropna=dropna,
        split_method=split_method,
        train_fraction=train_fraction,
        seed=seed,
    )


def add_met_physics_features(
    df: pd.DataFrame,
    *,
    ws_col: str | None = "ws",
    wd_col: str | None = "wd",
    blh_col: str | None = "blh",
    temp_col: str | None = "t2m",
    rh_col: str | None = "rh",
    dewpoint_col: str | None = "d2m",
    ssrd_col: str | None = None,
    precip_col: str | None = None,
    temp_unit: str = "auto",
    include_memory: bool = False,
    residence_tau_hours: float | None = None,
    group_col: str | None = None,
    **_ignored: Any,
) -> pd.DataFrame:
    """``nm_add_met_physics_features``: the table as it is, with the derivable
    physics columns (wind components, ventilation, VPD) and, when asked, the
    causal memory integrals -- per site when *group_col* is given."""
    out = _rpc.call(
        "nm_add_met_physics_features",
        df,
        ws_col=ws_col,
        wd_col=wd_col,
        blh_col=blh_col,
        temp_col=temp_col,
        rh_col=rh_col,
        dewpoint_col=dewpoint_col,
        ssrd_col=ssrd_col,
        precip_col=precip_col,
        temp_unit=str(temp_unit),
        include_memory=bool(include_memory),
        residence_tau_hours=residence_tau_hours,
        group_col=group_col,
    )
    return _frame(out)


def build_model(
    df: pd.DataFrame,
    target: str,
    *,
    backend: str = "lightgbm",
    covariates: list[str] | None = None,
    split_method: str = "random",
    train_fraction: float = 0.75,
    model_config: dict[str, Any] | None = None,
    seed: int = 7654321,
    verbose: bool = False,
    **_ignored: Any,
) -> tuple[pd.DataFrame, RModel]:
    """``nm_build_model``: ``(df_prep, model)``."""
    _note_backend(backend)
    out = _rpc.call(
        "nm_build_model",
        df,
        target=target,
        backend=backend,
        covariates=list(covariates or []),
        split_method=split_method,
        train_fraction=train_fraction,
        model_config=model_config,
        seed=seed,
        verbose=verbose,
    )
    return out["df_prep"], _model(out["model"])


def ml_predict(model: Any, newdata: pd.DataFrame, **_ignored: Any) -> np.ndarray:
    """The model's predictions for *newdata*."""
    return np.asarray(_rpc.call(".gui_predict", model, newdata), dtype=float)


def modStats(  # noqa: N802 - normet-py's name
    df: pd.DataFrame,
    model: Any,
    subset: str | None = None,
    statistic: list[str] | None = None,
    **_ignored: Any,
) -> pd.DataFrame:
    """``nm_modStats``: one row per set (training, testing, all)."""
    return _rpc.call("nm_modStats", df, model, subset=subset, statistic=statistic)


def cv_score(
    df: pd.DataFrame,
    target: str = "value",
    covariates: list[str] | None = None,
    *,
    backend: str = "lightgbm",
    n_splits: int = 5,
    gap: int = 0,
    test_size: int | None = None,
    max_train_size: int | None = None,
    statistic: list[str] | None = None,
    model_config: dict[str, Any] | None = None,
    seed: int = 7654321,
    verbose: bool = False,
    **_ignored: Any,
) -> pd.DataFrame:
    """``nm_cv_score``: one row per walk-forward fold, the scores beside the
    window each fold forecast. R numbers the folds from 1 and returns their
    dates as strings; the Model tab's fold table reads both forms."""
    _note_backend(backend)
    return _rpc.call(
        "nm_cv_score",
        df,
        target=target,
        backend=backend,
        covariates=list(covariates or []),
        n_splits=n_splits,
        gap=gap,
        test_size=test_size,
        max_train_size=max_train_size,
        statistic=statistic,
        model_config=model_config,
        seed=seed,
        verbose=verbose,
    )


# -- the analyses ------------------------------------------------------------------------


def normalise(
    df: pd.DataFrame,
    model: Any,
    *,
    covariates: list[str] | None = None,
    variables_resample: list[str] | None = None,
    n_samples: int = 300,
    n_cores: int | None = None,
    seed: int = 7654321,
    return_quantiles: Iterable[float] | None = None,
    control_variates: bool = False,
    block_mode: str = "independent",
    block_hours: int | None = None,
    verbose: bool = False,
    **_ignored: Any,
) -> pd.DataFrame:
    """``nm_normalise``: observed and normalised (and ``q05``… for return_quantiles),
    indexed by date. ``control_variates`` and the block resampling options are
    forwarded to the R engine (``block_hours=None`` is R's iid draw)."""
    out = _rpc.call(
        "nm_normalise",
        df,
        model,
        resample_vars=list(variables_resample) if variables_resample else None,
        n_samples=int(n_samples),
        n_cores=n_cores,
        seed=seed,
        return_quantiles=list(return_quantiles) if return_quantiles else None,
        control_variates=bool(control_variates),
        block_mode=block_mode,
        block_hours=block_hours,
        verbose=verbose,
    )
    return _dated(out)


def dml_normalise(
    df: pd.DataFrame,
    target: str = "value",
    *,
    covariates: list[str] | None = None,
    variables_resample: list[str] | None = None,
    backend: str = "lightgbm",
    cutoff_days: float = 30.0,
    n_splits: int = 5,
    n_samples: int = 300,
    n_cores: int | None = None,
    seed: int = 7654321,
    return_quantiles: Iterable[float] | None = None,
    control_variates: bool = False,
    block_mode: str = "independent",
    block_hours: int | None = None,
    verbose: bool = False,
    **_ignored: Any,
) -> Any:
    """``nm_dml_normalise``: the out-of-fold series (``normalised``, indexed by
    date) and its fold metrics."""
    _note_backend(backend)
    out = _rpc.call(
        "nm_dml_normalise",
        df,
        target=str(target),
        covariates=list(covariates) if covariates else None,
        variables_resample=list(variables_resample) if variables_resample else None,
        backend=backend,
        cutoff_days=float(cutoff_days),
        n_splits=int(n_splits),
        n_samples=int(n_samples),
        n_cores=n_cores,
        seed=seed,
        return_quantiles=list(return_quantiles) if return_quantiles else None,
        control_variates=bool(control_variates),
        block_mode=block_mode,
        block_hours=block_hours,
        verbose=verbose,
    )
    return SimpleNamespace(
        normalised=_dated(out.get("normalised")),
        oof_metrics=_frame(out.get("oof_metrics")),
        fold_models=out.get("fold_models"),
        n_splits=out.get("n_splits"),
        cutoff_days=out.get("cutoff_days"),
    )


def normalise_ox_invariant(
    df: pd.DataFrame,
    *,
    o3_col: str = "O3",
    no2_col: str = "NO2",
    no_col: str | None = "NO",
    covariates: list[str] | None = None,
    variables_resample: list[str] | None = None,
    unit: str = "ug_m3",
    method: str = "dml",
    backend: str = "lightgbm",
    cutoff_days: float = 30.0,
    n_splits: int = 5,
    n_samples: int = 300,
    n_cores: int | None = None,
    seed: int = 7654321,
    verbose: bool = False,
    **_ignored: Any,
) -> Any:
    """``nm_normalise_ox_invariant``: the conserved-oxygen engine's ``species``
    frame (``O3_observed``/``O3_normalised`` and the other species)."""
    _note_backend(backend)
    out = _rpc.call(
        "nm_normalise_ox_invariant",
        df,
        o3_col=str(o3_col),
        no2_col=str(no2_col),
        # R's default is "NO"; the window's "(none)" arrives as None, and
        # _rpc.call drops None kwargs, so send the empty-string no-NO sentinel.
        no_col="" if no_col is None else str(no_col),
        covariates=list(covariates) if covariates else None,
        variables_resample=list(variables_resample) if variables_resample else None,
        unit=str(unit),
        method=str(method),
        backend=backend,
        cutoff_days=float(cutoff_days),
        n_splits=int(n_splits),
        n_samples=int(n_samples),
        n_cores=n_cores,
        seed=seed,
        verbose=verbose,
    )
    return SimpleNamespace(
        species=_dated(out.get("species")),
        titration_reallocation=_dated(out.get("titration_reallocation")),
        conservation_max_err=_float_or_nan(out.get("conservation_max_err")),
    )


def normalise_regime_conditioned(
    df: pd.DataFrame,
    target: str,
    precursors: Iterable[str],
    *,
    covariates: list[str] | None = None,
    variables_resample: list[str] | None = None,
    method: str = "dml",
    backend: str = "lightgbm",
    cutoff_days: float = 30.0,
    n_splits: int = 5,
    n_samples: int = 300,
    n_cores: int | None = None,
    seed: int = 7654321,
    verbose: bool = False,
    **_ignored: Any,
) -> Any:
    """``nm_normalise_regime_conditioned``: the conditioned ``normalised`` frame
    and the precursor-regime effect."""
    _note_backend(backend)
    out = _rpc.call(
        "nm_normalise_regime_conditioned",
        df,
        str(target),
        [str(p) for p in precursors],
        covariates=list(covariates) if covariates else None,
        variables_resample=list(variables_resample) if variables_resample else None,
        method=str(method),
        backend=backend,
        cutoff_days=float(cutoff_days),
        n_splits=int(n_splits),
        n_samples=int(n_samples),
        n_cores=n_cores,
        seed=seed,
        verbose=verbose,
    )
    return SimpleNamespace(
        normalised=_dated(out.get("normalised")),
        precursors=_dated(out.get("precursors")),
        precursor_regime_effect=_dated(out.get("precursor_regime_effect")),
    )


def shapley_interactions(
    df: pd.DataFrame,
    model: Any,
    *,
    target: str = "value",
    covariates: list[str] | None = None,
    n_samples: int = 300,
    seed: int = 7654321,
    groups: Mapping[str, list[str]] | None = None,
    verbose: bool = False,
    **_ignored: Any,
) -> Any:
    """``nm_shapley_interactions``: the decomposition (indexed by date) and the
    main-effect/pairwise tables, as normet-py's result carries them."""
    out = _rpc.call(
        "nm_shapley_interactions",
        df,
        model=model,
        target=str(target),
        covariates=list(covariates) if covariates else None,
        n_samples=int(n_samples),
        seed=seed,
        groups={k: list(v) for k, v in groups.items()} if groups else None,
        verbose=verbose,
    )
    return SimpleNamespace(
        decomposition=_dated(out.get("decomposition")),
        main_effects=_frame(out.get("main_effects")),
        pairwise=_frame(out.get("pairwise")),
        summary=_frame(out.get("summary")),
    )


def decompose(
    df: pd.DataFrame,
    model: Any | None = None,
    *,
    method: str = "emission",
    covariates: list[str] | None = None,
    n_samples: int = 300,
    seed: int = 7654321,
    groups: Mapping[str, list[str]] | None = None,
    attribution: str | None = None,
    n_permutations: int | None = None,
    target: str = "value",
    verbose: bool = False,
    **_ignored: Any,
) -> pd.DataFrame:
    """``nm_decompose``: its components, indexed by date."""
    out = _rpc.call(
        "nm_decompose",
        method,
        df=df,
        model=model,
        target=target,
        covariates=list(covariates) if covariates else None,
        n_samples=int(n_samples),
        seed=seed,
        groups={k: list(v) for k, v in groups.items()} if groups else None,
        attribution=attribution,
        n_permutations=n_permutations,
        verbose=verbose,
    )
    return _dated(out)


def rolling(
    df: pd.DataFrame | None = None,
    model: Any | None = None,
    *,
    covariates: list[str] | None = None,
    variables_resample: list[str] | None = None,
    window_days: int = 14,
    rolling_every: int = 7,
    n_samples: int = 300,
    seed: int = 7654321,
    n_cores: int | None = None,
    verbose: bool = False,
    **_ignored: Any,
) -> pd.DataFrame:
    """``nm_rolling``: ``observed`` and one column per window, named as R names them
    (``window_01``…, from 1), indexed by date over the whole record, as normet-py's
    rolling(). R keeps only the dates some window covers; they are set on the record's
    dates here."""
    out = _rpc.call(
        "nm_rolling",
        df,
        model=model,
        covariates=list(covariates) if covariates else None,
        resample_vars=list(variables_resample) if variables_resample else None,
        window_days=int(window_days),
        rolling_every=int(rolling_every),
        n_samples=int(n_samples),
        seed=seed,
        n_cores=n_cores,
        verbose=verbose,
    )
    return rolling_shape(out, df)


def rolling_shape(out: Any, df: Any) -> pd.DataFrame:
    """``nm_rolling``'s table on *df*'s (df_prep's) dates, with ``observed``, as
    normet-py's rolling() hands it back; the windows keep R's names (``window_01``…)."""
    out = _dated(out)
    if not isinstance(out, pd.DataFrame) or out.empty:
        out = pd.DataFrame(index=pd.DatetimeIndex([], name="date"))
    if isinstance(df, pd.DataFrame) and "date" in df.columns and "value" in df.columns:
        record = _dated(df[["date", "value"]]).rename(columns={"value": "observed"})
        record = record[~record.index.duplicated()]
        out = record.join(out, how="left")
    return out


def pdp(
    df: pd.DataFrame,
    model: Any,
    *,
    var_list: list[str] | None = None,
    grid_points: int = 50,
    n_cores: int | None = None,
    verbose: bool = False,
    **_ignored: Any,
) -> pd.DataFrame:
    """``nm_pdp``: variable, value, pdp_mean, pdp_std."""
    return _rpc.call(
        "nm_pdp",
        df,
        model,
        var_list=list(var_list) if var_list else None,
        grid_points=int(grid_points),
        n_cores=n_cores,
        verbose=verbose,
    )


# -- trend -------------------------------------------------------------------------------


def _trend_input(series: Any, value_col: str | None) -> tuple[Any, str | None]:
    """The series as the R package reads it, and the column to read of it.

    A datetime-indexed series goes as the frame it came from -- a ``date`` column
    and the series' own column -- because a bare vector would lose its index on
    the way; a positional one crosses as its values and is read on the 0..n-1
    grid. R reads a data frame's ``value_col`` itself, so the column the series
    is kept under is what is passed.
    """
    if isinstance(series, pd.DataFrame):
        if value_col is None:
            raise ValueError("`value_col` is required when passing a DataFrame.")
        if value_col not in series.columns:
            raise ValueError(f"Column '{value_col}' not in DataFrame.")
        return series, value_col
    if isinstance(series.index, pd.DatetimeIndex):
        col = series.name if isinstance(series.name, str) and series.name else "value"
        frame = pd.DataFrame({col: series.to_numpy()})
        frame.insert(0, "date", series.index)
        return frame, col
    return series.to_numpy(dtype=float), None


def _as_list(value: Any) -> list[Any]:
    """A list field the wire unboxed: one item where the list held one, or a
    datetime index read back as its timestamps."""
    if value is None:
        return []
    if isinstance(value, (list, pd.DatetimeIndex, pd.Index)):
        return list(value)
    return [value]


def _trend_test(out: dict[str, Any]) -> TrendTest:
    return TrendTest(
        S=int(out["S"]),
        var_S=float(out["var_S"]),
        z=float(out["z"]),
        p=float(out["p"]),
        n=int(out["n"]),
        seasonal=bool(out.get("seasonal", False)),
        n_periods=None if out.get("n_periods") is None else int(out["n_periods"]),
    )


def _trend_slope(out: dict[str, Any]) -> TrendSlope:
    return TrendSlope(
        slope=float(out["slope"]),
        ci_low=float(out["ci_low"]),
        ci_high=float(out["ci_high"]),
        n=int(out["n"]),
        time_unit=out.get("time_unit") or "step",
        slope_per_year=None if out.get("slope_per_year") is None else float(out["slope_per_year"]),
        ci_low_per_year=None if out.get("ci_low_per_year") is None else float(out["ci_low_per_year"]),
        ci_high_per_year=None if out.get("ci_high_per_year") is None else float(out["ci_high_per_year"]),
    )


def _trend_result(out: dict[str, Any]) -> TrendResult:
    return TrendResult(
        name=out.get("name") or "series",
        n=int(out["n"]),
        n_dropped=int(out["n_dropped"]),
        test=_trend_test(out["test"]),
        slope=_trend_slope(out["slope"]),
        ar1_acf=float(out["ar1_acf"]),
        ar1_p=float(out["ar1_p"]),
        ar_autocorrelated=bool(out["ar_autocorrelated"]),
        boot_slope_se=None if out.get("boot_slope_se") is None else float(out["boot_slope_se"]),
        boot_ci_low=None if out.get("boot_ci_low") is None else float(out["boot_ci_low"]),
        boot_ci_high=None if out.get("boot_ci_high") is None else float(out["boot_ci_high"]),
        p_wald_boot=None if out.get("p_wald_boot") is None else float(out["p_wald_boot"]),
        block_length=None if out.get("block_length") is None else int(out["block_length"]),
        n_bootstrap=None if out.get("n_bootstrap") is None else int(out["n_bootstrap"]),
        notes=_as_list(out.get("notes")),
    )


def _trend_breaks(out: dict[str, Any]) -> TrendBreaks:
    return TrendBreaks(
        name=out.get("name") or "series",
        n=int(out["n"]),
        n_dropped=int(out["n_dropped"]),
        time_unit=out.get("time_unit") or "step",
        starts=_as_list(out.get("starts")),
        ends=_as_list(out.get("ends")),
        segments=[_trend_slope(s) for s in _as_list(out.get("segments"))],
        n_segments=int(out["n_segments"]),
        best_break=out.get("best_break"),
        best_split_pct=float(out.get("best_split_pct") or 0.0),
        sse_single=None if out.get("sse_single") is None else float(out["sse_single"]),
        sse_segmented=None if out.get("sse_segmented") is None else float(out["sse_segmented"]),
        improvement_pct=None if out.get("improvement_pct") is None else float(out["improvement_pct"]),
        bic_single=None if out.get("bic_single") is None else float(out["bic_single"]),
        bic_segmented=None if out.get("bic_segmented") is None else float(out["bic_segmented"]),
        p_value=None if out.get("p_value") is None else float(out["p_value"]),
        significant=bool(out.get("significant", False)),
        alpha=float(out.get("alpha") or 0.05),
        max_segments=int(out.get("max_segments") or 2),
        min_segment=None if out.get("min_segment") is None else int(out["min_segment"]),
        block_length=None if out.get("block_length") is None else int(out["block_length"]),
        n_bootstrap=None if out.get("n_bootstrap") is None else int(out["n_bootstrap"]),
        notes=_as_list(out.get("notes")),
    )


def trend(
    series: pd.Series | pd.DataFrame,
    *,
    value_col: str | None = None,
    name: str | None = None,
    seasonal_period: int | None = None,
    test_alpha: float = 0.05,
    block_length: int | None = None,
    n_bootstrap: int = 1000,
    seed: int = 7654321,
    bootstrap_scheme: str = "moving",
    replicate_estimator: str = "ols",
    **_ignored: Any,
) -> TrendResult:
    """``nm_trend``: the Mann-Kendall test, the Theil-Sen slope with its Sen (1968)
    interval, and the block-bootstrap interval and Wald p where the residuals
    are autocorrelated (the classical MK p is anti-conservative there)."""
    payload, col = _trend_input(series, value_col)
    out = _rpc.call(
        "nm_trend",
        payload,
        value_col=col,
        name=name,
        seasonal_period=seasonal_period,
        test_alpha=test_alpha,
        block_length=block_length,
        n_bootstrap=int(n_bootstrap),
        seed=seed,
        bootstrap_scheme=bootstrap_scheme,
        replicate_estimator=replicate_estimator,
    )
    return _trend_result(out)


def detect_trend_breaks(
    series: pd.Series | pd.DataFrame,
    *,
    value_col: str | None = None,
    name: str | None = None,
    max_segments: int = 2,
    min_segment: int | None = None,
    alpha: float = 0.05,
    block_length: int | None = None,
    n_bootstrap: int = 500,
    seed: int = 7654321,
    **_ignored: Any,
) -> TrendBreaks:
    """``nm_trend_breaks``: where the trend breaks -- a greedy segmentation gated
    by BIC and by the block-bootstrap p of the search over every candidate
    position; each segment with its own Theil-Sen slope and Sen interval."""
    payload, col = _trend_input(series, value_col)
    out = _rpc.call(
        "nm_trend_breaks",
        payload,
        value_col=col,
        name=name,
        max_segments=int(max_segments),
        min_segment=min_segment,
        alpha=alpha,
        block_length=block_length,
        n_bootstrap=int(n_bootstrap),
        seed=seed,
    )
    return _trend_breaks(out)


# -- events & anomalies ------------------------------------------------------------------


def anomaly_scores(
    series: pd.Series | pd.DataFrame,
    *,
    value_col: str | None = None,
    method: str = "iqr",
    stl_period: int | None = None,
    seed: int = 7654321,
    **_ignored: Any,
) -> pd.Series:
    """``nm_anomaly_scores``: per-timestamp anomaly scores by ``iqr``,
    ``isolation`` (an IsolationForest on lags, via solitude) or
    ``stl_residual``. A datetime-indexed series keeps its index: R scores the
    frame's column and the scores return on the series' own stamps."""
    payload, col = _trend_input(series, value_col)
    out = _rpc.call(
        "nm_anomaly_scores",
        payload,
        value_col=col,
        method=method,
        stl_period=stl_period,
        seed=seed,
    )
    values = np.asarray(out, dtype=float)
    index = series.index if isinstance(series, pd.Series) else pd.RangeIndex(len(values))
    return pd.Series(values, index=index, name="score")


def detect_events(
    series: pd.Series | pd.DataFrame,
    *,
    value_col: str | None = None,
    method: str = "iqr",
    k: float = 3.0,
    min_length: int = 1,
    stl_period: int | None = None,
    seed: int = 7654321,
    **_ignored: Any,
) -> pd.DataFrame:
    """``nm_detect_events``: the consecutive stretches whose score crosses the
    threshold, ranked by their maximum. R reads a frame's ``date`` column as
    the stamps; a bare vector's windows come back as 1-based positions, which
    this maps onto the series' own index the way normet-py's ``detect_events``
    would have them."""
    payload, col = _trend_input(series, value_col)
    out = _rpc.call(
        "nm_detect_events",
        payload,
        value_col=col,
        method=method,
        k=float(k),
        min_length=int(min_length),
        stl_period=stl_period,
        seed=seed,
    )
    events = out if isinstance(out, pd.DataFrame) else pd.DataFrame(columns=_EVENT_COLUMNS)
    if len(events) and set(_EVENT_COLUMNS) <= set(events.columns):
        events = events[_EVENT_COLUMNS]
        if pd.api.types.is_numeric_dtype(events["start"]):
            # R found no stamps to recover and numbered the windows on its
            # 1-based vector grid; normet-py's table holds the record's own
            # index values, so the positions are read back through it.
            for edge in ("start", "end"):
                index = series.index if isinstance(series, pd.Series) else pd.RangeIndex(len(series))
                events[edge] = [index[int(v) - 1] for v in events[edge]]
    return events


_EVENT_COLUMNS = ["start", "end", "n", "max_score", "mean_score"]


# -- uncertainty -------------------------------------------------------------------------


def _unc_result(out: dict[str, Any]) -> UncDecomposition:
    index = out.get("date")
    if not isinstance(index, pd.DatetimeIndex):
        index = pd.DatetimeIndex(pd.to_datetime(index))
    return UncDecomposition(
        var_weather=np.asarray(out["var_weather"], dtype=float),
        var_model=np.asarray(out["var_model"], dtype=float),
        var_interaction=np.asarray(out["var_interaction"], dtype=float),
        var_total=np.asarray(out["var_total"], dtype=float),
        index=index,
        target=str(out["target"]),
        n_models=int(out["n_models"]),
        n_weather_draws=int(out["n_weather_draws"]),
        seed=int(out["seed"]),
        notes=_as_list(out.get("notes")),
    )


def decompose_uncertainty(
    df: pd.DataFrame,
    target: str,
    *,
    backend: str = "lightgbm",
    covariates: list[str] | None = None,
    variables_resample: list[str] | None = None,
    split_method: str = "ts",
    train_fraction: float = 0.75,
    model_config: Mapping[str, Any] | None = None,
    n_samples: int = 300,
    n_models: int = 10,
    seed: int = 7654321,
    n_cores: int | None = None,
    verbose: bool = False,
    **_ignored: Any,
) -> UncDecomposition:
    """``nm_decompose_uncertainty``: of the band's total per-date spread, how much is
    the met resampling, how much the model form and how much their interaction.
    R trains the members and splits the (members x draws) response; the result is
    normet-py's dataclass filled from it, so the window's tab, figure and verdict
    read it as they read normet-py's own. ``backend`` is R's: lightgbm or h2o."""
    _note_backend(backend)
    out = _rpc.call(
        "nm_decompose_uncertainty",
        df,
        target,
        backend=backend,
        covariates=list(covariates) if covariates else None,
        variables_resample=list(variables_resample) if variables_resample else None,
        split_method=split_method,
        train_fraction=float(train_fraction),
        model_config=dict(model_config) if model_config else None,
        n_samples=int(n_samples),
        n_models=int(n_models),
        seed=int(seed),
        n_cores=n_cores,
        verbose=verbose,
    )
    return _unc_result(out)


# -- data --------------------------------------------------------------------------------


def list_ukaq_stations(
    source: str = "aurn", pollutant: Any = None, site_type: Any = None, all_variables: bool = False
) -> pd.DataFrame:
    return _rpc.call(
        "nm_list_ukaq_stations",
        source=source,
        pollutant=pollutant,
        site_type=site_type,
        all_variables=all_variables,
    )


def fetch_ukaq_measurements(
    site: Any, year: Any, source: str = "aurn", pollutant: Any = None, on_missing: str = "warn", **_: Any
) -> pd.DataFrame:
    years = [int(y) for y in np.atleast_1d(year)]
    return _rpc.call(
        "nm_fetch_ukaq_measurements",
        site=site,
        year=years,
        source=source,
        pollutant=list(np.atleast_1d(pollutant)) if pollutant is not None else None,
        on_missing=on_missing,
    )


def _sites(sites: Any) -> Any:
    """normet-py's ``{name: (lat, lon)}`` as R's site table."""
    if isinstance(sites, Mapping):
        return pd.DataFrame(
            {
                "site": list(sites.keys()),
                "lat": [float(v[0]) for v in sites.values()],
                "lon": [float(v[1]) for v in sites.values()],
            }
        )
    return sites


def fetch_openmeteo_timeseries(sites: Any, date_from: str, date_to: str, variables: Any = None, **_: Any) -> pd.DataFrame:
    return _rpc.call(
        "nm_fetch_openmeteo_timeseries",
        sites=_sites(sites),
        date_from=str(date_from),
        date_to=str(date_to),
        variables=variables,
    )


def fetch_era5_timeseries(sites: Any, date_from: str, date_to: str, variables: Any = None, **_: Any) -> pd.DataFrame:
    return _rpc.call(
        "nm_fetch_era5_timeseries",
        sites=_sites(sites),
        date_from=str(date_from),
        date_to=str(date_to),
        variables=variables,
    )


def gdas1_filenames(date_from: Any, date_to: Any) -> list[str]:
    """The weekly GDAS1 files a date range touches (computed here: names only)."""
    from .io.gdas import gdas1_filenames as names

    return list(names(date_from, date_to))


def fetch_gdas1(date_from: Any, date_to: Any, cache_dir: str, on_missing: str = "warn", **_: Any) -> list[str]:
    out = _rpc.call(
        "nm_fetch_gdas1",
        date_from=str(pd.Timestamp(date_from).date()),
        date_to=str(pd.Timestamp(date_to).date()),
        cache_dir=str(Path(cache_dir).expanduser()),
        on_missing=on_missing,
    )
    return [str(p) for p in np.atleast_1d(out)] if out is not None else []


# -- trajectories ------------------------------------------------------------------------


class SourceRegion:
    """A region read from a vector file (GeoJSON, Shapefile…): R reads it again, by its
    file and name, when the features are built."""

    def __init__(self, path: str, name: str) -> None:
        self.path, self.name = path, name

    def __repr__(self) -> str:
        return f"<region {self.name} of {Path(self.path).name}>"


def load_source_regions(path: str) -> dict[str, SourceRegion]:
    """``nm_load_source_regions``: the regions a file names, by name."""
    names = _rpc.call(".gui_region_names", str(path))
    return {str(n): SourceRegion(str(path), str(n)) for n in np.atleast_1d(names)}


def _regions(source_regions: Mapping[str, Any] | None) -> dict[str, Any] | None:
    """Boxes as ``c(lon_min, lat_min, lon_max, lat_max)``, file regions by file and name."""
    if not source_regions:
        return None
    out: dict[str, Any] = {}
    for name, region in source_regions.items():
        if isinstance(region, SourceRegion):
            out[name] = {"__region_file__": region.path, "name": region.name}
        else:
            out[name] = [float(v) for v in region]
    return out


#: The physical weighting options the R trajectory functions take: None leaves R's
#: own default (the bridge drops None keyword values).
_PHYSICS = (
    "blh_coupled",
    "blh_factor",
    "min_blh_m",
    "fallback_height_m",
    "decay_hours",
    "scavenging_coeff",
)


def _naive_utc_index(values: Any) -> pd.DatetimeIndex:
    """Timestamps on HYSPLIT's clock: tz-naive UTC (a naive value is UTC already)."""
    try:
        idx = pd.DatetimeIndex(values)
    except (TypeError, ValueError):
        idx = pd.DatetimeIndex(pd.to_datetime(values, errors="coerce"))
    if idx.tz is not None:
        return idx.tz_convert("UTC").tz_localize(None)
    return idx


def _series_frame(series: Any, value_col: str | None = None, date_col: str = "date") -> pd.DataFrame:
    """A target series as the R functions take it: ``date`` and ``value`` columns.

    A Series must carry a DatetimeIndex; a DataFrame is dated by its *date_col* (or
    its DatetimeIndex) and valued by *value_col* or, as normet-py infers, by the
    first of observed/normalised/emi_total/value or by its one numeric column.
    Zoned timestamps are put on UTC, as HYSPLIT's clock is, non-finite rows are
    dropped, and repeated timestamps averaged -- normet-py's
    ``_resolve_series_frame``.
    """
    if isinstance(series, pd.Series):
        if not isinstance(series.index, pd.DatetimeIndex):
            raise TypeError("Target Series must have a DatetimeIndex.")
        times = _naive_utc_index(series.index)
        vals = pd.to_numeric(series, errors="coerce").astype("float64")
    elif isinstance(series, pd.DataFrame):
        if date_col in series.columns:
            times = _naive_utc_index(series[date_col])
        elif isinstance(series.index, pd.DatetimeIndex):
            times = _naive_utc_index(series.index)
        else:
            raise KeyError(f"series has no {date_col!r} column and no DatetimeIndex.")
        col = value_col
        if col is None:
            for cand in ("observed", "normalised", "emi_total", "value"):
                if cand in series.columns and pd.api.types.is_numeric_dtype(series[cand]):
                    col = cand
                    break
        if col is None:
            num_cols = [
                c
                for c in series.columns
                if c != date_col and pd.api.types.is_numeric_dtype(series[c])
            ]
            if len(num_cols) == 1:
                col = num_cols[0]
            else:
                raise ValueError(
                    "Could not infer `value_col` uniquely; pass it explicitly "
                    f"(numeric columns: {num_cols[:8]})."
                )
        if col not in series.columns:
            raise KeyError(f"Column {col!r} not found in series.")
        vals = pd.to_numeric(series[col], errors="coerce").astype("float64")
    else:
        raise TypeError(f"series must be a Series or DataFrame, got {type(series).__name__}.")
    frame = pd.DataFrame({"date": times.to_numpy(), "value": vals.to_numpy()})
    frame = frame[frame["date"].notna() & np.isfinite(frame["value"])]
    if frame.empty:
        raise ValueError("No finite dated observations in `series`.")
    return (
        frame.groupby("date", as_index=False)["value"]
        .mean()
        .sort_values("date")
        .reset_index(drop=True)
    )


def _tolerance_arg(value: Any) -> Any:
    """A timestamp tolerance as R takes it: a Timedelta as seconds, text as written."""
    return value.total_seconds() if isinstance(value, pd.Timedelta) else value


def _dated_frame(df: Any, date_col: str = "date") -> pd.DataFrame:
    """A table with a *date_col* column, as R takes it (a dated index is reset)."""
    out = df.copy()
    if date_col in out.columns:
        return out
    if isinstance(out.index, pd.DatetimeIndex):
        out.index = out.index.rename(date_col)
        return out.reset_index()
    raise KeyError(f"`footprints` has no {date_col!r} column and no DatetimeIndex.")


def read_trajectory_endpoints(
    tdumps: Any, min_hours: float | None = None, site: str | None = None
) -> pd.DataFrame:
    """``nm_read_trajectory_endpoints``: every endpoint of the tdump files, as R
    reads them -- the table as it comes, on a plain index (not dated)."""
    paths = [tdumps] if isinstance(tdumps, str) else [str(p) for p in tdumps]
    out = _rpc.call("nm_read_trajectory_endpoints", paths, min_hours=min_hours, site=site)
    return out if isinstance(out, pd.DataFrame) else pd.DataFrame()


def trajectory_endpoint_weights(
    traj: Any,
    *,
    blh_coupled: bool = True,
    blh_factor: float = 1.0,
    min_blh_m: float = 100.0,
    fallback_height_m: float | None = 1500.0,
    decay_hours: float | None = None,
    scavenging_coeff: float | None = None,
    exclude_receptor: bool = True,
) -> np.ndarray:
    """``nm_trajectory_endpoint_weights``: one trajectory's physical weights, by row
    (``fallback_height_m=None`` is left to R's 1500 m: the bridge drops None)."""
    out = _rpc.call(
        "nm_trajectory_endpoint_weights",
        traj,
        **_kept(
            {
                "blh_coupled": blh_coupled,
                "blh_factor": blh_factor,
                "min_blh_m": min_blh_m,
                "fallback_height_m": fallback_height_m,
                "decay_hours": decay_hours,
                "scavenging_coeff": scavenging_coeff,
                "exclude_receptor": exclude_receptor,
            },
            *_PHYSICS,
            "exclude_receptor",
        ),
    )
    return _floats(out)


def gridded_receptor_model(
    endpoints: Any,
    series: Any,
    method: str = "wcwt",
    *,
    value_col: str | None = None,
    date_col: str = "date",
    tolerance: Any = None,
    grid_res: float = 0.5,
    threshold: float | None = None,
    **physics: Any,
) -> ReceptorGridResult:
    """``nm_gridded_receptor_model``: R's WPSCF/WCWT field and the exposures it maps.

    The physical options (*blh_coupled*, *decay_hours*, *scavenging_coeff* and the
    rest of normet-py's Layer-1 set) come in as keyword arguments; left out, R's
    defaults apply.
    """
    out = _rpc.call(
        "nm_gridded_receptor_model",
        endpoints,
        _series_frame(series, value_col=value_col, date_col=date_col),
        method=method,
        value_col="value",
        date_col="date",
        grid_res=float(grid_res),
        tolerance=_tolerance_arg(tolerance),
        threshold=threshold,
        **_kept(
            physics,
            *_PHYSICS,
            "exclude_receptor",
            "lon_edges",
            "lat_edges",
            "pad_deg",
            "threshold_quantile",
            "min_dist_km",
            "min_count",
            "weighting",
        ),
    )
    count = _matrix(out.get("count"))
    return ReceptorGridResult(
        method=str(out.get("method", method)),
        lon_edges=_floats(out.get("lon_edges")),
        lat_edges=_floats(out.get("lat_edges")),
        lon_centers=_floats(out.get("lon_centers")),
        lat_centers=_floats(out.get("lat_centers")),
        field=_matrix(out.get("field")),
        weighted=_matrix(out.get("weighted")),
        weight_matrix=_matrix(out.get("weight_matrix")),
        exposure=_matrix(out.get("exposure")),
        count=np.nan_to_num(count, nan=0.0).astype(np.int64) if count.size else count,
        receptor_lat=float(out["receptor_lat"]),
        receptor_lon=float(out["receptor_lon"]),
        threshold=None if out.get("threshold") is None else float(out["threshold"]),
        n_matched_trajectories=int(out["n_matched_trajectories"]),
    )


def wpscf(endpoints: Any, series: Any, **kwargs: Any) -> ReceptorGridResult:
    """Weighted Potential Source Contribution Function (``gridded_receptor_model``)."""
    kwargs.pop("method", None)
    return gridded_receptor_model(endpoints, series, method="wpscf", **kwargs)


def wcwt(endpoints: Any, series: Any, **kwargs: Any) -> ReceptorGridResult:
    """Weighted Concentration Weighted Trajectory field (``gridded_receptor_model``)."""
    kwargs.pop("method", None)
    return gridded_receptor_model(endpoints, series, method="wcwt", **kwargs)


def build_footprint_matrix(
    endpoints: Any, source_regions: Mapping[str, Any] | None, **physics: Any
) -> pd.DataFrame:
    """``nm_build_footprint_matrix``: the ``(date × region)`` footprint matrix, on a
    date index (multiple release heights averaged per region)."""
    out = _rpc.call(
        ".gui_build_footprint_matrix",
        endpoints,
        regions=_regions(source_regions),
        **_kept(physics, *_PHYSICS, "exclude_receptor"),
    )
    return _dated(out) if isinstance(out, pd.DataFrame) else pd.DataFrame()


def invert_source_footprints(
    footprints: pd.DataFrame,
    series: Any,
    *,
    value_col: str | None = None,
    date_col: str = "date",
    region_cols: Iterable[str] | None = None,
    alpha: float | Iterable[float] | str = "auto",
    non_negative: bool = True,
    n_bootstrap: int = 200,
    block_length: int | None = None,
    seed: int = 7_654_321,
    window_days: float | None = None,
    step_days: float | None = None,
    min_window_obs: int = 20,
) -> FootprintInversionResult:
    """``nm_invert_source_footprints``: R's regularized inversion of the region
    footprints, in normet-py's result shape (contributions on a date index)."""
    if isinstance(alpha, str):
        alpha_arg: Any = alpha
    elif np.isscalar(alpha):
        alpha_arg = float(alpha)
    else:
        alpha_arg = [float(a) for a in alpha]
    out = _rpc.call(
        "nm_invert_source_footprints",
        _dated_frame(footprints, date_col),
        _series_frame(series, value_col=value_col, date_col=date_col),
        value_col="value",
        date_col="date",
        region_cols=[str(c) for c in region_cols] if region_cols is not None else None,
        alpha=alpha_arg,
        non_negative=bool(non_negative),
        n_bootstrap=int(n_bootstrap),
        block_length=block_length,
        seed=int(seed),
        window_days=window_days,
        step_days=step_days,
        min_window_obs=int(min_window_obs),
    )
    contributions = out.get("contributions")
    rolling = out.get("rolling_beta")
    return FootprintInversionResult(
        intercept=_float_or_nan(out.get("intercept")),
        regions=_frame(out.get("regions")),
        contributions=_dated(contributions) if isinstance(contributions, pd.DataFrame) else pd.DataFrame(),
        alpha=_float_or_nan(out.get("alpha")),
        r2=_float_or_nan(out.get("r2")),
        rmse=_float_or_nan(out.get("rmse")),
        n_obs=int(out.get("n_obs") or 0),
        rolling_beta=_dated(rolling) if isinstance(rolling, pd.DataFrame) else None,
    )


def invert_multisite_footprints(
    footprints_by_site: Mapping[str, pd.DataFrame],
    series_by_site: Mapping[str, Any],
    *,
    value_col: str | None = None,
    region_cols: Iterable[str] | None = None,
    alpha: float | Iterable[float] | str = "auto",
    spatial_alpha: float = 0.0,
    spatial_scale_km: float = 100.0,
    non_negative: bool = True,
    n_bootstrap: int = 200,
    block_length: int | None = None,
    seed: int = 7_654_321,
    **_ignored: Any,
) -> Any:
    """``nm_invert_multisite_footprints``: one shared regional intensity per site
    and a background per site -- ``regions``, ``site_metrics``, ``contributions``
    (indexed by date, one block of rows per site) and the fit's scores."""
    if isinstance(alpha, str):
        alpha_arg: Any = alpha
    elif np.isscalar(alpha):
        alpha_arg = float(alpha)
    else:
        alpha_arg = [float(a) for a in alpha]
    footprints = {
        str(site): _dated_frame(footprints, "date")
        for site, footprints in footprints_by_site.items()
    }
    series = {
        str(site): _series_frame(series, value_col=value_col, date_col="date")
        for site, series in series_by_site.items()
    }
    out = _rpc.call(
        "nm_invert_multisite_footprints",
        footprints,
        series,
        value_col="value",
        date_col="date",
        region_cols=[str(c) for c in region_cols] if region_cols is not None else None,
        alpha=alpha_arg,
        spatial_alpha=float(spatial_alpha),
        spatial_scale_km=float(spatial_scale_km),
        non_negative=bool(non_negative),
        n_bootstrap=int(n_bootstrap),
        block_length=block_length,
        seed=int(seed),
    )
    contributions = out.get("contributions")
    return SimpleNamespace(
        intercepts=out.get("intercepts"),
        regions=_frame(out.get("regions")),
        site_metrics=_frame(out.get("site_metrics")),
        contributions=_dated(contributions) if isinstance(contributions, pd.DataFrame) else pd.DataFrame(),
        alpha=_float_or_nan(out.get("alpha")),
        spatial_alpha=out.get("spatial_alpha"),
        r2=_float_or_nan(out.get("r2")),
        rmse=_float_or_nan(out.get("rmse")),
        n_obs=int(out.get("n_obs") or 0),
    )


def cluster_trajectories(
    endpoints: Any,
    *,
    n_clusters: int | None = None,
    max_clusters: int = 8,
    n_points: int | None = None,
    z_scale: float = 0.0,
    metric: str = "euclidean",
    series: Any = None,
    value_col: str | None = None,
    date_col: str = "date",
    tolerance: Any = None,
    min_hours: float | None = None,
) -> TrajectoryClusterResult:
    """``nm_cluster_trajectories``: R's clusters, in normet-py's result shape
    (labels a ``traj_cluster`` Series on a date index)."""
    out = _rpc.call(
        "nm_cluster_trajectories",
        endpoints,
        series=_series_frame(series, value_col=value_col, date_col=date_col) if series is not None else None,
        value_col="value",
        date_col="date",
        n_clusters=n_clusters,
        max_clusters=int(max_clusters),
        n_points=n_points,
        z_scale=float(z_scale),
        metric=metric,
        tolerance=_tolerance_arg(tolerance),
        min_hours=min_hours,
    )
    labels = out.get("labels")
    if isinstance(labels, pd.DataFrame) and "date" in labels.columns:
        df = _dated(labels)
        col = "traj_cluster" if "traj_cluster" in df.columns else next(
            (c for c in df.columns), None
        )
        labels = pd.Series(
            df[col].to_numpy() if col is not None else [], index=df.index, name="traj_cluster"
        )
    else:
        labels = pd.Series(dtype=float, name="traj_cluster")
    return TrajectoryClusterResult(
        labels=labels,
        centroids=_frame(out.get("centroids")),
        summary=_frame(out.get("summary")),
        tsv=_frame(out.get("tsv")),
        n_clusters=int(out.get("n_clusters") or 0),
    )


def build_trajectory_features(
    tdumps: Any,
    source_regions: Mapping[str, Any] | None = None,
    prefix: str = "traj_",
    min_hours: float | None = None,
    date_col: str = "date",
    *,
    blh_coupled: bool | None = None,
    blh_factor: float | None = None,
    min_blh_m: float | None = None,
    fallback_height_m: float | None = None,
    decay_hours: float | None = None,
    scavenging_coeff: float | None = None,
    horizons_h: Iterable[Iterable[float]] | None = None,
    physics: bool | None = None,
) -> pd.DataFrame:
    """``nm_build_trajectory_features``: indexed by receptor time.

    *blh_coupled*, *blh_factor*, *min_blh_m*, *fallback_height_m*, *decay_hours*,
    *scavenging_coeff* and *horizons_h* are the physical weighting and horizon
    options; *physics* emits the Layer-1 physical descriptors. Left ``None``,
    R's defaults apply.
    """
    paths = [tdumps] if isinstance(tdumps, str) else [str(p) for p in tdumps]
    out = _rpc.call(
        ".gui_build_trajectory_features",
        paths,
        regions=_regions(source_regions),
        prefix=prefix,
        min_hours=min_hours,
        date_col=date_col,
        **_kept(
            {
                "blh_coupled": blh_coupled,
                "blh_factor": blh_factor,
                "min_blh_m": min_blh_m,
                "fallback_height_m": fallback_height_m,
                "decay_hours": decay_hours,
                "scavenging_coeff": scavenging_coeff,
                "horizons_h": [list(h) for h in horizons_h] if horizons_h is not None else None,
                "physics": physics,
            },
            *_PHYSICS,
            "horizons_h",
            "physics",
        ),
    )
    return _dated(out) if isinstance(out, pd.DataFrame) and len(out) else pd.DataFrame()


def run_back_trajectories(
    times: Iterable[Any],
    lat: float,
    lon: float,
    met_files: Any,
    hysplit_exec: str,
    height_m: float = 500.0,
    hours_back: int = 72,
    work_dir: str | None = None,
    diagnostics: Iterable[str] | None = None,
    source_regions: Mapping[str, Any] | None = None,
    prefix: str = "traj_",
    min_hours: float | None = None,
    timeout: int = 600,
    stop: threading.Event | None = None,
    heights_m: Iterable[float] | None = None,
    n_workers: int | None = None,
    blh_coupled: bool | None = None,
    blh_factor: float | None = None,
    min_blh_m: float | None = None,
    fallback_height_m: float | None = None,
    decay_hours: float | None = None,
    scavenging_coeff: float | None = None,
    horizons_h: Iterable[Iterable[float]] | None = None,
    physics: bool | None = None,
    **_: Any,
) -> pd.DataFrame:
    """``nm_run_back_trajectories``; setting *stop* stops the R run in progress.

    *heights_m* runs several start heights in one CONTROL pass, *n_workers* runs
    across timestamps in parallel, and the physical options and *physics* are the
    ones ``nm_build_trajectory_features`` takes; left ``None``, R's defaults
    apply.
    """
    watcher = None
    if stop is not None:
        done = threading.Event()

        def watch() -> None:
            while not done.wait(0.3):
                if stop.is_set():
                    _rpc.cancel()
                    return

        watcher = threading.Thread(target=watch, daemon=True)
        watcher.start()
    stamps = [pd.Timestamp(t) for t in times]
    stamps = [t.tz_convert("UTC").tz_localize(None) if t.tzinfo else t for t in stamps if not pd.isna(t)]
    try:
        out = _rpc.call(
            ".gui_run_back_trajectories",
            stamps,
            lat=float(lat),
            lon=float(lon),
            met_files=[str(m) for m in np.atleast_1d(met_files)],
            hysplit_exec=str(hysplit_exec),
            height_m=float(height_m),
            heights_m=[float(h) for h in heights_m] if heights_m is not None else None,
            n_workers=int(n_workers) if n_workers is not None else None,
            hours_back=int(hours_back),
            work_dir=str(work_dir) if work_dir is not None else None,
            diagnostics=list(diagnostics) if diagnostics is not None else None,
            regions=_regions(source_regions),
            prefix=prefix,
            min_hours=min_hours,
            timeout=int(timeout),
            **_kept(
                {
                    "blh_coupled": blh_coupled,
                    "blh_factor": blh_factor,
                    "min_blh_m": min_blh_m,
                    "fallback_height_m": fallback_height_m,
                    "decay_hours": decay_hours,
                    "scavenging_coeff": scavenging_coeff,
                    "horizons_h": [list(h) for h in horizons_h] if horizons_h is not None else None,
                    "physics": physics,
                },
                *_PHYSICS,
                "horizons_h",
                "physics",
            ),
        )
    except _rpc.RError:
        if stop is not None and stop.is_set():
            return pd.DataFrame()
        raise
    finally:
        if watcher is not None:
            done.set()
    return _dated(out) if isinstance(out, pd.DataFrame) and len(out) else pd.DataFrame()


# -- a run and its report ----------------------------------------------------------------


def make_run(
    result: Any = None,
    kind: str = "run",
    config: Mapping[str, Any] | None = None,
    df: pd.DataFrame | None = None,
    df_prep: pd.DataFrame | None = None,
    model: Any = None,
    seed: int | None = None,
    **_: Any,
) -> RObject:
    """``nm_make_run``: a result with its provenance, kept in R."""
    res = result.reset_index() if isinstance(result, pd.DataFrame) and result.index.name == "date" else result
    return _rpc.call(
        "nm_make_run",
        res,
        kind=kind,
        config=dict(config) if config else None,
        df=df,
        df_prep=df_prep,
        model=model,
        seed=seed,
    )


def generate_html_report(run: RObject, out_path: str, *, title: str | None = None, lang: str = "en", **_: Any) -> Path:
    """``nm_generate_html``: the run's single-file HTML report."""
    _rpc.call("nm_generate_html", run, out_path=str(out_path), title=title, lang=lang)
    return Path(out_path)
