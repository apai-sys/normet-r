"""Synthetic benchmarks and their scores: the R package's, in normet-py's shapes.

The window's File → Load Example → Synthetic benchmark… and File → Score
benchmark against truth are normet-py's menus; the data-generating families
(F1-F6) and the scores (with optional shuffle control) are
``nm_make_synthetic_benchmark`` and ``nm_evaluate_benchmark`` in the normet R
package. The draw is R's own generator, so a seed is reproducible in this
window but does not reproduce normet-py's numpy values.
"""

from __future__ import annotations

from types import SimpleNamespace
from typing import Any

import pandas as pd

from ... import _rpc
from .._r import _dated_frame, _float_or_nan, _frame

__all__ = ["evaluate_benchmark", "make_synthetic_benchmark"]


def make_synthetic_benchmark(
    family: str = "F1_additive",
    n_days: int = 180,
    freq: str = "h",
    seed: int = 42,
    *,
    start_date: str = "2023-01-01",
    event_start_day: int | None = None,
    event_duration_days: int | None = None,
    event_reduction_pct: float = -30.0,
    trend_pct_per_year: float = -5.0,
    noise_sd: float = 1.5,
    interaction_lambda: float = 0.5,
    floor_clip_quantile: float = 0.0,
    **_: Any,
) -> Any:
    """``nm_make_synthetic_benchmark``: the observed frame, its known truth and
    the meteorology the normalisation should be scored on."""
    out = _rpc.call(
        "nm_make_synthetic_benchmark",
        family=str(family),
        n_days=int(n_days),
        freq=str(freq),
        start_date=str(start_date),
        event_start_day=event_start_day,
        event_duration_days=event_duration_days,
        event_reduction_pct=float(event_reduction_pct),
        trend_pct_per_year=float(trend_pct_per_year),
        noise_sd=float(noise_sd),
        seed=int(seed),
        interaction_lambda=float(interaction_lambda),
        floor_clip_quantile=float(floor_clip_quantile),
    )
    metadata = out.get("metadata") or {}
    if isinstance(metadata, dict):
        metadata = {
            k: (int(v) if k == "n_days" and v is not None else v)
            for k, v in metadata.items()
        }
    return SimpleNamespace(
        family=str(out.get("family")),
        df=_frame(out.get("df")),
        truth=_frame(out.get("truth")),
        covariates=list(out.get("covariates") or []),
        met_covariates=list(out.get("met_covariates") or []),
        target=str(out.get("target")),
        event_start=out.get("event_start"),
        event_end=out.get("event_end"),
        metadata=metadata,
    )


def evaluate_benchmark(
    benchmark: Any,
    result: pd.DataFrame,
    col: str = "normalised",
    target_truth_col: str = "emission_true",
    *,
    shuffle_control: bool = False,
    seed: int = 0,
) -> dict[str, float]:
    """``nm_evaluate_benchmark``: the scores against the benchmark's truth.

    *result* is the normalised table the window holds (indexed by date); its
    ``col`` column is matched to the truth on timestamps, as R does.
    """
    payload = {
        "truth": benchmark.truth,
        "df": benchmark.df,
        "met_covariates": list(benchmark.met_covariates),
    }
    out = _rpc.call(
        "nm_evaluate_benchmark",
        payload,
        _dated_frame(result, "date"),
        col=str(col),
        target_truth_col=str(target_truth_col),
        shuffle_control=bool(shuffle_control),
        seed=int(seed),
    )
    return {str(k): _float_or_nan(v) for k, v in (out or {}).items()}
