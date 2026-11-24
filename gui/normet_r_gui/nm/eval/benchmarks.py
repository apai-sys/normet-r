"""Synthetic benchmarks and their scores: the R package's, in normet-py's shapes.

The window's File → Load Example → Synthetic benchmark… and File → Score
benchmark against truth are normet-py's menus; the data-generating families
(F1-F5) and the six scores are ``nm_make_synthetic_benchmark`` and
``nm_evaluate_benchmark`` in the normet R package. The draw is R's own
generator, so a seed is reproducible in this window but does not reproduce
normet-py's numpy values.
"""

from __future__ import annotations

from types import SimpleNamespace
from typing import Any

import pandas as pd

from ... import _rpc
from .._r import _dated_frame, _frame, _float_or_nan

__all__ = ["evaluate_benchmark", "make_synthetic_benchmark"]


def make_synthetic_benchmark(
    family: str = "F1_additive",
    n_days: int = 180,
    freq: str = "h",
    seed: int = 42,
    **_: Any,
) -> Any:
    """``nm_make_synthetic_benchmark``: the observed frame, its known truth and
    the meteorology the normalisation should be scored on."""
    out = _rpc.call(
        "nm_make_synthetic_benchmark",
        family=str(family),
        n_days=int(n_days),
        freq=str(freq),
        seed=int(seed),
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
) -> dict[str, float]:
    """``nm_evaluate_benchmark``: the six scores against the benchmark's truth.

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
    )
    return {str(k): _float_or_nan(v) for k, v in (out or {}).items()}
