"""World model, Latent JEPA, and multisite world model backed by the normet R package.

Every estimator routes through ``rpc.R`` to R's pure-R implementations
(``nm_world_model_config``, ``nm_fit_world_model``, ``nm_wm_normalise``,
``nm_fit_latent_jepa``, ``nm_jepa_anomaly_scores``, ``nm_detect_jepa_events``,
``nm_jepa_scm``, ``nm_fit_multisite_world_model``, ``nm_wm_multisite_decompose``)
and returns shapes matching normet-py's ``normet.world_model`` API.
"""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import asdict, dataclass
from types import SimpleNamespace
from typing import Any

import numpy as np
import pandas as pd

from .. import _rpc
from . import _r

__all__ = [
    "LatentJEPA",
    "MultisiteWorldModel",
    "SeparableWorldModel",
    "WorldModelConfig",
    "WorldModelNormaliseResult",
    "detect_jepa_events",
    "fit_world_model",
    "jepa_scm",
]


@dataclass
class WorldModelConfig:
    """Configuration for R's separable world model (``nm_world_model_config``)."""

    backend: str = "separable"
    met_head: str = "gam"
    n_knots: int = 6
    met_degree: int = 1
    met_interactions: bool = False
    n_harmonics: int = 2
    coordinate_order: str = "auto"
    lambda_rc: float = 1.0
    lambda_het: float = 2.0
    lambda_reg: float = 0.05
    ar_persistence: bool = True
    carryover_min_phi: float = 0.15
    alphas: tuple[float, ...] = (0.5, 2.0, 10.0, 50.0, 200.0)
    fixed_gamma: float | None = None
    background: float | str | None = None
    bg_quantile: float = 0.05
    learn_mixing: bool = True
    seed: int = 7_654_321

    def to_r(self) -> dict[str, Any]:
        raw = asdict(self)
        raw["alphas"] = [float(a) for a in self.alphas]
        return {k: v for k, v in raw.items() if v is not None}


class WorldModelNormaliseResult:
    """Result of ``SeparableWorldModel.normalise`` (R's ``nm_wm_normalise``)."""

    def __init__(self, payload: dict[str, Any]) -> None:
        self.df: pd.DataFrame = _r._dated(payload.get("df"))
        self.species: list[str] = _r._as_list(payload.get("species"))
        self.latent_audit = payload.get("latent_audit")
        self.raw_audit = payload.get("raw_audit")
        self.separability_gain = payload.get("separability_gain")
        self.metadata = payload.get("metadata") or {}

    def to_normet_frame(self, target: str | None = None) -> pd.DataFrame:
        """Return a dated DataFrame with ``observed``, ``normalised``, and ``factual``."""
        sp = target or (self.species[0] if self.species else None)
        df = self.df
        if sp is not None and f"{sp}_normalised" in df.columns:
            out = pd.DataFrame(index=df.index)
            if f"{sp}_observed" in df.columns:
                out["observed"] = df[f"{sp}_observed"]
            out["normalised"] = df[f"{sp}_normalised"]
            if f"{sp}_factual" in df.columns:
                out["factual"] = df[f"{sp}_factual"]
            for col in df.columns:
                prefix = f"{sp}_q"
                if col.startswith(prefix):
                    out["q" + col[len(prefix) :]] = df[col]
            return out
        return df.copy()


class SeparableWorldModel:
    """Handle to a fitted R ``nm_world_model``."""

    def __init__(self, handle: Any, target_cols: Sequence[str], met_cols: Sequence[str]) -> None:
        self._handle = handle
        self.target_cols = [str(c) for c in target_cols]
        self.met_cols = [str(c) for c in met_cols]

    def normalise(
        self,
        df: pd.DataFrame,
        *,
        n_samples: int = 100,
        paired: bool = True,
        pool_df: pd.DataFrame | None = None,
        quantiles: Sequence[float] | None = None,
        seed: int | None = None,
        method: str = "auto",
        n_quad: int = 64,
    ) -> WorldModelNormaliseResult:
        out = _rpc.call(
            "nm_wm_normalise",
            self._handle,
            _r._dated_frame(df, "date"),
            n_samples=int(n_samples),
            paired=bool(paired),
            pool_df=_r._dated_frame(pool_df, "date") if pool_df is not None else None,
            quantiles=[float(q) for q in quantiles] if quantiles else None,
            seed=int(seed) if seed is not None else None,
            method=str(method),
            n_quad=int(n_quad),
        )
        return WorldModelNormaliseResult(out)


def fit_world_model(
    df: pd.DataFrame,
    target_cols: Sequence[str] | str,
    met_cols: Sequence[str],
    *,
    config: WorldModelConfig | dict[str, Any] | None = None,
    **kwargs: Any,
) -> SeparableWorldModel:
    """``nm_fit_world_model``: fit a separable latent world model in R."""
    targets = [target_cols] if isinstance(target_cols, str) else [str(c) for c in target_cols]
    mets = [str(c) for c in met_cols]
    cfg_dict: dict[str, Any] | None = None
    if isinstance(config, WorldModelConfig):
        cfg_dict = config.to_r()
    elif isinstance(config, dict):
        cfg_dict = dict(config)
    handle = _rpc.call(
        "nm_fit_world_model",
        _r._dated_frame(df, "date"),
        target_cols=targets,
        met_cols=mets,
        config=cfg_dict,
        **{k: v for k, v in kwargs.items() if v is not None},
    )
    return SeparableWorldModel(handle, targets, mets)


class LatentJEPA:
    """Handle to R's ``nm_latent_jepa`` model."""

    def __init__(
        self,
        *,
        patch_length: int = 6,
        stride: int | None = None,
        latent_dim: int = 8,
        met_degree: int = 2,
        n_harmonics: int = 2,
        alphas: Sequence[float] = (0.1, 1.0, 10.0, 100.0),
        encoder: str = "spectral_lag",
        context_length: int = 2048,
        seed: int = 7_654_321,
    ) -> None:
        self.patch_length = int(patch_length)
        self.stride = None if stride is None else int(stride)
        self.latent_dim = int(latent_dim)
        self.met_degree = int(met_degree)
        self.n_harmonics = int(n_harmonics)
        self.alphas = [float(a) for a in alphas]
        self.encoder = str(encoder)
        self.context_length = int(context_length)
        self.seed = int(seed)
        self._handle: Any = None
        self.target_cols: list[str] = []
        self.met_cols: list[str] = []

    def fit(
        self,
        df: pd.DataFrame,
        target_cols: Sequence[str] | str,
        met_cols: Sequence[str] = (),
        *,
        date_col: str = "date",
    ) -> LatentJEPA:
        self.target_cols = [target_cols] if isinstance(target_cols, str) else [str(c) for c in target_cols]
        self.met_cols = [str(c) for c in met_cols]
        self._handle = _rpc.call(
            "nm_fit_latent_jepa",
            _r._dated_frame(df, date_col),
            target_cols=self.target_cols,
            met_cols=self.met_cols,
            patch_length=self.patch_length,
            stride=self.stride,
            latent_dim=self.latent_dim,
            met_degree=self.met_degree,
            n_harmonics=self.n_harmonics,
            alphas=self.alphas,
            encoder=self.encoder,
            context_length=self.context_length,
            date_col=date_col,
            seed=self.seed,
        )
        return self

    def anomaly_scores(self, df: pd.DataFrame) -> pd.Series:
        out = _rpc.call(
            "nm_jepa_anomaly_scores",
            _r._dated_frame(df, "date"),
            jepa=self._handle,
        )
        vals = _r._floats(out)
        idx = df.index if len(vals) == len(df) else pd.RangeIndex(len(vals))
        return pd.Series(vals, index=idx, name="score")


def detect_jepa_events(
    df: pd.DataFrame,
    target_cols: Sequence[str] | str | None = None,
    met_cols: Sequence[str] | None = None,
    *,
    threshold: float = 3.0,
    min_length: int = 1,
    jepa: LatentJEPA | None = None,
    **kwargs: Any,
) -> pd.DataFrame:
    """``nm_detect_jepa_events``: latent-innovation event windows."""
    targets = (
        None
        if target_cols is None
        else ([target_cols] if isinstance(target_cols, str) else [str(c) for c in target_cols])
    )
    mets = None if met_cols is None else [str(c) for c in met_cols]
    out = _rpc.call(
        "nm_detect_jepa_events",
        _r._dated_frame(df, "date"),
        target_cols=targets,
        met_cols=mets,
        jepa=jepa._handle if isinstance(jepa, LatentJEPA) else jepa,
        threshold=float(threshold),
        min_length=int(min_length),
        **{k: v for k, v in kwargs.items() if v is not None},
    )
    cols = ["start", "end", "n", "max_score", "mean_score"]
    events = out if isinstance(out, pd.DataFrame) else pd.DataFrame(columns=cols)
    if len(events) and set(cols) <= set(events.columns):
        events = events[cols]
    return events


def jepa_scm(
    df: pd.DataFrame,
    *,
    date_col: str = "date",
    unit_col: str = "ID",
    outcome_col: str = "value",
    met_cols: Sequence[str] = (),
    treated_unit: Any = None,
    cutoff_date: Any = None,
    donors: Sequence[str] | None = None,
    patch_length: int = 6,
    stride: int | None = None,
    latent_dim: int = 6,
    met_head: str = "gam",
    n_knots: int = 6,
    top_k: int | None = None,
    min_similarity: float | None = None,
    l2_penalty: float = 0.05,
    **_: Any,
) -> Any:
    """``nm_jepa_scm``: AC-JEPA latent synthetic control."""
    out = _rpc.call(
        "nm_jepa_scm",
        df,
        date_col=date_col,
        unit_col=unit_col,
        outcome_col=outcome_col,
        met_cols=[str(c) for c in met_cols],
        treated_unit=treated_unit,
        cutoff_date=str(pd.Timestamp(cutoff_date).date()) if cutoff_date is not None else None,
        donors=[str(d) for d in donors] if donors is not None else None,
        patch_length=int(patch_length),
        stride=stride,
        latent_dim=int(latent_dim),
        met_head=str(met_head),
        n_knots=int(n_knots),
        top_k=top_k,
        min_similarity=min_similarity,
        l2_penalty=float(l2_penalty),
    )
    w = out.get("weights")
    if w is not None and not isinstance(w, pd.Series):
        w = pd.Series(w if isinstance(w, dict) else {}, name="weight", dtype=float)
    return SimpleNamespace(
        synthetic=_r._dated(out.get("synthetic")),
        weights=w,
        donor_table=_r._frame(out.get("donor_table")),
        cutoff_date=out.get("cutoff_date"),
        att=_r._float_or_nan(out.get("att")),
        att_pct=_r._float_or_nan(out.get("att_pct")),
        att_hac_se=_r._float_or_nan(out.get("att_hac_se")),
        pre_rmspe=_r._float_or_nan(out.get("pre_rmspe")),
        diagnostics=out.get("diagnostics") or {},
    )


class MultisiteWorldModel:
    """Handle to R's ``nm_multisite_world_model`` for Network Studio."""

    def __init__(
        self,
        *,
        n_regional_factors: int = 1,
        config: WorldModelConfig | dict[str, Any] | None = None,
    ) -> None:
        self.n_regional_factors = int(n_regional_factors)
        self.config = config
        self._handle: Any = None

    def fit(
        self,
        df: pd.DataFrame,
        *,
        date_col: str = "date",
        unit_col: str = "ID",
        outcome_col: str = "value",
        met_cols: Sequence[str] = (),
        n_samples: int = 60,
        method: str = "auto",
    ) -> MultisiteWorldModel:
        cfg_dict: dict[str, Any] | None = None
        if isinstance(self.config, WorldModelConfig):
            cfg_dict = self.config.to_r()
        elif isinstance(self.config, dict):
            cfg_dict = dict(self.config)
        self._handle = _rpc.call(
            "nm_fit_multisite_world_model",
            df,
            date_col=date_col,
            unit_col=unit_col,
            outcome_col=outcome_col,
            met_cols=[str(c) for c in met_cols],
            n_regional_factors=self.n_regional_factors,
            n_samples=int(n_samples),
            method=str(method),
            config=cfg_dict,
        )
        return self

    def decompose(self) -> Any:
        out = _rpc.call("nm_wm_multisite_decompose", self._handle)
        loadings = _r._frame(out.get("site_loadings"))
        if "site" in loadings.columns:
            loadings = loadings.set_index("site")
        return SimpleNamespace(
            observed=_r._dated(_r._frame(out.get("observed"))),
            deweathered=_r._dated(_r._frame(out.get("deweathered"))),
            regional_component=_r._dated(_r._frame(out.get("regional_component"))),
            local_component=_r._dated(_r._frame(out.get("local_component"))),
            regional_factors=_r._dated(_r._frame(out.get("regional_factors"))),
            site_loadings=loadings,
            variance_explained=_r._frame(out.get("variance_explained")),
            diagnostics=out.get("diagnostics") or {},
        )
