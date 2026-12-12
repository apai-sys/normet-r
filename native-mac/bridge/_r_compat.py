"""R-backed compatibility and adapter layer for the native macOS bridge.

Routes all ``normet.*`` imports used by ``normet_bridge.py``, ``normet_assistant.py``,
and ``r_cli.py`` to ``normet_r_gui`` (backed by the ``normet`` R package via
``rpc.R`` / ``Rscript``), with zero dependency on ``normet-py``.
"""

from __future__ import annotations

import contextlib
import datetime as _dt
import importlib
import json
import math
import os
import re
import subprocess
import sys
import tempfile
import types
import uuid
import zipfile
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

import joblib
import numpy as np
import pandas as pd

_BRIDGE_DIR = Path(__file__).resolve().parent
_REPO_ROOT = _BRIDGE_DIR.parent.parent
_GUI_DIR = _REPO_ROOT / "gui"

_R_ENGINE_MSG = (
    "This feature is not available in the R engine. "
    "The R engine supports LightGBM, H2O, and World Model (not Chronos/FLAML)."
)


def ensure_r_env() -> None:
    """Ensure ``gui/`` is on ``sys.path`` and ``PATH``/locale allow ``Rscript`` under launchd."""
    gui_str = str(_GUI_DIR)
    if _GUI_DIR.is_dir() and gui_str not in sys.path:
        sys.path.insert(0, gui_str)
    path_parts = [p for p in os.environ.get("PATH", "").split(os.pathsep) if p]
    for prefix in ("/usr/local/bin", "/opt/homebrew/bin"):
        if prefix not in path_parts:
            path_parts.insert(0, prefix)
    os.environ["PATH"] = os.pathsep.join(path_parts)
    os.environ.setdefault("LANG", "en_US.UTF-8")
    os.environ.setdefault("LC_ALL", "en_US.UTF-8")
    os.environ.setdefault("OPENBLAS_NUM_THREADS", "1")
    os.environ.setdefault("OMP_NUM_THREADS", "1")


ensure_r_env()


def _rpc_mod() -> Any:
    ensure_r_env()
    return importlib.import_module("normet_r_gui._rpc")


def _nm_mod() -> Any:
    ensure_r_env()
    return importlib.import_module("normet_r_gui.nm")


def _r_mod() -> Any:
    ensure_r_env()
    return importlib.import_module("normet_r_gui.nm._r")


def r_info() -> dict[str, Any]:
    """Return R and normet package version metadata from ``normet_r_gui.nm._r``."""
    ensure_r_env()
    try:
        chk = _r_mod().r_check()
        return {
            "normet": str(chk.get("normet", "")),
            "r": str(chk.get("r", "")),
            "lightgbm": bool(chk.get("lightgbm", False)),
            "h2o": bool(chk.get("h2o", False)),
            "rscript": _rpc_mod().rscript() or "",
        }
    except Exception:  # noqa: BLE001
        rscript = _rpc_mod().find_rscript() or "Rscript"
        r_ver = ""
        with contextlib.suppress(Exception):
            proc = subprocess.run([rscript, "--version"], capture_output=True, text=True, timeout=10)
            txt = (proc.stdout or proc.stderr or "").strip()
            m = re.search(r"(\d+\.\d+\.\d+)", txt)
            r_ver = m.group(1) if m else txt.splitlines()[0] if txt else ""
        return {"normet": "(R unavailable)", "r": r_ver, "lightgbm": False, "h2o": False, "rscript": rscript}


# ------------------------------------------------------------------ run archive (.joblib + .meta.json)
@dataclass
class RunArchive:
    """Serializable run archive compatible with the native app's ``.joblib`` + ``.meta.json`` contract."""

    kind: str = "run"
    result: pd.DataFrame | None = None
    df_prep: pd.DataFrame | None = None
    model: Any = None
    metadata: dict[str, Any] = field(default_factory=dict)


def _normalise_run_path(path: str | Path) -> tuple[Path, Path]:
    p = Path(path)
    if p.suffix == ".joblib":
        joblib_path = p
        meta_path = p.with_suffix(".meta.json")
    else:
        joblib_path = Path(str(p) + ".joblib")
        meta_path = Path(str(p) + ".meta.json")
    return joblib_path, meta_path


def save_run(
    path: str | Path,
    *,
    kind: str = "run",
    result: pd.DataFrame | None = None,
    df_prep: pd.DataFrame | None = None,
    model: Any = None,
    metadata: Mapping[str, Any] | None = None,
) -> Path:
    """Persist a run archive as ``<path>.joblib`` plus ``<path>.meta.json``."""
    joblib_path, meta_path = _normalise_run_path(path)
    joblib_path.parent.mkdir(parents=True, exist_ok=True)
    meta = dict(metadata or {})
    meta.setdefault("kind", kind)
    meta.setdefault("engine", "R")
    meta.setdefault("saved_at", _dt.datetime.now(_dt.timezone.utc).isoformat(timespec="seconds"))
    archive = RunArchive(kind=kind, result=result, df_prep=df_prep, model=model, metadata=meta)
    joblib.dump(archive, joblib_path, compress=3)
    with open(meta_path, "w", encoding="utf-8") as fh:
        json.dump(meta, fh, indent=2, default=str)
        fh.write("\n")
    return joblib_path


def load_run(path: str | Path) -> RunArchive:
    """Load a run archive written by :func:`save_run` (or a ``.joblib`` file)."""
    p = Path(path)
    candidates = [p, Path(str(p) + ".joblib")] if p.suffix != ".joblib" else [p]
    target = next((c for c in candidates if c.is_file()), None)
    if target is None:
        raise FileNotFoundError(f"run archive not found: {path}")
    obj = joblib.load(target)
    if isinstance(obj, RunArchive):
        return obj
    if isinstance(obj, dict):
        return RunArchive(
            kind=str(obj.get("kind") or "run"),
            result=obj.get("result"),
            df_prep=obj.get("df_prep"),
            model=obj.get("model"),
            metadata=dict(obj.get("metadata") or {}),
        )
    return RunArchive(
        kind=str(getattr(obj, "kind", "run")),
        result=getattr(obj, "result", None),
        df_prep=getattr(obj, "df_prep", None),
        model=getattr(obj, "model", None),
        metadata=dict(getattr(obj, "metadata", None) or {}),
    )


# ------------------------------------------------------------------ curation shim
def parse_exclusions(lines: Iterable[str]) -> list[tuple[pd.Timestamp, pd.Timestamp]]:
    """Parse date exclusion lines (``YYYY-MM-DD .. YYYY-MM-DD`` or a single day)."""
    spans: list[tuple[pd.Timestamp, pd.Timestamp]] = []
    for raw in lines:
        line = str(raw).strip()
        if not line or line.startswith("#"):
            continue
        if ".." in line:
            left, right = (p.strip() for p in line.split("..", 1))
            start = pd.Timestamp(left)
            end = pd.Timestamp(right)
            if len(right) <= 10:
                end = end + pd.Timedelta(days=1) - pd.Timedelta(microseconds=1)
        else:
            start = pd.Timestamp(line)
            end = start + pd.Timedelta(days=1) - pd.Timedelta(microseconds=1) if len(line) <= 10 else start
        if pd.isna(start) or pd.isna(end):
            raise ValueError(f"cannot parse exclusion span: {line!r}")
        if end < start:
            start, end = end, start
        spans.append((start.tz_localize(None) if start.tzinfo else start, end.tz_localize(None) if end.tzinfo else end))
    return spans


def excluded_mask(dates: pd.Series, spans: Sequence[tuple[pd.Timestamp, pd.Timestamp]]) -> pd.Series:
    """Boolean mask of timestamps falling inside any exclusion span."""
    stamps = pd.to_datetime(dates, errors="coerce")
    if getattr(stamps.dt, "tz", None) is not None:
        stamps = stamps.dt.tz_localize(None)
    mask = pd.Series(False, index=dates.index)
    for start, end in spans:
        mask = mask | ((stamps >= start) & (stamps <= end))
    return mask


def exclusion_lines(spans: Sequence[tuple[pd.Timestamp, pd.Timestamp]]) -> list[str]:
    """Canonical textual lines for parsed exclusion spans."""
    out: list[str] = []
    for start, end in spans:
        s_str = start.strftime("%Y-%m-%d") if start.hour == 0 and start.minute == 0 and start.second == 0 else start.isoformat(sep=" ", timespec="minutes")
        if end.hour == 23 and end.minute == 59 and end.second == 59 and end.date() == start.date():
            out.append(s_str)
        elif end.hour == 23 and end.minute == 59 and end.second == 59:
            out.append(f"{s_str} .. {end.strftime('%Y-%m-%d')}")
        else:
            out.append(f"{s_str} .. {end.isoformat(sep=' ', timespec='minutes')}")
    return out


# ------------------------------------------------------------------ direct R wrappers missing from nm._r
def ale(
    df: pd.DataFrame,
    model: Any,
    *,
    var_list: Sequence[str] | None = None,
    training_only: bool = True,
    n_bins: int = 20,
    quantile_range: tuple[float, float] = (0.01, 0.99),
    log_transform: bool = False,
    back_transform: str = "geometric",
    smearing_factor: float = 1.0,
    n_cores: int | None = None,
    verbose: bool = False,
    **_ignored: Any,
) -> pd.DataFrame:
    """Call R's ``nm_ale`` and return a DataFrame with ``variable``, ``value``, ``ale``."""
    out = _rpc_mod().call(
        "nm_ale",
        df,
        model,
        var_list=list(var_list) if var_list else None,
        training_only=bool(training_only),
        n_bins=int(n_bins),
        quantile_range=[float(quantile_range[0]), float(quantile_range[1])],
        log_transform=bool(log_transform),
        back_transform=str(back_transform),
        smearing_factor=float(smearing_factor),
        n_cores=n_cores,
        verbose=bool(verbose),
    )
    return out if isinstance(out, pd.DataFrame) else pd.DataFrame()


def calibration_curve(
    y_pred: Any,
    y_true: Any,
    *,
    n_bins: int = 10,
    strategy: str = "quantile",
) -> pd.DataFrame:
    """Call R's ``nm_calibration_curve``."""
    yp = [None if pd.isna(v) else float(v) for v in pd.to_numeric(pd.Series(y_pred), errors="coerce")]
    yt = [None if pd.isna(v) else float(v) for v in pd.to_numeric(pd.Series(y_true), errors="coerce")]
    out = _rpc_mod().call("nm_calibration_curve", yp, yt, n_bins=int(n_bins), strategy=str(strategy))
    return out if isinstance(out, pd.DataFrame) else pd.DataFrame()


def prepare_panel(
    df: pd.DataFrame,
    *,
    date_col: str = "date",
    unit_col: str = "ID",
    outcome_col: str = "value",
    cutoff_date: str,
    treated_unit: str | None = None,
    min_coverage: float = 0.65,
    date_from: str | None = None,
    date_to: str | None = None,
    freq: str = "D",
    max_donor_ratio: float = 0.3,
    **_ignored: Any,
) -> pd.DataFrame:
    """Call R's ``nm_prepare_panel``."""
    freq_map = {"D": "day", "d": "day", "h": "hour", "H": "hour", "W": "week", "M": "month", "ME": "month"}
    r_freq = freq_map.get(str(freq), str(freq))
    out = _rpc_mod().call(
        "nm_prepare_panel",
        df,
        date_col=str(date_col),
        unit_col=str(unit_col),
        outcome_col=str(outcome_col),
        cutoff_date=str(cutoff_date),
        treated_unit=treated_unit,
        min_coverage=float(min_coverage),
        date_from=date_from,
        date_to=date_to,
        freq=r_freq,
        max_donor_ratio=float(max_donor_ratio),
        verbose=False,
    )
    frame = out if isinstance(out, pd.DataFrame) else pd.DataFrame()
    n_units = int(frame[unit_col].nunique()) if unit_col in frame.columns else 0
    n_donors = max(0, n_units - (1 if treated_unit else 0))
    frame.attrs["n_donors"] = n_donors
    frame.attrs["donor_ratio"] = float(n_donors) / max(1, int(df[unit_col].nunique()) - (1 if treated_unit else 0)) if unit_col in df.columns else float("nan")
    return frame


def jepa_select_donors(
    df: pd.DataFrame,
    *,
    date_col: str = "date",
    unit_col: str = "ID",
    outcome_col: str = "value",
    met_cols: Sequence[str] = (),
    treated_unit: str | None = None,
    cutoff_date: str | None = None,
    donors: Sequence[str] | None = None,
    **_ignored: Any,
) -> pd.DataFrame:
    """Call R's ``nm_jepa_select_donors``."""
    out = _rpc_mod().call(
        "nm_jepa_select_donors",
        df,
        date_col=str(date_col),
        unit_col=str(unit_col),
        outcome_col=str(outcome_col),
        met_cols=[str(c) for c in met_cols],
        treated_unit=treated_unit,
        cutoff_date=str(cutoff_date) if cutoff_date is not None else None,
        donors=[str(d) for d in donors] if donors is not None else None,
    )
    if isinstance(out, pd.DataFrame):
        return out
    if isinstance(out, dict):
        for key in ("donor_table", "table", "scores", "similarity"):
            if isinstance(out.get(key), pd.DataFrame):
                return out[key]
    return pd.DataFrame()


def run_scm_staggered(
    df: pd.DataFrame,
    *,
    treated_units: Sequence[str],
    cutoff_dates: Mapping[str, str] | Sequence[str],
    date_col: str = "date",
    unit_col: str = "ID",
    outcome_col: str = "value",
    donors: Sequence[str] | None = None,
    scm_backend: str = "scm",
    post_agg: str = "mean",
    n_cores: int | None = None,
    **_extra: Any,
) -> pd.DataFrame:
    """Call R's ``nm_run_scm_staggered`` and attach ``event_study``/``unit_effects`` attrs."""
    if isinstance(cutoff_dates, Mapping):
        cutoffs_arg: Any = {str(k): str(v) for k, v in cutoff_dates.items()}
    else:
        cutoffs_arg = [str(v) for v in cutoff_dates]
    out = _rpc_mod().call(
        "nm_run_scm_staggered",
        df,
        date_col=str(date_col),
        unit_col=str(unit_col),
        outcome_col=str(outcome_col),
        treated_units=[str(u) for u in treated_units],
        cutoff_dates=cutoffs_arg,
        donors=[str(d) for d in donors] if donors else None,
        scm_backend=str(scm_backend),
        post_agg=str(post_agg),
        n_cores=n_cores,
        verbose=False,
    )
    if isinstance(out, pd.DataFrame):
        return out
    if isinstance(out, dict):
        summary = out.get("summary")
        if not isinstance(summary, pd.DataFrame):
            summary = pd.DataFrame(columns=["unit", "effect", "p_value"])
        ev = out.get("event_study")
        if isinstance(ev, pd.DataFrame):
            summary.attrs["event_study"] = ev
        ue = out.get("unit_effects")
        if isinstance(ue, dict):
            summary.attrs["unit_effects"] = {
                str(k): _r_mod()._dated(v) if isinstance(v, pd.DataFrame) else v for k, v in ue.items()
            }
        return summary
    return pd.DataFrame(columns=["unit", "effect", "p_value"])


def screen_aq_data(
    df: pd.DataFrame,
    *,
    target: str,
    date_col: str = "date",
    min_value: float = 0.0,
    max_value: float | None = None,
    negative_action: str = "nan",
    flatline_window: int | None = 6,
    bounds: Mapping[str, Sequence[float]] | None = None,
    iqr_multiplier: float | None = None,
    group_col: str | None = None,
    return_flags: bool = True,
) -> dict[str, Any]:
    """Call R's ``nm_screen_aq_data`` and return ``{cleaned, flags, summary}``."""
    kw: dict[str, Any] = {
        "target": str(target),
        "date_col": str(date_col),
        "min_value": float(min_value),
        "negative_action": str(negative_action),
        "flatline_window": int(flatline_window) if flatline_window and flatline_window > 0 else 0,
        "return_flags": bool(return_flags),
    }
    if max_value is not None:
        kw["max_value"] = float(max_value)
    if bounds:
        kw["bounds"] = {str(k): [float(v[0]), float(v[1])] for k, v in bounds.items()}
    if iqr_multiplier is not None:
        kw["iqr_multiplier"] = float(iqr_multiplier)
    if group_col:
        kw["group_col"] = str(group_col)
    out = _rpc_mod().call("nm_screen_aq_data", df, **kw)
    if isinstance(out, dict):
        cleaned = out.get("data") if isinstance(out.get("data"), pd.DataFrame) else df.copy()
        flags = out.get("flags") if isinstance(out.get("flags"), pd.DataFrame) else pd.DataFrame()
    elif isinstance(out, pd.DataFrame):
        cleaned, flags = out, pd.DataFrame()
    else:
        cleaned, flags = df.copy(), pd.DataFrame()
    counts: dict[str, int] = {}
    n_rows = int(len(cleaned))
    if not flags.empty:
        any_flag = pd.Series(False, index=flags.index)
        for col in flags.columns:
            col_bool = flags[col].fillna(False).astype(bool)
            counts[str(col)] = int(col_bool.sum())
            any_flag = any_flag | col_bool
        n_clean = int((~any_flag).sum())
    else:
        n_clean = int(cleaned[target].notna().sum()) if target in cleaned.columns else n_rows
    return {"cleaned": cleaned, "flags": flags, "summary": {"n_rows": n_rows, "n_clean": n_clean, "counts": counts}}


def analyze_lag(
    df: pd.DataFrame,
    *,
    target: str,
    driver: str | None = None,
    max_lag: int = 48,
    date_col: str = "date",
    prewhiten: bool = True,
    max_ar: int = 24,
    alpha: float = 0.05,
    freq: str | None = None,
) -> dict[str, Any]:
    """Call R's ``nm_analyze_lag`` and unpack ``nm_lag_diagnostics`` cleanly."""
    ensure_r_env()
    rscript = _rpc_mod().rscript() or "Rscript"
    with tempfile.TemporaryDirectory(prefix="normet_lag_") as tmp:
        in_csv = os.path.join(tmp, "input.csv")
        out_json = os.path.join(tmp, "summary.json")
        acf_csv = os.path.join(tmp, "acf.csv")
        pacf_csv = os.path.join(tmp, "pacf.csv")
        ccf_csv = os.path.join(tmp, "ccf.csv")
        cfg_json = os.path.join(tmp, "cfg.json")
        df_copy = df.copy()
        if date_col in df_copy.columns:
            df_copy[date_col] = pd.to_datetime(df_copy[date_col], errors="coerce").dt.strftime("%Y-%m-%dT%H:%M:%S")
        df_copy.to_csv(in_csv, index=False)
        with open(cfg_json, "w", encoding="utf-8") as fh:
            json.dump(
                {
                    "in_csv": in_csv,
                    "out_json": out_json,
                    "acf_csv": acf_csv,
                    "pacf_csv": pacf_csv,
                    "ccf_csv": ccf_csv,
                    "target": str(target),
                    "driver": driver if driver else None,
                    "max_lag": int(max_lag),
                    "date_col": str(date_col),
                    "prewhiten": bool(prewhiten),
                    "max_ar": int(max_ar),
                    "alpha": float(alpha),
                    "freq": freq if freq else None,
                },
                fh,
            )
        r_code = r"""
suppressPackageStartupMessages(library(normet))
args <- commandArgs(trailingOnly = TRUE)
cfg <- jsonlite::fromJSON(args[1], simplifyVector = TRUE)
df <- utils::read.csv(cfg$in_csv, stringsAsFactors = FALSE, check.names = FALSE)
if (cfg$date_col %in% names(df)) {
  df[[cfg$date_col]] <- as.POSIXct(df[[cfg$date_col]], format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
}
res <- nm_analyze_lag(
  df,
  target = cfg$target,
  driver = if (is.null(cfg$driver) || !nzchar(cfg$driver)) NULL else cfg$driver,
  max_lag = as.integer(cfg$max_lag),
  date_col = cfg$date_col,
  prewhiten = isTRUE(cfg$prewhiten),
  max_ar = as.integer(cfg$max_ar),
  alpha = as.numeric(cfg$alpha),
  freq = if (is.null(cfg$freq) || !nzchar(cfg$freq)) NULL else cfg$freq
)
write_lag_df <- function(tbl, path) {
  d <- as.data.frame(tbl)
  if (!"value" %in% names(d)) {
    val_col <- setdiff(names(d), "lag")[1]
    if (!is.na(val_col)) d$value <- d[[val_col]]
  }
  utils::write.csv(d[, intersect(c("lag", "value", setdiff(names(d), c("lag", "value"))), names(d)), drop = FALSE], path, row.names = FALSE)
}
write_lag_df(res$acf, cfg$acf_csv)
write_lag_df(res$pacf, cfg$pacf_csv)
if (!is.null(res$ccf) && is.data.frame(res$ccf) && nrow(res$ccf) > 0) {
  write_lag_df(res$ccf, cfg$ccf_csv)
}
summary_obj <- list(
  target = as.character(res$target),
  driver = if (is.null(res$driver)) NULL else as.character(res$driver),
  n = as.integer(res$n),
  alpha = as.numeric(res$alpha),
  band = as.numeric(res$band),
  target_ar_lags = as.list(as.integer(res$target_ar_lags %||% integer(0))),
  driver_lags = as.list(as.integer(res$driver_lags %||% integer(0))),
  peak_lag = if (is.null(res$peak_lag) || length(res$peak_lag) == 0 || is.na(res$peak_lag[1])) NULL else as.integer(res$peak_lag[1]),
  prewhitened = isTRUE(res$prewhitened)
)
writeLines(jsonlite::toJSON(summary_obj, auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE), cfg$out_json)
"""
        proc = subprocess.run([rscript, "--vanilla", "-e", r_code, cfg_json], capture_output=True, text=True, timeout=180)
        if proc.returncode != 0:
            raise RuntimeError(f"nm_analyze_lag failed:\n{proc.stderr or proc.stdout}")
        with open(out_json, encoding="utf-8") as fh:
            summary = json.load(fh)
        acf_df = pd.read_csv(acf_csv) if os.path.isfile(acf_csv) else pd.DataFrame(columns=["lag", "value"])
        pacf_df = pd.read_csv(pacf_csv) if os.path.isfile(pacf_csv) else pd.DataFrame(columns=["lag", "value"])
        ccf_df = pd.read_csv(ccf_csv) if os.path.isfile(ccf_csv) else None
        return {"summary": summary, "acf": acf_df, "pacf": pacf_df, "ccf": ccf_df}


def benchmark_world_models(
    *,
    families: Sequence[str] | None = None,
    methods: Sequence[str] = ("raw_linear", "log1p_linear", "separable_wm"),
    n_days: int = 45,
    n_samples: int = 80,
    noise_sd: float = 1.2,
    seed: int = 7_654_321,
    normalise_method: str = "auto",
) -> pd.DataFrame:
    """Call R's ``nm_benchmark_world_models``."""
    kw: dict[str, Any] = {
        "methods": [str(m) for m in methods],
        "n_days": int(n_days),
        "n_samples": int(n_samples),
        "noise_sd": float(noise_sd),
        "seed": int(seed),
        "normalise_method": str(normalise_method),
    }
    if families:
        kw["families"] = [str(f) for f in families]
    out = _rpc_mod().call("nm_benchmark_world_models", **kw)
    return out if isinstance(out, pd.DataFrame) else pd.DataFrame()


def benchmark_interaction_sweep(
    *,
    lambdas: Sequence[float] = (0.0, 0.25, 0.5, 0.75, 1.0),
    floor_clip_quantile: float = 0.0,
    n_days: int = 45,
    n_samples: int = 80,
    methods: Sequence[str] = ("raw_linear", "log1p_linear", "separable_wm"),
    seed: int = 7_654_321,
    normalise_method: str = "auto",
) -> pd.DataFrame:
    """Call R's ``nm_benchmark_interaction_sweep``."""
    out = _rpc_mod().call(
        "nm_benchmark_interaction_sweep",
        lambdas=[float(v) for v in lambdas],
        floor_clip_quantile=float(floor_clip_quantile),
        n_days=int(n_days),
        n_samples=int(n_samples),
        methods=[str(m) for m in methods],
        seed=int(seed),
        normalise_method=str(normalise_method),
    )
    return out if isinstance(out, pd.DataFrame) else pd.DataFrame()


# ------------------------------------------------------------------ WorldModel persistence & rollout adapter
class WorldModelAdapter:
    """Extends ``normet_r_gui.nm.world_model.SeparableWorldModel`` with save/load/rollout."""

    def __init__(self, handle: Any, species: Sequence[str] = ()) -> None:
        self._handle = handle
        self.species = [str(s) for s in species]

    @classmethod
    def load(cls, path: str | Path) -> WorldModelAdapter:
        handle = _rpc_mod().call("nm_wm_load", str(path))
        return cls(handle)

    def save(self, path: str | Path) -> Path:
        _rpc_mod().call("nm_wm_save", self._handle, str(path))
        return Path(path)

    def counterfactual_rollout(
        self,
        df: pd.DataFrame,
        *,
        start: str,
        end: str,
        weather_scenario: pd.DataFrame | None = None,
        met_shifts: Mapping[str, Any] | None = None,
        disturbance_scale: float = 1.0,
        species_scale: Mapping[str, float] | None = None,
        ar_carryover: bool = True,
        n_boot: int = 0,
        block_hours: int = 24,
        seed: int | None = None,
    ) -> types.SimpleNamespace:
        r_shifts = None
        if met_shifts:
            r_shifts = {}
            for k, v in met_shifts.items():
                if isinstance(v, (list, tuple)) and len(v) == 2:
                    r_shifts[str(k)] = [str(v[0]), float(v[1])]
                else:
                    r_shifts[str(k)] = float(v)
        kw: dict[str, Any] = {
            "start": str(start),
            "end": str(end),
            "disturbance_scale": float(disturbance_scale),
            "ar_carryover": bool(ar_carryover),
            "n_boot": int(n_boot),
            "block_hours": int(block_hours),
        }
        if weather_scenario is not None:
            kw["weather_scenario"] = _r_mod()._dated_frame(weather_scenario, "date")
        if r_shifts is not None:
            kw["met_shifts"] = r_shifts
        if species_scale is not None:
            kw["species_scale"] = {str(k): float(v) for k, v in species_scale.items()}
        if seed is not None:
            kw["seed"] = int(seed)
        out = _rpc_mod().call("nm_wm_rollout", self._handle, _r_mod()._dated_frame(df, "date"), **kw)
        dated = _r_mod()._dated
        return types.SimpleNamespace(
            start=out.get("start"),
            end=out.get("end"),
            species=_r_mod()._as_list(out.get("species")),
            actual=dated(out.get("actual")),
            counterfactual=dated(out.get("counterfactual")),
            difference=dated(out.get("difference")),
            counterfactual_p10=dated(out.get("counterfactual_p10")) if out.get("counterfactual_p10") is not None else None,
            counterfactual_p90=dated(out.get("counterfactual_p90")) if out.get("counterfactual_p90") is not None else None,
            separability_certificate=dict(out.get("separability_certificate") or {}),
            summary_metrics=dict(out.get("summary_metrics") or {}),
        )


def save_world_model(wm: Any, path: str | Path) -> Path:
    handle = getattr(wm, "_handle", wm)
    _rpc_mod().call("nm_wm_save", handle, str(path))
    return Path(path)


# ------------------------------------------------------------------ chat_store shim (for assistant history)
def _sessions_dir() -> Path:
    d = Path(os.environ.get("NORMET_SESSIONS_DIR") or Path.home() / ".normet" / "assistant_sessions")
    d.mkdir(parents=True, exist_ok=True)
    return d


def _make_chat_store_module() -> types.ModuleType:
    mod = types.ModuleType("normet.agent.chat_store")

    def list_sessions(*, limit: int = 50) -> list[dict[str, Any]]:
        out: list[dict[str, Any]] = []
        for p in sorted(_sessions_dir().glob("*.json"), key=lambda x: x.stat().st_mtime, reverse=True)[:limit]:
            with contextlib.suppress(OSError, ValueError), open(p, encoding="utf-8") as fh:
                rec = json.load(fh)
                if isinstance(rec, dict):
                    out.append(
                        {
                            "id": str(rec.get("id") or p.stem),
                            "title": str(rec.get("title") or ""),
                            "created_at": str(rec.get("created_at") or ""),
                            "updated_at": str(rec.get("updated_at") or ""),
                            "provider": str(rec.get("provider") or ""),
                            "model": str(rec.get("model") or ""),
                            "dataset": str(rec.get("dataset") or ""),
                            "results": str(rec.get("results") or ""),
                            "message_count": len(rec.get("messages") or []),
                            "usage_in": int(rec.get("usage_in") or 0),
                            "usage_out": int(rec.get("usage_out") or 0),
                        }
                    )
        return out

    def save_session(
        *,
        session_id: str | None = None,
        title: str = "",
        provider: str = "",
        model: str = "",
        dataset: str = "",
        results: str = "",
        messages: list[Any] | None = None,
        usage_in: int = 0,
        usage_out: int = 0,
    ) -> dict[str, Any]:
        sid = str(session_id or uuid.uuid4().hex[:12])
        now = _dt.datetime.now(_dt.timezone.utc).isoformat(timespec="seconds")
        path = _sessions_dir() / f"{sid}.json"
        created = now
        if path.is_file():
            with contextlib.suppress(OSError, ValueError), open(path, encoding="utf-8") as fh:
                prev = json.load(fh)
                created = str(prev.get("created_at") or now)
        rec = {
            "id": sid,
            "title": title,
            "created_at": created,
            "updated_at": now,
            "provider": provider,
            "model": model,
            "dataset": dataset,
            "results": results,
            "messages": list(messages or []),
            "usage_in": int(usage_in),
            "usage_out": int(usage_out),
        }
        with open(path, "w", encoding="utf-8") as fh:
            json.dump(rec, fh, indent=2, default=str)
        # Keep 50 newest
        all_files = sorted(_sessions_dir().glob("*.json"), key=lambda x: x.stat().st_mtime, reverse=True)
        for old in all_files[50:]:
            with contextlib.suppress(OSError):
                old.unlink()
        return rec

    def load_session(session_id: str) -> dict[str, Any]:
        path = _sessions_dir() / f"{session_id}.json"
        if not path.is_file():
            raise FileNotFoundError(f"no saved assistant session {session_id!r}")
        with open(path, encoding="utf-8") as fh:
            return dict(json.load(fh))

    def rehydrate_figures(record: dict[str, Any]) -> dict[str, Any]:
        import base64

        rec = dict(record)
        msgs = []
        for m in rec.get("messages") or []:
            mc = dict(m) if isinstance(m, dict) else m
            if isinstance(mc, dict) and isinstance(mc.get("figures"), list):
                figs = []
                for fig in mc["figures"]:
                    fc = dict(fig) if isinstance(fig, dict) else fig
                    if isinstance(fc, dict) and not fc.get("data_url") and fc.get("path") and os.path.isfile(str(fc["path"])):
                        with contextlib.suppress(OSError), open(str(fc["path"]), "rb") as fh:
                            fc["data_url"] = "data:image/png;base64," + base64.b64encode(fh.read()).decode("ascii")
                    figs.append(fc)
                mc["figures"] = figs
            msgs.append(mc)
        rec["messages"] = msgs
        return rec

    def delete_session(session_id: str) -> bool:
        path = _sessions_dir() / f"{session_id}.json"
        if path.is_file():
            path.unlink()
            return True
        return False

    def export_markdown(record: Mapping[str, Any]) -> str:
        lines = [f"# {record.get('title') or 'normet assistant conversation'}", ""]
        if record.get("model"):
            lines.append(f"- Model: `{record.get('provider', '')}:{record.get('model', '')}`")
        if record.get("dataset"):
            lines.append(f"- Dataset: `{record.get('dataset')}`")
        lines.append("")
        for msg in record.get("messages") or []:
            if not isinstance(msg, dict):
                continue
            role = str(msg.get("role") or "assistant").title()
            text = str(msg.get("text") or msg.get("content") or "").strip()
            lines += [f"## {role}", "", text, ""]
        return "\n".join(lines)

    def export_bundle(record: Mapping[str, Any], path: str) -> dict[str, Any]:
        dest = Path(path)
        dest.parent.mkdir(parents=True, exist_ok=True)
        fig_count = 0
        with zipfile.ZipFile(dest, "w", zipfile.ZIP_DEFLATED) as zf:
            zf.writestr("conversation.md", export_markdown(record))
            zf.writestr("metadata.json", json.dumps(dict(record), indent=2, default=str))
            for msg in record.get("messages") or []:
                if not isinstance(msg, dict):
                    continue
                for fig in msg.get("figures") or []:
                    if isinstance(fig, dict) and fig.get("path") and os.path.isfile(str(fig["path"])):
                        fig_count += 1
                        zf.write(str(fig["path"]), f"figures/{fig_count:02d}_{os.path.basename(str(fig['path']))}")
        return {"path": str(dest), "figures": fig_count}

    mod.list_sessions = list_sessions  # type: ignore[attr-defined]
    mod.save_session = save_session  # type: ignore[attr-defined]
    mod.load_session = load_session  # type: ignore[attr-defined]
    mod.rehydrate_figures = rehydrate_figures  # type: ignore[attr-defined]
    mod.delete_session = delete_session  # type: ignore[attr-defined]
    mod.export_markdown = export_markdown  # type: ignore[attr-defined]
    mod.export_bundle = export_bundle  # type: ignore[attr-defined]
    return mod


# ------------------------------------------------------------------ assistant tools & state shims
def _make_tools_module() -> types.ModuleType:
    mod = types.ModuleType("normet.agent.tools")
    mod.FIGURES = {  # type: ignore[attr-defined]
        "normalise": "Normalised vs observed time series",
        "decomposition": "Emission or meteorology decomposition stack",
        "pdp": "Partial dependence curves",
        "scm": "Synthetic control dashboard",
        "polar": "Bivariate polar plot",
        "roses": "Wind and pollution roses",
        "cycles": "Diurnal, weekly, and seasonal cycle profiles",
        "series": "Time series plot",
    }

    class Tools:
        def __init__(self, roots: Sequence[str] | None = None) -> None:
            self.roots = [os.path.abspath(r) for r in (roots or [os.path.expanduser("~")])]

        def inspect_data(self, data: str | None = None, target: str | None = None) -> str:
            if not data:
                return "No dataset path provided."
            df = importlib.import_module("normet_r_gui.nm.io.tables").read_table(str(data))
            return importlib.import_module("normet_r_gui.nm.agent.readings").data_reading(df, target=target)

        def list_examples(self) -> str:
            ex = importlib.import_module("normet_r_gui._examples").EXAMPLES
            return "\n".join(f"- {k}: {v.title} — {v.description}" for k, v in ex.items())

        def read_result(self, path: str, kind: str = "normalised") -> str:
            readings = importlib.import_module("normet_r_gui.nm.agent.readings")
            df = pd.read_csv(path)
            fn = {
                "normalised": readings.normalised_reading,
                "decomposition": readings.decomposition_reading,
                "events": readings.events_reading,
                "cv": readings.cv_reading,
            }.get(kind, readings.data_reading)
            return str(fn(df))

        def trend(self, path: str, column: str = "normalised") -> str:
            df = pd.read_csv(path, index_col=0, parse_dates=True)
            s = pd.to_numeric(df[column], errors="coerce").sort_index()
            return str(_nm_mod().trend(s, name=column))

        def jobs(self) -> str:
            return "Jobs are managed by the native macOS R bridge."

    mod.Tools = Tools  # type: ignore[attr-defined]
    return mod


def _make_assistant_state_module() -> types.ModuleType:
    mod = types.ModuleType("normet.agent.assistant_state")

    def state_line(context: Mapping[str, Any] | None = None) -> str:
        if not context:
            return ""
        parts: list[str] = []
        if tbl := context.get("table"):
            if isinstance(tbl, Mapping):
                parts.append(f"table={tbl.get('name') or tbl.get('path') or ''} ({tbl.get('rows', '?')} rows)")
        if t := context.get("target"):
            parts.append(f"target={t}")
        if b := context.get("backend"):
            parts.append(f"backend={b}")
        if r := context.get("results"):
            parts.append(f"results={r}")
        if j := context.get("active_jobs"):
            n = len(j) if isinstance(j, list) else int(j)
            if n > 0:
                parts.append(f"active_jobs={n} (a job is still running)")
        return " | ".join(parts)

    mod.state_line = state_line  # type: ignore[attr-defined]
    return mod


# ------------------------------------------------------------------ figure rendering helper
def render_figure(df: pd.DataFrame, cfg: Mapping[str, Any], click_shim: Any = None) -> Any:
    """Render a matplotlib Figure for ``print_figure`` and ``r_cli.py figure`` using ``normet_r_gui.nm.viz.plotting``."""
    import matplotlib

    matplotlib.use("Agg", force=True)
    import matplotlib.pyplot as plt

    plotting = importlib.import_module("normet_r_gui.nm.viz.plotting")
    kind = str(cfg.get("kind") or "series")
    title = cfg.get("title") or None

    def _as_fig(obj: Any) -> Any:
        if isinstance(obj, tuple) and obj:
            obj = obj[0]
        if hasattr(obj, "get_figure") and callable(obj.get_figure):
            return obj.get_figure()
        return getattr(obj, "figure", obj)

    if kind == "normalise":
        return _as_fig(plotting.normalise_plot(df, title=title))
    if kind == "decomposition":
        return _as_fig(plotting.decomposition_stack(df, title=title))
    if kind == "pdp":
        return _as_fig(plotting.pdp_grid(df, title=title))
    if kind == "scm":
        cutoff = cfg.get("cutoff")
        if not cutoff:
            raise ValueError("scm figure requires --cutoff")
        return _as_fig(plotting.scm_dashboard({"synthetic": df}, cutoff_date=str(cutoff), title=title))
    if kind == "honest-did":
        return _as_fig(
            plotting.plot_honest_did(
                df,
                method=str(cfg.get("did_method") or "relative_magnitude"),
                ci_level=float(cfg.get("ci_level") or 0.95),
                breakdown_m=cfg.get("breakdown_m"),
                title=title,
            )
        )
    if kind == "polar":
        val_col = str(cfg.get("value_col") or "value")
        wd_col = str(cfg.get("wd_col") or "wd")
        ws_col = str(cfg.get("ws_col") or "ws")
        stat = str(cfg.get("statistic") or "mean")
        return _as_fig(plotting.polar_plot(df, value_col=val_col, wd_col=wd_col, ws_col=ws_col, statistic=stat, title=title))
    if kind == "roses":
        wd_col = str(cfg.get("wd_col") or "wd")
        ws_col = str(cfg.get("ws_col") or "ws")
        val_col = str(cfg.get("value_col") or "")
        fig, axes = plt.subplots(1, 2 if val_col and val_col in df.columns else 1, subplot_kw={"projection": "polar"}, figsize=(8, 4))
        ax_list = list(np.atleast_1d(axes))
        plotting.wind_rose(df, wd_col=wd_col, ws_col=ws_col, ax=ax_list[0])
        if len(ax_list) > 1:
            plotting.pollution_rose(df, wd_col=wd_col, value_col=val_col, ax=ax_list[1])
        if title:
            fig.suptitle(str(title))
        return fig
    if kind == "cycles":
        val_col = str(cfg.get("value_col") or "value")
        return _as_fig(plotting.cycle_profiles(df, columns=[val_col], title=title))
    if kind == "series":
        cols_raw = cfg.get("columns") or cfg.get("value_col")
        cols = [c.strip() for c in str(cols_raw).split(",") if c.strip()] if cols_raw else None
        return _as_fig(plotting.time_series_plot(df, columns=cols, title=title))
    if kind == "scm-event-study":
        causal = importlib.import_module("normet_r_gui.nm.causal")
        band = pd.read_csv(str(cfg["band_path"]), index_col=0, parse_dates=True) if cfg.get("band_path") else None
        fig, ax = plt.subplots(figsize=(7, 4))
        causal.plot_event_study(df, cutoff_date=str(cfg.get("cutoff") or ""), band=band, title=title or "Event study", ax=ax)
        return fig
    if kind in ("scm-placebo", "scm-uncertainty"):
        causal = importlib.import_module("normet_r_gui.nm.causal")
        fig, ax = plt.subplots(figsize=(7, 4))
        causal.plot_effect_with_bands(df, cutoff_date=cfg.get("cutoff"), title=title or kind, ax=ax)
        return fig
    if kind in ("clusters", "receptor-grid", "footprints", "shapley", "world-rollout", "jepa-anomalies", "separability-landscape", "imputation"):
        fig, ax = plt.subplots(figsize=(7, 4))
        num_cols = [c for c in df.columns if pd.api.types.is_numeric_dtype(df[c])][:4]
        for c in num_cols:
            ax.plot(df.index, pd.to_numeric(df[c], errors="coerce"), label=str(c))
        if num_cols:
            ax.legend()
        ax.set_title(str(title or kind))
        return fig
    raise ValueError(f"unsupported figure kind {kind!r}")


# ------------------------------------------------------------------ Chronos / FLAML clear-error stub
def _make_chronos_stub(name: str) -> types.ModuleType:
    mod = types.ModuleType(name)

    def _unsupported(*_args: Any, **_kwargs: Any) -> Any:
        raise ValueError(_R_ENGINE_MSG)

    def __getattr__(attr: str) -> Any:
        if attr in ("DEFAULT_MODEL", "FINETUNE_MODEL"):
            return ""
        return _unsupported

    mod.__getattr__ = __getattr__  # type: ignore[method-assign]
    return mod


# ------------------------------------------------------------------ augmented module wrappers
_MODULE_CACHE: dict[str, Any] = {}


class _AugmentedModule:
    """Proxy delegating to a real module while adding R-compat symbols."""

    def __init__(self, base: Any, extras: dict[str, Any]) -> None:
        self._base = base
        self._extras = extras

    def __getattr__(self, name: str) -> Any:
        if name in self._extras:
            return self._extras[name]
        return getattr(self._base, name)


def import_normet_module(name: str) -> Any:
    """Map any ``normet...`` module path to its ``normet_r_gui`` R-backed counterpart."""
    ensure_r_env()
    if name in _MODULE_CACHE:
        return _MODULE_CACHE[name]

    if not (name == "normet" or name.startswith("normet.")):
        return importlib.import_module(name)

    # Chronos-only modules -> clear R-engine error stub
    if name in ("normet.foundation", "normet.gui._chronos"):
        mod = _make_chronos_stub(name)
        _MODULE_CACHE[name] = mod
        return mod

    # Top-level normet
    if name == "normet":
        nm = _nm_mod()
        spatial = importlib.import_module("normet_r_gui.nm.causal.spatial")
        proxy = _AugmentedModule(
            nm,
            {
                "ale": ale,
                "calibration_curve": calibration_curve,
                "prepare_panel": prepare_panel,
                "jepa_select_donors": jepa_select_donors,
                "donut_hole_sensitivity": spatial.donut_hole_sensitivity,
                "screen_donors": spatial.screen_donors,
                "load_run": load_run,
                "save_run": save_run,
                "screen_aq_data": screen_aq_data,
                "analyze_lag": analyze_lag,
            },
        )
        _MODULE_CACHE[name] = proxy
        return proxy

    # Causal modules
    if name == "normet.causal":
        causal = importlib.import_module("normet_r_gui.nm.causal")
        pre = importlib.import_module("normet_r_gui.nm.causal.prediagnostics")
        inf = importlib.import_module("normet_r_gui.nm.causal.inference")
        run_scm_fn = importlib.import_module("normet_r_gui.nm.causal.run_scm").run_scm
        proxy = _AugmentedModule(
            causal,
            {
                "run_scm": run_scm_fn,
                "honest_did_bounds": pre.honest_did_bounds,
                "conformal_inference": inf.conformal_inference,
                "run_scm_staggered": run_scm_staggered,
            },
        )
        _MODULE_CACHE[name] = proxy
        return proxy

    if name in ("normet.causal.placebo", "normet.causal.batch"):
        res = importlib.import_module("normet_r_gui.nm.causal")
        _MODULE_CACHE[name] = res
        return res

    # World model submodules
    if name == "normet.world_model.latent_wm":
        m = types.ModuleType(name)
        m.SeparableWorldModel = WorldModelAdapter  # type: ignore[attr-defined]
        _MODULE_CACHE[name] = m
        return m

    if name == "normet.world_model.benchmarks":
        m = types.ModuleType(name)
        m.benchmark_world_models = benchmark_world_models  # type: ignore[attr-defined]
        m.benchmark_interaction_sweep = benchmark_interaction_sweep  # type: ignore[attr-defined]
        _MODULE_CACHE[name] = m
        return m

    # IO shims
    if name == "normet.io.curation":
        m = types.ModuleType(name)
        m.parse_exclusions = parse_exclusions  # type: ignore[attr-defined]
        m.excluded_mask = excluded_mask  # type: ignore[attr-defined]
        m.exclusion_lines = exclusion_lines  # type: ignore[attr-defined]
        _MODULE_CACHE[name] = m
        return m

    if name == "normet.io.openmeteo":
        m = types.ModuleType(name)
        m.fetch_openmeteo_timeseries = _r_mod().fetch_openmeteo_timeseries  # type: ignore[attr-defined]
        _MODULE_CACHE[name] = m
        return m

    # Utils shims
    if name == "normet.utils.featureeng":
        m = types.ModuleType(name)
        m.add_met_physics_features = _r_mod().add_met_physics_features  # type: ignore[attr-defined]
        _MODULE_CACHE[name] = m
        return m

    if name == "normet.utils.provenance":
        m = types.ModuleType(name)
        m.load_run = load_run  # type: ignore[attr-defined]
        m.save_run = save_run  # type: ignore[attr-defined]
        m.RunArchive = RunArchive  # type: ignore[attr-defined]
        _MODULE_CACHE[name] = m
        return m

    # Backend / pipeline defaults for methods paragraph
    if name == "normet.backends.lgb_backend":
        m = types.ModuleType(name)
        m._DEFAULT_CONFIG = {"n_trials": 50}  # type: ignore[attr-defined]
        _MODULE_CACHE[name] = m
        return m

    if name == "normet.pipeline.do_all":
        m = types.ModuleType(name)
        m.SingleConfig = types.SimpleNamespace(dml_cutoff_days=90, cv_folds=5)  # type: ignore[attr-defined]
        _MODULE_CACHE[name] = m
        return m

    if name == "normet.app.cli":
        m = types.ModuleType(name)
        m._render_figure = render_figure  # type: ignore[attr-defined]
        _MODULE_CACHE[name] = m
        return m

    # Agent shims
    if name == "normet.agent.chat_store":
        m = _make_chat_store_module()
        _MODULE_CACHE[name] = m
        return m

    if name == "normet.agent.tools":
        m = _make_tools_module()
        _MODULE_CACHE[name] = m
        return m

    if name == "normet.agent.assistant_state":
        m = _make_assistant_state_module()
        _MODULE_CACHE[name] = m
        return m

    # GUI modules (normet.gui.* -> normet_r_gui.*)
    if name.startswith("normet.gui."):
        target = "normet_r_gui." + name[len("normet.gui."):]
        res = importlib.import_module(target)
        _MODULE_CACHE[name] = res
        return res

    # General normet.<subpkg> -> normet_r_gui.nm.<subpkg>
    target = "normet_r_gui.nm." + name[len("normet."):]
    res = importlib.import_module(target)
    _MODULE_CACHE[name] = res
    return res
