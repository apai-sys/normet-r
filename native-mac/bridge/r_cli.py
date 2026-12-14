#!/usr/bin/env python3
"""R-backed CLI runner for the native macOS normet app.

Invoked by ``normet_bridge.py``'s ``Jobs.submit()`` so every asynchronous job runs
100% on the ``normet`` R package via ``normet_r_gui.nm`` -> ``rpc.R`` -> ``Rscript``,
with zero dependency on ``normet-py``.
"""

from __future__ import annotations

import argparse
import contextlib
import json
import os
import sys
from pathlib import Path
from typing import Any

# Ensure sibling _r_compat and gui/ are importable
_THIS_DIR = Path(__file__).resolve().parent
if str(_THIS_DIR) not in sys.path:
    sys.path.insert(0, str(_THIS_DIR))

import _r_compat as compat  # noqa: E402

compat.ensure_r_env()

import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402
import normet_r_gui.nm as nm  # noqa: E402
from normet_r_gui import _rpc  # noqa: E402
from normet_r_gui.nm.io.tables import read_table  # noqa: E402


_UNSUPPORTED_BACKENDS = {"flaml", "chronos", "chronos2"}
_CHRONOS_COMMANDS = {"deweather", "finetune", "impute", "backtest", "icn-decompose"}


def _check_backend(backend: str) -> str:
    b = str(backend or "lightgbm").strip().lower()
    if b in _UNSUPPORTED_BACKENDS:
        raise ValueError(
            f"Backend {backend!r} is not available in the R engine. "
            "The R engine supports LightGBM, H2O, and World Model (not Chronos/FLAML)."
        )
    return b


def _csv_list(val: str | None) -> list[str]:
    if not val:
        return []
    return [p.strip() for p in str(val).split(",") if p.strip()]


def _parse_json(raw: str | None, name: str = "JSON") -> Any:
    if not raw or not str(raw).strip():
        return None
    try:
        return json.loads(raw)
    except json.JSONDecodeError as exc:
        raise ValueError(f"{name} is not valid JSON: {exc}") from exc


def _parse_groups(raw: str | None) -> dict[str, list[str]] | None:
    if not raw or not str(raw).strip():
        return None
    txt = str(raw).strip()
    if txt.startswith("{"):
        parsed = _parse_json(txt, "groups")
        if isinstance(parsed, dict):
            return {str(k): [str(x) for x in v] for k, v in parsed.items()}
    groups: dict[str, list[str]] = {}
    for line in txt.replace(";", "\n").splitlines():
        line = line.strip()
        if not line or line.startswith("#"):
            continue
        sep = ":" if ":" in line else ("=" if "=" in line else None)
        if sep is None:
            continue
        k, rhs = line.split(sep, 1)
        cols = _csv_list(rhs)
        if k.strip() and cols:
            groups[k.strip()] = cols
    return groups or None


def _parse_bounds(raw: str | None) -> dict[str, list[float]] | None:
    if not raw or not str(raw).strip():
        return None
    txt = str(raw).strip()
    if txt.startswith("{"):
        parsed = _parse_json(txt, "bounds")
        if isinstance(parsed, dict):
            return {str(k): [float(v[0]), float(v[1])] for k, v in parsed.items()}
    out: dict[str, list[float]] = {}
    for line in txt.replace(";", "\n").splitlines():
        line = line.strip()
        if not line or line.startswith("#"):
            continue
        sep = ":" if ":" in line else ("=" if "=" in line else None)
        if sep is None:
            continue
        k, rhs = line.split(sep, 1)
        parts = [p.strip() for p in rhs.replace("..", ",").split(",") if p.strip()]
        if k.strip() and len(parts) >= 2:
            out[k.strip()] = [float(parts[0]), float(parts[1])]
    return out or None


def _write_dated_csv(df: pd.DataFrame, out_path: str | Path) -> Path:
    dest = Path(out_path)
    dest.parent.mkdir(parents=True, exist_ok=True)
    if isinstance(df.index, pd.DatetimeIndex) or df.index.name == "date":
        frame = df.copy()
        frame.index.name = frame.index.name or "date"
        frame.to_csv(dest, index=True)
    else:
        df.to_csv(dest, index=False)
    return dest


def _write_json(path: str | Path, payload: Any) -> Path:
    dest = Path(path)
    dest.parent.mkdir(parents=True, exist_ok=True)
    with open(dest, "w", encoding="utf-8") as fh:
        json.dump(payload, fh, indent=2, default=str)
        fh.write("\n")
    return dest


def _extract_df_from_result(obj: Any) -> pd.DataFrame:
    if isinstance(obj, pd.DataFrame):
        return obj
    if isinstance(obj, dict):
        for k in ("df", "normalised", "result", "synthetic", "data", "table"):
            if isinstance(obj.get(k), pd.DataFrame):
                return obj[k]
    for attr in ("df", "normalised", "result", "synthetic", "species", "table"):
        val = getattr(obj, attr, None)
        if isinstance(val, pd.DataFrame):
            return val
    raise ValueError(f"cannot extract DataFrame from result of type {type(obj).__name__}")


def _load_config_defaults(config_path: str | None) -> dict[str, Any]:
    if not config_path or not os.path.isfile(config_path):
        return {}
    with open(config_path, encoding="utf-8") as fh:
        text = fh.read()
    if config_path.endswith(".json"):
        data = json.loads(text)
        return data if isinstance(data, dict) else {}
    with contextlib.suppress(ImportError):
        import yaml

        data = yaml.safe_load(text)
        return data if isinstance(data, dict) else {}
    return {}


# ------------------------------------------------------------------ subcommand handlers
def cmd_train(args: argparse.Namespace) -> int:
    backend = _check_backend(args.backend)
    df = read_table(args.path)
    covariates = _csv_list(args.covariates)
    model_config = _parse_json(args.model_config, "model-config")
    df_prep, model = nm.build_model(
        df,
        target=args.target,
        backend=backend,
        covariates=covariates,
        split_method=args.split_method,
        train_fraction=args.train_fraction,
        model_config=model_config,
        seed=args.seed,
        n_cores=args.n_cores,
        verbose=True,
    )
    stats = nm.modStats(df_prep, model)
    stats.to_csv(args.out, index=False)
    compat.save_run(
        args.run_path,
        kind="train",
        df_prep=df_prep,
        model=model,
        metadata={
            "config": {
                "target": args.target,
                "covariates": covariates,
                "backend": backend,
                "split_method": args.split_method,
                "train_fraction": args.train_fraction,
                "seed": args.seed,
                "model_config": model_config,
            },
            "features": list(getattr(model, "feature_names", []) or covariates),
        },
    )
    print(f"[train] saved model run to {args.run_path}.joblib and statistics to {args.out}")
    return 0


def cmd_normalise(args: argparse.Namespace) -> int:
    run = compat.load_run(args.run_path_in)
    if run.model is None or run.df_prep is None:
        raise ValueError("the run archive holds no trained model and prepared table")
    resample_vars = _csv_list(args.resample_vars) or None
    resample_df = read_table(args.resample_data) if args.resample_data else None
    extra_meta: dict[str, Any] = {}
    if resample_df is not None:
        extra_meta["resample_rows"] = int(len(resample_df))
        extra_meta["resample_rows_dropped"] = 0

    if args.auto:
        kw: dict[str, Any] = {
            "resample_vars": resample_vars,
            "resample_df": resample_df,
            "convergence_metric": args.convergence_metric,
            "batch_size": int(args.batch_size),
            "max_samples": int(args.max_samples),
            "seed": int(args.seed),
            "verbose": True,
            "return_history": bool(args.history_out),
            "method": args.method if args.method != "auto" else "mc",
            "n_strata": int(args.n_strata),
        }
        if args.convergence_tol is not None:
            kw["convergence_tol"] = float(args.convergence_tol)
        if args.stability_streak is not None:
            kw["stability_streak"] = int(args.stability_streak)
        out = _rpc.call("nm_normalise_auto", run.df_prep, run.model, **kw)
        if isinstance(out, dict):
            res_df = nm._r._dated(out.get("result") if isinstance(out.get("result"), pd.DataFrame) else _extract_df_from_result(out))
            hist = out.get("history")
            if args.history_out and isinstance(hist, pd.DataFrame):
                hist.to_csv(args.history_out, index=False)
        else:
            res_df = nm._r._dated(_extract_df_from_result(out))
    else:
        res_df = nm.normalise(
            run.df_prep,
            run.model,
            variables_resample=resample_vars,
            resample_df=resample_df,
            n_samples=int(args.n_samples),
            method=str(args.method),
            n_strata=int(args.n_strata),
            seed=int(args.seed),
            n_cores=args.n_cores,
            verbose=True,
        )

    _write_dated_csv(res_df, args.out)
    if args.run_path:
        meta = dict(run.metadata or {})
        meta["extra"] = {**(meta.get("extra") or {}), **extra_meta}
        compat.save_run(
            args.run_path,
            kind="normalise",
            result=res_df,
            df_prep=run.df_prep,
            model=run.model,
            metadata=meta,
        )
    print(f"[normalise] wrote {len(res_df)} rows to {args.out}")
    return 0


def cmd_do_all(args: argparse.Namespace) -> int:
    backend = _check_backend(args.backend)
    df = read_table(args.path)
    covariates = _csv_list(args.covariates)
    resample_vars = _csv_list(args.resample_vars) or None
    resample_df = read_table(args.resample_data) if args.resample_data else None
    model_config = _parse_json(args.model_config, "model-config")
    df_prep = None
    model = None

    if args.normalise_method == "dml":
        dml_res = nm.dml_normalise(
            df,
            target=args.target,
            covariates=covariates,
            variables_resample=resample_vars,
            backend=backend,
            model_config=model_config,
            cutoff_days=float(args.dml_cutoff_days),
            n_harmonics=int(args.dml_n_harmonics),
            n_samples=int(args.n_samples),
            method=str(args.method),
            n_strata=int(args.n_strata),
            control_variates=bool(args.control_variates),
            block_mode=str(args.block_mode),
            block_hours=int(args.block_hours) if args.block_hours is not None else None,
            resample_df=resample_df,
            seed=int(args.seed),
            n_cores=args.n_cores,
            verbose=True,
        )
        res_df = _extract_df_from_result(dml_res)
        df_prep = getattr(dml_res, "df_prep", None)
        model = getattr(dml_res, "model", None)
    elif args.cross_fit:
        kw: dict[str, Any] = {
            "target": args.target,
            "covariates": covariates,
            "variables_resample": resample_vars,
            "backend": backend,
            "model_config": model_config,
            "n_splits": int(args.cv_folds),
            "n_samples": int(args.n_samples),
            "method": str(args.method),
            "n_strata": int(args.n_strata),
            "resample_df": resample_df,
            "seed": int(args.seed),
            "n_cores": args.n_cores,
            "verbose": True,
        }
        out = _rpc.call("nm_crossfit_normalise", df, **kw)
        res_df = nm._r._dated(_extract_df_from_result(out))
    else:
        df_prep, model = nm.build_model(
            df,
            target=args.target,
            backend=backend,
            covariates=covariates,
            split_method=args.split_method,
            train_fraction=args.train_fraction,
            model_config=model_config,
            seed=args.seed,
            n_cores=args.n_cores,
            verbose=True,
        )
        res_df = nm.normalise(
            df_prep,
            model,
            variables_resample=resample_vars,
            resample_df=resample_df,
            n_samples=int(args.n_samples),
            method=str(args.method),
            n_strata=int(args.n_strata),
            seed=int(args.seed),
            n_cores=args.n_cores,
            verbose=True,
        )

    _write_dated_csv(res_df, args.out)
    if args.run_path:
        extra_meta = {"resample_rows": int(len(resample_df)), "resample_rows_dropped": 0} if resample_df is not None else {}
        compat.save_run(
            args.run_path,
            kind="do_all",
            result=res_df,
            df_prep=df_prep if df_prep is not None else df,
            model=model,
            metadata={
                "config": {
                    "target": args.target,
                    "covariates": covariates,
                    "backend": backend,
                    "normalise_method": args.normalise_method,
                    "cross_fit": bool(args.cross_fit),
                    "seed": args.seed,
                },
                "extra": extra_meta,
            },
        )
    print(f"[do-all] wrote {len(res_df)} rows to {args.out}")
    return 0


def cmd_decompose(args: argparse.Namespace) -> int:
    backend = _check_backend(args.backend)
    df = read_table(args.path)
    covariates = _csv_list(args.covariates)
    model_config = _parse_json(args.model_config, "model-config")
    df_prep, model = nm.build_model(
        df,
        target=args.target,
        backend=backend,
        covariates=covariates,
        split_method=args.split_method,
        train_fraction=args.train_fraction,
        model_config=model_config,
        seed=args.seed,
        n_cores=args.n_cores,
        verbose=True,
    )
    groups = _parse_groups(args.groups)
    dec = nm.decompose(
        df_prep,
        model,
        method=args.method,
        covariates=covariates,
        n_samples=int(args.n_samples),
        seed=int(args.seed),
        groups=groups,
        attribution=args.attribution if args.attribution and args.attribution != "auto" else None,
        n_permutations=args.n_permutations,
        verbose=True,
    )
    _write_dated_csv(dec, args.out)
    if args.interactions:
        inter = nm.shapley_interactions(
            df_prep,
            model,
            covariates=covariates,
            n_samples=int(args.n_samples),
            seed=int(args.seed),
            groups=groups,
            verbose=True,
        )
        inter_out = args.interactions_out or "interactions.csv"
        if isinstance(inter.summary, pd.DataFrame) and not inter.summary.empty:
            inter.summary.to_csv(inter_out, index=False)
        elif isinstance(inter.pairwise, pd.DataFrame):
            inter.pairwise.to_csv(inter_out, index=False)
    print(f"[decompose] wrote {len(dec)} rows to {args.out}")
    return 0


def cmd_rolling(args: argparse.Namespace) -> int:
    run = compat.load_run(args.run_path)
    if run.model is None or run.df_prep is None:
        raise ValueError("rolling requires a trained run archive")
    frame = nm.rolling(
        run.df_prep,
        run.model,
        window_days=int(args.window_days),
        rolling_every=int(args.step_days),
        n_samples=int(args.n_samples),
        include_summary=True,
        seed=int(args.seed),
        n_cores=args.n_cores,
    )
    _write_dated_csv(frame, args.out)
    print(f"[rolling] wrote {len(frame)} rows to {args.out}")
    return 0


def cmd_pdp(args: argparse.Namespace) -> int:
    run = compat.load_run(args.run_path)
    if run.model is None or run.df_prep is None:
        raise ValueError("pdp requires a trained run archive")
    var_list = _csv_list(args.vars) or None
    frame = nm.pdp(run.df_prep, run.model, var_list=var_list, grid_points=int(args.grid_points), n_cores=1)
    frame.to_csv(args.out, index=False)
    print(f"[pdp] wrote {len(frame)} rows to {args.out}")
    return 0


def cmd_ale(args: argparse.Namespace) -> int:
    run = compat.load_run(args.run_path)
    if run.model is None or run.df_prep is None:
        raise ValueError("ale requires a trained run archive")
    var_list = _csv_list(args.vars) or None
    frame = compat.ale(run.df_prep, run.model, var_list=var_list, n_bins=int(args.bins), n_cores=1)
    frame.to_csv(args.out, index=False)
    print(f"[ale] wrote {len(frame)} rows to {args.out}")
    return 0


def cmd_uncertainty(args: argparse.Namespace) -> int:
    backend = _check_backend(args.backend)
    run = compat.load_run(args.run_path)
    if run.df_prep is None:
        raise ValueError("uncertainty requires a run archive with a prepared table")
    covariates = _csv_list(args.covariates) or list((run.metadata.get("config") or {}).get("covariates") or [])
    if not covariates:
        raise ValueError("pass --covariates or use a run archive that recorded covariates")
    res = nm.decompose_uncertainty(
        run.df_prep,
        args.target or "value",
        backend=backend,
        covariates=covariates,
        n_models=int(args.n_models),
        n_samples=int(args.n_samples),
        seed=int(args.seed),
        n_cores=int(args.n_cores or 1),
    )
    summary = res.summary() if hasattr(res, "summary") else res
    if isinstance(summary, pd.DataFrame):
        summary.to_csv(args.out, index=False)
    else:
        Path(args.out).write_text(str(summary), encoding="utf-8")
    print(f"[uncertainty] wrote {args.out}")
    return 0


def cmd_cv(args: argparse.Namespace) -> int:
    backend = _check_backend(args.backend)
    df = read_table(args.path)
    covariates = _csv_list(args.covariates)
    model_config = _parse_json(args.model_config, "model-config")
    scores = nm.cv_score(
        df,
        target=args.target,
        covariates=covariates,
        backend=backend,
        n_splits=int(args.n_splits),
        gap=int(args.gap),
        model_config=model_config,
        seed=int(args.seed),
        n_cores=args.n_cores,
        verbose=True,
    )
    scores.to_csv(args.out, index=False)
    print(f"[cv] wrote {len(scores)} folds to {args.out}")
    return 0


def cmd_trend(args: argparse.Namespace) -> int:
    df = pd.read_csv(args.path, index_col=0, parse_dates=True)
    col = args.column
    s = nm.long_term_series(df).sort_index() if col == "long-term" and col not in df.columns else pd.to_numeric(df[col], errors="coerce").sort_index()
    if args.aggregate == "monthly":
        s = s.resample("ME").mean().dropna()
    kw: dict[str, Any] = {"n_bootstrap": int(args.n_bootstrap), "seed": int(args.seed)}
    if args.seasonal_period is not None:
        kw["seasonal_period"] = "auto" if str(args.seasonal_period).lower() == "auto" else int(args.seasonal_period)
    if args.block_length is not None:
        kw["block_length"] = int(args.block_length)
    if args.bootstrap_scheme:
        kw["bootstrap_scheme"] = args.bootstrap_scheme
    if args.estimator:
        kw["replicate_estimator"] = args.estimator
    res = nm.trend(s, name=col, **kw)
    payload = {
        "text": str(res),
        "slope_per_year": res.slope.slope_per_year,
        "p_value": res.test.p,
        "autocorrelated": bool(res.ar_autocorrelated),
        "boot_ci_low": res.boot_ci_low,
        "boot_ci_high": res.boot_ci_high,
    }
    _write_json(args.out, payload)
    print(str(res))
    return 0


def cmd_trend_breaks(args: argparse.Namespace) -> int:
    df = pd.read_csv(args.path, index_col=0, parse_dates=True)
    col = args.column
    s = nm.long_term_series(df).sort_index() if col == "long-term" and col not in df.columns else pd.to_numeric(df[col], errors="coerce").sort_index()
    res = nm.detect_trend_breaks(
        s,
        name=col,
        max_segments=int(args.max_segments),
        n_bootstrap=int(args.n_bootstrap),
        alpha=float(args.alpha),
        seed=int(args.seed),
    )
    payload = {
        "n_segments": int(res.n_segments),
        "p_value": res.p_value,
        "significant": bool(res.significant),
        "best_break": None if res.best_break is None else str(res.best_break),
        "segments": [
            {
                "start": str(st),
                "end": str(en),
                "n": int(seg.n),
                "slope": float(seg.slope),
                "slope_per_year": seg.slope_per_year,
                "ci_low": float(seg.ci_low),
                "ci_high": float(seg.ci_high),
            }
            for st, en, seg in zip(res.starts, res.ends, res.segments, strict=True)
        ],
    }
    _write_json(args.out, payload)
    print(f"[trend-breaks] {res.n_segments} segment(s), p={res.p_value}")
    return 0


def cmd_events(args: argparse.Namespace) -> int:
    method = str(args.method or "iqr").lower()
    if method == "chronos":
        raise ValueError(compat._R_ENGINE_MSG)
    df = read_table(args.path)
    date_col = args.date_col
    if date_col and date_col in df.columns:
        df = df.assign(**{date_col: pd.to_datetime(df[date_col], errors="coerce")}).dropna(subset=[date_col]).set_index(date_col).sort_index()
    elif "date" in df.columns:
        df = df.assign(date=pd.to_datetime(df["date"], errors="coerce")).dropna(subset=["date"]).set_index("date").sort_index()

    if method == "jepa":
        from normet_r_gui.nm.world_model import LatentJEPA, detect_jepa_events

        met_cols = _csv_list(args.covariates)
        jepa = LatentJEPA(seed=int(args.seed)).fit(df, target_cols=args.value_col, met_cols=met_cols)
        scores = jepa.anomaly_scores(df)
        events = detect_jepa_events(df, target_cols=args.value_col, met_cols=met_cols, threshold=float(args.k), min_length=int(args.min_length), jepa=jepa)
        events.to_csv(args.out, index=False)
        scores_path = Path(args.out).with_name(Path(args.out).stem + "_scores.csv")
        pd.DataFrame({"date": scores.index, "score": scores.to_numpy(dtype=float), "threshold": float(args.k)}).to_csv(scores_path, index=False)
        print(f"[events] wrote {len(events)} JEPA events to {args.out}")
        return 0

    events = nm.detect_events(
        df,
        value_col=args.value_col,
        method=method,
        k=float(args.k),
        min_length=int(args.min_length),
        direction=str(args.direction),
        seed=int(args.seed),
    )
    events.to_csv(args.out, index=False)
    print(f"[events] wrote {len(events)} events to {args.out}")
    return 0


def cmd_world_model(args: argparse.Namespace) -> int:
    from normet_r_gui.nm.world_model import WorldModelConfig, fit_world_model

    df = read_table(args.path)
    targets = _csv_list(args.target)
    met_cols = _csv_list(args.met)
    if not targets or not met_cols:
        raise ValueError("world-model requires --target and --met")
    bg: Any = None
    if args.background and str(args.background).lower() != "none":
        try:
            bg = float(args.background)
        except ValueError:
            bg = str(args.background)
    cfg = WorldModelConfig(
        backend=str(args.model_backend or "separable"),
        met_head=str(args.met_head or "gam"),
        met_interactions=bool(args.met_interactions),
        background=bg,
        seed=int(args.seed),
    )
    wm = fit_world_model(df, targets, met_cols, config=cfg)
    res = wm.normalise(
        df,
        n_samples=int(args.n_samples),
        paired=not bool(args.unpaired),
        method=str(args.method or "auto"),
        seed=int(args.seed),
    )
    out_df = res.df.copy()
    if len(targets) == 1 and "observed" in out_df.columns and f"{targets[0]}_observed" not in out_df.columns:
        sp = targets[0]
        rename_map = {c: f"{sp}_{c}" for c in out_df.columns if c in ("observed", "normalised", "factual") or str(c).startswith("q")}
        out_df = out_df.rename(columns=rename_map)
    _write_dated_csv(out_df, args.out)
    if args.model_out and cfg.backend == "separable" and cfg.met_head != "tree":
        compat.save_world_model(wm, args.model_out)
    if args.summary:
        _write_json(
            args.summary,
            {
                "species": list(res.species),
                "separability_gain": res.separability_gain,
                "latent_audit": res.latent_audit,
                "raw_audit": res.raw_audit,
                "metadata": res.metadata,
            },
        )
    print(f"[world-model] wrote {len(res.df)} rows to {args.out}")
    return 0


def cmd_world_rollout(args: argparse.Namespace) -> int:
    df = read_table(args.path)
    wm = compat.WorldModelAdapter.load(args.model)
    scenario = read_table(args.scenario) if args.scenario else None
    met_shifts = None
    if args.met_shifts:
        met_shifts = {}
        for entry in _csv_list(args.met_shifts):
            k, rhs = entry.split("=", 1)
            rhs = rhs.strip()
            met_shifts[k.strip()] = (rhs[0], float(rhs[1:])) if rhs[:1] in {"*", "+"} else float(rhs)
    species_scale = None
    if args.species_scale:
        species_scale = {k.strip(): float(v.strip()) for entry in _csv_list(args.species_scale) for k, v in [entry.split("=", 1)]}
    rollout = wm.counterfactual_rollout(
        df,
        start=args.start,
        end=args.end,
        weather_scenario=scenario,
        met_shifts=met_shifts,
        disturbance_scale=float(args.disturbance_scale),
        species_scale=species_scale,
        ar_carryover=not bool(args.no_ar_carryover),
        n_boot=int(args.n_boot),
        block_hours=int(args.block_hours),
        seed=args.seed,
    )
    wide = rollout.actual.rename(columns=lambda c: f"{c}_actual")
    for sp in rollout.species:
        wide[f"{sp}_counterfactual"] = rollout.counterfactual[sp]
        wide[f"{sp}_difference"] = rollout.difference[sp]
        if rollout.counterfactual_p10 is not None and rollout.counterfactual_p90 is not None:
            wide[f"{sp}_p10"] = rollout.counterfactual_p10[sp]
            wide[f"{sp}_p90"] = rollout.counterfactual_p90[sp]
    _write_dated_csv(wide, args.out)
    if args.summary:
        _write_json(
            args.summary,
            {
                "species": rollout.species,
                "start": str(rollout.start),
                "end": str(rollout.end),
                "summary_metrics": rollout.summary_metrics,
                "separability_certificate": rollout.separability_certificate,
            },
        )
    print(f"[world-rollout] wrote {len(wide)} steps to {args.out}")
    return 0


def cmd_multisite_wm(args: argparse.Namespace) -> int:
    from normet_r_gui.nm.world_model import MultisiteWorldModel, WorldModelConfig

    df = read_table(args.path)
    met_cols = _csv_list(args.met)
    model = MultisiteWorldModel(n_regional_factors=int(args.factors), config=WorldModelConfig(seed=int(args.seed)))
    model.fit(df, date_col=args.date_col, unit_col=args.unit_col, outcome_col=args.value_col, met_cols=met_cols, n_samples=int(args.n_samples))
    dec = model.decompose()
    _write_dated_csv(dec.regional_component, args.out)
    print(f"[multisite-wm] wrote regional component to {args.out}")
    return 0


def cmd_scm(args: argparse.Namespace) -> int:
    import normet_r_gui.nm.causal as causal

    backend = str(args.backend or "scm").lower()
    if backend == "chronos":
        raise ValueError(compat._R_ENGINE_MSG)
    df = read_table(args.path)
    donors = _csv_list(args.donors) or None
    kw: dict[str, Any] = {
        "date_col": args.date_col,
        "unit_col": args.unit_col,
        "outcome_col": args.outcome_col,
        "treated_unit": args.treated,
        "cutoff_date": args.cutoff,
        "donors": donors,
    }
    if backend == "deweathered":
        res = causal.deweathered_scm(
            df,
            covariates=_csv_list(args.covariates),
            resample_vars=_csv_list(args.resample_vars) or None,
            deweather_method=str(args.deweather_method or "dml"),
            **kw,
        )
    elif backend == "transport":
        res = causal.transport_adjusted_scm(
            df,
            covariates=_csv_list(args.covariates) or None,
            spillover_exposure=args.spillover_exposure,
            **kw,
        )
    elif backend == "jepa":
        from normet_r_gui.nm.world_model import jepa_scm

        res = jepa_scm(df, met_cols=_csv_list(args.covariates), **kw)
    elif backend == "bayes":
        res = causal.bayesian_scm(df, draws=int(args.draws), **kw)
    elif backend == "mlscm":
        ml_backend = _check_backend(args.ml_backend or "lightgbm")
        res = causal.mlscm(df, backend=ml_backend, model_config=_parse_json(args.model_config, "model-config"), **kw)
    else:
        from normet_r_gui.nm.causal.run_scm import run_scm

        res = run_scm(df, backend=backend, **kw)
    syn = _extract_df_from_result(res)
    _write_dated_csv(syn, args.out)
    print(f"[scm] wrote {len(syn)} rows to {args.out}")
    return 0


def cmd_scm_all(args: argparse.Namespace) -> int:
    import normet_r_gui.nm.causal as causal

    df = read_table(args.path)
    out = causal.scm_all(
        df,
        date_col=args.date_col,
        unit_col=args.unit_col,
        outcome_col=args.outcome_col,
        donors=_csv_list(args.donors) or None,
        cutoff_date=args.cutoff,
        scm_backend=args.backend,
    )
    out.to_csv(args.out, index=False)
    print(f"[scm-all] wrote {len(out)} rows to {args.out}")
    return 0


def cmd_placebo(args: argparse.Namespace) -> int:
    import normet_r_gui.nm.causal as causal

    df = read_table(args.path)
    kw: dict[str, Any] = {
        "date_col": args.date_col,
        "unit_col": args.unit_col,
        "outcome_col": args.outcome_col,
        "treated_unit": args.treated,
        "cutoff_date": args.cutoff,
        "donors": _csv_list(args.donors) or None,
        "scm_backend": args.backend,
    }
    if args.kind == "time":
        res = causal.placebo_in_time(df, min_pre_period=int(args.min_pre_period), placebo_every=int(args.placebo_every), **kw)
        out = res["treated"]
    else:
        res = causal.placebo_in_space(df, **kw)
        out = res["treated"].join(res["ref_band"][["mean", "p10", "p90", "p2_5", "p97_5"]], how="left")
    _write_dated_csv(out, args.out)
    print(f"[placebo-{args.kind}] wrote {len(out)} rows to {args.out}")
    return 0


def cmd_scm_bands(args: argparse.Namespace) -> int:
    import normet_r_gui.nm.causal as causal

    df = read_table(args.path)
    out = causal.uncertainty_bands(
        df,
        date_col=args.date_col,
        unit_col=args.unit_col,
        outcome_col=args.outcome_col,
        treated_unit=args.treated,
        cutoff_date=args.cutoff,
        donors=_csv_list(args.donors) or None,
        method=args.method,
        B=int(args.B),
        scm_backend=args.backend,
    )
    treated = out["treated"].copy()
    if out.get("low") is not None and out.get("high") is not None:
        treated["low"] = np.asarray(out["low"], dtype=float)
        treated["high"] = np.asarray(out["high"], dtype=float)
    _write_dated_csv(treated, args.out)
    print(f"[scm-bands] wrote {len(treated)} rows to {args.out}")
    return 0


def cmd_scm_conformal(args: argparse.Namespace) -> int:
    import normet_r_gui.nm.causal as causal

    frame = read_table(args.path)
    if args.date_col in frame.columns:
        frame = frame.assign(**{args.date_col: pd.to_datetime(frame[args.date_col], errors="coerce")}).set_index(args.date_col)
    out = causal.conformal_effect_interval({"synthetic": frame}, args.cutoff, n_perm=int(args.n_perm))
    _write_json(args.out, out)
    print(f"[scm-conformal] ATT={out.get('att')}, p={out.get('p_value')}")
    return 0


def cmd_scm_staggered(args: argparse.Namespace) -> int:
    df = read_table(args.path)
    treated = _csv_list(args.treated)
    cutoffs_raw = _csv_list(args.cutoffs)
    cutoffs: Any = dict(e.split("=", 1) for e in cutoffs_raw) if all("=" in e for e in cutoffs_raw) else cutoffs_raw
    summary = compat.run_scm_staggered(
        df,
        treated_units=treated,
        cutoff_dates=cutoffs,
        date_col=args.date_col,
        unit_col=args.unit_col,
        outcome_col=args.outcome_col,
        donors=_csv_list(args.donors) or None,
        scm_backend=args.backend,
    )
    summary.to_csv(args.out, index=False)
    print(f"[scm-staggered] wrote {len(summary)} rows to {args.out}")
    return 0


def cmd_scm_diagnostics(args: argparse.Namespace) -> int:
    import normet_r_gui.nm.causal as causal

    frame = read_table(args.path)
    if args.date_col in frame.columns:
        frame = frame.assign(**{args.date_col: pd.to_datetime(frame[args.date_col], errors="coerce")}).set_index(args.date_col)
    diag = causal.scm_diagnostics({"synthetic": frame}, args.cutoff)
    _write_json(args.out, diag)
    print(f"[scm-diagnostics] wrote {args.out}")
    return 0


def cmd_normalise_ox(args: argparse.Namespace) -> int:
    backend = _check_backend(args.backend)
    df = read_table(args.path)
    no_col = None if not args.no_col or str(args.no_col).lower() == "none" else args.no_col
    res = nm.normalise_ox_invariant(
        df,
        o3_col=args.o3_col,
        no2_col=args.no2_col,
        no_col=no_col,
        covariates=_csv_list(args.covariates) or None,
        variables_resample=_csv_list(args.resample_vars) or None,
        unit=args.unit,
        method=args.method,
        backend=backend,
        cutoff_days=float(args.cutoff_days),
        n_splits=int(args.n_splits),
        n_samples=int(args.n_samples),
        seed=int(args.seed),
        verbose=True,
    )
    _write_dated_csv(res.species, args.out)
    print(f"[normalise-ox] wrote {len(res.species)} rows to {args.out}")
    return 0


def cmd_normalise_regime(args: argparse.Namespace) -> int:
    backend = _check_backend(args.backend)
    df = read_table(args.path)
    res = nm.normalise_regime_conditioned(
        df,
        args.target,
        _csv_list(args.precursors),
        covariates=_csv_list(args.covariates) or None,
        variables_resample=_csv_list(args.resample_vars) or None,
        method=args.method,
        backend=backend,
        cutoff_days=float(args.cutoff_days),
        n_splits=int(args.n_splits),
        n_samples=int(args.n_samples),
        seed=int(args.seed),
        verbose=True,
    )
    _write_dated_csv(res.normalised, args.out)
    if args.precursors_out and isinstance(res.precursors, pd.DataFrame):
        _write_dated_csv(res.precursors, args.precursors_out)
    print(f"[normalise-regime] wrote {len(res.normalised)} rows to {args.out}")
    return 0


def cmd_normalise_path(args: argparse.Namespace) -> int:
    backend = _check_backend(args.backend)
    df = read_table(args.path)
    res = nm.normalise_path_conditional(
        df,
        target=args.target,
        dispersion_vars=_csv_list(args.dispersion_vars),
        thermal_vars=_csv_list(args.thermal_vars),
        backend=backend,
        model_config=_parse_json(args.model_config, "model-config"),
        n_samples=int(args.n_samples),
        conditional_k=int(args.conditional_k) if args.conditional_k else None,
        log_transform=bool(args.log_transform),
        decouple_direct_thermal=bool(args.decouple_direct_thermal),
        heating_base_c=float(args.heating_base) if args.heating_base is not None else None,
        seed=int(args.seed),
        verbose=True,
    )
    _write_dated_csv(res.df, args.out)
    if args.summary_out:
        Path(args.summary_out).write_text(res.summary(), encoding="utf-8")
    print(f"[normalise-path] wrote {len(res.df)} rows to {args.out}")
    return 0


def cmd_normalise_tracer(args: argparse.Namespace) -> int:
    df = read_table(args.path)
    res = nm.normalise_tracer_ratio(
        df,
        target=args.target,
        tracer_col=args.tracer,
        target_bg=args.target_bg,
        tracer_bg=args.tracer_bg,
        dispersion_vars=_csv_list(args.dispersion_vars) or None,
    )
    _write_dated_csv(res.df, args.out)
    print(f"[normalise-tracer] wrote {len(res.df)} rows to {args.out}")
    return 0


def cmd_simex(args: argparse.Namespace) -> int:
    df = read_table(args.path)
    noise_sd = _parse_json(args.noise_sd, "noise-sd")
    res = nm.simex_deweather(
        df,
        target=args.target,
        covariates=_csv_list(args.covariates),
        noise_sd=noise_sd,
        noise_mode=args.noise_mode,
        extrapolant=args.extrapolant,
        n_sim=int(args.n_sim),
        method=args.method,
        error_autocorr=float(args.error_autocorr or 0.0),
        seed=int(args.seed),
    )
    _write_dated_csv(res.df, args.out)
    if args.curve_out and isinstance(getattr(res, "curve", None), pd.DataFrame):
        res.curve.to_csv(args.curve_out, index=False)
    if args.summary_out:
        data = {k: v for k, v in vars(res).items() if not k.startswith("_") and not isinstance(v, pd.DataFrame)}
        data["summary"] = res.summary()
        _write_json(args.summary_out, data)
    print(f"[simex] wrote {len(res.df)} rows to {args.out}")
    return 0


def cmd_met_features(args: argparse.Namespace) -> int:
    df = read_table(args.path)
    enriched = nm.add_met_physics_features(
        df,
        include_memory=bool(args.include_memory),
        include_stability=bool(args.include_stability),
        residence_tau_hours=float(args.residence_tau_hours),
        group_col=args.group_col,
        temp_unit=args.temp_unit,
    )
    enriched.to_csv(args.out, index=False)
    print(f"[met-features] wrote {len(enriched)} rows ({len(enriched.columns)} cols) to {args.out}")
    return 0


def cmd_screen_aq(args: argparse.Namespace) -> int:
    df = read_table(args.path)
    out_dir = Path(args.out)
    out_dir.mkdir(parents=True, exist_ok=True)
    res = compat.screen_aq_data(
        df,
        target=args.target,
        date_col=args.date_col,
        min_value=float(args.min_value),
        max_value=float(args.max_value) if args.max_value is not None else None,
        negative_action=args.negative_action,
        flatline_window=0 if args.no_flatline else int(args.flatline_window),
        bounds=_parse_bounds(args.bounds),
        iqr_multiplier=float(args.iqr_multiplier) if args.iqr_multiplier is not None else None,
        group_col=args.group_col,
        return_flags=True,
    )
    res["cleaned"].to_csv(out_dir / "cleaned.csv", index=False)
    if not res["flags"].empty:
        res["flags"].to_csv(out_dir / "flags.csv", index=False)
    _write_json(out_dir / "summary.json", res["summary"])
    print(f"[screen-aq] wrote cleaned.csv and summary.json under {out_dir}")
    return 0


def cmd_lag(args: argparse.Namespace) -> int:
    df = read_table(args.path)
    out_dir = Path(args.out)
    out_dir.mkdir(parents=True, exist_ok=True)
    res = compat.analyze_lag(
        df,
        target=args.target,
        driver=args.driver,
        max_lag=int(args.max_lag),
        date_col=args.date_col,
        prewhiten=not bool(args.no_prewhiten),
        max_ar=int(args.max_ar),
        alpha=float(args.alpha),
        freq=args.freq,
    )
    res["acf"].to_csv(out_dir / "acf.csv", index=False)
    res["pacf"].to_csv(out_dir / "pacf.csv", index=False)
    if res["ccf"] is not None:
        res["ccf"].to_csv(out_dir / "ccf.csv", index=False)
    _write_json(out_dir / "summary.json", res["summary"])
    print(f"[lag] wrote acf/pacf/summary under {out_dir}")
    return 0


def cmd_benchmark(args: argparse.Namespace) -> int:
    from normet_r_gui.nm.eval.benchmarks import evaluate_benchmark, make_synthetic_benchmark

    out_dir = Path(args.out)
    out_dir.mkdir(parents=True, exist_ok=True)
    bm = make_synthetic_benchmark(
        family=args.family,
        n_days=int(args.n_days),
        freq=args.freq,
        seed=int(args.seed),
        start_date=args.start_date,
        event_start_day=args.event_start_day,
        event_duration_days=args.event_duration_days,
        event_reduction_pct=float(args.event_reduction_pct),
        trend_pct_per_year=float(args.trend_pct_per_year),
        noise_sd=float(args.noise_sd),
        interaction_lambda=float(args.interaction_lambda),
        floor_clip_quantile=float(args.floor_clip_quantile),
    )
    _write_dated_csv(bm.df, out_dir / "benchmark.csv")
    if args.evaluate:
        res_df = pd.read_csv(args.evaluate, index_col=0, parse_dates=True)
        scores = evaluate_benchmark(bm, res_df, col=args.col, shuffle_control=bool(args.shuffle_control), seed=int(args.seed))
        _write_json(out_dir / "scores.json", scores)
        print(f"[benchmark] wrote scores.json under {out_dir}")
    else:
        print(f"[benchmark] wrote benchmark.csv ({len(bm.df)} rows) under {out_dir}")
    return 0


def cmd_audit_mediation(args: argparse.Namespace) -> int:
    df = read_table(args.path)
    res = nm.audit_thermal_mediation(
        df,
        target=args.target,
        temp_col=args.temp_col,
        dispersion_vars=_csv_list(args.dispersion_vars) or None,
        heating_base_c=args.heating_base_c,
        log_transform=bool(args.log_transform),
    )
    data = {k: v for k, v in vars(res).items() if not k.startswith("_") and not isinstance(v, pd.DataFrame)}
    data["summary"] = res.summary()
    _write_json(args.out, data)
    print(res.summary())
    return 0


def cmd_audit_eiv(args: argparse.Namespace) -> int:
    df_norm = pd.read_csv(args.result, index_col=0, parse_dates=True)
    df_met = read_table(args.met_path) if args.met_path else None
    res = nm.audit_diurnal_eiv(
        df_norm,
        df_met,
        normalised_col=args.normalised_col,
        observed_col=args.observed_col,
        blh_col=args.blh_col,
        ws_col=args.ws_col,
        temp_col=args.temp_col,
    )
    data = {k: v for k, v in vars(res).items() if not k.startswith("_") and not isinstance(v, pd.DataFrame)}
    data["summary"] = res.summary()
    _write_json(args.out, data)
    print(res.summary())
    return 0


def cmd_calibrate_met(args: argparse.Namespace) -> int:
    df = read_table(args.path)
    ref_df = read_table(args.reference_path) if args.reference_path else None
    res = nm.calibrate_met_errors(
        df,
        met_col=args.met_col,
        reference_col=args.reference_col,
        reference_df=ref_df,
        conditioning_cols=_csv_list(args.conditioning_cols) or None,
        log_positive=not bool(args.no_log_positive),
        replace=bool(args.replace),
    )
    res.df.to_csv(args.out, index=False)
    print(res.summary())
    return 0


def cmd_fuse_blh(args: argparse.Namespace) -> int:
    df = read_table(args.path)
    res = nm.fuse_latent_blh(
        df,
        blh_col=args.blh_col,
        ws_col=args.ws_col,
        temp_col=args.temp_col,
        kalman_tau_hours=float(args.kalman_tau_hours),
        replace=bool(args.replace),
    )
    res.df.to_csv(args.out, index=False)
    print(res.summary())
    return 0


def cmd_cluster_trajectories(args: argparse.Namespace) -> int:
    from glob import glob

    out_dir = Path(args.out)
    out_dir.mkdir(parents=True, exist_ok=True)
    tdumps = sorted(glob(args.tdumps))
    if not tdumps:
        raise ValueError(f"no tdump files matched {args.tdumps!r}")
    endpoints = nm.read_trajectory_endpoints(tdumps, min_hours=args.min_hours)
    series = read_table(args.series) if args.series else None
    res = nm.cluster_trajectories(
        endpoints,
        n_clusters=args.n_clusters,
        max_clusters=int(args.max_clusters),
        n_points=args.n_points,
        z_scale=float(args.z_scale),
        metric=args.metric,
        series=series,
        value_col=args.value_col,
        date_col=args.date_col,
        tolerance=args.tolerance,
    )
    res.summary.to_csv(out_dir / "cluster_summary.csv", index=False)
    res.centroids.to_csv(out_dir / "cluster_centroids.csv", index=False)
    res.labels.to_csv(out_dir / "cluster_labels.csv", index=False)
    if res.tsv is not None:
        res.tsv.to_csv(out_dir / "cluster_tsv.csv", index=False)
    print(f"[cluster-trajectories] wrote clusters under {out_dir}")
    return 0


def cmd_invert_footprints(args: argparse.Namespace) -> int:
    out_dir = Path(args.out)
    out_dir.mkdir(parents=True, exist_ok=True)
    fp_by_site: dict[str, pd.DataFrame] = {}
    for spec in args.footprint:
        if "=" in spec:
            site, path = spec.split("=", 1)
        else:
            site, path = Path(spec).stem, spec
        fp_by_site[site.strip()] = read_table(path.strip())
    series_df = read_table(args.series)
    series_by_site: dict[str, pd.DataFrame] = {}
    if args.unit_col and args.unit_col in series_df.columns:
        for site, grp in series_df.groupby(args.unit_col):
            if str(site) in fp_by_site:
                series_by_site[str(site)] = grp
    else:
        for site in fp_by_site:
            series_by_site[site] = series_df
    res = nm.invert_multisite_footprints(
        fp_by_site,
        series_by_site,
        value_col=args.value_col,
        region_cols=_csv_list(args.region_cols) or None,
        spatial_alpha=float(args.spatial_alpha),
        spatial_scale_km=float(args.spatial_scale_km),
        n_bootstrap=int(args.n_bootstrap),
        seed=int(args.seed),
    )
    res.regions.to_csv(out_dir / "regions.csv", index=False)
    res.site_metrics.to_csv(out_dir / "site_metrics.csv", index=False)
    _write_dated_csv(res.contributions, out_dir / "contributions.csv")
    _write_json(
        out_dir / "summary.json",
        {
            "intercepts": res.intercepts,
            "n_sites": len(fp_by_site),
            "n_regions": int(len(res.regions)),
            "alpha": getattr(res, "alpha", None),
            "r2": getattr(res, "r2", None),
            "rmse": getattr(res, "rmse", None),
        },
    )
    print(f"[invert-footprints] wrote summary under {out_dir}")
    return 0


def cmd_report(args: argparse.Namespace) -> int:
    run = compat.load_run(args.run_path)
    r_run = nm.make_run(
        result=run.result,
        kind=run.kind,
        config=run.metadata.get("config") if isinstance(run.metadata, dict) else None,
        df_prep=run.df_prep,
        model=run.model,
    )
    out_path = Path(args.out)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    if out_path.suffix.lower() in (".md", ".markdown"):
        _rpc.call("nm_report_to_markdown", r_run, out_path=str(out_path), title=args.title)
    else:
        kw: dict[str, Any] = {"out_path": str(out_path), "title": args.title, "lang": args.lang}
        if args.extra_image:
            kw["extra_images"] = [str(p) for p in args.extra_image]
        _rpc.call("nm_generate_html", r_run, **kw)
    print(f"[report] wrote {out_path}")
    return 0


def cmd_figure(args: argparse.Namespace) -> int:
    import matplotlib

    matplotlib.use("Agg", force=True)
    import matplotlib.pyplot as plt
    from normet_r_gui.nm.viz import figstyle

    df = read_table(args.input)
    if "date" in df.columns:
        df = df.assign(date=pd.to_datetime(df["date"], errors="coerce")).set_index("date")
    preset = figstyle.PRESETS[str(args.preset or "elsevier").lower()]
    cfg = {
        "input": args.input,
        "kind": args.kind,
        "title": args.title,
        "value_col": args.value_col,
        "wd_col": args.wd_col,
        "ws_col": args.ws_col,
        "statistic": args.statistic,
        "cutoff": args.cutoff,
        "did_method": args.method,
        "ci_level": args.ci_level,
        "breakdown_m": args.breakdown_m,
        "band_path": args.band,
    }
    fig = compat.render_figure(df, cfg)
    try:
        figstyle.colorbar_side(fig, args.colorbar_loc)
        figstyle.to_print(
            fig,
            preset,
            width=args.width_mm,
            height=args.height_mm,
            labels=args.panel_letters,
            label_bold=not bool(args.panel_plain) if args.panel_letters else None,
            start=args.panel_start or "a",
            formulas=not bool(args.no_formulas),
            title=bool(args.title),
        )
        figstyle.restyle(
            fig,
            legend_loc=args.legend_loc,
            legend_columns=args.legend_columns,
            legend_size=args.legend_size,
            legend_frame=True if args.legend_frame else (False if args.no_legend_frame else None),
            line_width=args.line_width,
            marker_size=args.marker_size,
            tick_size=args.tick_size,
            tick_rotation=args.tick_rotation,
        )
        if args.colorbar_width_mm and args.colorbar_height_mm:
            figstyle.colorbar_size(fig, args.colorbar_width_mm, args.colorbar_height_mm)
        findings = figstyle.preflight(fig, preset)
        out_path = Path(args.out)
        out_path.parent.mkdir(parents=True, exist_ok=True)
        fmt = args.format or out_path.suffix.lstrip(".").lower() or "pdf"
        figstyle.save_for_print(fig, out_path, preset, fmt=fmt, dpi=int(args.dpi or preset.dpi))
        for f in findings:
            status = "OK" if f.ok else "WARN"
            print(f"[figure] {status} {f.about}: {f.said}")
        print(f"[figure] saved {out_path}")
    finally:
        plt.close(fig)
    return 0


def cmd_unsupported_chronos(args: argparse.Namespace) -> int:
    print(f"Error: {compat._R_ENGINE_MSG}", file=sys.stderr)
    return 2


# ------------------------------------------------------------------ parser construction
#: Every subcommand's handler. The parser is generated from the catalogue
#: (gui/catalog/analyses.json, gen_catalog.py --write); this dict says what each
#: command runs.
_HANDLERS: dict[str, Any] = {
    "train": cmd_train,
    "normalise": cmd_normalise,
    "do-all": cmd_do_all,
    "decompose": cmd_decompose,
    "rolling": cmd_rolling,
    "pdp": cmd_pdp,
    "ale": cmd_ale,
    "uncertainty": cmd_uncertainty,
    "cv": cmd_cv,
    "trend": cmd_trend,
    "trend-breaks": cmd_trend_breaks,
    "events": cmd_events,
    "world-model": cmd_world_model,
    "world-rollout": cmd_world_rollout,
    "multisite-wm": cmd_multisite_wm,
    "scm": cmd_scm,
    "scm-all": cmd_scm_all,
    "placebo-space": cmd_placebo,
    "placebo-time": cmd_placebo,
    "scm-bands": cmd_scm_bands,
    "scm-conformal": cmd_scm_conformal,
    "scm-staggered": cmd_scm_staggered,
    "scm-diagnostics": cmd_scm_diagnostics,
    "normalise-ox": cmd_normalise_ox,
    "normalise-regime": cmd_normalise_regime,
    "normalise-path": cmd_normalise_path,
    "normalise-tracer": cmd_normalise_tracer,
    "simex-deweather": cmd_simex,
    "simex": cmd_simex,
    "met-features": cmd_met_features,
    "screen-aq": cmd_screen_aq,
    "lag": cmd_lag,
    "benchmark": cmd_benchmark,
    "audit-mediation": cmd_audit_mediation,
    "audit-eiv": cmd_audit_eiv,
    "calibrate-met": cmd_calibrate_met,
    "fuse-blh": cmd_fuse_blh,
    "cluster-trajectories": cmd_cluster_trajectories,
    "invert-footprints": cmd_invert_footprints,
    "report": cmd_report,
    "figure": cmd_figure,
    "backtest": cmd_unsupported_chronos,
    "deweather": cmd_unsupported_chronos,
    "finetune": cmd_unsupported_chronos,
    "icn-decompose": cmd_unsupported_chronos,
    "impute": cmd_unsupported_chronos,
}


def build_parser() -> argparse.ArgumentParser:
    """The CLI, generated from gui/catalog/analyses.json (gen_catalog.py --write)."""
    from _catalog_generated import build_parser as _build

    return _build(_HANDLERS)


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args, _unknown = parser.parse_known_args(argv)
    try:
        return int(args.func(args))
    except Exception as exc:  # noqa: BLE001
        print(f"Error: {type(exc).__name__}: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
