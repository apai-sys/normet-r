"""End-to-end tests for the R-backed native macOS JSON-RPC bridge and CLI runner.

Spawns ``normet_bridge.py`` as a real subprocess over stdin/stdout JSON-RPC with
``PYTHONPATH`` pointing strictly at ``gui/`` (no ``normet-py`` on ``sys.path``).
"""

from __future__ import annotations

import json
import os
import subprocess
import sys
import time
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd
import pytest

BRIDGE_DIR = Path(__file__).resolve().parent
REPO_ROOT = BRIDGE_DIR.parent.parent
GUI_DIR = REPO_ROOT / "gui"
BRIDGE_SCRIPT = BRIDGE_DIR / "normet_bridge.py"


class BridgeClient:
    """Line-oriented JSON-RPC client driving ``normet_bridge.py`` over stdin/stdout."""

    def __init__(self, jobs_dir: Path) -> None:
        env = dict(os.environ)
        env["PYTHONPATH"] = str(GUI_DIR)
        env["PATH"] = "/usr/local/bin:/opt/homebrew/bin:" + env.get("PATH", "")
        env["LANG"] = "en_US.UTF-8"
        env["LC_ALL"] = "en_US.UTF-8"
        env["OPENBLAS_NUM_THREADS"] = "1"
        env["OMP_NUM_THREADS"] = "1"
        env["NORMET_NATIVE_JOBS"] = str(jobs_dir)
        env["NORMET_BRIDGE_EVENTS"] = "0"
        self.proc = subprocess.Popen(
            [sys.executable, "-u", str(BRIDGE_SCRIPT)],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            encoding="utf-8",
            bufsize=1,
            env=env,
        )
        self._next_id = 1
        self._pending: dict[int, dict[str, Any]] = {}

    def request(self, method: str, params: dict[str, Any] | None = None, *, timeout: float = 120.0) -> dict[str, Any]:
        req_id = self._next_id
        self._next_id += 1
        payload = {"id": req_id, "method": method, "params": params or {}}
        assert self.proc.stdin is not None and self.proc.stdout is not None
        self.proc.stdin.write(json.dumps(payload) + "\n")
        self.proc.stdin.flush()

        deadline = time.monotonic() + timeout
        while True:
            if req_id in self._pending:
                return self._pending.pop(req_id)
            if time.monotonic() > deadline:
                raise TimeoutError(f"bridge RPC {method!r} timed out after {timeout}s")
            line = self.proc.stdout.readline()
            if not line:
                err = self.proc.stderr.read() if self.proc.stderr else ""
                raise RuntimeError(f"bridge exited unexpectedly (code={self.proc.poll()}):\n{err}")
            msg = json.loads(line)
            if "id" in msg and msg["id"] is not None:
                self._pending[int(msg["id"])] = msg

    def call(self, method: str, params: dict[str, Any] | None = None, *, timeout: float = 120.0) -> Any:
        reply = self.request(method, params, timeout=timeout)
        if not reply.get("ok"):
            raise RuntimeError(f"RPC {method!r} failed: {reply.get('error')}")
        return reply["result"]

    def run_job(self, command: list[str], label: str, *, timeout: float = 180.0) -> dict[str, Any]:
        started = self.call("start", {"command": command, "label": label})
        job_id = started["job"]["id"]
        deadline = time.monotonic() + timeout
        while True:
            st = self.call("job", {"id": job_id})
            if st["state"] in ("done", "failed", "cancelled"):
                return st
            if time.monotonic() > deadline:
                raise TimeoutError(f"job {label} ({job_id}) timed out after {timeout}s; tail:\n{st.get('tail')}")
            time.sleep(0.3)

    def close(self) -> None:
        if self.proc.stdin:
            self.proc.stdin.close()
        try:
            self.proc.wait(timeout=10)
        except subprocess.TimeoutExpired:
            self.proc.kill()


@pytest.fixture(scope="module")
def bridge(tmp_path_factory: pytest.TempPathFactory) -> BridgeClient:
    jobs_dir = tmp_path_factory.mktemp("native_jobs_r")
    client = BridgeClient(jobs_dir)
    yield client
    client.close()


@pytest.fixture(scope="module")
def sample_csvs(bridge: BridgeClient, tmp_path_factory: pytest.TempPathFactory) -> dict[str, str]:
    """Create compact real-data CSVs from bundled MY1 and a synthetic SCM panel for fast E2E runs."""
    work = tmp_path_factory.mktemp("data")
    mat = bridge.call("materialise", {"example": "my1"})
    full_path = mat["path"]
    df = pd.read_csv(full_path)

    # 300 hourly rows (~12.5 days) of real MY1 data for fast ML / world-model / lag / screen runs
    short = df.head(300).copy()
    short_path = work / "my1_short.csv"
    short.to_csv(short_path, index=False)

    # Synthetic weekly SCM panel (6 units, 40 weeks, clear step-down after cutoff)
    rng = np.random.default_rng(42)
    dates = pd.date_range("2020-01-05", periods=40, freq="W-SUN")
    cutoff = "2020-07-05"
    common = 50.0 + 6.0 * np.sin(2.0 * np.pi * np.arange(len(dates)) / 26.0) + rng.normal(0, 1.5, len(dates))
    frames = []
    for i, unit in enumerate(["treated_city", "donor_a", "donor_b", "donor_c", "donor_d", "donor_e"]):
        val = common * (0.85 + 0.08 * i) + rng.normal(0, 1.2, len(dates))
        if unit == "treated_city":
            val = np.where(dates >= pd.Timestamp(cutoff), val * 0.72, val)
        frames.append(pd.DataFrame({"date": dates, "ID": unit, "value": np.maximum(val, 1.0)}))
    scm_path = work / "scm_panel.csv"
    pd.concat(frames, ignore_index=True).to_csv(scm_path, index=False)

    return {"my1_full": full_path, "my1_short": str(short_path), "scm_panel": str(scm_path), "scm_cutoff": cutoff}


# ------------------------------------------------------------------ core RPC tests
def test_ping_and_info_report_r_engine(bridge: BridgeClient) -> None:
    pong = bridge.call("ping")
    assert pong["ok"] is True
    assert pong["version"]

    info = bridge.call("info")
    assert info["backend_engine"] == "R"
    assert info["r_version"] and info["r_version"][0].isdigit()
    assert info["version"] and info["version"] != "(R unavailable)"
    assert "lightgbm" in info["backends"]
    assert "train" in info["commands"]
    assert "world-model" in info["commands"]
    assert "scm" in info["commands"]


def test_examples_load_inspect_series_cycles_stats_wind_curate(
    bridge: BridgeClient, sample_csvs: dict[str, str]
) -> None:
    examples = bridge.call("examples")
    keys = {e["key"] for e in examples}
    assert "my1" in keys

    loaded = bridge.call("load", {"example": "my1"})
    assert loaded["source"] == "example:my1"
    assert loaded["rows"] > 1000
    assert "NO2" in loaded["columns"]

    full_path = sample_csvs["my1_full"]
    short_path = sample_csvs["my1_short"]

    insp = bridge.call("inspect", {"path": full_path, "target": "NO2"})
    assert "NO2" in insp["text"] or "rows" in insp["text"].lower()

    ser = bridge.call("series", {"path": short_path, "columns": ["NO2", "ws"]})
    assert ser["rows"] == 300
    assert "NO2" in ser["columns"]

    cyc = bridge.call("cycles", {"path": short_path, "columns": ["NO2"]})
    assert len(cyc["cycles"]) >= 1

    st = bridge.call("stats", {"path": short_path})
    assert st["rows"] == 300
    assert any(c["name"] == "NO2" and c["numeric"] for c in st["columns"])

    wind = bridge.call("wind", {"path": short_path, "value_col": "NO2"})
    assert wind["has_wind"] is True
    assert wind["speed"] is not None
    assert wind["polar"] is not None

    curated = bridge.call("curate", {"path": short_path, "exclude": ["2020-01-03 .. 2020-01-04"]})
    assert curated["left_out"] > 0
    assert curated["rows"] == 300 - curated["left_out"]
    assert os.path.isfile(curated["path"])


def test_chronos_and_flaml_return_clear_r_engine_errors(bridge: BridgeClient, sample_csvs: dict[str, str]) -> None:
    rep = bridge.request("chronos_pdp", {"path": sample_csvs["my1_short"], "target": "NO2"})
    assert rep["ok"] is False
    assert "R engine" in rep["error"]

    rep2 = bridge.request("embed_sites", {"path": sample_csvs["scm_panel"]})
    assert rep2["ok"] is False
    assert "R engine" in rep2["error"]

    job = bridge.run_job(
        ["train", sample_csvs["my1_short"], "--target", "NO2", "--covariates", "ws,wd,temp", "--backend", "flaml"],
        label="train-flaml",
    )
    assert job["state"] == "failed"
    assert "R engine" in job["tail"]


# ------------------------------------------------------------------ async R CLI job tests
def test_train_normalise_trend_events_pipeline(bridge: BridgeClient, sample_csvs: dict[str, str], tmp_path: Path) -> None:
    short_path = sample_csvs["my1_short"]
    met_covs = "ws,wd,temp,RH,blh,ssrd"
    covs = met_covs + ",date_unix,day_julian,weekday,hour"
    cfg = json.dumps({"n_trials": 2, "cv_folds": 2, "nrounds": 15, "early_stopping_rounds": 5})

    # 1. train (LightGBM, 2 trials)
    train_job = bridge.run_job(
        [
            "train",
            short_path,
            "--target",
            "NO2",
            "--covariates",
            covs,
            "--backend",
            "lightgbm",
            "--model-config",
            cfg,
            "--seed",
            "42",
            "--run-path",
            "model",
            "--out",
            "model_statistics.csv",
        ],
        label="train",
    )
    assert train_job["state"] == "done", train_job["tail"]
    run_joblib = next(f for f in train_job["files"] if f.endswith(".joblib"))
    stats_csv = next(f for f in train_job["files"] if f.endswith("model_statistics.csv"))
    assert os.path.isfile(run_joblib)
    assert os.path.isfile(stats_csv)

    # 2. normalise (fast-track auto)
    norm_job = bridge.run_job(
        [
            "normalise",
            run_joblib,
            "--resample-vars",
            met_covs,
            "--method",
            "auto",
            "--n-samples",
            "20",
            "--seed",
            "42",
            "--out",
            "normalised.csv",
            "--run-path",
            "run",
        ],
        label="normalise",
    )
    assert norm_job["state"] == "done", norm_job["tail"]
    norm_csv = next(f for f in norm_job["files"] if f.endswith("normalised.csv"))
    assert os.path.isfile(norm_csv)
    norm_df = pd.read_csv(norm_csv)
    assert "normalised" in norm_df.columns
    assert len(norm_df) > 0

    # 3. trend RPC on normalised output
    tr = bridge.call("trend", {"path": norm_csv, "column": "normalised", "n_bootstrap": 0})
    assert tr["text"]
    assert "p_value" in tr

    # 4. events job on normalised output
    ev_job = bridge.run_job(
        ["events", norm_csv, "--value-col", "normalised", "--method", "iqr", "--k", "2.0", "--out", "events.csv"],
        label="events",
    )
    assert ev_job["state"] == "done", ev_job["tail"]
    ev_csv = next(f for f in ev_job["files"] if f.endswith("events.csv"))
    assert os.path.isfile(ev_csv)

    # 5. rolling, pdp, diagnose RPCs on the trained & normalised run
    roll = bridge.call("rolling", {"run": run_joblib, "window_days": 5, "step_days": 3, "n_samples": 10, "seed": 42})
    assert os.path.isfile(roll["path"])
    assert roll["series"]["shown"] > 0

    pdp_res = bridge.call("pdp", {"run": run_joblib, "vars": ["ws", "temp"], "grid_points": 8})
    assert os.path.isfile(pdp_res["path"])
    assert len(pdp_res["curves"]) >= 1

    diag = bridge.call("diagnose", {"run": run_joblib, "result": norm_csv, "met_cols": ["ws", "wd", "temp", "RH", "blh"], "no_nonlinear": True, "audit_mediation": False, "audit_eiv": False})
    assert diag["text"]
    assert len(diag["summary"]) >= 2

    # 6. report & figure jobs + print_presets/print_figure RPCs
    norm_run = next(f for f in norm_job["files"] if f.endswith(".joblib"))
    rep_job = bridge.run_job(["report", norm_run, "--title", "MY1 Test", "--lang", "en", "--out", "report.html"], label="report")
    assert rep_job["state"] == "done", rep_job["tail"]
    assert any(f.endswith("report.html") for f in rep_job["files"])

    fig_job = bridge.run_job(["figure", norm_csv, "--kind", "normalise", "--preset", "elsevier", "--format", "png", "--out", "figure.png"], label="figure")
    assert fig_job["state"] == "done", fig_job["tail"]
    assert any(f.endswith("figure.png") for f in fig_job["files"])

    presets = bridge.call("print_presets")
    assert any(p["key"] == "elsevier" for p in presets["presets"])
    pfig = bridge.call("print_figure", {"input": norm_csv, "kind": "normalise", "preset": "elsevier"})
    assert pfig["data_url"].startswith("data:image/png;base64,")

    # 7. script export RPC
    script_out = tmp_path / "session.sh"
    sc = bridge.call("script", {"path": str(script_out)})
    assert sc["commands"] >= 4
    assert script_out.is_file()


def test_decompose_job_and_components(bridge: BridgeClient, sample_csvs: dict[str, str]) -> None:
    cfg = json.dumps({"n_trials": 1, "cv_folds": 2, "nrounds": 12})
    dec_job = bridge.run_job(
        [
            "decompose",
            sample_csvs["my1_short"],
            "--target",
            "NO2",
            "--covariates",
            "ws,wd,temp,RH,blh",
            "--backend",
            "lightgbm",
            "--model-config",
            cfg,
            "--method",
            "emission",
            "--n-samples",
            "15",
            "--seed",
            "42",
            "--out",
            "decomposition.csv",
        ],
        label="decompose",
    )
    assert dec_job["state"] == "done", dec_job["tail"]
    dec_csv = next(f for f in dec_job["files"] if f.endswith("decomposition.csv"))
    comp = bridge.call("components", {"path": dec_csv})
    assert comp["kind"] == "emission"
    assert comp["rows"] > 0


def test_world_model_job(bridge: BridgeClient, sample_csvs: dict[str, str]) -> None:
    wm_job = bridge.run_job(
        [
            "world-model",
            sample_csvs["my1_short"],
            "--target",
            "NO2",
            "--met",
            "ws,wd,temp,RH,blh",
            "--met-head",
            "gam",
            "--model-backend",
            "separable",
            "--n-samples",
            "20",
            "--seed",
            "42",
            "--model-out",
            "world_model.json.gz",
            "--out",
            "world_model.csv",
            "--summary",
            "world_model_summary.json",
        ],
        label="world-model",
    )
    assert wm_job["state"] == "done", wm_job["tail"]
    wm_csv = next(f for f in wm_job["files"] if f.endswith("world_model.csv"))
    wm_gz = next(f for f in wm_job["files"] if f.endswith("world_model.json.gz"))
    assert os.path.isfile(wm_csv)
    assert os.path.isfile(wm_gz)
    rd = bridge.call("readings", {"path": wm_csv, "kind": "world_model"})
    assert "NO2" in rd["text"]


def test_scm_job(bridge: BridgeClient, sample_csvs: dict[str, str]) -> None:
    scm_job = bridge.run_job(
        [
            "scm",
            sample_csvs["scm_panel"],
            "--treated",
            "treated_city",
            "--cutoff",
            sample_csvs["scm_cutoff"],
            "--backend",
            "ascm",
            "--date-col",
            "date",
            "--unit-col",
            "ID",
            "--outcome-col",
            "value",
            "--out",
            "scm.csv",
        ],
        label="scm",
    )
    assert scm_job["state"] == "done", scm_job["tail"]
    scm_csv = next(f for f in scm_job["files"] if f.endswith("scm.csv"))
    df = pd.read_csv(scm_csv)
    assert {"observed", "synthetic", "effect"} <= set(df.columns)

    pt = bridge.call("scm_pre_trend", {"path": scm_csv, "cutoff": sample_csvs["scm_cutoff"]})
    assert pt["n_pre"] > 0
    assert pt["verdict"]

    conf = bridge.call("scm_conformal", {"path": scm_csv, "cutoff": sample_csvs["scm_cutoff"], "n_perm": 100})
    assert "att" in conf and "p_value" in conf


def test_met_features_screen_aq_lag_benchmark_jobs(bridge: BridgeClient, sample_csvs: dict[str, str]) -> None:
    short_path = sample_csvs["my1_short"]

    # met-features
    mf_job = bridge.run_job(["met-features", short_path, "--out", "met_features.csv"], label="met-features")
    assert mf_job["state"] == "done", mf_job["tail"]
    mf_csv = next(f for f in mf_job["files"] if f.endswith("met_features.csv"))
    assert pd.read_csv(mf_csv).shape[1] > pd.read_csv(short_path).shape[1]

    # screen-aq
    sq_job = bridge.run_job(["screen-aq", short_path, "--target", "NO2", "--out", "screen"], label="screen")
    assert sq_job["state"] == "done", sq_job["tail"]
    screen_dir = Path(sq_job["folder"]) / "screen"
    assert (screen_dir / "cleaned.csv").is_file()
    assert (screen_dir / "summary.json").is_file()

    # lag
    lag_job = bridge.run_job(["lag", short_path, "--target", "NO2", "--max-lag", "12", "--out", "lag"], label="lag")
    assert lag_job["state"] == "done", lag_job["tail"]
    lag_dir = Path(lag_job["folder"]) / "lag"
    assert (lag_dir / "acf.csv").is_file()
    assert (lag_dir / "pacf.csv").is_file()
    assert (lag_dir / "summary.json").is_file()

    # benchmark
    bm_job = bridge.run_job(
        ["benchmark", "--family", "F1_additive", "--n-days", "30", "--seed", "42", "--out", "benchmark"],
        label="benchmark",
    )
    assert bm_job["state"] == "done", bm_job["tail"]
    bm_csv = Path(bm_job["folder"]) / "benchmark" / "benchmark.csv"
    assert bm_csv.is_file()
    assert len(pd.read_csv(bm_csv)) > 100
