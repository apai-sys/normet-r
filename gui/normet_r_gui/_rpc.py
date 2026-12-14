"""One call into the normet R package: ``Rscript rpc.R <request.json>``.

The window's analyses are normet's R functions, called one at a time in an R process
of their own. :func:`call` writes the function's name and arguments as a JSON request
in the session's folder, runs ``rpc.R`` on it, and reads its value back:

- a pandas DataFrame crosses as a CSV with each column's type (number, whole number,
  logical, text, time, date, factor and its levels), and comes back as it went;
- a model, or any R object JSON cannot hold, stays an R object: saved as ``.rds`` in
  the folder and handed back as an :class:`RObject`, which is passed again as it is;
- lists, dicts, numbers, text and ``None`` cross as JSON.

R's log lines (normet logs to stderr) are passed on to the window's log as they are
written, an R error is raised here as :class:`RError` in R's words, and
:func:`cancel` stops the call in progress.
"""

from __future__ import annotations

import contextlib
import datetime as _dt
import functools
import itertools
import json
import logging
import os
import re
import shutil
import subprocess
import sys
import tempfile
import threading
from collections.abc import Callable
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd

log = logging.getLogger("normet.R")  # into the window's log, as normet's own lines are


def _rpc_r_path() -> Path:
    """rpc.R in an install, a source tree, or a PyInstaller app."""
    candidates = [Path(__file__).resolve().parent / "rpc.R"]
    if getattr(sys, "frozen", False):
        candidates.append(Path(getattr(sys, "_MEIPASS", "")) / "normet_r_gui" / "rpc.R")
    return next((c for c in candidates if c.is_file()), candidates[0])


RPC_R = _rpc_r_path()


class RError(RuntimeError):
    """An R function failed: its message, as R gave it."""


class RNotFound(RError):
    """No Rscript to run."""


def find_rscript() -> str | None:
    """Rscript on the PATH, the one the window was pointed at, or in R's usual places."""
    chosen = saved_rscript()
    if chosen and Path(chosen).is_file():
        return chosen
    found = shutil.which("Rscript")
    if found:
        return found
    for candidate in (
        "/usr/local/bin/Rscript",
        "/opt/homebrew/bin/Rscript",
        "/Library/Frameworks/R.framework/Resources/bin/Rscript",
        *sorted(Path("C:/Program Files/R").glob("R-*/bin/Rscript.exe"), reverse=True),
    ):
        if Path(candidate).is_file():
            return str(candidate)
    return None


def _qsettings():
    from PySide6.QtCore import QSettings

    return QSettings("apai-sys", "normet-r-gui")


def saved_rscript() -> str | None:
    """The Rscript the window was pointed at (R → Locate Rscript…), if any."""
    try:
        value = _qsettings().value("rscript")
    except Exception:  # noqa: BLE001 - no Qt: no saved choice
        return None
    return str(value) if value else None


def save_rscript(path: str) -> None:
    _qsettings().setValue("rscript", path)


@dataclass
class RObject:
    """An R object kept in the session's folder (a model, a fitted result): its ``.rds``
    file, its R class, and for a model its backend and features."""

    path: str
    info: dict[str, Any] = field(default_factory=dict)

    @property
    def r_class(self) -> list[str]:
        return list(self.info.get("class") or [])

    @property
    def backend(self) -> str | None:
        return self.info.get("backend")

    @property
    def feature_names(self) -> list[str]:
        return list(self.info.get("features") or [])

    def __repr__(self) -> str:
        cls = "/".join(self.r_class) or "R object"
        return f"<R {cls} {os.path.basename(self.path)}>"

    # Pickled (a saved session, the autosave) with its files: the session's folder is
    # gone once the window closes, so the object takes its .rds or model folder along,
    # zipped, and is unpacked into the folder of the window that reads it back.
    def __getstate__(self) -> dict[str, Any]:
        import io
        import zipfile

        src = Path(self.path)
        buf = io.BytesIO()
        with zipfile.ZipFile(buf, "w", zipfile.ZIP_DEFLATED) as zf:
            files = sorted(p for p in src.rglob("*") if p.is_file()) if src.is_dir() else [src]
            for f in files:
                zf.write(f, f.relative_to(src.parent))
        return {"name": src.name, "files": buf.getvalue(), "info": dict(self.info)}

    def __setstate__(self, state: dict[str, Any]) -> None:
        import io
        import zipfile

        dest = Path(tempfile.mkdtemp(prefix="restored_", dir=session_dir()))
        with zipfile.ZipFile(io.BytesIO(state["files"])) as zf:
            zf.extractall(dest)
        self.path = str(dest / state["name"])
        self.info = state["info"]


# -- the session's folder ----------------------------------------------------------------

_state: dict[str, Any] = {
    "dir": None,
    "rscript": None,
    "proc": None,
    "procs": set(),
    "busy": False,
    "worker": None,
    "caps": None,
    "cancelled": set(),
}
_lock = threading.Lock()
_caps_lock = threading.Lock()
_ids = itertools.count(1)


def session_dir() -> Path:
    """Where the calls' requests, tables and R objects are kept: one folder per window."""
    if _state["dir"] is None:
        _state["dir"] = Path(tempfile.mkdtemp(prefix="normet_r_gui_"))
    return Path(_state["dir"])


def set_rscript(path: str | None) -> None:
    _state["rscript"] = path
    _state["caps"] = None


def rscript() -> str | None:
    if _state["rscript"] is None:
        _state["rscript"] = find_rscript()
    return _state["rscript"]


def _mode() -> str:
    """``NORMET_RPC_MODE``: auto (warm R for small calls), worker (warm for all),
    isolated (a fresh Rscript per call, as before the worker)."""
    value = os.environ.get("NORMET_RPC_MODE", "auto").strip().lower()
    return value if value in {"auto", "worker", "isolated"} else "auto"


def _use_worker(fn: str) -> bool:
    mode = _mode()
    if mode == "isolated":
        return False
    if mode == "worker":
        return True
    return fn not in _ISOLATED


#: Calls that train, resample, bootstrap or run a C++ backend keep a process of
#: their own: a crash cannot take the window's warm R down, and a stop kills it whole.
_ISOLATED = frozenset({
    "nm_build_model", "nm_normalise", "nm_normalise_ext", "nm_dml_normalise",
    "nm_normalise_ox_invariant", "nm_normalise_regime_conditioned",
    "nm_normalise_path_conditional", "nm_normalise_tracer_ratio", "nm_simex_deweather",
    "nm_decompose", "nm_rolling", "nm_pdp", "nm_shapley_interactions",
    "nm_decompose_uncertainty", "nm_cv_score", "nm_run_scm", "nm_run_scm_staggered",
    "nm_placebo_in_space", "nm_placebo_in_time", "nm_do_all", "nm_do_all_unc",
    "nm_do_all_multisite", "nm_trend_breaks", "nm_detect_events", "nm_uncertainty_bands",
    "nm_fit_world_model", "nm_fit_latent_jepa", "nm_fit_multisite_world_model",
    "nm_world_model_rollout", "nm_world_model_normalise", "nm_build_trajectory_features",
    "nm_run_back_trajectories", "nm_build_footprint_matrix", "nm_invert_source_footprints",
    "nm_invert_multisite_footprints", "nm_cluster_trajectories", "nm_generate_html_report",
    "nm_audit_thermal_mediation", "nm_audit_diurnal_eiv", "nm_calibrate_met_errors",
    "nm_fuse_latent_blh", ".gui_run_script", ".gui_run_code", ".gui_shutdown_h2o",
    ".gui_run_back_trajectories", ".gui_build_trajectory_features",
    ".gui_build_footprint_matrix",
})


@functools.lru_cache(maxsize=1)
def _pyarrow() -> bool:
    try:
        import pyarrow  # noqa: F401
    except Exception:  # noqa: BLE001 - an optional dependency
        return False
    return True


def caps() -> dict[str, Any]:
    """What this R offers (arrow), asked once; an empty answer when R cannot say."""
    cached = _state["caps"]
    if cached is not None:
        return cached
    with _caps_lock:
        if _state["caps"] is None:
            try:
                _state["caps"] = dict(call(".gui_caps") or {})
            except Exception:  # noqa: BLE001 - no R yet: tables cross as CSV
                _state["caps"] = {}
        return _state["caps"]


def _worker() -> _Worker:
    with _lock:
        if _state["worker"] is None:
            _state["worker"] = _Worker()
        return _state["worker"]


def cleanup() -> None:
    """The worker stopped and the session's folder removed (the window closing)."""
    with _lock:
        worker, _state["worker"] = _state["worker"], None
        procs = [p for p in _state["procs"] if p.poll() is None]
        _state["cancelled"].update(procs)
        _state["caps"] = None
    for proc in procs:
        _kill_tree(proc)
    if worker is not None:
        worker.stop()
    with _lock:
        _state["procs"].clear()
        _state["cancelled"].clear()
        _state["proc"] = None
        _state["busy"] = False
    if _state["dir"] is not None:
        shutil.rmtree(_state["dir"], ignore_errors=True)
        _state["dir"] = None


# -- values ------------------------------------------------------------------------------


def _write_df(df: pd.DataFrame, folder: Path, n: int) -> dict[str, Any]:
    out = df.copy()
    if not isinstance(out.index, pd.RangeIndex) and out.index.name is not None:
        out = out.reset_index()
    out.columns = [str(c) for c in out.columns]
    types: dict[str, str] = {}
    levels: dict[str, list[str]] = {}
    for col in out.columns:
        s = out[col]
        if isinstance(s.dtype, pd.CategoricalDtype):
            types[col] = "factor"
            levels[col] = [str(v) for v in s.cat.categories]
        elif pd.api.types.is_datetime64_any_dtype(s):
            types[col] = "datetime"
        elif pd.api.types.is_bool_dtype(s):
            types[col] = "logical"
        elif pd.api.types.is_integer_dtype(s):
            types[col] = "integer"
        elif pd.api.types.is_numeric_dtype(s):
            types[col] = "double"
        else:
            types[col] = "character"
    spec = {"types": types, "levels": levels}
    if _pyarrow() and caps().get("arrow"):
        # Feather keeps the columns' own types and is much faster on big tables.
        path = folder / f"in_{n}_{next(_ids)}.feather"
        try:
            out.to_feather(path)
            return {"__df__": str(path), "format": "feather", **spec}
        except Exception:  # noqa: BLE001 - an object column arrow cannot write: CSV
            pass
    csv = out.copy()
    for col in csv.columns:
        s = csv[col]
        if isinstance(s.dtype, pd.CategoricalDtype):
            csv[col] = s.astype(str).where(s.notna(), None)
        elif pd.api.types.is_datetime64_any_dtype(s):
            if getattr(s.dt, "tz", None) is not None:
                s = s.dt.tz_convert("UTC").dt.tz_localize(None)
            csv[col] = s.dt.strftime("%Y-%m-%dT%H:%M:%S.%f").where(s.notna(), None)
        elif pd.api.types.is_bool_dtype(s):
            csv[col] = s.map({True: "TRUE", False: "FALSE"})
    path = folder / f"in_{n}_{next(_ids)}.csv"
    csv.to_csv(path, index=False, na_rep="NA", encoding="utf-8")
    return {"__df__": str(path), "format": "csv", **spec}


def _encode(value: Any, folder: Path, n: int) -> Any:
    if value is None:
        return None
    if isinstance(value, RObject):
        if value.info.get("kind") == "model":
            return {"__model__": value.path, "backend": value.backend}
        return {"__rds__": value.path}
    if isinstance(value, pd.DataFrame):
        return _write_df(value, folder, n)
    if isinstance(value, pd.Series):
        return _encode(value.tolist(), folder, n)
    if isinstance(value, (pd.Timestamp, _dt.datetime)):
        ts = pd.Timestamp(value)
        if ts.tzinfo is not None:
            ts = ts.tz_convert("UTC").tz_localize(None)
        return {"__date__": ts.strftime("%Y-%m-%dT%H:%M:%S.%f")}
    if isinstance(value, _dt.date):
        return value.isoformat()
    if isinstance(value, np.generic):
        return value.item()
    if isinstance(value, np.ndarray):
        return [_encode(v, folder, n) for v in value.tolist()]
    if isinstance(value, dict):
        return {str(k): _encode(v, folder, n) for k, v in value.items() if v is not None}
    if isinstance(value, (list, tuple, set)):
        items = [_encode(v, folder, n) for v in value]
        # A list of tables or objects stays a list in R; plain values become a vector.
        if any(isinstance(v, dict) for v in items):
            return {"__list__": items}
        return items
    return value


def _read_df(spec: dict[str, Any]) -> pd.DataFrame:
    types = spec.get("types") or {}
    levels = spec.get("levels") or {}
    if spec.get("format") == "feather":
        df = pd.read_feather(spec["__df__"])
    else:
        df = pd.read_csv(spec["__df__"], na_values=["NA"], keep_default_na=False, encoding="utf-8")
    for col, kind in types.items():
        if col not in df.columns:
            continue
        s = df[col]
        if kind == "datetime":
            s = pd.to_datetime(s, errors="coerce")
            if getattr(getattr(s, "dt", None), "tz", None) is not None:
                s = s.dt.tz_convert("UTC").dt.tz_localize(None)
            try:
                s = s.astype("datetime64[ns]")
            except (TypeError, ValueError):
                pass
            df[col] = s
        elif kind == "date":
            df[col] = pd.to_datetime(s, errors="coerce")
        elif kind == "factor":
            cats = [str(v) for v in (levels.get(col) or [])]
            vals = s.astype("string").where(s.notna(), None)
            # Whole-number levels (a weekday 1..7) come back as numbers, as pandas has them.
            if cats and all(c.lstrip("-").isdigit() for c in cats):
                df[col] = pd.Categorical(
                    pd.to_numeric(vals, errors="coerce"), categories=[int(c) for c in cats]
                )
            else:
                df[col] = pd.Categorical(vals, categories=cats or None)
        elif kind == "logical":
            df[col] = s.map({True: True, False: False, "TRUE": True, "FALSE": False})
        elif kind == "integer":
            df[col] = pd.to_numeric(s, errors="coerce")
            if not df[col].isna().any():
                df[col] = df[col].astype("int64")
        elif kind == "double":
            df[col] = pd.to_numeric(s, errors="coerce").astype(float)
        else:
            df[col] = s.astype(object).where(s.notna(), None)
    return df


def _decode(value: Any) -> Any:
    if isinstance(value, dict):
        if "__df__" in value:
            return _read_df(value)
        if "__model__" in value:
            info = {k: v for k, v in value.items() if k != "__model__"}
            return RObject(value["__model__"], {**info, "kind": "model"})
        if "__rds__" in value:
            info = {k: v for k, v in value.items() if k != "__rds__"}
            return RObject(value["__rds__"], info)
        if "__date__" in value:
            return pd.Timestamp(value["__date__"])
        if "__dates__" in value:
            return pd.DatetimeIndex(pd.to_datetime(value["__dates__"], errors="coerce"))
        return {k: _decode(v) for k, v in value.items()}
    if isinstance(value, list):
        return [_decode(v) for v in value]
    return value


# -- the call ----------------------------------------------------------------------------


#: normet's R logger writes ``INFO [17:10:24.727] message``; the window's log has its own
#: level and time, so the line is logged at R's level with only its message.
_R_LINE = re.compile(r"^(TRACE|DEBUG|INFO|WARN|ERROR|FATAL)\s+\[[\d:.]+\]\s?(.*)$")
_R_LEVEL = {"TRACE": logging.DEBUG, "DEBUG": logging.DEBUG, "INFO": logging.INFO,
            "WARN": logging.WARNING, "ERROR": logging.ERROR, "FATAL": logging.ERROR}
#: rpc.R's line for the share of the call done (the package's own reports): passed on to
#: whoever listens on this thread (normet.utils.progress, the window's task clock), not logged.
_PROGRESS = re.compile(r"^NM_PROGRESS ([0-9.]+)$")


def _forward_line(line: str, lines: list[str], on_line: Callable[[str], None] | None) -> None:
    if not line.strip() or line.strip() == "RPC_DONE":
        return
    share = _PROGRESS.match(line)
    if share:
        from .nm.utils import progress  # here: nm's own imports come through this module

        progress.report(round(10000 * float(share.group(1))), 10000)
        return
    lines.append(line)
    m = _R_LINE.match(line)
    if m:
        log.log(_R_LEVEL[m.group(1)], "%s", m.group(2))
    else:
        log.info("%s", line)
    if on_line is not None:
        try:
            on_line(line)
        except Exception:  # noqa: BLE001 - a listener's fault is not the call's
            pass


def _forward(stream: Any, lines: list[str], on_line: Callable[[str], None] | None) -> None:
    for raw in iter(stream.readline, ""):
        _forward_line(raw.rstrip("\n"), lines, on_line)


class _Worker:
    """One R process kept warm: requests over stdin, ``RPC_DONE`` ending each reply.

    Calls are serialised on this worker (R is single-threaded); the heavy calls in
    :data:`_ISOLATED` never come here. A dead worker is restarted by the next call.
    """

    def __init__(self) -> None:
        self.proc: subprocess.Popen[str] | None = None
        self.lock = threading.Lock()

    def _start(self) -> subprocess.Popen[str]:
        exe = rscript()
        if not exe:
            raise RNotFound(
                "Rscript was not found. Install R (https://cran.r-project.org) and the normet "
                "package, or point the window at Rscript (R → Locate Rscript…)."
            )
        env = dict(
            os.environ,
            R_DEFAULT_PACKAGES="datasets,utils,grDevices,graphics,stats,methods",
            NORMET_PYARROW="1" if _pyarrow() else "0",
        )
        return subprocess.Popen(
            [exe, "--vanilla", str(RPC_R), "--worker"],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            encoding="utf-8",
            errors="replace",
            env=env,
            **_OWN_GROUP,
        )

    def call(
        self, path: Path, fn: str, on_line: Callable[[str], None] | None
    ) -> list[str]:
        with self.lock:
            proc = self.proc
            if proc is None or proc.poll() is not None:
                proc = self.proc = self._start()
            assert proc.stdin is not None and proc.stdout is not None
            with _lock:
                _state["proc"] = proc
                _state["procs"].add(proc)
                _state["busy"] = True
            lines: list[str] = []
            try:
                try:
                    proc.stdin.write(str(path) + "\n")
                    proc.stdin.flush()
                except OSError as exc:
                    raise RError(f"R stopped while running {fn}: {exc}") from None
                while True:
                    raw = proc.stdout.readline()
                    if raw == "":
                        proc.wait()
                        if self.proc is proc:
                            self.proc = None
                        if proc in _state["cancelled"]:
                            raise RError("Stopped.")
                        tail = "\n".join(lines[-15:])
                        raise RError(
                            f"R stopped while running {fn}:\n{tail}" if tail else f"R stopped running {fn}."
                        )
                    line = raw.rstrip("\n")
                    if line.strip() == "RPC_DONE":
                        return lines
                    _forward_line(line, lines, on_line)
            finally:
                with _lock:
                    _state["procs"].discard(proc)
                    _state["cancelled"].discard(proc)
                    if _state["proc"] is proc:
                        _state["proc"] = None
                    _state["busy"] = bool(_state["procs"])

    def stop(self) -> None:
        proc, self.proc = self.proc, None
        if proc is None:
            return
        if proc.poll() is None:
            with contextlib.suppress(OSError):
                if proc.stdin is not None:
                    proc.stdin.write("QUIT\n")
                    proc.stdin.flush()
            try:
                proc.wait(timeout=2)
            except subprocess.TimeoutExpired:
                _kill_tree(proc)
        with contextlib.suppress(OSError):
            if proc.stdin is not None:
                proc.stdin.close()


class Captured(Exception):
    """Raised by :func:`call` inside :func:`capture` (without an answer): the call was
    recorded, not made."""


_capturing = threading.local()


@contextlib.contextmanager
def capture(answer: Callable[[], Any] | None = None):
    """Inside it, on this thread, :func:`call` runs no R: it records each call as it
    would send it -- ``(fn, args, kwargs)``, the keywords given as None left out -- in
    the list this yields, then raises :class:`Captured` or, given *answer*, returns
    ``answer()``. The command log writes the R a task runs this way (``commandlog``).
    What the code run logs meanwhile, on this thread, is not shown: run on empty
    answers, it would say what did not happen."""
    calls: list[tuple[str, tuple[Any, ...], dict[str, Any]]] = []
    _capturing.calls, _capturing.answer = calls, answer
    handlers = {*logging.getLogger().handlers, *logging.getLogger("normet").handlers}
    for h in handlers:
        h.addFilter(_not_captured)
    try:
        yield calls
    finally:
        _capturing.calls = _capturing.answer = None
        for h in handlers:
            h.removeFilter(_not_captured)


def _not_captured(record: logging.LogRecord) -> bool:
    """A log record kept unless its thread is inside :func:`capture`."""
    return getattr(_capturing, "calls", None) is None


def call(fn: str, *args: Any, on_line: Callable[[str], None] | None = None, **kwargs: Any) -> Any:
    """``fn(*args, **kwargs)`` in R: a normet function, or one of rpc.R's ``.gui_*``
    helpers. Keyword arguments given as ``None`` are left out, so R's defaults apply."""
    calls = getattr(_capturing, "calls", None)
    if calls is not None:
        calls.append((fn, args, {k: v for k, v in kwargs.items() if v is not None}))
        if _capturing.answer is None:
            raise Captured(fn)
        return _capturing.answer()
    exe = rscript()
    if not exe:
        raise RNotFound(
            "Rscript was not found. Install R (https://cran.r-project.org) and the normet "
            "package, or point the window at Rscript (R → Locate Rscript…)."
        )
    folder = session_dir()
    n = next(_ids)
    request = {
        "fn": fn,
        "args": [_encode(a, folder, n) for a in args],
        "kwargs": {k: _encode(v, folder, n) for k, v in kwargs.items() if v is not None},
    }
    path = folder / f"call_{n:04d}.json"
    path.write_text(json.dumps(request, default=str), encoding="utf-8")
    answer = folder / f"call_{n:04d}.out.json"
    shown = ", ".join([*(k for k in request["kwargs"])])
    log.info("R> %s(%s)", fn, shown)
    env = dict(
        os.environ,
        R_DEFAULT_PACKAGES="datasets,utils,grDevices,graphics,stats,methods",
        NORMET_PYARROW="1" if _pyarrow() else "0",
    )
    if _use_worker(fn):
        _worker().call(path, fn, on_line)
        code = 0
        proc: subprocess.Popen[str] | None = None
        lines: list[str] = []
    else:
        proc = subprocess.Popen(
            [exe, "--vanilla", str(RPC_R), str(path)],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            encoding="utf-8",
            errors="replace",
            env=env,
            # A group of its own, so a stop ends what R started too (see _kill_tree).
            **_OWN_GROUP,
        )
        with _lock:
            _state["proc"] = proc
            _state["procs"].add(proc)
            _state["busy"] = True
        lines = []
        try:
            assert proc.stdout is not None
            _forward(proc.stdout, lines, on_line)
            code = proc.wait()
        finally:
            with _lock:
                _state["procs"].discard(proc)
                _state["cancelled"].discard(proc)
                if _state["proc"] is proc:
                    _state["proc"] = None
                _state["busy"] = bool(_state["procs"])
    if code < 0 or (code != 0 and not answer.is_file()):
        if proc is not None and proc in _state["cancelled"]:
            raise RError("Stopped.")
        tail = "\n".join(lines[-15:])
        raise RError(f"R stopped while running {fn}:\n{tail}" if tail else f"R stopped running {fn}.")
    out = json.loads(answer.read_text(encoding="utf-8"))
    if "error" in out:
        raise RError(str(out["error"]))
    return _decode(out.get("value"))


_OWN_GROUP: dict[str, Any] = (
    {"creationflags": subprocess.CREATE_NEW_PROCESS_GROUP} if os.name == "nt" else {"start_new_session": True}
)


def cancel() -> bool:
    """Stop every R call in flight: the active task's, and any call beside it."""
    with _lock:
        procs = [p for p in _state["procs"] if p.poll() is None]
        if not procs:
            return False
        _state["cancelled"].update(procs)
    for proc in procs:
        _kill_tree(proc)
    return True


def _kill_tree(proc: subprocess.Popen) -> None:
    """R and every process it started: one left running would hold R's output open,
    and the call would wait on it."""
    if os.name == "nt":
        subprocess.run(["taskkill", "/T", "/F", "/PID", str(proc.pid)], capture_output=True, check=False)
        proc.kill()
        return
    # Found before R is killed: its children are then no longer R's. R runs a command
    # it gives a time limit (HYSPLIT) in a group of its own, so each is killed by name.
    pids = _descendants(proc.pid)
    for kill in (lambda: os.killpg(proc.pid, 9), *(lambda p=p: os.kill(p, 9) for p in pids)):
        with contextlib.suppress(OSError):
            kill()
    proc.kill()


def _descendants(pid: int) -> list[int]:
    try:
        ps = subprocess.run(["ps", "-A", "-o", "pid=,ppid="], capture_output=True, text=True, check=False)
    except OSError:
        return []
    children: dict[int, list[int]] = {}
    for line in ps.stdout.splitlines():
        parts = line.split()
        if len(parts) == 2 and parts[0].isdigit() and parts[1].isdigit():
            children.setdefault(int(parts[1]), []).append(int(parts[0]))
    out, todo = [], [pid]
    while todo:
        for c in children.get(todo.pop(), []):
            out.append(c)
            todo.append(c)
    return out
