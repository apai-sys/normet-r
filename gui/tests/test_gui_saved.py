"""File -> Save Results / Load Results / Reopen Last Session (offscreen)."""

from __future__ import annotations

import os

import pytest

pytest.importorskip("PySide6")
os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")


@pytest.fixture(scope="module")
def qapp():
    from PySide6.QtWidgets import QApplication

    app = QApplication.instance() or QApplication([])
    yield app


@pytest.fixture
def home(tmp_path, monkeypatch):
    """A home of its own: the last session is kept under ~/.normet."""
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.setenv("USERPROFILE", str(tmp_path))
    return tmp_path


def _trained_window():
    """The example, a small LightGBM model and a normalisation, run in-process."""
    from normet_r_gui import nm as nm
    from normet_r_gui.main_window import MainWindow

    w = MainWindow()
    w.load_example()
    target = w.target_combo.currentText()
    feats = w._selected_features()
    covs = feats + ["date_unix", "day_julian", "weekday", "hour"]
    df_prep, model = nm.build_model(
        w.df_raw, target, backend="lightgbm", covariates=covs, model_config={"n_trials": 1}
    )
    w._pending_features = feats
    w._train_done((df_prep, model))
    norm = nm.normalise(
        df_prep, model, covariates=covs, variables_resample=feats, n_samples=5, n_cores=1
    )
    w._normalise_done(norm)
    return w


def test_a_saved_session_comes_back_as_it_was(qapp, home, tmp_path):
    import joblib

    from normet_r_gui import _saved
    from normet_r_gui.main_window import MainWindow

    w = _trained_window()
    w.decom_samples.setValue(42)
    w._log_command(None)
    path = tmp_path / "s.normet"
    joblib.dump(w.session_bundle(), path)
    w.close()

    v = MainWindow()
    try:
        v.load_results(str(path))
        assert v.model is not None and v.df_prep is not None
        assert "normalise" in v.results and "train" in v.results
        assert v.decom_samples.value() == 42
        assert v.tab_norm.canvas is not None  # its figure drawn again
        assert v.norm_button.isEnabled()
        bar = v.notices.get("restored")
        assert bar is not None and "normalise" in bar.label.text()
        lights = v._step_lights
        assert "#34c759" in lights["normalise"].text() and "#34c759" not in lights["pdp"].text()
        assert _saved.last_session_path().startswith(str(home))
    finally:
        v.close()


def test_a_session_saved_with_the_old_window_names_comes_back_with_the_new(qapp, home, tmp_path):
    import joblib

    from normet_r_gui.main_window import MainWindow

    w = _trained_window()
    norm = w.results["normalise"]
    # A rolling result as sessions saved before the windows were window_01, ...
    old = norm[["observed"]].copy() if "observed" in norm else norm.iloc[:, :1].copy()
    for i in range(3):
        old[f"rolling_{i}"] = float(i)
    w.results["rolling"] = old
    path = tmp_path / "old.normet"
    joblib.dump(w.session_bundle(), path)
    w.close()

    v = MainWindow()
    try:
        v.load_results(str(path))
        rolled = v.results["rolling"]
        assert [c for c in rolled.columns if "_" in c] == ["window_01", "window_02", "window_03"]
        assert (rolled["window_03"] == 2.0).all()
        assert v.tab_roll.canvas is not None  # its figure drawn from the windows
    finally:
        v.close()


def test_the_last_session_is_kept_after_a_step(qapp, home):
    import time

    from normet_r_gui import _saved
    from normet_r_gui.main_window import MainWindow

    w = _trained_window()
    try:
        w.autosave_session()
        path = _saved.last_session_path()
        for _ in range(100):  # written off the GUI thread
            if os.path.exists(path):
                break
            time.sleep(0.05)
        assert os.path.exists(path)
    finally:
        w.close()
    v = MainWindow()
    try:
        for _ in range(100):
            try:
                v.reopen_last_session()
                break
            except Exception:  # the writer may still be replacing it
                time.sleep(0.05)
        assert "normalise" in v.results
    finally:
        v.close()


def test_overlapping_autosaves_write_through_separate_temp_files(tmp_path, monkeypatch):
    """Two steps can finish while the first session dump is still writing.

    Both writers used the same ``last_session.normet.part``: the second dump
    truncated the file the first had already renamed into place and kept
    writing into what was now the live last session. Each write must own a
    temporary file, so the last completed one lands whole.
    """
    import threading
    import time

    import joblib

    from normet_r_gui import _saved

    real_dump = joblib.dump
    seen: list[str] = []
    both_inside = threading.Barrier(2)

    def slow_dump(obj, path, *args, **kwargs):
        seen.append(str(path))
        both_inside.wait(timeout=10)  # both writers are mid-dump at once
        time.sleep(0.1)
        return real_dump(obj, path, *args, **kwargs)

    monkeypatch.setattr(joblib, "dump", slow_dump)
    path = str(tmp_path / ("last_session" + _saved.SUFFIX))
    threads = [
        threading.Thread(target=_saved._write_session, args=({"n": n}, path)) for n in range(2)
    ]
    for t in threads:
        t.start()
    for t in threads:
        t.join(timeout=20)
    assert len(seen) == 2 and len(set(seen)) == 2
    assert joblib.load(path) in ({"n": 0}, {"n": 1})


def test_nothing_kept_is_said_on_a_notice(qapp, home):
    from normet_r_gui.main_window import MainWindow

    w = MainWindow()
    try:
        w.reopen_last_session()
        bar = w.notices.get("no-session")
        assert bar is not None and "No session" in bar.label.text()
    finally:
        w.close()


# The example table is read from beside the script (see _example_csv).
SCRIPT = """\
library(normet)

# Open data
df <- nm_read_time_series("example.csv")

# Train model
res <- nm_build_model(df, target = "PM2.5", backend = "lightgbm",
                      covariates = c("t2m", "blh", "ws", "wd", "date_unix", "day_julian", "weekday", "hour"),
                      split_method = "random", train_fraction = 0.7,
                      model_config = list(n_trials = 2), seed = 7)
df_prep <- res$df_prep
model <- res$model

# Normalise
normalised <- nm_normalise(df_prep, model, resample_vars = c("t2m", "blh", "ws", "wd"),
                           n_samples = 5, n_cores = 1)
"""


def _example_csv(folder):
    from normet_r_gui._examples import make_deweather_example

    make_deweather_example(n_days=120).to_csv(folder / "example.csv", index=False)


def test_a_script_is_read_without_running_it():
    from normet_r_gui._script import config_from_calls, read_calls

    calls = read_calls(SCRIPT)
    assert set(calls) == {"build_model", "normalise"}
    assert calls["build_model"]["target"] == "PM2.5"
    c = config_from_calls(calls)
    assert c["target"] == "PM2.5" and c["features"] == ["t2m", "blh", "ws", "wd"]
    assert c["backend"] == "lightgbm" and c["lgb_trials"] == 2 and c["train_fraction"] == 0.7
    assert c["norm_vars"] == ["t2m", "blh", "ws", "wd"] and c["norm_samples"] == 5


def test_a_script_reads_its_h2o_model_bound():
    """The panel writes max_models; a script saved before the model bound names
    seconds instead, which the window's settings keep as time_budget."""
    from normet_r_gui._script import config_from_calls, read_calls

    script = (
        'nm_build_model(df, target = "PM2.5", backend = "h2o", '
        "model_config = list(max_models = 5, max_runtime_secs = 600))"
    )
    assert config_from_calls(read_calls(script))["max_models"] == 5

    old = (
        'nm_build_model(df, target = "PM2.5", backend = "h2o", '
        "model_config = list(max_runtime_secs = 90))"
    )
    assert config_from_calls(read_calls(old))["time_budget"] == 90


def test_a_session_script_comes_back_into_the_window(qapp, home, tmp_path):
    import time

    from normet_r_gui.main_window import MainWindow
    from normet_r_gui.methods import methods_paragraph

    path = tmp_path / "session.R"
    path.write_text(SCRIPT, encoding="utf-8")
    _example_csv(tmp_path)
    w = MainWindow()
    try:
        w.load_session_script(str(path), ask=False)
        t0 = time.time()
        while w.runner.busy and time.time() - t0 < 300:
            qapp.processEvents()
            time.sleep(0.02)
        for _ in range(20):
            qapp.processEvents()
        assert w.model is not None and "normalise" in w.results
        assert w.target_combo.currentText() == "PM2.5"
        assert w.backend_combo.currentText() == "lightgbm" and w.norm_samples.value() == 5
        assert w.notices.get("restored") is not None
        text = methods_paragraph(w.methods_info(), "en")
        assert "random search of 2 trials" in text
        # The script named no method, so the weather was not drawn at random.
        assert "The rows were not drawn at random" in text and "mean of 5" not in text
    finally:
        w.close()


def test_both_decompositions_come_back_with_the_session(qapp, home, tmp_path):
    """Emission and meteorology both run on the model: a saved session brings both back,
    the one run last shown, the other a Method away."""
    import joblib
    import numpy as np
    import pandas as pd
    from PySide6.QtWidgets import QComboBox

    from normet_r_gui.main_window import MainWindow

    w = _trained_window()
    dates = w.df_prep["date"]
    rng = np.random.default_rng(0)
    emi = pd.DataFrame({"date": dates, "observed": rng.normal(30, 5, len(dates))})
    for c in ("emi_total", "emi_base", "date_unix", "day_julian", "weekday", "hour", "emi_noise"):
        emi[c] = rng.normal(0, 1, len(dates))
    met = emi[["date", "observed"]].assign(
        met_total=rng.normal(0, 3, len(dates)), met_base=0.0, ws=0.5, met_noise=0.1
    )
    w._decompose_done(emi)
    w._decompose_done(met)
    path = tmp_path / "s.normet"
    joblib.dump(w.session_bundle(), path)
    w.close()

    v = MainWindow()
    try:
        v.load_results(str(path))
        assert set(v._decom_views) == {"emission", "meteorology"}
        assert "met_total" in v.results["decompose"].columns
        assert v.tab_decom.findChild(QComboBox).currentText() == "meteorology"
    finally:
        v.close()


def test_the_segmented_trend_comes_back_with_the_session(qapp, home, tmp_path):
    """A segment fit saved with the session restores to the segmented handler: its
    banner and table are drawn again from the run's own table."""
    import time

    import joblib
    from PySide6.QtWidgets import QApplication, QLabel

    from normet_r_gui.nm import decompose
    from normet_r_gui.main_window import MainWindow

    w = _trained_window()
    covs = ["date_unix", "day_julian", "weekday", "hour"]
    res = w.results.get("decompose")
    if res is None:
        res = decompose(
            w.df_prep,
            w.model,
            method="emission",
            covariates=w._selected_features() + covs,
            n_samples=5,
            n_cores=1,
        )
    # A step in the emission part at the middle of the record: the search's break.
    n = len(res)
    col = "emi_total" if "emi_total" in res.columns else res.columns[0]
    res2 = res.copy()
    res2.iloc[n // 2 :, res2.columns.get_loc(col)] = (
        res2.iloc[n // 2 :, res2.columns.get_loc(col)] - 3.0
    )
    w._decompose_done(res2)
    w.tre_segments.setValue(2)  # goes segmented: the emission part keeps its choice
    w.trend_series.setCurrentText("emission part (emi_total)")
    w.tre_n_bootstrap.setValue(100)
    w.trend_after.setChecked(False)
    w._run_trend()
    t0 = time.time()
    while "trend" not in w.results or type(w._trend_raw).__name__ != "TrendBreaks":
        if time.time() - t0 > 240:
            raise TimeoutError("the segmented trend did not finish")
        QApplication.instance().processEvents()
        time.sleep(0.01)
    path = tmp_path / "seg.normet"
    joblib.dump(w.session_bundle(), path)
    w.close()

    v = MainWindow()
    try:
        v.load_results(str(path))
        assert "trend" in v.results
        assert type(v._trend_raw).__name__ == "TrendBreaks"
        assert v.tre_segments.value() == 2
        assert v.trend_series.currentText() == "emission part (emi_total)"
        labels = "\n".join(lbl.text() for lbl in v.tab_trend.findChildren(QLabel))
        assert "trend breaks" in labels or "one regime" in labels, labels[:400]
    finally:
        v.close()


def test_script_reads_trend_and_events_calls_and_keeps_trend_result():
    from normet_r_gui import _script

    text = "\n".join(
        [
            "library(normet)",
            'res <- nm_build_model(df, target = "PM2.5", covariates = c("ws", "wd"))',
            "rolled_14 <- nm_rolling(df_prep, model, window_days = 14, n_samples = 44)",
            "rolled_90 <- nm_rolling(df_prep, model, window_days = 90, n_samples = 44)",
            "rolled_365 <- nm_rolling(df_prep, model, window_days = 365, n_samples = 44)",
            'trend_result <- nm_trend(decomposition, value_col = "emi_total", name = "x", '
            'n_bootstrap = 200, block_length = 12, bootstrap_scheme = "residual", '
            'replicate_estimator = "theil-sen")',
            'events <- nm_detect_events(decomposition, value_col = "emi_total", method = "iqr", k = 3.5)',
        ]
    )
    calls = _script.read_calls(text)
    assert {"build_model", "compute_multiscale", "trend_call", "events_call"} <= set(calls)
    cfg = _script.config_from_calls(calls)
    assert cfg["ms_samples"] == 44
    assert cfg["trend_series"] == "emission part (emi_total)"
    assert cfg["tre_segments"] == 1
    assert cfg["tre_bootstrap"] == "residual"
    assert cfg["tre_estimator"] == "theil-sen"
    assert cfg["tre_block"] == 12
    assert cfg["tre_n_bootstrap"] == 200

    seg_text = (
        'trend_result <- nm_trend_breaks(decomposition, value_col = "long-term", '
        "max_segments = 3, n_bootstrap = 300)"
    )
    seg_calls = _script.read_calls(seg_text)
    assert "trend_breaks_call" in seg_calls
    seg_cfg = _script.config_from_calls(seg_calls)
    assert seg_cfg["tre_segments"] == 3
    assert seg_cfg["tre_n_bootstrap"] == 300
    assert seg_cfg["trend_series"] == "long-term trend (separated)"

    assert _script.RESULTS["trend_result"] == "trend"
    made = _script.run_script('df <- data.frame(x = 1)\ntrend_result <- "kept-trend"\n')
    assert made["trend_result"] == "kept-trend"
