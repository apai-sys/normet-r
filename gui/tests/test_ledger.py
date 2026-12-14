"""The manual's numbers come from one ledger: the walk records, the patches read.

These tests pin the derivation on the numbers the books quote, so a walk change
that would move a caption fails here before the books are rebuilt.
"""

from __future__ import annotations

import importlib.util
import json
import sys
from pathlib import Path

import pandas as pd
import pytest

GUI = Path(__file__).resolve().parents[1]
TOOLS = GUI / "tools"
for path in (str(TOOLS), str(GUI)):
    if path not in sys.path:
        sys.path.insert(0, path)

from ledger import Ledger  # noqa: E402
from manual_numbers import (  # noqa: E402
    record_emission,
    record_met,
    record_monthly,
    record_multiscale,
    record_scm,
    record_training,
    record_uncertainty,
)

MANUAL = GUI / "docs" / "manual"


def _ledger(tmp_path: Path) -> Ledger:
    return Ledger(tmp_path / "ledger.json", source="test")


def _manual_patches():
    path = TOOLS / "manual_patches.py"
    spec = importlib.util.spec_from_file_location("_test_manual_patches", path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(module)
    return module


def test_every_placeholder_the_books_use_is_in_the_ledger():
    module = _manual_patches()
    used = set(module.FILLED)
    assert used <= set(module.N), f"missing: {sorted(used - set(module.N))}"
    assert used, "the patches quote no numbers: the scan is broken"


def test_the_two_ledgers_agree():
    en = json.loads((MANUAL / "ledger.json").read_text(encoding="utf-8"))
    zh = json.loads((MANUAL / "ledger_zh.json").read_text(encoding="utf-8"))
    assert en["numbers"] == zh["numbers"]
    assert en["schema"] == zh["schema"] == 1


def test_the_monthly_sentence_reproduces_the_books_numbers(tmp_path):
    obs = [60.3, 65.2, 51.7, 34.5, 30.7, 35.1, 31.6, 36.6]
    norm = [59.0, 66.4, 54.8, 31.9, 31.1, 33.3, 32.0, 36.6]
    index = pd.date_range("2020-01-01", periods=8, freq="MS")
    frame = pd.DataFrame({"observed": obs, "normalised": norm}, index=index)
    ledger = _ledger(tmp_path)
    record_monthly(ledger, frame)
    assert ledger.numbers["obs"]["text"] == "60.3 & 65.2 & 51.7 & 34.5 & 30.7 & 35.1 & 31.6 & 36.6"
    assert ledger.numbers["norm"]["text"] == "59.0 & 66.4 & 54.8 & 31.9 & 31.1 & 33.3 & 32.0 & 36.6"
    assert ledger.numbers["feb_apr_norm"]["text"] == "34.5~\\ugm{}"
    assert ledger.numbers["feb_apr_pct"]["text"] == "52\\,\\%"
    assert ledger.numbers["feb_apr_obs"]["text"] == "30.7~\\ugm{}"
    assert ledger.numbers["mar_cleaner"]["text"] == "3.1"


def test_training_numbers_come_from_the_fit_table(tmp_path):
    stats = pd.DataFrame(
        {
            "n": [4344, 1449],
            "RMSE": [1.0, 8.6],
            "R2": [0.986, 0.879],
            "set": ["training", "testing"],
        }
    )
    ledger = _ledger(tmp_path)
    record_training(ledger, stats)
    assert ledger.numbers["train_n"]["text"] == "4,344"
    assert ledger.numbers["test_n"]["text"] == "1,449"
    assert ledger.numbers["train_r2"]["text"] == "0.986"
    assert ledger.numbers["test_r2"]["text"] == "0.879"
    assert ledger.numbers["test_rmse"]["text"] == "8.60"


def test_a_named_index_is_accepted_as_the_set_column(tmp_path):
    stats = pd.DataFrame(
        {"n": [10, 5], "RMSE": [0.1, 0.2], "R2": [0.9, 0.8]},
        index=pd.Index(["training", "testing"], name="set"),
    )
    ledger = _ledger(tmp_path)
    record_training(ledger, stats)
    assert ledger.numbers["train_n"]["value"] == 10


def test_emission_and_meteorology_sigmas_are_the_columns_std(tmp_path):
    emission = pd.DataFrame(
        {
            "emi_base": [43.1] * 4,
            "date_unix": [1.0, 1.0, 1.0, 3.0],
            "day_julian": [2.0, 2.0, 2.0, 2.0],
            "hour": [1.0, 2.0, 3.0, 4.0],
            "weekday": [5.0, 5.0, 5.0, 5.0],
        }
    )
    ledger = _ledger(tmp_path)
    record_emission(ledger, emission)
    assert ledger.numbers["emi_base"]["text"] == "43.1"
    assert ledger.numbers["emi_trend"]["value"] == pytest.approx(1.0)
    assert ledger.numbers["emi_season"]["value"] == pytest.approx(0.0)

    met = pd.DataFrame(
        {
            "met_total": [0.0, 4.0, 0.0, 4.0],
            "Wind": [1.0, 1.0, 1.0, 3.0],
            "Temperature and humidity": [2.0, 2.0, 2.0, 2.0],
            "Boundary layer and pressure": [0.0, 2.0, 4.0, 6.0],
            "Sky and rain": [3.0, 3.0, 3.0, 3.0],
        }
    )
    record_met(ledger, met)
    assert ledger.numbers["met_total"]["value"] == pytest.approx(pd.Series([0.0, 4.0, 0.0, 4.0]).std())
    assert ledger.numbers["met_wind"]["value"] == pytest.approx(pd.Series([1.0, 1.0, 1.0, 3.0]).std())
    assert ledger.numbers["met_thermo"]["value"] == pytest.approx(0.0)
    assert ledger.numbers["met_sky"]["value"] == pytest.approx(0.0)


def test_multiscale_scm_and_uncertainty(tmp_path):
    ledger = _ledger(tmp_path)
    record_multiscale(ledger, {"D_fast": pd.Series([1.0, 2.0, 3.0, 4.0])})
    assert ledger.numbers["ms_fast"]["text"] == "1.3"

    record_scm(ledger, {"att": -18.15})
    assert ledger.numbers["scm_att"]["text"] == "-18.15"

    class Unc:
        def summary(self):
            return pd.DataFrame(
                {
                    "source": ["weather", "model", "interaction", "total"],
                    "var_median": [10.0, 1.0, 0.5, 144.6],
                    "pct_median": [0.93, 0.01, 0.06, 1.0],
                }
            )

    record_uncertainty(ledger, Unc())
    assert ledger.numbers["unc_w"]["text"] == "93"
    assert ledger.numbers["unc_m"]["text"] == "1"
    assert ledger.numbers["unc_total"]["text"] == "144.6"


def test_the_ledger_round_trips(tmp_path):
    ledger = _ledger(tmp_path)
    ledger.record("x", 1.5, "1.5")
    ledger.record("y", [1, 2], "1 & 2")
    written = ledger.write()
    back = Ledger.load(written)
    assert back.texts() == {"x": "1.5", "y": "1 & 2"}
    assert back.numbers["y"]["value"] == [1, 2]
