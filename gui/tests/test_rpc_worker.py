"""The warm R worker and the table transport (feather, with CSV as the fallback)."""

from __future__ import annotations

import threading
import time

import pandas as pd
import pytest

from normet_r_gui import _rpc

needs_r = pytest.mark.skipif(not _rpc.rscript(), reason="Rscript not found")


@pytest.fixture()
def rpc():
    _rpc.cleanup()
    yield _rpc
    _rpc.cleanup()


@pytest.fixture()
def mode(monkeypatch):
    def set_mode(name: str) -> None:
        monkeypatch.setenv("NORMET_RPC_MODE", name)

    return set_mode


def _frame() -> pd.DataFrame:
    return pd.DataFrame(
        {
            "date": pd.to_datetime(
                ["2020-01-01 01:00:00.500", "2020-01-02 02:00:00.000"],
                format="%Y-%m-%d %H:%M:%S.%f",
            ),
            "x": [1.5, None],
            "n": [3, 4],
            "flag": [True, False],
            "kind": pd.Categorical(["a", "b"], categories=["a", "b", "c"]),
            "name": ["ann", None],
        }
    )


@needs_r
def test_the_worker_keeps_one_r_process(rpc):
    assert rpc.call(".gui_pid") == rpc.call(".gui_pid")


@needs_r
def test_isolated_mode_starts_a_process_per_call(rpc, mode):
    mode("isolated")
    assert rpc.call(".gui_pid") != rpc.call(".gui_pid")


@needs_r
def test_an_error_leaves_the_worker_alive(rpc):
    pid = rpc.call(".gui_pid")
    with pytest.raises(rpc.RError, match="stopped by the test"):
        rpc.call(".gui_stop")
    assert rpc.call(".gui_pid") == pid


@needs_r
def test_cancel_stops_the_call_and_the_next_restarts(rpc):
    pid = rpc.call(".gui_pid")
    outcome: dict[str, str] = {}

    def slow() -> None:
        try:
            rpc.call(".gui_sleep", 30)
        except Exception as exc:  # noqa: BLE001 - what the call reported
            outcome["error"] = str(exc)

    thread = threading.Thread(target=slow)
    thread.start()
    time.sleep(1.0)
    assert rpc.cancel() is True
    thread.join(15)
    assert outcome.get("error") == "Stopped."
    assert rpc.call(".gui_pid") != pid


@needs_r
def test_a_table_crosses_as_it_went(rpc):
    frame = _frame()
    out = rpc.call(".gui_echo", frame)
    assert list(out.columns) == list(frame.columns)
    assert out["date"].dtype == "datetime64[ns]"
    assert out["n"].dtype == "int64" and out["n"].tolist() == [3, 4]
    assert out["flag"].dtype == "bool" and out["flag"].tolist() == [True, False]
    assert out["x"].iloc[0] == 1.5 and pd.isna(out["x"].iloc[1])
    assert out["kind"].astype(object).tolist() == ["a", "b"]
    assert list(out["kind"].cat.categories) == ["a", "b", "c"]
    assert out["name"].iloc[0] == "ann" and out["name"].iloc[1] is None


@needs_r
def test_feather_is_used_when_both_sides_have_arrow_and_csv_still_crosses(rpc, monkeypatch):
    if not (rpc.caps().get("arrow") and rpc._pyarrow()):
        pytest.skip("arrow is not installed on both sides")
    frame = _frame()
    feathered = rpc.call(".gui_echo", frame)
    assert list(rpc.session_dir().glob("*.feather")), "the call did not use feather"

    monkeypatch.setattr(rpc, "_pyarrow", lambda: False)
    rpc.cleanup()  # a worker that knows pyarrow is absent: both directions CSV
    csv = rpc.call(".gui_echo", frame)
    assert not list(rpc.session_dir().glob("*.feather"))
    assert list(rpc.session_dir().glob("*.csv"))
    pd.testing.assert_frame_equal(feathered, csv)
