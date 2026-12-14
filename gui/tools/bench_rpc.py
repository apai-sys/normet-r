"""Time the bridge: a cold and a warm R call, and a table across it.

    python gui/tools/bench_rpc.py [--rows 200000] [--calls 5]

Each number is a median over ``--calls`` calls after one warm-up. The table is
an echo (``.gui_echo``): what is timed is the transport, not an analysis. Run it
on a quiet machine; the absolute numbers move with the machine, the ratio of
feather to CSV and of warm to cold is what the worker and the transport target.
"""

from __future__ import annotations

import argparse
import statistics
import sys
import time
from pathlib import Path

import pandas as pd

HERE = Path(__file__).resolve().parent
for path in (str(HERE), str(HERE.parent)):
    if path not in sys.path:
        sys.path.insert(0, path)

from normet_r_gui import _rpc  # noqa: E402


def _timed(call, calls: int) -> tuple[float, float]:
    call()
    times = []
    for _ in range(calls):
        start = time.perf_counter()
        call()
        times.append(time.perf_counter() - start)
    times.sort()
    return statistics.median(times), times[-1]


def _table(rows: int) -> pd.DataFrame:
    index = pd.date_range("2020-01-01", periods=rows, freq="h")
    frame = pd.DataFrame({f"x{i}": pd.Series(range(rows), dtype="float64") / rows for i in range(11)})
    frame.insert(0, "date", index)
    frame["count"] = pd.Series(range(rows), dtype="int64")
    return frame


def _transport(rows: int, calls: int, *, feather: bool) -> tuple[float, float]:
    _rpc.cleanup()
    _rpc._pyarrow.cache_clear()
    if not feather:
        _rpc._pyarrow = lambda: False  # noqa: E731 - the module's flag for the benchmark
        _rpc._state["caps"] = {"arrow": True}
    frame = _table(rows)
    return _timed(lambda: _rpc.call(".gui_echo", frame), calls)


def main() -> int:
    p = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    p.add_argument("--rows", type=int, default=200_000)
    p.add_argument("--calls", type=int, default=5)
    a = p.parse_args()

    _rpc.cleanup()
    start = time.perf_counter()
    _rpc.call(".gui_check")
    cold = time.perf_counter() - start
    warm, warm_max = _timed(lambda: _rpc.call(".gui_check"), a.calls)
    print(f"R call:  cold {cold:.2f}s | warm median {warm * 1000:.0f}ms, max {warm_max * 1000:.0f}ms")

    caps = _rpc.caps()
    print(f"caps:    arrow={caps.get('arrow')} pyarrow={_rpc._pyarrow()}")
    if caps.get("arrow") and _rpc._pyarrow():
        fe, fe_max = _transport(a.rows, a.calls, feather=True)
        csv, csv_max = _transport(a.rows, a.calls, feather=False)
        print(f"table:   {a.rows:,} rows x 13 columns")
        print(f"  feather median {fe * 1000:.0f}ms, max {fe_max * 1000:.0f}ms")
        print(f"  csv     median {csv * 1000:.0f}ms, max {csv_max * 1000:.0f}ms")
        if fe > 0:
            print(f"  csv/feather {csv / fe:.1f}x")
    else:
        print("table:   feather skipped (arrow or pyarrow absent)")
    _rpc.cleanup()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
