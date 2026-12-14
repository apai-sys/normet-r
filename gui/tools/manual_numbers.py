"""The numbers the manual quotes, derived from one walk's results.

Each function takes the frames or result objects the window already holds and
records the book's keys in a :class:`ledger.Ledger`. The formatting lives here,
beside the derivation, so a walk site names only the result it just produced.
``gui/tests/test_ledger.py`` pins these against small synthetic frames.
"""

from __future__ import annotations

import re
from typing import Any

from ledger import Ledger


def fixed(value: Any, places: int) -> str:
    """``value`` to *places* decimals, without a negative zero."""
    text = f"{float(value):.{places}f}"
    return text[1:] if text.startswith("-") and float(text) == 0 else text


def dollars(value: Any, places: int) -> str:
    return f"${fixed(value, places)}$"


def ugm(value: Any, places: int) -> str:
    return f"{fixed(value, places)}~\\ugm{{}}"


def percent(value: Any) -> str:
    return f"{round(float(value))}\\,\\%"


def comma(value: Any) -> str:
    return f"{int(value):,}"


def _row(stats: Any, name: str) -> Any:
    frame = stats
    if "set" not in getattr(frame, "columns", []):
        frame = frame.reset_index()
        for candidate in ("index", "level_0"):
            if candidate in frame.columns:
                frame = frame.rename(columns={candidate: "set"})
                break
    if "set" not in frame.columns:
        raise ValueError(f"statistics have no 'set' column: {list(getattr(stats, 'columns', []))}")
    for _, row in frame.iterrows():
        if str(row["set"]).strip().lower() == name:
            return row
    raise ValueError(f"statistics have no {name!r} row: {sorted(map(str, frame['set']))}")


def record_training(ledger: Ledger, stats: Any) -> None:
    """The Model tab's fit table: the rows' sizes and the test fit the text quotes."""
    train, test = _row(stats, "training"), _row(stats, "testing")
    vals = {
        "train_n": (int(train["n"]), comma(train["n"])),
        "train_r2": (float(train["R2"]), fixed(train["R2"], 3)),
        "test_n": (int(test["n"]), comma(test["n"])),
        "test_r2": (float(test["R2"]), fixed(test["R2"], 3)),
        "test_rmse": (float(test["RMSE"]), fixed(test["RMSE"], 2)),
    }
    for key, (value, text) in vals.items():
        ledger.record(key, value, text)


def record_monthly(ledger: Ledger, frame: Any) -> None:
    """The normalise page's monthly means: the table, the Feb-Apr drop, March's gap."""
    monthly = frame[["observed", "normalised"]].resample("MS").mean()
    obs = [float(v) for v in monthly["observed"]]
    norm = [float(v) for v in monthly["normalised"]]
    ledger.record("obs", obs, " & ".join(fixed(v, 1) for v in obs))
    ledger.record("norm", norm, " & ".join(fixed(v, 1) for v in norm))
    diff = float((frame["normalised"] - frame["observed"]).mean())
    ledger.record("norm_diff", diff, dollars(diff, 2))

    def month(number: int, column: str) -> float:
        rows = monthly[monthly.index.month == number]
        if rows.empty:
            raise ValueError(f"the record has no month {number} for the manual's Feb-Apr sentence")
        return float(rows[column].iloc[0])

    feb_n, apr_n = month(2, "normalised"), month(4, "normalised")
    feb_o, apr_o = month(2, "observed"), month(4, "observed")
    drop_n, drop_o = feb_n - apr_n, feb_o - apr_o
    ledger.record("feb_apr_norm", drop_n, ugm(drop_n, 1))
    ledger.record("feb_apr_pct", 100.0 * drop_n / feb_n, percent(100.0 * drop_n / feb_n))
    ledger.record("feb_apr_obs", drop_o, ugm(drop_o, 1))
    march = month(3, "normalised") - month(3, "observed")
    ledger.record("mar_cleaner", march, fixed(march, 1))


def record_emission(ledger: Ledger, frame: Any) -> None:
    """The emission decomposition's baseline and its four time-scale sigmas.

    R names the components after the time features they stand for: the trend is
    ``date_unix``, the seasonal cycle ``day_julian``, the weekly ``weekday`` and
    the diurnal ``hour``; ``emi_total`` is their sum with ``emi_base`` and
    ``emi_noise``.
    """
    base = float(frame["emi_base"].iloc[0])
    ledger.record("emi_base", base, fixed(base, 1))
    for key, column in (
        ("emi_trend", "date_unix"),
        ("emi_season", "day_julian"),
        ("emi_diurnal", "hour"),
        ("emi_weekly", "weekday"),
    ):
        sigma = float(frame[column].std())
        ledger.record(key, sigma, fixed(sigma, 2))


def _norm(name: Any) -> str:
    return re.sub(r"[^a-z0-9]+", "", str(name).lower())


def _group_column(frame: Any, label: str, keywords: tuple[str, ...]) -> str:
    """The decomposition column for a group, by its label or a word in it."""
    columns = [str(c) for c in frame.columns]
    for column in columns:
        if column == label:
            return column
    wanted = _norm(label)
    for column in columns:
        if _norm(column) == wanted:
            return column
    for column in columns:
        folded = _norm(column)
        if any(word in folded for word in keywords):
            return column
    raise ValueError(f"no column for group {label!r} in {columns}")


#: The manual's names for the four groups the walk's group editor suggests.
MET_GROUPS = {
    "met_wind": ("Wind", ("wind", "ws", "wd")),
    "met_thermo": ("Temperature and humidity", ("temp", "humid", "thermo")),
    "met_mixing": ("Boundary layer and pressure", ("bound", "press", "mix", "blh")),
    "met_sky": ("Sky and rain", ("sky", "rain", "cloud", "radiat")),
}


def record_met(ledger: Ledger, frame: Any) -> None:
    """The meteorological decomposition's total and its four group sigmas."""
    total = float(frame["met_total"].std())
    ledger.record("met_total", total, fixed(total, 2))
    for key, (label, keywords) in MET_GROUPS.items():
        column = _group_column(frame, label, keywords)
        sigma = float(frame[column].std())
        ledger.record(key, sigma, fixed(sigma, 2))


def record_multiscale(ledger: Ledger, result: dict[str, Any]) -> None:
    """The fastest detail band's sigma, the multiscale caption's number."""
    band = result.get("D_fast")
    if band is None or not len(band):
        raise ValueError("the multiscale result has no D_fast band")
    sigma = float(band.std())
    ledger.record("ms_fast", sigma, fixed(sigma, 1))


def record_uncertainty(ledger: Ledger, unc: Any) -> None:
    """The uncertainty page's median shares and median total variance."""
    summary = unc.summary().set_index("source")
    shares = {
        key: float(summary.loc[source, "pct_median"])
        for key, source in (("unc_w", "weather"), ("unc_i", "interaction"), ("unc_m", "model"))
    }
    for key, share in shares.items():
        ledger.record(key, 100.0 * share, str(round(100.0 * share)))
    total = float(summary.loc["total", "var_median"])
    ledger.record("unc_total", total, fixed(total, 1))


def record_scm(ledger: Ledger, diagnostics: dict[str, Any]) -> None:
    """The synthetic control's post-cutoff effect."""
    att = float(diagnostics["att"])
    ledger.record("scm_att", att, fixed(att, 2))
