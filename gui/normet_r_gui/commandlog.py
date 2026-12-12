"""What the window did, written as the normet R calls that do the same.

Every action that decides a result -- opening a table, training, normalising,
decomposing, a rolling run, partial dependence -- is recorded as the R call that
performs it, so an analysis done by clicking can be repeated, changed and handed on as
an R script.

This is the R window's own module (normet-py's writes Python; ``tools/vendor_py_gui.py``
does not copy it over this one), with the same entries and the same interface. An entry
is written from the call the window actually made, once its task succeeded: the task's
function is run with :func:`._rpc.capture` on, so the R call it would send -- the
function and its arguments, named as R names them -- is recorded instead of made. The
tables and the model the window passes are named as the script names them (``df``,
``df_prep``, ``model``). Where the window did something no call expresses (a table
from the Data Studio, held only in memory), the entry says so in a note instead of a
line that would quietly do something else.
"""

from __future__ import annotations

import datetime
import json
import math
import os
import re
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass, field
from typing import Any

import numpy as np
import pandas as pd

#: Width the generated code wraps at.
WIDTH = 88

#: The line every script starts its calls with.
LIBRARY = "library(normet)"

_SYNTACTIC = re.compile(r"^[A-Za-z][A-Za-z0-9._]*$|^\.[A-Za-z._][A-Za-z0-9._]*$")


def _name(key: Any) -> str:
    """A list element's name as R reads it: backquoted where it is not syntactic."""
    key = str(key)
    return key if _SYNTACTIC.match(key) else "`" + key.replace("`", "\\`") + "`"


def literal(value: Any) -> str:
    """An R literal for a parameter value, exact enough to re-run."""
    if value is None:
        return "NULL"
    if isinstance(value, (np.bool_, bool)):
        return "TRUE" if value else "FALSE"
    if isinstance(value, np.integer):
        value = int(value)
    if isinstance(value, np.floating):
        value = float(value)
    if isinstance(value, int):
        return str(value)
    if isinstance(value, float):
        if math.isnan(value):
            return "NA"
        if math.isinf(value):
            return "-Inf" if value < 0 else "Inf"
        # 12 digits keep every value a person types and drop the float noise.
        short = round(value, 12)
        return str(int(short)) if short == int(short) and abs(short) < 1e15 else repr(short)
    if isinstance(value, (pd.Timestamp, datetime.datetime, datetime.date)):
        return json.dumps(str(value))
    if isinstance(value, str):
        return json.dumps(value, ensure_ascii=False)
    if isinstance(value, np.ndarray):
        value = value.tolist()
    if isinstance(value, Mapping):
        return "list(" + ", ".join(f"{_name(k)} = {literal(v)}" for k, v in value.items()) + ")"
    if isinstance(value, (list, tuple)):
        items = list(value)
        if all(v is None or isinstance(v, (str, bool, int, float, np.generic)) for v in items):
            return "c(" + ", ".join(literal(v) for v in items) + ")"
        return "list(" + ", ".join(literal(v) for v in items) + ")"
    return json.dumps(str(value), ensure_ascii=False)


def call(
    target: str | None,
    name: str,
    positional: Sequence[str] = (),
    keywords: Sequence[tuple[str, str]] = (),
) -> str:
    """``target <- name(positional, keyword = …)``, wrapped under the open bracket."""
    args = list(positional) + [f"{k} = {v}" for k, v in keywords]
    head = f"{target} <- {name}(" if target else f"{name}("
    one = head + ", ".join(args) + ")"
    if len(one) <= WIDTH or len(args) < 2:
        return one
    pad = " " * len(head)
    lines: list[str] = []
    current = head + args[0] + ("," if len(args) > 1 else ")") + " "
    for i, arg in enumerate(args[1:], start=1):
        piece = arg + ("," if i < len(args) - 1 else ")")
        if len(current) + len(piece) + 1 > WIDTH:
            lines.append(current.rstrip())
            current = pad
        current += piece + " "
    lines.append(current.rstrip())
    return "\n".join(lines)


@dataclass
class Entry:
    """One action: its heading, the code that repeats it, and what the code leaves out."""

    title: str
    code: str
    notes: tuple[str, ...] = ()
    imports: tuple[str, ...] = ()  # whole lines this entry needs first (library(...))
    when: str = ""

    def text(self) -> str:
        """The entry as the panel shows it: heading, notes, code."""
        head = f"# {self.when}  {self.title}" if self.when else f"# {self.title}"
        return "\n".join([head, *(f"#   {n}" for n in self.notes), self.code])


@dataclass
class CommandLog:
    """The session's actions in order, as a panel listing and as a runnable script."""

    entries: list[Entry] = field(default_factory=list)

    def __len__(self) -> int:
        return len(self.entries)

    def add(self, entry: Entry | None) -> Entry | None:
        """Record *entry* (None is ignored, so a caller may hand over what it has)."""
        if entry is None:
            return None
        if not entry.when:
            entry.when = datetime.datetime.now().strftime("%H:%M:%S")
        self.entries.append(entry)
        return entry

    def clear(self) -> None:
        self.entries.clear()

    def text(self) -> str:
        """What the panel shows."""
        if not self.entries:
            return (
                "# Nothing yet. Open a table and run a step: every action appears here as\n"
                "# the normet call that repeats it, and Save as Script… writes them out."
            )
        return "\n\n".join(e.text() for e in self.entries)

    def script(self, *, title: str = "") -> str:
        """The log as a file that runs (``Rscript session.R``): a header, the libraries
        it needs, the entries."""
        imports: list[str] = [LIBRARY]
        for e in self.entries:
            imports += [i for i in e.imports if i not in imports]
        try:
            from .nm import __version__ as version
        except Exception:  # pragma: no cover
            version = "?"
        when = datetime.datetime.now().strftime("%Y-%m-%d %H:%M")
        head = [
            "# " + (title or "A normet session") + ".",
            "#",
            f"# Written by normet {version} (R) on {when}, from the window's command log.",
            "# Every command is the call behind one action, in the order they were taken;",
            "# running this file (Rscript, or source() in R) repeats the analysis.",
        ]
        body = "\n\n".join(e.text() for e in self.entries)
        return "\n".join([*head, "", *imports, "", body]) + "\n"


# -- the window's actions, as entries -------------------------------------------------------
def open_table(path: str, zone: str | None = None) -> Entry:
    """A table file read as the window reads one (``nm_read_time_series``): its times
    found, parsed and named 'date', and put on UTC from ``zone``."""
    kw = [("zone", literal(zone))] if zone and zone.upper() != "UTC" else []
    return Entry("Open data", call("df", "nm_read_time_series", [literal(path)], kw))


def attach_table(
    path: str,
    zone: str | None = None,
    columns: Sequence[str] = (),
    exclude_lines: Sequence[str] = (),
) -> Entry:
    """Meteorology read from its own table and joined to ``df`` by timestamp, as the
    Data tab's Attach meteorology… does: the named columns, left-joined on 'date'.
    Where rows are left out, the exclusion is applied again so ``df_kept`` is the
    attached table without them."""
    call_ = f"met <- nm_read_time_series({literal(path)}"
    call_ += f", zone = {literal(zone)})" if zone and zone.upper() != "UTC" else ")"
    cols = [str(c) for c in columns]
    call_ += (
        "\nmet <- met[!duplicated(met$date), ]\n"
        f"df <- merge(df, met[, c('date', {literal(cols)}), drop = FALSE], by = 'date', all.x = TRUE)"
    )
    notes = [f"columns attached: {', '.join(cols)}"]
    if exclude_lines:
        call_ += "\n" + exclude(exclude_lines).code
        notes.append("The rows left out were applied to the attached table again.")
    return Entry(
        f"Attach meteorology — {os.path.basename(path)}",
        call_,
        notes=tuple(notes),
    )


def load_example(example: Any = None) -> Entry:
    """An example as the window loads one (``._examples.EXAMPLES``); the synthetic site
    where none is named. The synthetic site is made by the window (in Python): the
    script reads it from a CSV the user saves."""
    if example is None:
        from ._examples import EXAMPLES

        example = EXAMPLES["synthetic"]
    if example.key == "synthetic":
        return Entry(
            "Load example data",
            'df <- nm_read_time_series("<the example table, saved as CSV>")  # replace with its path',
            notes=(
                "The synthetic site is made by the window, not by an R function.",
                "Save it as CSV (Data tab → Export result CSV) and read it here.",
            ),
        )
    return Entry(f"Load example: {example.title}", example.code, imports=example.imports)


def exclude(lines: Sequence[str]) -> Entry:
    """The rows the Data tab's Exclude box leaves out of every step: the table as loaded
    (``df``) without them, as ``df_kept`` -- which the steps after it read. Cleared, every
    row is kept again."""
    if not lines:
        return Entry("Keep every row", "df_kept <- df", notes=("The Exclude box was cleared.",))
    from ._data_tab import parse_exclusions

    spans = parse_exclusions(lines)
    conds = "\n  | ".join(
        f'(df$date >= as.POSIXct({literal(str(a))}, tz = "UTC") & '
        f'df$date <= as.POSIXct({literal(str(b))}, tz = "UTC"))'
        for a, b in spans
    )
    return Entry(
        "Leave rows out",
        f"left_out <- (\n  {conds}\n)\ndf_kept <- df[!left_out, , drop = FALSE]",
        notes=tuple(f"left out: {line}" for line in lines),
    )


def from_memory(label: str) -> Entry:
    """A table the window was handed in memory (the Data Studio's), which no call reads."""
    return Entry(
        f"Table from {label}",
        'df <- nm_read_time_series("<the table, saved as CSV>")  # replace with its path',
        notes=(
            "This table was handed to the window in memory, not read from a file.",
            "Save it as CSV where it was made (Data Studio → Save CSV) and read it here.",
        ),
    )


#: The window's tasks, by their function's name: (title, what the R result is assigned
#: to, the lines that follow it). The R call itself is the one the function makes.
_KNOWN: dict[str, tuple[str, str, tuple[str, ...]]] = {
    "build_model": ("Train model", "res", ("df_prep <- res$df_prep", "model <- res$model")),
    "normalise": ("Normalise", "normalised", ()),
    "decompose": ("Decompose", "decomposition", ()),
    "rolling": ("Rolling normalisation", "rolled", ()),
    "pdp": ("Partial dependence", "pd_values", ()),
    "trend_call": ("Trend analysis", "trend_result", ()),
    "trend_breaks_call": ("Segmented trend analysis", "trend_result", ()),
    "events_call": ("Find events", "scores, events", ()),
    "decompose_uncertainty": ("Uncertainty decomposition", "uncertainty", ()),
    "normet_r_gui._run_analyse.normalise_ox_frame": ("Normalise (Ox–NOx)", "normalised", ()),
    "normet_r_gui._run_analyse.normalise_regime_frame": ("Normalise (regime)", "normalised", ()),
    "normet_r_gui._run_analyse.dml_normalise_frame": ("Normalise (DML)", "normalised", ()),
    "normet_r_gui._run_analyse.world_model_frame": ("Normalise (world model)", "normalised", ()),
    "normet_r_gui._run_analyse.separability_call": ("Separability check", "diagnostics", ()),
    "normet_r_gui._run_analyse.normalise_path_frame": ("Normalise (path conditional)", "normalised", ()),
    "normet_r_gui._run_analyse.normalise_tracer_frame": ("Normalise (tracer ratio)", "normalised", ()),
    "normet_r_gui._run_analyse.simex_deweather_frame": ("Normalise (SIMEX EIV)", "normalised", ()),
    "normet_r_gui._run_analyse.mediation_audit_call": ("Thermal mediation audit", "mediation_audit", ()),
    "normet_r_gui._run_analyse.diurnal_eiv_audit_call": ("Diurnal EIV audit", "eiv_audit", ()),
    "normet_r_gui._run_analyse.fuse_blh_call": ("Fuse latent BLH", "fused_blh", ()),
    "normet_r_gui._run_analyse.jepa_events_call": ("Events (latent)", "events", ()),
    "normet_r_gui._run_analyse.shapley_interactions_frame": ("Shapley interactions", "interactions", ()),
    "normet_r_gui.network_window.network_call": ("Fit the network", "network", ()),
}


#: Each result's figure, drawn with the R package's ggplot2 functions (the window draws
#: its own with matplotlib): the R that makes it, and whether it takes the table the
#: model was trained on (``data =``, for the observed series or each variable's deciles).
_FIGURES: dict[str, tuple[str, str, bool]] = {
    "normalise": ("fig_normalise", "nm_plot_normalise(normalised)", False),
    "decompose": ("fig_decomposition", "nm_plot_decomposition_stack(decomposition)", False),
    "rolling": ("fig_rolled", "nm_plot_rolling(rolled", True),
    "pdp": ("fig_pd", "nm_plot_pdp_grid(pd_values", True),
}


def band(quantiles: Sequence[float] | None) -> str:
    """``nm_plot_normalise``'s band from the widest of the quantiles asked for (R names
    them ``q050``, ``q950``), as its arguments; empty for fewer than two."""
    qs = sorted({float(q) for q in quantiles or ()})
    if len(qs) < 2:
        return ""
    low, high = (f"q{round(q * 1000):03d}" for q in (qs[0], qs[-1]))
    return f", ci_low = {literal(low)}, ci_high = {literal(high)}"


def _figure(name: str, table: str, kwargs: Mapping[str, Any]) -> str:
    """The lines that draw a result: its figure assigned, then printed where R is
    interactive (the console, RStudio's source()) -- not under Rscript, which would
    leave an Rplots.pdf, nor where the window runs the script back. *table* is the name
    of the table the task ran on, given to the figures that take it (empty where it has
    none); *kwargs* the R call's arguments."""
    fig, code, takes_data = _FIGURES[name]
    if takes_data:
        code += f", data = {table})" if table else ")"
    elif name == "normalise":
        quantiles = kwargs.get("return_quantiles")
        code = code[:-1] + band(quantiles if isinstance(quantiles, (list, tuple)) else ()) + ")"
    return f"{fig} <- {code}\nif (interactive()) print({fig})"


def _r_calls(fn: Callable[..., Any], args: Sequence[Any], kwargs: dict[str, Any], *, all_calls: bool) -> list:
    """The R calls ``fn(*args, **kwargs)`` makes, recorded and not made: the first only
    (the task stops there), or with *all_calls* every one, each answered with an empty
    table (a helper that calls R several times runs through)."""
    from . import _rpc

    answer = (lambda: pd.DataFrame()) if all_calls else None
    with _rpc.capture(answer) as calls:
        try:
            fn(*args, **kwargs)
        except _rpc.Captured:
            pass
        except Exception:  # noqa: BLE001 - what the empty answers make of it is no matter
            if not all_calls:
                return []
    return calls


def _render(names: Sequence[tuple[Any, str]], notes: list[str]) -> Callable[[Any], str]:
    def render(value: Any) -> str:
        for obj, name in names:
            if value is obj:
                # normet-py's ``normalised['normalised']`` is R's ``normalised$normalised``.
                return re.sub(r"\['([^']+)'\]", r"$\1", name)
        if isinstance(value, (pd.DataFrame, pd.Series)) or (
            hasattr(value, "__dict__") and not isinstance(value, type)
        ):
            notes.append(f"An object the window held ({type(value).__name__}) is not named here.")
            return "NULL  # " + type(value).__name__
        return literal(value)

    return render


def _code(r_call: tuple[str, tuple[Any, ...], dict[str, Any]], target: str, render: Callable[[Any], str]) -> str:
    fn, args, kwargs = r_call
    keywords = [(k, render(v)) for k, v in kwargs.items() if k != "verbose"]
    return call(target, fn, [render(a) for a in args], keywords)


def task(
    fn: Callable[..., Any],
    args: Sequence[Any],
    kwargs: dict[str, Any],
    names: Sequence[tuple[Any, str]],
) -> Entry | None:
    """The entry for a task the window ran: the R call ``fn(*args, **kwargs)`` makes.

    *names* pairs each object the window holds (its tables, its model, a series of a
    result) with the name the script gives it; an argument found there is written as
    that name, by identity. A function the log does not know (nothing but the calls
    above decide a result) gives None.
    """
    name = getattr(fn, "__name__", "")
    notes: list[str] = []
    render = _render(names, notes)
    if name == "compute_multiscale":
        calls = [c for c in _r_calls(fn, args, kwargs, all_calls=True) if c[0] == "nm_rolling"]
        if not calls:
            return None
        lines = [_code(c, f"rolled_{c[2].get('window_days', i)}", render) for i, c in enumerate(calls)]
        notes.insert(
            0,
            "The bands are differences of these rolling means (the window's own helper).",
        )
        return Entry("Multi-scale decomposition", "\n".join(lines), notes=tuple(dict.fromkeys(notes)))
    if name == "events_call":
        # The window builds a series out of the table it holds and scores it twice,
        # once per call: the script reads that table's column instead (R reads a
        # frame's value_col itself, and "long-term" as the separated component the
        # note spells out). Written from what the task was started with, not by
        # capture: the two calls are fixed, and the window's test runs the task on
        # stand-ins that make no R call to capture.
        frame, column = args[0], args[1]
        method = literal(kwargs.get("method", "iqr"))
        seed = literal(kwargs.get("seed", 7654321))
        at = [("value_col", literal(column)), ("method", method)]
        lines = [
            call("scores", "nm_anomaly_scores", [render(frame)], [*at, ("seed", seed)]),
            call(
                "events",
                "nm_detect_events",
                [render(frame)],
                [*at, ("k", literal(kwargs.get("k", 3.0))),
                 ("min_length", literal(kwargs.get("min_length", 1))), ("seed", seed)],
            ),
        ]
        if column == "long-term":
            notes.append(
                "'long-term' is the emission decomposition's separated component "
                "(date_unix + emi_base), computed from the table's own columns."
            )
        return Entry(_KNOWN[name][0], "\n".join(lines), notes=tuple(dict.fromkeys(notes)))
    if name in ("trend_call", "trend_breaks_call"):
        # The window builds a series out of the table it holds: the script reads that
        # table's column instead -- R reads a frame's value_col itself, and
        # "long-term" as the separated component it computes from the table's own
        # columns. The window's constructed series is what the call above would send;
        # the table and the column are what the script has.
        calls = [c for c in _r_calls(fn, args, kwargs, all_calls=False) if c[0].startswith("nm_trend")]
        if not calls:
            return None
        fn_name, _pos, rkwargs = calls[0]
        frame, column = args[0], args[1]
        keywords = [("value_col", literal(column))] + [
            (k, render(v)) for k, v in rkwargs.items() if k != "value_col"
        ]
        if column == "long-term":
            notes.append(
                "'long-term' is the emission decomposition's separated component "
                "(date_unix + emi_base), computed from the table's own columns."
            )
        title, target = _KNOWN[name][0], _KNOWN[name][1]
        return Entry(
            title, call(target, fn_name, [render(frame)], keywords), notes=tuple(dict.fromkeys(notes))
        )
    full = f"{getattr(fn, '__module__', '')}.{name}"
    known = _KNOWN.get(full) or _KNOWN.get(name)
    if known is None:
        return None
    title, target, after = known
    calls = _r_calls(fn, args, kwargs, all_calls=False)
    if not calls or calls[0][0].startswith(".gui_"):
        return None
    lines = [_code(calls[0], target, render), *after]
    if name in _FIGURES:
        positional = calls[0][1]
        table = render(positional[0]) if positional else ""
        lines.append(_figure(name, table if _SYNTACTIC.match(table) else "", calls[0][2]))
    code = "\n".join(lines)
    return Entry(title, code, notes=tuple(dict.fromkeys(notes)))
