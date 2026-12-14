"""The manual's numbers, written by ``walk_gui.py`` and read by ``manual_patches.py``.

The books quote this window's own run. The walk records each quoted number while
it drives the workflows; the patches fill the books' ``@key@`` placeholders from
the same record. One JSON file beside the books is the single source:

    {"schema": 1, "source": "...", "numbers": {
        "test_r2": {"value": 0.879, "text": "0.879"}, ...}}

``value`` is what the engine returned (a number or a list), kept for audit;
``text`` is the LaTeX the books quote, written at the recording site where the
unit and the rounding are known. A key with ``value: null`` was bootstrapped
from the books and is not yet instrumented in the walk.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any

SCHEMA = 1


def _plain(value: Any) -> Any:
    """JSON-safe copy: numpy scalars and arrays become Python values, non-finite floats None."""
    if value is None or isinstance(value, (bool, int, str)):
        return value
    if isinstance(value, float):
        return value if math.isfinite(value) else None
    if hasattr(value, "item") and not isinstance(value, (list, tuple, dict)):
        try:
            return _plain(value.item())
        except (TypeError, ValueError):
            pass
    if isinstance(value, (list, tuple)):
        return [_plain(v) for v in value]
    if isinstance(value, dict):
        return {str(k): _plain(v) for k, v in value.items()}
    return str(value)


class Ledger:
    """The numbers one walk recorded, and the file it is written to."""

    def __init__(self, path: str | Path, *, source: str = "") -> None:
        self.path = Path(path)
        self.source = source
        self.numbers: dict[str, dict[str, Any]] = {}
        self.partial = False

    def record(self, key: str, value: Any, text: str | None = None) -> None:
        entry: dict[str, Any] = {"value": _plain(value)}
        if text is not None:
            entry["text"] = str(text)
        self.numbers[key] = entry

    def has(self, key: str) -> bool:
        return key in self.numbers

    def write(self) -> Path:
        self.path.parent.mkdir(parents=True, exist_ok=True)
        data = {
            "schema": SCHEMA,
            "source": self.source,
            "partial": self.partial,
            "numbers": dict(sorted(self.numbers.items())),
        }
        self.path.write_text(
            json.dumps(data, indent=2, ensure_ascii=False, allow_nan=False) + "\n",
            encoding="utf-8",
        )
        return self.path

    @classmethod
    def load(cls, path: str | Path) -> Ledger:
        path = Path(path)
        data = json.loads(path.read_text(encoding="utf-8"))
        if data.get("schema") != SCHEMA:
            raise ValueError(f"{path}: ledger schema {data.get('schema')!r}, expected {SCHEMA}")
        ledger = cls(path, source=str(data.get("source", "")))
        ledger.partial = bool(data.get("partial", False))
        numbers = data.get("numbers")
        if not isinstance(numbers, dict):
            raise ValueError(f"{path}: 'numbers' is not an object")
        for key, entry in numbers.items():
            if not isinstance(entry, dict) or ("text" not in entry and "value" not in entry):
                raise ValueError(f"{path}: number {key!r} has neither text nor value")
            ledger.numbers[str(key)] = dict(entry)
        return ledger

    def texts(self) -> dict[str, str]:
        """Each key's LaTeX text; a number recorded without text is formatted plainly."""
        out: dict[str, str] = {}
        for key, entry in self.numbers.items():
            if "text" in entry:
                out[key] = str(entry["text"])
            elif entry.get("value") is not None:
                out[key] = _plain_text(entry["value"])
        return out

    def missing(self, keys: Any) -> list[str]:
        return sorted(set(keys) - set(self.numbers))


def _plain_text(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:g}"
    if isinstance(value, (list, tuple)):
        return ", ".join(_plain_text(v) for v in value)
    return str(value)
