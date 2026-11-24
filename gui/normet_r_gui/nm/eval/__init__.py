"""The window's benchmark menu: normet-py's ``eval`` package, run on R."""

from __future__ import annotations

from .benchmarks import evaluate_benchmark, make_synthetic_benchmark  # noqa: F401

__all__ = ["evaluate_benchmark", "make_synthetic_benchmark"]
