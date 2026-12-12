"""Training, walk-forward CV, and the Model tab renderer."""

from __future__ import annotations

import logging
from typing import Any

import pandas as pd
from PySide6 import QtWidgets as Qw

from .nm.utils.columns import is_met
from .nm.viz import style as S

from ._constants import TIME_VARS
from ._lists import _fill_checklist

log = logging.getLogger(__name__)
_STATS_HEADER = {"set": "Subset", "p_level": "Significance"}
_STATS_SET = {"training": "Training", "testing": "Testing", "all": "All"}
_CV_COLUMNS = [
    ("fold", "Fold"),
    ("test_start", "Test starts"),
    ("test_end", "Test ends"),
    ("n_test", "Rows"),
    ("R2", "R2"),
    ("RMSE", "RMSE"),
    ("MB", "MB"),
]


def crps_reference(obs: Any, pred: Any) -> float | None:
    """Point-forecast CRPS reference (MAE), or None on error."""
    try:
        from .nm.analysis import crps_observed

        return float(crps_observed(pred, obs))
    except Exception:
        log.exception("crps_observed failed")
        return None


def _fold_day(value: Any) -> str:
    try:
        stamp = pd.Timestamp(value)
    except (ValueError, TypeError):
        return str(value)[:10]
    return str(value)[:10] if pd.isna(stamp) else stamp.strftime("%Y-%m-%d")


def flaml_search_seconds(trials: int, n_rows: int) -> float:
    """Estimated duration in seconds for a trial-bounded FLAML search."""
    return max(1.0, trials * (0.4 + 3.5e-5 * max(0, int(n_rows))))


def h2o_search_seconds(models: int, n_rows: int) -> float:
    """A rough duration for a model-bounded H2O AutoML run, for the task clock.

    Each model is cross-validated (nfolds=5), so one model costs several fits.
    A wrong estimate only shifts the clock's "~... left" reading; the model count
    and the 600 s cap alone stop the search.
    """
    return min(600.0, models * (2.0 + 5e-5 * max(0, int(n_rows))))


def _fmt_cv(key: str, v: Any) -> str:
    if key in ("test_start", "test_end"):
        return _fold_day(v)
    try:
        return (
            str(int(float(v)))
            if key in ("fold", "n_test")
            else ("—" if pd.isna(f := float(v)) else f"{f:.3f}")
        )
    except (TypeError, ValueError):
        return "—"


def cv_table(folds: pd.DataFrame) -> tuple[list[str], list[list[str]]]:
    """Format walk-forward CV folds into header and string rows."""
    return [lbl for _, lbl in _CV_COLUMNS], [
        [_fmt_cv(k, rec.get(k)) for k, _ in _CV_COLUMNS] for rec in folds.to_dict("records")
    ]


def cv_verdict(folds: pd.DataFrame, holdout_r2: float | None) -> tuple[tuple[str, str], list[str]]:
    """Walk-forward CV verdict comparing fold median R² against the random split."""
    import numpy as np

    r2 = (
        pd.to_numeric(folds["R2"], errors="coerce").dropna()
        if "R2" in folds
        else pd.Series(dtype=float)
    )
    if r2.empty:
        return ("warn", "Walk-forward CV produced no scorable folds — try fewer folds."), []
    med = float(r2.median())
    lines = [f"Across {len(r2)} folds R² ranged {float(r2.min()):.2f} to {float(r2.max()):.2f}."]
    split = None if holdout_r2 is None else float(holdout_r2)
    if split is not None and np.isfinite(split) and split - med > 0.1:
        return (
            "warn",
            f"Walk-forward CV — median fold R² = {med:.2f} against the random split's {split:.2f}: the split flatters the model, trust the folds.",
        ), lines
    if med >= 0.7:
        return (
            "ok",
            f"Walk-forward CV — median fold R² = {med:.2f}: the fit holds on future-ordered folds.",
        ), lines
    if med >= 0.5:
        return (
            "warn",
            f"Walk-forward CV — median fold R² = {med:.2f}: consider more features or more search trials.",
        ), lines
    return (
        "error",
        f"Walk-forward CV — median fold R² = {med:.2f}: on future-ordered folds the fit is poor, revisit features/target.",
    ), lines


@S.styled
def cv_figure(folds: pd.DataFrame, holdout_r2: float | None) -> Any:
    """Bar chart of per-fold R² with CV median and random-split reference lines."""
    import matplotlib.pyplot as plt
    import numpy as np

    r2 = pd.to_numeric(folds["R2"], errors="coerce") if "R2" in folds else pd.Series(dtype=float)
    fig, ax = plt.subplots(figsize=(8, 2.8))
    x = np.arange(len(folds))
    starts = folds["test_start"] if "test_start" in folds else pd.Series(list(range(len(folds))))
    ax.bar(x, np.nan_to_num(r2.to_numpy(dtype=float), nan=0.0), width=0.6, color=S.COMPONENT)
    if len(r2.dropna()):
        ax.axhline(
            float(r2.dropna().median()), color=S.INK, lw=0.8, ls=(0, (4, 3)), label="CV median"
        )
    if holdout_r2 is not None and np.isfinite(float(holdout_r2)):
        ax.axhline(float(holdout_r2), color=S.TERTIARY, lw=1.2, label="Random split")
    ax.set_xticks(x)
    ax.set_xticklabels(
        [_fold_day(v) for v in starts], fontsize=S.SMALL_SIZE, rotation=0 if len(folds) <= 6 else 30
    )
    ax.set_ylabel("R²")
    ax.set_title(f"Walk-forward CV — {len(folds)} folds", loc="center")
    S.grid(ax, axis="y")
    S.legend(ax, loc="upper right")
    return fig


class TrainRunMixin(Qw.QMainWindow):
    def _run_train(self) -> None:
        if not self._check_data():
            return
        from .nm import build_model

        target, features, backend = (
            self.target_combo.currentText(),
            self._selected_features(),
            self.backend_combo.currentText(),
        )
        self._pending_features = features
        self.runner.submit(
            f"train ({backend})",
            build_model,
            self._train_done,
            self._show_error,
            self.df_raw,
            target,
            backend=backend,
            covariates=features + list(TIME_VARS),
            split_method=self.split_combo.currentText(),
            train_fraction=self.train_fraction_spin.value(),
            model_config=self._model_config(backend),
            seed=self.seed_spin.value(),
            n_cores=self._n_cores(self.train_cores),
            verbose=True,
        )
        if backend == "h2o":
            # H2O trains the model count under a 600 s cap: the clock estimates from
            # the count (LightGBM reports its trials from R).
            self.task_clock.expect(h2o_search_seconds(self.budget_spin.value(), len(self.df_raw)))

    def _train_done(self, result: tuple[pd.DataFrame, object]) -> None:
        self.df_prep, self.model = result
        self.trained_features = list(self._pending_features)
        all_cols = self.trained_features + list(TIME_VARS)
        _fill_checklist(self.pdp_vars, all_cols, set(self.trained_features[:4]))
        self._reset_pdp_toggle_buttons()
        self.decom_groups.set_variables([f for f in self.trained_features if f not in TIME_VARS])
        self.param_panel.refit()
        _fill_checklist(
            self.norm_vars,
            all_cols,
            {f for f in self.trained_features if is_met(f)} or set(self.trained_features),
        )
        self._render_model_tab()
        self._sync_enabled()
        self.tabs.setCurrentWidget(self.tab_model)
        self.statusBar().showMessage("Model trained — check its quality, then normalise.")
        log.info("Training finished")

    def _render_model_tab(self) -> None:
        import matplotlib.pyplot as plt
        import numpy as np

        from .nm import ml_predict, modStats

        header, rows = None, None
        try:
            stats = modStats(self.df_prep, self.model).round(3)
            self.results["train"] = stats
            tbl = stats.reset_index() if stats.index.name or stats.index.nlevels > 1 else stats
            header = [_STATS_HEADER.get(str(c), str(c)) for c in tbl.columns]
            rows = [
                [_STATS_SET.get(v, v) if isinstance(v, str) else v for v in row]
                for row in tbl.itertuples(index=False)
            ]
        except Exception:
            log.exception("modStats failed")

        name = S.formula(self.target_combo.currentText())
        test = (
            self.df_prep[self.df_prep["set"] == "testing"]
            if "set" in self.df_prep.columns
            else self.df_prep
        )
        test = self.df_prep if len(test) == 0 else test
        obs, pred = test["value"].to_numpy(), np.asarray(ml_predict(self.model, test))
        ss_tot = float(((obs - obs.mean()) ** 2).sum())
        r2 = 1.0 - float(((obs - pred) ** 2).sum()) / ss_tot if ss_tot > 0 else float("nan")
        rmse = float(np.sqrt(((obs - pred) ** 2).mean()))

        @S.styled
        def _holdout_figure(_df: pd.DataFrame | None = None) -> Any:
            fig, (ax1, ax2) = plt.subplots(
                1, 2, figsize=(8, 3.4), gridspec_kw={"width_ratios": [1, 1.15]}
            )
            lo, hi = min(obs.min(), pred.min()), max(obs.max(), pred.max())
            pad = 0.03 * (hi - lo)
            lims = [lo - pad, hi + pad]
            if len(obs) > 2000:
                S.colorbar(
                    fig,
                    ax1.hexbin(
                        obs,
                        pred,
                        gridsize=45,
                        bins="log",
                        mincnt=1,
                        cmap="Blues",
                        extent=(*lims, *lims),
                        linewidths=0,
                        rasterized=True,
                    ),
                    ax1,
                    label="Count",
                )
            else:
                ax1.scatter(
                    obs, pred, s=5, alpha=0.35, color=S.OBSERVED, edgecolors="none", rasterized=True
                )
            ax1.plot(lims, lims, color=S.INK, lw=0.7, ls=(0, (4, 3)), label="1:1")
            slope = float(np.polyfit(obs, pred, 1)[0]) if len(obs) > 1 else float("nan")
            ax1.text(
                0.97,
                0.04,
                f"n = {len(obs):,}\nslope = {slope:.2f}\nbias = {float((pred - obs).mean()):+.2f}",
                transform=ax1.transAxes,
                ha="right",
                va="bottom",
                fontsize=S.SMALL_SIZE + 0.5,
                color=S.INK,
                linespacing=1.3,
            )
            ax1.set_xlim(lims)
            ax1.set_ylim(lims)
            ax1.set_aspect("equal", adjustable="box")
            ax1.set_xlabel(f"Observed {name} (test set)")
            ax1.set_ylabel(f"Predicted {name}")
            ax1.set_title(f"Parity — R²={r2:.3f}, RMSE={rmse:.2f}")
            S.grid(ax1)
            S.legend(ax1, loc="upper left")
            if (imp := self._feature_importance()) is not None:
                names, vals = imp
                order = np.argsort(vals)[-15:]
                ax2.barh(
                    [names[i] for i in order],
                    [vals[i] for i in order],
                    color=S.COMPONENT,
                    height=0.65,
                )
                ax2.set_title("Feature importance")
                ax2.set_xlabel("Importance")
                S.grid(ax2, axis="x")
                ax2.tick_params(axis="y", length=0)
                for side in ("top", "right"):
                    ax2.spines[side].set_visible(False)
            else:
                ax2.text(
                    0.5,
                    0.5,
                    "Feature importance not available\nfor this backend",
                    ha="center",
                    va="center",
                    color=S.NEUTRAL,
                )
                ax2.axis("off")
            return fig

        verdict = (
            ("ok", f"Good fit — test R² = {r2:.2f}. The normalisation results should be reliable.")
            if r2 >= 0.7
            else (
                "warn",
                f"Moderate fit — test R² = {r2:.2f}. Consider more features or more search trials.",
            )
            if r2 >= 0.5
            else (
                "error",
                f"Poor fit — test R² = {r2:.2f}. Normalised results will be noisy; revisit features/target.",
            )
        )
        lines = [
            f"Backend: {getattr(self.model, 'backend', '?')}   |   features: {len(self.trained_features)}   |   rows: {len(self.df_prep):,}"
        ]
        if (ref := crps_reference(obs, pred)) is not None:
            lines.append(
                f"The point forecast's CRPS reference: {ref:.2f} — a spread forecast must beat this to be worth its spread."
            )
        self._holdout_r2 = float(r2)
        self._model_views = {
            "Holdout": (
                _holdout_figure,
                pd.DataFrame(),
                {
                    "verdict": verdict,
                    "lines": lines,
                    "header": header,
                    "rows": rows,
                    "own_words": True,
                },
            )
        }
        self._show_model_view("Holdout")
        self._log_history("train", f"R2={r2:.3f}")

    def _show_model_view(self, key: str) -> None:
        views: dict = getattr(self, "_model_views", {})
        if len(views) > 1:
            self.tab_model.show_views(views, key, label="View")
        else:
            render, data, kwargs = views[key]
            self.tab_model.show_result(render(data), **kwargs)

    def _run_cv(self) -> None:
        if self.model is None or not self._check_data():
            return
        from .nm import cv_score

        backend = self.backend_combo.currentText()
        self.runner.submit(
            f"walk-forward CV ({backend})",
            cv_score,
            self._cv_done,
            self._show_error,
            self.df_prep,
            "value",
            backend=backend,
            covariates=list(self.trained_features),
            n_splits=self.cv_folds_spin.value(),
            model_config=self._model_config(backend),
            seed=self.seed_spin.value(),
            n_cores=self._n_cores(self.train_cores),
            verbose=True,
        )
        if backend == "h2o":
            # Each fold trains its own model count: the clock expects the run's total.
            self.task_clock.expect(
                h2o_search_seconds(self.budget_spin.value(), len(self.df_prep))
                * self.cv_folds_spin.value()
            )

    def _cv_done(self, folds: pd.DataFrame | None) -> None:
        if folds is None or folds.empty:
            self.notify(
                "Walk-forward CV produced no folds — the record is too short for the number of folds asked for.",
                key="cv-no-folds",
                kind="warn",
            )
            return
        self.cv_folds, holdout = folds, getattr(self, "_holdout_r2", None)
        header, rows = cv_table(folds)
        verdict, lines = cv_verdict(folds, holdout)
        views: dict = getattr(self, "_model_views", {})
        views["Walk-forward CV"] = (
            lambda _df=None: cv_figure(folds, holdout),
            folds,
            {"verdict": verdict, "lines": lines, "header": header, "rows": rows, "own_words": True},
        )
        self._model_views = views
        self._show_model_view("Walk-forward CV")
        self._log_history("cv", f"{len(folds)} folds")
        self.statusBar().showMessage(
            "Walk-forward CV done — the Model tab compares split and folds."
        )

    def _feature_importance(self):
        model, names = self.model, self.trained_features + list(TIME_VARS)
        try:
            if hasattr(model, "feature_importance"):
                vals, fn = (
                    list(model.feature_importance()),
                    list(getattr(model, "feature_names", names)),
                )
                if len(vals) == len(fn):
                    return fn, vals
            automl = getattr(model, "model", model)
            est = getattr(automl, "model", automl)
            if (fi := getattr(est, "feature_importances_", None)) is not None:
                fn = getattr(automl, "feature_names_in_", None)
                fn = list(fn if fn is not None else getattr(est, "feature_names_in_", names))
                if len(fn) == len(fi):
                    return fn, list(fi)
        except Exception:
            pass
        return None

