"""Step 1's parameter box: backend, split, budget, and seed."""

from __future__ import annotations

from PySide6 import QtCore as Qc
from PySide6 import QtWidgets as Qw

from ._lists import _checked_items
from ._widgets import (
    cfg,
    hint_label,
    make_btn,
    make_checklist,
    make_combo,
    make_form,
    make_spin,
)


class TrainPanelMixin(Qw.QMainWindow):
    def _build_train_box(self) -> Qw.QGroupBox:
        box = Qw.QGroupBox("Train model")
        form = self._train_form = make_form(box)
        self.backend_combo = make_combo(
            ("lightgbm", "h2o"),
            on_change=self._train_backend_changed,
            tip="lightgbm = LightGBM with random hyperparameter search (fast, default).\nh2o = H2O AutoML search (uses the search models below; needs Java and the h2o R package).",
        )
        form.addRow("Backend", self.backend_combo)

        self.split_combo, self._split_label = (
            make_combo(
                ("random", "ts", "month_ts", "season_ts"), tip="How the train/test split is drawn."
            ),
            Qw.QLabel("Split method"),
        )
        self.train_fraction_spin, self._train_fraction_label = (
            make_spin(0.1, 0.95, 0.75, step=0.05, double=True),
            Qw.QLabel("Training fraction"),
        )
        self.budget_spin, self._budget_label = (
            make_spin(1, 500, 20, tip="Random hyperparameter-search trials (LightGBM backend)."),
            Qw.QLabel("Search trials"),
        )
        self._budget_values, self._prev_backend = {"h2o": 5, "lightgbm": 20}, "lightgbm"

        self.estimator_list = make_checklist(
            max_h=96,
            tip="H2O AutoML algorithms to search over (include_algos), within the model bound.\nGBM is the fastest and usually sufficient; tick more to widen the search.",
        )
        for name, tip in (
            ("GBM", "Gradient boosting machine (default, fast)"),
            ("DRF", "Distributed random forest (+ extremely randomised trees)"),
            ("GLM", "Generalised linear model (elastic net)"),
            ("DeepLearning", "Feed-forward neural network"),
            ("XGBoost", "XGBoost (not available on Apple-Silicon H2O builds)"),
            ("StackedEnsemble", "Ensemble of the other models (needs ≥ 2 base models)"),
        ):
            item = Qw.QListWidgetItem(name)
            item.setFlags(item.flags() | Qc.Qt.ItemFlag.ItemIsUserCheckable)
            cfg(
                item,
                check_state=Qc.Qt.CheckState.Checked
                if name == "GBM"
                else Qc.Qt.CheckState.Unchecked,
                tool_tip=tip,
            )
            self.estimator_list.addItem(item)
        self._estimator_label, self.seed_spin, self._seed_label = (
            Qw.QLabel("Algorithms"),
            make_spin(0, 2_147_483_647, 7_654_321),
            Qw.QLabel("Seed"),
        )
        self.train_cores, self._train_cores_label = (
            make_spin(
                0,
                64,
                0,
                special="auto",
                tip="CPU threads for model training & walk-forward CV.\nauto: LightGBM uses available cores (up to 8); FLAML uses cpu_count − 1 (up to 8).",
            ),
            Qw.QLabel("CPU cores"),
        )
        self.train_button = make_btn(
            "▶  Train model",
            self._run_train,
            primary=True,
            shortcut="Ctrl+Return",
            tip="Prepare the data and train the machine-learning model.\nEverything below needs a trained model.",
        )
        self.train_hint = hint_label("Open data to train the model.", small=True)
        self.cv_folds_spin, self._cv_folds_label = (
            make_spin(
                2,
                10,
                5,
                tip="Walk-forward folds. Each fold trains on all data before its test block\nand scores the block after it, so no future hour is ever in training.",
            ),
            Qw.QLabel("CV folds"),
        )
        self.lgb_rounds, self._lgb_rounds_label = (
            make_spin(
                50,
                20_000,
                400,
                tip="Boosting rounds for the final LightGBM fit (num_boost_round). Early stopping may end it sooner.",
            ),
            Qw.QLabel("LGB rounds"),
        )
        self.lgb_early, self._lgb_early_label = (
            make_spin(
                0,
                500,
                30,
                tip="Rounds without improvement before a LightGBM fit stops (0: no early stopping). 30 is the project protocol.",
            ),
            Qw.QLabel("LGB early stop"),
        )
        self.lgb_cv_folds, self._lgb_cv_label = (
            make_spin(
                2,
                10,
                5,
                tip="Folds the LightGBM hyperparameter search cross-validates on. Separate from the walk-forward CV below, which scores the chosen form.",
            ),
            Qw.QLabel("LGB search folds"),
        )
        self.cv_button = make_btn(
            "▶  Walk-forward CV",
            self._run_cv,
            primary=True,
            tip="Retrain on expanding windows and score each future block.\nChecks the single split's R² against future-ordered evidence.\nNeeds a trained model, and takes that training time once per fold.",
        )

        for row in (
            (self._split_label, self.split_combo),
            (self._train_fraction_label, self.train_fraction_spin),
            (self._budget_label, self.budget_spin),
            (self._estimator_label, self.estimator_list),
            (self._seed_label, self.seed_spin),
            (self._train_cores_label, self.train_cores),
            self.train_button,
            self.train_hint,
            (self._cv_folds_label, self.cv_folds_spin),
            (self._lgb_rounds_label, self.lgb_rounds),
            (self._lgb_early_label, self.lgb_early),
            (self._lgb_cv_label, self.lgb_cv_folds),
            self.cv_button,
        ):
            form.addRow(*row) if isinstance(row, tuple) else form.addRow(row)
        for w in (
            self.lgb_rounds,
            self.lgb_early,
            self.lgb_cv_folds,
            self._lgb_rounds_label,
            self._lgb_early_label,
            self._lgb_cv_label,
        ):
            w.setVisible(False)

        self._estimator_label.setVisible(False)  # lightgbm first: no search space to pick
        self.estimator_list.setVisible(False)
        return box

    def _train_backend_changed(self, backend: str) -> None:
        """The budget row means model count for H2O, search trials for LightGBM; the
        algorithm checklist only applies to H2O's AutoML search."""
        for w in (
            self._lgb_rounds_label,
            self.lgb_rounds,
            self._lgb_early_label,
            self.lgb_early,
            self._lgb_cv_label,
            self.lgb_cv_folds,
        ):
            w.setVisible(backend == "lightgbm")
        self._budget_values[self._prev_backend] = self.budget_spin.value()
        self._prev_backend = backend
        if backend == "h2o":
            # A model count trains each model to convergence (reproducible); the 600 s
            # cap is a safety valve for a record where one model is very slow.
            self._budget_label.setText("Search models")
            cfg(
                self.budget_spin,
                range=(1, 100),
                suffix="",
                tool_tip="H2O AutoML models to train (max_models; Stacked Ensembles not counted).\nThe run stops at this many models, or at the 600 s safety cap.",
                value=self._budget_values.get(backend, 5),
            )
        else:
            self._budget_label.setText("Search trials")
            cfg(
                self.budget_spin,
                range=(1, 500),
                suffix="",
                tool_tip="Random hyperparameter-search trials (LightGBM backend).",
                value=self._budget_values.get(backend, 20),
            )
        is_h2o = backend == "h2o"
        self._estimator_label.setVisible(is_h2o)
        self.estimator_list.setVisible(is_h2o)

    def _selected_estimators(self) -> list[str]:
        return _checked_items(self.estimator_list)

    def _model_config(self, backend: str | None = None) -> dict:
        current = self.backend_combo.currentText()
        backend = backend or current
        budget = (
            self.budget_spin.value()
            if backend == current
            else self._budget_values.get(backend, 5 if backend == "h2o" else 20)
        )
        if backend == "h2o":
            return {
                "max_models": budget,
                "max_runtime_secs": 600,
                "include_algos": self._selected_estimators() or ["GBM"],
            }
        if backend == "lightgbm":
            return {
                "n_trials": budget,
                "cv_folds": self.lgb_cv_folds.value(),
                "nrounds": self.lgb_rounds.value(),
                "early_stopping_rounds": self.lgb_early.value(),
            }
        return {}
