"""What this window does differently from normet-py's, as patches to its copied modules.

``PATCHES[file]`` is a list of ``(label, old, new)``: ``old`` must occur exactly once in
the copied file (imports already pointed at ``nm``), and is replaced by ``new``. See
``vendor_py_gui.py``. Each is here because the window runs the R package: its backends
are lightgbm and H2O (normet-py's flaml and Chronos-2 have no R counterpart), it keeps
its settings and its catalogue of Chinese texts beside normet-py's, and it says R where
normet-py says Python.
"""

PATCHES: dict[str, list[tuple[str, str, str]]] = {}


def patch(file: str, label: str, old: str, new: str) -> None:
    PATCHES.setdefault(file, []).append((label, old, new))


# -- the language: this window's settings and its own texts ------------------------------
patch(
    "uilang.py",
    "catalogue",
    """        from . import ui_zh

        return build_catalogue(ui_zh.TEXTS, ui_zh.INNER, ui_zh.DATE_PARTS, sentences=False)""",
    """        from . import ui_zh, ui_zh_r

        # normet-py's catalogue, kept as it is there, and this window's own texts over it.
        texts = {**ui_zh.TEXTS, **ui_zh_r.TEXTS}
        return build_catalogue(texts, ui_zh.INNER, ui_zh.DATE_PARTS, sentences=False)""",
)

# -- Step 1: the R package's backends, lightgbm (default) and H2O AutoML -----------------------
patch(
    "_panel_train.py",
    "backends",
    '''        self.backend_combo.addItems(["flaml", "lightgbm", _chronos.BACKEND])
        self.backend_combo.setToolTip(
            "flaml = AutoML search (uses the search trials below).\\n"
            "lightgbm = LightGBM with random hyperparameter search.\\n"
            "chronos-2 = zero-shot foundation model; nothing is trained."
        )
        chronos_ok, chronos_why = _chronos.chronos_availability()
        if not chronos_ok:
            # Grey the option out rather than letting the pick raise ImportError.
            item = self.backend_combo.model().item(2)
            item.setEnabled(False)
            item.setToolTip(chronos_why)
''',
    '''        self.backend_combo.addItems(["lightgbm", "h2o"])
        self.backend_combo.setToolTip(
            "lightgbm = LightGBM with random hyperparameter search (fast, default).\\n"
            "h2o = H2O AutoML search (uses the search models below; needs Java and the h2o R package)."
        )
''',
)
patch(
    "_panel_train.py",
    "budget",
    '''        self.budget_spin.setRange(1, 500)
        self.budget_spin.setValue(30)
        self.budget_spin.setSuffix("")
        self.budget_spin.setToolTip("AutoML search trials (flaml backend).")
        self._budget_label = QLabel("Search trials")
        # 6 trials is the published LightGBM protocol (normet_formal.py: n_trials=6,
        # cv_folds=5, nrounds=400, early_stopping_rounds=30); the flaml budget above
        # is the trial count its AutoML search may spend.
        self._budget_values = {"flaml": 30, "lightgbm": 6}
        self._prev_backend = "flaml"''',
    '''        self.budget_spin.setRange(1, 500)
        self.budget_spin.setValue(20)
        self.budget_spin.setToolTip("Random hyperparameter-search trials (LightGBM backend).")
        self._budget_label = QLabel("Search trials")
        self._budget_values = {"h2o": 5, "lightgbm": 20}
        self._prev_backend = "lightgbm"''',
)
patch(
    "_panel_train.py",
    "estimators",
    '''        # flaml only: which AutoML estimators to search over.
        self.estimator_list = QListWidget()
        self.estimator_list.setSelectionMode(QAbstractItemView.SelectionMode.NoSelection)
        self.estimator_list.setMaximumHeight(96)
        self.estimator_list.setToolTip(
            "AutoML estimators flaml may try (searched within the search trials).\\n"
            "lgbm is the fastest and usually sufficient; tick more to widen the search."
        )
        for name, tip in [
            ("lgbm", "LightGBM (default, fast)"),
            ("xgboost", "XGBoost"),
            ("xgb_limitdepth", "XGBoost, depth-limited"),
            ("rf", "Random forest"),
            ("extra_tree", "Extra trees"),
            ("histgb", "Histogram gradient boosting (sklearn)"),
        ]:
            item = QListWidgetItem(name)
            item.setFlags(item.flags() | Qt.ItemFlag.ItemIsUserCheckable)
            item.setCheckState(Qt.CheckState.Checked if name == "lgbm" else Qt.CheckState.Unchecked)
            item.setToolTip(tip)
            self.estimator_list.addItem(item)
        self._estimator_label = QLabel("Estimators")
        form.addRow(self._estimator_label, self.estimator_list)''',
    '''        # H2O only: which AutoML algorithms to search over (include_algos).
        self.estimator_list = QListWidget()
        self.estimator_list.setSelectionMode(QAbstractItemView.SelectionMode.NoSelection)
        self.estimator_list.setMaximumHeight(96)
        self.estimator_list.setToolTip(
            "H2O AutoML algorithms to search over (include_algos), within the model bound.\\n"
            "GBM is the fastest and usually sufficient; tick more to widen the search."
        )
        for name, tip in [
            ("GBM", "Gradient boosting machine (default, fast)"),
            ("DRF", "Distributed random forest (+ extremely randomised trees)"),
            ("GLM", "Generalised linear model (elastic net)"),
            ("DeepLearning", "Feed-forward neural network"),
            ("XGBoost", "XGBoost (not available on Apple-Silicon H2O builds)"),
            ("StackedEnsemble", "Ensemble of the other models (needs ≥ 2 base models)"),
        ]:
            item = QListWidgetItem(name)
            item.setFlags(item.flags() | Qt.ItemFlag.ItemIsUserCheckable)
            item.setCheckState(Qt.CheckState.Checked if name == "GBM" else Qt.CheckState.Unchecked)
            item.setToolTip(tip)
            self.estimator_list.addItem(item)
        self._estimator_label = QLabel("Algorithms")
        form.addRow(self._estimator_label, self.estimator_list)
        self._estimator_label.setVisible(False)  # lightgbm first: no search space to pick
        self.estimator_list.setVisible(False)''',
)
patch(
    "_panel_train.py",
    "backend switch",
    '''        self._budget_label.setText("Search trials")
        self.budget_spin.setRange(1, 500)
        self.budget_spin.setSuffix("")
        self.budget_spin.setToolTip(
            "AutoML search trials (flaml backend)."
            if backend == "flaml"
            else "Random hyperparameter-search trials (LightGBM backend)."
        )
        self.budget_spin.setValue(self._budget_values.get(backend, 30 if backend == "flaml" else 6))''',
    '''        if backend == "h2o":
            # A model count trains each model to convergence (reproducible); the 600 s
            # cap is a safety valve for a record where one model is very slow.
            self._budget_label.setText("Search models")
            self.budget_spin.setRange(1, 100)
            self.budget_spin.setSuffix("")
            self.budget_spin.setToolTip(
                "H2O AutoML models to train (max_models; Stacked Ensembles not counted).\\n"
                "The run stops at this many models, or at the 600 s safety cap."
            )
        else:
            self._budget_label.setText("Search trials")
            self.budget_spin.setRange(1, 500)
            self.budget_spin.setSuffix("")
            self.budget_spin.setToolTip("Random hyperparameter-search trials (LightGBM backend).")
        self.budget_spin.setValue(self._budget_values.get(backend, 5 if backend == "h2o" else 20))''',
)
patch(
    "_panel_train.py",
    "estimators shown",
    '''        is_flaml = backend == "flaml"
        self._estimator_label.setVisible(is_flaml)
        self.estimator_list.setVisible(is_flaml)''',
    '''        is_h2o = backend == "h2o"
        self._estimator_label.setVisible(is_h2o)
        self.estimator_list.setVisible(is_h2o)''',
)
# The train, CV and uncertainty runs all build their configuration in _model_config;
# one patch there covers all three.
patch(
    "_panel_train.py",
    "model config",
    '''        if backend == "flaml":
            return {
                "max_iter": budget,
                "estimator_list": self._selected_estimators() or ["lgbm"],
            }''',
    '''        if backend == "h2o":
            return {
                "max_models": budget,
                "max_runtime_secs": 600,
                "include_algos": self._selected_estimators() or ["GBM"],
            }''',
)
patch(
    "_panel_train.py",
    "model config: budget fallback",
    'else self._budget_values.get(backend, 30 if backend == "flaml" else 6)',
    'else self._budget_values.get(backend, 5 if backend == "h2o" else 20)',
)
# The fallback line above is not the only place the method describes flaml's budget:
# its docstring would otherwise say the AutoML search spends trials, when here it
# trains a model count under a time cap (max_models).
patch(
    "_panel_train.py",
    "model config: h2o's budget docstring",
    "uncertainty runs all pass it.  flaml searches within its trial budget;",
    "uncertainty runs all pass it.  h2o trains a model count under a time cap;",
)
patch(
    "_run_train.py",
    "H2O clock: models, not seconds",
    '''    return max(1.0, trials * (0.4 + 3.5e-5 * max(0, int(n_rows))))''',
    '''    return max(1.0, trials * (0.4 + 3.5e-5 * max(0, int(n_rows))))


def h2o_search_seconds(models: int, n_rows: int) -> float:
    """A rough duration for a model-bounded H2O AutoML run, for the task clock.

    Each model is cross-validated (nfolds=5), so one model costs several fits.
    A wrong estimate only shifts the clock's "~... left" reading; the model count
    and the 600 s cap alone stop the search.
    """
    return min(600.0, models * (2.0 + 5e-5 * max(0, int(n_rows))))''',
)
patch(
    "_run_train.py",
    "task clock: H2O's budget",
    '''        if backend == "flaml":
            # FLAML fits the trial count the panel gives it and reports no
            # progress of its own: the clock compares elapsed time with an
            # estimate of that many trials.
            self.task_clock.expect(flaml_search_seconds(self.budget_spin.value(), len(self.df_raw)))''',
    '''        if backend == "h2o":
            # H2O trains the model count under a 600 s cap: the clock estimates from
            # the count (LightGBM reports its trials from R).
            self.task_clock.expect(h2o_search_seconds(self.budget_spin.value(), len(self.df_raw)))''',
)
patch(
    "_run_train.py",
    "chronos: CV guard",
    "        if self.model is None or self._is_chronos() or not self._check_data():",
    "        if self.model is None or not self._check_data():",
)
patch(
    "_run_train.py",
    "CV task clock: H2O's budget",
    r'''        if backend == "flaml":
            # Every fold spends the same trial count: the clock expects the run's total.
            self.task_clock.expect(
                flaml_search_seconds(
                    self.budget_spin.value() * self.cv_folds_spin.value(), len(self.df_prep)
                )
            )''',
    r'''        if backend == "h2o":
            # Each fold trains its own model count: the clock expects the run's total.
            self.task_clock.expect(
                h2o_search_seconds(self.budget_spin.value(), len(self.df_prep))
                * self.cv_folds_spin.value()
            )''',
)
# The Chronos-2 Model-tab backtest has no R counterpart: its only caller
# (_render_chronos_model_tab) is patched out, and _chronos is not copied, so the
# function and its levels constant are dead here.
patch(
    "_run_train.py",
    "chronos: backtest levels constant",
    '''#: The levels the Chronos-2 Model-tab backtest forecasts and scores. The middle
#: one doubles as the point forecast whose CRPS reference the band must beat.
_BACKTEST_Q = (0.1, 0.5, 0.9)


def crps_reference''',
    '''def crps_reference''',
)
patch(
    "_run_train.py",
    "chronos: quantile backtest",
    '''        return None


def quantile_backtest(estimator: Any, df_prep: pd.DataFrame) -> tuple[list[list[str]], str] | None:
    """Score the estimator's quantile forecast of the last horizon against the
    observed tail, as the Chronos-2 Model tab shows it: the band's CRPS, the
    median's point reference, and the pinball loss at each level.

    The zero-shot model has no held-out parity plot, so this stands in for one:
    one anchored forecast over the last ``prediction_length`` steps, scored as
    a distribution rather than a point. A single window is thin evidence, and
    the line says so by naming its length; it is the Model tab's quick check,
    not the backtest a paper would quote. None where the record is too short or
    the forecast or scoring fails (logged).
    """
    try:
        from .nm.analysis import crps_from_quantiles, crps_observed, pinball_loss

        indexed = _chronos.to_indexed_frame(df_prep)
        horizon = int(estimator.prediction_length)
        if len(indexed) <= int(estimator.context_length) + horizon:
            return None
        qf = estimator.predict_quantiles(
            indexed,
            "value",
            anchor=indexed.index[-horizon],
            horizon=horizon,
            quantiles=list(_BACKTEST_Q),
        )
        obs = indexed.loc[qf.index, "value"]
        crps = crps_from_quantiles(qf.to_numpy(dtype=float), obs, quantiles=list(_BACKTEST_Q))
        med_col = f"q{_BACKTEST_Q[1]}"
        ref = crps_observed(qf[med_col], obs)
        rows = [
            ["Quantile backtest — CRPS", f"{crps:.3f}"],
            ["Quantile backtest — point reference", f"{ref:.3f}"],
        ] + [
            [f"Pinball loss, q{q}", f"{pinball_loss(qf[f'q{q}'], obs, q):.3f}"] for q in _BACKTEST_Q
        ]
        n = len(qf)
        if crps <= ref:
            line = (
                f"Over the last {n} steps the band's CRPS {crps:.3f} beats the median's "
                f"point reference {ref:.3f} — the spread earns its keep."
            )
        else:
            line = (
                f"Over the last {n} steps the band's CRPS {crps:.3f} does not beat the "
                f"median's point reference {ref:.3f} — the spread costs more than it tells."
            )
        return rows, line
    except Exception:
        log.exception("quantile backtest failed")
        return None


#: The fold table's columns''',
    '''        return None


#: The fold table's columns''',
)


# -- the shell: the R menu, R's state, R cleaned up on close -------------------------------
patch(
    "main_window.py",
    "R mixin",
    "class MainWindow(\n    InputsMixin,",
    "class MainWindow(\n    RShellMixin,\n    InputsMixin,",
)
patch(
    "main_window.py",
    "R mixin import",
    "from ._shell import ShellMixin",
    "from ._r_shell import RShellMixin\nfrom ._shell import ShellMixin",
)
patch(
    "main_window.py",
    "R cleanup",
    "        self.runner.shutdown()\n        if self._scm_window is not None:",
    "        self.runner.shutdown()\n        self._close_r()\n        if self._scm_window is not None:",
)
patch(
    "_shell.py",
    "R menu",
    '        wm = mb.addMenu("&Window")',
    '        self._build_r_menu(mb)\n\n        wm = mb.addMenu("&Window")',
)
patch(
    "_shell.py",
    "about",
    '''        version = QLabel(f"Version {normet.__version__}")''',
    '''        version = QLabel(f"Version {normet.__version__} (R)")''',
)
patch(
    "_shell.py",
    "about: what",
    '''            "Normalisation, decomposition and counterfactual modelling "
            "for environmental time series."''',
    '''            "Normalisation, decomposition and counterfactual modelling "
            "for environmental time series, run on the normet R package."''',
)
patch(
    "_widgets.py",
    "icon",
    'return str(files("normet.gui").joinpath("assets", "normet.png"))',
    'return str(files("normet_r_gui").joinpath("assets", "normet.png"))',
)
patch(
    "_constants.py",
    "docs",
    'DOCS_URL = "https://github.com/apai-sys/normet-py"',
    'DOCS_URL = "https://github.com/apai-sys/normet-r"',
)
patch(
    "workers.py",
    "cancel stops R",
    '''        if self._active is None:
            return
        _thread, worker = self._active''',
    '''        if self._active is None:
            return
        from . import _rpc

        _rpc.cancel()  # the R process doing the work is stopped, not left to finish
        _thread, worker = self._active''',
)
patch(
    "app.py",
    "warm up",
    '''    def load() -> None:
        for name in ("scipy.stats", "sklearn.linear_model", "flaml.automl"):
            try:
                __import__(name)
            except Exception:  # noqa: BLE001 - a head start, not a step
                pass

    threading.Thread(target=load, name="normet-warm-up", daemon=True).start()''',
    '''    def load() -> None:
        try:
            from .nm import _r

            _r.r_check()  # R found, normet loaded: asked once, while the user reads the screen
        except Exception:  # noqa: BLE001 - a head start, not a step
            pass

    threading.Thread(target=load, name="normet-warm-up", daemon=True).start()''',
)


# -- SCM Studio: ML-SCM on the R package's backends; the Bayesian SCM is R's own ------------
patch(
    "scm_window.py",
    "ml backends",
    '''        self.ml_backend_combo.addItems(["flaml", "lightgbm"])
        ef.addRow("ML backend", self.ml_backend_combo)
        self.ml_budget = NoWheelSpinBox()
        self.ml_budget.setRange(1, 500)
        self.ml_budget.setValue(20)
        self.ml_budget.setSuffix("")
        self.ml_budget.setToolTip(
            "AutoML search trials per fit (flaml). Placebo tests refit many\\ntimes — keep this small."
        )
        ef.addRow("Search trials", self.ml_budget)''',
    '''        self.ml_backend_combo.addItems(["lightgbm", "h2o"])
        self.ml_backend_combo.setToolTip(
            "lightgbm = LightGBM with random hyperparameter search (fast, default).\\n"
            "h2o = H2O AutoML (uses the search models; needs Java and the h2o R package)."
        )
        ef.addRow("ML backend", self.ml_backend_combo)
        self.ml_budget = NoWheelSpinBox()
        self._ml_budget_label = QLabel()
        self._ml_budget_values = {"lightgbm": 5, "h2o": 3}
        self._ml_prev_backend: str | None = None  # the first switch keeps nothing
        ef.addRow(self._ml_budget_label, self.ml_budget)
        self.ml_backend_combo.currentTextChanged.connect(self._ml_backend_changed)
        self._ml_backend_changed("lightgbm")''',
)
patch(
    "scm_window.py",
    "ml backend switch",
    '''    def _backend_changed(self, backend: str) -> None:''',
    '''    def _ml_backend_changed(self, backend: str) -> None:
        """The budget spin is LightGBM's search trials or H2O's model count, each
        keeping its own value."""
        if self._ml_prev_backend is not None:
            self._ml_budget_values[self._ml_prev_backend] = self.ml_budget.value()
        self._ml_prev_backend = backend
        if backend == "h2o":
            # A model count is reproducible fit to fit, which the placebo refits need;
            # the 60 s cap only stops a pathological record.
            self._ml_budget_label.setText("Search models")
            self.ml_budget.setRange(1, 20)
            self.ml_budget.setSuffix("")
            self.ml_budget.setToolTip(
                "H2O AutoML models per fit (max_models; a 60 s cap). Placebo tests refit\\n"
                "many times — keep this small."
            )
        else:
            self._ml_budget_label.setText("Search trials")
            self.ml_budget.setRange(1, 100)
            self.ml_budget.setSuffix("")
            self.ml_budget.setToolTip(
                "LightGBM random-search trials per fit. Placebo tests refit many\\n"
                "times — keep this small."
            )
        self.ml_budget.setValue(self._ml_budget_values[backend])

    def _backend_changed(self, backend: str) -> None:''',
)
patch(
    "scm_window.py",
    "ml model config",
    '''        if ml_backend == "flaml":
            model_config = {
                "max_iter": self.ml_budget.value(),
                "metric": "r2",
                "estimator_list": ["lgbm"],
                "task": "regression",
            }
        else:
            model_config = None''',
    '''        if ml_backend == "h2o":
            model_config = {
                "max_models": self.ml_budget.value(),
                "max_runtime_secs": 60,
                "include_algos": ["GBM"],
            }
        else:
            model_config = {"n_trials": self.ml_budget.value(), "cv_folds": 3}''',
)
patch(
    "scm_window.py",
    "bayesian tip",
    '''    "bayesian": "Bayesian simplex SCM — needs pymc, gives credible bands.",''',
    '''    "bayesian": "Bayesian simplex SCM (MCMC) — gives credible bands.",''',
)


# -- Methods paragraph: the R package, its backends (LightGBM, H2O AutoML) -------------------
patch(
    "methods.py",
    "h2o reference",
    '''    "flaml": "Wang, C., Wu, Q., Weimer, M. and Zhu, E. (2021). FLAML: A fast and "
    "lightweight AutoML library. Proceedings of Machine Learning and Systems, 3, 434–447.",''',
    '''    "h2o": "LeDell, E. and Poirier, S. (2020). H2O AutoML: Scalable automatic machine "
    "learning. 7th ICML Workshop on Automated Machine Learning (AutoML).",''',
)
patch(
    "methods.py",
    "trend: R's name",
    '''                f"bootstrap where the residuals are autocorrelated (normet.trend), was "''',
    '''                f"bootstrap where the residuals are autocorrelated (nm_trend), was "''',
)
patch(
    "methods.py",
    "trend breaks: R's name (zh)",
    '''                f"normet.detect_trend_breaks，最多 {k} 段）施加于{nm}。"''',
    '''                f"nm_trend_breaks，最多 {k} 段）施加于{nm}。"''',
)
patch(
    "methods.py",
    "trend breaks: R's name (en)",
    '''                f"A segmented trend analysis (normet.detect_trend_breaks, up to {k} segments, "''',
    '''                f"A segmented trend analysis (nm_trend_breaks, up to {k} segments, "''',
)
patch(
    "methods.py",
    "the R package",
    '''            f"气象归一化使用 normet {info.get('version', '')} 完成。记录包含 {target} 的 "''',
    '''            f"气象归一化使用 normet R 包 {info.get('version', '')} 完成。记录包含 {target} 的 "''',
)
patch(
    "methods.py",
    "the R package (en)",
    '''            f"Meteorological normalisation was done with normet {info.get('version', '')}. "''',
    '''            f"Meteorological normalisation was done with the normet R package "
            f"{info.get('version', '')}. "''',
)
patch(
    "methods.py",
    "h2o automl",
    '''        backend = call.get("backend", "flaml")
        met = _met(call.get("covariates"))
        cfg = call.get("model_config") or {}
        frac = float(call.get("train_fraction", 0.75))
        split = str(call.get("split_method", "random"))
        seed = call.get("seed")
        if backend == "flaml":
            ests = cfg.get("estimator_list") or ["lgbm"]
            trials = cfg.get("max_iter")
            seconds = cfg.get("time_budget")
            cites.append(REFERENCES["flaml"])
            if trials is not None:
                how_en = (
                    f"by an automated search with FLAML (Wang et al., 2021) over "
                    f"{_names([str(e) for e in ests], 'en')} with {trials} trials"
                )
                how_zh = f"用 FLAML（Wang 等，2021）对 {_names([str(e) for e in ests], 'zh')} 进行 {trials} 次试验的自动搜索"
            else:
                # A call recorded before the trial bound named a wall-clock budget.
                how_en = (
                    f"by an automated search with FLAML (Wang et al., 2021) over "
                    f"{_names([str(e) for e in ests], 'en')} within {seconds} s"
                )
                how_zh = f"用 FLAML（Wang 等，2021）在 {seconds} 秒内对 {_names([str(e) for e in ests], 'zh')} 进行自动搜索"''',
    '''        backend = call.get("backend", "lightgbm")
        met = _met(call.get("covariates"))
        cfg = call.get("model_config") or {}
        frac = float(call.get("train_fraction", 0.75))
        split = str(call.get("split_method", "random"))
        seed = call.get("seed")
        if backend == "h2o":
            ests = cfg.get("include_algos") or ["GBM"]
            models = cfg.get("max_models")
            seconds = cfg.get("max_runtime_secs")
            cites.append(REFERENCES["h2o"])
            if models is not None:
                how_en = (
                    f"by an automated search with H2O AutoML (LeDell and Poirier, 2020) over "
                    f"{_names([str(e) for e in ests], 'en')} with {models} models"
                )
                how_zh = f"用 H2O AutoML（LeDell 和 Poirier，2020）对 {_names([str(e) for e in ests], 'zh')} 进行 {models} 个模型的自动搜索"
            else:
                # A call recorded before the model bound named a wall-clock budget.
                how_en = (
                    f"by an automated search with H2O AutoML (LeDell and Poirier, 2020) over "
                    f"{_names([str(e) for e in ests], 'en')} within {seconds} s"
                )
                how_zh = f"用 H2O AutoML（LeDell 和 Poirier，2020）在 {seconds} 秒内对 {_names([str(e) for e in ests], 'zh')} 进行自动搜索"''',
)


# -- the session's code is R: the examples' lines, the script's file -------------------------
patch(
    "_examples.py",
    "my1 in R",
    '''        code="df = nm.datasets.load_my1()",
        imports=("import normet as nm",),''',
    '''        code="df <- my1",
        imports=(),''',
)
patch(
    "_examples.py",
    "my1_pm25 in R",
    '''        code="df = nm.datasets.load_my1_pm25()",
        imports=("import normet as nm",),''',
    '''        code="df <- my1_pm25",
        imports=(),''',
)
patch(
    "_session.py",
    "an R script",
    '''            self, "Save session as script", "normet_session.py", "Python (*.py)"''',
    '''            self, "Save session as script", "normet_session.R", "R script (*.R)"''',
)
patch(
    "_session.py",
    "h2o budget kept",
    '''            "max_iter": (
                self.budget_spin.value()
                if self.backend_combo.currentText() == "flaml"
                else self._budget_values.get("flaml", 30)
            ),''',
    '''            "max_models": (
                self.budget_spin.value()
                if self.backend_combo.currentText() == "h2o"
                else self._budget_values.get("h2o", 5)
            ),''',
)
patch(
    "_session.py",
    "h2o budget restored",
    '''        # "time_budget" is what sessions saved before the trial bound carry;
        # its seconds value is read as trials, the nearest the panel can do.
        self._budget_values["flaml"] = c.get("max_iter", c.get("time_budget", 30))
        self._budget_values["lightgbm"] = c.get("lgb_trials", 6)
        self.backend_combo.setCurrentText(c.get("backend", "flaml"))
        self.split_combo.setCurrentText(c.get("split_method", "random"))
        self.train_fraction_spin.setValue(c.get("train_fraction", 0.75))
        self.budget_spin.setValue(
            self._budget_values.get(
                self.backend_combo.currentText(),
                30 if self.backend_combo.currentText() == "flaml" else 6,
            )
        )''',
    '''        # H2O's model count is saved as "max_models"; lightgbm's trials as lgb_trials.
        self._budget_values["h2o"] = c.get("max_models", 5)
        self._budget_values["lightgbm"] = c.get("lgb_trials", 20)
        self.backend_combo.setCurrentText(c.get("backend", "lightgbm"))
        self.split_combo.setCurrentText(c.get("split_method", "random"))
        self.train_fraction_spin.setValue(c.get("train_fraction", 0.75))
        self.budget_spin.setValue(
            self._budget_values.get(
                self.backend_combo.currentText(),
                5 if self.backend_combo.currentText() == "h2o" else 20,
            )
        )''',
)
patch(
    "_session.py",
    "h2o algorithms restored",
    '''        ests = set(c.get("flaml_estimators") or ["lgbm"])''',
    '''        ests = set(c.get("flaml_estimators") or ["GBM"])  # H2O's include_algos here''',
)
patch(
    "_saved.py",
    "R script read back",
    '''                self, "Load session script", "", "Python (*.py);;All files (*)"''',
    '''                self, "Load session script", "", "R script (*.R *.r);;All files (*)"''',
)
patch(
    "_saved.py",
    "R script run",
    '''                f"{os.path.basename(path)} is Python and runs as it is written, as running "
                "it yourself would. Run only a script you or the window wrote.",''',
    '''                f"{os.path.basename(path)} is R and runs as it is written, as running "
                "it yourself would. Run only a script you or the window wrote.",''',
)
patch(
    "_saved.py",
    "R script docstring",
    '''        its results brought into the window (.\\_script). It is Python, run as written:''',
    '''        its results brought into the window (.\\_script). It is R, run as written:''',
)
patch(
    "_session.py",
    "R script docstring",
    '''        """The command log as a Python file that repeats the session."""''',
    '''        """The command log as an R script that repeats the session."""''',
)


# -- Help -> User Manual: this window's book where the checkout has it -----------------------
patch(
    "manual.py",
    "R checkout",
    '''    roots.append(Path(__file__).resolve().parents[3])  # src/normet/gui -> the checkout''',
    '''    # gui/normet_r_gui -> gui/, whose docs/manual holds this window's own book.
    roots.append(Path(__file__).resolve().parents[1])''',
)
patch(
    "manual.py",
    "R book online",
    '''ONLINE = "https://github.com/apai-sys/normet-py/raw/main/docs/manual/{book}"''',
    '''ONLINE = "https://github.com/apai-sys/normet-r/raw/main/gui/docs/manual/{book}"''',
)
patch(
    "manual.py",
    "R book docstring",
    '''installers (packaging/normet_gui.spec); a checkout of the repository has them in
docs/manual.''',
    '''installers (gui/packaging/normet_r_gui.spec); a checkout of the repository has them in
gui/docs/manual (normet-py's book, rewritten for this window by
gui/tools/manual_patches.py).''',
)


# -- normet-py's GUI tests, run on this window -------------------------------------------------
def skip(file: str, test: str, reason: str) -> None:
    """A test of something this window does not have: kept, and skipped with the reason."""
    patch(file, f"skip {test}", f"def {test}(", f"@pytest.mark.skip(reason={reason!r})\ndef {test}(")


patch(
    "tests/test_gui_methods.py",
    "about: (R)",
    'assert f"Version {normet.__version__}" in',
    'assert f"Version {normet.__version__} (R)" in',
)
# The window's normet is the nm package: its window names are there, not in normet.analysis.
patch(
    "_saved.py",
    "window names from nm",
    "    from .nm.analysis.rolling import window_column",
    "    from .nm import window_column",
)
patch(
    "tests/test_gui_multiscale.py",
    "window names from nm",
    "from normet_r_gui.nm.analysis.rolling import window_column",
    "from normet_r_gui.nm import window_column",
)
# The rows left out are written in R.
patch(
    "tests/test_gui_data_tab.py",
    "left out in R",
    'assert "df_kept = df[~left_out]" in',
    'assert "df_kept <- df[!left_out" in',
)
# The report's language is kept in this window's settings, which the test puts back.
patch(
    "tests/test_gui_smoke.py",
    "the R window's settings",
    'prefs = QSettings("apai-sys", "normet-gui")',
    'prefs = QSettings("apai-sys", "normet-r-gui")',
)
skip(
    "tests/test_progress.py",
    "test_rolling_reports_its_windows_and_keeps_a_window_inside_its_share",
    "rolling runs in R here: tests/testthat/test-progress.r checks its reports, "
    "tests/test_rpc_progress.py their way to the window",
)

patch(
    "tests/test_gui_smoke.py",
    "backends",
    '''        assert win._budget_label.text() == "Search trials"
        # flaml shows the estimator sub-selection, default lgbm only
        assert not win.estimator_list.isHidden()
        assert win._selected_estimators() == ["lgbm"]
        win.backend_combo.setCurrentText("lightgbm")
        assert win._budget_label.text() == "Search trials"
        assert win.estimator_list.isHidden()  # not applicable to LightGBM
        win.budget_spin.setValue(7)
        win.backend_combo.setCurrentText("flaml")
        assert win.budget_spin.value() == 30  # flaml default remembered
        assert not win.estimator_list.isHidden()
        win.backend_combo.setCurrentText("lightgbm")
        assert win.budget_spin.value() == 7  # lightgbm value remembered''',
    '''        assert win.backend_combo.currentText() == "lightgbm"
        assert win._budget_label.text() == "Search trials"
        assert win.estimator_list.isHidden()  # not applicable to LightGBM
        win.budget_spin.setValue(7)
        win.backend_combo.setCurrentText("h2o")
        # H2O shows its algorithms, GBM alone by default, and a model count.
        assert win._budget_label.text() == "Search models"
        assert win.budget_spin.value() == 5  # h2o default remembered
        assert not win.estimator_list.isHidden()
        assert win._selected_estimators() == ["GBM"]
        win.backend_combo.setCurrentText("lightgbm")
        assert win.budget_spin.value() == 7  # lightgbm value remembered''',
)
patch(
    "tests/test_gui_smoke.py",
    "example in R",
    '''endswith("df = nm.datasets.load_my1()")''',
    '''endswith("df <- my1")''',
)
patch(
    "tests/test_gui_smoke.py",
    "clock in R",
    '''assert "zone='Asia/Shanghai'" in''',
    '''assert 'zone = "Asia/Shanghai"' in''',
)

# Methods: H2O AutoML where normet-py has FLAML.
patch(
    "tests/test_gui_methods.py",
    "h2o run",
    '''            "backend": "flaml",''',
    '''            "backend": "h2o",''',
)
patch(
    "tests/test_gui_methods.py",
    "h2o config",
    '''            "model_config": {"time_budget": 30, "estimator_list": ["lgbm"]},''',
    '''            "model_config": {"max_models": 5, "max_runtime_secs": 600, "include_algos": ["GBM"]},''',
)
patch(
    "tests/test_gui_methods.py",
    "h2o said",
    '''    assert "FLAML (Wang et al., 2021) over lgbm within 30 s" in text''',
    '''    assert "H2O AutoML (LeDell and Poirier, 2020) over GBM with 5 models" in text''',
)
patch(
    "tests/test_gui_methods.py",
    "h2o cited",
    '''    assert "FLAML" in refs and "Grange" in refs and "LightGBM" not in refs''',
    '''    assert "H2O AutoML" in refs and "Grange" in refs and "LightGBM" not in refs''',
)
patch(
    "tests/test_gui_methods.py",
    "h2o in Chinese",
    '''"FLAML（Wang 等，2021）" in text''',
    '''"H2O AutoML（LeDell 和 Poirier，2020）" in text''',
)
patch(
    "tests/test_gui_methods.py",
    "h2o before the model bound",
    '''@pytest.fixture(scope="module")''',
    '''def test_a_call_recorded_before_the_model_bound_says_its_seconds():
    # A record saved while H2O's budget was wall-clock carries no max_models.
    old = {
        "version": "1.0.0",
        "rows": 10,
        "ran": {
            "build_model": {
                "backend": "h2o",
                "covariates": ["ws"],
                "model_config": {"max_runtime_secs": 30, "include_algos": ["GBM"]},
            }
        },
    }
    assert "H2O AutoML (LeDell and Poirier, 2020) over GBM within 30 s" in methods_paragraph(old, "en")


@pytest.fixture(scope="module")''',
)

# Saved sessions: a small model (R's lightgbm takes n_trials), and the script is R.
patch(
    "tests/test_gui_saved.py",
    "trials",
    '''model_config={"n_iter": 2}''',
    '''model_config={"n_trials": 1}''',
)
patch(
    "tests/test_gui_saved.py",
    "R script",
    '''SCRIPT = """\\
from normet_r_gui.nm import build_model
from normet_r_gui.nm import normalise
from normet_r_gui._examples import make_deweather_example

# Load example data
df = make_deweather_example()

# Train model
df_prep, model = build_model(df, 'PM2.5', backend='lightgbm',
                             covariates=['t2m', 'blh', 'ws', 'wd', 'date_unix', 'day_julian', 'weekday', 'hour'],
                             split_method='random', train_fraction=0.7,
                             model_config={'n_trials': 2}, seed=7)

# Normalise
normalised = normalise(df_prep, model,
                       covariates=['t2m', 'blh', 'ws', 'wd', 'date_unix', 'day_julian', 'weekday', 'hour'],
                       variables_resample=['t2m', 'blh', 'ws', 'wd'], n_samples=5, n_cores=1)
"""''',
    '''# The example table is read from beside the script (see _example_csv).
SCRIPT = """\\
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

    make_deweather_example(n_days=120).to_csv(folder / "example.csv", index=False)''',
)
patch(
    "tests/test_gui_saved.py",
    "target read",
    '''    assert calls["build_model"]["args"] == [None, "PM2.5"]  # df is a name, not kept''',
    '''    assert calls["build_model"]["target"] == "PM2.5"''',
)
patch(
    "tests/test_gui_saved.py",
    "R script file",
    '''    path = tmp_path / "session.py"
    path.write_text(SCRIPT, encoding="utf-8")''',
    '''    path = tmp_path / "session.R"
    path.write_text(SCRIPT, encoding="utf-8")
    _example_csv(tmp_path)''',
)
# normet-py's script reader is Python's; this window's reads R (.\\_script, not copied).
# The test's intent -- a script's model_config brings the budget back -- in R's syntax.
patch(
    "tests/test_gui_saved.py",
    "a script reads its R budget",
    '''def test_a_script_reads_its_flaml_trial_bound():
    """The panel writes max_iter; a script saved before the trial bound
    carried a time_budget, whose value is read as trials."""
    from normet_r_gui._script import config_from_calls, read_calls

    new = "build_model(df, 'PM2.5', backend='flaml', model_config={'max_iter': 25})"
    assert config_from_calls(read_calls(new))["max_iter"] == 25

    old = "build_model(df, 'PM2.5', backend='flaml', model_config={'time_budget': 60})"
    assert config_from_calls(read_calls(old))["max_iter"] == 60''',
    '''def test_a_script_reads_its_h2o_model_bound():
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
    assert config_from_calls(read_calls(old))["time_budget"] == 90''',
)
patch(
    "tests/test_gui_methods.py",
    "local manual once built",
    '''    local = manual.manual_location("zh")
    assert local.isLocalFile() and local.toLocalFile().endswith("normet_manual_zh.pdf")''',
    '''    # This window's book is opened from the checkout once built (gui/docs/manual).
    if manual.manual_path("zh") is not None:
        local = manual.manual_location("zh")
        assert local.isLocalFile() and local.toLocalFile().endswith("normet_manual_zh.pdf")''',
)


# -- the Assistant's readings: the statistics are R's -------------------------------------------
patch(
    "nm/agent/readings.py",
    "R's modStats",
    '''        "Model fit (normet.modStats; 'testing' is the rows held out of training):",''',
    '''        "Model fit (nm_modStats; 'testing' is the rows held out of training):",''',
)
patch(
    "nm/agent/readings.py",
    "R's trend name",
    '''    lines = [f"Trend analysis on {name} (normet.trend):", ""]''',
    '''    lines = [f"Trend analysis on {name} (nm_trend):", ""]''',
)
patch(
    "nm/agent/readings.py",
    "R's trend breaks name",
    '''    lines = [f"Segmented trend analysis on {name} (normet.detect_trend_breaks):", ""]''',
    '''    lines = [f"Segmented trend analysis on {name} (nm_trend_breaks):", ""]''',
)
# The Assistant's trend reading, which that test reads back, says R's name.
patch(
    "tests/test_gui_trend.py",
    "the Assistant's trend reading, in R",
    '''    assert "Trend analysis on NO2 — emission part (normet.trend)" in said, said[:400]''',
    '''    assert "Trend analysis on NO2 — emission part (nm_trend)" in said, said[:400]''',
)


# -- Chronos-2: not in this window ---------------------------------------------------------
# normet-py's zero-shot foundation model (PyTorch) has no R counterpart: its module
# (_chronos.py) is not copied, and what reads it is taken out -- the backend, its device
# and fine-tuning, its seeded rows, its Model tab and Methods sentence, the SCM Studio's
# similarity ranking, its texts and its tests.
def passage(file: str, label: str, start: str, end: str, new: str) -> None:
    """The text from ``start`` up to (not including) ``end`` replaced by ``new``."""
    PATCHES.setdefault(file, []).append((label, (start, end), new))


# Step 1's box
patch(
    "_panel_train.py",
    "chronos: docstring",
    r'''"""Step 1's box: backend, split, budget, seed, device -- and fine-tuning.

Also the three questions the rest of the window asks about that box: which
estimators are ticked, where Chronos-2 runs, and whether it is the backend in
use.  They read the box this mixin built, which is an attribute of the window.
"""''',
    r'''"""Step 1's box: backend, split, budget, seed.

Also the question the rest of the window asks about that box: which estimators
are ticked.  It reads the box this mixin built, which is an attribute of the window.
"""''',
)
patch(
    "_panel_train.py",
    "chronos: QWidget",
    "    QMainWindow,\n    QPushButton,\n    QWidget,\n)",
    "    QMainWindow,\n)",
)
patch(
    "_panel_train.py",
    "chronos: import",
    "from . import _chronos\nfrom ._lists",
    "from ._lists",
)
patch(
    "_panel_train.py",
    "chronos: hint_label",
    "    NoWheelSpinBox,\n    hint_label,\n",
    "    NoWheelSpinBox,\n",
)
patch(
    "_panel_train.py",
    "chronos: parked samples",
    r"""        # Parked value for the "Samples" spin box on the other side of the
        # chronos-2 divide; see _train_backend_changed.
        self._norm_samples_parked = _chronos.DEFAULT_SAMPLES
        self._decom_samples_parked = _chronos.DEFAULT_SAMPLES
        self._norm_samples_is_chronos = False
""",
    "",
)
passage(
    "_panel_train.py",
    "chronos: hint and device",
    "        self._chronos_hint = hint_label(",
    "        self.train_button = run_button(",
    "",
)
passage(
    "_panel_train.py",
    "chronos: fine-tuning",
    "        # Chronos-2 only: adapt the loaded checkpoint to this site's own record.",
    "        return box\n\n    def _train_backend_changed",
    "",
)
passage(
    "_panel_train.py",
    "chronos: backend change",
    "    def _train_backend_changed(self, backend: str) -> None:",
    "        self._budget_values[self._prev_backend] = self.budget_spin.value()",
    r'''    def _train_backend_changed(self, backend: str) -> None:
        """The budget row means seconds for H2O, search trials for LightGBM; the
        algorithm checklist only applies to H2O's AutoML search."""
''',
)
patch(
    "_panel_train.py",
    "chronos: device and _is_chronos",
    r'''

    def _selected_device(self) -> str | None:
        """``None`` means let :func:`normet.foundation.resolve_device` choose."""
        choice = self.device_combo.currentText()
        return None if choice == "auto" else choice

    def _is_chronos(self) -> bool:
        return self.backend_combo.currentText() == _chronos.BACKEND''',
    "",
)

# training and the Model tab
patch(
    "_run_train.py",
    "chronos: docstring",
    r'''"""Training, Chronos-2 loading and the Model tab.

Step 1's run handler, what it does when the task comes back, and the two
renderers for the Model tab (one for a trained estimator, one for Chronos-2's
zero-shot check).  Mixed into :class:`~.main_window.MainWindow`.
"""''',
    r'''"""Training and the Model tab.

Step 1's run handler, what it does when the task comes back, and the Model tab's
renderer.  Mixed into :class:`~.main_window.MainWindow`.
"""''',
)
patch(
    "_run_train.py",
    "chronos: import",
    "from . import _chronos\nfrom ._constants",
    "from ._constants",
)
patch(
    "_run_train.py",
    "chronos: load",
    r"""        if backend == _chronos.BACKEND:
            self._run_load_chronos(target, features)
            return
""",
    "",
)
passage(
    "_run_train.py",
    "chronos: load and its tab",
    "    def _run_load_chronos(",
    "    def _train_done(",
    "",
)
patch(
    "_run_train.py",
    "chronos: which tab",
    r"""        if self._is_chronos():
            self._render_chronos_model_tab()
        else:
            self._render_model_tab()""",
    "        self._render_model_tab()",
)
patch(
    "_run_train.py",
    "chronos: fine-tuning",
    r'''

    def _run_finetune(self) -> None:
        """Adapt the loaded Chronos-2 checkpoint to this site's record (on a worker)."""
        if not self._check_model() or not self._is_chronos():
            return
        self.runner.submit(
            f"fine-tune ({self.ft_mode.currentText()}, {self.ft_steps.value()} steps)",
            _chronos.finetune,
            self._finetune_done,
            self._show_error,
            self.model,
            self.df_prep,
            self.ft_mode.currentText(),
            self.ft_steps.value(),
        )

    def _finetune_done(self, estimator: object) -> None:
        self.model = estimator
        self.results.pop("normalise", None)
        self.results.pop("decompose", None)
        self._render_chronos_model_tab()
        self._sync_enabled()
        self.tabs.setCurrentWidget(self.tab_model)
        self.statusBar().showMessage("Fine-tuned — normalise again to use the tuned weights.")
        log.info("Fine-tuning finished")''',
    "",
)

# steps 2-5
patch(
    "_run_analyse.py",
    "chronos: import",
    "from . import _chronos\nfrom ._constants",
    "from ._constants",
)
passage(
    "_run_analyse.py",
    "chronos: de-weather",
    "        if self._is_chronos():\n            met_vars = [v for v in resample_vars if v not in TIME_VARS]",
    "        from .nm import normalise\n",
    "\n",
)
patch(
    "_run_analyse.py",
    "chronos: seeded rows",
    r"""        # Legacy deweather() seeds the first context_length rows with observed
        # values because it lacks earlier context; ICN-v1 uses bidirectional
        # context instead, so it does not truncate the leading block.
        is_icn = (
            self._is_chronos()
            and hasattr(self, "chronos_norm_method")
            and self.chronos_norm_method.currentText() == "icn"
        )
        seeded = (
            min(int(self.model.context_length), len(result))
            if (self._is_chronos() and not is_icn)
            else 0
        )
        projected = result.iloc[seeded:]""",
    "        projected = result",
)
patch(
    "_run_analyse.py",
    "chronos: seeded span",
    r"""            if seeded:
                ax.axvspan(
                    result.index[0],
                    result.index[seeded - 1],
                    color="#E5E5EA",
                    lw=0,
                    zorder=0,
                    label="seeded (= observed)",
                )
                S.legend(ax, loc="upper right", ncols=4)
""",
    "",
)
passage(
    "_run_analyse.py",
    "chronos: seeded note",
    "        if seeded:\n            pct = 100.0 * seeded / len(result)",
    "        self.tab_norm.show_timeseries(render, result, lines=lines)",
    "",
)
patch(
    "_run_analyse.py",
    "chronos: decompose",
    r"""        if self._is_chronos():
            # The zero-shot path: each coalition is a de-weathering of the
            # estimator's own, over the meteorology it was loaded with.
            options.update(target="value", backend=_chronos.BACKEND)
            covariates = met
        else:
            covariates = self.trained_features + list(TIME_VARS)""",
    "        covariates = self.trained_features + list(TIME_VARS)",
)

# -- the in-context (ICN) engine, PR #12/#13: a Chronos-2 estimator, so not here ----
patch(
    "_panel_analyse.py",
    "icn: engine row",
    '''        self.decom_engine = NoWheelComboBox()
        self.decom_engine.addItems(["standard", "icn"])
        self.decom_engine.setToolTip(
            "standard: nested normalisation of the trained AutoML model.\\n"
            "icn: in-context group-Shapley with the loaded Chronos-2 estimator,\\n"
            "batched over shared weather draws (needs the chronos-2 backend)."
        )
        df_.addRow("Engine", self.decom_engine)
''',
    "",
)
patch(
    "_panel_analyse.py",
    "icn: interactions tooltip",
    '''            "Also compute exact second-order Grabisch–Roubens indices\\n"
            "(standard: Shapley attribution; icn: the in-context coalition bank)."''',
    '''            "Also compute exact second-order Grabisch–Roubens indices\\n"
            "(Shapley attribution)."''',
)
patch(
    "_run_analyse.py",
    "icn: decompose condition",
    '        if method == "meteorology" or self.decom_engine.currentText() == "icn":\n',
    '        if method == "meteorology":\n',
)
patch(
    "_run_analyse.py",
    "icn: chemistry engines guard",
    '''        if engine in ("ox_invariant", "regime_conditioned") and self._is_chronos():
            self.notify(
                "The chemistry engines build an AutoML model; choose flaml or lightgbm.",
                key="chem-needs-automl",
            )
            return
''',
    "",
)
passage(
    "_run_analyse.py",
    "icn: decompose branch",
    '        if self.decom_engine.currentText() == "icn":\n',
    '        if interactions and not self._is_chronos() and method == "meteorology":\n',
    "",
)
patch(
    "_run_analyse.py",
    "icn: interactions guard",
    '        if interactions and not self._is_chronos() and method == "meteorology":\n',
    '        if interactions and method == "meteorology":\n',
)

# which controls a task leaves enabled
patch(
    "_tasks.py",
    "chronos: fine-tune button",
    "        self.ft_button.setEnabled(not busy and has_model and self._is_chronos())\n",
    "",
)
patch(
    "_tasks.py",
    "chronos: rolling and PDP",
    r"""        elif self._is_chronos():
            # Rolling calls ml_predict() over a trained tabular estimator.
            # Chronos-2 has its own zero-shot path for normalisation,
            # meteorological decomposition, and covariate PDP (with quantile bands).
            self.roll_button.setEnabled(False)
            self.roll_button.setToolTip(
                "Not available for chronos-2 — use flaml or lightgbm for this step."
            )
            self.pdp_button.setToolTip(
                "Compute Chronos-2 covariate partial dependence (with native quantile "
                "bands) across meteorological variables."
            )
""",
    "",
)
patch(
    "_tasks.py",
    "chronos: trend tooltip",
    r"""        elif self._is_chronos() and self.trend_series.currentText().startswith(
            ("emission", "long-term")
        ):
            self.trend_button.setToolTip(
                "The emission part and its separated long-term trend need the "
                "emission decomposition, which chronos-2 cannot make: choose the "
                "observed target, or train with flaml or lightgbm."
            )
""",
    "",
)
patch(
    "_tasks.py",
    "chronos: events tooltip",
    r"""        elif self._is_chronos() and self.events_series.currentText().startswith(
            ("emission", "long-term")
        ):
            self.events_button.setToolTip(
                "The emission part and its separated long-term trend need the "
                "emission decomposition, which chronos-2 cannot make: choose the "
                "observed target, or train with flaml or lightgbm."
            )
""",
    "",
)
patch(
    "_tasks.py",
    "chronos: CV button",
    r"""        self.cv_button.setEnabled(not busy and has_model and not self._is_chronos())
        if not has_model:
            self.cv_button.setToolTip("Train a model first.")
        elif self._is_chronos():
            self.cv_button.setToolTip(
                "Not available for chronos-2 — its check is the quantile backtest on the Model tab."
            )
""",
    """        self.cv_button.setEnabled(not busy and has_model)
        if not has_model:
            self.cv_button.setToolTip("Train a model first.")
""",
)
patch(
    "assistant.py",
    "chronos: trend guard",
    r"""        if series == "emission" and self._gui(self.win._is_chronos):
            raise ValueError(
                "the emission part does not exist on chronos-2: its decomposition "
                "cannot make it. Take series='observed' instead, or 'met' once the "
                "meteorological decomposition has run."
            )

""",
    "",
)
patch(
    "assistant.py",
    "chronos: trend breaks guard",
    r"""        if series in ("emission", "long-term") and self._gui(self.win._is_chronos):
            raise ValueError(
                "the emission part and its separated long-term trend do not exist "
                "on chronos-2: its decomposition cannot make them. Take "
                "series='observed' instead, or 'met' once the meteorological "
                "decomposition has run."
            )

""",
    "",
)
patch(
    "main_window.py",
    "chronos: check",
    r"""        #: Chronos-2's covariate-sensitivity check of the model loaded: (numbers, verdict).
        self.chronos_check: tuple[dict, tuple[str, str]] | None = None
""",
    "",
)
patch(
    "main_window.py", "chronos: fine-tune button", "            self.ft_button,\n", ""
)
patch("_panel_inputs.py", "chronos: check", "        self.chronos_check = None\n", "")

# a saved session, the settings and the Methods paragraph
patch(
    "_saved.py",
    "chronos: docstring",
    r"""A Chronos-2 checkpoint is not written: it is the pretrained model, half a gigabyte, and
is loaded again from its cache with *Load Chronos-2*. A file of this kind is a pickle:
open only one you or the window wrote.""",
    "A file of this kind is a pickle: open only one you or the window wrote.",
)
patch(
    "_saved.py",
    "chronos: import",
    "from . import _chronos, _settings",
    "from . import _settings",
)
patch("_saved.py", "chronos: bundle", "        chronos = self._is_chronos()\n", "")
patch(
    "_saved.py",
    "chronos: model",
    """            "model": None if chronos else self.model,
            "chronos": chronos and self.model is not None,
""",
    '            "model": self.model,\n',
)
patch("_saved.py", "chronos: script bundle", '            "chronos": False,\n', "")
patch(
    "_saved.py",
    "chronos: restored",
    r"""        if bundle.get("chronos"):
            self.backend_combo.setCurrentText(_chronos.BACKEND)
            self.notify(
                f"Session of {when} restored without its Chronos-2 model, which is not "
                "saved: Load Chronos-2 again to go on.",
                key="restored",
                kind="warn",
                actions=(("Load Chronos-2", self._run_train),),
            )
        else:
            steps = [s for s in ("train", *_STEPS, "multiscale") if s in self.results]
            self.notify(
                f"Session of {when} restored: "
                + (", ".join(steps) if steps else "the table and its settings")
                + ".",
                key="restored",
            )""",
    r"""        steps = [s for s in ("train", *_STEPS, "multiscale") if s in self.results]
        self.notify(
            f"Session of {when} restored: "
            + (", ".join(steps) if steps else "the table and its settings")
            + ".",
            key="restored",
        )""",
)
patch(
    "_saved.py",
    "chronos: script trains",
    'if "build_model" not in calls and "load_estimator" not in calls:',
    'if "build_model" not in calls:',
)
patch(
    "_session.py",
    "chronos: import",
    "from . import _chronos, _settings, commandlog",
    "from . import _settings, commandlog",
)
patch(
    "_session.py",
    "chronos: methods info",
    r"""        if self.chronos_check is not None:
            info["chronos_pct"] = float(self.chronos_check[0].get("pct_of_prediction", 0.0))
""",
    "",
)
patch(
    "_session.py",
    "chronos: samples",
    r"""        # An explicit saved count wins; the fallback follows the restored backend,
        # so a config written before chronos-2 existed does not push 300 forward
        # passes onto it.
        self.norm_samples.setValue(
            c.get("norm_samples", _chronos.DEFAULT_SAMPLES if self._is_chronos() else 300)
        )""",
    '        self.norm_samples.setValue(c.get("norm_samples", 300))',
)
patch(
    "_session.py",
    "chronos: a new model",
    'if step == "build_model" or step == "load_estimator":',
    'if step == "build_model":',
)
patch(
    "methods.py",
    "chronos: info",
    r'''the held-out ``r2``, ``rmse`` and ``n``; ``chronos_pct`` -- the forecast's shift, as a
    share of the prediction, when the weather is shuffled (Chronos-2)."""''',
    r'''the held-out ``r2``, ``rmse`` and ``n``."""''',
)
patch(
    "methods.py",
    "chronos: no model",
    'if "build_model" not in ran and "load_estimator" not in ran:',
    'if "build_model" not in ran:',
)
passage(
    "methods.py",
    "chronos: model",
    '    else:\n        call = ran["load_estimator"]',
    "    # -- normalisation",
    "\n",
)
passage(
    "methods.py",
    "chronos: normalisation",
    '    elif "deweather" in ran:',
    "    # -- decomposition",
    "\n",
)
patch(
    "methods.py",
    "chronos: references",
    'REFERENCES["en"] if any(k in ran for k in ("normalise", "deweather")) else []',
    'REFERENCES["en"] if "normalise" in ran else []',
)

# the Assistant
# normet-py's trained backends are trial-bounded; here H2O's row is a model count.
patch(
    "assistant.py",
    "train budget is trials or models",
    '        ("train", "budget"): "the search trials for the model",',
    '        ("train", "budget"): "the search budget: trials or models, as the panel says",',
)
patch(
    "assistant.py",
    "train docstring: trials or models",
    '''        the analyst would: backend (one the Backend list offers), budget (its search
        trials), split_method (random, ts, month_ts, season_ts), train_fraction
        (0.1 to 0.95), seed. Returns the fit."""''',
    '''        the analyst would: backend (one the Backend list offers), budget (its search
        budget: trials or models, as the panel says), split_method (random, ts,
        month_ts, season_ts), train_fraction (0.1 to 0.95), seed. Returns the fit."""''',
)
patch(
    "assistant.py",
    "chronos: chain",
    r"""    "decompose": "the decomposition: decompose (method='meteorology' on chronos-2, where "
    "the emission one is not available)",""",
    """    "decompose": "the decomposition: decompose",""",
)
patch(
    "assistant.py",
    "chronos: model fit",
    r"""            if self.win._is_chronos():
                return chronos_reading(self.win)
            return readings.model_reading""",
    "            return readings.model_reading",
)
patch(
    "assistant.py",
    "chronos: fit now",
    r"""    def _fit_now(self) -> str:
        if self.win._is_chronos():
            return chronos_reading(self.win)
""",
    "    def _fit_now(self) -> str:\n",
)
patch(
    "assistant.py",
    "chronos: emission",
    r"""        if method == "emission" and self._gui(self.win._is_chronos):
            raise ValueError(
                "the emission decomposition is not available on chronos-2: it reads the "
                "calendar off the target's own history, so the time-scale components would "
                "come back near zero. Use method='meteorology', or train with flaml or lightgbm."
            )
""",
    "",
)
passage(
    "assistant.py",
    "chronos: reading",
    "def chronos_reading(win: MainWindow) -> str:",
    "#: The box written in before its first turn",
    "",
)

# the SCM Studio: ranking donors by their Chronos-2 embeddings
passage(
    "scm_window.py",
    "chronos: similarity controls",
    "        from . import _chronos\n\n        chronos_ok, chronos_why",
    # Ends where the donor-spatial button (normet-py PR #65) begins: it is not
    # chronos, and the passage must not take it down with the ranking's.
    "        self.spatial_btn = run_button(",
    "",
)
patch(
    "scm_window.py",
    "chronos: similarity tab",
    r"""        self.tab_sim = CanvasTab(
            "Rank donors by similarity (Chronos-2) to compare every unit's pre-period with the treated unit's."
        )
        self.tabs.addTab(self.tab_sim, "Similarity")
""",
    "",
)
patch(
    "scm_window.py",
    "chronos: similarity buttons",
    r"""        self.sim_btn.setEnabled(not busy and has_df and self._chronos_ok)
        self.sim_tick_btn.setEnabled(not busy and self._similarity is not None)
""",
    "",
)
passage(
    "scm_window.py",
    "chronos: similarity",
    "    def _run_similarity(self) -> None:",
    # The donor-spatial run and its renderer (normet-py PR #65) sit between the
    # similarity methods and the batch: keep them, take only the ranking's.
    "    def _run_spatial(self) -> None:",
    "",
)

# the Chinese texts of what is gone
patch(
    "ui_zh.py",
    "chronos: names",
    "backend and model names (flaml, lightgbm, chronos-2)",
    "backend and model names (lightgbm, h2o)",
)
#: Their entries, each a whole line.
_CHRONOS_ZH = (
    '    "Similarity": "相似度",\n',
    '    "flaml = AutoML search (uses the search trials below). lightgbm = LightGBM with random hyperparameter search. chronos-2 = zero-shot foundation model; nothing is trained.": "flaml = AutoML 搜索（按下方的搜索次数进行）。lightgbm = 带随机超参数搜索的 LightGBM。chronos-2 = 零样本基础模型，无需训练。",\n',
    '    "Device": "设备",\n',
    '    "Where Chronos-2 runs. auto: CUDA, else Apple Silicon (mps), else CPU. Every Monte-Carlo sample is a full forward pass, so this is the difference between minutes and hours.": "Chronos-2 的运行设备。auto：优先 CUDA，其次 Apple Silicon（mps），否则 CPU。每个蒙特卡洛样本都是一次完整的前向计算，因此这决定了耗时是几分钟还是几小时。",\n',
    '    "Chronos-2 is zero-shot — nothing is trained, so there is no budget, search space or train/test split. The first run downloads about 500 MB of weights. Meteorology enters through the model\'s covariate channel; the ticked features below are what it sees.": "Chronos-2 是零样本模型——无需训练，因此没有时间预算、搜索空间或训练/测试划分。首次运行会下载约 500 MB 的权重。气象通过模型的协变量通道输入；下方勾选的特征就是它看到的内容。",\n',
    '    "Chronos-2 conditions on meteorology through its covariate channel. Tick at least one meteorological feature — without any, the run is a plain forecast, not a de-weathering.": "Chronos-2 通过协变量通道以气象为条件。请至少勾选一个气象特征——否则只是普通预测，而非去气象化。",\n',
    '    "Fine-tune": "微调",\n',
    '    "▶ Fine-tune Chronos-2": "▶ 微调 Chronos-2",\n',
    '    "Adapt the loaded checkpoint to this site\'s own record. The tuned weights replace the model for this session; Load Chronos-2 again to go back.": "用本站点自身的数据微调已载入的检查点。微调后的权重在本次会话中替换原模型；重新载入 Chronos-2 即可恢复。",\n',
    '    "Steps": "步数",\n',
    '    "Optimiser steps. On a CPU this takes a while; a GPU or Apple Silicon helps.": "优化器步数。在 CPU 上需要一段时间；GPU 或 Apple Silicon 会快很多。",\n',
    '    "lora: train small adapters, leave the base weights alone (needs peft). full: update all 119M parameters; overfits a single site\'s record more easily.": "lora：只训练小型适配器，不改动基础权重（需要 peft）。full：更新全部 1.19 亿个参数，更容易对单个站点的数据过拟合。",\n',
    '    "Loading Chronos-2 — first run downloads the checkpoint…": "正在载入 Chronos-2——首次运行会下载检查点…",\n',
    '    "Fine-tuned — normalise again to use the tuned weights.": "已微调——重新归一化以使用微调后的权重。",\n',
    '    "Checkpoint: {s0}": "检查点：{s0}",\n',
    '    "device: {s0}": "设备：{s0}",\n',
    '    "context: {s0} h": "上下文：{s0} 小时",\n',
    '    "horizon: {s0} h": "预测步长：{s0} 小时",\n',
    '    "Covariates: {n0} met + 6 calendar": "协变量：{n0} 个气象 + 6 个日历",\n',
    '    "Rank donors by similarity (Chronos-2)": "按相似度排列供体（Chronos-2）",\n',
    '    "Rank donors by similarity (Chronos-2) to compare every unit\'s pre-period with the treated unit\'s.": "按相似度排列供体（Chronos-2），比较每个单元与处理单元在干预前的表现。",\n',
    '    "Embed every unit\'s outcome before the cutoff with Chronos-2 and rank the others by how alike their dynamics are to the treated unit\'s (cosine). Only the pre-period is read, so the effect cannot leak into the choice.": "用 Chronos-2 对每个单元干预前的结果进行嵌入，并按其动态与处理单元的相似程度（余弦）排序。只读取干预前的数据，因此效应不会影响供体的选择。",\n',
    '        "seeded (= observed)": "种子段（= 观测）",\n',
    '        "Units ranked by Chronos-2 embedding similarity": "按 Chronos-2 嵌入相似度排列的单元",\n',
    '        "Similarity to {s0} before the cutoff (cosine)": "干预前与 {s0} 的相似度（余弦）",\n',
    '        "Session of {s0} restored without its Chronos-2 model, which is not saved: Load Chronos-2 again to go on.": "已恢复 {s0} 的会话，但不含 Chronos-2 模型（模型不保存）：请重新载入 Chronos-2 以继续。",\n',
    '        "Load Chronos-2": "载入 Chronos-2",\n',
    '        "▶ Load Chronos-2": "▶ 载入 Chronos-2",\n',
    '        "Not on chronos-2: it reads the calendar off the target\'s own history.": "chronos-2 不适用：它从目标自身的历史中读取日历。",\n',
    '        "Needs the foundation extra: {s0}": "需要 foundation 扩展：{s0}",\n',
)
for _i, _line in enumerate(_CHRONOS_ZH):
    patch("ui_zh.py", f"chronos: text {_i}", _line, "")
patch(
    "ui_zh.py",
    "chronos: availability texts",
    '        "Chronos-2 needs the \'foundation\' extra ({s0} not installed).": "Chronos-2 需要 \'foundation\' 扩展（未安装 {s0}）。",\n        "Install with: pip install normet[foundation]": "安装方法：pip install normet[foundation]",\n        "Unknown error": "未知错误",\n',
    '        "Unknown error": "未知错误",\n',
)
patch(
    "ui_zh.py",
    "chronos: availability texts, alone",
    'INNER.update(\n    {\n        "Chronos-2 needs the \'foundation\' extra ({s0} not installed).": "Chronos-2 需要 \'foundation\' 扩展（未安装 {s0}）。",\n        "Install with: pip install normet[foundation]": "安装方法：pip install normet[foundation]",\n    }\n)\n',
    "",
)

# normet-py's tests of the backend
passage(
    "tests/test_gui_smoke.py",
    "chronos: tests",
    "def test_chronos_backend_hides_the_training_controls(qapp):",
    "def test_scm_fit_verdict_reads_the_pre_fit_only_when_a_shuffled_series_cannot_match_it(qapp):",
    "",
)

# -- uncertainty decomposition (normet-py PR #58): the box runs R's members ----------------
patch(
    "_panel_analyse.py",
    "unc: member backends are R's",
    '''        self.unc_backend.addItems(["lightgbm", "flaml"])
        self.unc_backend.setToolTip(
            "How each member is trained. lightgbm: a fast random search on "
            "every member.\\nflaml: an AutoML search per member, at the cost of "
            "its budget each."
        )''',
    '''        self.unc_backend.addItems(["lightgbm", "h2o"])
        self.unc_backend.setToolTip(
            "How each member is trained. lightgbm: a fast random search on "
            "every member.\\nh2o: an H2O AutoML search per member, at the cost of "
            "its budget each (needs Java and the h2o R package)."
        )''',
)
patch(
    "_run_analyse.py",
    "unc: no chronos to refuse (its guard calls the deleted _is_chronos)",
    '''        if self._is_chronos():
            self.notify(
                "Not available for chronos-2: its zero-shot forecasts carry no "
                "model form to vary, and the attribution needs several members "
                "each fitted to the record. Train with flaml or lightgbm.",
                key="need-model",
            )
            return
        from .nm import decompose_uncertainty''',
    '''        from .nm import decompose_uncertainty''',
)
patch(
    "_tasks.py",
    "unc: enable on a model alone (no chronos here)",
    '''        self.unc_button.setEnabled(not busy and has_model and not self._is_chronos())
        if not has_model:
            self.unc_button.setToolTip("Train a model first.")
        elif self._is_chronos():
            self.unc_button.setToolTip(
                "Not available for chronos-2 -- train with flaml or lightgbm first."
            )''',
    '''        self.unc_button.setEnabled(not busy and has_model)
        if not has_model:
            self.unc_button.setToolTip("Train a model first.")''',
)
# The Methods paragraph says the R package's name, and cites H2O where normet-py cites FLAML.
patch(
    "methods.py",
    "unc: citation is R's h2o",
    '''        cite = REFERENCES["lightgbm"] if backend == "lightgbm" else REFERENCES["flaml"]''',
    '''        cite = REFERENCES["lightgbm"] if backend == "lightgbm" else REFERENCES["h2o"]''',
)
patch(
    "methods.py",
    "unc: R's name (en)",
    '''                "(normet.decompose_uncertainty): an ensemble of "''',
    '''                "(nm_decompose_uncertainty): an ensemble of "''',
)
patch(
    "methods.py",
    "unc: R's name (zh)",
    '''                f"不确定度分解（normet.decompose_uncertainty）将总方差按来源分摊：以 "''',
    '''                f"不确定度分解（nm_decompose_uncertainty）将总方差按来源分摊：以 "''',
)
# The chronos line of the copied Chinese catalogue, whose string the patched code no longer has.
patch(
    "ui_zh.py",
    "unc: chronos refusal is gone",
    '    "Not available for chronos-2 -- train with flaml or lightgbm first.": "chronos-2 不可用——请先用 flaml 或 lightgbm 训练。",\n',
    "",
)
# normet-py's own test of the step: the chronos row goes (no such backend here), and its
# flaml settings are this window's h2o.
passage(
    "tests/test_gui_uncertainty.py",
    "unc: no chronos test",
    "def test_the_button_greys_for_a_chronos_model(win, qapp):",
    "def test_the_step_runs_and_says_where_the_spread_goes",
    "",
)
patch(
    "tests/test_gui_uncertainty.py",
    "unc: the box's h2o, set",
    '''    win.unc_backend.setCurrentText("flaml")''',
    '''    win.unc_backend.setCurrentText("h2o")''',
)
patch(
    "tests/test_gui_uncertainty.py",
    "unc: the box's h2o, kept",
    '''    assert c["unc_samples"] == 120 and c["unc_models"] == 7 and c["unc_backend"] == "flaml"''',
    '''    assert c["unc_samples"] == 120 and c["unc_models"] == 7 and c["unc_backend"] == "h2o"''',
)
patch(
    "tests/test_gui_uncertainty.py",
    "unc: the box's h2o, restored",
    '''    assert win.unc_backend.currentText() == "flaml"''',
    '''    assert win.unc_backend.currentText() == "h2o"''',
)

# The train panel's other backend here is H2O, not flaml (PR #87's dask of the
# uncertainty tab's backend is the same test on lightgbm against h2o).
patch(
    "tests/test_gui_extra.py",
    "model config budgets use the R backends",
    '''        win.backend_combo.setCurrentText("flaml")
        win.budget_spin.setValue(90)
        win._budget_values["lightgbm"] = 33
        assert win._model_config("lightgbm")["n_trials"] == 33
        win.backend_combo.setCurrentText("lightgbm")
        assert win._model_config("flaml")["max_iter"] == 90
        assert win._model_config("lightgbm")["n_trials"] == 33''',
    '''        win.backend_combo.setCurrentText("h2o")
        win.budget_spin.setValue(90)
        win._budget_values["lightgbm"] = 33
        assert win._model_config("lightgbm")["n_trials"] == 33
        win.backend_combo.setCurrentText("lightgbm")
        assert win._model_config("h2o")["max_models"] == 90
        assert win._model_config("lightgbm")["n_trials"] == 33''',
)

# -- Chronos-2, PR #9: the checkpoint controls, the ICN box and the chronos SCM backend ----
patch(
    "_panel_train.py",
    "chronos: checkpoint import",
    "    QGroupBox,\n    QHBoxLayout,\n",
    "    QGroupBox,\n",
)
patch(
    "_panel_train.py",
    "chronos: wrap_row import",
    "    run_button,\n    wrap_row,\n)",
    "    run_button,\n)",
)
passage(
    "_run_analyse.py",
    "chronos: PDP",
    "        if self._is_chronos():\n            met_vars = [v for v in variables if v not in TIME_VARS]",
    '        self.runner.submit(\n            "pdp",',
    "",
)
patch(
    "_run_train.py",
    "chronos: checkpoint import",
    "from PySide6.QtWidgets import QFileDialog, QMainWindow",
    "from PySide6.QtWidgets import QMainWindow",
)
patch(
    "_run_train.py",
    "chronos: checkpoint methods",
    r'''
    def _save_chronos_checkpoint(self, folder: str | bool | None = None) -> None:
        """Persist the active Chronos-2 checkpoint or LoRA adapter to a folder."""
        if not self._check_model() or not self._is_chronos():
            return
        if not isinstance(folder, str) or not folder:
            from .uilang import panel_caption

            folder = QFileDialog.getExistingDirectory(
                self, panel_caption("Save Chronos-2 checkpoint folder")
            )
            if not folder:
                return
        self.runner.submit(
            "save chronos-2",
            _chronos.save_estimator,
            self._save_chronos_done,
            self._show_error,
            self.model,
            folder,
        )

    def _save_chronos_done(self, saved_path: object) -> None:
        self.statusBar().showMessage(f"Saved Chronos-2 checkpoint to {saved_path}")
        self._log_history("save_chronos", str(saved_path))
        log.info("Saved Chronos-2 checkpoint to %s", saved_path)

    def _load_chronos_checkpoint(self, folder: str | bool | None = None) -> None:
        """Load a previously saved Chronos-2 checkpoint or LoRA adapter folder."""
        if not self._check_data() or not self._is_chronos():
            return
        if not isinstance(folder, str) or not folder:
            from .uilang import panel_caption

            folder = QFileDialog.getExistingDirectory(
                self, panel_caption("Load Chronos-2 checkpoint folder")
            )
            if not folder:
                return
        target = self.target_combo.currentText()
        features = self._selected_features()
        self._pending_features = features
        self.statusBar().showMessage(f"Loading Chronos-2 checkpoint from {folder}…")
        self.runner.submit(
            f"load ({_chronos.BACKEND})",
            _chronos.load_saved_session,
            self._train_done,
            self._show_error,
            self.df_raw,
            target,
            features,
            folder,
            self._selected_device(),
        )
''',
    "",
)
patch(
    "_tasks.py",
    "chronos: checkpoint buttons",
    r"""        self.ft_save_button.setEnabled(not busy and has_model and self._is_chronos())
        self.ft_save_button.setToolTip(
            "Save the current Chronos-2 checkpoint or LoRA adapter to a folder."
            if (has_model and self._is_chronos())
            else "Load or fine-tune Chronos-2 first."
        )
        self.ft_load_button.setEnabled(not busy and has_data and self._is_chronos())
        self.ft_load_button.setToolTip(
            "Load a previously saved Chronos-2 checkpoint or LoRA adapter folder."
            if has_data
            else "Open or load data first."
        )
""",
    "",
)
patch(
    "_panel_analyse.py",
    "chronos: box imports",
    "    QCheckBox,\n    QFileDialog,\n    QFormLayout,\n",
    "    QCheckBox,\n    QFormLayout,\n",
)
patch(
    "_panel_analyse.py",
    "chronos: line edit import",
    "    QLabel,\n    QLineEdit,\n    QListWidget,\n",
    "    QLabel,\n    QListWidget,\n",
)
passage(
    "_panel_analyse.py",
    "chronos: norm box",
    "        self._chronos_norm_box = QWidget()",
    "        self.norm_button = run_button(",
    "",
)
passage(
    "_panel_analyse.py",
    "chronos: norm box handler",
    "    def _chronos_norm_method_changed(self, method: str) -> None:",
    "    def _norm_engine_changed(self, engine: str) -> None:",
    "",
)
patch(
    "main_window.py",
    "chronos: checkpoint buttons",
    "            self.ft_save_button,\n            self.ft_load_button,\n",
    "",
)
patch(
    "scm_window.py",
    "chronos: backend tip",
    '''    "chronos": "Zero-shot Chronos-2 SCM (covariate-conditioned foundation model) — needs foundation extra.",
''',
    "",
)
patch(
    "scm_window.py",
    "chronos: backend availability",
    r"""            if name == "chronos" and not self._chronos_ok:
                self.backend_combo.model().item(idx).setEnabled(False)
                self.backend_combo.setItemData(
                    idx,
                    f"Needs the foundation extra: {chronos_why}",
                    Qt.ItemDataRole.ToolTipRole,
                )
""",
    "",
)
passage(
    "scm_window.py",
    "chronos: fit",
    '            if backend == "chronos":',
    '            if backend == "deweathered":',
    "",
)

# -- normet-py's core/viz subpackages: the examples read the R package's datasets ----
patch(
    "tests/test_gui_transport.py",
    "datasets: the example dump helper",
    """def _example_tdumps(tmp_path, n=2):
    from normet_r_gui.nm.data.datasets import example_traj_dir
""",
    """def _example_tdumps(tmp_path, n=2):
    from normet_r_gui.nm.datasets import example_traj_dir
""",
)
patch(
    "tests/test_gui_transport.py",
    "datasets: the multisite inversion test",
    """    from normet_r_gui.nm import read_trajectory_endpoints
    from normet_r_gui.nm.data.datasets import example_traj_dir
""",
    """    from normet_r_gui.nm import read_trajectory_endpoints
    from normet_r_gui.nm.datasets import example_traj_dir
""",
)
