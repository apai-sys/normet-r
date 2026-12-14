"""What this window does differently from normet-py's, as patches to its copied modules.

``PATCHES[file]`` is a list of ``(label, old, new)``: ``old`` must occur exactly once in
the copied file (imports already pointed at ``nm``), and is replaced by ``new``. See
``vendor_py_gui.py``. Each is here because the window runs the R package: its backends
are lightgbm and H2O (normet-py's flaml and Chronos have no R counterpart), it keeps
its settings and its catalogue of Chinese texts beside normet-py's, and it says R where
normet-py says Python.
"""

PATCHES: dict[str, list[tuple[str, str | tuple[str, str], str]]] = {}


def patch(file: str, label: str, old: str, new: str) -> None:
    PATCHES.setdefault(file, []).append((label, old, new))


def passage(file: str, label: str, start: str, end: str, new: str) -> None:
    """The text from ``start`` up to (not including) ``end`` replaced by ``new``."""
    PATCHES.setdefault(file, []).append((label, (start, end), new))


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

# -- Step 1: the R package's backends, lightgbm (default) and H2O AutoML -----------------
patch(
    "_panel_train.py",
    "chronos: docstring",
    '"""Step 1\'s parameter box: backend, split, budget, seed, device, and fine-tuning."""',
    '"""Step 1\'s parameter box: backend, split, budget, and seed."""',
)
patch(
    "_panel_train.py",
    "chronos: import",
    "from . import _chronos\nfrom ._lists",
    "from ._lists",
)
patch(
    "_panel_train.py",
    "chronos: hbox import",
    "    cfg,\n    hbox,\n    hint_label,",
    "    cfg,\n    hint_label,",
)
patch(
    "_panel_train.py",
    "backends",
    '''        self.backend_combo = make_combo(
            ("flaml", "lightgbm", _chronos.BACKEND),
            on_change=self._train_backend_changed,
            tip="flaml = AutoML search (uses the search trials below).\\nlightgbm = LightGBM with random hyperparameter search.\\nchronos = zero-shot foundation model; nothing is trained.",
        )
        chronos_ok, chronos_why = _chronos.chronos_availability()
        if not chronos_ok:
            cfg(self.backend_combo.model().item(2), enabled=False, tool_tip=chronos_why)''',
    '''        self.backend_combo = make_combo(
            ("lightgbm", "h2o"),
            on_change=self._train_backend_changed,
            tip="lightgbm = LightGBM with random hyperparameter search (fast, default).\\nh2o = H2O AutoML search (uses the search models below; needs Java and the h2o R package).",
        )''',
)
patch(
    "_panel_train.py",
    "budget",
    '''        self.budget_spin, self._budget_label = (
            make_spin(1, 500, 30, tip="AutoML search trials (flaml backend)."),
            Qw.QLabel("Search trials"),
        )
        self._budget_values, self._prev_backend = {"flaml": 30, "lightgbm": 6}, "flaml"
        self._norm_samples_parked, self._decom_samples_parked, self._norm_samples_is_chronos = (
            _chronos.DEFAULT_SAMPLES,
            _chronos.DEFAULT_SAMPLES,
            False,
        )''',
    '''        self.budget_spin, self._budget_label = (
            make_spin(1, 500, 20, tip="Random hyperparameter-search trials (LightGBM backend)."),
            Qw.QLabel("Search trials"),
        )
        self._budget_values, self._prev_backend = {"h2o": 5, "lightgbm": 20}, "lightgbm"''',
)
patch(
    "_panel_train.py",
    "estimators",
    '''        self.estimator_list = make_checklist(
            max_h=96,
            tip="AutoML estimators flaml may try (searched within the search trials).\\nlgbm is the fastest and usually sufficient; tick more to widen the search.",
        )
        for name, tip in (
            ("lgbm", "LightGBM (default, fast)"),
            ("xgboost", "XGBoost"),
            ("xgb_limitdepth", "XGBoost, depth-limited"),
            ("rf", "Random forest"),
            ("extra_tree", "Extra trees"),
            ("histgb", "Histogram gradient boosting (sklearn)"),
        ):
            item = Qw.QListWidgetItem(name)
            item.setFlags(item.flags() | Qc.Qt.ItemFlag.ItemIsUserCheckable)
            cfg(
                item,
                check_state=Qc.Qt.CheckState.Checked
                if name == "lgbm"
                else Qc.Qt.CheckState.Unchecked,
                tool_tip=tip,
            )
            self.estimator_list.addItem(item)
        self._estimator_label, self.seed_spin, self._seed_label = (
            Qw.QLabel("Estimators"),''',
    '''        self.estimator_list = make_checklist(
            max_h=96,
            tip="H2O AutoML algorithms to search over (include_algos), within the model bound.\\nGBM is the fastest and usually sufficient; tick more to widen the search.",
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
            Qw.QLabel("Algorithms"),''',
)
passage(
    "_panel_train.py",
    "chronos: hint and device",
    "        self._chronos_hint = cfg(",
    "        self.train_button = make_btn(",
    "",
)
patch(
    "_panel_train.py",
    "chronos: hint and device rows",
    """            (self._train_cores_label, self.train_cores),
            self._chronos_hint,
            (self._device_label, self.device_combo),
            self.train_button,""",
    """            (self._train_cores_label, self.train_cores),
            self.train_button,""",
)
passage(
    "_panel_train.py",
    "chronos: fine-tuning",
    "        self._ft_box = cfg(Qw.QWidget(), visible=False)",
    "        return box\n\n    def _train_backend_changed",
    "        self._estimator_label.setVisible(False)  # lightgbm first: no search space to pick\n"
    "        self.estimator_list.setVisible(False)\n",
)
passage(
    "_panel_train.py",
    "backend switch",
    "    def _train_backend_changed(self, backend: str) -> None:",
    "    def _selected_estimators(self) -> list[str]:",
    '''    def _train_backend_changed(self, backend: str) -> None:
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
                tool_tip="H2O AutoML models to train (max_models; Stacked Ensembles not counted).\\nThe run stops at this many models, or at the 600 s safety cap.",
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

''',
)
patch(
    "_panel_train.py",
    "model config",
    '''        budget = (
            self.budget_spin.value()
            if backend == current
            else self._budget_values.get(backend, 30 if backend == "flaml" else 6)
        )
        if backend == "flaml":
            return {"max_iter": budget, "estimator_list": self._selected_estimators() or ["lgbm"]}''',
    '''        budget = (
            self.budget_spin.value()
            if backend == current
            else self._budget_values.get(backend, 5 if backend == "h2o" else 20)
        )
        if backend == "h2o":
            return {
                "max_models": budget,
                "max_runtime_secs": 600,
                "include_algos": self._selected_estimators() or ["GBM"],
            }''',
)
patch(
    "_panel_train.py",
    "chronos: device and _is_chronos",
    '''

    def _selected_device(self) -> str | None:
        return None if (choice := self.device_combo.currentText()) == "auto" else choice

    def _is_chronos(self) -> bool:
        return self.backend_combo.currentText() == _chronos.BACKEND''',
    "",
)

# -- _run_train.py: H2O clock & no Chronos -----------------------------------------------
patch(
    "_run_train.py",
    "chronos: docstring",
    '"""Training, Chronos loading/fine-tuning, walk-forward CV, and Model tab renderers."""',
    '"""Training, walk-forward CV, and the Model tab renderer."""',
)
patch(
    "_run_train.py",
    "chronos: import",
    "from . import _chronos\nfrom ._constants",
    "from ._constants",
)
patch(
    "_run_train.py",
    "chronos: backtest levels constant",
    "_BACKTEST_Q = (0.1, 0.5, 0.9)\n",
    "",
)
passage(
    "_run_train.py",
    "chronos: quantile backtest",
    "def quantile_backtest(estimator: Any, df_prep: pd.DataFrame)",
    "def _fold_day(value: Any) -> str:",
    "",
)
patch(
    "_run_train.py",
    "H2O clock: models, not seconds",
    """def flaml_search_seconds(trials: int, n_rows: int) -> float:
    \"\"\"Estimated duration in seconds for a trial-bounded FLAML search.\"\"\"
    return max(1.0, trials * (0.4 + 3.5e-5 * max(0, int(n_rows))))""",
    """def flaml_search_seconds(trials: int, n_rows: int) -> float:
    \"\"\"Estimated duration in seconds for a trial-bounded FLAML search.\"\"\"
    return max(1.0, trials * (0.4 + 3.5e-5 * max(0, int(n_rows))))


def h2o_search_seconds(models: int, n_rows: int) -> float:
    \"\"\"A rough duration for a model-bounded H2O AutoML run, for the task clock.

    Each model is cross-validated (nfolds=5), so one model costs several fits.
    A wrong estimate only shifts the clock's "~... left" reading; the model count
    and the 600 s cap alone stop the search.
    \"\"\"
    return min(600.0, models * (2.0 + 5e-5 * max(0, int(n_rows))))""",
)
patch(
    "_run_train.py",
    "chronos: load",
    """        if backend == _chronos.BACKEND:
            self._run_load_chronos(target, features)
            return
""",
    "",
)
patch(
    "_run_train.py",
    "task clock: H2O's budget",
    """        if backend == "flaml":
            self.task_clock.expect(flaml_search_seconds(self.budget_spin.value(), len(self.df_raw)))""",
    """        if backend == "h2o":
            # H2O trains the model count under a 600 s cap: the clock estimates from
            # the count (LightGBM reports its trials from R).
            self.task_clock.expect(h2o_search_seconds(self.budget_spin.value(), len(self.df_raw)))""",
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
    "        self._render_chronos_model_tab() if self._is_chronos() else self._render_model_tab()",
    "        self._render_model_tab()",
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
    """        if backend == "flaml":
            self.task_clock.expect(
                flaml_search_seconds(
                    self.budget_spin.value() * self.cv_folds_spin.value(), len(self.df_prep)
                )
            )""",
    """        if backend == "h2o":
            # Each fold trains its own model count: the clock expects the run's total.
            self.task_clock.expect(
                h2o_search_seconds(self.budget_spin.value(), len(self.df_prep))
                * self.cv_folds_spin.value()
            )""",
)
passage(
    "_run_train.py",
    "chronos: fine-tuning and checkpoints",
    "\n    def _run_finetune(self) -> None:",
    "            self._selected_device(),\n        )",
    "",
)
patch(
    "_run_train.py",
    "chronos: fine-tuning tail",
    "            self._selected_device(),\n        )",
    "",
)

# -- the shell: the R menu, R's state, R cleaned up on close -----------------------------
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
    "chronos: check",
    "        self._multiscale_raw = self._decom_model = self.chronos_check = self._trend_raw = (",
    "        self._multiscale_raw = self._decom_model = self._trend_raw = (",
)
patch(
    "main_window.py",
    "chronos: fine-tune and checkpoint buttons",
    """            self.ft_button,
            self.ft_save_button,
            self.ft_load_button,
""",
    "",
)
patch(
    "main_window.py",
    "R cleanup",
    """        self.runner.shutdown()
        for win in (self._scm_window, self._data_window, self._transport_window):""",
    """        self.runner.shutdown()
        self._close_r()
        for win in (self._scm_window, self._data_window, self._transport_window):""",
)
patch(
    "_shell.py",
    "R menu",
    '''        _add_specs(
            mb.addMenu("&Window"),''',
    '''        self._build_r_menu(mb)

        _add_specs(
            mb.addMenu("&Window"),''',
)
patch(
    "_shell.py",
    "about",
    '                    f"Version {normet.__version__}",',
    '                    f"Version {normet.__version__} (R)",',
)
patch(
    "_shell.py",
    "about: what",
    '                    "Normalisation, decomposition and counterfactual modelling for environmental time series.",',
    '                    "Normalisation, decomposition and counterfactual modelling for environmental time series, run on the normet R package.",',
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
    """        if self._active is None:
            return
        _thread, worker = self._active""",
    """        if self._active is None:
            return
        from . import _rpc

        _rpc.cancel()  # the R process doing the work is stopped, not left to finish
        _thread, worker = self._active""",
)
patch(
    "app.py",
    "warm up",
    """    def load() -> None:
        for name in ("scipy.stats", "sklearn.linear_model", "flaml.automl"):
            try:
                __import__(name)
            except Exception:  # noqa: BLE001
                pass

    threading.Thread(target=load, name="normet-warm-up", daemon=True).start()""",
    """    def load() -> None:
        try:
            from .nm import _r

            _r.r_check()  # R found, normet loaded: asked once, while the user reads the screen
        except Exception:  # noqa: BLE001
            pass

    threading.Thread(target=load, name="normet-warm-up", daemon=True).start()""",
)

# -- SCM Studio: ML-SCM on the R package's backends; Bayesian SCM is R's own; no Chronos -
patch(
    "scm_window.py",
    "bayesian tip",
    '''    "bayesian": "Bayesian simplex SCM — needs pymc, gives credible bands.",''',
    '''    "bayesian": "Bayesian simplex SCM (MCMC) — gives credible bands.",''',
)
patch(
    "scm_window.py",
    "chronos: backend tip",
    '''    "chronos": "Zero-shot Chronos SCM (covariate-conditioned foundation model) — needs foundation extra.",
''',
    "",
)
patch(
    "scm_window.py",
    "chronos: panel import",
    "        from . import _chronos\n        from ._pages import StepPanel",
    "        from ._pages import StepPanel",
)
passage(
    "scm_window.py",
    "chronos: similarity controls",
    "        chronos_ok, chronos_why = _chronos.chronos_availability()",
    "        self.spatial_btn = make_btn(",
    "",
)
patch(
    "scm_window.py",
    "chronos: similarity rows",
    """            (self.sim_btn,),
            (hbox((self.sim_keep, 1), self.sim_tick_btn),),
            (self.spatial_btn,),""",
    """            (self.spatial_btn,),""",
)
patch(
    "scm_window.py",
    "chronos: backend availability",
    """            if name == "chronos" and not chronos_ok:
                self.backend_combo.model().item(idx).setEnabled(False)
                self.backend_combo.setItemData(
                    idx,
                    f"Needs the foundation extra: {chronos_why}",
                    Qc.Qt.ItemDataRole.ToolTipRole,
                )
""",
    "",
)
patch(
    "scm_window.py",
    "ml backends",
    '''        self.ml_backend_combo = make_combo(("flaml", "lightgbm"))
        self.ml_budget = make_spin(
            1,
            500,
            20,
            tip="AutoML search trials per fit (flaml). Placebo tests refit many\\ntimes — keep this small.",
        )''',
    '''        self.ml_backend_combo = make_combo(
            ("lightgbm", "h2o"),
            tip="lightgbm = LightGBM with random hyperparameter search (fast, default).\\nh2o = H2O AutoML (uses the search models; needs Java and the h2o R package).",
        )
        self.ml_budget = make_spin(1, 100, 5)
        self._ml_budget_label = Qw.QLabel()
        self._ml_budget_values = {"lightgbm": 5, "h2o": 3}
        self._ml_prev_backend: str | None = None  # the first switch keeps nothing''',
)
patch(
    "scm_window.py",
    "ml backend rows",
    '''            ("ML backend", self.ml_backend_combo),
            ("Search trials", self.ml_budget),
            ("Draws", self.bayes_draws),
            (self.fit_btn,),
        ):
            ef.addRow(*row)''',
    '''            ("ML backend", self.ml_backend_combo),
            (self._ml_budget_label, self.ml_budget),
            ("Draws", self.bayes_draws),
            (self.fit_btn,),
        ):
            ef.addRow(*row)
        self.ml_backend_combo.currentTextChanged.connect(self._ml_backend_changed)
        self._ml_backend_changed("lightgbm")''',
)
patch(
    "scm_window.py",
    "ml backend switch",
    "    def _backend_changed(self, backend: str) -> None:",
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
    "chronos: similarity tab",
    '''            (
                "tab_sim",
                "Similarity",
                "Rank donors by similarity (Chronos) to compare every unit's pre-period with the treated unit's.",
            ),
''',
    "",
)
patch(
    "scm_window.py",
    "ml model config",
    '''        return {
            "backend": ml,
            "model_config": {
                "max_iter": self.ml_budget.value(),
                "metric": "r2",
                "estimator_list": ["lgbm"],
                "task": "regression",
            }
            if ml == "flaml"
            else None,
        }''',
    '''        return {
            "backend": ml,
            "model_config": {
                "max_models": self.ml_budget.value(),
                "max_runtime_secs": 60,
                "include_algos": ["GBM"],
            }
            if ml == "h2o"
            else {"n_trials": self.ml_budget.value(), "cv_folds": 3},
        }''',
)
patch(
    "scm_window.py",
    "chronos: similarity buttons",
    """        self.sim_btn.setEnabled(not busy and has_df and self._chronos_ok)
        self.sim_tick_btn.setEnabled(not busy and self._similarity is not None)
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
passage(
    "scm_window.py",
    "chronos: similarity",
    "    def _run_similarity(self) -> None:",
    "    def _run_spatial(self) -> None:",
    "",
)

# -- Methods paragraph: the R package, its backends (LightGBM, H2O AutoML), no Chronos ---
patch(
    "methods.py",
    "h2o reference",
    '    "flaml": "Wang, C., Wu, Q., Weimer, M. and Zhu, E. (2021). FLAML: A fast and lightweight AutoML library. Proceedings of Machine Learning and Systems, 3, 434–447.",',
    '    "h2o": "LeDell, E. and Poirier, S. (2020). H2O AutoML: Scalable automatic machine learning. 7th ICML Workshop on Automated Machine Learning (AutoML).",',
)
patch(
    "methods.py",
    "chronos: no model",
    '    if "build_model" not in ran and "load_estimator" not in ran and not chemistry:',
    '    if "build_model" not in ran and not chemistry:',
)
patch(
    "methods.py",
    "the R package",
    '''        f"气象归一化使用 normet {info.get('version', '')} 完成。记录包含 {target} 的 {info.get('rows', 0):,} 个{info.get('step_zh', '')}观测值，时间范围为 {info.get('start', '')} 至 {info.get('end', '')}。",
        f"Meteorological normalisation was done with normet {info.get('version', '')}. The record held {info.get('rows', 0):,} {info.get('step', '')} observations of {target}, from {info.get('start', '')} to {info.get('end', '')}.",''',
    '''        f"气象归一化使用 normet R 包 {info.get('version', '')} 完成。记录包含 {target} 的 {info.get('rows', 0):,} 个{info.get('step_zh', '')}观测值，时间范围为 {info.get('start', '')} 至 {info.get('end', '')}。",
        f"Meteorological normalisation was done with the normet R package {info.get('version', '')}. The record held {info.get('rows', 0):,} {info.get('step', '')} observations of {target}, from {info.get('start', '')} to {info.get('end', '')}.",''',
)
patch(
    "methods.py",
    "chemistry h2o",
    '''        cites.append(REFERENCES["flaml" if backend == "flaml" else "lightgbm"])
        how_z, how_e = (
            ("FLAML（Wang 等，2021）", "FLAML (Wang et al., 2021)")
            if backend == "flaml"
            else ("LightGBM（Ke 等，2017）", "LightGBM (Ke et al., 2017)")
        )''',
    '''        cites.append(REFERENCES["h2o" if backend == "h2o" else "lightgbm"])
        how_z, how_e = (
            ("H2O AutoML（LeDell 和 Poirier，2020）", "H2O AutoML (LeDell and Poirier, 2020)")
            if backend == "h2o"
            else ("LightGBM（Ke 等，2017）", "LightGBM (Ke et al., 2017)")
        )''',
)
patch(
    "methods.py",
    "h2o automl",
    '''        backend, met, cfg = (
            call.get("backend", "flaml"),
            _met(call.get("covariates")),
            call.get("model_config") or {},
        )
        frac, split, seed = (
            float(call.get("train_fraction", 0.75)),
            str(call.get("split_method", "random")),
            call.get("seed"),
        )
        if backend == "flaml":
            ests, trials, seconds = (
                cfg.get("estimator_list") or ["lgbm"],
                cfg.get("max_iter"),
                cfg.get("time_budget"),
            )
            cites.append(REFERENCES["flaml"])
            en_e, zh_e = _names([str(e) for e in ests], "en"), _names([str(e) for e in ests], "zh")
            how_e = f"by an automated search with FLAML (Wang et al., 2021) over {en_e} " + (
                f"with {trials} trials" if trials is not None else f"within {seconds} s"
            )
            how_z = "用 FLAML（Wang 等，2021）" + (
                f"对 {zh_e} 进行 {trials} 次试验的自动搜索"
                if trials is not None
                else f"在 {seconds} 秒内对 {zh_e} 进行自动搜索"
            )''',
    '''        backend, met, cfg = (
            call.get("backend", "lightgbm"),
            _met(call.get("covariates")),
            call.get("model_config") or {},
        )
        frac, split, seed = (
            float(call.get("train_fraction", 0.75)),
            str(call.get("split_method", "random")),
            call.get("seed"),
        )
        if backend == "h2o":
            ests, models, seconds = (
                cfg.get("include_algos") or ["GBM"],
                cfg.get("max_models"),
                cfg.get("max_runtime_secs"),
            )
            cites.append(REFERENCES["h2o"])
            en_e, zh_e = _names([str(e) for e in ests], "en"), _names([str(e) for e in ests], "zh")
            how_e = f"by an automated search with H2O AutoML (LeDell and Poirier, 2020) over {en_e} " + (
                f"with {models} models" if models is not None else f"within {seconds} s"
            )
            how_z = "用 H2O AutoML（LeDell 和 Poirier，2020）" + (
                f"对 {zh_e} 进行 {models} 个模型的自动搜索"
                if models is not None
                else f"在 {seconds} 秒内对 {zh_e} 进行自动搜索"
            )''',
)
passage(
    "methods.py",
    "chronos: model",
    '    else:\n        call = ran["load_estimator"]',
    '    if "normalise" in ran:',
    "\n",
)
passage(
    "methods.py",
    "chronos: normalisation",
    '    elif "deweather" in ran:',
    '    elif "world_model_frame" in ran:',
    "",
)
passage(
    "methods.py",
    "chronos: icn decompose",
    '    if "icn_decompose_frame" in ran:',
    '    elif "shapley_interactions_frame" in ran:',
    "",
)
patch(
    "methods.py",
    "chronos: shapley elif to if",
    '    elif "shapley_interactions_frame" in ran:',
    '    if "shapley_interactions_frame" in ran:',
)
patch(
    "methods.py",
    "trend: R's name",
    "(normet.trend), was applied to {nm}",
    "(nm_trend), was applied to {nm}",
)
patch(
    "methods.py",
    "trend breaks: R's name (zh)",
    "normet.detect_trend_breaks，最多 {k} 段",
    "nm_trend_breaks，最多 {k} 段",
)
patch(
    "methods.py",
    "trend breaks: R's name (en)",
    "A segmented trend analysis (normet.detect_trend_breaks, up to {k} segments,",
    "A segmented trend analysis (nm_trend_breaks, up to {k} segments,",
)
patch(
    "methods.py",
    "unc: citation is R's h2o",
    '        cites.append(REFERENCES["lightgbm" if backend == "lightgbm" else "flaml"])',
    '        cites.append(REFERENCES["lightgbm" if backend == "lightgbm" else "h2o"])',
)
patch(
    "methods.py",
    "unc: R's name (zh)",
    '            f"不确定度分解（normet.decompose_uncertainty）将总方差按来源分摊：',
    '            f"不确定度分解（nm_decompose_uncertainty）将总方差按来源分摊：',
)
patch(
    "methods.py",
    "unc: R's name (en)",
    '(normet.decompose_uncertainty): an ensemble of',
    '(nm_decompose_uncertainty): an ensemble of',
)
patch(
    "methods.py",
    "chronos: references",
    'REFERENCES["en"] if any(k in ran for k in ("normalise", "deweather")) else []',
    'REFERENCES["en"] if "normalise" in ran else []',
)

# -- the session's code is R: the examples' lines, the script's file ---------------------
patch(
    "_examples.py",
    "my1 in R",
    '''        "df = nm.datasets.load_my1()",
        ("import normet as nm",),''',
    '''        "df <- my1",
        (),''',
)
patch(
    "_examples.py",
    "my1_pm25 in R",
    '''        "df = nm.datasets.load_my1_pm25()",
        ("import normet as nm",),''',
    '''        "df <- my1_pm25",
        (),''',
)
patch(
    "_session.py",
    "chronos: import",
    "from . import _chronos, _settings, commandlog",
    "from . import _settings, commandlog",
)
patch(
    "_session.py",
    "chronos: ft_steps field",
    '    ("ft_steps", "ft_steps", "int", 300),\n',
    "",
)
patch(
    "_session.py",
    "chronos: a new model",
    '            if step in ("build_model", "load_estimator"):',
    '            if step == "build_model":',
)
patch(
    "_session.py",
    "chronos: methods info",
    """        if self.chronos_check is not None:
            info["chronos_pct"] = float(self.chronos_check[0].get("pct_of_prediction", 0.0))
""",
    "",
)
patch(
    "_session.py",
    "an R script",
    '            self, "Save session as script", "normet_session.py", "Python (*.py)"',
    '            self, "Save session as script", "normet_session.R", "R script (*.R)"',
)
patch(
    "_session.py",
    "h2o budget kept",
    '''            "max_iter": self.budget_spin.value()
            if backend == "flaml"
            else self._budget_values.get("flaml", 30),
            "lgb_trials": self.budget_spin.value()
            if backend == "lightgbm"
            else self._budget_values.get("lightgbm", 6),
            "flaml_estimators": self._selected_estimators(),
            "ft_mode": self.ft_mode.currentText(),
            "ft_model": self.ft_model.text(),''',
    '''            "max_models": self.budget_spin.value()
            if backend == "h2o"
            else self._budget_values.get("h2o", 5),
            "lgb_trials": self.budget_spin.value()
            if backend == "lightgbm"
            else self._budget_values.get("lightgbm", 20),
            "flaml_estimators": self._selected_estimators(),''',
)
patch(
    "_session.py",
    "h2o budget restored",
    '''        self._budget_values["flaml"] = c.get("max_iter", c.get("time_budget", 30))
        self._budget_values["lightgbm"] = c.get("lgb_trials", 6)
        self.backend_combo.setCurrentText(_chronos.normalize_backend(c.get("backend", "flaml")))
        b = self.backend_combo.currentText()
        self.budget_spin.setValue(self._budget_values.get(b, 30 if b == "flaml" else 6))
        _set_checked(self.estimator_list, set(c.get("flaml_estimators") or ["lgbm"]))
        self.ft_mode.setCurrentText(c.get("ft_mode", self.ft_mode.currentText()))
        self.ft_model.setText(c.get("ft_model", _chronos.finetune_checkpoint()))
        if nvars := set(c.get("norm_vars") or []):
            _set_checked(self.norm_vars, nvars)
        self.norm_samples.setValue(
            c.get("norm_samples", _chronos.DEFAULT_SAMPLES if self._is_chronos() else 300)
        )''',
    '''        # H2O's model count is saved as "max_models"; lightgbm's trials as lgb_trials.
        self._budget_values["h2o"] = c.get("max_models", 5)
        self._budget_values["lightgbm"] = c.get("lgb_trials", 20)
        self.backend_combo.setCurrentText(c.get("backend", "lightgbm"))
        b = self.backend_combo.currentText()
        self.budget_spin.setValue(self._budget_values.get(b, 5 if b == "h2o" else 20))
        _set_checked(self.estimator_list, set(c.get("flaml_estimators") or ["GBM"]))
        if nvars := set(c.get("norm_vars") or []):
            _set_checked(self.norm_vars, nvars)
        self.norm_samples.setValue(c.get("norm_samples", 300))''',
)
patch(
    "_saved.py",
    "chronos: import",
    "from . import _chronos, _settings",
    "from . import _settings",
)
patch(
    "_saved.py",
    "window names from nm",
    "    from .nm.analysis.rolling import window_column",
    "    from .nm import window_column",
)
patch(
    "_saved.py",
    "chronos: bundle",
    "        chronos = self._is_chronos()\n",
    "",
)
patch(
    "_saved.py",
    "chronos: model",
    """            "model": None if chronos else self.model,
            "chronos": chronos and self.model is not None,
""",
    '            "model": self.model,\n',
)
patch(
    "_saved.py",
    "R script read back",
    '                self, "Load session script", "", "Python (*.py);;All files (*)"',
    '                self, "Load session script", "", "R script (*.R *.r);;All files (*)"',
)
patch(
    "_saved.py",
    "chronos: script trains",
    'if "build_model" not in calls and "load_estimator" not in calls:',
    'if "build_model" not in calls:',
)
patch(
    "_saved.py",
    "R script run",
    '                f"{os.path.basename(path)} is Python and runs as it is written, as running it yourself would. Run only a script you or the window wrote.",',
    '                f"{os.path.basename(path)} is R and runs as it is written, as running it yourself would. Run only a script you or the window wrote.",',
)
patch("_saved.py", "chronos: script bundle", '                "chronos": False,\n', "")
patch(
    "_saved.py",
    "chronos: restored",
    '''        if bundle.get("chronos"):
            self.backend_combo.setCurrentText(_chronos.BACKEND)
            self.notify(
                f"Session of {when} restored without its Chronos model, which is not saved: Load Chronos again to go on.",
                key="restored",
                kind="warn",
                actions=(("Load Chronos", self._run_train),),
            )
        else:
            steps = [s for s in ("train", *_STEPS, "multiscale") if s in self.results]
            self.notify(
                f"Session of {when} restored: {', '.join(steps) if steps else 'the table and its settings'}.",
                key="restored",
            )''',
    '''        steps = [s for s in ("train", *_STEPS, "multiscale") if s in self.results]
        self.notify(
            f"Session of {when} restored: {', '.join(steps) if steps else 'the table and its settings'}.",
            key="restored",
        )''',
)

# -- Help -> User Manual: this window's book where the checkout has it -------------------
patch(
    "manual.py",
    "R checkout",
    "        Path(__file__).resolve().parents[3]",
    "        Path(__file__).resolve().parents[1]",
)
patch(
    "manual.py",
    "R book online",
    'ONLINE = "https://github.com/apai-sys/normet-py/raw/main/docs/manual/{book}"',
    'ONLINE = "https://github.com/apai-sys/normet-r/raw/main/gui/docs/manual/{book}"',
)

# -- _panel_inputs.py: no chronos_check --------------------------------------------------
patch(
    "_panel_inputs.py",
    "chronos: check",
    "        self._benchmark = self.df_prep = self.model = self.chronos_check = self._multiscale_raw = (",
    "        self._benchmark = self.df_prep = self.model = self._multiscale_raw = (",
)

# -- _panel_analyse.py: no Chronos norm box, no ICN engine, H2O for uncertainty ----------
passage(
    "_panel_analyse.py",
    "chronos: norm box",
    "        self._chronos_norm_box, cn_f = _subform(nf)",
    "        self.norm_button = make_btn(",
    "",
)
passage(
    "_panel_analyse.py",
    "chronos: norm box handlers",
    "    def _chronos_norm_method_changed(self, method: str) -> None:",
    "    def _norm_engine_changed(self, engine: str) -> None:",
    "",
)
patch(
    "_panel_analyse.py",
    "icn: engine widget",
    '''        self.decom_engine = make_combo(
            ("standard", "icn"),
            tip="standard: nested normalisation of the trained AutoML model.\\nicn: in-context group-Shapley with the loaded Chronos estimator,\\nbatched over shared weather draws (needs the chronos backend).",
        )
''',
    "",
)
patch(
    "_panel_analyse.py",
    "icn: interactions tooltip",
    '            tip="Also compute exact second-order Grabisch–Roubens indices\\n(standard: Shapley attribution; icn: the in-context coalition bank).",',
    '            tip="Also compute exact second-order Grabisch–Roubens indices\\n(Shapley attribution).",',
)
patch(
    "_panel_analyse.py",
    "icn: engine row",
    '            ("Engine", self.decom_engine),\n',
    "",
)
patch(
    "_panel_analyse.py",
    "unc: member backends are R's",
    '''        self.unc_backend = make_combo(
            ("lightgbm", "flaml"),
            tip="How each member is trained. lightgbm: a fast random search on every member.\\nflaml: an AutoML search per member, at the cost of its budget each.",
        )''',
    '''        self.unc_backend = make_combo(
            ("lightgbm", "h2o"),
            tip="How each member is trained. lightgbm: a fast random search on every member.\\nh2o: an H2O AutoML search per member, at the cost of its budget each (needs Java and the h2o R package).",
        )''',
)

# -- _run_analyse.py: no Chronos / ICN ---------------------------------------------------
patch(
    "_run_analyse.py",
    "chronos: import",
    "from . import _chronos\nfrom ._constants",
    "from ._constants",
)
passage(
    "_run_analyse.py",
    "icn: helper",
    "def icn_decompose_frame(",
    "def shapley_interactions_frame(",
    "",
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
patch(
    "_run_analyse.py",
    "chronos: de-weather dispatch",
    """        if self._is_chronos():
            self._run_normalise_chronos(resample_vars)
            return
""",
    "",
)
patch(
    "_run_analyse.py",
    "chronos: path_conditional backend",
    '                backend="lightgbm" if self._is_chronos() else self.backend_combo.currentText(),',
    "                backend=self.backend_combo.currentText(),",
)
passage(
    "_run_analyse.py",
    "chronos: _run_normalise_chronos",
    "    def _run_normalise_chronos(self, resample_vars: list[str]) -> None:",
    "    def _normalise_done(self, result: pd.DataFrame) -> None:",
    "",
)
patch(
    "_run_analyse.py",
    "chronos: seeded rows",
    """        is_icn = (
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
    """            if seeded:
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
    "        if seeded:\n            tail = (",
    "        self.tab_norm.show_timeseries(render, result, lines=lines)",
    "",
)
patch(
    "_run_analyse.py",
    "icn: decompose setup",
    """        method, engine, options, met = (
            self.decom_method.currentText(),
            self.decom_engine.currentText(),
            {},
            self._met_features(),
        )
        if method == "meteorology" or engine == "icn":""",
    """        method, options, met = (
            self.decom_method.currentText(),
            {},
            self._met_features(),
        )
        if method == "meteorology":""",
)
passage(
    "_run_analyse.py",
    "icn: decompose branch",
    '        if engine == "icn":\n',
    '        if interactions and not self._is_chronos() and method == "meteorology":\n',
    "",
)
patch(
    "_run_analyse.py",
    "icn: interactions guard",
    '        if interactions and not self._is_chronos() and method == "meteorology":\n',
    '        if interactions and method == "meteorology":\n',
)
patch(
    "_run_analyse.py",
    "chronos: decompose",
    """        if self._is_chronos():
            options.update(target="value", backend=_chronos.BACKEND)
        self.runner.submit(
            f"decompose ({method})",
            decompose,
            self._decompose_done,
            self._show_error,
            self.df_prep,
            self.model,
            method=method,
            covariates=met if self._is_chronos() else self.trained_features + list(TIME_VARS),""",
    """        self.runner.submit(
            f"decompose ({method})",
            decompose,
            self._decompose_done,
            self._show_error,
            self.df_prep,
            self.model,
            method=method,
            covariates=self.trained_features + list(TIME_VARS),""",
)
patch(
    "_run_analyse.py",
    "chronos: resolve_series note",
    '                    + ("" if for_events else " (on chronos, a flaml or lightgbm model)")\n',
    "",
)
patch(
    "_run_analyse.py",
    "unc: no chronos to refuse",
    '''        if self._is_chronos():
            self.notify(
                "Not available for chronos: its zero-shot forecasts carry no model form to vary, and the attribution needs several members each fitted to the record. Train with flaml or lightgbm.",
                key="need-model",
            )
            return
        from .nm import decompose_uncertainty''',
    "        from .nm import decompose_uncertainty",
)
passage(
    "_run_analyse.py",
    "chronos: PDP",
    "        if self._is_chronos():\n            if not (met_vars := [v for v in variables if v not in TIME_VARS]):",
    '        self.runner.submit(\n            "pdp",',
    "",
)

# -- _tasks.py: no Chronos buttons or guards ---------------------------------------------
patch("_tasks.py", "chronos: flag", "        chronos = self._is_chronos()\n", "")
passage(
    "_tasks.py",
    "chronos: CV and checkpoint buttons",
    "        cfg(\n            self.cv_button,",
    "        for b in (self.norm_button, self.decom_button, self.roll_button, self.pdp_button):",
    """        cfg(
            self.cv_button,
            enabled=not busy and has_model,
            tool_tip="Train a model first." if not has_model else None,
        )
""",
)
passage(
    "_tasks.py",
    "chronos: rolling and PDP",
    "        if has_model and chronos:",
    "        cfg(\n            self.ms_button,",
    "",
)
passage(
    "_tasks.py",
    "chronos: trend, events, unc buttons",
    '        chronos_emi_tip = "The emission part',
    "        for key, done in (",
    """        for btn, _combo in (
            (self.trend_button, self.trend_series),
            (self.events_button, self.events_series),
        ):
            cfg(
                btn,
                enabled=not busy and has_model,
                tool_tip="Train a model first." if not has_model else None,
            )
        cfg(
            self.unc_button,
            enabled=not busy and has_model,
            tool_tip="Train a model first." if not has_model else None,
        )
""",
)

# -- assistant.py: H2O/LightGBM budget wording & no Chronos ------------------------------
patch(
    "assistant.py",
    "chronos: chain",
    '''    "decompose": "the decomposition: decompose (method='meteorology' on chronos, where the emission one is not available)",''',
    '''    "decompose": "the decomposition: decompose",''',
)
patch(
    "assistant.py",
    "train budget is trials or models",
    '        ("train", "budget"): "the search trials for the model",',
    '        ("train", "budget"): "the search budget: trials or models, as the panel says",',
)
patch(
    "assistant.py",
    "chronos: fit now",
    """    def _fit_now(self) -> str:
        return (
            chronos_reading(self.win)
            if self.win._is_chronos()
            else readings.model_reading(self.win.df_prep, self.win.model)
        )""",
    """    def _fit_now(self) -> str:
        return readings.model_reading(self.win.df_prep, self.win.model)""",
)
patch(
    "assistant.py",
    "chronos: emission",
    '''        if method == "emission" and self._gui(self.win._is_chronos):
            raise ValueError(
                "the emission decomposition is not available on chronos: it reads the calendar off the target's own history, so the time-scale components would come back near zero. Use method='meteorology', or train with flaml or lightgbm."
            )
''',
    "",
)
patch(
    "assistant.py",
    "chronos: trend guard",
    '''        if series == "emission" and self._gui(self.win._is_chronos):
            raise ValueError(
                "the emission part does not exist on chronos: its decomposition cannot make it. Take series='observed' instead, or 'met' once the meteorological decomposition has run."
            )
''',
    "",
)
patch(
    "assistant.py",
    "chronos: trend breaks guard",
    '''        if series in ("emission", "long-term") and self._gui(self.win._is_chronos):
            raise ValueError(
                "the emission part and its separated long-term trend do not exist on chronos: its decomposition cannot make them. Take series='observed' instead, or 'met' once the meteorological decomposition has run."
            )
''',
    "",
)
passage(
    "assistant.py",
    "chronos: reading",
    "def chronos_reading(win: MainWindow) -> str:",
    "def suggested_message(win: MainWindow, called: set[str]) -> str:",
    "",
)

# -- the Chinese texts of what is gone ---------------------------------------------------
_CHRONOS_ZH = (
    '    "Similarity": "相似度",\n',
    '    "flaml = AutoML search (uses the search trials below). lightgbm = LightGBM with random hyperparameter search. chronos = zero-shot foundation model; nothing is trained.": "flaml = AutoML 搜索（按下方的搜索次数进行）。lightgbm = 带随机超参数搜索的 LightGBM。chronos = 零样本基础模型，无需训练。",\n',
    '    "Device": "设备",\n',
    '    "Where Chronos runs. auto: CUDA, else Apple Silicon (mps), else CPU. Every Monte-Carlo sample is a full forward pass, so this is the difference between minutes and hours.": "Chronos 的运行设备。auto：优先 CUDA，其次 Apple Silicon（mps），否则 CPU。每个蒙特卡洛样本都是一次完整的前向计算，因此这决定了耗时是几分钟还是几小时。",\n',
    '    "Chronos is zero-shot — nothing is trained, so there is no budget, search space or train/test split. The first run downloads about 500 MB of weights. Meteorology enters through the model\'s covariate channel; the ticked features below are what it sees.": "Chronos 是零样本模型——无需训练，因此没有时间预算、搜索空间或训练/测试划分。首次运行会下载约 500 MB 的权重。气象通过模型的协变量通道输入；下方勾选的特征就是它看到的内容。",\n',
    '    "Chronos conditions on meteorology through its covariate channel. Tick at least one meteorological feature — without any, the run is a plain forecast, not a de-weathering.": "Chronos 通过协变量通道以气象为条件。请至少勾选一个气象特征——否则只是普通预测，而非去气象化。",\n',
    '    "Fine-tune": "微调",\n',
    '    "▶ Fine-tune Chronos": "▶ 微调 Chronos",\n',
    '    "Adapt the loaded checkpoint to this site\'s own record. The tuned weights replace the model for this session; Load Chronos again to go back.": "用本站点自身的数据微调已载入的检查点。微调后的权重在本次会话中替换原模型；重新载入 Chronos 即可恢复。",\n',
    '    "Steps": "步数",\n',
    '    "Optimiser steps. On a CPU this takes a while; a GPU or Apple Silicon helps.": "优化器步数。在 CPU 上需要一段时间；GPU 或 Apple Silicon 会快很多。",\n',
    '    "lora: train small adapters, leave the base weights alone (needs peft). full: update all 119M parameters; overfits a single site\'s record more easily.": "lora：只训练小型适配器，不改动基础权重（需要 peft）。full：更新全部 1.19 亿个参数，更容易对单个站点的数据过拟合。",\n',
    '    "Loading Chronos — first run downloads the checkpoint…": "正在载入 Chronos——首次运行会下载检查点…",\n',
    '    "Fine-tuned — normalise again to use the tuned weights.": "已微调——重新归一化以使用微调后的权重。",\n',
    '    "Checkpoint: {s0}": "检查点：{s0}",\n',
    '    "device: {s0}": "设备：{s0}",\n',
    '    "context: {s0} h": "上下文：{s0} 小时",\n',
    '    "horizon: {s0} h": "预测步长：{s0} 小时",\n',
    '    "Covariates: {n0} met + 6 calendar": "协变量：{n0} 个气象 + 6 个日历",\n',
    '    "Rank donors by similarity (Chronos)": "按相似度排列供体（Chronos）",\n',
    '    "Rank donors by similarity (Chronos) to compare every unit\'s pre-period with the treated unit\'s.": "按相似度排列供体（Chronos），比较每个单元与处理单元在干预前的表现。",\n',
    '    "Embed every unit\'s outcome before the cutoff with Chronos and rank the others by how alike their dynamics are to the treated unit\'s (cosine). Only the pre-period is read, so the effect cannot leak into the choice.": "用 Chronos 对每个单元干预前的结果进行嵌入，并按其动态与处理单元的相似程度（余弦）排序。只读取干预前的数据，因此效应不会影响供体的选择。",\n',
    '    "seeded (= observed)": "种子段（= 观测）",\n',
    '    "Units ranked by Chronos embedding similarity": "按 Chronos 嵌入相似度排列的单元",\n',
    '    "Similarity to {s0} before the cutoff (cosine)": "干预前与 {s0} 的相似度（余弦）",\n',
    '    "Session of {s0} restored without its Chronos model, which is not saved: Load Chronos again to go on.": "已恢复 {s0} 的会话，但不含 Chronos 模型（模型不保存）：请重新载入 Chronos 以继续。",\n',
    '    "Load Chronos": "载入 Chronos",\n',
    '    "▶ Load Chronos": "▶ 载入 Chronos",\n',
    '    "Not on chronos: it reads the calendar off the target\'s own history.": "chronos 不适用：它从目标自身的历史中读取日历。",\n',
    '    "Needs the foundation extra: {s0}": "需要 foundation 扩展：{s0}",\n',
    '    "The emission part and its separated long-term trend need the emission decomposition, which chronos cannot make: choose the observed target, or train with flaml or lightgbm.": "排放分量及其分离出的长期趋势需要排放分解，而 chronos 无法生成：请选择观测目标，或改用 flaml 或 lightgbm 训练。",\n',
    '    "Not available for chronos -- train with flaml or lightgbm first.": "chronos 不可用——请先用 flaml 或 lightgbm 训练。",\n',
    '    "Not available for chronos — its check is the quantile backtest on the Model tab.": "chronos 不可用——它的检验是模型标签页的分位数回测。",\n',
    '    "Not available for chronos: its zero-shot forecasts carry no model form to vary, and the attribution needs several members each fitted to the record. Train with flaml or lightgbm.": "chronos 不可用：其零样本预测没有可变化的模型形式，而归因需要多个各自拟合到该记录的成员。请用 flaml 或 lightgbm 训练。",\n',
)
for _i, _line in enumerate(_CHRONOS_ZH):
    patch("ui_zh.py", f"chronos: text {_i}", _line, "")
patch(
    "ui_zh.py",
    "chronos: availability texts (TEXTS)",
    '    "Chronos needs the \'foundation\' extra ({s0} not installed).": "Chronos 需要 \'foundation\' 扩展（未安装 {s0}）。",\n    "Install with: pip install normet[foundation]": "安装方法：pip install normet[foundation]",\n    "Unknown error": "未知错误",\n',
    '    "Unknown error": "未知错误",\n',
)
patch(
    "ui_zh.py",
    "chronos: availability texts (INNER)",
    '    "Chronos needs the \'foundation\' extra ({s0} not installed).": "Chronos 需要 \'foundation\' 扩展（未安装 {s0}）。",\n    "Install with: pip install normet[foundation]": "安装方法：pip install normet[foundation]",\n    "only {n0} window(s)',
    '    "only {n0} window(s)',
)

# -- the Assistant's readings: the statistics are R's ------------------------------------
patch(
    "nm/agent/readings.py",
    "R's modStats",
    '''        "Model fit (normet.modStats; 'testing' is the rows held out of training):",''',
    '''        "Model fit (nm_modStats; 'testing' is the rows held out of training):",''',
)
patch(
    "nm/agent/readings.py",
    "R's trend name",
    '            f"Trend analysis on {name} (normet.trend):",',
    '            f"Trend analysis on {name} (nm_trend):",',
)
patch(
    "nm/agent/readings.py",
    "R's trend breaks name",
    '    lines = [f"Segmented trend analysis on {name} (normet.detect_trend_breaks):", ""]',
    '    lines = [f"Segmented trend analysis on {name} (nm_trend_breaks):", ""]',
)

# -- nm/causal/_common.py: route lazy backend lookups to nm.causal (R bridge) ------------
patch(
    "nm/causal/_common.py",
    "R causal backends",
    '''def _resolve_std_backend(name: str) -> Callable[..., dict[str, Any]] | None:
    """Lazy-resolve standard dict-returning SCM backends by lowercase name."""
    if name == "scm":
        from .scm import scm

        return scm
    if name == "ascm":
        from .ascm import scm_ascm

        return scm_ascm
    if name == "sdid":
        from .sdid import sdid

        return sdid
    if name in {"abadie", "did", "mcnnm", "robust"}:
        from .variants import did_baseline, scm_abadie, scm_mcnnm, scm_robust

        return {
            "abadie": scm_abadie,
            "did": did_baseline,
            "mcnnm": scm_mcnnm,
            "robust": scm_robust,
        }[name]
    return None''',
    '''def _resolve_std_backend(name: str) -> Callable[..., dict[str, Any]] | None:
    """Lazy-resolve standard dict-returning SCM backends from the R bridge."""
    from . import did_baseline, scm, scm_abadie, scm_ascm, scm_mcnnm, scm_robust, sdid

    return {
        "scm": scm,
        "ascm": scm_ascm,
        "sdid": sdid,
        "abadie": scm_abadie,
        "did": did_baseline,
        "mcnnm": scm_mcnnm,
        "robust": scm_robust,
    }.get(name)''',
)

# -- normet-py's GUI tests, run on this window -------------------------------------------
def skip(file: str, test: str, reason: str) -> None:
    """A test of something this window does not have: kept, and skipped with the reason."""
    patch(file, f"skip {test}", f"def {test}(", f"@pytest.mark.skip(reason={reason!r})\ndef {test}(")


patch(
    "tests/test_gui_methods.py",
    "about: (R)",
    'assert f"Version {normet.__version__}" in',
    'assert f"Version {normet.__version__} (R)" in',
)
patch(
    "tests/test_gui_multiscale.py",
    "window names from nm",
    "from normet_r_gui.nm.analysis.rolling import window_column",
    "from normet_r_gui.nm import window_column",
)
patch(
    "tests/test_gui_data_tab.py",
    "left out in R",
    'assert "df_kept = df[~left_out]" in',
    'assert "df_kept <- df[!left_out" in',
)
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
    'endswith("df = nm.datasets.load_my1()")',
    'endswith("df <- my1")',
)
patch(
    "tests/test_gui_smoke.py",
    "clock in R",
    '''assert "zone='Asia/Shanghai'" in''',
    '''assert 'zone = "Asia/Shanghai"' in''',
)
passage(
    "tests/test_gui_smoke.py",
    "chronos: tests",
    "def test_scm_window_chronos_fit_calls_run_scm_by_keyword(qapp, monkeypatch):",
    "def test_scm_fit_verdict_reads_the_pre_fit_only_when_a_shuffled_series_cannot_match_it(qapp):",
    "",
)

# Methods: H2O AutoML where normet-py has FLAML.
patch(
    "tests/test_gui_methods.py",
    "h2o run",
    '''        "build_model": {
            "backend": "flaml",
            "covariates": ["ws", "wd", "temp", "date_unix", "day_julian", "weekday", "hour"],
            "split_method": "random",
            "train_fraction": 0.75,
            "model_config": {"time_budget": 30, "estimator_list": ["lgbm"]},''',
    '''        "build_model": {
            "backend": "h2o",
            "covariates": ["ws", "wd", "temp", "date_unix", "day_julian", "weekday", "hour"],
            "split_method": "random",
            "train_fraction": 0.75,
            "model_config": {"max_models": 5, "max_runtime_secs": 600, "include_algos": ["GBM"]},''',
)
patch(
    "tests/test_gui_methods.py",
    "h2o said",
    '    assert "FLAML (Wang et al., 2021) over lgbm within 30 s" in text',
    '    assert "H2O AutoML (LeDell and Poirier, 2020) over GBM with 5 models" in text',
)
patch(
    "tests/test_gui_methods.py",
    "h2o cited",
    '    assert "FLAML" in refs and "Grange" in refs and "LightGBM" not in refs',
    '    assert "H2O AutoML" in refs and "Grange" in refs and "LightGBM" not in refs',
)
patch(
    "tests/test_gui_methods.py",
    "h2o in Chinese",
    '"FLAML（Wang 等，2021）" in text',
    '"H2O AutoML（LeDell 和 Poirier，2020）" in text',
)
patch(
    "tests/test_gui_methods.py",
    "h2o regime chemistry",
    '''        "normalise_regime_frame": {
            "args": [None, "O3", ["NOx", "CO"]],
            "covariates": ["ws"],
            "n_samples": 50,
            "method": "dml",
            "backend": "flaml",
        }
    }
    en = methods_paragraph(info, "en")
    assert "FLAML (Wang et al., 2021) models of the species" in en''',
    '''        "normalise_regime_frame": {
            "args": [None, "O3", ["NOx", "CO"]],
            "covariates": ["ws"],
            "n_samples": 50,
            "method": "dml",
            "backend": "h2o",
        }
    }
    en = methods_paragraph(info, "en")
    assert "H2O AutoML (LeDell and Poirier, 2020) models of the species" in en''',
)
patch(
    "tests/test_gui_methods.py",
    "h2o before the model bound",
    '@pytest.fixture(scope="module")',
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
passage(
    "tests/test_gui_methods.py",
    "chronos: no chronos methods test",
    '@pytest.mark.parametrize(\n    ("call", "needle_en", "needle_zh"),',
    "def test_the_chemistry_engines_speak_without_a_separate_build_model_step():",
    "",
)
passage(
    "tests/test_gui_methods.py",
    "chronos: no icn in decomposition engine methods test",
    "    icn = methods_paragraph(",
    "    inter = methods_paragraph(",
    "",
)

# Saved sessions: a small model (R's lightgbm takes n_trials), and the script is R.
patch(
    "tests/test_gui_saved.py",
    "trials",
    'model_config={"n_iter": 2}',
    'model_config={"n_trials": 1}',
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
    '    assert calls["build_model"]["args"] == [None, "PM2.5"]  # df is a name, not kept',
    '    assert calls["build_model"]["target"] == "PM2.5"',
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
    "tests/test_gui_saved.py",
    "R trend/events script read-back",
    '''def test_script_reads_trend_and_events_calls_and_keeps_trend_result():
    from normet_r_gui import _script

    text = "\\n".join(
        [
            "from normet import build_model",
            "from normet_r_gui._multiscale import compute_multiscale",
            "from normet_r_gui._run_analyse import events_call",
            "from normet_r_gui._trend import trend_breaks_call, trend_call",
            "df_prep, model = build_model(df, 'PM2.5', covariates=['ws', 'wd'])",
            "multiscale = compute_multiscale(df_prep, model, y_inf=y, n_samples=44)",
            "trend_result = trend_call(decomposition, 'emi_total', series_name='x',",
            "    aggregate='monthly', n_bootstrap=200, block_length=12,",
            "    bootstrap_scheme='residual', replicate_estimator='theil-sen')",
            "scores, events = events_call(decomposition, 'emi_total', method='iqr', k=3.5)",
        ]
    )
    calls = _script.read_calls(text)
    assert {"build_model", "compute_multiscale", "trend_call", "events_call"} <= set(calls)
    cfg = _script.config_from_calls(calls)
    assert cfg["ms_samples"] == 44
    assert cfg["trend_series"] == "emission part (emi_total)"
    assert cfg["tre_segments"] == 1
    assert cfg["tre_aggregate"] == "monthly"
    assert cfg["tre_bootstrap"] == "residual"
    assert cfg["tre_estimator"] == "theil-sen"
    assert cfg["tre_block"] == 12
    assert cfg["tre_n_bootstrap"] == 200

    seg_text = (
        "trend_result = trend_breaks_call(decomposition, 'long-term', "
        "max_segments=3, n_bootstrap=300)"
    )
    seg_calls = _script.read_calls(seg_text)
    assert "trend_breaks_call" in seg_calls
    seg_cfg = _script.config_from_calls(seg_calls)
    assert seg_cfg["tre_segments"] == 3
    assert seg_cfg["tre_n_bootstrap"] == 300
    assert seg_cfg["trend_series"] == "long-term trend (separated)"

    assert _script.RESULTS["trend_result"] == "trend"
    made = _script.run_script("df = 1\\ntrend_result = 'kept-trend'\\n")
    assert made["trend_result"] == "kept-trend"''',
    '''def test_script_reads_trend_and_events_calls_and_keeps_trend_result():
    from normet_r_gui import _script

    text = "\\n".join(
        [
            "library(normet)",
            'res <- nm_build_model(df, target = "PM2.5", covariates = c("ws", "wd"))',
            "rolled_14 <- nm_rolling(df_prep, model, window_days = 14, n_samples = 44)",
            "rolled_90 <- nm_rolling(df_prep, model, window_days = 90, n_samples = 44)",
            "rolled_365 <- nm_rolling(df_prep, model, window_days = 365, n_samples = 44)",
            'trend_result <- nm_trend(decomposition, value_col = "emi_total", name = "x", '
            'n_bootstrap = 200, block_length = 12, bootstrap_scheme = "residual", '
            'replicate_estimator = "theil-sen")',
            'events <- nm_detect_events(decomposition, value_col = "emi_total", method = "iqr", k = 3.5)',
        ]
    )
    calls = _script.read_calls(text)
    assert {"build_model", "compute_multiscale", "trend_call", "events_call"} <= set(calls)
    cfg = _script.config_from_calls(calls)
    assert cfg["ms_samples"] == 44
    assert cfg["trend_series"] == "emission part (emi_total)"
    assert cfg["tre_segments"] == 1
    assert cfg["tre_bootstrap"] == "residual"
    assert cfg["tre_estimator"] == "theil-sen"
    assert cfg["tre_block"] == 12
    assert cfg["tre_n_bootstrap"] == 200

    seg_text = (
        'trend_result <- nm_trend_breaks(decomposition, value_col = "long-term", '
        "max_segments = 3, n_bootstrap = 300)"
    )
    seg_calls = _script.read_calls(seg_text)
    assert "trend_breaks_call" in seg_calls
    seg_cfg = _script.config_from_calls(seg_calls)
    assert seg_cfg["tre_segments"] == 3
    assert seg_cfg["tre_n_bootstrap"] == 300
    assert seg_cfg["trend_series"] == "long-term trend (separated)"

    assert _script.RESULTS["trend_result"] == "trend"
    made = _script.run_script('df <- data.frame(x = 1)\\ntrend_result <- "kept-trend"\\n')
    assert made["trend_result"] == "kept-trend"''',
)

# Trend test: Assistant trend reading says R's name.
patch(
    "tests/test_gui_trend.py",
    "the Assistant's trend reading, in R",
    '    assert "Trend analysis on NO2 — emission part (normet.trend)" in said, said[:400]',
    '    assert "Trend analysis on NO2 — emission part (nm_trend)" in said, said[:400]',
)

# Uncertainty tests: no chronos test, h2o where normet-py has flaml.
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
    '    win.unc_backend.setCurrentText("flaml")',
    '    win.unc_backend.setCurrentText("h2o")',
)
patch(
    "tests/test_gui_uncertainty.py",
    "unc: the box's h2o, kept",
    '    assert c["unc_samples"] == 120 and c["unc_models"] == 7 and c["unc_backend"] == "flaml"',
    '    assert c["unc_samples"] == 120 and c["unc_models"] == 7 and c["unc_backend"] == "h2o"',
)
patch(
    "tests/test_gui_uncertainty.py",
    "unc: the box's h2o, restored",
    '    assert win.unc_backend.currentText() == "flaml"',
    '    assert win.unc_backend.currentText() == "h2o"',
)

# Extra tests: H2O instead of flaml.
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

# Transport tests: datasets live directly under nm.datasets.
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

# pandas 3 (Copy-on-Write) hands back read-only arrays from to_numpy(); mask
# the polar grid on a copy, as normet-py's newer plotting does.
patch(
    "nm/viz/plotting.py",
    "pandas 3: mask a copy of the polar grid",
    """    ).to_numpy(dtype=float)
    Z[~np.isfinite(Z)] = np.nan""",
    """    ).to_numpy(dtype=float, copy=True)
    Z[~np.isfinite(Z)] = np.nan""",
)

# The pandas 3 patch above is temporary: normet-py's fix/viz-pandas3-polar
# (20027ff) carries the same one-line change, so the patch is dropped when the
# window is next synced to a commit that contains it (the anchor is then gone
# and vendor_py_gui.py stops, naming this patch, until it is deleted).
