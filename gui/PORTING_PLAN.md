# R GUI = normet-py's GUI on the R package — work in progress

Steps 1-10 done (see Progress).

## Goal (from the user)

1. GUI in Chinese — **done** (commit "GUI in Chinese…", before this WIP commit).
2. Make the R GUI's interface identical to normet-py's, screen by screen — **in progress**.
3. MCP / agent tool layer for normet-r — **not started in code** (design below).
4. GUI AI Assistant and user manual — **not started** (comes with step 2: py's
   `assistant.py`, `chatview.py`, `manual.py` are already vendored).

## Approach chosen for step 2

The R GUI *is* normet-py's GUI code, vendored, with every analysis routed to R:

- `gui/tools/vendor_py_gui.py <normet-py checkout>` copies `src/normet/gui/*.py` into
  `gui/normet_r_gui/` and the pure-Python library modules it needs into
  `gui/normet_r_gui/nm/` (style, figstyle, plotting, io/tables, io/trajectory, io/gdas,
  utils/*, causal/diagnostics, causal/bands, agent/llm, agent/mcp_http,
  agent/readings), rewrites `normet` imports to `nm`, renames the QSettings key to
  `normet-r-gui`, and applies the patches in `gui/tools/r_patches.py` (fails loudly if
  a patch no longer matches). Re-run it at each future sync.
- Hand-written (not vendored), R-specific:
  - `normet_r_gui/_rpc.py` + `normet_r_gui/rpc.R`: generic call into R
    (`Rscript rpc.R request.json`); DataFrames cross as CSV + column types, models as
    `nm_save_model` folders, other R objects as .rds handles; R log lines stream into
    the window's log; `_rpc.cancel()` kills the running R process.
  - `normet_r_gui/nm/__init__.py`, `nm/_r.py`: normet-py's API (build_model,
    normalise, decompose, rolling, pdp, modStats, ml_predict, fetchers, trajectories,
    make_run, generate_html_report) implemented by calling the R functions, returning
    normet-py's shapes (date index, `(df_prep, model)`, …).
  - `nm/causal/__init__.py` (SCM estimators, placebo, bands, scm_all via R),
    `nm/causal/run_scm.py`, `nm/datasets.py`, `nm/io/__init__.py`,
    `nm/utils/__init__.py`, `nm/agent/__init__.py`.
  - `normet_r_gui/_r_shell.py`: R menu (Locate Rscript…, Check R environment), R
    status label, R cleanup on close.
  - `normet_r_gui/ui_zh_r.py`: Chinese texts only this window has.
- Backends: lightgbm (default) and h2o; py's flaml ↔ R's h2o (time budget +
  include_algos). Chronos-2 is not in this window: `_chronos.py` is not vendored, and
  `r_patches.py` takes out everything that read it (backend, device, fine-tuning,
  seeded rows, Model tab, Methods sentence, the SCM Studio's similarity ranking,
  its Chinese texts and tests; the manual's Chronos sections too).
- R package fix made for this: `nm_feature_importance()` now handles LightGBM
  (`R/nm_utils_features.r`, test in `tests/testthat/test-lightgbm.r`).

### Verified so far
- `_rpc` round trip (types, errors, models) works; R outputs of build_model,
  modStats, normalise, decompose (both methods), pdp, run_scm, placebo_in_space match
  py's column names (R gives `date` as a column; `nm/_r.py` sets it as the index).
- `MainWindow()` constructs offscreen with the vendored code.

### Next steps (in order)
1. Run the vendor script once more and check `app.py` starts (`python -m normet_r_gui`).
2. Walk each workflow offscreen against R on `my1` (as py's
   `docs/manual/make_figures.py` does): open data, train (lightgbm), normalise,
   decompose emission/meteorology, rolling, multi-scale, PDP; fix shape mismatches in
   `nm/_r.py` (weekday factor levels Mon..Sun vs py's 1..7; pdp `grid_points`/`n_cores`
   accepted by `nm_pdp`?; rolling output columns `rolling_*`).
3. SCM Studio: every backend, placebo in space/time, uncertainty bands, all units;
   patch the ML-SCM backend combo (flaml/lightgbm → lightgbm/h2o).
4. Data Studio (UK data fetch, Open-Meteo/ERA5) and Transport Studio (tdump build,
   GDAS1, HYSPLIT run, join).
5. R-specific rewrites of: `commandlog.py` (write the session as an R script of
   nm_* calls), `methods.py` (Methods paragraph naming R functions), `_session.py`
   (save/load: copy model folders into the .normet file), `_examples.py`
   (code strings in R), Help → manual link.
6. Old R-GUI files now unused: `rbridge.py`, `bridge.R` — delete once nothing imports
   them; update `pyproject.toml` package-data (`rpc.R` instead of `bridge.R`) and
   `packaging/normet_r_gui.spec`.
7. Port py's GUI tests (`tests/test_gui_*.py`) that apply; update
   `gui/tests/test_uilang.py` for the new window (tab names have no ①②③ now).
8. Screenshot both GUIs side by side (py: `docs/manual/figures/*.png`) and fix any
   remaining visual difference.
9. Then step 3 (MCP): R-native stdio JSON-RPC server `nm_mcp_server()` in the R
   package mirroring normet-py's `normet-mcp` tools (inspect_data, start_do_all,
   start_decompose, start_scm, start_cv, job_status, cancel_job, list_jobs,
   read_run, read_result, figure, write_report), jobs = R scripts run by Rscript in
   their own folders (job.json/started.json/exit.json as in normet/agent/jobs.py),
   readings as text like normet/agent/readings.py.
10. Then step 4: Assistant (vendored `assistant.py`) on that tool layer; manual for
    the R GUI (adapt py's `docs/manual/*.tex`).

## Progress (2026-10-20): steps 1-7 done, uncommitted on this branch

1. Vendor sync clean (`vendor_py_gui.py ../normet-py --check`: nothing to change);
   the window starts and asks R at startup (`_r_shell.py`).
2. Main window walked on my1 (`gui/tools/walk_gui.py`, offscreen, PNGs to
   `gui/tools/figures_<lang>/`): train, normalise, decompose both ways, rolling,
   multi-scale, PDP. Fixed: rolling shape (`nm/_r.py: rolling_shape`), PDP on the
   weekday factor (R), R's log lines at R's level in the window's log.
3. SCM Studio: every backend on ULEZ against py's manual (scm −18.15 vs −18.14;
   abadie, robust, did as py). R fixes: `nm_scm` ridge augmentation = py's exact LOO
   RidgeCV (`.nm_ridge_loo`); `nm_scm_abadie` simplex weights (quadprog);
   `nm_bayesian_scm` a working MCMC (matches py's NUTS); placebo-in-time candidate
   dates as py; H2O started only when an H2O backend runs. ML backends lightgbm/h2o.
4. Data Studio (UK AQ, Open-Meteo) and Transport Studio (tdump build, join, a stub
   HYSPLIT run and its stop) work; a real GDAS1 + HYSPLIT run not tried here.
   Stopping a run now kills what R started too (`_rpc._kill_tree`).
5. Own modules (not vendored): `commandlog.py` writes the session as R
   (`library(normet)`, `res <- nm_build_model(...)`, multi-scale as its
   `rolled_<days>` runs), recorded by dry-running each `nm/_r.py` call
   (`_rpc.capture`); `_script.py` reads a saved script back through R's parser
   (`.gui_read_calls`) and runs it (`.gui_run_script`). Patches: methods (H2O
   AutoML/LightGBM), examples (`df <- my1`), session/saved (R script), manual root.
   A session (.normet) carries its R model folders inside it (`RObject` pickling).
6. `rbridge.py`/`bridge.R` deleted; pyproject/spec/build_dmg ship `rpc.R`.
7. normet-py's GUI tests vendored into `gui/tests/` by the same script (patches
   under `tests/...` in `r_patches.py`; Chronos tests removed); plus
   `test_commandlog.py`, `test_trajjoin.py`, `test_uilang.py`. Whole suite:
   `python -m pytest gui/tests` → 105 passed, 6 skipped.

## Progress (2026-10-20, continued): steps 8-10

8. Side by side with normet-py's `docs/manual/figures`: every screen the same. Fixed on
   the way: the R status label kept short (`R 4.4.1`, the rest in its tooltip); the
   command log's dry run no longer logs (`_rpc.capture` mutes the capturing thread);
   Cancel/close end what R started too (`_rpc._kill_tree`: HYSPLIT ran on in a
   process group of its own). Remaining differences are numbers (LightGBM/R vs
   FLAML/py) and normet-py's own newer code (its screenshots predate its "Auto"
   button).
9. `nm_mcp_server()` (R/nm_mcp_server.r) serves normet-py's 13 `normet-mcp` tools by
   the same names over stdio JSON-RPC, with no SDK; jobs are R scripts (`job.R`) run
   by Rscript in their own folders (R/nm_agent_jobs.r, `~/.normet/mcp-r`), readings
   ported from py's readings.py (R/nm_agent_readings.r, identical text on the same
   table), figures in ggplot2 (R/nm_agent_tools.r). `nm_agent_tool()` calls a tool
   from R. Checked with the MCP Python SDK's own client; tests/testthat/test-mcp.r.
   Fixed: `nm_save_run()` recursed forever on the package version.
10. The Assistant works as vendored (its tools read the window, R's results); its
    model-fit reading names nm_modStats. The manual: normet-py's two books vendored
    into `gui/docs/manual/` by the same script and rewritten by
    `gui/tools/manual_patches.py` (installation, LightGBM/H2O, no Chronos-2, R
    function names, the R command log, scripting in R and `nm_mcp_server()`,
    defaults, files, troubleshooting, this window's numbers); figures by
    `gui/tools/walk_gui.py` (now writing to docs/manual/figures, figures_zh); built
    with `gui/docs/manual/build.sh`; bundled by the spec; Help -> User Manual opens
    it (online: this repo's). py's tests/test_manual.py vendored too. Built: English
    54 pages, Chinese 57.
- Also: glmnet, declared but never called, dropped from DESCRIPTION Imports (R CMD
  check's only NOTE); `gui/` added to .Rbuildignore; the pkgdown `docs/` ignore
  anchored to the root (`/docs/`) so gui/docs/manual is tracked.
- Tests: `gui/tests` all pass file by file (the 6 Chronos tests removed); R testthat
  0 failures, 668 expectations.

## Sync with normet-py main at 7111b71 (PRs #30-#38)
- Re-vendored: Log and Command Log are windows of their own (View → Log…, Command
  Log…), the Assistant takes the window's whole height and reads as a chat, result
  pages on the window's ground, Decompose keeps both methods (a Method selector; saved
  sessions keep both), Groups shown only for meteorology, Multi-scale has a Resolution.
  py's new tests come with it and pass on R.
- Manual: the "log dock" and "failed task" patches redone for py's new "The log and the
  Assistant" section; walk_gui.py grabs the Command Log window as make_figures.py does.
- Packaging: the GUI declares pyarrow, openpyxl and xlrd (Open Data reads Parquet,
  Feather and Excel through pandas here too), the spec names them as hidden imports and
  leaves torch/chronos out (build_dmg.sh too), build_dmg.sh checks for them. Not ported: py's
  collect_data_files (the examples come from the R package) and the NCCL exclusion
  (no xgboost here).

## Sync with normet-py main at ec16d54 (PRs #39-#42)
- The task clock (#39): the status bar says each task's time so far, share done and
  time left. py's share comes from `normet.utils.progress` reports in its library
  loops; here those loops are R's, so the reports were ported to R:
  `R/nm_utils_progress.r` (`.nm_progress_listening/_part/_report`, the same design),
  reported where py reports (normalise's batches, rolling's windows, the emission
  decomposition's steps and the attribution's coalitions, LightGBM's trials, the
  receptor times of `nm_run_back_trajectories`). rpc.R listens and writes
  `NM_PROGRESS <share>` lines; `_rpc._forward` hands them to the thread's listener
  (`nm/utils/progress.py`, vendored), not to the log. H2O's time budget takes FLAML's
  place for `TaskClock.expect`. Tests: tests/testthat/test-progress.r,
  gui/tests/test_rpc_progress.py, and py's tests/test_progress.py (its rolling test,
  of py's Python rolling, skipped).
- #40 (Data Studio always fetches meteorology), #41 (Transport Studio panel in two
  pages), #42 (About with the app's icon): re-vendored; the icon comes over byte for
  byte (`GUI_ASSETS` in vendor_py_gui.py) to `normet_r_gui/assets/`, shipped as
  package data and by the spec. Manual patches redone for the new Cancel and CDS text.
- Rolling's windows keep R's column names (`window_01`…, from 1) in the window's
  table, export and saved sessions, instead of being renamed to normet-py's
  `rolling_0`… (`nm/_r.py: rolling_shape`); the vendored lookups (`_run_analyse.py`,
  `_multiscale.py`) and the multi-scale test are patched to match.
- Then normet-py main at aeff5f3 (#43, #36): the task clock ignores a time budget given
  with no task running (vendored with its test); #36 is py's own figures and PDFs.

## Sync with normet-py gui/assistant-like-cume (#48) and gui/data-overview
- The Assistant as cume's (next message on Tab, Apply that trains, copies, find, the
  status line, the whole API as tools, cume's harness) comes over as it is. Its
  carry_out and api_help run R here: `normet_r_gui/_code.py` is this window's own
  (SKIP_GUI), calling rpc.R's `.gui_run_code` (the code in an env with df, df_prep,
  model) and `.gui_api_help` (the package's Rd pages). Test: tests/test_r_assistant.py.
- normet-py #44-#47 adopted R's window names: the window-name patches are gone;
  `nm.window_column(s)` stand in for normet.analysis.rolling's; nm_rolling pads to two
  digits at least, as normet-py does.
- Start-up: `packaging/launcher.py` is normet-py's (a kept font cache, a splash):
  21.5 s to the window before, 3.0 s after (measured on the DMG).
- The Data tab (overview with rows picked and left out, cycles, wind, statistics) is
  vendored; the rows left out are written by this window's own `commandlog.exclude`
  as R (`df_kept <- df[!left_out, , drop = FALSE]`).
- Bilingual as cume's (normet-py #49): the report's language is picked under File →
  Export HTML Report or the HTML report button (kept in this window's settings,
  `normet-r-gui`); uilang's label heads and multi-line texts; a Chinese walk of the
  window leaves only names and codes in English. ui_data.png grabbed from this window
  (both languages).
- workers.py: a task's thread that ended after its window was gone raised "Signal
  source has been deleted" (the end of the transport tests); fixed in normet-py.

## Sync with normet-py main at af8bf22 (PRs #52, #53, #56, #57)
- Vendor source is the committed tree at `af8bf22`, extracted with `git archive`
  (the normet-py working tree carries uncommitted uncertainty-tab work that is not
  ported; its delta over af8bf22 is only that tab).
- R core first: `nm_trend` / `nm_trend_breaks` (Mann-Kendall with the seasonal variant,
  Theil-Sen with the Sen 1968 interval, the AR(1) residual diagnostic, the moving-block
  bootstrap; the segmented fit is a greedy search gated by BIC and by the block-bootstrap
  p of the search over every candidate position), `nm_verification`, `nm_uncertainty`;
  the agent readings and tools, the MCP registration; the testthat suite green.
- The GUI re-vendors af8bf22: `_trend.py` (the series, the auto seasonal, the verdicts,
  the figures), the Trend tab and its box, the runner's `_run_trend` (segments 1 is the
  single-slope test, 2-4 the segmented fit, which moves an emission-part choice to the
  separated long-term trend), the session's saved trend result, the Assistant's trend
  tools, the methods paragraph. normet-py's own GUI tests come over too
  (`tests/test_gui_trend.py`), running R here.
- R-own: `nm/analysis/trend.py` holds normet-py's dataclasses as they are (the window
  reads the results as those, and `_saved.py` checks their names); `nm/_r.py`'s
  `trend` / `detect_trend_breaks` call `nm_trend` / `nm_trend_breaks`. A datetime-indexed
  series crosses as a frame with its date column and the series' own column (a bare
  vector would lose its index); a positional one crosses as its values.
- `rpc.R` encodes the `nm_trend*` results plain (the window's dataclasses read them; a
  classed object would cross as an .rds handle); `commandlog` writes
  `nm_trend(df_prep, value_col = "column", ...)` in place of the window's constructed
  series (`'long-term'` is the separated component R computes from `date_unix + emi_base`).
- `r_patches.py`: the trend's chronos tooltip and the Assistant's two chronos guards
  (the vendored trend tools call the deleted `_is_chronos`), the methods paragraph's R
  names, the readings' R names. `vendor_py_gui.py` fixed: its import rewrite added a
  superfluous dot to a library module's dotted subpaths (`nm/agent/readings.py`'s trend
  import came back as `...analysis.trend`); `nm/__init__.py` now exports
  `scm_diagnostics` at the top level, as normet-py's `normet` does (the readings reach
  it there).
- The manual: the run-buttons table re-patched for af8bf22 (its new trend row, the
  Chronos rows out); the English book was missing the trend section's cross-reference
  the Chinese one has (af8bf22's own mismatch); the trend section's quoted numbers and
  both screenshots are this window's (`walk_gui.py` gained the trend walk, and restores
  the visible tab before the decomposition's figure, where the ticked
  run-after-each-decomposition tick has already started the trend).

## Sync with normet-py main at 0569833 (PRs #58, #59, #60)
- Only PR #58 (the uncertainty step in the window) has a part for this window. PRs #59
  and #60 (quantile calibration on a held-out span, and the counterfactual's
  calibrated band) are `foundation`-only — they calibrate Chronos-2's zero-shot
  quantile bands and are used by nothing the window or the R package can reach — so
  they are not ported. The vendor source is the committed tree at `0569833`
  (`git archive`); the GUI files it copies differ from af8bf22's by exactly #58's.
- The R core was already here from af8bf22 (`nm_uncertainty.r`, its result class with
  summary/as.data.frame/plot/print, tests green). Fixed on the way:
  `nm_decompose_uncertainty` now hands `nm_prepare_data` only the external covariates
  and checks the full list after preparing, as `nm_build_model` does — the window
  names the calendar columns with the met ones and they are not in the raw table.
- The GUI re-vendors #58: `_uncertainty.py` (the tab's words and verdicts), the
  Uncertainty box under Trend on the Decompose page (Models, Samples, Member
  backend), the Uncertainty tab and its light, the runner's `_run_unc`, the session's
  saved run and its config rows, the Methods lines. normet-py's own GUI test comes
  over too (`tests/test_gui_uncertainty.py`), running R here — and it runs: the
  window's covariates, three members and their verdicts come from R.
- R-own: `nm/analysis/uncertainty.py` holds normet-py's `UncDecomposition` as it is
  (the tab reads its `summary()`/`plot()`; the saved session pickles it whole);
  `nm/_r.py`'s `decompose_uncertainty` calls `nm_decompose_uncertainty` and fills it.
  `rpc.R` encodes `nm_unc_decomposition` plain, like the trend results (a classed
  object would cross as an .rds handle); `commandlog` writes
  `nm_decompose_uncertainty(df, target = "column", ...)`.
- `r_patches.py`: the Member backends are lightgbm/h2o (normet-py's lightgbm/flaml)
  and h2o's budget is its runtime, as on the Train page; the step's and the enable
  rule's chronos guards go (the vendored code calls the deleted `_is_chronos`); the
  Methods paragraph says R's name and cites H2O where normet-py cites FLAML; the
  Chinese line of the chronos refusal goes. The vendored test: the chronos row goes,
  and its flaml settings are this window's h2o.
- The manual: the Uncertainty section lands in both books with R's names, h2o for
  flaml and `nm_do_all_unc` for py's pipeline; its quoted numbers and both
  screenshots are this window's own (`walk_gui.py` gained the uncertainty walk: MY1,
  three members sharing 50 draws, lightgbm). The API table row for
  `nm_decompose_uncertainty` is written inside the scripting passage's rewrite,
  which covers that chapter's function table whole — the copied row falls inside it.

## Sync with normet-py main at 48bee46 (PR #61: the SCM pre-trend test)

- PR #61 is `causal`-side and portable: `pre_trend_test`, the pre-period
  parallel-trends check (the OLS slope of the pre-period residuals with its
  classical two-sided t-test, and the RMSPE of the final third over that of
  the first two thirds, read together as a traffic light). It touches no GUI
  file; it lands in the window through the already-vendored `causal/diagnostics.py`
  and `agent/readings.py`.
- GUI: `causal/prediagnostics.py` joins the vendor LIBRARY (it is pure
  numpy/pandas, its scipy import lazy like the trend module's), so
  `scm_diagnostics` gains `pre_trend` and the vendored reading quotes it
  unchanged; `nm/causal/__init__.py` and `nm/__init__.py` export `pre_trend_test`
  and `PreTrend` the way normet-py's `normet` does.
- R core: `R/nm_causal_pre_trend.r` ports `pre_trend_test` (and the `PreTrend`
  dataclass as a classed list with a `print` method) — the t-test is `pt()`,
  so the R port needs no scipy; the verdict strings are normet-py's bytes,
  `nan`/`inf` included. `nm_scm_diagnostics` gained the `pre_trend` element and
  the R agent's SCM reading the two rows and the verdict line (mirroring the
  `readings.py` diff). `rpc.R` encodes `nm_pre_trend` plain, as it does the
  other classed results.
- Tests: `tests/testthat/test-pre-trend.r` mirrors `tests/test_prediagnostics.py`
  on the same fixture (the clean panel stays quiet; an injected ramp fails;
  late noise says caution-deteriorates; a bare frame and a list read the same;
  four pre-period points are `insufficient`; `nm_scm_diagnostics` and
  `nm_run_scm` feed it).

## Sync with normet-py main at 6e8555d (PR #62: the event-study figure)

- PR #62 adds `plot_event_study` to `causal/bands.py` — the visual companion
  of #61's pre-trend test — and touches no GUI file and no manual file (its
  guide and notebook changes are not vendored). The window takes it with the
  re-vendored `bands.py`; `nm/causal/__init__.py` exports it beside the other
  bands figures (the window's `nm/__init__` top level mirrors only what the
  readings reach, and `effect_bands_*` never did, so neither does this).
- R core: `nm_plot_event_study()` in `R/nm_causal_bands.r`, a ggplot mirror —
  event time (a period count), pre-period `neutral` and post-period
  `modelled`, the band's `lw=0` alpha-0.18 ribbon over the post period only,
  `.zero_line()` and `.cutoff_line(0)`, the labels through `.say()`. A
  date-carrying band matches post rows on the shared epoch scale (a Date band
  meets a POSIXct frame); an event-time band aligns by row position, as in
  normet-py. `tests/testthat/test-event-study.r` mirrors the four
  `test_bands.py` additions (event-time split, ci_lo/ci_hi winning, date
  alignment, the four rejections).

## Sync with normet-py main at 0083f53 (PR #65: donor spatial diagnostics)

- PR #65 adds `causal/spatial.py` (haversine, bearing, the per-donor table and
  the pool summary), a `spatial` section to `scm_diagnostics` (optional
  `panel`/`donors`/`treated_unit`/coordinate arguments; absent them the output
  is unchanged), the Spatial tab of the SCM Studio (Latitude/Longitude column
  pickers, "Show donor layout" button, a compass map of the checked donors
  around the treated unit), and 19 Chinese texts.
- Window: `causal/spatial.py` joins the vendored library (LIBRARY); the
  re-vendored `diagnostics.py` carries the spatial section, `scm_window.py`
  the tab, `ui_zh.py` the texts. The window's `nm/causal/__init__.py` exports
  the four names as normet-py's `causal` does; `nm/__init__`'s top level keeps
  mirroring only what the readings reach, so they stop at the `causal` level.
- R core: `R/nm_causal_spatial.r` — `nm_haversine()`, `nm_bearing()`
  (vectorised, base R; R's `%%` gives the [0, 360) wrap for free),
  `nm_donor_spatial_summary()` (one coordinate fix per unit, read as the
  median of its rows) and `nm_spatial_summary()` (`sector_coverage` is a
  named integer vector in bearing order — the R shape for normet-py's
  (label, count) pairs). `nm_scm_diagnostics()` gains the same arguments and
  the `spatial` element (`donors` table plus the pool scalars), skipping
  exactly where normet-py skips. Two R gotchas cost a round each:
  `as.numeric()`/`as.vector()` drop the names of a named vector (the donor
  weights), and `as.integer()` on a `table` returns an unnamed vector, so the
  coverage subset must come before the conversion.
- Tests: `tests/testthat/test-causal-spatial.r` mirrors
  `tests/test_causal_spatial.py` in full — the primitives against the values a
  spherical Earth has to give, the constructed triangle (N/E/S about the
  treated unit, a named-but-unfixed GHOST), the median-of-fixes reading, the
  weight pass-through, the two rejections, the centroid/coverage readings,
  and the `nm_scm_diagnostics` wiring on a fitted 160-day panel.

## Sync with normet-py main at 0083f53 (PR #66: staggered adoption)

- PR #66 adds `run_scm_staggered` to `causal/batch.py`: several treated units,
  each with its own cutoff, each fit by its own `run_scm` with the other
  treated units excluded from every run's donor pool; per-unit placebo-in-space
  p-values and the cross-unit permutation test on the `mean` row (donor-only
  reference). No GUI file, no manual file in this PR (the manual's section is
  PR #67).
- R core: `R/nm_causal_staggered.r` with `nm_run_scm_staggered()`, built on
  `nm_run_scm()`. `cutoff_dates` is a named character vector (normet-py's dict
  form) or an unnamed one aligned with `treated_units`; a value of another
  shape is rejected. The real and placebo jobs share one pool, as in normet-py:
  the `scm` backend runs it on a PSOCK cluster with the `nm_scm_all()` idiom
  (makeCluster + doSNOW + foreach, failures come back flagged so the caller can
  name the failed run); the other backends run the same jobs in order, because
  their H2O lifecycle does not cross workers. `tests/testthat/test-causal-staggered.r`
  mirrors `tests/test_causal_staggered.py` in full — the step read almost
  exactly with the minimum p, the null at p = 1, the summary rows, the two
  cutoff forms agreeing, the explicit pool at 0.2, `post_agg = "sum"`, and the
  seven guards.
- Window: nothing to take — normet-py's PR touches no GUI file, and the window
  has no staggered surface of its own.

## Sync with normet-py main at 0083f53 (PR #63: log-scale fits)

- PR #63 adds `log1p_target`/`expm1_columns` to `utils/prepare.py`, a
  `log_transform` flag to `normalise` (the flag joins the cache key; every
  result column comes back through `expm1`), `do_all` (the prepared frame it
  returns is the frame the model was trained on — the log1p target) and
  `do_all_unc` (per-member weighting statistics on the same log scale),
  `logMAE`/`logRMSE` to `modStats` (pairs with either side below -1 dropped
  from those two metrics only), and a scale note in the HTML report when the
  run's config carries the flag. No GUI file in this PR.
- R core: `R/nm_utils_prepare.r` gains the exported transform pair
  (`nm_log1p_target` rejects negatives with the row count and the minimum, as
  in normet-py); `R/nm_utils_metrics.r`'s `.stats_from_arrays` gains the two
  log metrics at the same position as normet-py's; `R/nm_norm_normalise.r`'s
  `nm_normalise` takes `log_transform` (in the cache key; the back-transform
  is applied before the cache save, and skipped when the result is the
  disk-offloading path's file paths); `R/nm_pipeline_do_all.r`'s
  `nm_do_all`/`nm_do_all_unc` take the flag and forward it. The log path
  keeps normet-py's exact order: the raw-scale prepare (imputation, dropna,
  the split) runs first, then `nm_log1p_target`, then the build, whose own
  idempotent prepare re-runs on the log frame with the same seed — same rows,
  same split. The chronos-2 zero-shot branch of normet-py's change has no R
  counterpart and is out of scope.
- Tests: `test-preparation.r` +4 (the transform pair), new `test-metrics.r`
  (6, the log metrics, including the out-of-domain-drop and the bounded-
  proportional-error reading), `test-normalisation.r` +3 (log path = linear
  path on the same log frame with every column inverted; the default is bit
  identical; the aggregate=FALSE wide table), new `test-pipeline-log.r` (4,
  real lightgbm: original-units result, log-space prepared frame, the log fit
  winning on logRMSE, the ensemble's original units) and new `test-report.r`
  (the note appears only with the flag, with the low-value share, and in
  Chinese). normet-py's `test_foundation_estimator` addition (the chronos-2
  branch) is skipped with the rest of foundation.
- A pre-existing bug the new pipeline test surfaced: `nm_do_all_unc`'s
  lightgbm branch runs its members under `parallel::mclapply`, and each
  member's `nm_normalise_lgb` creates its own PSOCK cluster. `makeCluster`'s
  `port = 0` draws the port from R's RNG stream, which the forked siblings
  share, so they all draw the same port and every one after the first fails
  to bind it — the model is dropped silently (`"returned no results"`).
  Reproduced with `log_transform = FALSE`, so it predates this sync; no R
  test had ever exercised the lightgbm ensemble. Fixed with `.nm_sock_port()`
  (`R/nm_utils_parallel.r`): a pid-derived port at the `nm_normalise_lgb`
  cluster creation, unique per process.

## Sync with normet-py main at 0083f53 (PR #64: embedding diagnostics)

- PR #64 adds `foundation/embedding_diagnostics.py`: `silhouette_curve`
  (KMeans `n_init=10` as a yardstick whose assignments are discarded before
  the score; `NaN` rows for infeasible `k`; a deterministic 1000-point
  subsample above 1000 points; lazy sklearn), `embedding_projection` (pure
  numpy PCA: centre + truncated SVD; lazy umap-learn) and
  `plot_embedding_diagnostics` (the two-panel figure). The module
  deliberately emits no cluster memberships and no recommended k. No GUI
  file in this PR.
- R core: new `R/nm_foundation_embedding.r` with the three functions and the
  shared `.nm_embedding_as_matrix` input check (named list of vectors or
  numeric matrix; same error shapes as normet-py: empty mapping, fewer than
  two vectors, non-finite values, wrong type). R-side decisions:
  - The silhouette needs no sklearn equivalent: `stats::kmeans` (10 random
    restarts, `set.seed` per call, matching KMeans' `random_state`) and
    `cluster::silhouette`. Note: the `cluster` package has no
    `silhouette.kmeans` method -- `silhouette(km)` dispatches to the default
    method and breaks on the kmeans object; the working form is
    `silhouette(km$cluster, dist)`, and the result's column is `sil_width`
    (singleton-cluster points get width 0 in current R, so the mean is
    always finite for feasible `k`; `na.rm = TRUE` is kept defensively).
  - `metric` is restricted to `"euclidean"`/`"cosine"`: R's `dist()` has no
    `"cosine"` method (unlike sklearn's metric names), so `.nm_cosine_diss`
    builds 1 - cosine similarity by hand (zero vectors dissimilar to
    everything, as sklearn's cosine metric does).
  - `method = "umap"` stops with an error naming `umap-learn`: the R package
    has no UMAP backend. PCA is base R (centre + `svd`); the centring uses
    `sweep(mat, 2, colMeans(mat))` because `mat - colMeans(mat)` recycles
    the vector column-major and would not centre correctly.
  - The figure is ggplot2 + patchwork in the package's style
    (`nm_theme_normet()`/`nm_colours`/`.pt_lw()`); the used title is
    attached as the `title` attribute, since current patchwork is an S7
    object whose annotation is not publicly introspectable. Two load-order
    gotchas were verified: `+` on two ggplot objects dispatches to
    patchwork's method only once the patchwork namespace is loaded (the
    function's `nm_require("patchwork")` runs before any plot `+`), and
    `[[` on the figure takes numeric indices only.
- Tests: new `tests/testthat/test-foundation-embedding.r`, the 12
  normet-py tests mirrored one-to-one (no sklearn-skip needed); the plot
  assertions read the subplots via `fig[[1]]`/`fig[[2]]`, the legend via the
  built scale's `labels`, and the title via the `title` attribute.

## Sync with normet-py main at 0083f53 (PR #67: the manual's staggered section)

- PR #67 is the manual: the staggered-adoption section in both books (the
  per-unit fits, the cross-unit permutation test, and why its reference is
  donor-only -- a permuted treated identity is contaminated by the true
  effect, and with two treated units the single non-identity permutation is
  exactly the contaminated one), the PDFs rebuilt. No code, no GUI file.
- This window: `manual_patches.py` gains two name rewrites,
  `run_scm_staggered` -> `nm_run_scm_staggered` (one per book). The section
  otherwise stands as is, because the R mirror (PR #66, `nm_run_scm_staggered`)
  matches what it describes point for point: the default `scm` backend, the
  three-donor floor for the placebo fits, the NA p-values on smaller pools
  while the effects are still read, and the donor-only reference for the
  mean row's test. The SCM Studio figures (`ui_scm_panel/fit/placebo/bands`)
  were re-walked with the Spatial tab in place (`walk_gui.py --only scm`,
  English and Chinese) and both PDFs rebuilt: 59 pages (EN, pdflatex) and 60
  (ZH, xelatex/ctex). A re-vendor after the patches is idempotent: only the
  two tex files change.

## Sync with normet-py `gui/station-map` at 4b9bfd6 (PR #79: the Data Studio's station map)

- PR #77 (EEA + OpenAQ networks), #78 (both books' Data Studio chapters) and #79
  (station map, basemap, box select, multi-station fetch, friendlier controls) are
  here in one vendor pass. The window now offers the six UK networks, the EEA
  reporting network for Europe and OpenAQ for most of the world (free key, from the
  panel's *Source settings* or `OPENAQ_API_KEY`); the Stations tab draws the sites on
  a map (OpenStreetMap, Esri Light Gray or Esri Imagery; wheel/+/-/Fit zoom, hand or
  middle-button pan, box select, ⌘/Ctrl-click add, double-click zoom, right-click
  menu, Esc/Deselect, a live "N stations · M selected" count), and *Fetch & merge*
  downloads every selected station and stacks them into one table with a `site`
  column. UK fetching still goes through R (`nm_fetch_ukaq_measurements`); the
  meteorology half is unchanged.
- The EEA station layer and the OpenAQ v3 adapter are vendored as Python
  (`nm/io/eea.py`, `nm/io/openaq.py`, `nm/io/_http.py`): the R package's
  `nm_fetch_eea_data` / `nm_fetch_openaq_measurements` are bulk fetchers, and the
  picker needs a per-country station listing and a per-station download the R side
  does not expose. `vendor_py_gui.py` now copies them, plus `tests/test_basemap.py`
  and the manual's captured EEA search (`docs/manual/data_studio_stations.json`).
- `requests` and `Pillow` join the GUI's dependencies (the adapters and the tile
  stitch) and the PyInstaller spec's hidden imports.
- Manual: both books take normet-py's new Data Studio chapter; `manual_patches.py`
  rewrites only what R changes (the UK archives are read by
  `nm_fetch_ukaq_measurements`; the command log writes `nm_read_time_series`). The
  figure is this window's own: `walk_gui.py --only data` searches EEA/DE from the
  same captured stations, selects three and fetches the OSM tiles before grabbing
  (the tiles are cached in the real `~/.normet/osm_tiles`, not the walker's temp
  home). Both PDFs rebuilt: 59 pages (EN, pdflatex), 60 (ZH, xelatex/ctex).
- Tests: `python -m pytest gui/tests` → 207 passed, 1 skipped, including the
  vendored `test_basemap.py` (tile geometry, no Qt, no network) and the new Data
  Studio tests (map selection, box select, ⌘-add, `_fetch_many` with a failing
  station, the count/Esc, double-click zoom).
- `vendor_py_gui.py ../normet-py --check` afterwards: 0 of 91 files would change.

## Sync with normet-py main at bc9cac2 (PR #81: the SCM Studio's fit checks)

- Branch `gui/scm-inference-sync`, stacked on `gui/data-studio-world-sync` (#12):
  the new *Fit Checks* tab with its three buttons (pre-trend + event study,
  conformal interval, leave-one-donor-out), the fit's pre-trend rows on the Fit
  tab and Abadie's RMSPE-ratio line on Placebo Space arrive with the vendored
  `scm_window.py`.
- `causal/inference.py` joins the vendor LIBRARY: `conformal_effect_interval`
  and `rmspe_ratio_test` are arithmetic on a finished fit's or placebo run's
  effect tables, so they run as copied Python, like the diagnostics.
- The hand-written `nm/causal/__init__.py` gains those two imports and an
  R-routed `loo_weight_stability` over `nm_loo_weight_stability`: R refits the
  classic SCM per held-out donor and the drift table comes back in normet-py's
  shape (the copied `diagnostics.py` cannot — its LOO refits through a `.scm`
  module the R tree does not have, so that one is not exported from there).
- Manual patches held as they were — the tab-list patch still matches after
  normet-py's line gained `\tab{Fit Checks}`, and the three new Inference items
  name no functions, so nothing needed an `nm_` rewrite. Both PDFs rebuilt:
  59 pages (EN, pdflatex), 60 (ZH, xelatex/ctex).
- Tests: the vendored `test_gui_scm_inference.py` — 6 passed against the R
  window (the LOO drift comes back from R over the RPC); full
  `python -m pytest gui/tests` → 213 passed, 1 skipped.

## Sync with normet-py main at 67aea0b (PR #82: the Model tab's CRPS scores)

- Branch `gui/model-crps-sync`, stacked on `gui/scm-inference-sync` (#13):
  the Model tab's point-forecast CRPS reference line (`crps_observed` on the
  held-out rows) arrives with the vendored `_run_train.py` and works here —
  it is arithmetic on the same parity-plot arrays. The Chronos-2 quantile
  backtest (CRPS, its point reference, pinball per level) is dead code in
  this window: `_chronos.py` is skipped and the chronos renderers are
  patched out, and `quantile_backtest` returns None when the missing module
  raises inside it (logged, tab unchanged).
- `exceptions.py` and `analysis/verification.py` join the vendor LIBRARY:
  the CRPS/pinball scoring is pure numpy/pandas; `verification.py` needs
  `DataError`, so the small `exceptions.py` comes along (first LIBRARY entry
  at the package root's top level). The hand-written `nm/analysis/__init__.py`
  re-exports the four scorers; the vendored `_run_train.py`'s function-level
  `from normet.analysis import …` rewrites to `.nm.analysis` as the rest do.
- Tests: `test_gui_model_crps.py` is vendored (3 passed — the √(π/2)·MAE
  identity, the empty-holdout None, the Model-tab line with `ml_predict` and
  `modStats` patched); normet-py split the chronos backtest tests into
  `test_gui_chronos_crps.py`, which joins `SKIP_TESTS` beside
  `test_gui_chronos.py`. Full `python -m pytest gui/tests` → 216 passed, 1 skipped.
- Manual: the Model section's CRPS sentence comes through; the Chronos-2
  quantile-backtest paragraph sits inside the chronos passage the patches
  remove, so this book stays chronos-free. Both PDFs rebuilt: 59 pages (EN),
  60 (ZH).
- `vendor_py_gui.py ../normet-py --check` afterwards: 0 of 96 files would change.

## Sync with normet-py main at 5c08f14 (PR #83: walk-forward CV on the Model tab)

- Branch `gui/model-cv-sync`, stacked on `gui/model-crps-sync` (#14): the
  Model tab gains a walk-forward CV run — a `CV folds` spin and a
  `Walk-forward CV` button retrain the current backend on expanding windows
  and the tab switches (`View` selector) between the split's figures and the
  folds. The R routing is one bridge: `nm/_r.py::cv_score` → `nm_cv_score`
  (exported from `nm/__init__.py`), shaped like the other model calls; R's
  folds numbered from 1 and dated by string are what `cv_table` was written
  to read.
- `r_patches.py`: three new `_run_train.py` patches (the CV handler's chronos
  guard, the H2O variant of the per-fold model config, H2O's budget on the
  task clock) and one `_tasks.py` patch (the CV button's chronos branch). In
  normet-py the CV config is an expression precisely so its patch cannot be
  confused with the train handler's statement-form block — `patch()` demands
  unique text. The panel additions sit outside every passage, and the
  backend-change passage still matches around them.
- Tests: `test_gui_model_cv.py` is vendored (11 passed — its chronos-branch
  assertions carry a `hasattr(w, "_is_chronos")` guard, so this window runs
  the rest). Full `python -m pytest gui/tests` → 227 passed, 1 skipped.
- Manual: the walk-forward CV paragraph and both tab-summary lines come
  through as they are — the CV story is the same on R. Both PDFs rebuilt:
  60 pages (EN), 61 (ZH).
- `vendor_py_gui.py ../normet-py --check` afterwards: 0 of 97 files would change.

## Sync with normet-py main at 86a9e12 (PRs #84/#85: events & anomalies)

- Branch `gui/events-sync`, stacked on `gui/model-cv-sync` (#15): the window
  gains the event search — an *Events & anomalies* box under the Trend test
  (Series, Method `iqr`/`isolation`/`stl_residual`, Threshold k, Min length)
  and an Events tab of anomaly scores with the flagged windows shaded beside
  the event table. The R routing is two bridges: `nm/_r.py::anomaly_scores` /
  `detect_events` → `nm_anomaly_scores` / `nm_detect_events` (exported from
  `nm/__init__.py`), both reusing `_trend_input` — a datetime-indexed series
  crosses as a `date`-column frame so R recovers the stamps, and a positional
  one comes back from R's 1-based window grid re-mapped through the series'
  own index (detected by numeric dtype; py returns index values).
- `commandlog.py` (this window's own module) gains the `events_call` entry.
  Unlike the trend helpers it is written from the task's arguments, not by
  capture: the two R calls it logs are fixed, and the vendored wiring test
  runs the task on stand-ins that send no R (the window's CI has no Rscript).
  The script replays as `scores <- nm_anomaly_scores(df_prep, value_col = …)`
  plus `events <- nm_detect_events(…)`; `long-term` carries the note.
- `r_patches.py`: one patch (the events button's chronos tooltip branch).
  `manual_patches.py`: the run-buttons table patches were whole-block, so
  both old strings grew normet-py's new `Find events`/`查找事件` row and both
  new strings the `nm_`-named one; two more patches rename the pair in the
  new section's body, EN and ZH.
- Tests: `test_gui_events.py` is vendored (10 passed; its chronos assertion
  carries the `hasattr(w, "_is_chronos")` guard and its e2e run patches
  `nm.anomaly_scores`/`nm.detect_events`, upstreamed as normet-py PR #85).
  Full `python -m pytest gui/tests` → 237 passed, 1 skipped.
- Manual: the new *Events & anomalies* section and the three table rows come
  through patched as above. Both PDFs rebuilt: 61 pages (EN), 62 (ZH).
- `vendor_py_gui.py ../normet-py --check` afterwards: 0 of 98 files would change.

## Sync with normet-py main at 7111625 (the manual's screenshots)

normet-py regenerated every manual screenshot on its current window and added
the Events tab's figure: `make_figures.py` gains an events step -- the emission
part, iqr at k=2 (the box's default 3 flags nothing on the de-weathered series),
26 windows, the largest 2020-03-10 07:00--18:00. Both books gain
`\screenshot{ui_events.png}` in *Events & anomalies*.

- `walk_gui.py` gains the same events step, on this window's R run: 11 windows,
  max 2.35, the largest 2020-03-04 15:00--19:00. All 23 figures are redrawn EN
  and ZH; every other number the books quote is unchanged (the walk's own
  printout still reads test R2 0.883, RMSE 8.66, train 0.976).
- `manual_patches.py`: two patches rewrite the new caption's numbers to the R
  run's (EN and ZH), as the trend-breaks caption already is.
- Both PDFs rebuilt: 61 pages (EN), 63 (ZH).
- `vendor_py_gui.py ../normet-py --check` afterwards: 0 of 98 files would change.

## Sync with normet-py main at cb4db3f (Trend test → Trend analysis, no auto-trend)

normet-py renamed the *Trend test* box *Trend analysis* (box title, button,
status bar, command log, assistant/agent wording, both books), made its
*Run after each emission decomposition* tick unticked by default, and named
the dynamically imported submodules in its PyInstaller spec so the frozen app
no longer says *"'statsmodels.tsa.seasonal' is required but not installed"*
for the Events step's stl_residual/isolation.

- The rename comes through vendoring (12 files: the GUI modules,
  `nm/agent/readings.py`, `tests/test_gui_trend.py`, the two books). This
  window's own `commandlog.py` is edited the same way.
- `r_patches.py`: the three trend-name patches (methods.py, readings.py,
  the Assistant's trend reading in test_gui_trend.py) now stand on the
  renamed lines and keep R's `nm_` names.
- `manual_patches.py`: the run-buttons tables and the appendix's trend row,
  EN and ZH, renamed to 趋势分析 / Trend analysis.
- `walk_gui.py`: the trend step always ran the test explicitly, so the tick
  going unticked by default changes nothing for it; its comment about the
  auto-trend says so now. All 23 figures are redrawn EN and ZH; the numbers
  are unchanged (the walk's own printout still reads what the books quote).
- Both PDFs rebuilt. `vendor_py_gui.py ../normet-py --check` afterwards:
  0 of 98 files would change. Full `python -m pytest gui/tests` → 237 passed,
  1 skipped.

## Sync with normet-py main at 27328e2 (step bar theme, shorter Decompose boxes)

normet-py made the left panel's step bar theme-aware (its local QTabBar::tab
padding rule made Qt draw the tab faces with fixed light colours -- the bar
sat white on a dark window; the rule now takes palette colours) and moved
each Decompose-page box's description sentence from under its title into the
title's hover tooltip (Trend and Uncertainty gain Chinese translations).

- All three changes come through vendoring (`_pages.py`,
  `_panel_analyse.py`, `ui_zh.py`). No R-own file changes this round.
- All 23 figures are redrawn EN and ZH (the step bar and the shorter
  Decompose page are on every main-window screenshot); the numbers are
  unchanged. Both PDFs rebuilt (61 EN / 63 ZH pages).
- `python -m pytest gui/tests` → 237 passed, 1 skipped; `vendor --check`:
  0 of 98 files would change.

## Sync with normet-py main at 36f1919 (result tabs in workflow order, per-band colours)

normet-py reordered the result tabs (and the status-bar step lights) to follow
the workflow: the questions the decomposition invites (Multi-scale, Trend,
Events, Uncertainty) now sit directly after Decompose, with the separate steps
Rolling and PDP after them. The step lights gained the Events light they were
missing (its result existed; the light did not). The multi-scale "Energy by
band (σ)" bars and the band panels now take the cascade's light-to-dark colour
per band (D_fast lightest, D_slow darkest) instead of one colour, which read
as a single block.

- All changes come through vendoring (`_shell.py`, `_session.py`,
  `_multiscale_plots.py`, `tests/test_gui_smoke.py`). This window's own manual
  sentences for the step lights are updated to the new order (EN and ZH).
- All 23 figures are redrawn EN and ZH (the tab bar and the per-band energy
  panel are on every main-window screenshot); the numbers are unchanged. Both
  PDFs rebuilt (61 EN / 63 ZH pages).
- `python -m pytest gui/tests` → 237 passed, 1 skipped; `vendor --check`:
  0 of 98 files would change.

## Sync with normet-py main at 5dd2b4a (hpc-agent models and servers of one's own)
- Vendored: `assistant.py`, `nm/agent/llm.py`, `ui_zh.py`. No R patch needed: the new code
  is provider/address plumbing, so none of `r_patches.py`'s anchors moved.
- The Assistant lists the models hpc-agent forwards from CSF3/Bede (`bede:<model>`), resolves
  the port from `~/.config/hpc-agent/forwards.json` at each message, and Key… takes the
  address of a server of one's own (`name:model`). A forwarded model's key: Key…/keychain,
  `BEDE_API_KEY`, then the copy hpc-agent keeps in OpenCode's config (a provider in
  `disabled_providers` is skipped; ports are reused).
- Tests: the shared logic is covered by normet-py's `tests/test_assistant.py` (not vendored);
  this repo's own `tests/test_r_assistant.py` gets two (forward lookup by cluster and the
  panel's list/server flow).
- `python -m pytest gui/tests` -> 239 passed, 1 skipped (237 + the two new);
  `vendor --check`: 0 of 98 files would change. No figure walk or manual rebuild: the walk hides the
  Assistant panel (`walk_gui.py` line 126), so no figure shows the model row or the Key… dialog.

## Sync with normet-py main at b82c7ad (PRs #87/#88: cume alignment, one Export menu, manuals)

- Vendored from normet-py `b82c7ad`: the GUI, its tests and the library modules under
  `nm/` (the vendoring list gained `i18n.py`, so the gate now counts **102** files).
  `r_patches.py` and `manual_patches.py` were updated to the new anchors; `_i18n.py` is
  now a thin re-export of `nm/i18n.py` and `_errors.py` / `nm/i18n.py` are new.
- What the window gains, all through the vendored code: the theme switch refreshes the
  inherited palettes and every stylesheet built from `palette()`; the model list's
  "Add a server…" is one dialog (name/address/model/key, validated in place); the
  input box recalls the last 50 sent texts with Up/Down; a failed read names its file
  (`_errors.read_error`); a report build shows "Building the report…" and a wait cursor
  and reports failure in a dialog; a Chinese name inside a figure gets the Chinese face;
  Ollama leaves the shipped providers (LM Studio stays; other local servers go through
  "Add a server…"); startup reads the saved theme/language before `import normet`.
- Manuals: the English book gains the Assistant's Up/Down recall and API Effort
  sections; the Chinese book is a native rewrite (same chapters, labels, screenshot
  arguments and numbers). The menu tables in both books follow the single
  **⬇ Export** menu (result table CSV… = Ctrl+E; HTML report › English/中文).
- All **23 figures redrawn in both languages** (the Export button is on every main
  window screenshot; the numbers are unchanged). Both PDFs rebuilt: **61 EN / 63 ZH**
  pages.
- `python -m pytest gui/tests` -> **255 passed, 1 skipped** (same as before the sync);
  `vendor --check`: **0 of 102 file(s) would change**.

## Optimization pass on top of b82c7ad (normet-py `feature/perf-optimisation`, commits `182e232` + `1f9bfb4`, PR #89)

- Re-vendored after the normet-py optimization branch: `causal/bands.py` (matplotlib
  imported only inside its plotting helpers) and the window's `_widgets.py` plus the
  new `_toolbar.py` (the figure toolbar moved out, so importing the window no longer
  imports matplotlib). Gate: **0 of 103 files** would change.
- The R window inherits both: `import normet_r_gui.main_window` is ~0.8 s with
  `matplotlib` absent from `sys.modules` (it was ~1.2–1.5 s and loaded matplotlib at
  import). The app itself still sets the Qt backend at launch (`app.main`).
- R package (`R/`, this repo's own code, not vendored): `nm_normalise()` /
  `nm_normalise_lgb()` skip the one-worker PSOCK cluster, and `nm_pdp()` predicts a
  variable's whole stacked grid in one call. The emission decomposition's time-component
  stages and the meteorology decomposition's sequential-attribution coalitions now run in
  parallel processes (one serial resampler per worker). See `NEWS.md` for the
  measurements (decompose 100 samples: 65.0 s serial, 20.2 s on the default; met
  20 samples: 37.6 s -> 12.5 s; the weekday PDP curve 1.7 s -> 0.5 s).
  `R CMD INSTALL .` was rerun; the full `testthat` suite passes; GUI suite
  **255 passed, 1 skipped**.

## GUI start-up: PySide6's source scan (2026-11-13, on top of the pass above)

- Re-vendored after normet-py's second GUI-start change: `app.py` gained
  `_skip_qt_import_scan()` (and `nm/io/tables.py` carries the faster
  `read_table` from the same branch). Gate: **0 of 103 files** would change.
- `import PySide6` replaces `builtins.__import__` with a hook that reads every
  later module's source to look for `from __feature__ import ...`; a name
  already in `pyside_feature_dict` is skipped. Importing normet after PySide6
  measured **6.2 s against 1.1 s** in the other order in normet-py's tree (warm),
  so the GUI entry gives the hook a mapping that answers "known" for every
  non-Qt module. This window's own `gui/packaging/launcher.py` carries the same
  patch, because it imports Qt before `normet_r_gui.app`; `app.main()` applies it
  for `python -m normet_r_gui` too.
- Measured here, source, offscreen: Qt then the window **3.3 s → 2.9 s** to the
  constructed window warm (the window's imported subset is smaller than
  normet-py's; the difference is larger in the frozen app, whose cold first run
  read hundreds of files).
- `python -m pytest gui/tests --ignore=gui/tests/test_gui_scm_inference.py` -> **249 passed,
  1 skipped**, and that file alone with its crashing test deselected -> **5 passed,
  1 deselected** (so **254 passed, 1 skipped** overall). The deselected
  `test_the_fit_checks_run_on_the_example` hits the known local `numpy.linalg.inv`
  bus error in a QThread (the same crash reproduces in normet-py on clean main; the
  patch is import-time and is not active in tests that build `MainWindow` directly,
  so it is unrelated). `vendor --check`: **0 of 103 files** would change.

## Sync with normet-py main at 8a85d39 (PRs #90-#94 and the audit close-out)

- Vendored from normet-py main at `8a85d39`: the import-hook test (PR #90), the docs
  move (PR #91), the first-principles audit (PR #92), the determinism scan (PR #93), the
  cache/resource scan (PR #94) and the commit that closes the remaining audit items.
  `r_patches.py` needed no change: its anchors sit outside every changed region. Gate,
  against a clean checkout of `8a85d39`: **0 of 103 file(s)** would change. (normet-py's
  working tree was carrying a later, uncommitted Train-panel change when this sync ran;
  it stays for the next sync.)
- Window code: `_multiscale.py`, `_saved.py`, `nm/plotting.py`,
  `nm/analysis/verification.py`, `nm/io/{tables,openaq}.py`, `nm/utils/_config.py`,
  `nm/causal/{bands,diagnostics,inference,prediagnostics}.py`, and the tests
  `test_gui_multiscale.py` / `test_gui_saved.py`.
- What the window gains, through the vendored code:
  - multi-scale draws scale *i* with `seed + i`, not `seed + hash(name) % 1000`: the
    same in every process (a replayed command after a restart draws the same weather),
    and the fast band now draws exactly what `rolling(seed=seed)` draws. This moves the
    window's multi-scale figure and its fast-band σ (3.0 -> 2.9);
  - overlapping autosaves each write their own temporary file, so the last completed
    one lands whole;
  - `read_table`/`find_dates`: date columns are matched in name order ("date" before a
    header's "time"), a clock-only column is refused with a message instead of being
    read as today's date, and a named date column keeps its place with a minority of
    bad rows;
  - OpenAQ stations take the v3 locality object's `name` for the city;
  - SCM arithmetic: MAPE skips zero observations; the pre-trend slope's SE is
    closed-form (no `np.linalg.inv` in the GUI's worker thread -- the macOS QThread
    bus-error test now passes); the placebo p-value is NaN where the treated ratio is
    undefined; the jackknife SE factors by the fits that ran; the conformal null
    shifts the post residuals by the ATT;
  - CRPS from quantiles handles tied quantile values; `resolve_config` returns a new
    instance; the causal bootstraps and multi-site drivers dispatch one batch per
    worker (`dispatch_batch_size`).
- Manual: the number patches now match this window's own printout again -- they had
  drifted from the checked-in figures at an earlier sync (the figures were redrawn at
  `30e6835`, the numbers were not): model R²/RMSE (0.879 / 8.60; training 0.986), the
  normalise monthly means and spring drop, the emission and meteorology σ, the
  trend-breaks break and slopes, the events count, the uncertainty shares and the
  multi-scale σ. All **23 figures redrawn EN and ZH**; both PDFs rebuilt (**61 EN / 63 ZH**
  pages).
- `python -m pytest gui/tests` -> **257 passed, 1 skipped** (the two new vendored tests
  included; the SCM QThread test is run, not deselected). One transport test failed on
  the first full run and passed on its own re-run -- a timing flake under heavy machine
  load, not a regression. `vendor --check`: **0 of 103 files**.
- `gui/pyproject.toml` now carries normet-py's packaging change from the optimization
  pass: the `gui` extra asks for `PySide6-Essentials`.
- `AGENTS.md`'s suite baseline moves to **257 passed / 1 skipped** (no test deselected).

## Sync with normet-py main at ecbbce9 (PR #95: the FLAML search bounded by trials)

- Vendored from normet-py main at `ecbbce9` (the merge of PR #95; its code commit is
  `69144ad`, "GUI: bound the FLAML search by trials, not seconds"). Gate, against a clean
  checkout: **0 of 103 file(s)** would change; `r_patches.py` needed 16 anchors rewritten
  and two new patches (below). (normet-py's working tree moved to the unmerged branch
  `fix/cache-key-polish`, one commit `f8cd672` ahead of main, after the gate ran; it
  stays for the next sync -- main's head is still `ecbbce9`.)
- What normet-py changed: the Train panel's budget row now means *search trials* for both
  trained backends (flaml's `model_config` is `max_iter`; saved sessions keep it as
  `max_iter`, older ones' `time_budget` read as trials); a new
  `flaml_search_seconds(trials, rows)` feeds the task clock; the Methods paragraph says
  "with N trials" (falling back to seconds for old calls); the Assistant accepts
  `max_iter` as a budget alias; the SCM Studio's ML budget defaults to 20 trials; the
  Chinese catalogue and the fit/CV hint texts follow.
- What this window keeps, as R's: the row is **LightGBM search trials** (default 20) or
  **H2O time budget** in seconds (default 60 s), each backend's value kept on switching;
  `_model_config` stays `max_runtime_secs` + `include_algos` for h2o and `n_trials` +
  the LightGBM protocol for lightgbm; the session still saves h2o's budget as
  `time_budget` and lightgbm's as `lgb_trials` (20); the task clocks expect h2o's
  seconds (times the folds for walk-forward CV), LightGBM reporting its trials from R.
  The SCM Studio's ML row stays lightgbm 5 trials / h2o 15 s. `flaml_search_seconds`
  is vendored (and its test passes) though no R path uses it.
- `r_patches.py`: the 16 anchors over `_panel_train.py`, `_run_train.py`,
  `scm_window.py`, `methods.py`, `_session.py`, `tests/test_gui_smoke.py`,
  `tests/test_gui_extra.py` and `ui_zh.py` were rewritten for the new regions (the
  backend-switch block, the flaml branch, the restore block and the smoke test's body
  all changed shape). New: the Assistant's budget wording stays "seconds or trials, as
  the panel says" (H2O's budget is still seconds here); normet-py's new
  `test_a_script_reads_its_flaml_trial_bound` is rewritten for this window's R script
  reader (`model_config = list(max_runtime_secs = 90)` -> `time_budget == 90`).
- Walk: **23 figures EN + 23 ZH** redrawn on a quiet machine (both walks exited 0).
  21 EN and 20 ZH are byte-identical to the checked-in ones; the five that differ do so
  only in run-time text -- the command log's clock line (EN/ZH), the Data Studio's
  rolling end date (EN/ZH, 11-14 -> 11-15) and the ZH data screenshot's status bar
  (R shows its version instead of "checking..."). The printed numbers are unchanged:
  test R² 0.879 / RMSE 8.60 (training 0.986), the normalise monthly means, the trend
  breaks (SSE down 82.75%, slopes 0.13049 and 0.00835), 3 events (max score 2.31), the
  uncertainty shares 93/6/1 (total 144.6), sigma_fast 2.88 and SCM ATT -18.15 -- the
  manual's number patches stand. Both PDFs rebuilt: **61 EN / 63 ZH** pages.
- `python -m pytest gui/tests` -> **259 passed, 1 skipped** (the two new tests
  included: the FLAML clock shape and the R script's budget read-back). Gate:
  **0 of 103 files**. `AGENTS.md`'s suite baseline moves to **259 passed / 1 skipped**.
- Follow-up (same day): `_model_config`'s docstring still said "flaml searches within
  its trial budget", which is this window's *opposite* budget semantics -- one more
  `r_patches.py` anchor rewrote it (first to "h2o searches within its time budget";
  the H2O model-bound change makes it "h2o trains a model count under a time cap").
  Gate still **0 of 103**. The copied `flaml_search_seconds` helper and its test stay
  as they are: upstream code and test arrive together, so they are self-consistent,
  and a deletion patch would only add anchors to re-hit at each sync.

## Sync with normet-py fix/cache-key-polish at f8cd672 (PR #96: cache keys; no vendored change)

- Vendored from normet-py at `f8cd672` (PR #96, "Key the on-disk caches on condition
  content, callable state and dependency versions"), the branch one commit ahead of main
  when the previous sync ran. Gate: **0 of 103 file(s)** would change -- no file was
  re-vendored, because the commit touches only normet-py's own Python implementations:
  `analysis/normalise.py`, `model/train.py`, `pipeline/multisite.py` and
  `utils/cache.py` (with `tests/test_cache.py`, `tests/test_multisite.py`). This
  window's analyses call R, and `nm/` is its own, so none of those modules is copied;
  the GUI code, tests, figures and manual are unchanged.
- What the commit does upstream, for the record: a callable `conditional_on` is hashed
  by content (cloudpickle fingerprint; value hashing for long arrays and sets) instead
  of by `repr` (which carried a process-bound address and missed captured values), the
  installed versions of the result-bearing dependencies join the normalise and
  train_model keys, and `multisite_apply` gains an opt-in `inner_n_cores`.
- No walk or PDF rebuild: no figure or manual text changed. `python -m pytest
  gui/tests` -> **259 passed, 1 skipped** (re-run for the record; the code is identical
  to the ecbbce9 commit). Note: PR #96 was not merged to main when this sync ran (main
  still at `ecbbce9`); if it merges as it stands, the next sync sees no vendored change.

## Sync with normet-py 9386300 (source regions wrap the dateline; residence weighted by time)

- Vendored from normet-py at `9386300` ("Make source regions wrap the dateline and
  weight residence by time"), on top of the PR #96 merge (`f8cd672`'s content). Gate: **0 of 103
  file(s)** would change. One library module was re-vendored: `nm/io/trajectory.py` --
  dateline-crossing bboxes in `_region_mask` (and split-bbox overlap tests) and
  `_endpoint_weights`, trapezoid weights where tdump endpoints are unevenly spaced,
  feeding `trajectory_features`; `join_trajectory_features` likewise weighs endpoints
  by time. The commit's `featureeng.py` change is not copied: this window's transport
  features are computed in R (`nm_build_trajectory_features`).
- No walk or PDF rebuild: the walk drives the transport studio through `nm` (R), so its
  figure and the manual's numbers are unchanged. `python -m pytest gui/tests` ->
  **260 passed, 1 skipped** (taken together with the H2O change below; the trajectory
  tests are included).
- PR #97 merged `9386300` into normet-py main as `4149ff5` (2026-11-18); the merge
  adds no vendored change. PR #98 (`docs/audit-refresh`) merged next as `c8906b1`
  (2026-11-19); see the sync below.

## Sync with normet-py c8906b1 (PR #98: README and docs refresh; no vendored change)

- Vendored from normet-py main at `c8906b1` (PR #98, "Refresh the README and docs
  against the current code", `0d8e516`): gate **0 of 103 file(s)** would change. The
  commit touches README and `docs/`, `analysis/normalise.py`'s docstring, the
  top-level export of `normalise_in_context`, `cli.py` and `tests/test_imports.py` --
  none is a copied module, so the window, its tests, figures and manual are unchanged.
- What it does upstream, for the record: README links point at the repository's own
  `docs/` (the readthedocs build is the older repository), the capability table gains
  the selectable SCM backends, HarmonicCounterfactual, `report_to_markdown`,
  `embed_multisite` and the missing extras; guide examples that raised are fixed
  (`driver_lags` with lag 0, `conditional_on`'s column in the resample pool); the
  Sphinx build is clean.
- No walk or PDF rebuild. `python -m pytest gui/tests` was **260 passed, 1 skipped**
  on the previous tree, and this commit changes no GUI code (re-run not needed).

## R-specific: README and docs ported from normet-py

- The README and `docs/` refresh synced above (normet-py `c8906b1`, PR #98) is
  ported to this repository, rewritten for the R API: every example calls
  `nm_*` on this package, the Python-only paths (Chronos-2, the CLI, Sphinx)
  are dropped or noted, and links point at this repository's files.
- New `docs/` tree (excluded from `R CMD build` by `.Rbuildignore`'s `^docs$`):
  `docs/README.md` (index), `docs/getting_started/{installation,quickstart}.md`,
  the fifteen `docs/guide/*.md` pages (workflow, normalisation, feature
  engineering, decomposition, trend, uncertainty, SCM guide, Bayesian SCM,
  multisite, caching, data adapters, OpenAQ + ERA5, plotting, GUI, MCP) and
  `docs/roadmap.md`. The root `README.md` is rewritten in the refreshed
  structure: tagline, the three ideas, the `nm_*` capability table,
  installation and optional packages, quick start, documentation, citation,
  contributing and licence.
- `_pkgdown.yml` gains `destination: pkgdown` (already in `.Rbuildignore`) so
  a pkgdown build cannot replace the hand-written `docs/` folder, which is
  pkgdown's default destination.
- Every R chunk in the new tree parses (92 chunks, 0 bad) and the documented
  calls were smoke-tested against this package's functions. That caught two
  porting slips, now fixed: the decomposition columns are `emi_total`,
  `emi_base`, `emi_noise`, `met_total`, `met_base`, `met_noise` (underscored;
  the un-underscored spelling came from rd-rendered names), and quantile bands
  are requested with `return_quantiles =` on `nm_normalise()` itself
  (`nm_normalise_ext()` keeps `conditional_on =` and its quantile path was
  unused in the examples). A check of every named argument in the chunks
  against the functions' formals reports no unknown arguments.
- Upstream follow-up PR #99 (`fix/doc-urls`, `935c6ee`, open at this sync)
  finishes what #98 started: the issue template's Documentation link,
  `CITATION.cff`'s `url` and `pyproject.toml`'s Documentation URL point at the
  repository's own `docs/` rather than the stale readthedocs site. The R side
  has no `pyproject.toml`, so the equivalent metadata follows:
  `.github/ISSUE_TEMPLATE/config.yml` gains the Documentation contact link,
  and `CITATION.cff`'s `url` and `DESCRIPTION`'s `URL` point at
  `https://github.com/apai-sys/normet-r/tree/main/docs` (the tree this PR
  adds). No vendored change.
- No code, vendored module or manual text changes: gate **0 of 103 file(s)**;
  the GUI suite is **260 passed, 1 skipped** (311.37 s). No walk or PDF
  rebuild (the manuals are untouched).

## R-specific: H2O's search bounded by models, not seconds

- The R window's H2O row was a wall-clock budget (60 s, `max_runtime_secs`). A time
  bound stops at a different candidate on a busier machine; the uncertainty
  decomposition's members each share one seed and promise the whole decomposition
  reproducible, so H2O members inherited the clock's nondeterminism. The row is now
  **Search models** (`max_models`, default 5; Stacked Ensembles not counted): each
  model trains to convergence. A 600 s `max_runtime_secs` stays as a safety valve for
  a very slow record. The R package is unchanged (`nm_train_h2o` already passes both
  bounds through to `h2o.automl`).
- `r_patches.py`: `_panel_train.py` (backend tooltip, budget row, algorithms tooltip,
  `_model_config` and its docstring), `_run_train.py` (a new `h2o_search_seconds`
  clock estimate from the model count, for train and CV), `scm_window.py` (ML
  backends, the ML budget row -- lightgbm 5 trials / h2o 3 models with a 60 s cap --
  and `_ml_kwargs`), `_session.py` (saves/restores `max_models`, default 5),
  `methods.py` (a model-bounded sentence; a call recorded before the bound still says
  "within N s"), `assistant.py` ("trials or models"), and the tests
  (`test_gui_smoke.py`, `test_gui_extra.py`, `test_gui_saved.py` -- now
  `test_a_script_reads_its_h2o_model_bound` with a legacy-seconds leg;
  `test_gui_methods.py` gets a legacy-seconds test).
- R-own: `_script.py` reads `max_models` from a script's `model_config` (legacy
  `max_runtime_secs` still reads as `time_budget`); `ui_zh_r.py` gains "搜索模型数"
  and the new tooltips; `tests/test_uilang.py`'s tooltip pair follows.
- Manual (`manual_patches.py`, EN+ZH): the training passage, the Model page row, the
  task clock, Settings, the SCM ML backend row, the defaults table and "a run of your
  own" now say models under a 600 s cap. No walk: the walk trains lightgbm, so no
  figure changes; both PDFs rebuilt (61 EN / 63 ZH pages).
- Gate: **0 of 103 file(s)**. `python -m pytest gui/tests` -> **260 passed, 1
  skipped** (the added test is the legacy-seconds fallback). `AGENTS.md`'s suite
  baseline moves to **260 passed / 1 skipped**.

## Sync with normet-py main at 18f3b41 (conda recipe; no vendored change)

- Vendored from normet-py main at `18f3b41` (PRs #1/#2: a conda recipe for the
  PyPI sdist — `packaging/conda/meta.yaml` and `packaging/conda/README.md`, with a
  pointer from `packaging/README.md`; `e181974` uses `matplotlib-base` and the
  global `python_min`; `f614c17` puts the `nm.datasets` loader in the recipe's
  test). Gate: **0 of 103 file(s)** would change — the commits touch only Python
  packaging, `CHANGELOG.md` and `packaging/README.md`, none of which is vendored.
  No walk or PDF rebuild; no suite re-run (no code changed; the last run was
  **260 passed, 1 skipped**).
- normet-py is at version 0.3.0, the same version this package now ships.

## Sync with normet-py feature/prep-model-eval-v2 at 74af4e0 (Transport Studio Layer 2)

- Vendored from normet-py's `feature/prep-model-eval-v2` branch at `74af4e0`
  (19 commits, 66 files, +17,842/-1,580 against main at `18f3b41`). Gate: **0 of
  104 file(s)** would change. The branch moves `io/trajectory.py`, `plotting.py`,
  `_studios.py`, `_decomp_plots.py`, `scm_window.py`, `trajectory_window.py`, the
  causal library modules (`prediagnostics`, `inference`, `bands`, `spatial`) and
  `tests/test_gui_transport.py`; the vendored set gains
  `nm/causal/_common.py`, which `prediagnostics`/`inference` now import (added to
  `vendor_py_gui.py`'s LIBRARY, so the gate is 104 files from this sync on).
- The window reaches only part of the branch; the rest (normalise, decomposition
  and metrics/model-evaluation v2) is Python-API-only and is **not ported**.
  Window-reachable R-own work:
  - `R/nm_io_trajectory.r`: `nm_trajectory_endpoint_weights()` (BLH-coupled
    weights, exponential decay, strictly causal downstream wet scavenging,
    receptor masking); v2 `nm_trajectory_features()` (straightness, sine/cosine
    inflow and distance-weighted mean bearings, endpoint-weighted `rain_mm`,
    `blh_contact_frac`, `footprint_<name>`, `horizons_h` slices); and
    `nm_read_trajectory_endpoints()`. `nm_run_back_trajectories()` gains
    `heights_m` (one CONTROL pass, one start line per height) and `n_workers`
    (timestamps via `parallel::mclapply` in throw-away run directories).
    `.region_mask()` and `.overlapping_regions()` wrap dateline boxes.
  - `R/nm_analysis_transport.r` (new): `nm_gridded_receptor_model()`,
    `nm_wpscf()`, `nm_wcwt()` (the Polissar-weighted WCWT/WPSCF fields),
    `nm_build_footprint_matrix()`, `nm_invert_source_footprints()` (centered
    ridge, time-blocked CV penalty, moving-block bootstrap, rolling betas) and
    `nm_cluster_trajectories()` (Ward or Sirois-Bottenheim angle distance, TSV
    elbow).
  - `R/nm_causal_ascm.r` / `R/nm_causal_sdid.r` (new): `nm_scm_ascm()` and
    `nm_sdid()`, and the `ascm`/`sdid` branches of `nm_run_scm()`.
  - Bridge: `nm/analysis/transport.py` (normet-py's result dataclasses, R-own),
    the `nm/_r.py` wrappers and extended trajectory calls,
    `rpc.R`'s `.gui_build_footprint_matrix`, `nm/__init__.py`,
    `nm/causal/__init__.py` (`BACKENDS` gains `ascm`, `sdid`),
    `nm/io/__init__.py`, and ~95 Chinese texts in `ui_zh_r.py`.
- Numbers: the new R functions were compared against the Python branch function
  by function. Endpoint weights and features match on fixed and 25-case random
  fuzz data to 1e-9; the grid/footprint/inversion/clustering paths agree to
  ~1e-13 (the bootstrap draws differ, R RNG vs numpy); ASCM/SDID weights agree
  to ~1e-7 against the FISTA/QP boundary and the lambda selections are
  identical. The dataclass- and RPC-facing shapes are normet-py's.
- Tests: `tests/testthat/test-transport-analysis.r` (new), trajectory-physics
  tests in `test-trajectory.r`, the two backends in `test-scm.r`; the full R
  suite is **1203 passed, 0 failed, 0 skipped** (19 optional-package
  warnings; 1120 passed before this sync). `R CMD check
  --no-manual --no-build-vignettes` passes examples, documentation and tests
  (its two warnings are the skipped vignette outputs, not package problems).
- GUI suite: **261 passed, 1 skipped** (260 before; the added test is
  `test_transport_studio_layer1_physics_dateline_and_layer2_analysis`, which
  drives the physics/horizons build, the WCWT map, clustering and the footprint
  inversion on the bundled example tdumps). No walk or PDF rebuild: the branch
  changes no manual text or figure.

## R-own port of normet-py feature/prep-model-eval-v2, Phase 1: normalise v2

- Source: normet-py `feature/prep-model-eval-v2` at `d20b836` (the normalise,
  diagnostics and cross-fit sources last moved at `58a79db`/`9a9ec19`; the
  blocked-CV source at `29dfefa`). Phase 1 changes no vendored file: the
  vendored tree still matches the `74af4e0` sync below. The branch has since
  advanced to `d20b836`, whose GUI-side changes (the per-receptor tdump
  work-directory fix, the `physics` flag in `nm/io/trajectory.py`, the causal
  modules and one new transport test) are a separate sync; the live
  `vendor_py_gui.py --check` therefore reports **6 of 104** files would change
  until that sync is recorded.
- `R/nm_norm_normalise_engine.r` (new) holds the shared engine and its
  building blocks: pool-stream hashing, stratified/kNN/block draws,
  iid/balanced sampling, the three back-transform modes with Duan's factor,
  paired estimation, quantiles and per-date MC standard errors.
  `R/nm_norm_crossfit.r` (new) adds `nm_crossfit_normalise()` with its
  fold-local imputation; `R/nm_norm_diagnostics.r` (new) adds
  `nm_diagnose_normalisation()` and `nm_support_audit()`.
  `R/nm_utils_cv.r` gains `nm_blocked_time_cv()`. The public backends
  (`nm_normalise_lgb`, `nm_normalise_h2o`, `nm_normalise_auto`) forward the
  new options; `nm_generate_resampled()` gains the draw schemes while its
  default iid draws stay bit-identical to the legacy code. `FNN` is added to
  Suggests for the kNN paths, with a brute-force fallback.
- Numeric comparison against the Python branch, on matched fixtures and
  deterministic stand-in models: the no-resample engine agrees to
  ~2.2e-16 on `observed`, `normalised`, quantiles, `mc_se`, `factual`,
  `weather_effect` and `paired` in geometric, arithmetic and smearing modes
  and all three paired modes (the paired helper itself: 0, 0, 2.2e-16).
  Duan's phi matches exactly (1.064078). `nm_blocked_time_cv()` reproduces
  numpy `array_split` + embargo fold-for-fold (233/233 rows on the
  comparison fixture). `nm_support_audit()` now matches scipy on marginal
  support, per-column fractions, extrapolation rate and the kNN threshold to
  ~1e-15; the FNN pool-internal query uses `k` (FNN excludes self, while
  scipy's `k+1` query counts the zero self-distance).
- Tests: `tests/testthat/test-normalise-engine.r` (new, 212 expectations)
  covers back-transform/Duan/paired helpers, Jensen ordering, balanced full
  cycles and variance reduction, conditional-kNN cycles, block contiguity,
  batch/memory path parity with duplicate dates, pool isolation and
  `conditional_on`, strata derivation and stratified draws, blocked CV,
  support audit, diagnostics (clean vs leaky/shifted) and cross-fit fold
  coverage/smearing. Full R suite: **1415 passed, 0 failed, 0 skipped**
  (19 optional-package warnings, unchanged).
- Check: `R CMD build .` and `R CMD check --as-cran normet_0.3.1.tar.gz`
  give **0 ERROR, 0 WARNING, 3 NOTEs** — the new-submission note, the
  unverifiable local clock (future file timestamps) and local HTML Tidy, as
  in `cran-comments.md`. GUI suite: **261 passed, 1 skipped** (unchanged;
  nothing vendored moved).
- R package version moves to 0.3.1 (development after the submitted 0.3.0);
  `DESCRIPTION`, `CITATION.cff` and `NEWS.md` agree.

## R-own port of normet-py feature/prep-model-eval-v2, Phase 2: decomposition, PDP/ALE and rolling v2

- Source: normet-py `feature/prep-model-eval-v2` at `d20b836`. The
  decomposition sources last moved at `768ab1e` (with the review fixes at
  `d875dc9`); the PDP/ALE and rolling sources at `9a9ec19`/`58a79db`.
  Phase 2 changes no vendored file, so the live `vendor_py_gui.py --check`
  stays at **6 of 104** files (the separate GUI sync still pending).
- `R/nm_norm_decom_engine.r` (new) holds the shared v2 engine: calendar-aware
  stage strata, analytic base, LMDI/output-scale finalisation, the exact and
  antithetic-sampled coalition core, diagnostics/uncertainty result
  assembly, physical-group suggestion, event Shapley, TreeSHAP,
  attribution comparison, second-order Shapley interactions, cross-fitting
  and ALE. `R/nm_norm_decom.r` rewires `nm_decompose()`, `nm_decom_emi()`
  and `nm_decom_met()` onto it; `R/nm_model_pdp.r` adds the log-space
  back-transforms and `nm_ale()`; `R/nm_norm_rolling.r` is rewritten with
  floor-day windows, window-local pools, forwarded v2 sampling options,
  per-window refits and summary columns.
- Numeric comparison against the Python branch on one shared fixture, with
  a LightGBM model trained in Python and loaded by both sides (lightgbm
  4.6.0 on each): predictions agree to **2.8e-13**; `observed`,
  `predicted` and `residual` to 2.3e-13; the analytic `emi_base` is
  **identical** and both sides' `emi_noise` is exactly 0. Over 600
  resamples, the Monte Carlo columns agree within sampling error — the
  largest |z| of `diff / sqrt(se_R^2 + se_py^2)` is 2.73 across
  `emi_total`, `ws`, `t2m` and `blh` (mean |z| 0.70–0.88), and the
  emission components differ by at most 1.68 against a column SD of
  23.05. Both implementations close exactly:
  `predicted = emi_total + met_explained`,
  `met_noise = met_total - met_base - met_explained`, and
  `emi_base + components + emi_noise = emi_total`.
- Tests: `tests/testthat/test-decomposition-engine.r` (new, 94
  expectations) covers group suggestion and QC exclusion, calendar strata
  activation, exact base, diagnostics, multiplicative LMDI met/emi closure,
  paired uncertainty with preserved point estimates, exact Shapley
  interactions, event Shapley, historical emission column order,
  zero-resample quantile parity, TreeSHAP with groups,
  `nm_compare_attributions()`, cross-fit stitching and training-only
  imputation, ALE, PDP log back-transform and rolling option forwarding.
  Full R suite: **1509 passed, 0 failed, 0 skipped** (19 optional-package
  warnings, unchanged).
- Check: `R CMD build .` and `R CMD check --as-cran normet_0.3.1.tar.gz`
  give **0 ERROR, 0 WARNING, 3 NOTEs** (the new-submission, future
  timestamps and local HTML Tidy notes). The new exports are documented
  and in `NAMESPACE`; `MET_PHYSICAL_GROUPS` ships as a documented
  exported object. GUI suite: **261 passed, 1 skipped** (unchanged).

## R-own port of normet-py feature/prep-model-eval-v2, Phase 3: metrics, CV and probabilistic verification

- Source: normet-py `feature/prep-model-eval-v2` at `d20b836` (the metrics,
  CV and verification commit is `aea1da9`, with the review fixes at
  `29dfefa`). No vendored file changes; `vendor_py_gui.py --check` remains
  at **6 of 104**.
- `R/nm_utils_metrics.r` carries the extended statistics
  (`NSE`/`R2_oos`, `KGE`, `NRMSE`, `FB`/`FE`, `MG`/`VG`, `Spearman`,
  `slope`/`intercept`), the `effective_n` adjustment and the rewritten
  grouped/log-aware `nm_modStats()`. `R/nm_utils_metrics_eval.r` (new) adds
  `nm_exceedance_stats()` and `nm_compare_models()`.
  `R/nm_utils_metrics_ext.r` keeps `nm_modStats_grouped()` and gains the
  `weekday_start` label rule. `R/nm_utils_cv.r` rewires `nm_cv_score()`
  onto the blocked splitter with embargo, fold-local imputation, log
  fitting, pooled scoring and OOF output. `R/nm_verification.r` adds
  `nm_fair_crps_from_samples()`, `nm_crps_skill_score()`,
  `nm_interval_score()`, `nm_interval_coverage()`,
  `nm_pit_diagnostics()` and `nm_calibration_curve()`.
- Numeric comparison against the Python branch on one deterministic
  fixture: every requested statistic agrees to **7.1e-15** or better (most
  exactly); `effective_n` gives an identical `r`, p-value and star
  rating. The contingency table agrees to **5.6e-16**. `compare_models`'s
  scores, difference, DM statistic and p-value are **identical** to
  5.1e-15 (the bootstrap interval differs by design, R RNG vs numpy).
  Fair CRPS agrees to **1.7e-16**; the skill score, interval score and
  coverage are exact. The randomized PIT differs in its random draw
  (mean 0.5033 vs 0.5026, KS 0.2439 vs 0.2460) but reaches the same
  diagnosis; the calibration curve's bins and columns agree to
  **3.6e-15**.
- Tests: `tests/testthat/test-metrics-eval.r` (new, 72 expectations)
  covers the extended scores, the AR(1) effective-n effect, weekday and
  log-smearing `nm_modStats()`, exceedance contingency, the
  block-bootstrap/DM comparison, explicit truth scales, blocked CV with
  fold-local imputation and OOF output, the untouched validation target,
  and the Fair-CRPS/interval/PIT/calibration suite. Full R suite:
  **1568 passed, 0 failed, 0 skipped** (25 warnings: the 19 baseline
  optional-package warnings plus six `RhpcBLASctl` notices from the two
  CV tests' models).
- Check: `R CMD build .` and `R CMD check --as-cran normet_0.3.1.tar.gz`
  give **0 ERROR, 0 WARNING, 3 NOTEs** once the one WARNING this check
  surfaced was fixed: an Rd cross-reference to a `'0, 1'` range in
  `nm_pit_diagnostics()`'s `n_bins` documentation (the parameter text was
  reworded and the Rd regenerated). The same three NOTEs as before. GUI
  suite unchanged at **261 passed, 1 skipped**; nothing vendored moved.

## R-own port of normet-py feature/prep-model-eval-v2, Phase 4: preparation, feature engineering, model evaluation and pipelines

- Source: normet-py `feature/prep-model-eval-v2` at `d20b836`, merged to
  main as `e5199e9`: `27deaec` (preparation and feature engineering),
  `e2b3cb3` (model evaluation), `80b1197` (exports and the v2 test
  suite), `29dfefa` (review fixes), `32b8191` (pipeline wiring) and
  `d20b836` (the `build_model` imputation default). No vendored file
  changes; `vendor_py_gui.py --check` remains at **6 of 104**.
- `R/nm_utils_prepare.r` carries the v2 data layer: dedup modes, strict
  covariates, split-local imputation (`train_median`, `time_interp` with
  `max_gap` and circular degrees), the blocked split with embargo, and
  UTC/local calendar features. `R/nm_utils_featureeng.r` adds the freq
  grid for lags, rolling windows and lag diagnostics, pairwise ACF/PACF,
  met physics features and AQ screening; `R/nm_utils_features.r` adds
  `nm_model_feature_names()` and `nm_permutation_importance()`;
  `R/nm_model_io.r` adds the JSON metadata sidecar;
  `R/nm_model_predict.r` adds `strict_features`;
  `R/nm_backend_lightgbm.r` adds objectives, blocked CV, sample weights
  and native NaN; `R/nm_model_train.r` forwards the new options;
  `R/nm_pipeline_do_all.r` adds `cross_fit` and the block-bootstrap /
  cross-fit uncertainty modes; `R/nm_pipeline_multisite.r` adds
  `reference_pool` and `on_error`.
- Numeric comparison against the Python branch on one deterministic
  fixture (60 hourly rows with a gap): dedup first/last/mean values,
  split-local `time_interp`, UTC/local calendar features and gap-aware
  lag features are **identical**; rolling means agree to **1.3e-15**;
  ACF to **4.4e-16**, PACF to **5.1e-12**, raw CCF to **6.1e-16**; met
  physics to **4.6e-13**; AQ screening's cleaned target and
  meteorological column and all six flags are identical, globally and per
  station. The pre-whitened CCF first diverged because R's `stats::ar`
  (Yule–Walker) chose a different order on the gappy grid;
  `.nm_prewhiten()` now selects the order with the same OLS/AIC search
  as statsmodels' `ar_select_order(glob = FALSE)` (one shared hold-back
  window, AIC on the Gaussian likelihood) and agrees to **8.4e-7**, with
  the same peak lag (12). Feature order and strict prediction, the
  metadata round-trip, permutation importance, the LightGBM objective /
  weight / native-NaN paths, `do_all(cross_fit = TRUE)`,
  `do_all_unc()`'s block bootstrap and cross-fit ensemble (both CI
  methods, the seed-keyed weights) and the multisite pooled reference
  pool were exercised in the tests.
- Tests: `tests/testthat/test-prep-model-eval.r` (new, 105
  expectations) covers dedup modes, strict covariates, split-local
  interpolation and max-gap fallback, UTC/local calendar features,
  gap-spaced lags/rolling/lag diagnostics, screening with and without a
  group column, Celsius/Kelvin met physics, feature order and strict
  prediction, block permutation importance, LightGBM objectives,
  weights, native NaN and config validation, the metadata sidecar
  round-trip, `cross_fit`, prep forwarding, block bootstrap with both CI
  methods and uniform weighting, the cross-fit ensemble's weight column,
  and the multisite pooled pool with its `on_error`/`reference_pool`
  validation. Full R suite: **1673 passed, 0 failed, 0 skipped** (43
  warnings: the optional-package `RhpcBLASctl` notices from each
  LightGBM fit, one data.table shallow-copy notice, and the baseline).
- Check: `R CMD build .` and `R CMD check --as-cran normet_0.3.1.tar.gz`
  give **0 ERROR, 0 WARNING, 3 NOTEs** (the same three as before). GUI
  suite unchanged at **261 passed, 1 skipped**; nothing vendored moved.

## Sync with normet-py main at e5199e9 (Transport Studio physics and per-receptor tdumps)

- Vendored from normet-py `e5199e9` (the merge of `feature/prep-model-eval-v2`
  at `d20b836`). Gate: **0 of 104 file(s)** would change. Six vendored files:
  `trajectory_window.py` (pass `physics=True` to the build and the run; one
  work directory per receptor, because timestamp-named tdumps overwrote each
  other across sites; recursive `rglob` feeds every site's tdump to the
  Layer-2 analyses), `nm/io/trajectory.py` (the `physics` opt-in gate on the
  Layer-1 columns and their horizon slices), `nm/causal/prediagnostics.py`
  (`se_type` defaults to `"ols"`), `nm/causal/inference.py` (`zeta_omega`
  `None` handling), `nm/causal/bands.py` (small-pool block days) and
  `tests/test_gui_transport.py` (the per-receptor tdump regression test).
- R-own bridge and feature plumbing to match: `gui/normet_r_gui/nm/_r.py`
  accepts and forwards `physics` in `build_trajectory_features()` and
  `run_back_trajectories()`; `R/nm_io_trajectory.r` gives
  `nm_trajectory_features()`, `nm_build_trajectory_features()` and
  `nm_run_back_trajectories()` a `physics = TRUE` argument, omitting
  straightness, the inflow/mean-bearing sine/cosine pair, `rain_mm`,
  `blh_contact_frac`, `footprint_<name>` and the per-horizon
  `rain_mm_*`/`footprint_*` columns when `FALSE`, and keying the endpoint
  dedupe on the whole trajectory (start coordinates and id, not just the
  arrival time and release height) so two receptors' timestamp-named files
  both survive.
- GUI suite: **262 passed, 1 skipped** (261 before; the added test is
  `test_each_receptor_keeps_its_own_tdumps`). Full R suite: **1818 passed,
  0 failed, 0 skipped**. No walk or PDF rebuild: the sync changes no manual
  text or figure, and the manual's number-patched captions are untouched.

## R-own port of normet-py feature/prep-model-eval-v2, Phase 5: donor screening, honest DiD, conformal and harmonic counterfactuals, transport plots

- Source: normet-py `feature/prep-model-eval-v2` at `d20b836`, merged to
  main as `e5199e9` (the parity worktree is at `e5199e9`). No further
  vendored file changes; `vendor_py_gui.py --check` stays at **0 of 104**.
- `R/nm_analysis_transport.r` gains `nm_screen_donor_transport()` (the
  `"donor_back"` spillover and `"treated_back"` upwind screens against
  BLH-coupled trajectories) and `nm_is_trajectory_qc_column()` /
  `TRAJ_QC_SUFFIXES`. `R/nm_causal_spatial.r` gains `nm_screen_donors()`
  (donut distance band, compass sectors, transport screen, with kept/dropped
  donors and reasons) and `nm_donut_hole_sensitivity()` (refits the chosen
  SCM backend by radius and for the transport-screened pool, retaining the
  fits). `R/nm_causal_pre_trend.r` gains `se_type = "hac"` with Newey-West
  mean and slope standard errors, `nm_honest_did_bounds()` (Rambachan-Roth
  relative-magnitude, level-magnitude and smoothness bounds, Imbens-Manski
  uniform intervals, exact breakdown values). `R/nm_causal_inference.r` gains
  `nm_conformal_inference()` (refitting conformal p-values and intervals for
  a panel intervention, mean or L_q statistic, circular or iid permutations).
  `R/nm_counterfactual_harmonic.r` (new) carries
  `nm_harmonic_counterfactual()`, `nm_harmonic_fit()`,
  `nm_harmonic_predict()` and `nm_harmonic_evaluate()` (168-cell
  day-of-week x hour calendar model, trend, Fourier harmonics, holiday
  indicator and standardised/quadratic covariates; time-blocked Ridge CV;
  parametric or moving-block bootstrap bounds; HAC net-impact SE).
  `R/nm_plotting.r` adds `nm_plot_receptor_grid()`,
  `nm_plot_trajectory_clusters()`, `nm_plot_footprint_inversion()`,
  `nm_plot_shapley_interactions()` and `nm_plot_honest_did()`.
- Numeric comparison against the Python branch on deterministic fixtures:
  the transport donor screen and `screen_donors()` agree exactly; the donut
  sensitivity's ATT agrees to **6.9e-4** (the ASCM backend's tolerance) and
  its donor counts and specifications match; the honest-DiD bounds, intervals
  and breakdown values agree to **3.6e-15**; the harmonic counterfactual's
  coefficients, baseline and impact agree to **1.74e-12**; conformal
  inference's ATT agrees to ~**1e-4**, its p-value is identical, and its
  interval ends agree to ~**2e-3**.
- Tests: `tests/testthat/test-transport-causal.r` (new, 135
  expectations) covers the QC-column test and both transport screens, the
  donut and combined-donor specifications and reasons, honest-DiD nesting
  and null breakdowns, HAC pre-trend, conformal bracketing/pointwise bands
  and permuted-null p-values, the harmonic model's step recovery, BAU
  equality, covariate scaling/quadratics and block bootstrap, and the five
  plotting helpers. `test-trajectory.r` adds the `physics = FALSE`
  column-set test and the two-receptor endpoint regression; `test-pre-trend.r`
  expects the new `se_slope`/`se_type`/`hac_lags` fields. Full R suite:
  **1818 passed, 0 failed, 0 skipped** (43 warnings: the optional-package
  `RhpcBLASctl` notices, one data.table shallow-copy notice and the
  baseline).
- Check: `R CMD build .` and `R CMD check --as-cran normet_0.3.1.tar.gz`
  give **0 ERROR, 0 WARNING, 3 NOTEs** (the same new-submission, future
  timestamps and local HTML Tidy notes). GUI suite: **262 passed,
  1 skipped**.

## Sync with normet-py main at 535ff39 (PR #9: Chronos-2, stripped from this window)

- Vendored from normet-py `535ff39` (the merge of PR #9,
  `feature/chronos2-core-primitives`). Chronos-2 runs a PyTorch model with a
  ~500 MB checkpoint, and the RPC bridge carries only lightgbm/H2O model
  handles, so this window keeps no chronos-2 backend: `r_patches.py` strips
  its checkpoint save/load buttons and methods, the ICN normalisation box and
  its handler, the chronos deweather/ICN and seeded paths, its rolling/PDP
  split and the chronos entry in the SCM window.
- Three vendored files change, all generic: `nm/plotting.py`
  (`plot_attention_attribution`, `plot_imputation`, and the native quantile
  `pdp_lower`/`pdp_upper` band in `plot_pdp_grid`), `nm/agent/readings.py`
  (`imputation_reading`, `backtest_reading`, `events_reading`) and
  `scm_window.py` (an `idx` local in the backend loop). Gate after the write:
  **0 of 104 file(s)** would change.
- GUI suite: **262 passed, 1 skipped**. No R or manual change, so no R suite,
  walk or PDF rebuild: the synced manual is byte-identical and its
  number-patched captions are untouched.

## Sync with normet-py main at 6ae509b (PR #10: first-principles v3; no vendored change)

- PR #10 merged `feature/first-principles-v3` (`853ebad`, with the review fixes
  `2904801` and `54f5193`): DML deweathering (`dml_normalise`), control
  variates and Markov block resampling in normalisation, conserved Ox-NOx and
  regime-conditioned chemistry, ICN surprise/Shapley, two-stage deweathered
  SCM with variance propagation, spillover-corrected transport SCM, joint
  multisite footprint inversion, and synthetic benchmarks F1-F5. 16 new
  top-level exports; no GUI file and no vendored library module changes, so
  `vendor_py_gui.py --check` stays at **0 of 104** and the window is untouched.
- Ported to R in this repository; the R-own section below records it. The
  branch map had left these R-own candidates, in the order that feeds the
  rest: the synthetic benchmark generator/scorer
  (`R/nm_benchmarks.r`), `nm_dml_normalise()` (no R analogue; the existing
  `nm_crossfit_normalise()` is plain cross-fitting), the two new normalise
  options (`control_variates`, `block_mode = "markov"`), conserved Ox-NOx /
  regime-conditioned chemistry, deweathered and transport-adjusted SCM, and
  `nm_invert_multisite_footprints()` (the only gap in the otherwise complete
  transport port).

## Sync with normet-py main at e269c1f (PR #11: the package layout)

- Vendored from normet-py `e269c1f` (PR #11, commit `5bd695c`). The package
  moved into subpackages: `core/` (exceptions, i18n), `viz/` (style,
  figstyle, plotting), `data/` (datasets), `eval/` (benchmarks), `reporting/`
  (report) and `app/` (cli, mcp_server). The historical flat modules remain as
  aliases that replace themselves with the subpackage module. The GUI changes
  are import paths and docstring references only.
- `vendor_py_gui.py` now copies `nm/core/` and `nm/viz/` (seven files,
  including the two `__init__.py`) beside the flat aliases this window's `nm`
  imports, and rewrites the aliases' `importlib.import_module("normet.…")`
  target to `normet_r_gui.nm.…`. `test_gui_transport.py`'s
  `normet.data.datasets` import is patched to the R package's own
  `normet_r_gui.nm.datasets` (its `example_traj_dir` reads
  `inst/extdata/traj`), so `data/datasets.py` is not vendored. Gate:
  **0 of 111 file(s)** would change.
- GUI suite: **262 passed, 1 skipped**. The vendored manual is byte-identical
  (only normet-py's `docs/manual/make_figures.py` changed, which is not
  vendored), so no walk or PDF rebuild and the number-patched captions stand.

## R-own port of normet-py PR #10 (first principles v3: DML, chemistry, deweathered SCM, benchmarks)

- Source: normet-py `feature/first-principles-v3` (`853ebad`, merged as `6ae509b`
  with the review fixes `2904801` and `54f5193`). R-own work, not vendored: the
  window is unchanged and `vendor_py_gui.py --check` stays at **0 of 111**.
- New modules: `R/nm_norm_dml.r` (`nm_dml_normalise()`, an orthogonal
  partially linear double-ML with a DCT-II slow trend, blocked/embargoed folds,
  date columns excluded from the tree and a global residual baseline;
  `nm_dml_result`), `R/nm_benchmarks.r` (`nm_make_synthetic_benchmark()` for
  F1-F5 and `nm_evaluate_benchmark()` with NRMSE, bias, event recovery,
  absorption, WRF and Pearson), `R/nm_analysis_chemistry.r`
  (`nm_normalise_ox_invariant()`, `nm_normalise_regime_conditioned()` and their
  result classes), and `R/nm_causal_deweathered.r` (`nm_deweathered_scm()` with
  `se_total = hypot(se_met, se_scm)` and `nm_transport_adjusted_scm()` with a
  HAC spillover estimate and a per-backend naive-path alignment).
- Extended: `R/nm_analysis_transport.r` gains `nm_invert_multisite_footprints()`
  (shared region coefficients, spatial smoothing, automatic ridge,
  moving-block bootstrap; de-weathered series preferred);
  `R/nm_utils_featureeng.r` gains `include_memory`/`residence_tau_hours`/
  `ssrd_col`/`precip_col` with the causal-EMA `stagnation_memory`,
  `photochemical_dose` and `wet_scavenging_memory`; the normalise engine and
  `nm_normalise_lgb()`/`nm_normalise_h2o()`/`nm_normalise()` gain
  `control_variates` and `block_mode = "independent" | "markov"` (both default
  off, so existing results are unchanged).
- Parity checks against the Python source: the benchmark truth and six scores
  agree to ~1e-15 (R draws at 17 digits); the DML basis, fold ridge and pooled
  baseline agree to <=5e-14 with a numpy transcription; the memory-feature EMA
  agrees to <=1e-13; the multisite inversion agrees to <=3e-13 across fixed,
  automatic and sequence alpha, spatial penalties, non-negativity and irregular
  grids; the deweathered-SCM uncertainty identities and the transport gamma
  recover the constructed values. R's RNG and backend differ, so values are
  reproducible in R but not draw-identical to numpy.
- Tests: seven new files (`test-norm-dml.r`, `test-benchmarks.r`,
  `test-analysis-chemistry.r`, `test-causal-deweathered.r`,
  `test-multisite-inversion.r`, `test-normalise-options.r`,
  `test-met-memory-features.r`). Full R suite: **FAIL 0 | ERROR 0 | WARN 60 |
  SKIP 0 | PASS 2355** (1818 before; includes the per-site memory-reset test.
  The warnings are the optional `RhpcBLASctl` notes and the baseline).
  `R CMD build` and `R CMD check --as-cran`: **0 ERROR, 0 WARNING,
  3 NOTEs** (the same new-submission, future-timestamp and local-HTML-Tidy
  notes). GUI suite after reinstalling the package: **276 passed, 1 skipped**
  (it also carries the later PR #12/#14 syncs). No manual or figure change,
  so no walk or PDF rebuild.

## Sync with normet-py main at de861f1 (PR #12 v3 surfaces, PR #13 ICN draw bank)

- Vendored from normet-py `de861f1` (PR #12 `bc5600e`, its commit `eb51e8a`;
  PR #13 `1851c46`). Seven files change: `_panel_analyse.py` (the Normalise
  engine selector with the DML/Ox/regime boxes, control variates and block
  resampling; the Decompose interactions tick), `_run_analyse.py` (the engine
  branches, the new normalise arguments, Shapley interactions),
  `_panel_inputs.py` (File → Load Example → Synthetic benchmark… and File →
  Score benchmark against truth), `_shell.py` (the two menu entries),
  `scm_window.py` (the deweathered and transport backends and their
  controls), and `trajectory_window.py` (multi-receptor inversion);
  `test_gui_transport.py` gains the two multisite tests. normet-py's
  `test_surface_wiring.py` covers its CLI and MCP as well, so it is not
  vendored.
- Stripped (Chronos-2 has no R side): the ICN decompose Engine row and its
  `decompose (icn)` branch (the standard engine only), the Chronos norm
  box's Surprise-tau and draw-bank widgets and handlers (PR #13's Save/Load),
  the `_is_chronos` guards the new engine branches read, and the Chronos SCM
  backend tip and fit branch. The fit passage now ends at `deweathered`, so
  PR #12's two new SCM backends survive; no `_chronos`/`decom_engine`/`icn`
  reference remains.
- R bridge: `nm/_r.py` gains `dml_normalise`, `normalise_ox_invariant`,
  `normalise_regime_conditioned`, `shapley_interactions`,
  `invert_multisite_footprints` and the normaliser's
  `control_variates`/`block_mode`/`block_hours`; `nm/causal/__init__.py`
  gains `deweathered_scm` and `transport_adjusted_scm`; the new
  `nm/eval/benchmarks.py` wraps `nm_make_synthetic_benchmark` and
  `nm_evaluate_benchmark`. `rpc.R` lets the eight new classed result lists
  cross as plain lists. Results come back in normet-py's shapes (date-indexed
  frames, attribute results).
- R package: `nm_add_met_physics_features()` gains `group_col` (the causal
  memory state restarts at each site, as Python's does), with a test; the Rd,
  `NEWS.md` and `AGENTS.md` are updated.
- Gates: `vendor_py_gui.py --check` **0 of 111**; GUI suite **274 passed,
  1 skipped** (262 vendored before, plus the two multisite tests and the ten
  R-own bridge tests in `tests/test_r_bridge_surfaces.py`); R suite **FAIL 0 |
  WARN 60 | SKIP 0 | PASS 2355**; `R CMD build` and `R CMD check --as-cran`
  **0 ERROR, 0 WARNING, 3 NOTEs** (the same three as before).
- Manual: PR #12/#13 change no manual file, so no figure walk or PDF rebuild;
  the number-patched captions stand.

## Sync with normet-py main at d544505 (PR #14: the window's met physics features)

- Vendored from normet-py `d544505` (PR #14 `cddff3a`). Three files change:
  `_panel_inputs.py` (File → Add met &physics features…, whose handler asks
  whether the causal memory integrals go in too and ingests the enriched table),
  `_shell.py` (its menu entry) and `tests/test_gui_extra.py`
  (`test_add_met_features_ingests_the_enriched_table`).
- R bridge: `nm/_r.py` gains `add_met_physics_features`, forwarding the column
  roles, `temp_unit`, `include_memory` and `group_col` to
  `nm_add_met_physics_features`; `nm/__init__.py` exports it. The window passes
  `group_col="site"` when the table has a site column, so the memory state
  restarts per site (the R change the previous sync added).
- Gates: `vendor_py_gui.py --check` **0 of 111**; GUI suite **276 passed,
  1 skipped** (274 before, plus the vendored test and an R-own forwarding test
  in `tests/test_r_bridge_surfaces.py`). No R package or manual file changes, so the
  R suite/check are not rerun and there is no figure walk or PDF rebuild.

## Sync with normet-py main at 8c6ee64 (PR #15: the remaining-todo audit fixes)

- Vendored from normet-py `8c6ee64` (PR #15 `f620ae6`). Five files change and
  all patches apply: `_panel_analyse.py` (the conserved-Ox NO selector gains
  an explicit "(none)"), `_run_analyse.py` (Markov resampling needs Block
  hours > 1, and "(none)" maps to no NO column), `scm_window.py` (the design
  frame now carries the SCM covariates and the spillover column the staged
  backends read), `tests/test_gui_extra.py` (the NO-combo test) and
  `tests/test_gui_smoke.py` (the design-frame assertions).
- Not ported (no R side): `_chronos.py`'s draw-bank `surprise_tau`, the CLI's
  `invert-footprints` date parsing and `normalise-ox --no-col none`
  sentinel, the MCP/agent option handling and their `test_surface_wiring.py`
  tests; this window has no CLI and no Chronos-2 draw bank.
- R package: `nm_normalise()`, `nm_do_all()`, `nm_do_all_unc()` and
  `nm_crossfit_normalise()` now refuse `block_mode = "markov"` without
  `block_hours > 1` instead of silently drawing independently;
  `nm_do_all_unc()` and `nm_crossfit_normalise()` gain the
  `block_mode`/`control_variates` pass-through they lacked, and
  `nm_do_all()`'s cross-fit branch and outer cache key carry both.
  `nm_normalise()` validates before its cache lookup, and the R bridge sends
  `no_col = ""` when the window's NO selector says "(none)" (a `None` kwarg
  is dropped before the RPC, which left R's default `"NO"` in force). Tests
  are in `test-normalise-options.r` and `test_r_bridge_surfaces.py`.
- Gates: `vendor_py_gui.py --check` **0 of 111** (against a clean `8c6ee64`
  tree; the sibling checkout's manual sources were being edited locally);
  GUI suite **277 passed, 1 skipped** (276 before, plus the NO-combo test);
  R suite **FAIL 0 | ERROR 0 | WARN 72 | SKIP 0 | PASS 2367** (2355 before,
  plus the new expectations and the forwarding comparisons);
  `R CMD build` and `R CMD check --as-cran` **0 ERROR, 0 WARNING,
  3 NOTEs** (the same three as before).
- Manual: PR #15 changes no manual file, so no figure walk or PDF rebuild.

## Sync with normet-py main at d5c851e (the 0.3.0 manual rebuild)

- Vendored from normet-py `d5c851e` ("Rebuild the user manual for 0.3.0 in both
  languages"). Manual-only: `normet_manual.tex` and `normet_manual_zh.tex`
  change; no GUI module and no test changes, so the window and the suite are
  unchanged (111 files, **0 of 111 would change** after re-anchoring the patches).
- The rebuilt book documents the v3 surfaces this window already carries: the
  four normalisation engines, Double-ML, conserved Ox and regime-conditioned
  normalisation, pairwise Shapley interactions, the benchmarks (F1-F5), met
  physics features with memory, the staged SCM backends (ascm, sdid,
  deweathered, transport) and Transport Analysis; new File-menu rows, run
  buttons, defaults rows and the section text were rewritten upstream.
- Re-anchored 34 patches (17 EN, 17 ZH) to the new text, and extended five of
  them to swallow the new ICN passages (the features bullet, the samples note,
  the Normalise summary). Chronos-2/ICN removals still apply: the title-page
  version is `1.0.0` (the GUI's, upstream writes the py package's 0.3.0), the
  MCP count is 29 tools (upstream 26), `(standard or icn)` is `(standard)`,
  the meteorology engine paragraph has no ICN/deweather engine clause, the SCM
  backend list and the too-slow verdict drop `chronos`, and the three ICN
  defaults rows are gone. Python spellings became R ones
  (`control_variates = TRUE`, `block_mode = "markov"`, `nm_dml_normalise`,
  `paired = "log_ratio"`, `nm_normalise_ox_invariant`,
  `nm_normalise_regime_conditioned`, `nm_shapley_interactions`,
  `n_permutations = NULL`, `nm_evaluate_benchmark`,
  `nm_add_met_physics_features(include_memory = TRUE)`).
- The captions keep this window's own R-run numbers; the walks below printed
  exactly the `N` values the patches fill (test n 1,449 / R2 0.879 / RMSE 8.60,
  train n 4,344 / R2 0.986, mean(normalised - observed) +0.36, the monthly
  means, February-April 34.0 / 51% / 30.7, emission sigma 43.1 / 7.47 / 7.35 /
  8.25 / 4.14, met sigma 16.80 / 9.53 / 4.86 / 6.00 / 4.98, multiscale 2.9,
  SCM ATT -18.15, uncertainty 93 / 6 / 1 with total 144.6). The trend-break
  caption's own numbers (12:00, 82.8%, +0.13049, +0.00835) and the events
  caption's (3 windows, 2.31, 2020-03-04 15:00-19:00) match the walk.
- Gates: `vendor_py_gui.py --check` **0 of 111** (against a clean `d5c851e`
  worktree); EN walk exit 0, all 23 figures rewritten; ZH walk exit 0, all 23
  figures rewritten; books rebuilt **EN 67 pages, ZH 68 pages** (both settled
  after 3 passes); `test_manual.py` **2 passed**; GUI suite **277 passed,
  1 skipped** as before (manual-only sync). The R package is untouched.

## Sync with normet-py main at e25e8dc (the post-0.3.0 manual audit)

- Vendored from normet-py `e25e8dc` ("docs(manual): correct the post-0.3.0
  audit findings in both books"). Manual-only: `normet_manual.tex` and
  `normet_manual_zh.tex` change; no GUI module and no test changes.
- The corrected passages carry over: FLAML is a trial-bounded search (30
  trials; LightGBM 6 in the window, 50 in the library) with the
  `time_budget`/`max_iter` rule, the model caption names 30 trials, the
  result tabs follow workflow order, `ICNDesign` is exported as
  `foundation.ICNDesign` with both presets and the defaults table entry, and
  the SCM placebo caption explains Abadie's RMSPE-ratio line (treated
  115.65, rank 53 of 54, p = 0.981) as not being the verdict.
- Re-anchored 23 patch bindings (EN and ZH) to the corrected source text. The
  Chinese conformal term is 保形 throughout, including the API table row that
  the R-side patch rewrites (`nm_scm_diagnostics`,
  `nm_conformal_effect_interval`); one 共形 had survived there and is fixed.
- The Chronos-2/ICN removals and the R spellings still apply unchanged. The
  captions keep this window's own R-run numbers, so no figure walk was needed
  and the figures are unchanged.
- Gates: `vendor_py_gui.py --check` **0 of 111**; books rebuilt **EN 68
  pages, ZH 69 pages** (both settled after 3 passes); `test_manual.py`
  **2 passed**; GUI suite **277 passed, 1 skipped** as before (manual-only
  sync). The R package is untouched.

## Sync with normet-py main at fbb21d7 (e25e8dc -> fbb21d7 overhaul, GUI and manual sync)

- R package (`eb00b05`..`609ebc1`): seasonal trend corrections; `R/` and
  `tests/testthat/` filenames reorganized to mirror normet-py modules; core
  statistical, causal, model, IO, viz and reporting updates; fast-track
  stratified quadrature normalisation (`method = "auto"`, `n_strata = 160`,
  `return_discretisation_band`), `F6_interaction_dial` benchmark,
  counterfactual separability audit (`nm_counterfactual_separability_audit`,
  `nm_diagnose_normalisation`), hindsight episode counterfactual and harmonic
  carryover, Andrews HAC bandwidth and full-horizon `nm_conformal_inference`
  with `ci_connected`; causal-physics stack (stability, thermal mediation,
  diurnal EIV, path-conditional / tracer-ratio / SIMEX de-weathering) and
  pure-R world model (`nm_fit_world_model`, `nm_wm_*`, `nm_fit_latent_jepa`,
  `nm_fit_multisite_world_model`); agent job locking, readings and MCP server
  aligned (44 exported MCP tools).
- GUI sync: vendored from normet-py `fbb21d7` (121 files total, adding
  `network_window.py`, `nm/world_model.py`, `nm/core/hac.py`,
  `nm/core/stability.py`, `nm/io/stations.py`, `nm/utils/columns.py`,
  `nm/utils/_rust.py`, `nm/agent/assistant_{kernel,loop,shared}.py` and
  `tests/test_gui_causal_physics.py`), with `r_patches.py` updated for the
  `Chronos-2` -> `Chronos` upstream rename and R-own bridge wiring for the
  fast-track, causal-physics and world-model controls.
- Manual sync (`manual_patches.py`): re-anchored all 36 EN/ZH patches broken
  by the `Chronos-2` -> `Chronos` rename and the updated conformal/samples
  passages; updated the MCP tool count to 44; added R-name and syntax patches
  for the deterministic fast-track paragraph, Andrews HAC /
  `nm_conformal_inference` / `nm_transport_adjusted_scm`, counterfactual
  separability and hindsight (`sec:separability`, stripping ICN-only debiasing
  and pairing), and the pure-R world model (`sec:worldmodeltheory`, stripping
  Chronos `embed_patches` and PyTorch/NumPy references); removed the
  Python-only `lfilter`/`exact_order` EMA sentence. Chronos/ICN remain removed
  throughout, the Chinese conformal term stays 保形, and the captions retain
  this window's own R-run numbers.
- Figures: both EN (`figures/`, 10m40s) and ZH (`figures_zh/`, 10m21s)
  `walk_gui.py` walks ran to completion, redrawing all 23 EN and 23 ZH PNGs
  (showing the new Normalise Method/strata fast-track controls, CPU cores,
  Okabe-Ito curves, exact MAE CRPS reference, and 24-slot seasonal trend
  output). Updated `manual_patches.py` caption numbers (`norm_diff` −0.03,
  monthly means, emission/met σ values, `D_fast` 2.4, events max score 2.25,
  trend-break SSE −85.3% & slopes, SCM placebo ratio 115.73) and re-applied
  via `vendor_py_gui.py`.
- Gates: `vendor_py_gui.py --check` **0 of 121 file(s) would change**; books
  rebuilt **EN 71 pages, ZH 71 pages** (both settled after 3 passes, 0 errors,
  0 undefined references); `test_manual.py` **2 passed**.

## Local setup used here
- R 4.3 + normet installed from this repo (`R CMD INSTALL .`), lightgbm R package
  built from GitHub source (`Rscript build_r.R` in microsoft/LightGBM).
- `pip install -e gui pytest`, plus normet-py (`pip install -e ../normet-py[gui]`) only
  to compare outputs.

## Tooling (no normet-py sync): catalogue, ledger, warm bridge

- The native runner's CLI is now generated from `gui/catalog/analyses.json`
  (`gui/tools/gen_catalog.py --write`), with `parser_golden.json` pinning the
  pre-catalogue parser and `--audit` checking the entries' R functions, MCP
  tools and window methods. The catalogue accounts for all 44 MCP tools and
  `--audit` fails on one it does not know; `Sync check` runs it with R's
  Imports installed. The bridge's `info.commands` comes from the same
  catalogue (Chronos-era names marked `unsupported`).
- The manual's numbers are one record: `gui/docs/manual/ledger.json`, written
  by `walk_gui.py` and read by `manual_patches.py` (`@key@` fill). The
  bootstrapped ledger keeps the current books' numbers; the next walk updates
  it, after which `vendor_py_gui.py` re-fills the TeX before the books rebuild.
- `gui/normet_r_gui/_rpc.py` keeps a warm R (`rpc.R --worker`) for small
  calls; training, normalising, bootstraps, SCM and trajectory runs stay
  one-process (`_ISOLATED`), and `NORMET_RPC_MODE=isolated` restores the old
  path. Tables cross as feather when R's `arrow` and Python's `pyarrow` both
  load, else CSV; models are cached by path and mtime. Measured: cold 2.9s vs
  warm 19ms for `.gui_check`; 200k x 13 table 140ms feather vs 6.7s CSV.
- Gates: new `Sync check` workflow (pinned normet-py sha, vendor, catalogue,
  ledger, native `swift test`); GUI suite baseline **346 passed / 1 skipped**
  (19 new tests; suite ~8-11 min with the warm bridge).

## Portability fixes carried by this checkout (12-14)

- **pandas 3** (Copy-on-Write) hands back read-only arrays from `to_numpy`, so
  the vendored `polar_plot` masked a copy (`r_patches.py`); the same one-line
  fix is pushed upstream as normet-py `fix/viz-pandas3-polar` (20027ff), and
  the patch is dropped at the next sync to a commit containing it.
- **Windows job lock**: `filelock` + rename of the locked `.part` fails on
  Windows (an open handle blocks the rename), so `rpc.R`'s job runner locks
  `running.lock` itself and the reader treats an unlocked file younger than
  the start grace as still starting (PID/launch fallback). The upstream Python
  runner is POSIX-only (`fcntl`) and needs no change.
- CI: `R-CMD-check` and `Build GUI` cancel superseded runs (`concurrency`).
