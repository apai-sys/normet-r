# normet — the macOS-native front end (R engine)

A macOS-only front end for `normet-r`, built to stand beside the cross-platform
PySide6 window. SwiftUI, Swift Charts, the system's tables and menus, on top of
the `normet` R package driven through `native-mac/bridge/`: no science is
implemented in Swift, every number comes from `normet` in R through the bridge.

```
SwiftUI app  ⇄  one JSON request / one JSON response per line  ⇄  python native-mac/bridge/normet_bridge.py  ⇄  normet (R)
```

## What is here

- `bridge/normet_bridge.py` — a stdlib JSON-RPC daemon backed by `gui/normet_r_gui`
  and R (`Rscript`). It holds no model: each asynchronous job runs `bridge/r_cli.py`
  in its own folder, so the bridge never blocks, the app polls a job's state, and
  `job.json` records the command. `bridge/CONTRACT.md` lists every method.
- `Normet/` — a SwiftPM executable (Swift 6, macOS 14.4). `BridgeClient`
  (an actor) launches the daemon and routes each reply to the request with the
  same id; `AppModel` holds the connection, the table, the job and the result;
  each panel decodes what it needs and draws it with Swift Charts.
  `Normet/Tests` pins the wire vocabulary and the chart's drawing
  reduction — the logic a silent change would break without a build failure.

The app runs the checkout's bridge and `gui/` straight from the repository, with
one provision: `tools/build_app.sh` also stages `gui/` and `bridge/` under
`~/.normet/engine-r` (separate from `normet-py`'s `~/.normet/engine`). Both the
bridge and `EngineBridge.swift` prepend `/usr/local/bin` and `/opt/homebrew/bin`
to `PATH` so `Rscript` is always found even when launched from Finder or Dock.

## Panels

The sidebar lists them in the order of the analysis, with the open table and
Settings pinned at its foot. The layout, colours and controls follow the sibling
macOS apps (`Theme.swift` and `Components.swift`), in light and dark, English and
Chinese.

| Panel | What it does |
|---|---|
| **Overview** | Where to start: open a table or a bundled example, what is loaded, and the next step. |
| **Data** | Open a CSV/Excel/Parquet table or a bundled example; rows, span, each column's role, missing values, range and the column the engine reads timestamps from; the engine's own reading of the table. Attach meteorology, join trajectory features, add meteorological physics/memory/stability features, run EIV calibration or RTS Kalman BLH fusion, and exclude spans. View the record, diurnal/weekly/seasonal cycles, wind/pollution roses and polar plot, column statistics, QA/QC screen (`screen-aq`) and lag structure (`lag`). |
| **Model** | Trains the model (`train`) on `normet-r`: target, covariates, calendar variables, and backend — LightGBM (random search trials, CV folds, boosting rounds, early stopping, learning-rate and leaf ranges, random/blocked folds), H2O AutoML (search models, algorithms, runtime cap), or World model (fast track) — plus split settings and walk-forward CV (`cv`). |
| **Normalise** | Fast track, Monte Carlo, DML (out-of-fold), Cross-fit (blocked), conserved Ox–NOx, Regime-conditioned, Path-conditional (T→E→Y), Tracer ratio, and SIMEX (EIV debias), with adaptive convergence sampling, custom resample pools, counterfactual separability diagnostics, thermal mediation audit, and nocturnal BLH/EIV leakage audit. |
| **Decompose** | Emission or meteorology decomposition (`decompose`), with sequential or exact Shapley attribution, physical variable groups, and pairwise Grabisch–Roubens interactions. |
| **Trend** | Mann–Kendall and Theil–Sen slope with moving-block bootstrap and segmented trend-break detection (`trend-breaks`). |
| **Events** | Anomalous-episode detection (`events`): IQR, isolation forest, STL residual, or JEPA action-conditioned latent innovation scores. |
| **World model** | Separable latent world model (`world-model`), separability certificate, and counterfactual rollout (`world-rollout`). |
| **Rolling** | Windowed rolling normalisation and multi-scale (fast/meso/slow) decomposition. |
| **PDP** | Partial dependence (`pdp`) and accumulated local effects (`ale`) on a shared y-axis. |
| **Uncertainty** | Model-form vs weather-resampling uncertainty decomposition across LightGBM or H2O ensembles. |
| **Synthetic control** | Twelve estimators (`ascm`, `scm`, `mlscm` with LightGBM/H2O, `abadie`, `did`, `mcnnm`, `robust`, `sdid`, `deweathered`, `transport`, `jepa`, `bayes`), placebo tests (space/time), all-units ranking, staggered adoption, conformal/HAC inference, event study, pre-trend test, jackknife/bootstrap bands, HonestDiD bounds, leave-one-donor-out, JEPA donor similarity, spatial layout, donor screen, panel preparation, and donut-hole sensitivity. |
| **Benchmark** | Synthetic F1–F6 benchmark generation, evaluation with shuffled-weather null control, and world-model benchmark harness. |
| **Polar** | Directional wind/speed binning (mean, median, P95, max) and polar plot. |
| **Assistant** | Interactive AI assistant over the engine's tools. |
| **Data Studio** | Download UK openair, EEA, or OpenAQ station series merged with meteorology, or Open-Meteo ERA5 station weather. |
| **Transport** | Joint footprint inversion, HYSPLIT back-trajectories, trajectory physics, trajectory features, WCWT/WPSCF receptor grids, footprint matrix, source inversion, and air-mass trajectory clustering. |
| **Network** | Multisite world model separating shared regional plumes from station-local residuals. |
| **Report** | HTML/Markdown run reports and publisher-sized publication figures (Elsevier, Nature, Copernicus, ACS) with live preflight checks. |
| **Jobs** | Running and completed jobs, logs, cancellation, and Save as Script. |
| **Methods** | Auto-generated Methods paragraph from the session's actual settings. |
| **Settings** | Repository, R/Python engine versions, job folder, optional YAML config, appearance, and language (EN/ZH). |

The assistant answers as it goes: the bridge writes each tool call and each model
turn as an event on the open request, so the column fills in rather than waiting,
and the composer's stop button reaches the running answer.

### Sessions

*Save Session…* (⌘S) writes the table's path, every step's settings and the
result files on screen to a JSON file; *Open Session…* restores them — the table
first, then the settings, then the results that still exist, including the
imputed series, the screening summary and cleaned copy, the lag diagnosis, the
air-mass clusters, the backtest coverage, the generated benchmark, the SCM
series with its inference checks and all-units ATT ranking, the trajectory
feature table and receptor grid, and the print figure — and *Reopen Last
Session* reads the copy the app
keeps after each finished step at `~/.normet/last_native_session.json`, so
closing the window loses nothing. A
session written before a setting existed still opens: a missing key takes its
default. The Qt window's `.normet` joblib is a different format and is not read
here. *Save as Script…* on the Jobs page is the command log: each job's argv
from its `job.json`, oldest first, as a `#!/usr/bin/env bash` script with
`set -euo pipefail`; a finished job is a live `normet` call, a failed or running
one is commented out. *Export Current Result…* (⌘E) copies the file behind the
current page's result to a chosen path, and *Export the Working Table…* copies
the working table as the later steps read it; both are ⌘K actions too.

## Checking the layout and smoke tests

- `Normet --selftest [repo-root]` runs a headless end-to-end check against
  the Python bridge (interpreter, ping, `info`, bundled examples, load,
  inspect, series, jobs, and unknown-method rejection) and exits non-zero on any
  failure.
- `Normet --snapshot <folder> --example my1` renders all 22 panels, each
  as the whole window (sidebar, title bar, panel, status bar), into an offscreen
  borderless `NSWindow` (`cacheDisplay(in:to:)`, 1180×780) so AppKit-backed
  controls, tables, and Swift Charts are captured faithfully, then exits.
  `--appearance light|dark`, `--language en|zh` and `--assistant` (the assistant
  column, 360 wider) choose what is drawn. `--decomposition <result.csv>` draws
  a decomposition on its page, `--result <normalised.csv>` fills the normalise,
  trend, events and rolling pages (with `--open` for the table), `--engine ox`
  (or another method name) shows that Normalise engine's controls,
  `--decompose-method meteorology` draws the Decompose page's attribution and
  group controls, `--session <file.json>` opens a saved session before drawing
  (its table, settings and result files), and
  `--snapshot-size 1180x1900` renders a taller window when a page overflows.
- Shortcuts inside the app: `⌘K` opens the bilingual command palette, `⌘1`–`⌘9`
  jump between core panels, `⌥⌘A` toggles the native assistant inspector,
  `⇧⌘/` opens the shortcut sheet, `⌘P` prints the active window, `⌘S` saves the
  session, `⌘E` exports the current page's result, and dropping a
  CSV/TSV/Excel/Parquet/Feather file onto the window loads it directly.

## The disk image

    tools/build_dmg.sh                      # ~/Applications/Normet.app → dist/Normet-<version>.dmg
    tools/build_dmg.sh --app <path> --out <dmg>

The image holds the app and a link to /Applications, is staged on the boot volume
(hdiutil on an exFAT source copies file by file) and verified before it is
reported: `hdiutil verify`, then the app inside is mounted again, its signature
checked and its executable found. 2.5 GB of bundle become **1.3 GB**. Install by
dragging the app to /Applications; running it from the image works but macOS
re-verifies a 2.5 GB bundle on every launch from a read-only volume.

`dist/Normet-standalone.app` is a **link** to the built app, not a copy: on exFAT
a copy of the environment is 21 GB rather than 2.5 GB, because conda's package
cache is a hardlink farm and exFAT has no hardlinks. The image is the shippable
form; the link keeps the built app reachable from `dist/`.

## A standalone app

    tools/build_app.sh --embed-engine --dest ~/Applications/Normet.app

writes an app that needs nothing else: `Contents/Resources/engine/` carries a copy
of `src/`, the bridge and a whole Python environment (2.5 GB), and
`engine-manifest.json` tells the app it is self-contained. It starts that
interpreter, runs every `normet` job with it, and never looks at a checkout,
`NORMET_REPO` or a conda environment — the first launch on a machine verifies the
bundle (about two minutes for 2.5 GB), later ones connect in ~10 s. `dist/Normet.app`
stays the small app that refers to this checkout, for development.

Measured on this machine: `open -a ~/Applications/Normet.app` with no environment
variables connected to the bundled engine (`python=…/Resources/engine/python/bin/python3`),
and a `normet benchmark` job run from inside it wrote its CSV into its own job folder.

## Building

Development (a checkout with Python):

```bash
native-mac/tools/build_app.sh          # dist/Normet.app
native-mac/tools/test_app.sh           # the Swift tests
```

The app finds the checkout it was built in, so the bridge and `src/` resolve
without configuration; `NORMET_PYTHON` names another interpreter and
`NORMET_REPO` another checkout.

A self-contained `.app` (the engine inside it):

```bash
native-mac/tools/build_app.sh --embed-engine
open "dist/Normet.app"
```

`--embed-engine` copies `src/`, `native-mac/bridge/` and a Python environment
into `Normet.app/Contents/Resources/engine` and writes `engine-manifest.json`;
without it the app refers to the checkout.

A disk image, as the app is handed over (the self-contained app above goes in):

```bash
native-mac/tools/build_dmg.sh     # ~/Applications/Normet.app -> dist/Normet-<version>.dmg
```

stages the app and an `/Applications` link on the boot volume (hdiutil copies
file-by-file from exFAT and would drop the link), writes a compressed UDZO image
named after the app and its `CFBundleShortVersionString` (2.5 GB → 1.4 GB),
verifies the image, then mounts it and checks that the copy inside has a runnable
executable, reporting whether its signature verifies. The app is ad-hoc signed, so
a downloaded image still asks to be allowed once; a Developer ID and notarization
are a separate step.

## Tests

`tools/test_app.sh` runs in seconds and needs no engine: wire models, chart
lookup/reduction, command palette search, launch flags, file-drop filters, and
engine discovery. (It builds into an APFS `--scratch-path` under `$TMPDIR` so
exFAT AppleDouble sidecars never interfere with `codesign`.) The bridge's own
behaviour is covered by `tests/test_native_bridge.py` in the repository's
pytest suite.
