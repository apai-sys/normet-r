# AGENTS.md

Instructions for coding agents working in this repository.
They hold for every session and survive context compaction, so read them again before
acting on a terse prompt such as "continue".

## Where you are

- The repository is `/Users/user/normet-r` (remote `origin` = github.com/apai-sys/normet-r).
  The R package (`normet`) is at the root; the desktop GUI is under `gui/` (Python +
  PySide6). Work only here.
- Python for the GUI: `/Users/user/miniforge3/envs/normet/bin/python` (conda env
  `normet`). R is on `PATH` as `Rscript`. The GUI drives R through an RPC bridge
  (`gui/normet_r_gui/nm/_r.py`), so GUI tests spawn R child processes.
- The GUI is **vendored from the sibling repo** `normet-py` (`/Users/user/normet-py`):
  `gui/tools/vendor_py_gui.py <normet-py>` copies normet-py's GUI modules and GUI tests
  into `gui/normet_r_gui/` and `gui/tests/`, then applies the R-specific patches in
  `gui/tools/r_patches.py`. Run `vendor_py_gui.py <normet-py> --check` to see what would
  change (the sync gate: `0 of 121 file(s) would change` against `normet-py` `fbb21d7`,
  pinned in `gui/tools/normet_py_sha.txt`; `Sync check` fetches that commit by SHA, so
  it need not sit on a pushed branch). Do not hand-edit vendored files — change them in
  normet-py and re-vendor. The `Sync check` workflow enforces the pin and the gate.

## The two kinds of change

- **R-own** — the analyses themselves live in `gui/normet_r_gui/nm/` (`__init__.py`,
  `_r.py`): training, normalising, decomposing, SCM, trajectories, fetching. These run on
  the `normet` R package and are this repo's own work, not vendored.
- **Synced from normet-py** — the window (all of `gui/normet_r_gui/*.py` except `nm/`),
  the GUI tests, and the manual. These arrive via vendoring plus `r_patches.py` (what this
  window does differently because it runs R) and `manual_patches.py` (the manual's numbers
  are patched to this window's own run).

## The warm R bridge

- `gui/normet_r_gui/_rpc.py` keeps one warm R (`Rscript rpc.R --worker`) for the small
  calls (model predictions, importance, trends, checks). Training, normalising,
  decomposing, bootstraps, SCM and trajectory runs keep a process of their own
  (`_ISOLATED`): a crash cannot take the warm R down and a stop kills the run whole.
  `NORMET_RPC_MODE=isolated` restores one `Rscript` per call; `worker` forces the warm
  process. Tables cross as feather when R's `arrow` and Python's `pyarrow` both load
  (R is told through `NORMET_PYARROW`), CSV otherwise; models are cached in the warm R
  by path and mtime. `gui/tools/bench_rpc.py` measures cold/warm calls and both table
  transports.

## The analysis catalogue

- The native runner's CLI is generated: `gui/catalog/analyses.json` declares every
  command, option, default and choice, and `native-mac/bridge/_catalog_generated.py` is
  generated from it (the only parser `r_cli.py` builds). Change the catalogue, run
  `gui/tools/gen_catalog.py --write`, and use `--audit` to check the R functions, MCP
  tools and window methods the entries name; `--check` is in the gate. The catalogue
  accounts for every one of the package's MCP tools — each beside its command, or under
  `infrastructure` for the job/tool plumbing — and `--audit` fails on a tool it does not
  know, so a tool added upstream surfaces before it goes unwired. The bridge's
  `info.commands` comes from the same catalogue, minus the `unsupported` Chronos-era
  commands. `gui/tests/parser_golden.json` pins the parser as it stood before the
  catalogue took over. `Sync check` runs `--audit` with R's Imports installed.

## The package and CRAN

- The root R package is the CRAN-bound artefact. Its version lives in `DESCRIPTION`
  (0.3.1 — development after the 0.3.0 submission, which is with CRAN for pretest and
  review) and must match `CITATION.cff` and the top `NEWS.md` heading.
- Before a release, build and check the tarball, upload the same file to win-builder for
  R-devel (the form at win-builder.r-project.org), and confirm the `R-CMD-check` matrix
  is green on the commit:

  ```bash
  R CMD build .
  R CMD check --as-cran normet_0.3.1.tar.gz
  ```

  Expect 0 ERROR and 0 WARNING on both. The NOTEs are the ones explained in
  `cran-comments.md` (a new submission; the installed size, 5.3 Mb after the
  world-model and causal-physics code; on this Mac, future file timestamps and
  local HTML Tidy); read win-builder's log from the email it sends.
- `cran-comments.md` is the submission's comment file — keep it in step with the check
  results. It, `AGENTS.md` and the built tarballs are kept out of the package by
  `.Rbuildignore`.
- Submit the checked tarball rather than rebuilding:
  `Rscript -e 'devtools:::upload_cran(devtools::as.package("."), normalizePath("normet_0.3.1.tar.gz"))'`
  (`devtools::submit_cran()` prompts interactively and rebuilds). CRAN then mails a
  confirmation link to the maintainer; once confirmed, the package appears in
  `https://cran.r-project.org/incoming/` (`pending/`, then `pretest/`). Answer reviewer
  mail from the `DESCRIPTION` maintainer address.

## Verification gate

Run before saying a change is done, and report the actual output:

```bash
PY=/Users/user/miniforge3/envs/normet/bin/python
cd gui && $PY tools/vendor_py_gui.py ../../normet-py --check   # 0 of 121, at the pinned SHA
cd gui && $PY tools/gen_catalog.py --check                     # the generated parser is current
cd gui && OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 $PY -m pytest -q -p no:cacheprovider tests/
```

The GUI suite baseline is **346 passed / 1 skipped** (327 before the catalogue, the
ledger and the warm-RPC transport; the 19 new tests pin those three). The warm R and
feather transport cut the suite to ~8-11 minutes on this Mac.
The SCM test
`test_gui_scm_inference.py::test_the_fit_checks_run_on_the_example`, which used to hit a
QThread `numpy.linalg.inv` bus error on this Mac, now passes: the vendored pre-trend
slope's SE is closed-form (`nm/causal/prediagnostics.py`). A single R-RPC test can flake
on a transient socket/port error (`creation of server socket failed`); re-run just that
test to confirm it is transient before treating it as a regression.

## The figure walks and the manual

- `gui/tools/walk_gui.py` drives the real window and redraws every manual figure (EN to
  `gui/docs/manual/figures/`, ZH with `NORMET_UI_LANGUAGE=zh` to `figures_zh/`). Each walk
  takes ~35 min — run it in the background.
- **Known walk flake:** under heavy concurrent load (e.g. a DMG build) the multi-scale step
  can get a 0-byte result CSV from an R child (`EmptyDataError` in `_rpc._read_df`). Re-run
  the walk on a quiet machine; a replay of the same call succeeds.
- The walk also writes `gui/docs/manual/ledger.json` (and `ledger_zh.json`): the one
  record of the numbers the books quote. `manual_patches.py` fills the books' `@key@`
  numbers from it; don't hard-code a number in the patches — add a key and record it in
  the walk. After a walk, run `vendor_py_gui.py <normet-py>` (not `--check`) to re-fill
  the committed TeX with the new numbers, then rebuild; `--check` must be `0 of 121`
  before committing.
- Rebuild the books with `cd gui && bash docs/manual/build.sh en|zh`. The R numbers
  legitimately differ from normet-py's (the analyses run on R), and the ledger keeps the
  captions on this window's own run across a sync.

## CI

- `R-CMD-check`, `Build GUI` and `Sync check` run on every push/PR. `Sync check` holds
  the normet-py pin (`gui/tools/normet_py_sha.txt`), the vendor gate, the generated
  parser, the ledger tests and the native `swift test`. Keep it green.
- On ubuntu, R-CMD-check's *Test coverage* step uploads to Codecov, which can stall or
  fail with `Can't request an upload from Codecov.` after the R package's own tests pass
  (`FAIL 0 | PASS 1120`). The step is `continue-on-error` with a 20-minute timeout: leave
  the ubuntu job to finish; it no longer needs cancelling. For `Build GUI`, cancel it
  early — its ubuntu smoke test gates the whole matrix.

## Conventions

- Keep tooling out of the repository's record: commit messages carry no attribution
  trailer, branch names are plain, and prose names a coding tool only where the feature
  is about it (the MCP server, the GUI assistant's backends). The GitHub contributors
  list must stay free of tooling.
- One sync per normet-py main commit; record it in `gui/PORTING_PLAN.md` (what changed, the
  py sha, the walk/PDF/suite results).
- The result tabs and the status-bar step lights follow the workflow's order — the
  Decompose-page questions (Multi-scale, Trend, Events, Uncertainty) sit directly after
  Decompose, then the separate steps Rolling and PDP. That order is encoded in the vendored
  `_shell.py` (`_build_tabs`, `STEP_LIGHTS`) and `_session.py` (`_TAB_KEYS`); keep the
  manual's step-light sentences in step with it.
- Code and comments are in English; the manual is published in English and Chinese.
- Two generated sources: the CLI parser from `gui/catalog/analyses.json`
  (`gen_catalog.py --write`) and the manual's numbers from
  `gui/docs/manual/ledger.json` (written by `walk_gui.py`). Edit the sources, re-generate,
  and let the `--check`/ledger tests catch a stale output.
