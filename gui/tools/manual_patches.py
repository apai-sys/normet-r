"""normet-py's user manual, rewritten for this window: patches to its two books.

``PATCHES[file]`` holds ``(label, old, new)`` as ``r_patches.py`` does; ``old`` is either
text that must occur exactly once, or ``(start, end)``, a passage from ``start`` up to
(not including) ``end``, each occurring once. See ``vendor_py_gui.py``.

The window is normet-py's, screen for screen, so most of the book stands as it is. What
is patched is what differs because the window runs the R package: how it is installed;
its backends (LightGBM and H2O AutoML where normet-py has FLAML and LightGBM, and no
Chronos-2); the functions behind each step, by their R names; the command log and a
session script, which are R; scripting, which is R and ``nm_mcp_server()``; the defaults
and files; and the numbers quoted, which are this window's own run (``walk_gui.py``).
"""

PATCHES: dict[str, list[tuple[str, object, str]]] = {}

EN = "docs/manual/normet_manual.tex"
ZH = "docs/manual/normet_manual_zh.tex"


def patch(file: str, label: str, old: str, new: str) -> None:
    PATCHES.setdefault(file, []).append((label, old, new))


def fill(text: str) -> str:
    """``text`` with each ``@name@`` replaced by the number ``N[name]``."""
    import re

    return re.sub(r"@(\w+)@", lambda m: N[m.group(1)], text)


def passage(file: str, label: str, start: str, end: str, new: str) -> None:
    """The text from ``start`` up to ``end`` replaced by ``new`` (which begins with
    ``start`` again where it is kept)."""
    PATCHES.setdefault(file, []).append((label, (start, end), new))


#: The numbers the text quotes, from this window's run for the figures
#: (``walk_gui.py``: MY1, LightGBM with 10 search trials, 300 draws; the ULEZ panel).
N = {
    "test_n": "1,449",
    "train_n": "4,344",
    "test_r2": "0.879",
    "test_rmse": "8.60",
    "train_r2": "0.986",
    "norm_diff": "$-0.03$",
    "obs": "60.3 & 65.2 & 51.7 & 34.5 & 30.7 & 35.1 & 31.6 & 36.6",
    "norm": "59.0 & 66.4 & 54.8 & 31.9 & 31.1 & 33.3 & 32.0 & 36.6",
    "feb_apr_norm": "34.5~\\ugm{}",
    "feb_apr_pct": "52\\,\\%",
    "feb_apr_obs": "30.7~\\ugm{}",
    "mar_cleaner": "3.1",
    "emi_base": "43.1",
    "emi_trend": "6.89",
    "emi_season": "7.62",
    "emi_diurnal": "8.11",
    "emi_weekly": "4.37",
    "met_total": "16.81",
    "met_wind": "9.41",
    "met_thermo": "4.82",
    "met_mixing": "5.96",
    "met_sky": "5.02",
    "ms_fast": "2.4",
    "scm_att": "-18.15",
    # the uncertainty run of the figure's settings (three members, 50 shared draws,
    # lightgbm): median shares in whole percents, and the total's median variance.
    # walk_gui.py prints them; they are this window's R run, not normet-py's.
    "unc_w": "93",
    "unc_i": "6",
    "unc_m": "1",
    "unc_total": "144.6",
}


# == the English book ========================================================================

# -- what this book is ---------------------------------------------------------------------
patch(EN, "header", r"""% Figures: docs/manual/make_figures.py   (screenshots of the real window)""",
      r"""% Figures: gui/tools/walk_gui.py   (screenshots of the R window)
% This is normet-py's book, rewritten for the window of the normet R package by
% gui/tools/vendor_py_gui.py and the patches in gui/tools/manual_patches.py.""")
patch(EN, "running head", r"""\fancyhead[L]{\small\textsc{normet User Manual}}""",
      r"""\fancyhead[L]{\small\textsc{normet User Manual} (R)}""")
patch(EN, "title", r"""{\large\bfseries User Manual\par}""",
      r"""{\large\bfseries User Manual\par}
\vspace{0.2cm}
{\large the window of the normet R package\par}""")
patch(EN, "title blurb", r"""{\large A desktop application and Python library for removing the weather\\
from air-quality records and asking what an intervention changed.\par}""",
      r"""{\large An R package, and a desktop window on it, for removing the weather\\
from air-quality records and asking what an intervention changed.\par}""")
patch(EN, "what is normet", r"""\nm{} is a desktop application and Python library for the analysis of environmental
time series,""", r"""\nm{} is an R package, with a desktop window, for the analysis of environmental
time series,""")
patch(EN, "calls into R", r"""Everything the window does is a call into the \nm{} Python package, which can be
scripted, run from the command line, or driven by an AI assistant over the Model
Context Protocol (Chapter~\ref{ch:script}). The window writes down each call it makes,
so an analysis done by clicking can be saved as a script that repeats it
(Section~\ref{sec:commandlog}).""", r"""Everything the window does is a call into the \nm{} R package, run by \code{Rscript}
in an R process of its own; the same functions are scripted in R, or driven by an AI
assistant over the Model Context Protocol (Chapter~\ref{ch:script}). The window writes
down each call it makes, so an analysis done by clicking can be saved as an R script that
repeats it (Section~\ref{sec:commandlog}). The window is normet-py's, the same screen for
screen; what it runs is R.""")
patch(EN, "features: training", r"""  \item AutoML training with FLAML (an estimator search over a fixed number of trials) or a
        tuned LightGBM, with the held-out fit reported as $R^2$, RMSE and nine
        further statistics.""", r"""  \item Training with LightGBM (a random hyperparameter search) or H2O AutoML (an
        algorithm search over a set number of models), with the held-out fit reported
        as $R^2$, RMSE and nine further statistics.""")
patch(EN, "features: no Chronos", r"""  \item Zero-shot de-weathering with the Chronos time-series foundation model, on
        the same result schema --- no training needed. In-context normalisation
        (ICN) turns the model's own forecast error into a paired de-weathering
        estimate, with an optional surprise gate and a draw bank that stores the raw
        draws for re-aggregation without the GPU.
""", "")
patch(EN, "figures made by", r"""The figures are screenshots of the real window, made by
\code{docs/manual/make\_figures.py} on the record""", r"""The figures are screenshots of the real window, made by
\code{gui/tools/walk\_gui.py} on the record""")
patch(EN, "a run of your own", r"""A run of your own reproduces these numbers: the search is bounded by trials rather than
wall-clock time, and the split and the Monte-Carlo draws are seeded.""", r"""A run of your own should match them closely: both searches are bounded by a
count and every draw is seeded, though LightGBM's threads may move a last digit.""")

# -- installation: R and the package, then the window --------------------------------------
passage(EN, "installation", r"""% ============================ 2. INSTALLATION ===============================""",
        r"""% ============================ 3. METHODOLOGY =================================""", r"""% ============================ 2. INSTALLATION ===============================
\chapter{Installation}\label{ch:install}

The window runs the \nm{} R package, so R and the package come first; then the window,
as an application or from the repository.

\section{R and the normet package}
\nm{} needs R~4.1 or newer. In R:
\begin{lstlisting}[language=R]
install.packages(c("remotes", "lightgbm"))
remotes::install_github("apai-sys/normet-r")
install.packages("h2o")      # optional: the H2O AutoML backend (needs Java)
\end{lstlisting}
LightGBM is the default backend. H2O AutoML is optional and needs a Java runtime; the
window starts its cluster when an H2O step runs and shuts it down when the window closes.
The window finds \code{Rscript} on the \code{PATH} or where R installs it;
\tab{R $\rightarrow$ Locate Rscript\ldots} points it at another, and
\tab{R $\rightarrow$ Check R environment} asks again which R, which \nm{} and which
backends there are. The status bar shows R's version, its tooltip \nm{}'s and the
backends that load; a notice says what to install when something is missing.

\section{macOS}
Open \code{Normet-1.0.0-macos-arm64.dmg} and drag \code{Normet.app} onto the
\code{Applications} folder. The application carries its own Python and Qt, not R: it runs
the R installed on the machine. The first launch takes longer than the rest while it
builds a font cache, which later launches reuse (it is kept in
\code{\textasciitilde/.normet/matplotlib}); a splash screen shows meanwhile.

\note{The application is not signed with an Apple Developer ID. The first time, open it
by right-clicking \code{Normet.app} and choosing \emph{Open}, then confirming in the
dialog; this is needed only once. Alternatively run
\code{xattr -dr com.apple.quarantine /Applications/Normet.app} in Terminal.}

\section{Windows and Linux}
On Windows run \code{normet-setup-1.0.0.exe}, an Inno~Setup wizard that adds Start-menu
and optional desktop shortcuts. The installer is unsigned, so SmartScreen shows
\emph{Windows protected your PC} on first run: choose \emph{More info} $\rightarrow$
\emph{Run anyway}. On Linux download \code{Normet-1.0.0-x86\_64.AppImage}, mark it
executable (\code{chmod +x}) and run it. On a minimal distribution Qt may need
\code{libegl1 libgl1 libxkbcommon0 libdbus-1-3 libxcb-cursor0}.

The installers are built by the repository's \code{build-gui.yml} workflow (one per
operating system; PyInstaller cannot cross-compile) and are attached to its runs under
\emph{Actions $\rightarrow$ Artifacts}. \code{gui/packaging/README.md} explains how to
build one locally.

\section{From the repository}
The window is a Python package in the repository's \code{gui} folder. It needs
Python~3.10 or newer:
\begin{lstlisting}[language=bash]
python -m venv .venv && source .venv/bin/activate
pip install "git+https://github.com/apai-sys/normet-r#subdirectory=gui"
normet-r-gui                         # or: normet-r-gui mydata.csv
\end{lstlisting}
Its extra \code{geo} adds Shapely and pyshp, for source regions read from GeoJSON or
Shapefile files in the Transport Studio.

""")

# -- methodology: R's functions -------------------------------------------------------------
patch(EN, "prepare", r"""Before a model is trained the table goes through \code{prepare\_data}, in this order:""",
      r"""Before a model is trained the table goes through \code{nm\_prepare\_data}, in this order:""")
passage(EN, "training", r"""\section{Training the model}\label{sec:train}""", r"""\subsection{Model statistics}\label{sec:modstats}""",
        r"""\section{Training the model}\label{sec:train}
\nm{} trains gradient-boosted trees (by default) that map the predictors to the target.
Two backends are offered:
\begin{description}\nosep
  \item[LightGBM] (the default) LightGBM with a random hyperparameter search of a set
        number of \emph{trials}, each scored by cross-validation (50 trials in the
        library, 20 in the window).
  \item[H2O AutoML] An AutoML search over the algorithms ticked (GBM alone by default;
        DRF, GLM, deep learning, XGBoost and stacked ensembles can be added) for a set
        number of \emph{models} (\code{max\_models}, 5 in the window), on a local H2O
        cluster. A 600~s wall-clock cap is a safety valve for a very slow record.
\end{description}
LightGBM's search is seeded, and both searches are bounded by a count rather than by
time, so the same script on the same data finds the same models; only a record slow
enough to hit H2O's safety cap can stop somewhere else.

""")
patch(EN, "modstats", r"""\code{modStats} predicts the training rows,""", r"""\code{nm\_modStats} predicts the training rows,""")
patch(EN, "normalise_auto", r"""noisier. \code{normalise\_auto} chooses $N$ for you:""", r"""noisier. \code{nm\_normalise\_auto} chooses $N$ for you:""")
patch(EN, "fast track R names", r"""\paragraph{Deterministic fast track (default).} By default (\code{method="auto"}),
\code{normalise} and \code{do\_all} take a deterministic stratified quadrature path
when no Monte-Carlo-only option (\code{return\_mc\_se}, \code{control\_variates},
\code{block\_hours}, \code{stratify\_by}, etc.) is requested. It partitions the pool
along a sensitivity-ordered score using a fixed tail-weighted density (35/91/34 split at
the default \code{n\_strata=160}), evaluates every row at each stratum's mass midpoint
with a zero-cost first-order mean correction, and removes all Monte-Carlo variance while
matching the exact pool mean across strata counts. Setting
\code{return\_discretisation\_band=True} attaches \code{discretisation\_band}, a
stratification-sensitivity diagnostic (not a formal error bound) that roughly halves from
40 to 160 strata. Pass \code{method="mc"} to run the classic stochastic path, or
\code{do\_all(target=[...])} with the world-model backend for joint multi-species
normalisation.""", r"""\paragraph{Deterministic fast track (default).} By default (\code{method = "auto"}),
\code{nm\_normalise} and \code{nm\_do\_all} take a deterministic stratified quadrature path
when no Monte-Carlo-only option (\code{return\_mc\_se}, \code{control\_variates},
\code{block\_hours}, \code{stratify\_by}, etc.) is requested. It partitions the pool
along a sensitivity-ordered score using a fixed tail-weighted density (35/91/34 split at
the default \code{n\_strata = 160}), evaluates every row at each stratum's mass midpoint
with a zero-cost first-order mean correction, and removes all Monte-Carlo variance while
matching the exact pool mean across strata counts. Setting
\code{return\_discretisation\_band = TRUE} attaches \code{discretisation\_band}, a
stratification-sensitivity diagnostic (not a formal error bound) that roughly halves from
40 to 160 strata. Pass \code{method = "mc"} to run the classic stochastic path, or
\code{nm\_fit\_world\_model()} with \code{nm\_wm\_normalise()} for joint multi-species
normalisation.""")
patch(EN, "conditional pool", r"""meteorology. \code{conditional\_on} restricts the pool to rows meeting a condition --- a value, a list
of values, or a function of the column, as \code{\{"ws": lambda v: v < 2\}} draws from
calm hours only. \code{resample\_pools} draws some variables from a pool of
their own: \code{\{"transport": clean\_hours[traj\_cols]\}} draws""", r"""meteorology. \code{conditional\_on} (of \code{nm\_normalise\_ext}) restricts the pool to rows
meeting a condition --- a value, a vector of values, or a function of the column, as
\code{list(ws = function(v) v < 2)} draws from calm hours only. \code{resample\_pools}
draws some variables from a pool of their own: \code{list(transport = clean\_hours[traj\_cols])}
draws""")
patch(EN, "seed", r"""\paragraph{Reproducibility.} The draws are seeded (\code{seed=7654321} by default), so the""",
      r"""\paragraph{Reproducibility.} The draws are seeded (\code{seed = 7654321} by default), so the""")
patch(EN, "groups", r"""\paragraph{Groups.} \code{groups=\{"local": met\_cols, "transport": traj\_cols\}} gives one""",
      r"""\paragraph{Groups.} \code{groups = list(local = met\_cols, transport = traj\_cols)} gives one""")
patch(EN, "rolling", r"""\code{rolling} normalises the record window by window:""", r"""\code{nm\_rolling} normalises the record window by window:""")
passage(EN, "no Chronos", r"""\section{Zero-shot de-weathering with Chronos}\label{sec:chronos}""",
        r"""\section{Synthetic control}\label{sec:scmtheory}""", "")
patch(EN, "mlscm", r"""  \item[\code{mlscm}] ML-augmented SCM (\emph{experimental}): an AutoML model maps donor""",
      r"""  \item[\code{mlscm}] ML-augmented SCM (\emph{experimental}): a LightGBM or H2O model maps donor""")
patch(EN, "bayesian", r"""  \item[\code{bayesian}] Bayesian simplex SCM (PyMC): a Dirichlet prior on the weights,
        giving posterior credible bands directly.""", r"""  \item[\code{bayesian}] Bayesian simplex SCM: a flat Dirichlet prior on the weights,
        sampled by Markov chain Monte Carlo, giving posterior credible bands directly.""")
patch(EN, "diagnostics", r"""\code{scm\_diagnostics} reports the pre-cutoff fit""", r"""\code{nm\_scm\_diagnostics} reports the pre-cutoff fit""")
patch(EN, "noise fits", r"""fitted with $R^2 = -0.05$ from 5 donors, 0.69 from 20 and 0.997 from 53; classic SCM, with
40 random-walk donors over 12 months, fits a shuffled series with 0.60. So the SCM Studio""",
      r"""fitted with $R^2 = 0.06$ from 5 donors, 0.81 from 20 and 0.999 from 53. So the SCM Studio""")
patch(EN, "conformal", r"""  \item[Conformal interval] \code{conformal\_effect\_interval} gives a Student-$t$
        interval with Newey--West HAC standard errors (supporting
        \code{bandwidth="andrews"} for strongly autocorrelated hourly series), while
        \code{conformal\_inference} runs Chernozhukov, W\"uthrich and Zhu (2021)
        full-horizon refitting and returns a contiguous accepted interval
        (\code{ci\_connected}); \code{rmspe\_ratio\_test} gives Abadie's post/pre
        RMSPE-ratio test, and \code{transport\_adjusted\_scm} excludes missing donor
        exposure timestamps rather than zero-filling gaps.""",
      r"""  \item[Conformal interval] \code{nm\_conformal\_effect\_interval} gives a Student-$t$
        interval with Newey--West HAC standard errors (with \code{bandwidth = "andrews"}
        available on HAC estimators for strongly autocorrelated hourly series), while
        \code{nm\_conformal\_inference} runs Chernozhukov, W\"uthrich and Zhu (2021)
        full-horizon refitting and returns a contiguous accepted interval
        (\code{ci\_connected}); \code{nm\_rmspe\_ratio\_test} gives Abadie's post/pre
        RMSPE-ratio test, and \code{nm\_transport\_adjusted\_scm} excludes missing donor
        exposure timestamps rather than zero-filling gaps.""")

# -- getting started: the package's data sets -------------------------------------------------
patch(EN, "my1", r"""2020, the UK's COVID-19 lockdown in it (\code{load\_my1()} below).""",
      r"""2020, the UK's COVID-19 lockdown in it (\code{my1} below).""")
patch(EN, "my1_pm25", r"""        \PMtwo{} at the same site, its own wind and temperature with ERA5's other fields
        (\code{load\_my1\_pm25()}).""", r"""        \PMtwo{} at the same site, its own wind and temperature with ERA5's other fields
        (\code{my1\_pm25}).""")
passage(EN, "data sets", r"""The real records of the \nm{} model-description paper ship with the package; in a script""",
        r"""Sources: UK AURN (Defra, Open Government Licence v3.0)""", r"""The real records of the \nm{} model-description paper ship with the package, as its data
sets (in a script, \code{my1} once \code{library(normet)} is loaded):
\begin{center}\small
\begin{tabular}{@{}lp{7.0cm}p{3.2cm}@{}}
\toprule
Data set & Contents & Used for \\
\midrule
\code{my1}      & Hourly \NOtwo{} + ERA5 met, London Marylebone Road, Jan--Aug 2020 & de-weathering \\
\code{scm}      & Monthly de-weathered \NOtwo{}, 104 UK sites, 2016--2021 & synthetic control (ULEZ) \\
\code{my1\_pm25} & Hourly \PMtwo{} + met at MY1, Jan--Aug 2020 & transport-aware case \\
\code{traj\_my1} & 6-hourly HYSPLIT trajectory features arriving at MY1 & transport-aware case \\
\code{extdata/traj} & Two days of raw HYSPLIT \code{tdump} files (\code{system.file("extdata", "traj", package = "normet")}) & Transport Studio \\
\bottomrule
\end{tabular}
\end{center}
""")

# -- the interface: R's functions, R's backends, Cancel ends R --------------------------------
patch(EN, "model page", r"""  \item[Model] Backend, split, training fraction, search trials,
        estimators, seed; for Chronos the device and fine-tuning instead
        (Chapter~\ref{ch:train}).""", r"""  \item[Model] Backend, split, training fraction, search trials (or, for H2O, the model
        count and the algorithms), seed (Chapter~\ref{ch:train}).""")
patch(EN, "run buttons", r"""Train model / Load Chronos & a table, one predictor ticked & \code{build\_model} \\
Fine-tune Chronos   & the Base checkpoint to adapt (default a Chronos-2 one) & \code{finetune} \\
Run normalisation     & a model, one variable to resample & \code{normalise}, \code{dml\_normalise}, \code{normalise\_ox\_invariant} or \code{normalise\_regime\_conditioned} (the engine) \\
Run decomposition     & a model                  & \code{decompose}; \code{icn\_decompose} with the ICN engine \\
Run rolling normalisation & an AutoML model      & \code{rolling} \\
Multi-scale decomposition & an AutoML model, a normalisation & \code{rolling} $\times 3$ \\
Trend analysis      & an AutoML model (a decomposition, where it tests one) & \code{trend} (1 segment), \code{detect\_trend\_breaks} (more) \\
Find events         & a model (a decomposition, where it scores a part) & \code{anomaly\_scores}, \code{detect\_events} \\
Compute PDP           & an AutoML model, one variable ticked & \code{pdp} \\""",
      r"""Train model           & a table, one predictor ticked & \code{nm\_build\_model} \\
Run normalisation     & a model, one variable to resample & \code{nm\_normalise}, \code{nm\_dml\_normalise}, \code{nm\_normalise\_ox\_invariant} or \code{nm\_normalise\_regime\_conditioned} (the engine) \\
Run decomposition     & a model                  & \code{nm\_decompose} \\
Run rolling normalisation & a model              & \code{nm\_rolling} \\
Multi-scale decomposition & a model, a normalisation & \code{nm\_rolling} $\times 3$ \\
Trend analysis      & a model (a decomposition, where it tests one) & \code{nm\_trend} (1 segment), \code{nm\_trend\_breaks} (more) \\
Find events         & a model (a decomposition, where it scores a part) & \code{nm\_anomaly\_scores}, \code{nm\_detect\_events} \\
Compute PDP           & a model, one variable ticked & \code{nm\_pdp} \\""")
patch(EN, "events section names",
      r"""events, the days the instruments misbehaved (\code{anomaly\_scores},
\code{detect\_events}).""",
      r"""events, the days the instruments misbehaved (\code{nm\_anomaly\_scores},
\code{nm\_detect\_events}).""")
patch(EN, "events caption",
      r"""\screenshot{ui_events.png}{The \tab{Events} tab on MY1's emission part
(Section~\ref{sec:emission}): the iqr score of every timestamp, the $k=2$
threshold as a line --- the box's default $k=3$ flags no window on this
de-weathered series, so 2 is the first value that does --- and the 7 flagged
windows shaded, the table of them ranked by the maximum score above the figure,
the largest scoring 2.17. The shading is simply where the curve crosses the
line; at a low threshold the ordinary-weather tails are what get flagged, and
the top of the table is the 2020-02-19 15:00--17:00 stretch, three hours.}{fig:events}""",
      r"""\screenshot{ui_events.png}{The \tab{Events} tab on MY1's emission part
(Section~\ref{sec:emission}): the iqr score of every timestamp, the $k=2$
threshold as a line --- the box's default $k=3$ flags no window on this
de-weathered series, so 2 is the first value that does --- and the 3 flagged
windows shaded, the table of them ranked by the maximum score above the figure,
the largest scoring 2.25. The shading is simply where the curve crosses the
line; at a low threshold the ordinary-weather tails are what get flagged, and
the top of the table is the 2020-03-04 14:00--17:00 stretch.}{fig:events}""")
patch(EN, "trend reference",
      r"""        whether the series the decomposition just drew is rising, falling or flat, and
        the \tab{Uncertainty} tab where the band's spread comes from (Section~\ref{sec:uncertainty}).""",
      r"""        whether the series the decomposition just drew is rising, falling or flat
        (Section~\ref{sec:trend}), and the \tab{Uncertainty} tab where the band's
        spread comes from (Section~\ref{sec:uncertainty}).""")
patch(EN, "trend breaks name",
      r"""\emph{segmented fit} instead --- \code{detect\_trend\_breaks} on the chosen""",
      r"""\emph{segmented fit} instead --- \code{nm\_trend\_breaks} on the chosen""")
patch(EN, "trend script names",
      r"""(\code{trend\_breaks\_call} in the script, not \code{trend\_call})""",
      r"""(\code{nm\_trend\_breaks} in the script, not \code{nm\_trend})""")
patch(EN, "trend breaks caption",
      r"""\screenshot{ui_trend_breaks.png}{The segmented fit (Segments 2) on MY1's separated
long-term trend: the search found the break at 2020-03-18 20:00 --- the 2020-03-23
lockdown's lead-in --- the single-slope SSE down 91.2\,\% with the block-bootstrap
p of the search 0.001, the one to quote. Segment 1 runs +0.0792 per day
(95\,\% [0.0747, 0.0836]); segment 2 flattens to $+0.0028$ per day
(95\,\% [0.0015, 0.0041]) --- from 28.9 to 1.0 a year. The piecewise Theil--Sen
lines and the marked break are in the figure; the per-segment table and the
verdict above it are the Trend tab's.}{fig:trend_breaks}""",
      r"""\screenshot{ui_trend_breaks.png}{The segmented fit (Segments 2) on MY1's separated
long-term trend: the search found the break at 2020-03-18 12:00 --- the 2020-03-23
lockdown's lead-in --- the single-slope SSE down 85.3\,\% with the
block-bootstrap p of the search 0.001, the one to quote. Segment 1 runs +0.1149 per
day (95\,\% [0.1080, 0.1218]); segment 2 eases to +0.0136 per day
(95\,\% [0.0124, 0.0147]). The piecewise Theil--Sen lines and the marked
break are in the figure; the per-segment table and the verdict above it are the
Trend tab's.}{fig:trend_breaks}""")
patch(EN, "task clock", r"""Where the task says how far it has come
--- the rolling windows, the decomposition's steps, LightGBM's trials, the receptor times
HYSPLIT runs, FLAML's trials --- the progress bar fills with it,""", r"""Where the task says how far it has come
--- R reports the Monte-Carlo batches, the rolling windows, the decomposition's steps,
LightGBM's trials and the receptor times HYSPLIT runs; for H2O the window estimates from
its model count --- the progress bar fills with it,""")
patch(EN, "cancel", r"""Cancel \emph{abandons} the task: the window is
free at once, but the computation cannot be interrupted, so it finishes in the background
and its result is discarded.""", r"""Cancel stops the task: the R process doing it is
ended, with whatever it started (a HYSPLIT run, say), and the window is free at once.""")
patch(EN, "R menu", r"""Help     & User Manual                          & F1 \\""",
      r"""R        & Locate Rscript\ldots, Check R environment, Save Figure as R Script\ldots & \\
Help     & User Manual                          & F1 \\""")
patch(EN, "log dock", r"""stay open beside the main window: what each step did, how many rows, FLAML's chosen
estimator and its hyperparameters, how many windows a rolling run made.""",
      r"""stay open beside the main window: each call into R (\code{R> nm\_normalise(\ldots)}) and
R's own lines --- what each step did, how many rows, LightGBM's search trials, how many
windows a rolling run made.""")
patch(EN, "failed task", r"""When a task fails, its full traceback is written to the
Log and its last line shown in a dialog.""", r"""When a task fails, R's error is written to the
Log, with the traceback, and shown in a dialog.""")

# -- training --------------------------------------------------------------------------------
passage(EN, "settings", r"""\section{Settings}
\begin{description}\nosep
  \item[Backend] \code{flaml}""", r"""\section{Reading the Model tab}""", r"""\section{Settings}
\begin{description}\nosep
  \item[Backend] \code{lightgbm} (the default) or \code{h2o}. H2O needs Java and the
        \code{h2o} R package; \tab{R $\rightarrow$ Check R environment} says whether it
        loads.
  \item[Split method, Training fraction] Section~\ref{sec:split}; 0.75 by default.
  \item[Search trials, Search models] LightGBM's random-search trials, 20 by default.
        For H2O the row becomes \emph{Search models}, 5 by default (each model trained
        to convergence; a 600~s cap is a safety valve). Each backend's value is kept
        when you switch.
  \item[Algorithms] (H2O only) GBM alone by default; add more to widen the search.
  \item[Seed] 7654321 by default: the split and the search are seeded with it.
\end{description}

""")
patch(EN, "train runs", r"""\emph{Train model} runs \code{build\_model} --- preparation, the split and the search ---""",
      r"""\emph{Train model} runs \code{nm\_build\_model} --- preparation, the split and the search ---""")
patch(EN, "model table", r"""is \code{modStats} for the training rows, the testing rows and all rows""",
      r"""is \code{nm\_modStats} for the training rows, the testing rows and all rows""")
patch(EN, "importance", r"""importance (split counts for LightGBM).""", r"""importance (each predictor's share of LightGBM's gain).""")
patch(EN, "model caption", r"""\screenshot{ui_model.png}{MY1 trained with FLAML (LightGBM, 30 search trials, random
split): on the 1,448 held-out hours $R^2 = 0.900$ and RMSE $= 8.00$~\ugm{}, against
$1.000$ on the 4,345 training hours. Wind speed and direction, relative humidity and the
boundary-layer height carry the most splits.}{fig:model}""", fill(r"""\screenshot{ui_model.png}{MY1 trained with LightGBM (10 search trials, random split):
on the @test_n@ held-out hours $R^2 = @test_r2@$ and RMSE $= @test_rmse@$~\ugm{}, against
$@train_r2@$ on the @train_n@ training hours. The calendar --- the day of the year, the trend
and the hour --- and the wind direction carry the most gain.}{fig:model}"""))
patch(EN, "a poor fit", r"""moderate or poor model, try more predictors, more search trials or more estimators.""",
      r"""moderate or poor model, try more predictors, more search trials, or H2O.""")
passage(EN, "no Chronos settings", r"""\section{Chronos}\label{sec:chronosui}""",
        r"""% ============================ 7. NORMALISATION ================================""", "")

# -- normalising, decomposing, rolling ---------------------------------------------------------
patch(EN, "samples", r"""  \item[Method \& strata] \code{auto} (default) selects the deterministic stratified
        fast track (\code{n\_strata=160} by default, or \code{exact} for compatible
        world-model fits); choose \code{mc} to run Monte-Carlo sampling.
  \item[Samples] Monte-Carlo draws, 300 by default when \code{method="mc"} (8 on Chronos;
        Section~\ref{sec:normalise} on how many are enough). Under Chronos's
        \code{icn} method the count is the counterfactual weather trajectories per
        anchor.""", r"""  \item[Method \& strata] \code{auto} (default) selects the deterministic stratified
        fast track (\code{n\_strata = 160} by default, or \code{exact} for compatible
        world-model fits); choose \code{mc} to run Monte-Carlo sampling.
  \item[Samples] Monte-Carlo draws, 300 by default when \code{method = "mc"}
        (Section~\ref{sec:normalise} on how many are enough).""")
patch(EN, "cycle profiles", r"""above is shown at. In a script: \code{nm.cycle\_profiles(result, ["observed",
"normalised"])}.""", r"""above is shown at. In R: \code{nm\_cycle\_profiles(result, c("observed",
"normalised"))}.""")
patch(EN, "normalise numbers", r"""and the mean of normalised $-$ observed over the record: here $+0.02$~\ugm{}, since over""",
      fill(r"""and the mean of normalised $-$ observed over the record: here @norm_diff@~\ugm{}, since over"""))
patch(EN, "monthly means", r"""observed   & 60.3 & 65.2 & 51.7 & 34.5 & 30.7 & 35.1 & 31.6 & 36.6 \\
normalised & 59.3 & 66.1 & 54.4 & 33.9 & 32.1 & 32.6 & 32.3 & 35.1 \\""",
      fill(r"""observed   & @obs@ \\
normalised & @norm@ \\"""))
patch(EN, "spring drop", r"""From February to April the normalised series falls by 32.2~\ugm{} (49\,\%), against
30.7~\ugm{} observed: almost none of the spring drop was the weather. In March the weather
was cleaner than usual (observed 2.7 below normalised), in June and August dirtier.""",
      fill(r"""From February to April the normalised series falls by @feb_apr_norm@ (@feb_apr_pct@), against
@feb_apr_obs@ observed: almost none of the spring drop was the weather. In March the weather
was cleaner than usual (observed @mar_cleaner@ below normalised), in June and August dirtier."""))
patch(EN, "no Chronos rows", r"""\note{On Chronos with the \code{deweather} method the first \code{context\_length} rows
are seeded with the observed values; they are shaded grey on the figure, the line under it
says how many there are, and the mean is taken over the rest. With \code{icn} nothing is
seeded: the bidirectional passes cover the record, and only hours no anchor sees are left
blank.}

""", "")
patch(EN, "emission caption", r"""normalisation; baseline 43.06~\ugm{}). The lockdown appears as a step in both the trend
($\sigma = 9.1$) and the seasonal component ($\sigma = 5.6$): a one-off event is not a
season, and the record is too short to tell them apart. The trend is the largest component;
the diurnal cycle (right) comes next ($\sigma = 8.81$):""", fill(r"""normalisation; baseline @emi_base@~\ugm{}). The lockdown appears as a step in both the trend
($\sigma = @emi_trend@$) and the seasonal component ($\sigma = @emi_season@$): a one-off event is not a
season, and the record is too short to tell them apart. The diurnal cycle (right) is the
largest ($\sigma = @emi_diurnal@$):"""))
patch(EN, "weekly", r"""($\sigma = 3.57$) dips at the weekend.}{fig:emission}""",
      fill(r"""($\sigma = @emi_weekly@$) dips at the weekend.}{fig:emission}"""))
patch(EN, "met caption", r"""$\sigma = 16.72$~\ugm{}) split among four groups by exact Shapley values (16 coalitions):
wind (\code{ws}, \code{wd}; $\sigma = 9.73$), thermodynamics (\code{temp}, \code{RH};
4.98), mixing (\code{blh}, \code{atmos\_pres}; 5.10) and sky (\code{tcc}, \code{tp},
\code{ssrd}; 4.12).}{fig:metdecomp}""", fill(r"""$\sigma = @met_total@$~\ugm{}) split among four groups by exact Shapley values (16 coalitions):
wind (\code{ws}, \code{wd}; $\sigma = @met_wind@$), thermodynamics (\code{temp}, \code{RH};
@met_thermo@), mixing (\code{blh}, \code{atmos\_pres}; @met_mixing@) and sky (\code{tcc}, \code{tp},
\code{ssrd}; @met_sky@).}{fig:metdecomp}"""))
patch(EN, "multiscale caption", r"""synoptic band carries the most ($D_\text{fast}$, $\sigma \approx 2.9$), then the intra-seasonal""",
      fill(r"""synoptic band carries the most ($D_\text{fast}$, $\sigma \approx @ms_fast@$), then the intra-seasonal"""))

# -- the SCM Studio --------------------------------------------------------------------------
patch(EN, "ULEZ in R", r"""\begin{lstlisting}[language=Python]
import normet as nm
scm_df = nm.datasets.load_scm()
df = scm_df.query("'2017-01-01' <= date < '2020-03-01'")
df = df[df["type"].str.contains("Traffic")]
counts = df.dropna(subset=["NO2_dw"]).groupby("code").size()
donors = [c for c in counts[counts == df["date"].nunique()].index if c != "MY1"]
df = df[df["code"].isin(donors + ["MY1"])]
df.to_csv("ulez_panel.csv", index=False)
\end{lstlisting}""", r"""\begin{lstlisting}[language=R]
library(normet)
df <- subset(scm, date >= as.Date("2017-01-01") & date < as.Date("2020-03-01"))
df <- df[grepl("Traffic", df$type), ]
counts <- table(df$code[!is.na(df$NO2_dw)])
donors <- setdiff(names(counts)[counts == length(unique(df$date))], "MY1")
df <- df[df$code %in% c(donors, "MY1"), ]
write.csv(df, "ulez_panel.csv", row.names = FALSE)
\end{lstlisting}""")
patch(EN, "similarity", r"""  \item[Rank donors by similarity] (needs the \code{foundation} extra) Embeds every
        unit's pre-cutoff record with Chronos and ranks the others by the cosine
        similarity of their dynamics to the treated unit's, on the \tab{Similarity} tab;
        \emph{Tick the top N} and \emph{Apply} make those the pool.
""", "")
patch(EN, "ML backend", r"""\emph{Backend} chooses the estimator (Section~\ref{sec:scmtheory}); \emph{ML backend} and
\emph{Search trials} apply to \code{mlscm}, \emph{Draws} (1000) to \code{bayesian}.""", r"""\emph{Backend} chooses the estimator (Section~\ref{sec:scmtheory}); \emph{ML backend}
(\code{lightgbm} or \code{h2o}) and \emph{Search trials} (5; for H2O \emph{Search
models}, 3) apply to \code{mlscm}, \emph{Draws} (1000) to \code{bayesian}.""")
patch(EN, "fit caption", r"""\screenshot{ui_scm_fit.png}{The augmented SCM (\code{scm}) fit for MY1: ATT $=
-18.14$~\ugm{}""", fill(r"""\screenshot{ui_scm_fit.png}{The augmented SCM (\code{scm}) fit for MY1: ATT $=
@scm_att@$~\ugm{}"""))
patch(EN, "top donor", r"""anything. Its top donor carries 99.5\,\% of the weight ($\text{HHI} = 0.99$), but those""",
      r"""anything. Its top donor carries all of the weight ($\text{HHI} = 1.00$), but those""")
patch(EN, "scm row", r"""\code{scm}    & 0.999  & 1.000   & 0.16  & $-18.14$ \\""",
      fill(r"""\code{scm}    & 0.999  & 1.000   & 0.16  & $@scm_att@$ \\"""))
patch(EN, "bands caption", r"""out one donor each time. The mean post-cutoff effect is $-18.14$~\ugm{}, and the band""",
      fill(r"""out one donor each time. The mean post-cutoff effect is $@scm_att@$~\ugm{}, and the band"""))
patch(EN, "scm placebo ratio",
      r"""the treated post/pre RMSPE ratio is 115.65, rank 53 of 54 ($p = 0.981$).""",
      r"""the treated post/pre RMSPE ratio is 115.73, rank 53 of 54 ($p = 0.981$).""")

# -- getting data in ---------------------------------------------------------------------------
patch(EN, "multisite", r"""\code{do\_all\_multisite}. A table without times""", r"""\code{nm\_do\_all\_multisite}. A table without times""")
patch(EN, "read_time_series", r"""open file again. In a script, \code{nm.io.read\_time\_series(path, zone=\ldots)} reads a
table the same way.""", r"""open file again. In R, \code{nm\_read\_time\_series(path, zone = \ldots)} reads a
table the same way.""")
patch(EN, "CDS", r"""\item \textbf{Meteorology.} Open-Meteo's ERA5 archive (no key), or the Copernicus CDS
        (needs \code{\textasciitilde/.cdsapirc}).""", r"""\item \textbf{Meteorology.} Open-Meteo's ERA5 archive (no key), or the Copernicus CDS
        (needs the \code{ecmwfr} R package and a CDS key, set with
        \code{ecmwfr::wf\_set\_key}).""")
patch(EN, "openair", r"""The UK archives are the openair \code{.RData} files R's \code{importUKAQ()} reads, parsed
without R, so the data match an openair workflow. The EEA path reads the agency's own
station map and downloads one public Parquet file per station and pollutant --- a whole
record in one download. OpenAQ answers per sensor; the \ugm{} sensor is preferred where a
location registers several, so its values share the UK and EEA scale (a ppm-only location
keeps its own unit, in the \code{unit} of its rows), and it carries the six common
pollutants: a ticked NO or NO\textsubscript{x} is skipped for it, with a line in the log.
The Data Studio needs an internet connection; a table sent from it is held in memory, and
the command log says so rather than writing a \code{read\_csv} it could not repeat.""", r"""The UK archives are the openair \code{.RData} files R's \code{importUKAQ()} reads, read by
the R package (\code{nm\_fetch\_ukaq\_measurements}), so the data match an openair
workflow. The EEA path reads the agency's own station map and downloads one public Parquet
file per station and pollutant --- a whole record in one download. OpenAQ answers per
sensor; the \ugm{} sensor is preferred where a location registers several, so its values
share the UK and EEA scale (a ppm-only location keeps its own unit, in the \code{unit} of
its rows), and it carries the six common pollutants: a ticked NO or NO\textsubscript{x} is
skipped for it, with a line in the log. The Data Studio needs an internet connection; a
table sent from it is held in memory, and the command log says so rather than writing a
\code{nm\_read\_time\_series} it could not repeat.""")
patch(EN, "polar", r"""\code{nm.polar\_plot(df, target="NO2", ws\_col="ws", wd\_col="wd")}.""",
      r"""\code{nm\_plot\_polar(df, target = "NO2", ws\_col = "ws", wd\_col = "wd")} in R.""")

# -- exporting and reproducing: R ----------------------------------------------------------------
patch(EN, "report provenance", r"""result, and its provenance: \nm{}'s version, the time, the platform and Python
        version,""", r"""result, and its provenance: \nm{}'s version, the time, the platform and R
        version,""")
patch(EN, "script is R", r"""$\rightarrow$ Save Session as Script\ldots}) writes it as a Python file that repeats the
session, and \emph{Clear} empties it.""", r"""$\rightarrow$ Save Session as Script\ldots}) writes it as an R script that repeats the
session, and \emph{Clear} empties it.

The window draws its figures with matplotlib; the R package draws the same results with
ggplot2. So each result's entry ends with the R package's figure of it ---
\code{fig\_normalise <- nm\_plot\_normalise(normalised)}, and
\code{nm\_plot\_decomposition\_stack}, \code{nm\_plot\_rolling} and
\code{nm\_plot\_pdp\_grid} for the others --- drawn where the script is run in R or
RStudio (not under \code{Rscript}), and changed as any ggplot is. \tab{R $\rightarrow$ Save Figure as R
Script\ldots} writes the result the open tab shows (Normalised, Decomposition --- the
method shown --- Rolling or PDP) as a CSV, and beside it the R that reads it, draws it so
and saves it as a PDF: a figure to change in R without training the model again.""")
patch(EN, "saved session", r"""before the results were saved. A Chronos checkpoint is not written (it is the
pretrained model, about 300~MB): load it again to go on. A session file is a Python pickle:
open only one you or the window wrote.""", r"""before the results were saved. A session file is a Python pickle, with the R models'
folders inside it, so it opens on another machine: open only one you or the window wrote.""")
patch(EN, "session script", r"""table, model and results, and the panel set from the calls it made. The script is Python
and runs as it is written, so the window asks first.""", r"""table, model and results, and the panel set from the calls it made --- read by R's own
parser, before it runs. The script is R and runs as it is written, in R, from the folder
it was saved in (so a table it reads by a relative path is found); the window asks
first.""")
patch(EN, "methods caption", r"""the FLAML model and its held-out fit, and each step that was run, with its
references.}{fig:methods}""", r"""the LightGBM model and its held-out fit, and each step that was run, with its
references.}{fig:methods}""")

# -- scripting: R, Rscript and the MCP server ------------------------------------------------------
passage(EN, "scripting", r"""% ============================ 15. SCRIPTING ===================================""",
        r"""% ============================ APPENDICES ======================================""", r"""% ============================ 15. SCRIPTING ===================================
\chapter{Scripting: R and MCP}\label{ch:script}

\section{The R package}
Everything the window does is a function of the \nm{} R package. The one-call pipeline
prepares, trains and normalises:
\begin{lstlisting}[language=R]
library(normet)

met <- c("ws", "wd", "temp", "RH", "atmos_pres", "blh", "tcc", "tp", "ssrd")
predictors <- c(met, "date_unix", "day_julian", "weekday", "hour")

res <- nm_do_all(my1, target = "NO2", backend = "lightgbm",
                 covariates = predictors, resample_vars = met,
                 n_samples = 300, n_cores = 4)
nm_modStats(res$df_prep, res$model)   # training, testing and all rows
\end{lstlisting}
Step by step:
\begin{lstlisting}[language=R]
built <- nm_build_model(my1, target = "NO2", backend = "lightgbm",
                        covariates = predictors, model_config = list(n_trials = 20))
df_prep <- built$df_prep
model <- built$model
norm <- nm_normalise(df_prep, model, resample_vars = met, n_samples = 300,
                     return_quantiles = c(0.025, 0.975))
auto <- nm_normalise_auto(df_prep, model, resample_vars = met)   # stops when converged
emi <- nm_decompose("emission", df = df_prep, model = model, covariates = predictors)
mets <- nm_decompose("meteorology", df = df_prep, model = model,
                     covariates = predictors,
                     groups = list(wind = c("ws", "wd"), rest = met[-(1:2)]))
roll <- nm_rolling(df_prep, model, covariates = predictors, resample_vars = met)
curves <- nm_pdp(df_prep, model, var_list = c("ws", "temp"))
\end{lstlisting}
Further functions, all exported:
\begin{center}\small
\begin{tabular}{@{}p{7.4cm}p{8.0cm}@{}}
\toprule
Function & Does \\
\midrule
\code{nm\_do\_all\_unc}       & the pipeline over \code{n\_models} seeds, with confidence bands \\
\code{nm\_do\_all\_multisite} & per-site pipelines \\
\code{nm\_cv\_score}          & walk-forward cross-validation \\
\code{nm\_run\_scm}, \code{nm\_scm\_all} & a synthetic control; every unit as if treated \\
\code{nm\_placebo\_in\_space}, \code{nm\_placebo\_in\_time} & placebo tests \\
\code{nm\_uncertainty\_bands}, \code{nm\_effect\_bands\_space} & jackknife/bootstrap and placebo bands \\
\code{nm\_scm\_diagnostics}, \code{nm\_conformal\_effect\_interval} & fit diagnostics; conformal interval \\
\code{nm\_bayesian\_scm}      & Bayesian SCM \\
\code{nm\_detect\_events}, \code{nm\_anomaly\_scores} & events in a normalised series \\
\code{nm\_plot\_normalise}, \code{nm\_plot\_decomposition\_stack}, \code{nm\_plot\_scm\_dashboard} & figures (ggplot2) \\
\code{nm\_make\_run}, \code{nm\_save\_run}, \code{nm\_generate\_html} & provenance and reports \\
\code{nm\_trend}               & the trend analysis with the block-bootstrap correction (the \tab{Trend} tab, Section~\ref{sec:trend}) \\
\code{nm\_trend\_breaks}       & segmented trend: where the level or slope breaks (BIC + block-bootstrap gate) \\
\code{nm\_decompose\_uncertainty} & the total spread attributed to weather, model form and their interaction (the \tab{Uncertainty} tab, Section~\ref{sec:uncertainty}) \\
\code{nm\_make\_cache}        & on-disk caching \\
\bottomrule
\end{tabular}
\end{center}
Each function's help page (\code{?nm\_normalise}) gives its arguments and an example, and
the reference at \url{https://github.com/apai-sys/normet-r} lists them by area.

\section{Rscript}\label{sec:cli}
The package has no command of its own: an R script runs with \code{Rscript}, and the
script the command log saves is one (Section~\ref{sec:commandlog}):
\begin{lstlisting}[language=bash]
Rscript normet_session.R        # repeats the window's session
\end{lstlisting}
\code{nm\_make\_run} and \code{nm\_save\_run} keep a result with its provenance (an
\code{.rds} with a \code{.meta.json} beside it), which \code{nm\_generate\_html} turns into
an HTML report.

\section{AI assistants over MCP}\label{sec:mcp}
\code{nm\_mcp\_server()} serves \nm{} to an AI assistant over the Model Context Protocol, on
stdio:
\begin{lstlisting}[language=bash]
claude mcp add normet -- Rscript -e "normet::nm_mcp_server()"     # Claude Code
# Claude Desktop, claude_desktop_config.json:
#   {"mcpServers": {"normet": {"command": "Rscript",
#                              "args": ["-e", "normet::nm_mcp_server()"]}}}
\end{lstlisting}
Its tools are normet-py's \code{normet-mcp}'s, by the same names: the assistant can list
the examples, inspect a table, start do-all, decompose, SCM and cross-validation jobs,
follow and cancel them, read a run or a result, draw a figure and write a report. Each job
is an R script, \code{job.R}, run by \code{Rscript} in a folder of its own
(\code{\$NORMET\_MCP\_HOME}, \code{\textasciitilde/.normet/mcp-r} by default), so the script
is its record and runs again without the assistant. The assistant is given \nm{}'s
readings of a table or result, not the data; files are read only under
\code{\$NORMET\_MCP\_ROOTS} (your home folder by default). The server asks the assistant to
propose the target, predictors and donor pool with its reasons, to let you confirm them,
and to quote only the numbers the tools return. In R, \code{nm\_agent\_tool()} calls the
same tools.

""")

# -- appendices ------------------------------------------------------------------------------------
patch(EN, "defaults: training", r"""FLAML search trials            & 30 & 30 \\
FLAML estimators               & lgbm & lgbm \\
FLAML metric                   & $R^2$ & $R^2$ \\
LightGBM search trials         & 6 & 50 \\""", r"""LightGBM search trials         & 20 & 50, each scored by 5-fold CV \\
H2O search models              & 5, 600 s safety cap & ---, 60 s cap \\
H2O algorithms                 & GBM & GBM \\""")
patch(EN, "defaults: samples", r"""Normalisation samples          & 300 (Chronos: 8) & 300 (Chronos: 8) \\""",
      r"""Normalisation samples          & 300 & 300 \\""")
patch(EN, "defaults: auto", r"""\code{normalise\_auto}          & --- &""", r"""\code{nm\_normalise\_auto}       & --- &""")
patch(EN, "defaults: no Chronos", r"""Chronos context / horizon    & 2048 / 168 rows & 2048 / 168 rows \\
""", "")
patch(EN, "files: settings", r"""Window geometry, appearance, language, Assistant model & the system's settings store (\code{apai-sys/normet-gui}) \\""",
      r"""Window geometry, appearance, language, Assistant model, Rscript & the system's settings store (\code{apai-sys/normet-r-gui}) \\""")
patch(EN, "files: jobs", r"""MCP jobs                     & \code{\$NORMET\_MCP\_HOME}, default \code{\textasciitilde/.normet/mcp} \\
Chronos weights            & the Hugging Face cache \\""", r"""MCP jobs                     & \code{\$NORMET\_MCP\_HOME}, default \code{\textasciitilde/.normet/mcp-r} \\
Each call into R, its tables and models & a temporary folder, removed when the window closes \\""")
patch(EN, "trouble: red model", r"""the meteorology is ticked and on the same time base as the target, ask for more
        search trials, or add estimators.""", r"""the meteorology is ticked and on the same time base as the target, raise the
        search trials, or try H2O.""")
patch(EN, "trouble: R", r"""  \item[``'rdata' is required but not installed''] \emph{Find stations} reads the UK
        archives with \code{rdata}, part of the \code{data} extra:
        \code{pip install "normet[data]"}. The installers include it.""", r"""  \item[``R was not found''] Install R, or point the window at \code{Rscript} with
        \tab{R $\rightarrow$ Locate Rscript\ldots}.
  \item[``the normet package could not be loaded''] Install it in R:
        \code{remotes::install\_github("apai-sys/normet-r")}; then
        \tab{R $\rightarrow$ Check R environment}.
  \item[``Neither lightgbm nor h2o loads in R''] \code{install.packages("lightgbm")}; H2O
        also needs Java.""")
patch(EN, "trouble: no Chronos", r"""  \item[Rolling and PDP are disabled] They need an AutoML model; the Chronos backend
        has no response surface to vary.
  \item[Chronos is greyed out] Install \code{normet[foundation]} (and
        \code{normet[finetune]} to fine-tune).
  \item[Chronos's verdict is red] Shuffling the weather barely moves its forecast: it is
        autoregressing. Check the meteorological columns, or use an AutoML backend.
""", "")
patch(EN, "trouble: similarity", r"""Placebo in space and by other estimators, or use fewer, better-chosen donors (the
        similarity ranking can help) or a longer pre-period.""", r"""Placebo in space and by other estimators, or use fewer, better-chosen donors or a
        longer pre-period.""")
patch(EN, "trouble: cancel", r"""  \item[A task runs too long] \emph{Cancel} frees the window at once; the computation
        finishes in the background and its result is discarded. Lower the samples, the
        search trials, or the number of variables decomposed.""", r"""  \item[A task runs too long] \emph{Cancel} stops it, and the R process running it. Lower
        the samples, the search trials, or the number of variables decomposed.""")
patch(EN, "trouble: failed", r"""  \item[A task failed] The dialog shows its last line; the full traceback is in the
        \tab{Log} dock.""", r"""  \item[A task failed] The dialog shows R's error; the full traceback is in the
        \tab{Log} dock.""")

passage(EN, 'command log listing', r"""The session behind this manual's figures saves as""", r"""\section{Figures for publication}""",
        r"""The session behind this manual's figures saves as (the emission decomposition, the
multi-scale and partial-dependence calls left out):
\begin{lstlisting}[language=R]
# 21:32:48  Load example: London Marylebone Road NO2 (2020)
df <- my1

# 21:33:07  Train model
res <- nm_build_model(df, target = "NO2", backend = "lightgbm",
                      covariates = c("ws", "wd", "temp", "RH", "atmos_pres", "blh",
                                     "tcc", "tp", "ssrd", "date_unix", "day_julian",
                                     "weekday", "hour"),
                      split_method = "random", train_fraction = 0.75,
                      model_config = list(n_trials = 10), seed = 7654321)
df_prep <- res$df_prep
model <- res$model

# 21:34:58  Normalise
normalised <- nm_normalise(df_prep, model,
                           resample_vars = c("ws", "wd", "temp", "RH", "atmos_pres",
                                             "blh", "tcc", "tp", "ssrd"),
                           n_samples = 300, seed = 7654321,
                           return_quantiles = c(0.05, 0.25, 0.75, 0.95))
fig_normalise <- nm_plot_normalise(normalised, ci_low = "q050", ci_high = "q950")
if (interactive()) print(fig_normalise)

# 21:46:18  Decompose
decomposition <- nm_decompose("meteorology", df = df_prep, model = model,
                              target = "value",
                              covariates = c(...the same 13...),
                              n_samples = 100, seed = 7654321,
                              groups = list(Wind = c("ws", "wd"),
                                            `Temperature and humidity` = c("temp", "RH"),
                                            `Boundary layer and pressure` = c("atmos_pres", "blh"),
                                            `Sky and rain` = c("tcc", "tp", "ssrd")))
fig_decomposition <- nm_plot_decomposition_stack(decomposition)
if (interactive()) print(fig_decomposition)

# 21:47:17  Rolling normalisation
rolled <- nm_rolling(df_prep, model = model, covariates = c(...),
                     resample_vars = c(...the nine...),
                     window_days = 14, rolling_every = 7, n_samples = 50,
                     seed = 7654321)
fig_rolled <- nm_plot_rolling(rolled, data = df_prep)
if (interactive()) print(fig_rolled)
\end{lstlisting}
Run again with \code{Rscript}, or \code{source()} in R, it gives the same model and the
same results: every call carries its seed, and the LightGBM search runs a fixed number of
trials rather than for a time.

""")


# == the Chinese book (normet_manual_zh.tex): the same patches, in its words =====================

patch(ZH, "header", r"""% 截图：docs/manual/make_figures.py，NORMET_UI_LANGUAGE=zh 时存入 figures_zh/；
%       没有中文截图的取 figures/。""", r"""% 截图：gui/tools/walk_gui.py，NORMET_UI_LANGUAGE=zh 时存入 figures_zh/；
%       没有中文截图的取 figures/。
% 本书是 normet-py 的手册，由 gui/tools/vendor_py_gui.py 和 gui/tools/manual_patches.py
% 中的补丁改写为 normet R 包的窗口。""")
patch(ZH, "running head", r"""\fancyhead[L]{\small normet 用户手册}""", r"""\fancyhead[L]{\small normet 用户手册（R）}""")
patch(ZH, "title", r"""{\large\bfseries 用户手册\par}""", r"""{\large\bfseries 用户手册\par}
\vspace{0.2cm}
{\large normet R 包的窗口\par}""")
patch(ZH, "title blurb", r"""{\large 一个桌面应用，一个 Python 库：从空气质量记录中剥离天气的影响，\\
并回答一项干预究竟改变了什么。\par}""", r"""{\large 一个 R 包及其桌面窗口：从空气质量记录中剥离天气的影响，\\
并回答一项干预究竟改变了什么。\par}""")
patch(ZH, "what is normet", r"""\nm{} 是一个桌面应用，也是一个 Python 库，用来分析环境时间序列——首先是空气质量记录。""",
      r"""\nm{} 是一个 R 包，配有桌面窗口，用来分析环境时间序列——首先是空气质量记录。""")
patch(ZH, "calls into R", r"""窗口里的每一个操作，背后都是对 \nm{} Python 包的一次调用；这些调用可以写成脚本、在命令行
运行，也可以经由模型上下文协议（MCP）交给 AI 助手驱动（第\ref{ch:script}章）。窗口会记下
自己做过的每一次调用，所以点出来的分析也能存成一个脚本，原样重跑
（第~\ref{sec:commandlog}~节）。""",
      r"""窗口里的每一个操作，背后都是对 \nm{} R 包的一次调用，由 \code{Rscript} 在单独的 R 进程中
运行；同样的函数可以写成 R 脚本，也可以经由模型上下文协议（MCP）交给 AI 助手驱动
（第\ref{ch:script}章）。窗口会记下自己做过的每一次调用，所以点出来的分析也能存成一个
R 脚本，原样重跑（第~\ref{sec:commandlog}~节）。窗口就是 normet-py 的窗口，逐屏相同；
它运行的则是 R。""")
patch(ZH, "features: training", r"""  \item AutoML 训练：FLAML 在固定\emph{搜索次数}内搜索估计器，或使用调参的 LightGBM；以
        $R^2$、RMSE 及另外九项统计量报告留出集上的拟合。""",
      r"""  \item 训练：LightGBM（随机超参数搜索），或 H2O AutoML 在固定\emph{模型数}内搜索算法；以
        $R^2$、RMSE 及另外九项统计量报告留出集上的拟合。""")
patch(ZH, "features: no Chronos", r"""  \item 用 Chronos 时间序列基础模型做零样本去气象化，结果格式与上面相同——不必训练。
        上下文内归一化（ICN）把模型自身的预报误差变成成对的去气象化估计，可选“意外”
        门控，并可保存抽样库，在 CPU 上重新聚合而不必再跑 GPU。
""", "")
patch(ZH, "figures made by", r"""书中的图都是真实窗口的截图，由 \code{docs/manual/make\_figures.py} 在 \nm{} 自带的记录上""",
      r"""书中的图都是真实窗口的截图，由 \code{gui/tools/walk\_gui.py} 在 \nm{} 自带的记录上""")
patch(ZH, "a run of your own", r"""跑出来的结果应与这些数字一致：搜索以试验次数而不是墙钟时间为界，划分和蒙特卡洛抽样又都有
种子。""",
      r"""跑出来的结果应当非常接近：两种搜索都以次数为界，且每次抽样都带有种子，只是 LightGBM
的多线程可能改变最后一位。""")

passage(ZH, "installation", r"""% ============================ 2. INSTALLATION ===============================""",
        r"""% ============================ 3. METHODOLOGY =================================""", r"""% ============================ 2. INSTALLATION ===============================
\chapter{安装}\label{ch:install}

窗口运行的是 \nm{} R 包，所以先装 R 和这个包，再装窗口：安装包，或从仓库安装。

\section{R 和 normet 包}
\nm{} 需要 R~4.1 或更高版本。在 R 中：
\begin{lstlisting}[language=R]
install.packages(c("remotes", "lightgbm"))
remotes::install_github("apai-sys/normet-r")
install.packages("h2o")      # optional: the H2O AutoML backend (needs Java)
\end{lstlisting}
LightGBM 是默认后端。H2O AutoML 是可选的，需要 Java 运行时；运行 H2O 步骤时窗口启动它的
集群，窗口关闭时把它关掉。窗口在 \code{PATH} 上或 R 的安装位置找到 \code{Rscript}；
\tab{R $\rightarrow$ 定位 Rscript…}可以指定另一个，\tab{R $\rightarrow$ 检查 R 环境}会重新
查看是哪个 R、哪个版本的 \nm{}、有哪些后端。状态栏显示 R 的版本，其工具提示显示 \nm{} 的
版本和能载入的后端；缺少什么时，一条通知会说明应安装什么。

\section{macOS}
打开 \code{Normet-1.0.0-macos-arm64.dmg}，把 \code{Normet.app} 拖到\code{应用程序}文件夹。
应用自带 Python 和 Qt，但不带 R：它运行本机已安装的 R。首次启动比之后慢，因为要建立字体
缓存，之后的启动会复用它（保存在 \code{\textasciitilde/.normet/matplotlib}）；期间会显示启动画面。

\note{应用没有用 Apple 开发者 ID 签名。第一次打开时，请右键点击 \code{Normet.app}，选择
\emph{打开}，再在对话框中确认；只需一次。也可以在终端运行
\code{xattr -dr com.apple.quarantine /Applications/Normet.app}。}

\section{Windows 和 Linux}
在 Windows 上运行 \code{normet-setup-1.0.0.exe}，这是一个 Inno~Setup 安装向导，会添加开始
菜单快捷方式和可选的桌面快捷方式。安装程序未签名，所以首次运行时 SmartScreen 会显示
\emph{Windows 已保护你的电脑}：选择\emph{更多信息} $\rightarrow$ \emph{仍要运行}。在 Linux
上下载 \code{Normet-1.0.0-x86\_64.AppImage}，赋予可执行权限（\code{chmod +x}）后运行。在
精简的发行版上，Qt 可能需要 \code{libegl1 libgl1 libxkbcommon0 libdbus-1-3 libxcb-cursor0}。

安装包由仓库的 \code{build-gui.yml} 工作流构建（每个操作系统一个；PyInstaller 不能交叉
编译），附在其运行记录的 \emph{Actions $\rightarrow$ Artifacts} 下。
\code{gui/packaging/README.md} 说明了如何在本地构建。

\section{从仓库安装}
窗口是仓库 \code{gui} 文件夹中的一个 Python 包，需要 Python~3.10 或更高版本：
\begin{lstlisting}[language=bash]
python -m venv .venv && source .venv/bin/activate
pip install "git+https://github.com/apai-sys/normet-r#subdirectory=gui"
normet-r-gui                         # or: normet-r-gui mydata.csv
\end{lstlisting}
它的扩展 \code{geo} 增加 Shapely 和 pyshp，供传输工作室从 GeoJSON 或 Shapefile 文件读取源区。

""")

patch(ZH, "prepare", r"""训练之前，\code{prepare\_data} 按下面的顺序处理表格：""", r"""训练之前，\code{nm\_prepare\_data} 按下面的顺序处理表格：""")
passage(ZH, "training", r"""\section{训练模型}\label{sec:train}""", r"""\subsection{模型统计量}\label{sec:modstats}""",
        r"""\section{训练模型}\label{sec:train}
\nm{}（默认）训练梯度提升树，把预测变量映射到目标。提供两种后端：
\begin{description}\nosep
  \item[LightGBM]（默认）LightGBM 加上固定\emph{次数}的随机超参数搜索，每次用交叉验证评分
        （库中 50 次，窗口中 20 次）。
  \item[H2O AutoML] 对固定\emph{模型数}（\code{max\_models}，窗口中 5 个）的模型做 AutoML
        搜索（默认只有 GBM；可以加入 DRF、GLM、深度学习、XGBoost 和堆叠集成），运行在
        本地的 H2O 集群上。600~s 的墙钟上限只是为极慢记录设的安全阀。
\end{description}
LightGBM 的搜索带有种子，且两种搜索都以次数而非时间为界，所以同一脚本在同一数据上找到
同样的模型；只有慢到触及 H2O 安全阀的记录才可能停在别处。

""")
patch(ZH, "modstats", r"""\code{modStats} 分别对训练行、测试行和全部行做预测""", r"""\code{nm\_modStats} 分别对训练行、测试行和全部行做预测""")
patch(ZH, "normalise_auto", r"""\code{normalise\_auto} 替你定 $N$""", r"""\code{nm\_normalise\_auto} 替你定 $N$""")
patch(ZH, "fast track R names", r"""\paragraph{确定性快轨（默认）。}在默认 \code{method="auto"} 且未开启蒙特卡洛专属选项
（如 \code{return\_mc\_se}、\code{control\_variates}、\code{block\_hours}、
\code{stratify\_by}）时，\code{normalise} 与 \code{do\_all} 会走确定性分层求积快轨：
按敏感度序将天气池按固定尾部加密密度切分为 \code{n\_strata} 层（默认 \textbf{160}，呈 35/91/34
分布），在每层质量中点预测并附带零额外开销的一阶均值修正，既消除蒙特卡洛抽样方差，又让均值
在不同分层数间达到机器精度一致。开启 \code{return\_discretisation\_band=True} 可输出
\code{discretisation\_band} 敏感度诊断列（非正式误差界，从 40 加密到 160 时约减半）。
需要传统随机抽样可传 \code{method="mc"}；世界模型后端支持 \code{do\_all(target=[...])}
多物种联合拟合与宽表输出。""", r"""\paragraph{确定性快轨（默认）。}在默认 \code{method = "auto"} 且未开启蒙特卡洛专属选项
（如 \code{return\_mc\_se}、\code{control\_variates}、\code{block\_hours}、
\code{stratify\_by}）时，\code{nm\_normalise} 与 \code{nm\_do\_all} 会走确定性分层求积快轨：
按敏感度序将天气池按固定尾部加密密度切分为 \code{n\_strata} 层（默认 \textbf{160}，呈 35/91/34
分布），在每层质量中点预测并附带零额外开销的一阶均值修正，既消除蒙特卡洛抽样方差，又让均值
在不同分层数间达到机器精度一致。开启 \code{return\_discretisation\_band = TRUE} 可输出
\code{discretisation\_band} 敏感度诊断列（非正式误差界，从 40 加密到 160 时约减半）。
需要传统随机抽样可传 \code{method = "mc"}；多物种联合拟合与去气象化可使用
\code{nm\_fit\_world\_model()} 与 \code{nm\_wm\_normalise()}。""")
patch(ZH, "conditional pool", r"""\code{conditional\_on} 把池限制在满足条件的行上——一个
值、一组值，或该列上的一个函数，例如 \code{\{"ws": lambda v: v < 2\}} 只从静风时段抽。
\code{resample\_pools} 让不同变量各抽各的池：\code{\{"transport": clean\_hours[traj\_cols]\}}
从清洁气团时段的轨迹特征里抽""",
      r"""\code{conditional\_on}（\code{nm\_normalise\_ext} 的参数）把池限制在满足条件的行上——一个
值、一组值，或该列上的一个函数，例如 \code{list(ws = function(v) v < 2)} 只从静风时段抽。
\code{resample\_pools} 让不同变量各抽各的池：\code{list(transport = clean\_hours[traj\_cols])}
从清洁气团时段的轨迹特征里抽""")
patch(ZH, "seed", r"""\paragraph{可重复性。}抽样带种子（默认 \code{seed=7654321}）""", r"""\paragraph{可重复性。}抽样带种子（默认 \code{seed = 7654321}）""")
patch(ZH, "groups", r"""\paragraph{分组。}\code{groups=\{"local": met\_cols, "transport": traj\_cols\}} 给每个分组""",
      r"""\paragraph{分组。}\code{groups = list(local = met\_cols, transport = traj\_cols)} 给每个分组""")
patch(ZH, "rolling", r"""\code{rolling} 逐窗口归一化整条记录""", r"""\code{nm\_rolling} 逐窗口归一化整条记录""")
passage(ZH, "no Chronos", r"""\section{用 Chronos 零样本去气象化}\label{sec:chronos}""",
        r"""\section{合成控制}\label{sec:scmtheory}""", "")
patch(ZH, "mlscm", r"""  \item[\code{mlscm}] ML 增广 SCM（\emph{实验性}）：一个 AutoML 模型在干预前时段把供体的""",
      r"""  \item[\code{mlscm}] ML 增广 SCM（\emph{实验性}）：一个 LightGBM 或 H2O 模型在干预前时段把供体的""")
patch(ZH, "bayesian", r"""  \item[\code{bayesian}] 贝叶斯单纯形 SCM（PyMC）：权重取 Dirichlet 先验，后验可信区间
        直接给出。""", r"""  \item[\code{bayesian}] 贝叶斯单纯形 SCM：权重取平坦的 Dirichlet 先验，用马尔可夫链
        蒙特卡洛抽样，后验可信区间直接给出。""")
patch(ZH, "diagnostics", r"""\code{scm\_diagnostics} 报告干预前的拟合""", r"""\code{nm\_scm\_diagnostics} 报告干预前的拟合""")
patch(ZH, "noise fits", r"""把处理序列换成随机噪声，5 个供体拟出 $R^2 = -0.05$，
20 个得 0.69，53 个得 0.997；经典 SCM 拿 40 个随机游走供体拟合 12 个月，打乱的序列也能得
0.60。因此""", r"""把处理序列换成随机噪声，5 个供体拟出 $R^2 = 0.06$，
20 个得 0.81，53 个得 0.999。因此""")
patch(ZH, "conformal", r"""  \item[保形区间] \code{conformal\_effect\_interval} 用 Newey--West HAC 标准误构造
        Student-$t$ 区间（强自相关逐时序列可选 \code{bandwidth="andrews"}）；
        \code{conformal\_inference} 按 Chernozhukov、W\"uthrich 和 Zhu（2021）在全时段
        对称重拟合并反转出包含点估计的连通接受区间（附 \code{ci\_connected} 标记）；
        \code{rmspe\_ratio\_test} 给出 Abadie 的 RMSPE 比值检验，
        \code{transport\_adjusted\_scm} 会剔除缺失暴露时间戳而不补零填充。""",
      r"""  \item[保形区间] \code{nm\_conformal\_effect\_interval} 用 Newey--West HAC 标准误构造
        Student-$t$ 区间（强自相关逐时序列的 HAC 估计可选 \code{bandwidth = "andrews"}）；
        \code{nm\_conformal\_inference} 按 Chernozhukov、W\"uthrich 和 Zhu（2021）在全时段
        对称重拟合并反转出包含点估计的连通接受区间（附 \code{ci\_connected} 标记）；
        \code{nm\_rmspe\_ratio\_test} 给出 Abadie 的 RMSPE 比值检验，
        \code{nm\_transport\_adjusted\_scm} 会剔除缺失暴露时间戳而不补零填充。""")

patch(ZH, "my1", r"""（即下表
        的 \code{load\_my1()}）。""", r"""（即下表
        的 \code{my1}）。""")
patch(ZH, "my1_pm25", r"""\PMtwo{}，配本站的风和温度以及 ERA5 的其他字段（\code{load\_my1\_pm25()}）。""",
      r"""\PMtwo{}，配本站的风和温度以及 ERA5 的其他字段（\code{my1\_pm25}）。""")
passage(ZH, "data sets", r"""论文里的真实记录随包提供，脚本中这样载入：""",
        r"""数据来源：英国 AURN""", r"""\nm{} 模型描述论文中的真实记录作为包的数据集随包提供（在脚本中 \code{library(normet)} 之后
即可用 \code{my1}）：
\begin{center}\small
\begin{tabular}{@{}lp{7.0cm}p{3.2cm}@{}}
\toprule
数据集 & 内容 & 用于 \\
\midrule
\code{my1}      & 伦敦 Marylebone Road 逐时 \NOtwo{} + ERA5 气象，2020 年 1--8 月 & 去气象化 \\
\code{scm}      & 104 个英国站点的月均去气象化 \NOtwo{}，2016--2021 & 合成控制（ULEZ） \\
\code{my1\_pm25} & MY1 逐时 \PMtwo{} + 气象，2020 年 1--8 月 & 考虑传输的案例 \\
\code{traj\_my1} & 到达 MY1 的 6 小时一次的 HYSPLIT 轨迹特征 & 考虑传输的案例 \\
\code{extdata/traj} & 两天的原始 HYSPLIT \code{tdump} 文件（\code{system.file("extdata", "traj", package = "normet")}） & 传输工作室 \\
\bottomrule
\end{tabular}
\end{center}
""")

patch(ZH, "model page", r"""  \item[模型] 后端、划分、训练集比例、搜索次数、估计器、随机种子；换到
        Chronos 则是设备和微调（第\ref{ch:train}章）。""", r"""  \item[模型] 后端、划分、训练集比例、搜索次数（H2O 则为模型数和算法）、随机种子
        （第\ref{ch:train}章）。""")
patch(ZH, "run buttons", r"""训练模型 / 载入 Chronos & 一张表，至少勾选一个预测变量 & \code{build\_model} \\
微调 Chronos        & 要微调的基础检查点（默认为 Chronos-2） & \code{finetune} \\
运行归一化            & 一个模型，至少一个重采样变量 & 按引擎：\code{normalise}、\code{dml\_normalise}、\code{normalise\_ox\_invariant} 或 \code{normalise\_regime\_conditioned} \\
运行分解              & 一个模型                 & \code{decompose}；ICN 引擎为 \code{icn\_decompose} \\
运行滚动归一化        & 一个 AutoML 模型         & \code{rolling} \\
多尺度分解            & 一个 AutoML 模型，一次归一化 & \code{rolling} $\times 3$ \\
趋势分析              & 一个 AutoML 模型（有分解时检验分解的序列） & \code{trend}（1 段）/\code{detect\_trend\_breaks}（更多） \\
查找事件              & 一个模型（给分量打分时须有分解） & \code{anomaly\_scores}、\code{detect\_events} \\
计算 PDP              & 一个 AutoML 模型，至少勾选一个变量 & \code{pdp} \\""",
      r"""训练模型              & 一张表，至少勾选一个预测变量 & \code{nm\_build\_model} \\
运行归一化            & 一个模型，至少一个重采样变量 & 按引擎：\code{nm\_normalise}、\code{nm\_dml\_normalise}、\code{nm\_normalise\_ox\_invariant} 或 \code{nm\_normalise\_regime\_conditioned} \\
运行分解              & 一个模型                 & \code{nm\_decompose} \\
运行滚动归一化        & 一个模型                 & \code{nm\_rolling} \\
多尺度分解            & 一个模型，一次归一化     & \code{nm\_rolling} $\times 3$ \\
趋势分析              & 一个模型（有分解时检验分解的序列） & \code{nm\_trend}（1 段）/\code{nm\_trend\_breaks}（更多） \\
查找事件              & 一个模型（给分量打分时须有分解） & \code{nm\_anomaly\_scores}、\code{nm\_detect\_events} \\
计算 PDP              & 一个模型，至少勾选一个变量 & \code{nm\_pdp} \\""")
patch(ZH, "events section names",
      r"""（\code{anomaly\_scores}、
\code{detect\_events}）。""",
      r"""（\code{nm\_anomaly\_scores}、
\code{nm\_detect\_events}）。""")
patch(ZH, "events caption",
      r"""\screenshot{ui_events.png}{MY1 排放分量（第~\ref{sec:emission}~节）的\tab{事件}标签页：每个
时刻的 iqr 分数，$k=2$ 阈值画成一条线——方框默认的 $k=3$ 在这条去气象化序列上一个窗口都标
不出，所以取 2 作为第一个能标出的值——被标记的 7 个窗口打着阴影，图上方是按最高分排序的
窗口表，最高分 2.17。阴影恰好是曲线越过那条线的地方：阈值低时，标出来的正是普通天气的尾巴，
表顶是 2020-02-19 15:00--17:00 那一段，三个小时。}{fig:events}""",
      r"""\screenshot{ui_events.png}{MY1 排放分量（第~\ref{sec:emission}~节）的\tab{事件}标签页：每个
时刻的 iqr 分数，$k=2$ 阈值画成一条线——方框默认的 $k=3$ 在这条去气象化序列上一个窗口都标
不出，所以取 2 作为第一个能标出的值——被标记的 3 个窗口打着阴影，图上方是按最高分排序的
窗口表，最高分 2.25。阴影恰好是曲线越过那条线的地方：阈值低时，标出来的正是普通天气的尾巴，
表顶是 2020-03-04 14:00--17:00 那一段。}{fig:events}""")
patch(ZH, "trend breaks name",
      r"""\emph{分段拟合}，即对所选序列运行 \code{detect\_trend\_breaks}。""",
      r"""\emph{分段拟合}，即对所选序列运行 \code{nm\_trend\_breaks}。""")
patch(ZH, "trend script names",
      "（脚本里是\n\\code{trend\\_breaks\\_call}，不是 \\code{trend\\_call}）",
      "（脚本里是\n\\code{nm\\_trend\\_breaks}，不是 \\code{nm\\_trend}）")
patch(ZH, "trend breaks caption",
      r"""\screenshot{ui_trend_breaks.png}{段数 2、对 MY1 分离出的长期趋势做分段拟合：搜索在 2020-03-18 20:00（2020-03-23
封控的前奏）找到断点——相对单段的 SSE 下降 91.2\,\%，搜索的块自助法 p 为 0.001，要引用的是它。第 1 段
斜率 +0.0792 每天（95\,\% [0.0747, 0.0836]），第 2 段放缓到 $+0.0028$ 每天（95\,\% [0.0015, 0.0041]）
——从每年 28.9 降到每年 1.0。图上方的评估结论和每段一行的表格，就是\tab{趋势}标签页的内容。}{fig:trend_breaks}""",
      r"""\screenshot{ui_trend_breaks.png}{段数 2、对 MY1 分离出的长期趋势做分段拟合：搜索在 2020-03-18 12:00（2020-03-23
封控的前奏）找到断点——相对单段的 SSE 下降 85.3\,\%，搜索的块自助法 p 为 0.001，要引用的是它。第 1 段
斜率 +0.1149 每天（95\,\% [0.1080, 0.1218]），第 2 段放缓到 +0.0136 每天（95\,\% [0.0124, 0.0147]）。
图上方的评估结论和每段一行的表格，就是\tab{趋势}标签页的内容。}{fig:trend_breaks}""")
patch(ZH, "task clock", r"""任务能报进度时——滚动窗口、分解的各步、LightGBM 的各次试验、HYSPLIT 的各个受体时刻、FLAML
的搜索次数——进度条跟着走，""", r"""任务能报进度时——R 报告蒙特卡罗的各批、滚动窗口、分解的各步、LightGBM 的各次
试验和 HYSPLIT 的各个受体时刻；H2O 则由窗口按模型数估算——进度条跟着走，""")
patch(ZH, "cancel", r"""取消会\emph{放弃}该任务：窗口
立刻空出来，但计算停不下来，它会在后台跑完，结果丢掉。""", r"""取消会停止该任务：执行它的 R 进程连同它启动的东西（比如一次 HYSPLIT 运行）
被终止，窗口立刻空出来。""")
patch(ZH, "R menu", r"""帮助     & 用户手册                             & F1 \\""", r"""R        & 定位 Rscript…、检查 R 环境、将图另存为 R 脚本… & \\
帮助     & 用户手册                             & F1 \\""")
patch(ZH, "log dock", r"""可以一直开在主窗口旁边：
每一步做了什么、多少行、FLAML 选中了哪个估计器及其超参数、一次滚动跑出了多少窗口。""",
      r"""它可以一直开在主窗口旁边：
每一次对 R 的调用（\code{R> nm\_normalise(…)}）和 R 自己的日志——每一步做了什么、多少行、
LightGBM 的搜索次数、一次滚动跑出了多少窗口。""")
patch(ZH, "failed task", r"""任务失败时，完整回溯写进日志，最后一行显示在对话框里。""",
      r"""任务失败时，R 的错误连同回溯写进日志，并显示在对话框里。""")

passage(ZH, "settings", r"""\section{设置}
\begin{description}\nosep
  \item[后端] \code{flaml}""", r"""\section{阅读模型标签页}""", r"""\section{设置}
\begin{description}\nosep
  \item[后端] \code{lightgbm}（默认）或 \code{h2o}。H2O 需要 Java 和 \code{h2o} R 包；
        \tab{R $\rightarrow$ 检查 R 环境}会说明它能否载入。
  \item[划分方法、训练集比例] 见第~\ref{sec:split}~节；默认 0.75。
  \item[搜索次数、搜索模型数] LightGBM 的随机搜索次数，默认 20。对 H2O，这一行变为
        \emph{搜索模型数}，默认 5（每个模型训练到收敛；600~s 上限只是安全阀）。切换后端时
        各自的值会被保留。
  \item[算法]（仅 H2O）默认只有 GBM；加入更多以扩大搜索范围。
  \item[随机种子] 默认 7654321：划分和搜索都以它为种子。
\end{description}

""")
patch(ZH, "train runs", r"""\emph{训练模型}运行 \code{build\_model}——准备数据、划分、搜索——""",
      r"""\emph{训练模型}运行 \code{nm\_build\_model}——准备数据、划分、搜索——""")
patch(ZH, "model table", r"""表格是训练行、测试行和全部行的 \code{modStats}""", r"""表格是训练行、测试行和全部行的 \code{nm\_modStats}""")
patch(ZH, "importance", r"""条形图是模型的特征重要性（LightGBM 为分裂次数）。""", r"""条形图是模型的特征重要性（各预测变量在 LightGBM 增益中所占的份额）。""")
patch(ZH, "model caption", r"""\screenshot{ui_model.png}{用 FLAML（LightGBM，30 次搜索，随机划分）训练 MY1：在 1,448 个
留出小时上 $R^2 = 0.900$、RMSE $= 8.00$~\ugm{}，而在 4,345 个训练小时上为 $1.000$。
风速风向、相对湿度和边界层高度承担了最多的分裂。}{fig:model}""", fill(r"""\screenshot{ui_model.png}{用 LightGBM（10 次搜索，随机划分）训练 MY1：在 @test_n@ 个
留出小时上 $R^2 = @test_r2@$、RMSE $= @test_rmse@$~\ugm{}，而在 @train_n@ 个训练小时上为 $@train_r2@$。
日历——一年中的第几天、趋势和小时——以及风向承担了最多的增益。}{fig:model}"""))
patch(ZH, "a poor fit", r"""试试更多预测变量、更多搜索次数或更多估计器。""", r"""试试更多预测变量、更多搜索次数，或用 H2O。""")
passage(ZH, "no Chronos settings", r"""\section{Chronos}\label{sec:chronosui}""",
        r"""% ============================ 7. NORMALISATION ================================""", "")

patch(ZH, "samples", r"""  \item[方法与分层数] 默认 \code{auto} 自动选择确定性分层求积快轨（\code{n\_strata}
        默认 160，或兼容世界模型的 \code{exact} 积分）；选 \code{mc} 可回退蒙特卡洛抽样。
  \item[样本数] 走 \code{mc} 方法时的蒙特卡洛抽样次数，默认 300（Chronos 为 8；抽多少才够，见
        第~\ref{sec:normalise}~节）。走 Chronos 的 \code{icn} 方法时，这个数是每个
        锚点的反事实气象轨迹条数。""", r"""  \item[方法与分层数] 默认 \code{auto} 自动选择确定性分层求积快轨（\code{n\_strata}
        默认 160，或兼容世界模型的 \code{exact} 积分）；选 \code{mc} 可回退蒙特卡洛抽样。
  \item[样本数] 走 \code{mc} 方法时的蒙特卡洛抽样次数，默认 300（抽多少才够，见
        第~\ref{sec:normalise}~节）。""")
patch(ZH, "cycle profiles", r"""脚本里写作：\code{nm.cycle\_profiles(result, ["observed",
"normalised"])}。""", r"""用 R 表示：\code{nm\_cycle\_profiles(result, c("observed",
"normalised"))}。""")
patch(ZH, "normalise numbers", r"""$+0.02$~\ugm{}，八个月下来天气的影响大致相互抵消。""", fill(r"""@norm_diff@~\ugm{}，八个月下来天气的影响大致相互抵消。"""))
patch(ZH, "monthly means", r"""观测     & 60.3 & 65.2 & 51.7 & 34.5 & 30.7 & 35.1 & 31.6 & 36.6 \\
归一化   & 59.3 & 66.1 & 54.4 & 33.9 & 32.1 & 32.6 & 32.3 & 35.1 \\""", fill(r"""观测     & @obs@ \\
归一化   & @norm@ \\"""))
patch(ZH, "spring drop", r"""2 月到 4 月，归一化序列降了 32.2~\ugm{}（49\,\%），观测降了 30.7~\ugm{}：春季这场下降，
几乎都不是天气造成的。3 月的天气比常年干净（观测比归一化低 2.7），6 月和 8 月则更脏。""",
      fill(r"""2 月到 4 月，归一化序列降了 @feb_apr_norm@（@feb_apr_pct@），观测降了 @feb_apr_obs@：春季这场下降，
几乎都不是天气造成的。3 月的天气比常年干净（观测比归一化低 @mar_cleaner@），6 月和 8 月则更脏。"""))
patch(ZH, "no Chronos rows", r"""\note{用 Chronos 的 \code{deweather} 方法时，前 \code{context\_length} 行拿观测值填；
图上用灰色阴影标出，图下方一行说明有多少行，均值只在其余行上算。走 \code{icn} 时什么都不
填：双向两遍覆盖整条记录，只有没有锚点覆盖的小时留空。}

""", "")
patch(ZH, "emission caption", r"""43.06~\ugm{}）。封控同时表现为趋势（$\sigma = 9.1$）和季节分量（$\sigma = 5.6$）里的
台阶：一次性事件不是季节，而记录太短，分不开二者。趋势是最大的分量，其次是日变化
（右，$\sigma = 8.81$）：""",
      fill(r"""@emi_base@~\ugm{}）。封控同时表现为趋势（$\sigma = @emi_trend@$）和季节分量（$\sigma = @emi_season@$）里的
台阶：一次性事件不是季节，而记录太短，分不开二者。日变化（右）最大（$\sigma = @emi_diurnal@$）："""))
patch(ZH, "weekly", r"""星期循环（$\sigma = 3.57$）周末下降。""",
      fill(r"""星期循环（$\sigma = @emi_weekly@$）周末下降。"""))
patch(ZH, "met caption", r"""$\sigma = 16.72$~\ugm{}）按精确 Shapley 值（16 个联盟）摊到四个分组：风（\code{ws}、
\code{wd}；$\sigma = 9.73$）、热力（\code{temp}、\code{RH}；4.98）、混合（\code{blh}、
\code{atmos\_pres}；5.10）和天空（\code{tcc}、\code{tp}、\code{ssrd}；4.12）。}{fig:metdecomp}""",
      fill(r"""$\sigma = @met_total@$~\ugm{}）按精确 Shapley 值（16 个联盟）摊到四个分组：风（\code{ws}、
\code{wd}；$\sigma = @met_wind@$）、热力（\code{temp}、\code{RH}；@met_thermo@）、混合（\code{blh}、
\code{atmos\_pres}；@met_mixing@）和天空（\code{tcc}、\code{tp}、\code{ssrd}；@met_sky@）。}{fig:metdecomp}"""))
patch(ZH, "multiscale caption", r"""$\sigma \approx 2.9$），其次是季节内和慢频带。""", fill(r"""$\sigma \approx @ms_fast@$），其次是季节内和慢频带。"""))

patch(ZH, "ULEZ in R", r"""\begin{lstlisting}[language=Python]
import normet as nm
scm_df = nm.datasets.load_scm()
df = scm_df.query("'2017-01-01' <= date < '2020-03-01'")
df = df[df["type"].str.contains("Traffic")]
counts = df.dropna(subset=["NO2_dw"]).groupby("code").size()
donors = [c for c in counts[counts == df["date"].nunique()].index if c != "MY1"]
df = df[df["code"].isin(donors + ["MY1"])]
df.to_csv("ulez_panel.csv", index=False)
\end{lstlisting}""", r"""\begin{lstlisting}[language=R]
library(normet)
df <- subset(scm, date >= as.Date("2017-01-01") & date < as.Date("2020-03-01"))
df <- df[grepl("Traffic", df$type), ]
counts <- table(df$code[!is.na(df$NO2_dw)])
donors <- setdiff(names(counts)[counts == length(unique(df$date))], "MY1")
df <- df[df$code %in% c(donors, "MY1"), ]
write.csv(df, "ulez_panel.csv", row.names = FALSE)
\end{lstlisting}""")
patch(ZH, "similarity", r"""  \item[按相似度排列供体]（需要 \code{foundation} 扩展）用 Chronos 嵌入每个单元干预前的
        记录，按它们与处理单元的动态余弦相似度排序，显示在\tab{相似度}标签页；\emph{勾选
        前 N 个}加\emph{应用}把它们设为供体池。
""", "")
patch(ZH, "ML backend", r"""\emph{后端}选估计器（第~\ref{sec:scmtheory}~节）；\emph{机器学习后端}和\emph{搜索次数}
给 \code{mlscm} 用，\emph{抽样次数}（1000）给 \code{bayesian}。""",
      r"""\emph{后端}选估计器（第~\ref{sec:scmtheory}~节）；\emph{机器学习后端}（\code{lightgbm} 或
\code{h2o}）和\emph{搜索次数}（5；H2O 则为\emph{搜索模型数}，3）给 \code{mlscm} 用，
\emph{抽样次数}（1000）给 \code{bayesian}。""")
patch(ZH, "fit caption", r"""ATT $= -18.14$~\ugm{}。干预前""", fill(r"""ATT $= @scm_att@$~\ugm{}。干预前"""))
patch(ZH, "top donor", r"""它权重最大的供体
占 99.5\,\%（$\text{HHI} = 0.99$）""", r"""它权重最大的供体
占全部权重（$\text{HHI} = 1.00$）""")
patch(ZH, "scm row", r"""\code{scm}    & 0.999  & 1.000   & 0.16  & $-18.14$ \\""", fill(r"""\code{scm}    & 0.999  & 1.000   & 0.16  & $@scm_att@$ \\"""))
patch(ZH, "bands caption", r"""效应为 $-18.14$~\ugm{}，区间在 55\,\%""", fill(r"""效应为 $@scm_att@$~\ugm{}，区间在 55\,\%"""))
patch(ZH, "scm placebo ratio",
      r"""处理单元干预后/干预前 RMSPE 比值为 115.65，在 54 个单元中排第 53（$p = 0.981$）。""",
      r"""处理单元干预后/干预前 RMSPE 比值为 115.73，在 54 个单元中排第 53（$p = 0.981$）。""")

patch(ZH, "multisite", r"""或在脚本里用 \code{do\_all\_multisite} 处理。""", r"""或在脚本里用 \code{nm\_do\_all\_multisite} 处理。""")
patch(ZH, "read_time_series", r"""脚本里用
\code{nm.io.read\_time\_series(path, zone=\ldots)}，读法一样。""", r"""在 R 中，
\code{nm\_read\_time\_series(path, zone = \ldots)}，读法一样。""")
patch(ZH, "CDS", r"""Copernicus CDS（要
        \code{\textasciitilde/.cdsapirc}）。""", r"""Copernicus CDS（要
        \code{ecmwfr} R 包和用 \code{ecmwfr::wf\_set\_key} 设置的 CDS 密钥）。""")
patch(ZH, "openair", r"""英国档案就是 R 的 \code{importUKAQ()} 读的那套 openair \code{.RData} 文件，不经 R 直接
解析，数据因此和 openair 工作流一致。EEA 通路读该机构自己的站点图，为每个站点、每种污染物
下载一个公开的 Parquet 文件——一次下载就是整条记录。OpenAQ 按传感器作答；同一位置注册了
多个传感器时，优先取 \ugm{} 那个，数值于是与英国、EEA 数据同量纲（只有 ppm 传感器的位置
保留自己的单位，写在该行的 \code{unit} 里），而它提供六种常见污染物：勾了 NO 或
NO\textsubscript{x} 的，对它跳过，日志里记一行。数据工作室要联网；从它送来的表放在内存里，
命令日志会照实说，而不是写一条重复不了的 \code{read\_csv}。""", r"""英国档案就是 R 的 \code{importUKAQ()} 读的那套 openair \code{.RData} 文件，由 R 包读取
（\code{nm\_fetch\_ukaq\_measurements}），数据因此和 openair 工作流一致。EEA 通路读该机构
自己的站点图，为每个站点、每种污染物下载一个公开的 Parquet 文件——一次下载就是整条记录。
OpenAQ 按传感器作答；同一位置注册了多个传感器时，优先取 \ugm{} 那个，数值于是与英国、EEA
数据同量纲（只有 ppm 传感器的位置保留自己的单位，写在该行的 \code{unit} 里），而它提供六种
常见污染物：勾了 NO 或 NO\textsubscript{x} 的，对它跳过，日志里记一行。数据工作室要联网；
从它送来的表放在内存里，命令日志会照实说，而不是写一条重复不了的
\code{nm\_read\_time\_series}。""")
patch(ZH, "polar", r"""脚本里写作：
\code{nm.polar\_plot(df, target="NO2", ws\_col="ws", wd\_col="wd")}。""", r"""用 R 表示：
\code{nm\_plot\_polar(df, target = "NO2", ws\_col = "ws", wd\_col = "wd")}。""")

patch(ZH, "report provenance", r"""时间、平台和 Python 版本""", r"""时间、平台和 R 版本""")
patch(ZH, "script is R", r"""把它写成
一个能重复本次会话的 Python 文件，\emph{清空}清空日志。""",
      r"""把它写成一个能重复本次会话的 R 脚本，\emph{清空}清空日志。

窗口用 matplotlib 绘图；R 包用 ggplot2 绘制同样的结果。因此每个结果的条目最后都是 R 包绘制它的
图——\code{fig\_normalise <- nm\_plot\_normalise(normalised)}，其他结果则是
\code{nm\_plot\_decomposition\_stack}、\code{nm\_plot\_rolling} 和
\code{nm\_plot\_pdp\_grid}——在 R 或 RStudio 中运行脚本时画出（\code{Rscript} 下不画），可像任何 ggplot 一样修改。
\tab{R $\rightarrow$ 将图另存为 R 脚本…}把当前标签页显示的结果（归一化、分解——所显示的方法——、
滚动或 PDP）存为 CSV，并在旁边写出读取它、如此绘图并保存为 PDF 的 R 代码：不必重新训练模型，
就能在 R 中修改图。""")
patch(ZH, "saved session", r"""Chronos 检查点不写进去
（它是预训练模型，约 300~MB）：要继续，请重新载入。会话文件是 Python pickle：只打开你自己
或本窗口写出的文件。""", r"""会话文件是 Python
pickle，其中带有 R 模型的文件夹，所以能在另一台机器上打开：只打开你自己或本窗口写出的文件。""")
patch(ZH, "session script", r"""参数面板也按它做过的调用设好。脚本是 Python，
会照原样执行，所以窗口先问一声。""", r"""参数面板也按它做过的调用设好——在运行之前由 R 自己的解析器读出。脚本是 R，会
在 R 中、从它保存所在的文件夹照原样执行（所以它按相对路径读取的表能找到），所以窗口先问一声。""")
patch(ZH, "methods caption", r"""记录、FLAML 模型及其留出集拟合""", r"""记录、LightGBM 模型及其留出集拟合""")

passage(ZH, "scripting", r"""% ============================ 15. SCRIPTING ===================================""",
        r"""% ============================ APPENDICES ======================================""", r"""% ============================ 15. SCRIPTING ===================================
\chapter{脚本：R 和 MCP}\label{ch:script}

\section{R 包}
窗口做的每件事都是 \nm{} R 包的一个函数。一次调用的流水线完成准备、训练和归一化：
\begin{lstlisting}[language=R]
library(normet)

met <- c("ws", "wd", "temp", "RH", "atmos_pres", "blh", "tcc", "tp", "ssrd")
predictors <- c(met, "date_unix", "day_julian", "weekday", "hour")

res <- nm_do_all(my1, target = "NO2", backend = "lightgbm",
                 covariates = predictors, resample_vars = met,
                 n_samples = 300, n_cores = 4)
nm_modStats(res$df_prep, res$model)   # training, testing and all rows
\end{lstlisting}
逐步进行：
\begin{lstlisting}[language=R]
built <- nm_build_model(my1, target = "NO2", backend = "lightgbm",
                        covariates = predictors, model_config = list(n_trials = 20))
df_prep <- built$df_prep
model <- built$model
norm <- nm_normalise(df_prep, model, resample_vars = met, n_samples = 300,
                     return_quantiles = c(0.025, 0.975))
auto <- nm_normalise_auto(df_prep, model, resample_vars = met)   # stops when converged
emi <- nm_decompose("emission", df = df_prep, model = model, covariates = predictors)
mets <- nm_decompose("meteorology", df = df_prep, model = model,
                     covariates = predictors,
                     groups = list(wind = c("ws", "wd"), rest = met[-(1:2)]))
roll <- nm_rolling(df_prep, model, covariates = predictors, resample_vars = met)
curves <- nm_pdp(df_prep, model, var_list = c("ws", "temp"))
\end{lstlisting}
更多函数，均已导出：
\begin{center}\small
\begin{tabular}{@{}p{7.4cm}p{8.0cm}@{}}
\toprule
函数 & 作用 \\
\midrule
\code{nm\_do\_all\_unc}       & 在 \code{n\_models} 个种子上运行流水线，给出置信区间 \\
\code{nm\_do\_all\_multisite} & 逐站点流水线 \\
\code{nm\_cv\_score}          & 前向滚动交叉验证 \\
\code{nm\_run\_scm}, \code{nm\_scm\_all} & 一次合成控制；把每个单元都当作处理单元 \\
\code{nm\_placebo\_in\_space}, \code{nm\_placebo\_in\_time} & 安慰剂检验 \\
\code{nm\_uncertainty\_bands}, \code{nm\_effect\_bands\_space} & 刀切法/自助法区间和安慰剂区间 \\
\code{nm\_scm\_diagnostics}, \code{nm\_conformal\_effect\_interval} & 拟合诊断；保形区间 \\
\code{nm\_bayesian\_scm}      & 贝叶斯 SCM \\
\code{nm\_detect\_events}, \code{nm\_anomaly\_scores} & 归一化序列中的事件 \\
\code{nm\_plot\_normalise}, \code{nm\_plot\_decomposition\_stack}, \code{nm\_plot\_scm\_dashboard} & 图（ggplot2） \\
\code{nm\_make\_run}, \code{nm\_save\_run}, \code{nm\_generate\_html} & 溯源和报告 \\
\code{nm\_trend}               & 趋势分析及其块自助法修正（\tab{趋势}标签页，第~\ref{sec:trend}~节） \\
\code{nm\_trend\_breaks}       & 分段趋势：水平或斜率在哪处断掉（BIC + 块自助法门槛） \\
\code{nm\_decompose\_uncertainty} & 把总离散分摊到气象、模型形式及二者交互（\tab{不确定性}标签页，第~\ref{sec:uncertainty}~节） \\
\code{nm\_make\_cache}        & 磁盘缓存 \\
\bottomrule
\end{tabular}
\end{center}
每个函数的帮助页（\code{?nm\_normalise}）给出其参数和示例，\url{https://github.com/apai-sys/normet-r}
上的参考按领域列出它们。

\section{Rscript}\label{sec:cli}
这个包没有自己的命令：R 脚本用 \code{Rscript} 运行，命令日志保存的脚本就是一个
（第~\ref{sec:commandlog}~节）：
\begin{lstlisting}[language=bash]
Rscript normet_session.R        # repeats the window's session
\end{lstlisting}
\code{nm\_make\_run} 和 \code{nm\_save\_run} 把结果连同其溯源信息保存下来（一个 \code{.rds}
加一个 \code{.meta.json} 附属文件），\code{nm\_generate\_html} 可把它转成 HTML 报告。

\section{通过 MCP 使用 AI 助手}\label{sec:mcp}
\code{nm\_mcp\_server()} 通过模型上下文协议、经由 stdio 把 \nm{} 提供给 AI 助手：
\begin{lstlisting}[language=bash]
claude mcp add normet -- Rscript -e "normet::nm_mcp_server()"     # Claude Code
# Claude Desktop, claude_desktop_config.json:
#   {"mcpServers": {"normet": {"command": "Rscript",
#                              "args": ["-e", "normet::nm_mcp_server()"]}}}
\end{lstlisting}
它的工具就是 normet-py 的 \code{normet-mcp} 的工具，名字相同：助手可以列出示例、检查表格、
启动 do-all、分解、SCM 和交叉验证任务、跟踪和取消它们、读取运行或结果、画图和写报告。每个
任务是一个 R 脚本 \code{job.R}，由 \code{Rscript} 在它自己的文件夹（\code{\$NORMET\_MCP\_HOME}，
默认 \code{\textasciitilde/.normet/mcp-r}）中运行，所以脚本就是它的记录，不需要助手也能再次运行。
助手得到的是 \nm{} 对表格或结果的解读，而不是数据；只读取 \code{\$NORMET\_MCP\_ROOTS}（默认为
你的主文件夹）下的文件。服务器要求助手说明理由地提议目标、预测变量和供体池，让你确认，并且
只引用工具返回的数字。在 R 中，\code{nm\_agent\_tool()} 调用同样的工具。

""")

patch(ZH, "defaults: training", r"""FLAML 搜索次数                 & 30 & 30 \\
FLAML 估计器                   & lgbm & lgbm \\
FLAML 指标                     & $R^2$ & $R^2$ \\
LightGBM 搜索次数              & 6 & 50 \\""", r"""LightGBM 搜索次数              & 20 & 50，每次 5 折交叉验证 \\
H2O 搜索模型数                 & 5，600 s 安全阀 & ---，60 s 上限 \\
H2O 算法                       & GBM & GBM \\""")
patch(ZH, "defaults: samples", r"""归一化抽样次数                 & 300（Chronos：8） & 300（Chronos：8） \\""",
      r"""归一化抽样次数                 & 300 & 300 \\""")
patch(ZH, "defaults: auto", r"""\code{normalise\_auto}          & --- &""", r"""\code{nm\_normalise\_auto}       & --- &""")
patch(ZH, "defaults: no Chronos", r"""Chronos 上下文 / 预测长度    & 2048 / 168 行 & 2048 / 168 行 \\
""", "")
patch(ZH, "files: settings", r"""窗口几何、外观、语言、助手模型 & 系统的设置存储（\code{apai-sys/normet-gui}） \\""",
      r"""窗口几何、外观、语言、助手模型、Rscript & 系统的设置存储（\code{apai-sys/normet-r-gui}） \\""")
patch(ZH, "files: jobs", r"""MCP 任务                       & \code{\$NORMET\_MCP\_HOME}，默认 \code{\textasciitilde/.normet/mcp} \\
Chronos 权重                 & Hugging Face 缓存 \\""", r"""MCP 任务                       & \code{\$NORMET\_MCP\_HOME}，默认 \code{\textasciitilde/.normet/mcp-r} \\
每次对 R 的调用及其表格和模型  & 一个临时文件夹，窗口关闭时删除 \\""")
patch(ZH, "trouble: red model", r"""检查气象是否已勾选、与目标的时间基准
        是否一致，增加搜索次数，或加入估计器。""", r"""检查气象是否已勾选、与目标的时间基准
        是否一致，增加搜索次数，或改用 H2O。""")
patch(ZH, "trouble: R", r"""  \item[“'rdata' is required but not installed”] \emph{查找站点}用 \code{rdata} 读取英国
        档案，它属于 \code{data} 扩展：\code{pip install "normet[data]"}。安装包已包含它。""",
      r"""  \item[“未找到 R”] 安装 R，或用\tab{R $\rightarrow$ 定位 Rscript…}指定 \code{Rscript}。
  \item[“无法载入 normet 包”] 在 R 中安装它：\code{remotes::install\_github("apai-sys/normet-r")}；
        然后\tab{R $\rightarrow$ 检查 R 环境}。
  \item[“R 中 lightgbm 和 h2o 都无法载入”] \code{install.packages("lightgbm")}；H2O 还需要 Java。""")
patch(ZH, "trouble: no Chronos", r"""  \item[滚动和 PDP 被禁用] 它们需要 AutoML 模型；Chronos 后端没有可供改变的响应面。
  \item[Chronos 呈灰色] 安装 \code{normet[foundation]}（微调还需 \code{normet[finetune]}）。
  \item[Chronos 的评估结论为红色] 打乱天气几乎不改变它的预测：它在做自回归。检查气象列，
        或改用 AutoML 后端。
""", "")
patch(ZH, "trouble: similarity", r"""或者用更少、更精选的供体（相似度排序可以帮忙），或者
        更长的干预前时段。""", r"""或者用更少、更精选的供体，或者更长的干预前时段。""")
patch(ZH, "trouble: cancel", r"""  \item[任务运行太久] \emph{取消}立刻释放窗口；计算在后台跑完，结果被丢弃。减少抽样次数、
        搜索次数或分解的变量数。""", r"""  \item[任务运行太久] \emph{取消}停止它，连同运行它的 R 进程。减少抽样次数、搜索次数或
        分解的变量数。""")
patch(ZH, "trouble: failed", r"""  \item[任务失败] 对话框显示最后一行；完整回溯在\tab{日志}停靠窗里。""",
      r"""  \item[任务失败] 对话框显示 R 的错误；完整回溯在\tab{日志}停靠窗里。""")
passage(ZH, 'command log listing', r"""本手册各图背后的会话存下来是这样（路径已缩短，省略了导入语句以及多尺度和部分依赖的调用）：""", r"""\section{打印用图}""",
        r"""本手册各图背后的会话保存为（省略了排放分解、多尺度和部分依赖的调用）：
\begin{lstlisting}[language=R]
# 21:32:48  Load example: London Marylebone Road NO2 (2020)
df <- my1

# 21:33:07  Train model
res <- nm_build_model(df, target = "NO2", backend = "lightgbm",
                      covariates = c("ws", "wd", "temp", "RH", "atmos_pres", "blh",
                                     "tcc", "tp", "ssrd", "date_unix", "day_julian",
                                     "weekday", "hour"),
                      split_method = "random", train_fraction = 0.75,
                      model_config = list(n_trials = 10), seed = 7654321)
df_prep <- res$df_prep
model <- res$model

# 21:34:58  Normalise
normalised <- nm_normalise(df_prep, model,
                           resample_vars = c("ws", "wd", "temp", "RH", "atmos_pres",
                                             "blh", "tcc", "tp", "ssrd"),
                           n_samples = 300, seed = 7654321,
                           return_quantiles = c(0.05, 0.25, 0.75, 0.95))
fig_normalise <- nm_plot_normalise(normalised, ci_low = "q050", ci_high = "q950")
if (interactive()) print(fig_normalise)

# 21:46:18  Decompose
decomposition <- nm_decompose("meteorology", df = df_prep, model = model,
                              target = "value",
                              covariates = c(...the same 13...),
                              n_samples = 100, seed = 7654321,
                              groups = list(Wind = c("ws", "wd"),
                                            `Temperature and humidity` = c("temp", "RH"),
                                            `Boundary layer and pressure` = c("atmos_pres", "blh"),
                                            `Sky and rain` = c("tcc", "tp", "ssrd")))
fig_decomposition <- nm_plot_decomposition_stack(decomposition)
if (interactive()) print(fig_decomposition)

# 21:47:17  Rolling normalisation
rolled <- nm_rolling(df_prep, model = model, covariates = c(...),
                     resample_vars = c(...the nine...),
                     window_days = 14, rolling_every = 7, n_samples = 50,
                     seed = 7654321)
fig_rolled <- nm_plot_rolling(rolled, data = df_prep)
if (interactive()) print(fig_rolled)
\end{lstlisting}
用 \code{Rscript} 再次运行，或在 R 中 \code{source()}，会得到相同的模型和结果：每个调用都带着
它的种子，LightGBM 的搜索跑固定的次数，而不是固定的时间。

""")


# == build.sh ==================================================================================
patch("docs/manual/build.sh", "figures", r"""# The figures are screenshots of the real window; make them first with
#     QT_QPA_PLATFORM=offscreen python docs/manual/make_figures.py
#     NORMET_UI_LANGUAGE=zh QT_QPA_PLATFORM=offscreen python docs/manual/make_figures.py""",
      r"""# The figures are screenshots of the real window, run on R; make them first (from gui/) with
#     QT_QPA_PLATFORM=offscreen python tools/walk_gui.py
#     NORMET_UI_LANGUAGE=zh QT_QPA_PLATFORM=offscreen python tools/walk_gui.py""")

# The SCM Studio has no Similarity tab: its ranking of donors was Chronos-2's.
patch(EN, "SCM tabs: no Similarity", r"""\tab{Uncertainty}, \tab{All Units}, \tab{Similarity}, \tab{Spatial}), and""", r"""\tab{Uncertainty}, \tab{All Units}, \tab{Spatial}), and""")
patch(ZH, "SCM tabs: no Similarity", r"""\tab{全部单元}、
\tab{相似度}、\tab{空间}），""", r"""\tab{全部单元}、
\tab{空间}），""")

# == uncertainty decomposition (normet-py PR #58) ==========================================
# The box, the tab and the step as normet-py's book tells them; what differs is the R
# names, this window's backends (h2o where normet-py has flaml), and the quoted numbers,
# which are this window's own run of the figure's settings (walk_gui.py: three members
# sharing 50 draws, lightgbm).

patch(EN, "unc run-buttons row",
      r"""Uncertainty decomposition & an AutoML model & \code{decompose\_uncertainty} \\""",
      r"""Uncertainty decomposition & a model & \code{nm\_decompose\_uncertainty} \\""")
patch(EN, "unc member backend",
      r"""page's \emph{Search trials} as its trial count) or \code{flaml} (an AutoML search per
member, each with that many trials).""",
      r"""page's \emph{Search trials} as its trial count) or \code{h2o} (an H2O AutoML search
per member, each with that many models; needs Java and the h2o R package).""")
patch(EN, "unc numbers",
      r"""the median spread is 95\,\% met resampling, 4\,\% the interaction and 1\,\%
model form --- the fitted model is nearly certain about what the weather does,""",
      fill(r"""the median spread is @unc_w@\,\% met resampling, @unc_i@\,\% the interaction and
@unc_m@\,\% model form --- the fitted model is nearly certain about what the weather does,"""))
patch(EN, "unc command log name",
      r"""run is added to the command log as the \code{decompose\_uncertainty} call the
window made""",
      r"""run is added to the command log as the \code{nm\_decompose\_uncertainty} call
the window made""")
patch(EN, "unc R pipeline name",
      r"""\code{do\_all\_unc} run, and no more""",
      r"""\code{nm\_do\_all\_unc} run, and no more""")
patch(EN, "unc caption",
      r"""\screenshot{ui_uncertainty.png}{The attribution of MY1's per-date spread: the
stacked bands (met resampling, model form, the interaction) total 137.0
(\ugm{})$^{2}$ of variance in the median, and the verdict above says where it
goes --- 95\,\% met resampling, 4\,\% interaction, 1\,\% model form (three
members sharing 50 met draws, lightgbm members).""",
      fill(r"""\screenshot{ui_uncertainty.png}{The attribution of MY1's per-date spread: the
stacked bands (met resampling, model form, the interaction) total @unc_total@
(\ugm{})$^{2}$ of variance in the median, and the verdict above says where it
goes --- @unc_w@\,\% met resampling, @unc_i@\,\% interaction, @unc_m@\,\% model
form (three members sharing 50 met draws, lightgbm members)."""))
# The API table's row for nm_decompose_uncertainty is inside the scripting passage's
# rewrite, which covers the whole chapter's function table.

patch(ZH, "unc run-buttons row",
      r"""不确定度分解          & 一个 AutoML 模型 & \code{decompose\_uncertainty} \\""",
      r"""不确定度分解          & 一个模型 & \code{nm\_decompose\_uncertainty} \\""")
patch(ZH, "unc member backend",
      r"""\code{flaml}（每个成员各跑一次 AutoML 搜索，次数相同）。""",
      r"""\code{h2o}（每个成员各跑一次 H2O AutoML 搜索，各用各的模型数；需要 Java 与 h2o R 包）。""")
patch(ZH, "unc numbers",
      r"""中位总离散里 95\,\% 来自气象重采样，交互 4\,\%，模型
形式 1\,\%——""",
      fill(r"""中位总离散里 @unc_w@\,\% 来自气象重采样，交互 @unc_i@\,\%，模型
形式 @unc_m@\,\%——"""))
patch(ZH, "unc command log name",
      r"""\code{decompose\_uncertainty} 调用记进命令日志""",
      r"""\code{nm\_decompose\_uncertainty} 调用记进命令日志""")
patch(ZH, "unc R pipeline name",
      r"""和一次 \code{do\_all\_unc} 的预测量一样""",
      r"""和一次 \code{nm\_do\_all\_unc} 的预测量一样""")
patch(ZH, "unc caption",
      r"""交互）的中位总方差为 137.0 (\ugm{})$^{2}$，图上方的结论说明它去了哪里——95\,\% 气象重采样、
4\,\% 交互、1\,\% 模型形式（三个成员共享 50 次抽样，lightgbm）。比这个区间还小的效果，模型""",
      fill(r"""交互）的中位总方差为 @unc_total@ (\ugm{})$^{2}$，图上方的结论说明它去了哪里——@unc_w@\,\% 气象重采样、
@unc_i@\,\% 交互、@unc_m@\,\% 模型形式（三个成员共享 50 次抽样，lightgbm）。比这个区间还小的效果，模型"""))
# The API table's row, as in the English book, rides in the scripting passage's rewrite.

# ---- Staggered adoption (PR #67): the section's function is the R name ----
patch(EN, "staggered R name",
      r"""\code{run\_scm\_staggered} fits each treated unit on its own pre- and post-period, with""",
      r"""\code{nm\_run\_scm\_staggered} fits each treated unit on its own pre- and post-period, with""")
patch(ZH, "staggered R name",
      r"""\code{run\_scm\_staggered} 为每个处理单元按各自的干预前/后时段单独拟合，并把""",
      r"""\code{nm\_run\_scm\_staggered} 为每个处理单元按各自的干预前/后时段单独拟合，并把""")

# == the 0.3.0 manual rebuild (normet-py d5c851e) ==========================================
# The rebuilt book documents the v3 engines, the benchmarks, the physics features and the
# staged SCM backends. What this window lacks is Chronos-2 and its ICN paths; its R names
# and its version differ, and its MCP server carries three tools more than normet-py's.

patch(EN, "version", r"""{\large Version 0.3.0\par}""", r"""{\large Version 1.0.0\par}""")
patch(ZH, "version", r"""{\large 版本 0.3.0\par}""", r"""{\large 版本 1.0.0\par}""")

patch(EN, "MCP tool count",
      r"""        exposes 26 \nm{} tools to any Model-Context-Protocol client.""",
      r"""        exposes 44 \nm{} tools to any Model-Context-Protocol client.""")
patch(ZH, "MCP tool count",
      r"""        另有一个 MCP 服务器，把 26 个 \nm{} 工具开放给任何 Model Context Protocol
        客户端。""",
      r"""        另有一个 MCP 服务器，把 44 个 \nm{} 工具开放给任何 Model Context Protocol
        客户端。""")

patch(EN, "no Chronos in the panel summary",
      r"""        \emph{Control variates} and \emph{Block resampling} (independent or markov,
        with the block length) are on the standard engine. With Chronos loaded, a
        \emph{Chronos mode} selector (\code{deweather} or \code{icn}) adds the ICN
        estimate (\code{level} or \code{paired}), the log-space switch, \emph{Surprise
        tau}, and a \emph{Draw bank} row with Save\dots/Load\dots{} buttons.""",
      r"""        \emph{Control variates} and \emph{Block resampling} (independent or markov,
        with the block length) are on the standard engine.""")
patch(ZH, "no Chronos in the panel summary",
      r"""        和\emph{分块重采样}（independent 或 markov，及块长）。载入 Chronos 后，
        \emph{Chronos 模式}（\code{deweather} 或 \code{icn}）再加 ICN 估计
        （\code{level} 或 \code{paired}）、对数空间开关、\emph{意外 tau}，以及带
        Save\dots/Load\dots\ 按钮的\emph{抽样库}一行。""",
      r"""        和\emph{分块重采样}（independent 或 markov，及块长）。""")

patch(EN, "no ICN decompose engine",
      r"""  \item[Decompose] Emission or meteorology; an \emph{Engine} selector (\code{standard}
        or \code{icn}, the latter for Chronos), a \emph{Pairwise interactions}
        checkbox, and for meteorology the attribution and the groups""",
      r"""  \item[Decompose] Emission or meteorology; an \emph{Engine} selector (\code{standard}),
        a \emph{Pairwise interactions} checkbox, and for meteorology the attribution
        and the groups""")
patch(ZH, "no ICN decompose engine",
      r"""  \item[分解] 排放或气象；\emph{引擎}可选 \code{standard} 或 \code{icn}（后者用于
        Chronos），另有\emph{成对交互}复选框；气象分解还有归因方式和分组""",
      r"""  \item[分解] 排放或气象；\emph{引擎}可选 \code{standard}，另有\emph{成对交互}
        复选框；气象分解还有归因方式和分组""")

patch(EN, "no ICN met engine",
      r"""\emph{Engine} chooses \code{standard} (nested normalisations of the trained AutoML
model) or \code{icn} (in-context group Shapley with the loaded Chronos estimator,
batched over shared weather draws, Section~\ref{sec:icntheory}). \emph{Pairwise
interactions} adds exact second-order Grabisch--Roubens indices --- on the standard
engine with Shapley attribution, on the ICN engine from its coalition bank --- which
report where two variables act together more (or less) than additively.""",
      r"""\emph{Engine} chooses \code{standard} (nested normalisations of the trained model).
\emph{Pairwise interactions} adds exact second-order Grabisch--Roubens indices on the
standard engine with Shapley attribution, which report where two variables act
together more (or less) than additively.""")
patch(ZH, "no ICN met engine",
      r"""（第~\ref{sec:metdecomp}~节）。\emph{引擎}选 \code{standard}（对已训练的 AutoML 模型
做嵌套归一化）或 \code{icn}（用已载入的 Chronos 估计器做上下文内分组 Shapley，各联盟
共用同一批天气抽样，第~\ref{sec:icntheory}~节）。\emph{成对交互}再加上精确的二阶
Grabisch--Roubens 指数——标准引擎在 Shapley 归因下、ICN 引擎从其联盟库算出——报告两个
变量一起作用时比可加性多（或少）出了什么。""",
      r"""（第~\ref{sec:metdecomp}~节）。\emph{引擎}选 \code{standard}（对已训练的模型做嵌套
归一化）。\emph{成对交互}再加上精确的二阶 Grabisch--Roubens 指数——在 Shapley 归因下
计算——报告两个变量一起作用时比可加性多（或少）出了什么。""")

# -- the new theory text, in R's spelling ---------------------------------------------------
patch(EN, "control variates R syntax",
      r"""expectation. With \code{control\_variates=True} each prediction""",
      r"""expectation. With \code{control\_variates = TRUE} each prediction""")
patch(ZH, "control variates R syntax",
      r"""\code{control\_variates=True} 时""", r"""\code{control\_variates = TRUE} 时""")
patch(EN, "markov R syntax",
      r"""\code{block\_mode="markov"} chooses each next block's start""",
      r"""\code{block\_mode = "markov"} chooses each next block's start""")
patch(ZH, "markov R syntax",
      r"""这种组合。\code{block\_mode="markov"} 从池中挑""",
      r"""这种组合。\code{block\_mode = "markov"} 从池中挑""")
patch(EN, "dml R name",
      r"""Section~\ref{sec:benchtheory} measure. \code{dml\_normalise}""",
      r"""Section~\ref{sec:benchtheory} measure. \code{nm\_dml\_normalise}""")
patch(ZH, "dml R name",
      r"""第~\ref{sec:benchtheory}~节的合成基准所度量的。\code{dml\_normalise}""",
      r"""第~\ref{sec:benchtheory}~节的合成基准所度量的。\code{nm\_dml\_normalise}""")
patch(EN, "paired R syntax",
      r"""was learned from a row inside the same episode. \code{paired="log\_ratio"} (the""",
      r"""was learned from a row inside the same episode. \code{paired = "log\_ratio"} (the""")
patch(ZH, "paired R syntax",
      r"""\code{paired="log\_ratio"}（默认）""", r"""\code{paired = "log\_ratio"}（默认）""")
patch(EN, "ox R name",
      r"""photochemical change is attributed to the weather. \code{normalise\_ox\_invariant}
de-weathers total""",
      r"""photochemical change is attributed to the weather. \code{nm\_normalise\_ox\_invariant}
de-weathers total""")
patch(ZH, "ox R name",
      r"""变化就被算到了天气头上。\code{normalise\_ox\_invariant} 先在摩尔单位下""",
      r"""变化就被算到了天气头上。\code{nm\_normalise\_ox\_invariant} 先在摩尔单位下""")
patch(EN, "regime R name",
      r"""\code{normalise\_regime\_conditioned} handles a secondary pollutant""",
      r"""\code{nm\_normalise\_regime\_conditioned} handles a secondary pollutant""")
patch(ZH, "regime R name",
      r"""\code{normalise\_regime\_conditioned} 面向天气响应""",
      r"""\code{nm\_normalise\_regime\_conditioned} 面向天气响应""")
patch(EN, "shapley interactions R name",
      r"""of the dependence. \code{shapley\_interactions} computes""",
      r"""of the dependence. \code{nm\_shapley\_interactions} computes""")
patch(ZH, "shapley interactions R name",
      r"""它们的依赖。\code{shapley\_interactions} 计算""",
      r"""它们的依赖。\code{nm\_shapley\_interactions} 计算""")
patch(EN, "n_permutations R syntax",
      r"""(\code{n\_permutations=None}) and the same""",
      r"""(\code{n\_permutations = NULL}) and the same""")
patch(ZH, "n_permutations R syntax",
      r"""（\code{n\_permutations=None}），也沿用""",
      r"""（\code{n\_permutations = NULL}），也沿用""")
patch(EN, "benchmark R name",
      r"""event mask. \code{evaluate\_benchmark} scores""",
      r"""event mask. \code{nm\_evaluate\_benchmark} scores""")
patch(ZH, "benchmark R name",
      r"""项和事件掩码。\code{evaluate\_benchmark} 对任何归一化序列打分""",
      r"""项和事件掩码。\code{nm\_evaluate\_benchmark} 对任何归一化序列打分""")
patch(EN, "physics features R name",
      r"""\code{add\_met\_physics\_features} derives, from the standard meteorological""",
      r"""\code{nm\_add\_met\_physics\_features} derives, from the standard meteorological""")
patch(ZH, "physics features R name",
      r"""再分析的气象列并不总是边界层真正响应的量。\code{add\_met\_physics\_features} 从标准""",
      r"""再分析的气象列并不总是边界层真正响应的量。\code{nm\_add\_met\_physics\_features} 从标准""")
patch(EN, "include_memory R syntax",
      r"""  \item with \code{include\_memory=True}, causal first-order residence integrals""",
      r"""  \item with \code{include\_memory = TRUE}, causal first-order residence integrals""")
patch(ZH, "include_memory R syntax",
      r"""  \item 设 \code{include\_memory=True} 时，给出因果一阶驻留积分""",
      r"""  \item 设 \code{include\_memory = TRUE} 时，给出因果一阶驻留积分""")

# -- Chronos's SCM backend, which needs the Python foundation extra ------------------------
patch(EN, "SCM: no chronos backend",
      r"""  \item[\code{chronos}] Zero-shot covariate-conditioned SCM: the counterfactual is a
        Chronos forecast of the treated unit conditional on the pre-cutoff record
        and on the donors' outcomes (and optional meteorology) as known-future
        covariates, with native predictive bands rather than donor weights. Nothing
        is fitted on the pre-period, so the small-sample donor overfitting of the
        other estimators cannot arise; it needs the \code{foundation} extra.
""", "")
patch(ZH, "SCM: no chronos backend",
      r"""  \item[\code{chronos}] 零样本协变量条件 SCM：反事实是 Chronos 在处理单元干预前记录
        和（作为已知未来协变量的）供体结果（及可选气象）条件下的预报，自带预测区间，
        而不是供体加权组合。干预前什么都不拟合，其他估计器的小样本供体过拟合因此无从
        发生；需要 \code{foundation} 扩展。
""", "")
patch(EN, "SCM fitting: no chronos",
      r"""\code{chronos} needs the
\code{foundation} extra; \code{deweathered} and \code{transport} are experimental.""",
      r"""\code{deweathered} and \code{transport} are experimental.""")
patch(ZH, "SCM fitting: no chronos",
      r"""\code{chronos} 需要 \code{foundation} 附加包；\code{deweathered} 和 \code{transport}
是实验性的。""", r"""\code{deweathered} 和 \code{transport} 是实验性的。""")
patch(EN, "SCM verdict: no chronos",
      r"""\code{mlscm}, \code{bayesian}, \code{chronos}, \code{deweathered} and \code{transport}
are too slow to fit twice; their verdict is read from the pre-cutoff $R^2$ alone (and""",
      r"""\code{mlscm}, \code{bayesian}, \code{deweathered} and \code{transport}
are too slow to fit twice; their verdict is read from the pre-cutoff $R^2$ alone (and""")
patch(ZH, "SCM verdict: no chronos",
      r"""\code{mlscm}、\code{bayesian}、\code{chronos}、\code{deweathered} 和 \code{transport}
太慢，拟不了两次；""",
      r"""\code{mlscm}、\code{bayesian}、\code{deweathered} 和 \code{transport}
太慢，拟不了两次；""")

# -- the defaults appendix's ICN rows -------------------------------------------------------
patch(EN, "defaults: no ICN rows", r"""ICN design                     & \code{ICNDesign.v1()} from the checkpoint & \code{ICNDesign()}: block 168, stride 168, forward, 20 resamples; \code{v1()}: block 336, stride 168, bidirectional, 5 \\
ICN surprise / min context     & 0 (off) / --- & 0 (off) / \code{None} \\
ICN support gate / aggregate   & 0.5 / trimmed & 0.5 / trimmed \\
""", "")
patch(ZH, "defaults: no ICN rows", r"""ICN 设计                       & 由检查点构建的 \code{ICNDesign.v1()} & \code{ICNDesign()}：块 168、步长 168、单向、20 次抽样；\code{v1()} 预置：块 336、步长 168、双向、5 次 \\
ICN 意外加权 / 最短上下文      & 0（关）/ --- & 0（关）/ \code{None} \\
ICN 支持度门槛 / 聚合          & 0.5 / trimmed & 0.5 / trimmed \\
""", "")

# == post-e25e8dc additions (normet-py fbb21d7): causal EMA, separability, world model ======
patch(EN, "causal ema no lfilter",
      r"""share the same physical kernel. Constant-decay segments run vectorised via C
\code{lfilter} by default (up to 45$\times$ faster at $10^5$ rows, agreeing within
$5 \times 10^{-13}$); pass \code{exact\_order=True} to \code{\_causal\_ema} when
strict sequential floating-point parity is needed.""",
      r"""share the same physical kernel.""")
patch(ZH, "causal ema no lfilter",
      r"""物理核。恒定衰减片段默认经 C 级 \code{lfilter} 向量化计算（十万行约快 34--45 倍，误差在
$5 \times 10^{-13}$ 以内）；若需与历史逐行浮点累加逐位对齐，可向 \code{\_causal\_ema}
传 \code{exact\_order=True}。""",
      r"""物理核。""")

passage(EN, "separability R names and no ICN",
        r"""\section{Counterfactual separability and hindsight}\label{sec:separability}""",
        r"""\section{The world model}\label{sec:worldmodeltheory}""",
        r"""\section{Counterfactual separability and hindsight}\label{sec:separability}
A de-weathering is only as good as the counterfactual behind it, and that cannot be read
from the fit alone. \code{nm\_counterfactual\_separability\_audit} asks the narrower,
testable question: does the factual residual carry structure a counterfactual could reuse?
\begin{itemize}\nosep
  \item the \emph{residual-correction score} (RC score) --- the out-of-fold $R^2$ a
        corrector gains by regressing the residual on the action, the quantity of
        Appendix~I Eq.~66;
  \item an \emph{interaction lower bound} in raw and $\log(1+x)$ coordinates, the
        same bound in 1-D Wasserstein-2 distance, and a continuous \emph{shifted-power}
        scan that reports the coordinate with the weakest interaction;
  \item floor and ceiling \emph{saturation} rates, and the coordinate the audit
        recommends;
  \item a moving-block bootstrap 95\,\% upper bound on the RC score, the chronological
        \emph{last-block} score, and the share of the residual that does not persist;
  \item per-feature attribution of the score and of the interaction bound.
\end{itemize}
\code{nm\_diagnose\_normalisation} runs the audit whenever a factual series is available
and warns when the score, the interaction bound or the saturation says the counterfactual
is weak.

Hindsight asks the complementary question --- what would this episode have looked like
under another period's weather? \code{nm\_hindsight\_episode\_counterfactual} answers it
for a chosen episode, and \code{nm\_harmonic\_evaluate} (from
\code{nm\_harmonic\_counterfactual}) supports \code{residual\_carryover} (a
persistence-gated AR(1) term) and pre-period separability checks, so a post-period
residual is not attributed to the intervention when the pre-period already showed the same
structure.

The benchmark side carries the same idea. \code{F6\_interaction\_dial} varies a known
meteorology--emission interaction from separable to strongly interacting, and
\code{nm\_benchmark\_interaction\_diagnostics} scores a method across that dial;
\code{nm\_evaluate\_benchmark} reports \code{cf\_r2} (the counterfactual's fit),
\code{factual\_copy\_r2} (how much of the factual series is merely copied) and an
optional \code{shuffle\_control}. What the audit bounds is the \emph{reusable} structure,
not the true counterfactual: a high RC score says a residual corrector could help, not
that its correction is unbiased.

""")

passage(ZH, "separability R names and no ICN",
        r"""\section{反事实可分离性与事后对照}\label{sec:separability}""",
        r"""\section{世界模型}\label{sec:worldmodeltheory}""",
        r"""\section{反事实可分离性与事后对照}\label{sec:separability}
去气象化能做到多好，取决于它背后的反事实，而这一点读拟合本身是看不出来的。
\code{nm\_counterfactual\_separability\_audit} 问的是一个更窄、可检验的问题：事实侧的残差里
是否还留着反事实可以复用的结构？
\begin{itemize}\nosep
  \item \emph{残差修正得分}（RC 得分）——用动作回归残差、样本外能拿到的 $R^2$，即附录~I
        式~66 的那个量；
  \item 原始坐标与 $\log(1+x)$ 坐标下的\emph{交互下界}，同一界的一维 Wasserstein-2 形式，
        以及连续\emph{移位幂}扫描（给出交互最弱的坐标）；
  \item 下限与上限的\emph{饱和率}，以及审计推荐的坐标；
  \item RC 得分的移动块自助 95\,\% 上界、按时间顺序的\emph{最后一块}得分，以及残差中不
        持续部分的占比；
  \item 得分与交互下界按特征的归因。
\end{itemize}
只要事实序列在，\code{nm\_diagnose\_normalisation} 就会跑这套审计，并在得分、交互下界或饱和
率说明反事实偏弱时给出警告。

事后对照问的是另一半问题：这段事件若换到另一段时期的气象下会是什么样？
\code{nm\_hindsight\_episode\_counterfactual} 对指定事件给出答案；
\code{nm\_harmonic\_evaluate}（配合 \code{nm\_harmonic\_counterfactual}）支持
\code{residual\_carryover}（由持续性门槛控制的 AR(1) 项）与前期可分离性检查，当前期已出现
同样结构时，后期残差就不会被算到干预头上。

基准侧同理：\code{F6\_interaction\_dial} 把已知的气象—排放交互从可分离调到强交互，
\code{nm\_benchmark\_interaction\_diagnostics} 在这条标尺上给方法打分；
\code{nm\_evaluate\_benchmark} 报告 \code{cf\_r2}（反事实的拟合）、\code{factual\_copy\_r2}
（事实序列有多少只是被照抄）以及可选的 \code{shuffle\_control}。审计给出的是\emph{可复用}
结构的界，不是真实反事实：RC 得分高只说明残差修正可能有帮助，不说明这个修正无偏。

""")

passage(EN, "world model R names and no Chronos",
        r"""\section{The world model}\label{sec:worldmodeltheory}""",
        r"""% ============================ 4. GETTING STARTED ==============================""",
        r"""\section{The world model}\label{sec:worldmodeltheory}
The world-model functions in \nm{} treat de-weathering as a latent state problem rather
than a regression on observed concentrations. Three pieces are exposed, and they share one
requirement: the fit sees only the pre-intervention record, so a post-intervention weather
difference cannot be absorbed as if it were part of the weather response.

\paragraph{Action-conditioned JEPA.} \code{nm\_fit\_latent\_jepa} cuts a target series
into patches, encodes each patch with a multi-scale spectral/lag encoder, and learns to
predict the next patch's latent from the meteorological patch. What the weather does not
explain remains in the innovation; \code{nm\_detect\_jepa\_events} turns a threshold on
that innovation into episodes. A stagnation window is reproduced by the model and
therefore scores low, while an emission burst under ordinary weather scores high --- the
two are separated in latent space, not in concentration space.
\code{nm\_jepa\_select\_donors} uses the same latents to rank synthetic-control donors
before the cutoff, and \code{nm\_jepa\_scm} runs the donor weighting and a per-station GAM
weather response on the pre-cutoff window only.

\paragraph{Separable latent world model.} \code{nm\_fit\_world\_model} splits the latent
state into a slowly varying emission coordinate and a meteorological action, mapped
through a monotone quantile-spline GAM (\code{met\_head = "gam"}, or \code{"linear"},
\code{"poly"}, \code{"tree"}). With more than one species the fit also decides whether the
mixing step commutes with the meteorological warp --- \code{warp\_then\_mix} against
\code{mix\_then\_warp} --- and records the choice, which is a statement about whether the
pollutants' responses are separable. \code{nm\_wm\_normalise} resamples weather in that
latent space; \code{nm\_wm\_rollout} shifts or scales named meteorological columns over a
window and carries the model's measured persistence forward, with moving-block bootstrap
bands when \code{n\_boot} is set. The implementation is pure R and needs no external
deep-learning runtime.

\paragraph{Station networks.} \code{nm\_fit\_multisite\_world\_model} fits one separable
model per station and decomposes the de-weathered panel into a rank-$k$ regional component
shared by the network and station-local residuals (\code{nm\_wm\_multisite\_decompose},
\code{nm\_wm\_local\_anomaly\_scores}, \code{nm\_wm\_regional\_what\_if}). The rank is a
choice, not an estimate: one factor is a single plume, and a network spanning more than
one airshed needs more.

The output carries its own certificate, and it can fail: \code{nm\_wm\_normalise} returns
\code{separability\_gain}, whose \code{rho\_lb\_reduction} compares the interaction lower
bound in latent space with the raw series. Cross-validation inside fitting and
\code{nm\_wm\_audit(..., nonlinear = TRUE)} uses 24\,h block folds with a 6-hour embargo
gap to prevent autoregressive leakage across fold edges, while \code{fit\_metadata}
records \code{base\_met\_collinearity\_r2} and \code{nm\_wm\_rollout} tracks
\code{decode\_clamp\_fraction}; ill-conditioned mixing matrices ($\kappa > 10^6$) fall
back to the identity with a warning, and \code{nm\_jepa\_select\_donors} matches candidate
donors on overlapping calendar patch timestamps before computing similarity and weights. A
negative reduction means the split did not separate emission from weather better than raw
chemistry on that record, and a trend read from it inherits that. The same caution applies
to \code{nm\_jepa\_scm}: a large \code{pre\_rmspe} says the donor pool does not track the
treated site, and the ATT should not be quoted.

""")

passage(ZH, "world model R names and no Chronos",
        r"""\section{世界模型}\label{sec:worldmodeltheory}""",
        r"""% ============================ 4. GETTING STARTED ==============================""",
        r"""\section{世界模型}\label{sec:worldmodeltheory}
\nm{} 中的世界模型函数把去气象化当作潜状态问题，而不是对观测浓度的回归。对外是三块，共同的
前提只有一条：拟合只看干预前的记录，干预后的气象差异因此不会被当成气象响应的一部分吸收掉。

\paragraph{动作条件 JEPA。}\code{nm\_fit\_latent\_jepa} 把目标序列切成 patch，用多尺度谱/滞后
编码器编码，再学习用气象 patch 预测下一个 patch 的潜状态。气象解释不掉的部分留在新息里，
\code{nm\_detect\_jepa\_events} 把新息的阈值变成事件段。静稳窗口会被模型复现、得分低；普通
气象下的排放突增得分高——两者是在潜空间里分开的，不是在浓度空间里。
\code{nm\_jepa\_select\_donors} 用同一套潜表示在断点之前给合成控制的供体排序，
\code{nm\_jepa\_scm} 只在断点前做供体加权和逐站 GAM 气象响应。

\paragraph{可分离潜空间世界模型。}\code{nm\_fit\_world\_model} 把潜状态拆成缓变的排放坐标和
气象动作，经单调分位样条 GAM（\code{met\_head = "gam"}，也可 \code{"linear"}、
\code{"poly"}、\code{"tree"}）映射。多于一个物种时，拟合还会判断混合步骤与气象扭曲是否
可交换——\code{warp\_then\_mix} 对 \code{mix\_then\_warp}——并记录这个选择，它说的正是各
污染物的响应是否可分离。\code{nm\_wm\_normalise} 在这个潜空间里重采样气象；
\code{nm\_wm\_rollout} 在给定窗口内平移或缩放指定的气象列，按模型测到的持续性向前推，设了
\code{n\_boot} 时给出移动块自助法的区间。R 端实现为纯 R，不依赖外部深度学习运行时。

\paragraph{站点网络。}\code{nm\_fit\_multisite\_world\_model} 给每个站点各拟合一个可分离
模型，再把去气象化后的面板分解成网络共享的秩 $k$ 区域分量和站点局地残差
（\code{nm\_wm\_multisite\_decompose}、\code{nm\_wm\_local\_anomaly\_scores}、
\code{nm\_wm\_regional\_what\_if}）。秩是选择而不是估计：一个因子就是一条羽流，跨多个气团
的网络需要更多。

输出自带一份证书，而且它可能不合格：\code{nm\_wm\_normalise} 返回 \code{separability\_gain}，
其中 \code{rho\_lb\_reduction} 把潜空间的交互下界与原始序列相比。拟合与审计（支持
\code{nm\_wm\_audit(..., nonlinear = TRUE)} 检验滴定等非线性依赖）均使用带 6 小时禁带的
24 小时分块交叉验证，防止邻接折泄漏；\code{fit\_metadata} 额外记录基线与气象的共线性
\code{base\_met\_collinearity\_r2}，\code{nm\_wm\_rollout} 记录解码截断比例
\code{decode\_clamp\_fraction}；病态混合矩阵（$\kappa > 10^6$）会自动警告并回退单位阵，
\code{nm\_jepa\_select\_donors} 则按重叠日历 patch 对齐供体相似度与权重。归约值为负，说明
在这条记录上潜空间拆分并不比原始化学组分更好地分开排放与气象，从它读出的趋势继承这一点。
\code{nm\_jepa\_scm} 同理：\code{pre\_rmspe} 大，说明供体池跟不住处理站点，ATT 不该引用。

""")
