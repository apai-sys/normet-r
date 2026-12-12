"""The window's ``normet``: normet-py's interface, run on the normet R package.

The window's modules are normet-py's GUI, and they import ``normet`` as that GUI does.
This package answers those imports:

- what the window draws and reads with is normet-py's own Python, copied as it is
  (``tools/vendor_py_gui.py``): the figure style (``style``, ``figstyle``), the
  plotting functions, table reading (``io.tables``), trajectory joins, the SCM
  diagnostics and bands' arithmetic, the agent's readings;
- every analysis is the R package's: :mod:`._r` calls ``nm_build_model``,
  ``nm_normalise``, ``nm_decompose``, ``nm_rolling``, ``nm_pdp``, the walk-forward
  cross-validation (``nm_cv_score``), the trend tests
  (``nm_trend``, ``nm_trend_breaks``), the uncertainty decomposition
  (``nm_decompose_uncertainty``), the SCM estimators, the fetchers and the
  trajectory functions through ``Rscript`` (:mod:`normet_r_gui._rpc`) and hands back
  what normet-py's functions hand back -- the same tables, indexed and named the same
  way, the trend and uncertainty results in normet-py's own dataclasses
  (:mod:`.analysis.trend`, :mod:`.analysis.uncertainty`) -- so the window cannot
  tell the two apart.

A model is an :class:`._r.RModel`: the R model saved in the session's folder, with its
backend and features.
"""

from __future__ import annotations

import re
from typing import Any

from . import figstyle, style  # noqa: F401 - the window imports them from here
from .analysis import (  # noqa: F401
    FootprintInversionResult,
    ReceptorGridResult,
    TrajectoryClusterResult,
    TrendBreaks,
    TrendResult,
    TrendSlope,
    TrendTest,
    infer_seasonal_period,
)
from ._r import (  # noqa: F401
    RModel,
    add_met_physics_features,
    anomaly_scores,
    audit_diurnal_eiv,
    audit_thermal_mediation,
    build_footprint_matrix,
    build_model,
    build_trajectory_features,
    calibrate_met_errors,
    cluster_trajectories,
    counterfactual_separability_audit,
    cv_score,
    decompose,
    decompose_uncertainty,
    detect_events,
    detect_trend_breaks,
    diagnose_normalisation,
    dml_normalise,
    fetch_era5_timeseries,
    fetch_gdas1,
    fetch_openmeteo_timeseries,
    fetch_ukaq_measurements,
    fuse_latent_blh,
    gdas1_filenames,
    generate_html_report,
    gridded_receptor_model,
    hindsight_episode_counterfactual,
    invert_multisite_footprints,
    invert_source_footprints,
    list_ukaq_stations,
    load_source_regions,
    long_term_series,
    make_run,
    ml_predict,
    modStats,
    normalise,
    normalise_ox_invariant,
    normalise_path_conditional,
    normalise_regime_conditioned,
    normalise_tracer_ratio,
    ox_conservation_error,
    pdp,
    prepare_data,
    read_trajectory_endpoints,
    rolling,
    run_back_trajectories,
    shapley_interactions,
    simex_deweather,
    trajectory_endpoint_weights,
    trend,
    wcwt,
    wpscf,
)
from .io.trajectory import TRAJ_QC_SUFFIXES, is_trajectory_qc_column  # noqa: F401
from .plotting import (  # noqa: F401
    cycle_profiles,
    decomposition_stack,
    normalise_plot,
    pdp_grid,
    plot_bayesian_scm,
    plot_footprint_inversion,
    plot_receptor_grid,
    plot_trajectory_clusters,
    polar_plot,
    pollution_rose,
    scm_dashboard,
    time_series_plot,
    wind_rose,
)
from .causal import (  # noqa: F401 - normet-py's readings reach them at the top level
    PreTrend,
    deweathered_scm,
    pre_trend_test,
    scm_ascm,
    scm_diagnostics,
    sdid,
    transport_adjusted_scm,
)

#: A rolling result's window columns: window_01, window_02, ... (R's names, normet-py's).
_WINDOW_COLUMN = re.compile(r"window_\d+")


def window_column(i: int, total: int) -> str:
    """The column of window *i* (counted from 1) of *total*, as nm_rolling names it:
    ``window_01``, ..., padded to the width of *total* (two digits at least)."""
    return f"window_{i:0{max(2, len(str(total)))}d}"


def window_columns(df: Any) -> list[str]:
    """The window columns of a rolling result, in the windows' order."""
    return [c for c in df.columns if isinstance(c, str) and _WINDOW_COLUMN.fullmatch(c)]


def __getattr__(name: str) -> Any:
    # The version is the R package's, asked of R the first time it is wanted.
    if name == "__version__":
        from ._r import r_version

        return r_version()
    if name == "datasets":
        # Not ``from . import datasets``: its fromlist asks this function again.
        import importlib

        return importlib.import_module(f"{__name__}.datasets")
    raise AttributeError(name)
