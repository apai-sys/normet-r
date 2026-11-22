"""Layer-2 transport results: normet-py's shapes, the R package's numbers.

The window is normet-py's GUI, and it reads the gridded receptor model, the
source-footprint inversion and the trajectory clustering as normet-py's
``analysis.transport`` dataclasses. The arithmetic that fills them is the normet R
package's (``nm_gridded_receptor_model``, ``nm_invert_source_footprints``,
``nm_cluster_trajectories``, reached through :mod:`nm._r`); this module holds the
shapes themselves, copied as they are from normet-py, so the window cannot tell the
two apart.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Any

import numpy as np
import pandas as pd

__all__ = [
    "FootprintInversionResult",
    "ReceptorGridResult",
    "TrajectoryClusterResult",
]


@dataclass
class ReceptorGridResult:
    """Output of gridded trajectory receptor models (:func:`wpscf`, :func:`wcwt`)."""

    method: str
    lon_edges: np.ndarray
    lat_edges: np.ndarray
    lon_centers: np.ndarray
    lat_centers: np.ndarray
    field: np.ndarray
    weighted: np.ndarray
    weight_matrix: np.ndarray
    exposure: np.ndarray
    count: np.ndarray
    receptor_lat: float
    receptor_lon: float
    threshold: float | None
    n_matched_trajectories: int

    def to_dataframe(self) -> pd.DataFrame:
        """Return non-empty grid cells as a long DataFrame sorted by weighted intensity."""
        rows: list[dict[str, Any]] = []
        valid_i, valid_j = np.nonzero(self.count > 0)
        for i, j in zip(valid_i, valid_j, strict=True):
            rows.append(
                {
                    "lat": float(self.lat_centers[i]),
                    "lon": float(self.lon_centers[j]),
                    "value": float(self.field[i, j]),
                    "weighted": float(self.weighted[i, j]),
                    "weight": float(self.weight_matrix[i, j]),
                    "exposure": float(self.exposure[i, j]),
                    "count": int(self.count[i, j]),
                }
            )
        cols = ["lat", "lon", "value", "weighted", "weight", "exposure", "count"]
        if not rows:
            return pd.DataFrame(columns=cols)
        return (
            pd.DataFrame(rows, columns=cols)
            .sort_values(["weighted", "exposure"], ascending=[False, False], na_position="last")
            .reset_index(drop=True)
        )


@dataclass
class FootprintInversionResult:
    """Result of regularized source-region footprint inversion (:func:`invert_source_footprints`)."""

    intercept: float
    regions: pd.DataFrame
    contributions: pd.DataFrame
    alpha: float
    r2: float
    rmse: float
    n_obs: int
    rolling_beta: pd.DataFrame | None = None


@dataclass
class TrajectoryClusterResult:
    """Result of hierarchical back-trajectory clustering (:func:`cluster_trajectories`)."""

    labels: pd.Series
    centroids: pd.DataFrame
    summary: pd.DataFrame
    tsv: pd.DataFrame
    n_clusters: int
