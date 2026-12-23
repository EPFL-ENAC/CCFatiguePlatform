"""Plateau of the fracture energy, for the quasi-static tests with fracture."""
import math
from typing import List, Tuple

import numpy as np


def find_plateau_start(
    crack_length: List[float],
    fracture_energy: List[float],
    threshold: float = 40.0,
) -> float:
    """Return first *a* where |dG/da| < *threshold* (J/m²·mm⁻¹)."""
    if len(crack_length) < 2:
        return math.nan

    a_arr = np.asarray(crack_length)
    G_arr = np.asarray(fracture_energy)

    derivative = np.gradient(G_arr, a_arr)
    candidates = np.where((a_arr > a_arr[0]) & (np.abs(derivative) < threshold))[0]
    return a_arr[candidates[0]] if candidates.size else math.nan


def compute_g_stats(
    compliance: np.ndarray,
    fracture_energy: List[float],
    crack_length_fitted: np.ndarray,
    threshold: float = 10.0,
) -> Tuple[float, float, float]:
    """Return g_init, bridging length, g_plateau as defined in the notebook."""
    G_arr = np.asarray(fracture_energy)

    # g_init = G where compliance exceeds its mean by 1 %
    linear_c = compliance[:5].mean()
    idx_thr = np.where(compliance >= linear_c * 1.01)[0]
    g_init = float(G_arr[idx_thr[0]]) if idx_thr.size else math.nan

    # bridging length
    bridge = find_plateau_start(
        crack_length_fitted.tolist(), fracture_energy, threshold
    )

    # g_plateau = average G beyond bridging length
    if math.isnan(bridge):
        g_plateau = math.nan
    else:
        mask = crack_length_fitted >= bridge
        g_plateau = float(G_arr[mask].mean()) if mask.any() else math.nan

    return g_init, bridge, g_plateau
