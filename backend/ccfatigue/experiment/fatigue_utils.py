"""Filters that remove the abnormal peaks, for the fatigue tests without fracture."""
import math
from statistics import median
from typing import List, Sequence, Tuple

import numpy as np
import pandas as pd
from pandas.core.frame import DataFrame

# ---------------------------------------------------------------------------
# Global & local outlier filters
# ---------------------------------------------------------------------------


def smooth_spikes(data: List[float], threshold: float = 0.05) -> List[float]:
    """Suppress single‑point spikes using a 5‑sample sliding window.

    The logic is identical to the original implementation: if the
    *middle* point of a 5‑sample window deviates more than *threshold*
    from the average of the two immediate neighbours on either side, it
    gets replaced by that average.

    Parameters
    ----------
    data : list[float]
        Input numeric sequence.
    threshold : float, optional
        Relative deviation tolerated before considering a sample a spike.
    """
    smoothed = data.copy()
    for i in range(2, len(data) - 2):
        v0, v1, v2, v3, v4 = data[i - 2 : i + 3]
        m1, m2 = (v0 + v1) / 2, (v3 + v4) / 2
        avg = (m1 + m2) / 2

        if avg == 0:  # avoid div‑by‑zero
            continue
        if abs(m1 - m2) / avg < threshold and abs(v2 - avg) / avg > threshold:
            smoothed[i] = avg
    return smoothed


def apply_spike_filter(
    df: DataFrame, field: str, specimen_name: str
) -> Tuple[List[float], bool]:
    """Apply ``smooth_spikes`` to *df[field]* and report changes."""
    original = df[field].tolist()
    filtered = smooth_spikes(original)
    changed = original != filtered
    if changed:
        print(
            f"[Spike Filter] '{specimen_name}' – '{field}' modified in "
            f"{sum(o != f for o, f in zip(original, filtered))} points"
        )
    return filtered, changed


# ---------------------------------------------------------------------------
# IQR‑based global outlier filter
# ---------------------------------------------------------------------------


def smooth_iqr(data: Sequence[float], k: float = 1.5) -> List[float]:
    """Replace global outliers with the median of nearby non‑outliers."""

    if not data:
        return list(data)

    q1, q3 = np.percentile(data, [25, 75])
    iqr = q3 - q1
    lower, upper = q1 - k * iqr, q3 + k * iqr

    filtered = list(data)
    for i, value in enumerate(data):
        if not (lower <= value <= upper) and math.isfinite(value):
            # up to 2 neighbours either side within the fence
            neighbours = [
                data[j]
                for j in range(max(0, i - 2), min(len(data), i + 3))
                if j != i and lower <= data[j] <= upper and math.isfinite(data[j])
            ]
            if neighbours:
                filtered[i] = median(neighbours)
    return filtered


def apply_iqr_filter(
    df: pd.DataFrame, field: str, specimen_name: str, k: float = 1.5
) -> Tuple[List[float], bool]:
    """Apply IQR filtering and log how many points changed."""
    original = df[field].tolist()
    filtered = smooth_iqr(original, k=k)
    changed = original != filtered
    if changed:
        print(
            f"[IQR Filter] '{specimen_name}' – '{field}' modified in "
            f"{sum(o != f for o, f in zip(original, filtered))} points"
        )
    return filtered, changed
