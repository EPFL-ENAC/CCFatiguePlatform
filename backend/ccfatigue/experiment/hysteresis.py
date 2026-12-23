"""
Hysteresis loops of a fatigue test without fracture.

An ellipse is fitted on the points of each cycle. It gives the area, the
stiffness and the creep of the cycle.
"""
from typing import List, Tuple

import numpy as np
import pandas as pd
from pydantic import BaseModel

# Number of loops drawn by the test page.
DRAWN_LOOPS = 10

# A cycle is used if its maximum load is this close to the maximum load of the test.
MAXIMUM_LOAD_TOLERANCE = 0.10


class HysteresisLoop(BaseModel):
    n_cycles: List[float]
    strain: List[float]
    stress: List[float]


def poly_area(x, y):
    return 0.5 * np.abs(np.dot(x, np.roll(y, 1)) - np.dot(y, np.roll(x, 1)))


def fit_ellipse_matlab(x: np.ndarray, y: np.ndarray, num_points: int = 50):
    mean_x = np.round(x.mean(), 6)
    mean_y = np.round(y.mean(), 4)

    x0, y0 = x - mean_x, y - mean_y
    X = np.column_stack((x0**2, x0 * y0, y0**2, x0, y0))
    a_row = X.sum(axis=0) @ np.linalg.inv(X.T @ X)
    A, B, C, D, E = a_row

    phi = 0.5 * np.arctan(B / (C - A)) if abs(B) > 1e-19 else 0.0
    cos_phi, sin_phi = np.cos(phi), np.sin(phi)
    Ar = A * cos_phi**2 - B * cos_phi * sin_phi + C * sin_phi**2
    Cr = A * sin_phi**2 + B * cos_phi * sin_phi + C * cos_phi**2
    Dr = D * cos_phi - E * sin_phi
    Er = D * sin_phi + E * cos_phi

    X0r = -Dr / (2 * Ar)
    Y0r = -Er / (2 * Cr)
    F = 1 + Dr**2 / (4 * Ar) + Er**2 / (4 * Cr)
    a_len, b_len = np.sqrt(abs(F / Ar)), np.sqrt(abs(F / Cr))

    R = np.array([[cos_phi, sin_phi], [-sin_phi, cos_phi]])
    center = R @ np.array([X0r, Y0r]) + np.array([mean_x, mean_y])

    theta = np.linspace(0, 2 * np.pi, num_points)
    ex = a_len * np.cos(theta)
    ey = b_len * np.sin(theta)
    rot = (R @ np.vstack((ex, ey))).T + center

    return {
        "fit_x": rot[:, 0],
        "fit_y": rot[:, 1],
        "X0_in": center[0],
    }


def find_usable_cycles(measurements: pd.DataFrame, maximum_load: float) -> pd.Series:
    """
    Tell for each cycle if it can be used (True or False).

    A cycle is ignored if its maximum load is too far from the maximum load of
    the test, or if it has only one point.
    """
    loads = measurements.groupby("N_cycles")["Load"]
    # In a compression test, the maximum load can be negative.
    lowest, highest = sorted(
        [
            (1 - MAXIMUM_LOAD_TOLERANCE) * maximum_load,
            (1 + MAXIMUM_LOAD_TOLERANCE) * maximum_load,
        ]
    )
    return loads.max().between(lowest, highest) & (loads.size() >= 2)


def calculate_hysteresis(
    measurements: pd.DataFrame, width: float, thickness: float, maximum_load: float
) -> Tuple[pd.DataFrame, List[HysteresisLoop]]:
    """Calculate the values of each usable cycle, and the loops to draw."""
    df = measurements.assign(
        stress=measurements["Load"] / (width * thickness),
        strain=measurements["exx"],
    )
    is_usable = find_usable_cycles(df, maximum_load)
    cycles = {n: cycle for n, cycle in df.groupby("N_cycles") if is_usable[n]}
    if not cycles:
        raise ValueError(
            "No cycle can be used: the measured loads do not match the maximum load."
        )

    # Loops spread evenly over the test.
    numbers = list(cycles)
    count = min(len(numbers), DRAWN_LOOPS)
    drawn = np.round(np.linspace(0, len(numbers) - 1, count)).astype(int)
    drawn_numbers = {numbers[i] for i in drawn}

    values = []
    loops = []
    for n, cycle in cycles.items():
        ellipse = fit_ellipse_matlab(cycle["strain"].values, cycle["stress"].values)
        fit_x, fit_y = ellipse["fit_x"], ellipse["fit_y"]
        stiffness = np.polyfit(fit_x, fit_y, 1)[0]
        values.append(
            {
                "n_cycles": n,
                "hysteresis_area": round(poly_area(fit_x, fit_y), 6),
                "stiffness": round(stiffness, 6),
                "creep": round(ellipse["X0_in"], 6),
            }
        )
        if n in drawn_numbers:
            loops.append(
                HysteresisLoop(
                    n_cycles=[n] * len(fit_x),
                    strain=fit_x.tolist(),
                    stress=fit_y.tolist(),
                )
            )
    return pd.DataFrame(values), loops
