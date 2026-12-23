"""
Fracture energy G of a cracked specimen, used by the fatigue tests and the
quasi-static tests.

Three methods are used: MBT (modified beam theory), MCC (modified compliance
calibration) and ECM (experimental compliance method).
"""
from typing import Dict, List, Tuple

import numpy as np
from scipy.optimize import curve_fit


def fit_func(x, a, b):
    """Straight line, used by curve_fit."""
    return a * x + b


def fit_crack_length(compliance: np.ndarray, crack_length: List[float]) -> np.ndarray:
    """Fit compliance = a * length^m, then get the length of each point from it."""

    def power_law(x, a, m):
        return a * x**m

    (a_fit, m_fit), _ = curve_fit(
        power_law, np.asarray(crack_length), compliance, maxfev=2000
    )
    return (compliance / a_fit) ** (1 / m_fit)


def compute_factors(
    displacement: np.ndarray, crack_length: np.ndarray, t: float, l_prime: float
) -> Tuple[np.ndarray, np.ndarray]:
    """Correction factors F and N."""
    F = (
        1
        - 3 / 10 * (displacement / crack_length) ** 2
        - 3 / 2 * ((displacement * t) / crack_length**2)
    )
    N = (
        1
        - (l_prime / crack_length) ** 3
        - 9
        / 8
        * (1 - (l_prime / crack_length) ** 2)
        * (displacement * t)
        / crack_length**2
        - 9 / 35 * (displacement / crack_length) ** 2
    )
    return F, N


def compute_g_mbt(compliance, displacement, load, crack_length, F, N, width):
    """Modified beam theory."""
    (a, b), _ = curve_fit(fit_func, crack_length, (compliance / N) ** (1 / 3))
    delta = abs(b / a)
    return (
        (3 * load * displacement) / (2 * width * (crack_length + delta)) * F / N * 1e6
    )


def compute_g_mcc(compliance, load, crack_length, F, N, width, thickness):
    """Modified compliance calibration."""
    (A1, _), _ = curve_fit(
        fit_func, (compliance / N) ** (1 / 3), crack_length / thickness
    )
    return (
        (3 * load**2 * (compliance / N) ** (2 / 3))
        / (2 * A1 * width * thickness)
        * F
        * 1e6
    )


def compute_g_ecm(compliance, displacement, load, crack_length, F, N, width):
    """Experimental compliance method."""
    (m, _), _ = curve_fit(
        fit_func,
        np.log(crack_length) / np.log(10),
        np.log(compliance / N) / np.log(10),
    )
    return (m * load * displacement) / (2 * width * crack_length) * F / N * 1e6


def compute_fracture_energies(
    displacement: List[float],
    load: List[float],
    crack_length: List[float],
    width: float,
    thickness: float,
    t: float,
    l_prime: float,
) -> Tuple[np.ndarray, np.ndarray, Dict[str, List[float]]]:
    """Return the compliance, the fitted crack length, and G for each method."""
    u, P = np.asarray(displacement), np.asarray(load)
    C = u / P
    a = fit_crack_length(C, crack_length)
    F, N = compute_factors(u, a, t, l_prime)
    energies = {
        "mbt": compute_g_mbt(C, u, P, a, F, N, width).tolist(),
        "mcc": compute_g_mcc(C, P, a, F, N, width, thickness).tolist(),
        "ecm": compute_g_ecm(C, u, P, a, F, N, width).tolist(),
    }
    return C, a, energies
