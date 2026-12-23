"""Results of a fatigue test, with or without fracture."""
from typing import List, Optional

import numpy as np
import pandas as pd
from pydantic import BaseModel

from ccfatigue.experiment.fatigue_utils import apply_iqr_filter, apply_spike_filter
from ccfatigue.experiment.fatigue_with_fracture_utils import (
    compute_da_dn,
    find_best_paris_fit,
    find_fit_limit,
)
from ccfatigue.experiment.fracture_utils import compute_fracture_energies
from ccfatigue.experiment.hysteresis import HysteresisLoop, calculate_hysteresis
from ccfatigue.models.database import Experiment, Test


class FatigueTest(BaseModel):
    specimen_id: int
    specimen_name: str
    total_dissipated_energy: Optional[float] = None
    run_out: bool
    hysteresis_loops: List[HysteresisLoop]
    n_cycles: List[float]
    creep: List[float]
    hysteresis_area: List[float]
    stiffness: List[float]
    stress_at_failure: Optional[float] = None
    strain_at_failure: Optional[float] = None
    n_fail: int | None
    warning_messages: bool
    crack_displacement: List[float]
    crack_load: List[float]
    crack_length: List[float]
    crack_n_cycles: List[float]
    da_dN: Optional[List[float]] = None
    G_MBT: Optional[List[float]] = None
    G_MCC: Optional[List[float]] = None
    G_ECM: Optional[List[float]] = None
    c_paris_mbt: float | None
    m_paris_mbt: float | None
    G_th_mbt: float | None
    c_paris_mcc: float | None
    m_paris_mcc: float | None
    G_th_mcc: float | None
    c_paris_ecm: float | None
    m_paris_ecm: float | None
    G_th_ecm: float | None


def calculate_fatigue(
    experiment: Experiment, test: Test, measurements: pd.DataFrame
) -> FatigueTest:
    """Calculate all the results of a fatigue test from its measurements."""
    if experiment.fa_experiment_type == "fracture":
        return _calculate_with_fracture(test, measurements)
    return _calculate_without_fracture(test, measurements)


def _calculate_with_fracture(test: Test, measurements: pd.DataFrame) -> FatigueTest:
    load = (measurements["Load"] / 1000).tolist()  # N to kN
    displacement = measurements["u"].tolist()
    n_cycles = measurements["N_cycles"].tolist()

    _, crack_length, energies = compute_fracture_energies(
        displacement,
        load,
        measurements["Crack_length"].tolist(),
        test.width,
        test.thickness,
        test.t or 0.0,
        test.l_prime or 0.0,
    )
    da_dn = compute_da_dn(crack_length, n_cycles)

    paris = {}
    for method, energy in energies.items():
        m, c, _ = find_best_paris_fit(energy, da_dn)
        g_th, _ = find_fit_limit(energy, da_dn)
        paris[f"m_paris_{method}"] = m
        paris[f"c_paris_{method}"] = c
        paris[f"G_th_{method}"] = g_th

    return FatigueTest(
        specimen_id=test.sequential_number,
        specimen_name=test.specimen_name or test.sequential_number,
        run_out=test.run_out,
        hysteresis_loops=[],
        n_cycles=n_cycles,
        creep=[],
        hysteresis_area=[],
        stiffness=[],
        n_fail=test.number_of_cycles,
        warning_messages=False,
        crack_displacement=displacement,
        crack_load=load,
        crack_length=crack_length.tolist(),
        crack_n_cycles=n_cycles,
        da_dN=da_dn,
        G_MBT=energies["mbt"],
        G_MCC=energies["mcc"],
        G_ECM=energies["ecm"],
        **paris,
    )


def _calculate_without_fracture(test: Test, measurements: pd.DataFrame) -> FatigueTest:
    specimen_name = test.specimen_name or test.sequential_number
    cycles, loops = calculate_hysteresis(
        measurements, test.width, test.thickness, test.maximum_load
    )
    cycles = cycles.fillna(0)

    # Remove the abnormal peaks: first on the whole test, then between neighbours.
    has_spikes = False
    for field in ["creep", "hysteresis_area", "stiffness"]:
        cycles[field], _ = apply_iqr_filter(cycles, field, specimen_name)
        cycles[field], changed = apply_spike_filter(cycles, field, specimen_name)
        has_spikes = has_spikes or changed

    return FatigueTest(
        specimen_id=test.sequential_number,
        specimen_name=specimen_name,
        run_out=test.run_out,
        hysteresis_loops=loops,
        n_cycles=cycles["n_cycles"].tolist(),
        creep=cycles["creep"].tolist(),
        hysteresis_area=cycles["hysteresis_area"].tolist(),
        stiffness=cycles["stiffness"].tolist(),
        total_dissipated_energy=np.sum(cycles["hysteresis_area"]),
        stress_at_failure=test.maximum_load / (test.width * test.thickness),
        strain_at_failure=cycles["creep"].iloc[-1],
        n_fail=test.number_of_cycles,
        warning_messages=has_spikes,
        crack_displacement=[],
        crack_load=[],
        crack_length=[],
        crack_n_cycles=[],
        da_dN=[],
        G_MBT=[],
        G_MCC=[],
        G_ECM=[],
    )
