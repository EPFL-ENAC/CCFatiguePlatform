"""Results of a quasi-static test, with or without fracture."""
from typing import Dict, List, Optional

import pandas as pd
from pydantic import BaseModel

from ccfatigue.experiment.fracture_utils import compute_fracture_energies
from ccfatigue.experiment.quasistatic_utils import (
    calc_poisson_ratio,
    calc_toughness,
    calc_young_modulus,
)
from ccfatigue.experiment.quasistatic_with_fracture_utils import compute_g_stats
from ccfatigue.models.database import Experiment, Test


class QuasiStaticTest(BaseModel):
    specimen_name: str
    specimen_id: int
    crack_displacement: List[float]
    crack_load: List[float]
    crack_length: List[float]
    displacement: Dict[str, List[float]]
    load: Dict[str, List[float]]
    strain: Dict[str, List[float]]
    stress: Dict[str, List[float]]
    toughness: Optional[float]
    initial_crack_length: Optional[float]
    young_modulus: Optional[float]
    poisson_ratio: Optional[float]
    crack_fractureenergy_mbt: List[float]
    crack_fractureenergy_mcc: List[float]
    crack_fractureenergy_ecm: List[float]
    g_init_mbt: Optional[float]
    bridginglength_mbt: Optional[float]
    g_plateau_mbt: Optional[float]
    g_init_mcc: Optional[float]
    bridginglength_mcc: Optional[float]
    g_plateau_mcc: Optional[float]
    g_init_ecm: Optional[float]
    bridginglength_ecm: Optional[float]
    g_plateau_ecm: Optional[float]


def calculate_quasi_static(
    experiment: Experiment, test: Test, measurements: pd.DataFrame
) -> QuasiStaticTest:
    """Calculate all the results of a quasi-static test from its measurements."""
    if experiment.qs_experiment_type == "fracture":
        return _calculate_with_fracture(test, measurements)
    is_bulk = (experiment.material_tested or "").lower() == "bulk adhesives"
    return _calculate_without_fracture(test, measurements, is_bulk)


def _get_column(measurements: pd.DataFrame, name: str) -> List[float]:
    """Values of a column without the empty cells. No value if it is missing."""
    if name not in measurements:
        return []
    return measurements[name].dropna().tolist()


def _calculate_with_fracture(test: Test, measurements: pd.DataFrame) -> QuasiStaticTest:
    displacement = _get_column(measurements, "u")
    load = [value / 1000 for value in _get_column(measurements, "Load")]  # N to kN

    compliance, crack_length, energies = compute_fracture_energies(
        displacement,
        load,
        _get_column(measurements, "Crack_length"),
        test.width,
        test.thickness,
        test.t or 0.0,
        test.l_prime or 0.0,
    )

    results = {}
    for method, energy in energies.items():
        g_init, bridging, plateau = compute_g_stats(compliance, energy, crack_length)
        results[f"crack_fractureenergy_{method}"] = energy
        results[f"g_init_{method}"] = g_init
        results[f"bridginglength_{method}"] = bridging
        results[f"g_plateau_{method}"] = plateau

    return QuasiStaticTest(
        specimen_name=test.specimen_name,
        specimen_id=test.sequential_number,
        crack_displacement=displacement,
        crack_load=load,
        crack_length=crack_length.tolist(),
        displacement={},
        load={},
        strain={},
        stress={},
        initial_crack_length=test.initial_crack_length,
        **results,
    )


def _calculate_without_fracture(
    test: Test, measurements: pd.DataFrame, is_bulk_adhesive: bool
) -> QuasiStaticTest:
    strain = {}
    for column in ("exx", "eyy", "exy"):
        if column in measurements:
            label = "Engineering strain" if column == "exx" else column
            strain[label] = _get_column(measurements, column)

    stress = {}
    if "Load" in measurements and test.width and test.thickness:
        area = test.width * test.thickness
        stress["Engineering stress"] = (measurements["Load"] / area).dropna().tolist()

    main_stress = stress.get("Engineering stress")
    main_strain = strain.get("Engineering strain")
    young_modulus = None
    poisson_ratio = None
    if is_bulk_adhesive:
        young_modulus = calc_young_modulus(main_stress, main_strain)
        poisson_ratio = calc_poisson_ratio(main_strain, strain.get("eyy"))

    return QuasiStaticTest(
        specimen_name=test.specimen_name,
        specimen_id=test.sequential_number,
        crack_displacement=[],
        crack_load=[],
        crack_length=[],
        displacement={"u": _get_column(measurements, "u")},
        load={"Load": _get_column(measurements, "Load")},
        strain=strain,
        stress=stress,
        toughness=calc_toughness(main_stress, main_strain),
        young_modulus=young_modulus,
        poisson_ratio=poisson_ratio,
        crack_fractureenergy_mbt=[],
        crack_fractureenergy_mcc=[],
        crack_fractureenergy_ecm=[],
    )
