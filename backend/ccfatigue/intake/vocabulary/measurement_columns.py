"""
Columns that a data file can contain, and those that each kind of test needs.
"""
import unicodedata
from dataclasses import dataclass

from ccfatigue.intake.vocabulary.experiment_fields import (
    get_raw_value,
    is_fracture_test,
)


@dataclass(frozen=True)
class MeasurementColumn:
    """One kind of column."""

    key: str  # name used by the calculations
    label: str  # name shown to the user
    description: str
    dimension: str  # kind of unit, see unit_catalog.py
    synonyms: tuple[str, ...]  # names accepted in a file
    is_integer: bool = False
    must_never_decrease: bool = False
    minimum_value: float | None = None  # in the unit that we store


MEASUREMENT_COLUMNS: tuple[MeasurementColumn, ...] = (
    MeasurementColumn(
        "Load",
        "Load",
        "Force measured by the load cell.",
        "force",
        ("load", "force", "f", "axial force", "axial load"),
    ),
    MeasurementColumn(
        "u",
        "Displacement",
        "Axial displacement (crosshead or extensometer).",
        "length",
        (
            "u",
            "displacement",
            "disp",
            "extension",
            "stroke",
            "crosshead",
            "crosshead displacement",
            "axial displacement",
        ),
    ),
    MeasurementColumn(
        "v",
        "Transverse displacement",
        "Displacement perpendicular to the load.",
        "length",
        ("v", "transverse displacement", "lateral displacement"),
    ),
    MeasurementColumn(
        "exx",
        "Axial strain",
        "Strain along the loading direction.",
        "strain",
        (
            "exx",
            "strain",
            "axial strain",
            "longitudinal strain",
            "eps_xx",
            "epsilon_xx",
        ),
    ),
    MeasurementColumn(
        "eyy",
        "Transverse strain",
        "Strain perpendicular to the load.",
        "strain",
        ("eyy", "transverse strain", "lateral strain", "eps_yy", "epsilon_yy"),
    ),
    MeasurementColumn(
        "exy",
        "Shear strain",
        "In-plane shear strain.",
        "strain",
        ("exy", "shear strain", "gamma_xy", "eps_xy", "epsilon_xy"),
    ),
    MeasurementColumn(
        "Crack_length",
        "Crack length",
        "Length of the crack (fracture tests).",
        "length",
        ("crack_length", "crack length", "crack", "a"),
        must_never_decrease=True,
        minimum_value=0.0,
    ),
    MeasurementColumn(
        "N_cycles",
        "Number of cycles",
        "Cycle counter of the fatigue test.",
        "count",
        ("n_cycles", "cycles", "cycle", "cycle count", "number of cycles", "n"),
        is_integer=True,
        must_never_decrease=True,
        minimum_value=0.0,
    ),
    MeasurementColumn(
        "Time",
        "Time",
        "Time since the start of the test.",
        "time",
        ("time", "t", "elapsed time"),
        must_never_decrease=True,
        minimum_value=0.0,
    ),
)

MEASUREMENT_COLUMNS_BY_KEY = {column.key: column for column in MEASUREMENT_COLUMNS}

# Columns of the old files that are now fields of the form: they are ignored.
KNOWN_IGNORED_COLUMN_NAMES = (
    "Specimen_name",
    "Specimen name",
    "Test_Date",
    "Test date",
)

# The column that the machine controls.
CONTROL_MODE_COLUMN = {
    "Load Controlled": "Load",
    "Displacement Controlled": "u",
    "Strain controlled": "exx",
}


def normalize_column_name(name: str) -> str:
    """
    Keep only the letters and digits, in lowercase and without accents.

    "Crack_length", "crack length" and "CRACK-LENGTH" become "cracklength".
    """
    # NFKD separates an accent from its letter, so that isalnum() drops it.
    decomposed = unicodedata.normalize("NFKD", name.lower())
    return "".join(character for character in decomposed if character.isalnum())


def get_required_column_groups(experiment_values: dict) -> list[set[str]]:
    """
    Return the columns that the calculations need for this kind of test.

    The file must contain at least one column of each group.
    """
    experiment_type = get_raw_value(experiment_values, "experiment_type")
    is_fracture = is_fracture_test(experiment_values)
    if experiment_type == "FA" and is_fracture:
        return [{"Load"}, {"N_cycles"}, {"Crack_length"}, {"u"}]
    if experiment_type == "FA":
        return [{"Load"}, {"N_cycles"}, {"exx"}]
    if experiment_type == "QS" and is_fracture:
        return [{"Load"}, {"u"}, {"Crack_length"}]
    if experiment_type == "QS":
        return [{"Load"}, {"u", "exx"}]
    if experiment_type == "OT":
        return [{"Load"}]
    # The experiment type is not chosen yet.
    return []


def get_not_applicable_column_keys(experiment_values: dict) -> set[str]:
    """Return the columns that make no sense for this kind of test."""
    experiment_type = get_raw_value(experiment_values, "experiment_type")
    not_applicable = set()
    # We cannot know before the type is chosen.
    if experiment_type and not is_fracture_test(experiment_values):
        not_applicable.add("Crack_length")
    if experiment_type == "QS":
        not_applicable.add("N_cycles")
    return not_applicable
