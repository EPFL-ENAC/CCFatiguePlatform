"""
Answers of the dropdown fields.

When the database accepts only some values, we read them from the database
models. The two lists are then always the same.
"""
from dataclasses import dataclass

from ccfatigue.models.database import Experiment


@dataclass(frozen=True)
class Option:
    """One answer: the value that we store, and the text shown in the form."""

    value: str
    label: str


def get_database_options(column_name: str, **labels: str) -> tuple[Option, ...]:
    """Return the values accepted by a column. The label is the value by default."""
    values = Experiment.__table__.columns[column_name].type.enums
    return tuple(Option(value, labels.get(value, value)) for value in values)


def get_options(*values: str) -> tuple[Option, ...]:
    """Return options whose label is the value itself."""
    return tuple(Option(value, value) for value in values)


EXPERIMENT_TYPES = get_database_options(
    "experiment_type", FA="Fatigue", QS="Quasi-static", OT="Other test"
)

DATA_LEVELS = get_database_options(
    "data_level",
    measurements="Measurements of each specimen",
    aggregated="Aggregated data: only the final values",
)

# "fracture" also starts the fracture calculations.
FA_EXPERIMENT_TYPES = tuple(
    Option(value, value.capitalize())
    for value in ("tensile", "compressive", "shear", "bending", "fracture")
)
QS_EXPERIMENT_TYPES = FA_EXPERIMENT_TYPES
OT_EXPERIMENT_TYPES = get_options("DMA", "DSC", "Fire", "Other")

FRACTURE_MODES = get_database_options("fracture_mode_fm")

# The database writes this value with a small "c".
CONTROL_MODES = get_database_options(
    "control_mode", **{"Strain controlled": "Strain Controlled"}
)

FATIGUE_LOADING_TYPES = get_database_options(
    "fatigue_loading_type_flt",
    CA="Constant amplitude",
    VA="Variable amplitude",
    BL="Block loading",
)

MATERIALS_TESTED = get_options(
    "Laminates", "Bulk adhesives", "Adhesive joints", "Other polymers"
)
