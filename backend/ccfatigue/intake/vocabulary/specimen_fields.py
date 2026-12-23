"""
Fields of the specimen form.

Which fields are shown and which are required depends on the answers of the
experiment form.
"""
from ccfatigue.intake.vocabulary.experiment_fields import (
    FieldDefinition,
    get_raw_value,
    is_fracture_test,
)

# The fields, in the order of the form.
SPECIMEN_FIELDS: tuple[FieldDefinition, ...] = (
    FieldDefinition(
        "specimen_name",
        "Specimen name",
        "Identification",
        "text",
        help_text="Name of the specimen as used in the laboratory.",
    ),
    FieldDefinition(
        "test_date",
        "Test date",
        "Identification",
        "date",
        help_text="Day the specimen was tested (YYYY-MM-DD).",
    ),
    FieldDefinition(
        "number_of_cycles",
        "Number of cycles (at failure or stop)",
        "Fatigue",
        "integer",
        dimension="count",
        help_text="Total cycles when the specimen failed or the test was stopped.",
    ),
    FieldDefinition(
        "maximum_load",
        "Maximum load",
        "Fatigue",
        "number",
        dimension="force",
        help_text="Peak force of the fatigue test (stored in N).",
    ),
    FieldDefinition(
        "run_out",
        "Run-out (test stopped without failure)",
        "Fatigue",
        "boolean",
        help_text="Yes if the specimen did not fail before the test was stopped.",
    ),
    FieldDefinition(
        "length",
        "Length",
        "Geometry",
        "number",
        dimension="length",
        help_text="Free length of the specimen (stored in mm).",
    ),
    FieldDefinition(
        "width",
        "Width",
        "Geometry",
        "number",
        dimension="length",
        help_text="Width of the specimen cross-section (stored in mm).",
    ),
    FieldDefinition(
        "thickness",
        "Thickness",
        "Geometry",
        "number",
        dimension="length",
        help_text="Thickness of the specimen cross-section (stored in mm).",
    ),
    FieldDefinition(
        "initial_crack_length",
        "Initial crack length",
        "Fracture",
        "number",
        dimension="length",
        help_text="Length of the pre-crack before the test (stored in mm).",
    ),
    FieldDefinition(
        "t",
        "t (fracture correction)",
        "Fracture",
        "number",
        dimension="length",
        help_text="Correction length t used by the fracture analysis (mm).",
    ),
    FieldDefinition(
        "l_prime",
        "L' (fracture correction)",
        "Fracture",
        "number",
        dimension="length",
        help_text="Correction length L' used by the fracture analysis (mm).",
    ),
    FieldDefinition(
        "temperature",
        "Test temperature",
        "Test conditions",
        "number",
        dimension="temperature",
        help_text="Temperature during the test (stored in °C).",
    ),
    FieldDefinition(
        "humidity",
        "Test humidity",
        "Test conditions",
        "number",
        dimension="percent",
        help_text="Relative humidity during the test, in %.",
    ),
    FieldDefinition(
        "subset_size",
        "DIC subset size",
        "DIC",
        "number",
        dimension="pixel",
        help_text="Subset size of the digital image correlation, in pixels.",
    ),
    FieldDefinition(
        "step_size",
        "DIC step size",
        "DIC",
        "number",
        dimension="pixel",
        help_text="Step size of the digital image correlation, in pixels.",
    ),
    FieldDefinition(
        "measuring_points",
        "Measuring points (list of x, y)",
        "DIC",
        "point_list",
        dimension="length",
        help_text="Positions of the virtual measuring points (stored in mm).",
    ),
)

SPECIMEN_FIELDS_BY_KEY = {field.key: field for field in SPECIMEN_FIELDS}

# Fields shown only for some experiments.
FATIGUE_KEYS = {"number_of_cycles", "maximum_load", "run_out"}
FRACTURE_KEYS = {"initial_crack_length", "t", "l_prime"}


def get_visible_specimen_field_keys(experiment_values: dict) -> set[str]:
    """Return the fields to show for this experiment."""
    hidden = set()
    if get_raw_value(experiment_values, "experiment_type") != "FA":
        hidden |= FATIGUE_KEYS
    if not is_fracture_test(experiment_values):
        hidden |= FRACTURE_KEYS
    return SPECIMEN_FIELDS_BY_KEY.keys() - hidden


def get_required_specimen_field_keys(experiment_values: dict) -> set[str]:
    """Return the fields that must be filled, because the calculations use them."""
    required = {"specimen_name", "width", "thickness"}
    if get_raw_value(experiment_values, "experiment_type") == "FA":
        required |= FATIGUE_KEYS
    if is_fracture_test(experiment_values):
        required.add("initial_crack_length")
    return required
