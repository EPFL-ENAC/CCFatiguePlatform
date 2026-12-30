"""
Fields of the experiment form.

Which fields are shown and which are required depends on the other answers. The
answers are given as {field key: value}, where a value can be a FieldValue.
"""
from dataclasses import dataclass
from typing import Literal

from ccfatigue.upload.vocabulary.field_options import (
    CONTROL_MODES,
    DATA_LEVELS,
    EXPERIMENT_TYPES,
    FA_EXPERIMENT_TYPES,
    FATIGUE_LOADING_TYPES,
    FRACTURE_MODES,
    MATERIALS_TESTED,
    OT_EXPERIMENT_TYPES,
    QS_EXPERIMENT_TYPES,
    Option,
)

ValueType = Literal[
    "text",
    "number",
    "integer",
    "choice",
    "boolean",
    "year_month",
    "date",
    "point_list",
]


@dataclass(frozen=True)
class FieldDefinition:
    """One field of a form."""

    key: str  # name of the database column
    label: str  # name shown in the form
    section: str  # part of the form
    value_type: ValueType
    dimension: str | None = None  # kind of unit, see unit_catalog.py
    options: tuple[Option, ...] | None = None  # answers of a "choice" field
    help_text: str = ""


# The fields, in the order of the form.
EXPERIMENT_FIELDS: tuple[FieldDefinition, ...] = (
    FieldDefinition(
        "laboratory",
        "Laboratory",
        "General",
        "text",
        help_text="Name of the laboratory where the tests were done.",
    ),
    # Both names together are the column "researcher" of the database.
    FieldDefinition(
        "researcher_first_name",
        "Researcher first name",
        "General",
        "text",
        help_text="First name of the researcher who did the experiments.",
    ),
    FieldDefinition(
        "researcher_last_name",
        "Researcher last name",
        "General",
        "text",
        help_text="Last name of the researcher who did the experiments.",
    ),
    # Stored with the submission, and not with the experiment, which is public.
    FieldDefinition(
        "uploader_email",
        "Your email",
        "General",
        "text",
        help_text="To write to you about this upload. Only the admins can see it.",
    ),
    FieldDefinition(
        "date",
        "Start month of the experiment",
        "General",
        "year_month",
        help_text="Month the experimental campaign started.",
    ),
    FieldDefinition(
        "experiment_type",
        "Experiment type",
        "General",
        "choice",
        options=EXPERIMENT_TYPES,
        help_text="Fatigue, quasi-static or another kind of test.",
    ),
    FieldDefinition(
        "fa_experiment_type",
        "Fatigue test type",
        "General",
        "choice",
        options=FA_EXPERIMENT_TYPES,
        help_text="Kind of fatigue loading; 'Fracture' enables crack analysis.",
    ),
    FieldDefinition(
        "data_level",
        "Kind of data",
        "General",
        "choice",
        options=DATA_LEVELS,
        help_text="Aggregated data are one file for all the specimens, with the final "
        "values of each one: for example the maximum stress and the number of cycles, "
        "or the strength and the Young's modulus. Empty means measurements.",
    ),
    FieldDefinition(
        "qs_experiment_type",
        "Quasi-static test type",
        "General",
        "choice",
        options=QS_EXPERIMENT_TYPES,
        help_text="Kind of quasi-static loading; 'Fracture' enables crack analysis.",
    ),
    FieldDefinition(
        "ot_experiment_type",
        "Other test type",
        "General",
        "choice",
        options=OT_EXPERIMENT_TYPES,
        help_text="Kind of test when it is neither fatigue nor quasi-static.",
    ),
    FieldDefinition(
        "ot_add_info",
        "Other test description",
        "General",
        "text",
        help_text="Describe the test when the type is 'Other'.",
    ),
    FieldDefinition(
        "fracture_mode_fm",
        "Fracture mode",
        "General",
        "choice",
        options=FRACTURE_MODES,
        help_text="Crack opening mode of the fracture test.",
    ),
    FieldDefinition(
        "fm_add_info",
        "Fracture mode notes",
        "General",
        "text",
        help_text="Any extra information about the fracture mode.",
    ),
    FieldDefinition(
        "control_mode",
        "Control mode",
        "General",
        "choice",
        options=CONTROL_MODES,
        help_text="Quantity controlled by the testing machine.",
    ),
    FieldDefinition(
        "fatigue_loading_type_flt",
        "Fatigue loading type",
        "General",
        "choice",
        options=FATIGUE_LOADING_TYPES,
        help_text="How the load amplitude varies during the fatigue test.",
    ),
    FieldDefinition(
        "flt_add_info",
        "Fatigue loading description",
        "General",
        "text",
        help_text="Describe the loading when the type is 'Other'.",
    ),
    FieldDefinition(
        "measuring_equipment",
        "Measuring equipment",
        "General",
        "text",
        help_text="Machine, load cell, extensometer, DIC system...",
    ),
    FieldDefinition(
        "loading_rate",
        "Loading rate",
        "General",
        "number",
        help_text=(
            "Its unit follows the control mode: stored in kN/s (load), "
            "mm/min (displacement) or 1/min (strain)."
        ),
    ),
    FieldDefinition(
        "publication_doi",
        "DOI",
        "Publication",
        "text",
        help_text="DOI of the publication, e.g. 10.1016/j.compstruct.2020.112345.",
    ),
    FieldDefinition(
        "material_tested",
        "Material tested",
        "Material",
        "choice",
        options=MATERIALS_TESTED,
        help_text="Family of material tested.",
    ),
    FieldDefinition(
        "material_type_sample_type",
        "Sample type (standard/shape)",
        "Material",
        "text",
        help_text="Standard followed or shape of the samples.",
    ),
    FieldDefinition(
        "sample_type_add_info",
        "Sample type notes",
        "Material",
        "text",
        help_text="Any extra information about the samples.",
    ),
    FieldDefinition(
        "other_polymers_add_info",
        "Polymer description",
        "Material",
        "text",
        help_text="Describe the polymer when the material is 'Other polymers'.",
    ),
    FieldDefinition(
        "material_type_fiber_material",
        "Fiber material",
        "Material",
        "text",
        help_text="For example carbon, glass, flax.",
    ),
    FieldDefinition(
        "material_type_fiber_form",
        "Fiber form",
        "Material",
        "text",
        help_text="For example UD, woven, non-crimp fabric.",
    ),
    FieldDefinition(
        "material_type_area_density",
        "Area density",
        "Material",
        "text",
        dimension="area_density",
        help_text="One or more numbers separated by commas, e.g. '200, 300'.",
    ),
    FieldDefinition(
        "material_type_resin",
        "Resin",
        "Material",
        "text",
        help_text="Resin used in the material.",
    ),
    FieldDefinition(
        "material_type_hardener",
        "Hardener",
        "Material",
        "text",
        help_text="Hardener used with the resin.",
    ),
    FieldDefinition(
        "material_type_mixing_ratio",
        "Mixing ratio",
        "Material",
        "text",
        help_text="Resin to hardener mixing ratio, as written by the supplier.",
    ),
    FieldDefinition(
        "curing_time",
        "Curing time",
        "Curing",
        "number",
        dimension="duration_minutes",
        help_text="Duration of the curing cycle (stored in minutes).",
    ),
    FieldDefinition(
        "curing_temperature",
        "Curing temperature",
        "Curing",
        "number",
        dimension="temperature",
        help_text="Temperature of the curing cycle (stored in °C).",
    ),
    FieldDefinition(
        "curing_pressure",
        "Curing pressure",
        "Curing",
        "number",
        dimension="pressure",
        help_text="Pressure of the curing cycle (stored in bar).",
    ),
    FieldDefinition(
        "postcuring_time",
        "Post-curing time",
        "Curing",
        "number",
        dimension="duration_minutes",
        help_text="Duration of the post-curing cycle (stored in minutes).",
    ),
    FieldDefinition(
        "postcuring_temperature",
        "Post-curing temperature",
        "Curing",
        "number",
        dimension="temperature",
        help_text="Temperature of the post-curing cycle (stored in °C).",
    ),
    FieldDefinition(
        "postcuring_pressure",
        "Post-curing pressure",
        "Curing",
        "number",
        dimension="pressure",
        help_text="Pressure of the post-curing cycle (stored in bar).",
    ),
    FieldDefinition(
        "glue",
        "Glue",
        "Curing",
        "text",
        help_text="Adhesive used in the joint.",
    ),
    FieldDefinition(
        "glue_curing_time",
        "Glue curing time",
        "Curing",
        "number",
        dimension="duration_minutes",
        help_text="Duration of the glue curing (stored in minutes).",
    ),
    FieldDefinition(
        "glue_curing_temperature",
        "Glue curing temperature",
        "Curing",
        "number",
        dimension="temperature",
        help_text="Temperature of the glue curing (stored in °C).",
    ),
    FieldDefinition(
        "glue_curing_pressure",
        "Glue curing pressure",
        "Curing",
        "number",
        dimension="pressure",
        help_text="Pressure of the glue curing (stored in bar).",
    ),
    FieldDefinition(
        "laminates_and_assemblies_stacking_sequence",
        "Stacking sequence",
        "Laminates and assemblies",
        "text",
        help_text="Ply angles, e.g. [0/90/45]s or [0, 90, 45].",
    ),
    FieldDefinition(
        "laminates_and_assemblies_fiber_volume_ratio",
        "Fiber volume ratio",
        "Laminates and assemblies",
        "number",
        dimension="ratio",
        help_text="Between 0 and 1 with unit [-], or a percentage with unit [%].",
    ),
    FieldDefinition(
        "fatigue_r_ratio",
        "R ratio",
        "Fatigue",
        "number",
        help_text="Minimum load divided by maximum load (no unit).",
    ),
    FieldDefinition(
        "fatigue_frequency",
        "Frequency",
        "Fatigue",
        "number",
        dimension="frequency",
        help_text="Loading frequency of the fatigue test (stored in Hz).",
    ),
)

EXPERIMENT_FIELDS_BY_KEY = {field.key: field for field in EXPERIMENT_FIELDS}

# The unit of the loading rate depends on what the machine controls.
LOADING_RATE_DIMENSION_BY_CONTROL_MODE = {
    "Load Controlled": "force_rate",
    "Displacement Controlled": "displacement_rate",
    "Strain controlled": "strain_rate",
}

# Fields shown only for some experiments.
FATIGUE_KEYS = {
    "fa_experiment_type",
    "fatigue_loading_type_flt",
    "flt_add_info",
    "fatigue_r_ratio",
    "fatigue_frequency",
}
OTHER_TEST_KEYS = {"ot_experiment_type", "ot_add_info"}
FRACTURE_KEYS = {"fracture_mode_fm", "fm_add_info"}
FIBER_KEYS = {
    "material_type_fiber_material",
    "material_type_fiber_form",
    "material_type_area_density",
}
GLUE_KEYS = {
    "glue",
    "glue_curing_time",
    "glue_curing_temperature",
    "glue_curing_pressure",
}
LAMINATE_KEYS = {
    "laminates_and_assemblies_stacking_sequence",
    "laminates_and_assemblies_fiber_volume_ratio",
}

# Fields required for every experiment.
ALWAYS_REQUIRED_KEYS = {
    "laboratory",
    "researcher_first_name",
    "researcher_last_name",
    "uploader_email",
    "date",
    "experiment_type",
    "control_mode",
    "material_tested",
    "material_type_sample_type",
}


def clean_raw_value(item):
    """Return the value without spaces around it, or None if it is empty."""
    value = getattr(item, "value", item)
    if isinstance(value, str):
        value = value.strip()
    # False and 0 are real answers.
    return None if value in ("", []) else value


def get_raw_value(values: dict, key: str):
    """Return the answer given to a field, or None if there is none."""
    return clean_raw_value(values.get(key))


def has_value(values: dict, key: str) -> bool:
    """Tell if a field has an answer."""
    return get_raw_value(values, key) is not None


def is_fracture_test(experiment_values: dict) -> bool:
    """
    Tell if this is a fracture test.

    Only the test type of the chosen experiment type counts: the other one can
    still hold an old answer, that the form does not show any more.
    """
    experiment_type = get_raw_value(experiment_values, "experiment_type")
    if experiment_type not in ("FA", "QS"):
        return False
    test_type_key = f"{experiment_type.lower()}_experiment_type"
    return get_raw_value(experiment_values, test_type_key) == "fracture"


# The types of experiment that accept aggregated data.
AGGREGATED_TYPES = ("FA", "QS")


def is_aggregated(experiment_values: dict) -> bool:
    """Tell if there is one file with the final values of all the specimens."""
    return (
        get_raw_value(experiment_values, "experiment_type") in AGGREGATED_TYPES
        and not is_fracture_test(experiment_values)
        and get_raw_value(experiment_values, "data_level") == "aggregated"
    )


def get_field_dimension(
    definition: FieldDefinition, experiment_values: dict
) -> str | None:
    """Return the kind of unit of a field, or None if it has none or is unknown."""
    if definition.key == "loading_rate":
        control_mode = get_raw_value(experiment_values, "control_mode")
        return LOADING_RATE_DIMENSION_BY_CONTROL_MODE.get(str(control_mode))
    return definition.dimension


def get_visible_experiment_field_keys(values: dict) -> set[str]:
    """Return the fields to show: all of them, except those that make no sense."""
    experiment_type = get_raw_value(values, "experiment_type")
    material = get_raw_value(values, "material_tested")
    hidden = set()
    if experiment_type != "FA":
        hidden |= FATIGUE_KEYS
    if experiment_type != "QS":
        hidden.add("qs_experiment_type")
    if experiment_type != "OT":
        hidden |= OTHER_TEST_KEYS
    if not is_fracture_test(values):
        hidden |= FRACTURE_KEYS
    if is_fracture_test(values) or experiment_type not in AGGREGATED_TYPES:
        # The results of a crack are curves, not a few final values.
        hidden.add("data_level")
    if is_aggregated(values):
        # Each specimen has its own R ratio, in the file.
        hidden.add("fatigue_r_ratio")
    if material != "Other polymers":
        hidden.add("other_polymers_add_info")
    if material == "Bulk adhesives":
        hidden |= FIBER_KEYS
    if material != "Adhesive joints":
        hidden |= GLUE_KEYS
    if material not in ("Laminates", "Adhesive joints"):
        hidden |= LAMINATE_KEYS
    return EXPERIMENT_FIELDS_BY_KEY.keys() - hidden


def get_required_experiment_field_keys(values: dict) -> set[str]:
    """Return the fields that must be filled."""
    experiment_type = get_raw_value(values, "experiment_type")
    required = set(ALWAYS_REQUIRED_KEYS)
    if experiment_type == "FA":
        required |= {
            "fa_experiment_type",
            "fatigue_loading_type_flt",
        }
        if not is_aggregated(values):
            required.add("fatigue_r_ratio")
        if get_raw_value(values, "fatigue_loading_type_flt") == "Other":
            required.add("flt_add_info")
        # One of the two is enough: each is required while the other is empty.
        if not has_value(values, "fatigue_frequency"):
            required.add("loading_rate")
        if not has_value(values, "loading_rate"):
            required.add("fatigue_frequency")
    if experiment_type == "QS":
        required.add("qs_experiment_type")
    if experiment_type == "OT":
        required.add("ot_experiment_type")
        if get_raw_value(values, "ot_experiment_type") == "Other":
            required.add("ot_add_info")
    if is_fracture_test(values):
        required.add("fracture_mode_fm")
    if get_raw_value(values, "material_tested") == "Other polymers":
        required.add("other_polymers_add_info")
    return required
