"""
Checks of the experiment form.
"""
import math
import re
from datetime import date

from ccfatigue.upload.checks.form_checks import FormChecker
from ccfatigue.upload.findings import Finding
from ccfatigue.upload.normalizing.form_values import (
    parse_form_number,
    parse_number_list,
    parse_year_month,
)
from ccfatigue.upload.vocabulary.check_thresholds import (
    CURING_TEMPERATURE_PLAUSIBLE_RANGE_C,
    FREQUENCY_PLAUSIBLE_MAX_HZ,
    MAX_PLY_ANGLE_DEGREES,
    MIN_YEAR,
    PRESSURE_PLAUSIBLE_MAX_BAR,
)
from ccfatigue.upload.vocabulary.experiment_fields import (
    EXPERIMENT_FIELDS,
    get_required_experiment_field_keys,
    get_visible_experiment_field_keys,
    is_aggregated,
)

DATE_INVALID = "DATE_INVALID"
EMAIL_INVALID = "EMAIL_INVALID"
RATE_OR_FREQUENCY_REQUIRED = "RATE_OR_FREQUENCY_REQUIRED"
FIBER_VOLUME_RATIO_OUT_OF_RANGE = "FIBER_VOLUME_RATIO_OUT_OF_RANGE"
R_RATIO_INVALID = "R_RATIO_INVALID"
R_RATIO_VS_TEST_TYPE = "R_RATIO_VS_TEST_TYPE"
AGGREGATED_LOADING_TYPE = "AGGREGATED_LOADING_TYPE"
AREA_DENSITY_INVALID = "AREA_DENSITY_INVALID"
STACKING_SEQUENCE_UNREADABLE = "STACKING_SEQUENCE_UNREADABLE"
DOI_FORMAT = "DOI_FORMAT"

# Simple on purpose: only a real email can prove that an address works.
EMAIL_PATTERN = re.compile(r"[^@\s]+@[^@\s]+\.[^@\s]+")

DOI_PATTERN = re.compile(r"10\.\d{4,9}/\S+")

# "[0/90/45]", "[0/90/45]s", "[0/90]2" or "[0/90]2s", without spaces.
BRACKETS_PATTERN = re.compile(r"\[(.*)\]\d*(?:s\d*)?", re.IGNORECASE)


def _check_email(form: FormChecker) -> None:
    raw = form.get_raw("uploader_email")
    if raw is not None and not EMAIL_PATTERN.fullmatch(str(raw)):
        form.add_error(
            "uploader_email",
            EMAIL_INVALID,
            "This is not an email address.",
            "Write it as name@example.org.",
        )


def _check_date(form: FormChecker, today: date) -> None:
    """The month must exist, and it cannot be in the future."""
    raw = form.get_raw("date")
    if raw is None:
        return
    month = parse_year_month(raw)
    if month is None or not date(MIN_YEAR, 1, 1) <= month <= today:
        form.add_error(
            "date",
            DATE_INVALID,
            f"The start month must exist, between 01/{MIN_YEAR} and this month. "
            "Use MM/YYYY.",
        )


def _check_rate_or_frequency(form: FormChecker) -> None:
    """A fatigue test needs one of the two."""
    if (
        form.get_raw("experiment_type") == "FA"
        and form.get_raw("fatigue_frequency") is None
        and form.get_raw("loading_rate") is None
    ):
        form.add_error(
            "fatigue_frequency",
            RATE_OR_FREQUENCY_REQUIRED,
            "A fatigue test needs a frequency or a loading rate.",
        )


def _check_fiber_volume_ratio(form: FormChecker) -> None:
    key = "laminates_and_assemblies_fiber_volume_ratio"
    if key in form.values and not 0 < form.values[key] < 1:
        form.add_error(
            key,
            FIBER_VOLUME_RATIO_OUT_OF_RANGE,
            "The fiber volume ratio must be between 0 and 1 "
            f"(got {form.describe(key)}).",
            "Give a ratio with the unit [-], or a percentage with [%].",
        )


def get_usual_r_ratio(test_type: str | None, r_ratio: float) -> str | None:
    """Return the usual R ratios of a test, or None if this one is usual."""
    if test_type == "tensile" and not 0 <= r_ratio < 1:
        return "0 ≤ R < 1"
    if test_type == "compressive" and not r_ratio > 1:
        return "R > 1"
    return None


def _check_r_ratio(form: FormChecker) -> None:
    """The R ratio is the minimum load divided by the maximum load."""
    key = "fatigue_r_ratio"
    if key not in form.values:
        return
    r_ratio = form.values[key]
    test_type = form.get_raw("fa_experiment_type")
    if math.isclose(r_ratio, 1):
        form.add_error(
            key, R_RATIO_INVALID, "An R ratio of 1 means that the load never changes."
        )
        return
    expected = get_usual_r_ratio(test_type, r_ratio)
    if expected is None:
        return
    form.add_warning(
        key,
        R_RATIO_VS_TEST_TYPE,
        f"An R ratio of {form.describe(key)} is unusual for a {test_type} test "
        f"(expected {expected}).",
        "Check the R ratio and the fatigue test type.",
    )


def _check_loading_of_aggregated_data(form: FormChecker) -> None:
    """One maximum stress describes a whole test only if it never changes."""
    key = "fatigue_loading_type_flt"
    if is_aggregated(form.answers) and form.get_raw(key) not in (None, "CA"):
        form.add_warning(
            key,
            AGGREGATED_LOADING_TYPE,
            "Aggregated data have one maximum stress for each specimen, so the "
            "amplitude is usually constant.",
            "Check the fatigue loading type.",
        )


def _check_area_density(form: FormChecker) -> None:
    key = "material_type_area_density"
    raw = form.get_raw(key)
    if raw is None:
        return
    numbers = parse_number_list(str(raw))
    if numbers is None or min(numbers) <= 0:
        form.add_error(
            key,
            AREA_DENSITY_INVALID,
            f"'{raw}' is not a valid area density.",
            "Give one or more positive numbers separated by commas, as '200, 300'.",
        )


def is_stacking_sequence(text: str) -> bool:
    """Tell if a text is a list of angles, as "[0/90/45]s" or "0, 90, ±45"."""
    text = "".join(text.split())
    match = BRACKETS_PATTERN.fullmatch(text)
    plies = re.split("[/,]", match[1] if match else text)
    angles = [
        parse_form_number(ply.removeprefix("±").removeprefix("+-")) for ply in plies
    ]
    return all(
        angle is not None and abs(angle) <= MAX_PLY_ANGLE_DEGREES for angle in angles
    )


def _check_stacking_sequence(form: FormChecker) -> None:
    key = "laminates_and_assemblies_stacking_sequence"
    raw = form.get_raw(key)
    if raw is not None and not is_stacking_sequence(str(raw)):
        form.add_warning(
            key,
            STACKING_SEQUENCE_UNREADABLE,
            f"The stacking sequence '{raw}' could not be read as ply angles.",
            "Write it like [0/90/45]s, [0, 90, 45] or 0/90/±45.",
        )


def _check_doi(form: FormChecker) -> None:
    raw = form.get_raw("publication_doi")
    if raw is not None and not DOI_PATTERN.fullmatch(str(raw)):
        form.add_warning(
            "publication_doi",
            DOI_FORMAT,
            f"'{raw}' does not look like a DOI.",
            "A DOI starts with '10.', as 10.1016/j.compstruct.2020.112345 "
            "(without 'https://doi.org/').",
        )


def run_experiment_checks(answers: dict, today: date | None = None) -> list[Finding]:
    """Check the experiment form. The tests can choose the date of today."""
    form = FormChecker(
        EXPERIMENT_FIELDS, get_visible_experiment_field_keys(answers), answers, answers
    )
    # The frequency and the loading rate have their own check.
    form.check_required(
        get_required_experiment_field_keys(answers)
        - {"loading_rate", "fatigue_frequency"}
    )
    form.check_hidden()
    form.check_answers()
    _check_email(form)
    _check_date(form, today or date.today())
    _check_rate_or_frequency(form)
    form.check_positive("loading_rate", "fatigue_frequency")
    form.check_not_negative(
        "curing_time",
        "curing_pressure",
        "postcuring_time",
        "postcuring_pressure",
        "glue_curing_time",
        "glue_curing_pressure",
    )
    form.check_usual_range(
        *CURING_TEMPERATURE_PLAUSIBLE_RANGE_C,
        "curing_temperature",
        "postcuring_temperature",
        "glue_curing_temperature",
    )
    form.check_usual_maximum(
        PRESSURE_PLAUSIBLE_MAX_BAR,
        "curing_pressure",
        "postcuring_pressure",
        "glue_curing_pressure",
    )
    form.check_usual_maximum(FREQUENCY_PLAUSIBLE_MAX_HZ, "fatigue_frequency")
    _check_fiber_volume_ratio(form)
    _check_r_ratio(form)
    _check_loading_of_aggregated_data(form)
    _check_area_density(form)
    _check_stacking_sequence(form)
    _check_doi(form)
    return form.findings
