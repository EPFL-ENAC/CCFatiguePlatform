"""
Checks of the specimen forms, and of the list of specimens.
"""
from datetime import date, timedelta

from ccfatigue.intake.checks.form_checks import VALUE_NOT_POSITIVE, FormChecker
from ccfatigue.intake.drafts.draft_models import SpecimenDraft
from ccfatigue.intake.findings import Finding, Severity, make_finding
from ccfatigue.intake.normalizing.form_values import parse_date, parse_year_month
from ccfatigue.intake.vocabulary.check_thresholds import (
    HUMIDITY_RANGE_PERCENT,
    TEST_TEMPERATURE_PLAUSIBLE_RANGE_C,
)
from ccfatigue.intake.vocabulary.experiment_fields import get_raw_value, has_value
from ccfatigue.intake.vocabulary.specimen_fields import (
    SPECIMEN_FIELDS,
    get_required_specimen_field_keys,
    get_visible_specimen_field_keys,
)

VALUE_NOT_INTEGER = "VALUE_NOT_INTEGER"
VALUE_TOO_LARGE = "VALUE_TOO_LARGE"
MAXIMUM_LOAD_ZERO = "MAXIMUM_LOAD_ZERO"
HUMIDITY_OUT_OF_RANGE = "HUMIDITY_OUT_OF_RANGE"
DIC_STEP_LARGER_THAN_SUBSET = "DIC_STEP_LARGER_THAN_SUBSET"
TEST_DATE_INVALID = "TEST_DATE_INVALID"
TEST_DATE_BEFORE_EXPERIMENT = "TEST_DATE_BEFORE_EXPERIMENT"
NO_SPECIMEN = "NO_SPECIMEN"
SPECIMEN_NAME_DUPLICATE = "SPECIMEN_NAME_DUPLICATE"

# The largest whole number that the database accepts in this column.
MAX_NUMBER_OF_CYCLES = 2**31 - 1


def _check_number_of_cycles(form: FormChecker) -> None:
    key = "number_of_cycles"
    if key not in form.values:
        return
    cycles = form.values[key]
    got = f"(got {form.describe(key)})"
    if cycles < 1:
        form.add_error(
            key, VALUE_NOT_POSITIVE, f"The number of cycles must be at least 1 {got}."
        )
    if cycles > MAX_NUMBER_OF_CYCLES:
        form.add_error(
            key,
            VALUE_TOO_LARGE,
            f"The number of cycles cannot be more than {MAX_NUMBER_OF_CYCLES} {got}.",
        )
    if not cycles.is_integer():
        form.add_error(
            key,
            VALUE_NOT_INTEGER,
            f"The number of cycles must be a whole number {got}.",
        )


def _check_maximum_load(form: FormChecker) -> None:
    # A compression test can have a negative maximum load.
    if form.values.get("maximum_load") == 0:
        form.add_error(
            "maximum_load", MAXIMUM_LOAD_ZERO, "The maximum load cannot be 0."
        )


def _check_humidity(form: FormChecker) -> None:
    key = "humidity"
    minimum, maximum = HUMIDITY_RANGE_PERCENT
    if key in form.values and not minimum <= form.values[key] <= maximum:
        form.add_error(
            key,
            HUMIDITY_OUT_OF_RANGE,
            f"The humidity must be between {minimum:g} and {maximum:g} % "
            f"(got {form.describe(key)}).",
        )


def _check_dic_sizes(form: FormChecker) -> None:
    """DIC is digital image correlation."""
    if not {"step_size", "subset_size"} <= form.values.keys():
        return
    if form.values["step_size"] > form.values["subset_size"]:
        form.add_warning(
            "step_size",
            DIC_STEP_LARGER_THAN_SUBSET,
            f"The DIC step size ({form.describe('step_size')}) is larger than the "
            f"subset size ({form.describe('subset_size')}).",
            "The step is usually smaller than the subset: check both.",
        )


def _check_test_date(form: FormChecker, today: date) -> None:
    raw = form.get_raw("test_date")
    if raw is None:
        return
    test_date = parse_date(raw)
    # In another part of the world, it can already be tomorrow.
    if test_date is None or test_date > today + timedelta(days=1):
        form.add_error(
            "test_date",
            TEST_DATE_INVALID,
            f"'{raw}' is not a valid date. Use YYYY-MM-DD, and no date in the future.",
        )
        return
    start = parse_year_month(get_raw_value(form.experiment_answers, "date"))
    if start is not None and test_date < start:
        form.add_warning(
            "test_date",
            TEST_DATE_BEFORE_EXPERIMENT,
            f"The test date {raw} is before the start month of the experiment "
            f"({start:%Y-%m}).",
        )


def run_specimen_checks(
    specimen: SpecimenDraft, experiment_answers: dict, today: date | None = None
) -> list[Finding]:
    """Check the form of one specimen. The tests can choose the date of today."""
    form = FormChecker(
        SPECIMEN_FIELDS,
        get_visible_specimen_field_keys(experiment_answers),
        specimen.field_values,
        experiment_answers,
        specimen.specimen_id,
    )
    form.check_required(get_required_specimen_field_keys(experiment_answers))
    form.check_hidden()
    form.check_answers()
    form.check_positive(
        "width",
        "thickness",
        "length",
        "initial_crack_length",
        "subset_size",
        "step_size",
    )
    form.check_not_negative("t", "l_prime")
    form.check_usual_range(*TEST_TEMPERATURE_PLAUSIBLE_RANGE_C, "temperature")
    _check_number_of_cycles(form)
    _check_maximum_load(form)
    _check_humidity(form)
    _check_dic_sizes(form)
    _check_test_date(form, today or date.today())
    return form.findings


def check_specimen_list(specimens: list[SpecimenDraft]) -> list[Finding]:
    """There must be at least one specimen, and each needs its own name."""
    if not specimens:
        return [
            make_finding(
                NO_SPECIMEN,
                Severity.ERROR,
                "Add at least one specimen.",
                scope="draft",
            )
        ]
    # "A1" and "a1" are the same name.
    names = [
        str(get_raw_value(specimen.field_values, "specimen_name")).lower()
        if has_value(specimen.field_values, "specimen_name")
        else None
        for specimen in specimens
    ]
    positions: dict[str | None, list[str]] = {}
    for position, name in enumerate(names, start=1):
        positions.setdefault(name, []).append(str(position))
    return [
        make_finding(
            SPECIMEN_NAME_DUPLICATE,
            Severity.ERROR,
            f"Specimens {', '.join(positions[name])} have the same name.",
            scope="specimen",
            specimen_id=specimen.specimen_id,
            field_key="specimen_name",
        )
        for specimen, name in zip(specimens, names)
        # An empty name is reported as a required field.
        if name is not None and len(positions[name]) > 1
    ]
