"""
Read the answers of the forms, and convert them to the units that we store.

An answer that we cannot read is never lost: we say it, and a check reports it.
"""
import math
import re
from dataclasses import dataclass
from datetime import date

from ccfatigue.intake.vocabulary.experiment_fields import (
    EXPERIMENT_FIELDS,
    FieldDefinition,
    clean_raw_value,
    get_field_dimension,
    get_visible_experiment_field_keys,
)
from ccfatigue.intake.vocabulary.specimen_fields import (
    SPECIMEN_FIELDS,
    get_visible_specimen_field_keys,
)
from ccfatigue.intake.vocabulary.unit_catalog import (
    UnitDefinition,
    convert_to_canonical,
    find_unit,
    get_canonical_unit,
)

BOOLEAN_BY_TEXT = {
    **dict.fromkeys(("yes", "y", "true", "1"), True),
    **dict.fromkeys(("no", "n", "false", "0"), False),
}

# "1,500" can be 1.5 or 1500. "12,5" and "0,125" have only one meaning.
AMBIGUOUS_NUMBER_PATTERN = re.compile(r"[+-]?[1-9]\d{0,2},\d{3}")


@dataclass
class ParsedFieldValue:
    """The answer in the unit that we store, or None if it is empty or wrong."""

    value: object = None
    is_value_invalid: bool = False
    is_unit_invalid: bool = False


def format_number(value: float) -> str:
    """Write a number for a message, with 6 digits at most."""
    return f"{value:.6g}"


def parse_form_number(raw) -> float | None:
    """Read a number. "12,5" is 12.5. Return None if it is not a number."""
    # For Python, True is also the number 1.
    if isinstance(raw, bool) or not isinstance(raw, (int, float, str)):
        return None
    if isinstance(raw, str) and raw.count(",") == 1 and "." not in raw:
        raw = raw.replace(",", ".")
    try:
        number = float(raw)
    except (ValueError, OverflowError):
        return None
    return number if math.isfinite(number) else None


def is_ambiguous_number(raw) -> bool:
    """Tell if the comma of a number can also separate the thousands."""
    return bool(AMBIGUOUS_NUMBER_PATTERN.fullmatch(str(raw).strip()))


def parse_number_list(text: str) -> list[float] | None:
    """Read numbers separated by commas, as "200, 300"."""
    numbers = [parse_form_number(part) for part in text.split(",")]
    return None if None in numbers else numbers


def parse_boolean(raw) -> bool | None:
    """Read a yes or no answer."""
    return BOOLEAN_BY_TEXT.get(str(raw).strip().lower())


def parse_date(raw) -> date | None:
    """Read a day written "2021-03-15". Return None if it does not exist."""
    try:
        return date.fromisoformat(str(raw).strip())
    except ValueError:
        return None


def parse_year_month(raw) -> date | None:
    """Read a month written "2021-03", and return its first day."""
    return parse_date(f"{str(raw).strip()}-01")


def _parse_points(raw) -> list[tuple[float, float]] | None:
    """Read a list of points (x, y)."""
    if not isinstance(raw, list):
        return None
    points = []
    for point in raw:
        if not isinstance(point, (list, tuple)) or len(point) != 2:
            return None
        x, y = (parse_form_number(coordinate) for coordinate in point)
        if x is None or y is None:
            return None
        points.append((x, y))
    return points


def _find_field_unit(
    definition: FieldDefinition, unit_text: str | None, dimension: str | None
) -> tuple[UnitDefinition | None, bool]:
    """Return the unit of an answer, and True if this unit is wrong."""
    unit_text = (unit_text or "").strip()
    if dimension is None:
        # We know the unit of the loading rate only after the control mode.
        is_number = definition.value_type in ("number", "integer")
        must_have_no_unit = is_number and definition.key != "loading_rate"
        return None, must_have_no_unit and unit_text not in ("", "-")
    if unit_text == "":
        return get_canonical_unit(dimension), False
    unit = find_unit(unit_text, dimension)
    return unit, unit is None


def parse_field_value(
    definition: FieldDefinition, field_value, dimension: str | None
) -> ParsedFieldValue:
    """
    Read an answer, and convert it to the unit that we store.

    The dimension is the one of get_field_dimension().
    """
    raw = clean_raw_value(field_value)
    if raw is None:
        return ParsedFieldValue()
    unit_text = getattr(field_value, "unit", None)
    unit, is_unit_invalid = _find_field_unit(definition, unit_text, dimension)

    def convert(number: float) -> float:
        return number if unit is None else float(convert_to_canonical(number, unit))

    if definition.value_type == "text":
        # The area density is a text with one or several numbers.
        numbers = parse_number_list(str(raw)) if unit is not None else None
        if numbers is None:
            return ParsedFieldValue(str(raw), is_unit_invalid=is_unit_invalid)
        return ParsedFieldValue(", ".join(format_number(convert(n)) for n in numbers))

    if definition.value_type in ("number", "integer"):
        value = parse_form_number(raw)
    elif definition.value_type == "point_list":
        value = _parse_points(raw)
    elif definition.value_type == "boolean":
        value = parse_boolean(raw)
    else:
        # The checks look at the choices and at the dates.
        value = str(raw)

    is_value_invalid = value is None
    if is_value_invalid or is_unit_invalid:
        return ParsedFieldValue(None, is_value_invalid, is_unit_invalid)
    if definition.value_type in ("number", "integer"):
        value = convert(value)
    elif definition.value_type == "point_list":
        value = [(convert(x), convert(y)) for x, y in value]
    return ParsedFieldValue(value)


def get_canonical_values(
    values: dict, definitions: tuple[FieldDefinition, ...], experiment_values: dict
) -> dict:
    """Return the correct answers of a form, in the units that we store."""
    canonical = {}
    for definition in definitions:
        dimension = get_field_dimension(definition, experiment_values)
        parsed = parse_field_value(definition, values.get(definition.key), dimension)
        if parsed.value is not None:
            canonical[definition.key] = parsed.value
    return canonical


def get_experiment_values(answers: dict) -> dict:
    """Return the values to use for the experiment, without the hidden fields."""
    visible_keys = get_visible_experiment_field_keys(answers)
    visible = {key: answers.get(key) for key in visible_keys}
    return get_canonical_values(visible, EXPERIMENT_FIELDS, answers)


def get_specimen_values(answers: dict, experiment_answers: dict) -> dict:
    """Return the values to use for a specimen, without the hidden fields."""
    visible_keys = get_visible_specimen_field_keys(experiment_answers)
    visible = {key: answers.get(key) for key in visible_keys}
    return get_canonical_values(visible, SPECIMEN_FIELDS, experiment_answers)
