"""Tests of the reading of the answers of the forms."""
from datetime import date

import pytest

from ccfatigue.intake.drafts.draft_models import FieldValue
from ccfatigue.intake.normalizing.form_values import (
    get_canonical_values,
    is_ambiguous_number,
    parse_boolean,
    parse_date,
    parse_field_value,
    parse_form_number,
    parse_number_list,
    parse_year_month,
)
from ccfatigue.intake.vocabulary.experiment_fields import (
    EXPERIMENT_FIELDS,
    EXPERIMENT_FIELDS_BY_KEY,
    get_field_dimension,
)
from ccfatigue.intake.vocabulary.specimen_fields import SPECIMEN_FIELDS_BY_KEY
from table_helpers import make_values

FIELDS = {**EXPERIMENT_FIELDS_BY_KEY, **SPECIMEN_FIELDS_BY_KEY}


@pytest.mark.parametrize(
    "raw, number",
    [(12.5, 12.5), (3, 3), ("12,5", 12.5), (" 7 ", 7), ("1e3", 1000), (0, 0)],
)
def test_numbers(raw, number):
    assert parse_form_number(raw) == number


@pytest.mark.parametrize(
    "raw",
    ["abc", "", "1,2,3", "inf", "1e999", 10**400, True, None, [1], float("nan")],
)
def test_not_a_number(raw):
    assert parse_form_number(raw) is None


@pytest.mark.parametrize(
    "raw, is_ambiguous",
    [
        ("1,500", True),
        (" -20,000 ", True),
        ("12,5", False),
        ("0,125", False),
        ("1.500", False),
        ("1500,250", False),
        (1500, False),
    ],
)
def test_ambiguous_number(raw, is_ambiguous):
    assert is_ambiguous_number(raw) is is_ambiguous


def test_number_list():
    assert parse_number_list("200, 300") == [200, 300]
    assert parse_number_list("200, x") is None
    assert parse_number_list("200,") is None


@pytest.mark.parametrize(
    "raw, answer",
    [(True, True), ("Yes", True), (1, True), (" no ", False), (0, False), ("?", None)],
)
def test_boolean(raw, answer):
    assert parse_boolean(raw) is answer


def test_dates():
    assert parse_date(" 2021-03-15 ") == date(2021, 3, 15)
    assert parse_year_month("2021-03") == date(2021, 3, 1)
    # These dates do not exist.
    assert parse_date("2021-02-30") is None
    assert parse_year_month("2020-99") is None
    for wrong in ("03/2021", "", None, 202103):
        assert parse_date(wrong) is None
        assert parse_year_month(wrong) is None


@pytest.mark.parametrize(
    "key, value, unit, expected",
    [
        ("width", "2,5", "cm", 25),
        # Without unit, the answer is in the unit that we store.
        ("width", 4, None, 4),
        ("width", "  ", "cm", None),
        ("laminates_and_assemblies_fiber_volume_ratio", 55, "%", 0.55),
        ("fatigue_r_ratio", 0.1, "-", 0.1),
        ("run_out", "yes", None, True),
        ("run_out", "no", None, False),
        ("laboratory", " CCLab ", None, "CCLab"),
        # A text with numbers
        ("material_type_area_density", "0.2, 0.3", "kg/m²", "200, 300"),
        ("material_type_area_density", "heavy", None, "heavy"),
        ("measuring_points", [[1, "2"]], "cm", [(10, 20)]),
        # Without control mode, we do not know the unit of the loading rate.
        ("loading_rate", 2, "N/s", 2),
    ],
)
def test_correct_or_empty_answer(key, value, unit, expected):
    field = FIELDS[key]
    parsed = parse_field_value(
        field, FieldValue(value=value, unit=unit), get_field_dimension(field, {})
    )
    if isinstance(expected, float):
        expected = pytest.approx(expected)
    assert parsed.value == expected
    assert not parsed.is_value_invalid
    assert not parsed.is_unit_invalid


@pytest.mark.parametrize(
    "key, value, unit, is_value_invalid, is_unit_invalid",
    [
        ("width", "wide", "mm", True, False),
        ("width", 4, "kN", False, True),
        ("width", "wide", "kN", True, True),
        ("fatigue_r_ratio", 0.1, "kN", False, True),
        ("run_out", "maybe", None, True, False),
        ("measuring_points", [[1]], None, True, False),
        ("measuring_points", [[1, "x"]], None, True, False),
        ("measuring_points", "1, 2", None, True, False),
    ],
)
def test_wrong_answer(key, value, unit, is_value_invalid, is_unit_invalid):
    field = FIELDS[key]
    parsed = parse_field_value(
        field, FieldValue(value=value, unit=unit), field.dimension
    )
    assert parsed.value is None
    assert parsed.is_value_invalid == is_value_invalid
    assert parsed.is_unit_invalid == is_unit_invalid


def test_the_loading_rate_is_converted_when_we_know_the_control_mode():
    values = make_values(control_mode="Load Controlled", loading_rate=(2, "N/s"))
    canonical = get_canonical_values(values, EXPERIMENT_FIELDS, values)
    assert canonical["loading_rate"] == pytest.approx(0.002)


def test_only_the_correct_answers_are_returned():
    values = make_values(
        experiment_type="FA",
        curing_time=(2, "h"),
        curing_pressure="high",
        laboratory="  ",
    )
    canonical = get_canonical_values(values, EXPERIMENT_FIELDS, values)
    assert canonical == {"experiment_type": "FA", "curing_time": 120}
