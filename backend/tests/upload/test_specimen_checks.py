"""Tests of the checks of the specimen forms, and of the list of specimens."""
from datetime import date

import pytest
from table_helpers import make_values

from ccfatigue.upload.checks.specimen_checks import (
    check_specimen_list,
    run_specimen_checks,
)
from ccfatigue.upload.drafts.draft_models import SpecimenDraft

TODAY = date(2026, 6, 15)

FATIGUE_FRACTURE = make_values(
    experiment_type="FA", fa_experiment_type="fracture", date="2021-03"
)
QUASI_STATIC = make_values(experiment_type="QS", qs_experiment_type="tensile")

CORRECT_SPECIMEN = {
    "specimen_name": "S1",
    "test_date": "2021-04-02",
    "number_of_cycles": 100000,
    "maximum_load": (2.5, "kN"),
    "run_out": False,
    "width": 25,
    "thickness": 2,
    "length": 250,
    "initial_crack_length": 50,
    "t": 0,
    "l_prime": 0,
    "temperature": 23,
    "humidity": 50,
    "subset_size": 21,
    "step_size": 5,
    "measuring_points": [[0, 0], [10, 0]],
}


def check(experiment=FATIGUE_FRACTURE, **changes):
    """Check the correct specimen with some changes."""
    answers = make_values(**{**CORRECT_SPECIMEN, **changes})
    specimen = SpecimenDraft(specimen_id="s1", field_values=answers)
    return run_specimen_checks(specimen, experiment, today=TODAY)


@pytest.mark.parametrize(
    "changes",
    [
        {},
        {"test_date": "2021-03-01"},
        {"test_date": None},
        {"temperature": (300, "K")},
        {"maximum_load": -500},
        {"width": "12,5"},
        {"width": "0,125"},
    ],
)
def test_correct_specimen(changes):
    assert check(**changes) == []


@pytest.mark.parametrize(
    "key, value, code",
    [
        ("width", None, "FIELD_REQUIRED"),
        ("run_out", None, "FIELD_REQUIRED"),
        ("run_out", "maybe", "CHOICE_NOT_ALLOWED"),
        ("thickness", "thin", "NUMBER_INVALID"),
        ("measuring_points", [[0, "x"]], "NUMBER_INVALID"),
        ("temperature", (23, "mm"), "UNIT_INVALID_FOR_FIELD"),
        ("width", -5, "VALUE_NOT_POSITIVE"),
        ("step_size", 0, "VALUE_NOT_POSITIVE"),
        ("l_prime", -1, "VALUE_NEGATIVE"),
        ("number_of_cycles", 0, "VALUE_NOT_POSITIVE"),
        ("number_of_cycles", 12.7, "VALUE_NOT_INTEGER"),
        # The database cannot store it.
        ("number_of_cycles", 3e9, "VALUE_TOO_LARGE"),
        ("maximum_load", 0, "MAXIMUM_LOAD_ZERO"),
        ("humidity", 120, "HUMIDITY_OUT_OF_RANGE"),
        ("test_date", "2021-02-30", "TEST_DATE_INVALID"),
        ("test_date", "2026-06-17", "TEST_DATE_INVALID"),
    ],
)
def test_errors(key, value, code):
    [finding] = check(**{key: value})
    assert finding.code == code
    assert finding.severity == "error"
    assert finding.location.scope == "specimen"
    assert finding.location.specimen_id == "s1"
    assert finding.location.field_key == key


@pytest.mark.parametrize(
    "key, value, code",
    [
        ("temperature", 1000, "VALUE_OUT_OF_PLAUSIBLE_RANGE"),
        # 1.5 or 1500?
        ("width", "1,500", "NUMBER_AMBIGUOUS"),
        ("step_size", 30, "DIC_STEP_LARGER_THAN_SUBSET"),
        ("test_date", "2021-02-15", "TEST_DATE_BEFORE_EXPERIMENT"),
    ],
)
def test_warnings(key, value, code):
    [finding] = check(**{key: value})
    assert finding.code == code
    assert finding.severity == "warning"


def test_a_hidden_field_never_blocks():
    """Without fatigue and fracture, six fields are hidden."""
    findings = check(QUASI_STATIC, number_of_cycles=-1)
    assert {(finding.code, finding.severity) for finding in findings} == {
        ("FIELD_NOT_APPLICABLE", "warning")
    }
    assert {finding.location.field_key for finding in findings} == {
        "number_of_cycles",
        "maximum_load",
        "run_out",
        "initial_crack_length",
        "t",
        "l_prime",
    }


def make_specimens(*names):
    return [
        SpecimenDraft(specimen_id=str(i), field_values=make_values(specimen_name=name))
        for i, name in enumerate(names)
    ]


def test_there_must_be_a_specimen():
    [finding] = check_specimen_list([])
    assert finding.code == "NO_SPECIMEN"


def test_each_specimen_has_its_own_name():
    # The empty names are reported by another check.
    assert check_specimen_list(make_specimens("S1", "S2", "", None)) == []
    findings = check_specimen_list(make_specimens("S1", "S2", " s1 "))
    assert [finding.location.specimen_id for finding in findings] == ["0", "2"]
    assert findings[0].code == "SPECIMEN_NAME_DUPLICATE"
    assert "Specimens 1, 3" in findings[0].message
