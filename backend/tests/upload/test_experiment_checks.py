"""Tests of the checks of the experiment form."""
from datetime import date

import pytest
from table_helpers import make_values

from ccfatigue.upload.checks.experiment_checks import (
    is_stacking_sequence,
    run_experiment_checks,
)

TODAY = date(2026, 6, 15)

CORRECT_EXPERIMENT = {
    "laboratory": "CCLab",
    "researcher_first_name": "Ada",
    "researcher_last_name": "Lovelace",
    "uploader_email": "ada@example.org",
    "date": "2021-03",
    "experiment_type": "FA",
    "fa_experiment_type": "tensile",
    "control_mode": "Load Controlled",
    "fatigue_loading_type_flt": "CA",
    "material_tested": "Laminates",
    "material_type_sample_type": "ASTM D3479",
    "fatigue_r_ratio": 0.1,
    "fatigue_frequency": 5,
    "laminates_and_assemblies_fiber_volume_ratio": 0.55,
    "laminates_and_assemblies_stacking_sequence": "[0/90/±45]s",
    "material_type_area_density": "200, 300",
    "publication_doi": "10.1016/j.compstruct.2020.112345",
    "curing_time": (2, "h"),
    "curing_temperature": 120,
    "curing_pressure": 0,
}
FIBER_RATIO = "laminates_and_assemblies_fiber_volume_ratio"


def check(**changes):
    """Check the correct experiment with some changes."""
    return run_experiment_checks(
        make_values(**{**CORRECT_EXPERIMENT, **changes}), today=TODAY
    )


@pytest.mark.parametrize(
    "changes",
    [
        {},
        # This month is not in the future.
        {"date": "2026-06"},
        {"fatigue_frequency": None, "loading_rate": (1, "N/s")},
        {FIBER_RATIO: (55, "%")},
        {"fa_experiment_type": "compressive", "fatigue_r_ratio": 10},
        {"fa_experiment_type": "bending", "fatigue_r_ratio": -1},
        {"material_type_area_density": "450"},
    ],
)
def test_correct_experiment(changes):
    assert check(**changes) == []


@pytest.mark.parametrize(
    "key, value, code",
    [
        ("laboratory", None, "FIELD_REQUIRED"),
        ("laboratory", "  ", "FIELD_REQUIRED"),
        ("uploader_email", None, "FIELD_REQUIRED"),
        ("uploader_email", "ada.example.org", "EMAIL_INVALID"),
        ("uploader_email", "ada@example.org, x@example.org", "EMAIL_INVALID"),
        # The database writes "Strain controlled".
        ("control_mode", "Strain Controlled", "CHOICE_NOT_ALLOWED"),
        ("control_mode", ["Load Controlled"], "CHOICE_NOT_ALLOWED"),
        ("curing_temperature", "hot", "NUMBER_INVALID"),
        ("curing_time", (2, "kN"), "UNIT_INVALID_FOR_FIELD"),
        ("fatigue_r_ratio", (0.1, "kN"), "UNIT_INVALID_FOR_FIELD"),
        # The machine controls the load, not the displacement.
        ("loading_rate", (2, "mm/min"), "UNIT_INVALID_FOR_FIELD"),
        ("date", "2020-99", "DATE_INVALID"),
        ("date", "1900-01", "DATE_INVALID"),
        ("date", "2026-07", "DATE_INVALID"),
        ("date", "March", "DATE_INVALID"),
        ("fatigue_frequency", None, "RATE_OR_FREQUENCY_REQUIRED"),
        ("fatigue_frequency", 0, "VALUE_NOT_POSITIVE"),
        ("curing_pressure", -1, "VALUE_NEGATIVE"),
        (FIBER_RATIO, 55, "FIBER_VOLUME_RATIO_OUT_OF_RANGE"),
        (FIBER_RATIO, 1, "FIBER_VOLUME_RATIO_OUT_OF_RANGE"),
        ("fatigue_r_ratio", 1, "R_RATIO_INVALID"),
        ("material_type_area_density", "heavy", "AREA_DENSITY_INVALID"),
        ("material_type_area_density", "200, -5", "AREA_DENSITY_INVALID"),
    ],
)
def test_errors(key, value, code):
    [finding] = check(**{key: value})
    assert finding.code == code
    assert finding.severity == "error"
    assert finding.location.scope == "experiment"
    assert finding.location.field_key == key


@pytest.mark.parametrize(
    "key, value, code",
    [
        ("curing_temperature", 900, "VALUE_OUT_OF_PLAUSIBLE_RANGE"),
        ("curing_temperature", -60, "VALUE_OUT_OF_PLAUSIBLE_RANGE"),
        ("curing_pressure", 500, "VALUE_OUT_OF_PLAUSIBLE_RANGE"),
        ("fatigue_frequency", 200, "VALUE_OUT_OF_PLAUSIBLE_RANGE"),
        ("fatigue_r_ratio", -1, "R_RATIO_VS_TEST_TYPE"),
        ("fa_experiment_type", "compressive", "R_RATIO_VS_TEST_TYPE"),
        (
            "laminates_and_assemblies_stacking_sequence",
            "quasi-isotropic",
            "STACKING_SEQUENCE_UNREADABLE",
        ),
        ("publication_doi", "https://doi.org/10.1016/abc", "DOI_FORMAT"),
    ],
)
def test_warnings(key, value, code):
    [finding] = check(**{key: value})
    assert finding.code == code
    assert finding.severity == "warning"


def test_a_hidden_field_never_blocks():
    """The user cannot correct a field that the page does not show."""
    findings = check(glue_curing_time=("wrong", "kN"), qs_experiment_type="wrong")
    assert {(f.code, f.severity, f.location.field_key) for f in findings} == {
        ("FIELD_NOT_APPLICABLE", "warning", "glue_curing_time"),
        ("FIELD_NOT_APPLICABLE", "warning", "qs_experiment_type"),
    }


def test_the_message_shows_the_value_that_we_store():
    [finding] = check(curing_temperature=(1000, "K"))
    assert "726.85 °C" in finding.message
    assert "between -50 and 500" in finding.message
    # As written by the user
    assert finding.raw_value == "1000"


def test_the_allowed_values_are_suggested():
    [finding] = check(control_mode="?")
    assert "Strain controlled" in finding.suggestion
    [finding] = check(curing_time=(2, "kN"))
    assert finding.suggestion == "Allowed units: min, s, h."


@pytest.mark.parametrize(
    "text, expected",
    [
        ("[0/90/45]s", True),
        ("[0, 90, -45]", True),
        ("0/90/±45", True),
        ("[0/90/+-45] 2 S", True),
        ("[0/90]2", True),
        ("[0/90/120]", False),
        ("[0/nan]", False),
        ("[]", False),
        ("unidirectional", False),
        # This text took minutes with a less careful search.
        ("[0]" + "1" * 100_000 + "x", False),
    ],
    ids=lambda value: str(value)[:20],
)
def test_stacking_sequence(text, expected):
    assert is_stacking_sequence(text) == expected
