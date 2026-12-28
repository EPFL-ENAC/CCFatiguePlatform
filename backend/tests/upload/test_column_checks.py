"""Tests of the checks of the columns of a data file."""
import pytest
from table_helpers import SPECIMEN_ID, build_table, make_values

from ccfatigue.upload.checks.column_checks import check_file_attached, run_column_checks
from ccfatigue.upload.drafts.draft_models import ColumnOverride
from ccfatigue.upload.vocabulary.measurement_columns import MEASUREMENT_COLUMNS

QUASI_STATIC = make_values(experiment_type="QS", qs_experiment_type="tensile")
FATIGUE = make_values(experiment_type="FA", fa_experiment_type="tensile")


def check(headers, experiment=QUASI_STATIC, overrides=None):
    """Check a file that has these headers, and one row of numbers."""
    row = ",".join("1" for _ in headers.split(","))
    raw_table, columns, _ = build_table(f"{headers}\n{row}\n", overrides)
    return run_column_checks(
        columns, raw_table, experiment, SPECIMEN_ID, MEASUREMENT_COLUMNS
    )


@pytest.mark.parametrize(
    "headers, experiment",
    [
        ("Load [N],u [mm]", QUASI_STATIC),
        # A strain is as good as a displacement.
        ("Load [N],exx [-]", QUASI_STATIC),
        ("Load [N],N_cycles [-],exx [-]", FATIGUE),
        # The type of test is not chosen yet.
        ("Time [s]", {}),
    ],
)
def test_correct_columns(headers, experiment):
    assert check(headers, experiment) == []


@pytest.mark.parametrize(
    "header, code, severity",
    [
        ("", "HEADER_EMPTY", "error"),
        ("Tiem [s]", "COLUMN_NAME_UNKNOWN", "warning"),
        ("Specimen_name", "COLUMN_KNOWN_BUT_IGNORED", "info"),
        ("Time", "UNIT_MISSING", "error"),
        ("Time [parsec]", "UNIT_UNKNOWN", "error"),
        ("Time [mm]", "UNIT_WRONG_DIMENSION", "error"),
        ("Time [min]", "UNIT_CONVERTED", "info"),
    ],
)
def test_problem_of_one_column(header, code, severity):
    [finding] = check(f"Load [N],u [mm],{header}")
    assert (finding.code, finding.severity) == (code, severity)
    assert finding.location.scope == "column"
    assert finding.location.specimen_id == SPECIMEN_ID
    assert finding.location.column_index == 2


def test_suggestions():
    [finding] = check("Load [N],u [mm],Tiem [s]")
    assert finding.suggestion == "Did you mean 'Time'?"
    [finding] = check("Load [N],u [mm],Time")
    assert finding.suggestion == "Allowed units: [s], [ms], [min], [h]."


def test_the_conversion_is_explained():
    [finding] = check("Load [kN],u [mm]")
    assert finding.message == "Load converted from kN to N (×1000)."


def test_an_empty_column_without_name_is_accepted():
    raw_table, columns, _ = build_table("Load [N],,u [mm]\n1,,2\n")
    assert (
        run_column_checks(
            columns, raw_table, QUASI_STATIC, SPECIMEN_ID, MEASUREMENT_COLUMNS
        )
        == []
    )


def test_two_columns_with_the_same_meaning():
    findings = check("Load [N],Force [kN],u [mm]")
    assert [finding.code for finding in findings] == ["COLUMN_DUPLICATE_CONCEPT"] * 2
    assert [finding.location.column_index for finding in findings] == [0, 1]
    assert "Columns 1, 2" in findings[0].message


def test_missing_columns():
    findings = check("Load [N]", FATIGUE)
    assert [finding.code for finding in findings] == ["REQUIRED_COLUMN_MISSING"] * 2
    assert findings[0].location.scope == "specimen"
    assert findings[0].location.field_key == "data_file"
    [finding] = check("Load [N]", QUASI_STATIC)
    assert "'Axial strain' or 'Displacement'" in finding.message


@pytest.mark.parametrize("header", ["Load", "Load [mm]", "Load [parsec]"])
def test_a_column_with_a_wrong_unit_is_not_missing(header):
    """One mistake gives one error."""
    [finding] = check(f"{header},u [mm]")
    assert finding.code.startswith("UNIT_")


def test_a_column_ignored_by_the_user_is_missing():
    overrides = {0: ColumnOverride(is_ignored=True)}
    [finding] = check("Load [N],u [mm]", overrides=overrides)
    assert finding.code == "REQUIRED_COLUMN_MISSING"


@pytest.mark.parametrize(
    "experiment, control_mode, codes",
    [
        (QUASI_STATIC, "Displacement Controlled", ["CONTROL_MODE_COLUMN_MISSING"]),
        (QUASI_STATIC, "Strain controlled", []),
        # An answer that cannot be read is reported by the check of the form.
        (QUASI_STATIC, ["Load Controlled"], []),
        # This column is already required: one error is enough.
        (
            make_values(experiment_type="QS", qs_experiment_type="fracture"),
            "Displacement Controlled",
            ["REQUIRED_COLUMN_MISSING"] * 2,
        ),
    ],
)
def test_column_of_the_control_mode(experiment, control_mode, codes):
    experiment = {**experiment, **make_values(control_mode=control_mode)}
    findings = check("Load [N],exx [-]", experiment)
    assert [finding.code for finding in findings] == codes


def test_a_missing_column_of_the_control_mode_does_not_block():
    """The published test of Mannino (2023) has the strain, not the displacement."""
    experiment = {**QUASI_STATIC, **make_values(control_mode="Displacement Controlled")}
    [finding] = check("Load [N],exx [-]", experiment)
    assert finding.severity == "warning"


def test_each_specimen_needs_a_file():
    assert check_file_attached(SPECIMEN_ID, is_attached=True) == []
    [finding] = check_file_attached(SPECIMEN_ID, is_attached=False)
    assert finding.code == "FILE_MISSING"
    assert finding.location.field_key == "data_file"
