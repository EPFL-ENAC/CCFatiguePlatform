"""Tests of the checks of the values of a data file."""
import pytest
from table_helpers import SPECIMEN_ID, build_table, make_values

from ccfatigue.upload.checks.measurement_checks import run_measurement_checks
from ccfatigue.upload.vocabulary.measurement_columns import MEASUREMENT_COLUMNS

FATIGUE = make_values(experiment_type="FA", fa_experiment_type="tensile")
QUASI_STATIC = make_values(experiment_type="QS", qs_experiment_type="tensile")


def check(text, experiment=None):
    table = build_table(text)[2]
    return run_measurement_checks(
        table, experiment or {}, SPECIMEN_ID, MEASUREMENT_COLUMNS
    )


def make_column(header, cells):
    """Return a file with one column. "/" separates the cells."""
    return f"{header}\n" + "\n".join(cells.split("/")) + "\n"


def test_correct_file():
    assert (
        check(
            "Load [N],N_cycles [-],exx [%],Time [s]\n"
            "100,0,0.10,0\n"
            "-100,0,-0.10,0.2\n"
            "110,1,0.11,0.3\n"
            "-105,1,-0.10,0.4\n"
            "102,2.0,0.10,0.5\n",
            FATIGUE,
        )
        == []
    )


@pytest.mark.parametrize(
    "header, cells, row, code",
    [
        ("Load [N]", "1/abc/3", 3, "VALUE_NOT_NUMERIC"),
        ("Load [N]", "1/2/inf", 4, "VALUE_NOT_FINITE"),
        ("Load [N]", "1/nan/3", 3, "VALUE_NOT_FINITE"),
        ("Load [N]", "1//3", 3, "ROW_EMPTY"),
        ("N_cycles [-]", "1/12.7/13", 3, "VALUE_NOT_INTEGER"),
        ("N_cycles [-]", "-1/2/3", 2, "VALUE_BELOW_MINIMUM"),
        ("Crack_length [mm]", "-0.5/2/3", 2, "VALUE_BELOW_MINIMUM"),
        ("Time [s]", "-2/2/3", 2, "VALUE_BELOW_MINIMUM"),
        ("N_cycles [-]", "1/5/4/6", 4, "CYCLES_DECREASE"),
        ("Crack_length [mm]", "10/11/10.5", 4, "CRACK_LENGTH_DECREASE"),
        ("Time [s]", "0/1/0.5", 4, "TIME_DECREASE"),
    ],
)
def test_errors(header, cells, row, code):
    [finding] = check(make_column(header, cells))
    assert finding.code == code
    assert finding.severity == "error"
    assert finding.location.scope == "cell"
    assert finding.location.specimen_id == SPECIMEN_ID
    assert finding.location.column_index == 0
    assert finding.location.row_number == row


@pytest.mark.parametrize(
    "header, cells, row, code",
    [
        ("Load [N]", "10/11/12/1200/13/11/10", 5, "VALUE_SPIKE"),
        ("Load [N]", "10/-11/12/-1200/13/-11/10", 5, "VALUE_SPIKE"),
        # Only the first one: the whole column has the same unit.
        ("exx [-]", "0.4/0.8/1.2", 3, "STRAIN_SUSPICIOUS_MAGNITUDE"),
        ("Load [N]", "1/2/2/2/3", 3, "ROWS_DUPLICATED"),
    ],
)
def test_warnings(header, cells, row, code):
    [finding] = check(make_column(header, cells))
    assert finding.code == code
    assert finding.severity == "warning"
    assert finding.location.row_number == row


@pytest.mark.parametrize(
    "header, cells",
    [
        # Not enough values around it to say that it is a spike
        ("Load [N]", "1/100"),
        # At the start of a test, the machine measures zero.
        ("Load [N]", "0/0.0/0.00/50/100"),
        ("exx [%]", "0.4/0.8/1.2"),
        ("Time [s]", "0/1/1.0"),
    ],
)
def test_no_false_alarm(header, cells):
    assert check(make_column(header, cells)) == []


def test_each_block_of_identical_rows_is_reported():
    findings = check("Load [N],u [mm]\n1,1\n1,1\n1,2\n3,3\n3,3\n3,3\n")
    assert [finding.message for finding in findings] == [
        "Rows 2 to 3 are identical.",
        "Rows 5 to 7 are identical.",
    ]


def test_an_empty_cell_does_not_hide_a_decrease():
    findings = check("N_cycles [-],Load [N]\n5,1\n,2\n4,3\n")
    [finding] = findings
    assert finding.location.row_number == 4
    assert "from '5' to '4'" in finding.message


def test_empty_cells():
    findings = check("Load [N],N_cycles [-],exx [-]\n1,1,0.1\n,,\n2,,0.1\n", FATIGUE)
    # The empty row is reported once, and not again for each column.
    assert [(f.code, f.location.row_number) for f in findings] == [
        ("ROW_EMPTY", 3),
        ("VALUE_EMPTY", 4),
    ]
    # This kind of test does not need the time.
    assert check("Load [N],u [mm],Time [s]\n1,1,\n2,2,1\n", QUASI_STATIC) == []


def test_one_complete_column_is_enough():
    """A quasi-static test needs a displacement or a strain, and not both."""
    assert check("Load [N],u [mm],exx [-]\n1,1,\n2,2,0.1\n", QUASI_STATIC) == []
    findings = check("Load [N],u [mm],exx [-]\n1,1,\n2,,0.1\n", QUASI_STATIC)
    assert [finding.code for finding in findings] == ["VALUE_EMPTY"] * 2


def test_the_message_shows_the_file_and_not_the_converted_value():
    [finding] = check(make_column("Time [min]", "2/1"))
    assert finding.message == (
        "'Time' goes down from '2' to '1'. It can never decrease."
    )


def test_the_decimal_mark_of_the_file_is_suggested():
    [finding] = check("Load [N];u [mm]\n1,5;1,5\nabc;2,5\n")
    assert "','" in finding.suggestion


def test_a_very_bad_file_gives_a_short_report():
    findings = check(make_column("Load [N]", "/".join(["x" * 10_000 + "y"] * 250)))
    cells = [finding for finding in findings if finding.code == "VALUE_NOT_NUMERIC"]
    assert len(cells) == 201
    assert cells[-1].location.scope == "column"
    assert cells[-1].message.startswith("250 rows have the same problem.")
    assert all(len(finding.message) < 300 for finding in findings)
    assert all(len(finding.raw_value or "") <= 60 for finding in findings)
