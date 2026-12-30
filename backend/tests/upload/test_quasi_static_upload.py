"""Tests of the upload of aggregated quasi-static data, from the file to the database."""
import pytest
from table_helpers import make_values
from test_aggregated_upload import AGGREGATED, get_problems

from ccfatigue.models.database import DataFile, Experiment, TestResult
from ccfatigue.upload.drafts import draft_service
from ccfatigue.upload.drafts.draft_models import ColumnOverride

QUASI_STATIC = {
    **AGGREGATED,
    **make_values(
        experiment_type="QS",
        qs_experiment_type="tensile",
        fa_experiment_type=None,
        fatigue_loading_type_flt=None,
        fatigue_frequency=None,
    ),
}
HEADER = "Strength [MPa],Failure strain [%],E [GPa],nu,Toughness [MJ/m3]"
NAMES = "strength", "failure_strain", "young_modulus", "poisson_ratio", "toughness"


@pytest.fixture
def send(storage):
    """Give a function that uploads a file, and returns the id of the draft."""

    def send(content, answers=QUASI_STATIC):
        draft_id = draft_service.create_draft().draft_id
        draft_service.save_experiment(draft_id, answers)
        draft_service.save_data_file(draft_id, draft_id, "a.csv", content.encode())
        return draft_id

    return send


def read_values(session):
    """Read the values of each specimen in the database."""
    return [
        tuple(getattr(test, name) for name in NAMES)
        for test in session.query(Experiment).one().tests
    ]


def test_missing_values_stay_empty(session, send):
    """No column has to be complete: each specimen has other values."""
    draft_id = send(f"{HEADER}\n800,2,40,0.3,8\n,,39,,\n790,,,,\n")
    assert get_problems(draft_id) == []
    assert draft_service.submit_draft(session, draft_id).has_results
    assert read_values(session) == [
        (800, 0.02, 40, 0.3, 8),
        (None, None, 39, None, None),
        (790, None, None, None, None),
    ]
    experiment = session.query(Experiment).one()
    assert (experiment.data_level, experiment.fatigue_r_ratio) == ("aggregated", None)
    assert [test.sequential_number for test in experiment.tests] == [1, 2, 3]
    # Only the original file, and nothing calculated.
    assert session.query(DataFile).one().test_id is None
    assert session.query(TestResult).count() == 0


def test_the_units_are_converted(session, send):
    draft_id = send(
        "UTS [GPa],Strain at failure [-],Young's modulus [MPa],Toughness [kJ/m³]\n"
        "0.8,0.02,40000,8000\n"
    )
    draft_service.submit_draft(session, draft_id)
    [(strength, strain, modulus, poisson, toughness)] = read_values(session)
    assert (strength, strain, modulus, toughness) == pytest.approx((800, 0.02, 40, 8))
    assert poisson is None


@pytest.mark.parametrize(
    "content, problems",
    [
        # Row 3 has only a column that we do not use.
        (
            "Strength [MPa],E [GPa],Note\n800,40,a\n,,b\n",
            [
                ("COLUMN_NAME_UNKNOWN", "warning", None),
                ("SPECIMEN_WITHOUT_VALUE", "error", 3),
            ],
        ),
        (
            "Strength [MPa],E [GPa]\n800,40\n,\n790,\n",
            [("ROW_EMPTY", "error", 3)],
        ),
        ("Strength [MPa]\nabc\n", [("VALUE_NOT_NUMERIC", "error", 2)]),
        # The strength of the second specimen exists: only its unit is missing.
        ("Strength,E [GPa]\n800,40\n790,\n", [("UNIT_MISSING", "error", None)]),
        ("Toughness [kJ/m2]\n8\n", [("UNIT_UNKNOWN", "error", None)]),
        (
            "Note\na\n",
            [
                ("REQUIRED_COLUMN_MISSING", "error", None),
                ("COLUMN_NAME_UNKNOWN", "warning", None),
            ],
        ),
        # A negative value is possible in compression.
        ("Strength [MPa]\n-500\n-510\n", [("VALUE_IMPLAUSIBLE", "warning", None)]),
        ("Failure strain [%]\n200\n", [("VALUE_IMPLAUSIBLE", "warning", None)]),
        ("E [GPa]\n40000\n", [("VALUE_IMPLAUSIBLE", "warning", None)]),
        ("Toughness [MPa]\n0\n", [("VALUE_IMPLAUSIBLE", "warning", None)]),
        ("nu\n-0.2\n0.8\n", []),
    ],
)
def test_problems(send, content, problems):
    assert sorted(get_problems(send(content))) == sorted(problems)


def test_a_negative_value_is_stored_as_written(session, send):
    draft_service.submit_draft(session, send("Strength [MPa]\n-500\n"))
    assert read_values(session) == [(-500, None, None, None, None)]


def test_the_type_of_experiment_changes_after_the_file(send):
    """The same file is read again, with the other columns."""
    draft_id = send("Stress,N\n100,5\n", AGGREGATED)
    override = ColumnOverride(concept_key="stress_max", unit="MPa")
    draft_service.correct_column(draft_id, draft_id, 0, override)
    assert get_problems(draft_id) == [("REQUIRED_COLUMN_MISSING", "error", None)]

    draft_service.save_experiment(draft_id, QUASI_STATIC)
    override = ColumnOverride(concept_key="strength", unit="MPa")
    draft_service.correct_column(draft_id, draft_id, 0, override)
    assert get_problems(draft_id) == [("COLUMN_NAME_UNKNOWN", "warning", None)]
    with pytest.raises(draft_service.DraftError, match="Unknown column 'stress_max'"):
        draft_service.correct_column(
            draft_id, draft_id, 0, ColumnOverride(concept_key="stress_max")
        )
