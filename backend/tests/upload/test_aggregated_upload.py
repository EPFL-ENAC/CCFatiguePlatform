"""Tests of the upload of aggregated data, from the file to the database."""
from pathlib import Path

import pytest
from table_helpers import make_values
from test_submission import EXPERIMENT, FILE, make_draft

from ccfatigue.models.database import DataFile, Experiment, Submission
from ccfatigue.services import file_storage
from ccfatigue.upload.drafts import draft_service
from ccfatigue.upload.drafts.draft_messages import NewCellValue
from ccfatigue.upload.drafts.draft_models import ColumnOverride, Draft

SAMPLE = Path(__file__).resolve().parents[3] / "Data/samples/AGG_sample_2022-09.csv"
AGGREGATED = {
    **EXPERIMENT,
    **make_values(data_level="aggregated", fatigue_r_ratio=None, glue=None),
}
HEADER = "R,sigma_max [MPa],N"


@pytest.fixture
def send(storage):
    """Give a function that uploads a file, and returns the id of the draft."""

    def send(content, name="points.csv", **changes):
        draft_id = draft_service.create_draft().draft_id
        answers = {**AGGREGATED, **make_values(**changes)}
        draft_service.save_experiment(draft_id, answers)
        if isinstance(content, str):
            content = content.encode()
        # The file has the id of the draft.
        draft_service.save_data_file(draft_id, draft_id, name, content)
        return draft_id

    return send


def get_problems(draft_id):
    """List the errors and warnings, with the row of each one."""
    return [
        (finding.code, finding.severity.value, finding.location.row_number)
        for finding in draft_service.check_draft(draft_id).findings
        if finding.severity != "info"
    ]


def test_the_agg_sample_is_stored(session, send, storage):
    draft_id = send(SAMPLE.read_bytes(), fa_experiment_type="shear")
    report = draft_service.check_draft(draft_id)
    # The unit is assumed, and the two other columns are not used.
    assert [finding.code for finding in report.findings] == [
        "COLUMN_KNOWN_BUT_IGNORED",
        "UNIT_ASSUMED",
        "COLUMN_KNOWN_BUT_IGNORED",
    ]
    assert report.can_submit
    assert draft_service.submit_draft(session, draft_id).has_results

    experiment = session.query(Experiment).one()
    assert experiment.data_level == "aggregated"
    # The file has 4 values.
    assert experiment.fatigue_r_ratio is None
    assert len(experiment.tests) == 58
    test = experiment.tests[1]
    assert (test.sequential_number, test.stress_ratio) == (2, -1)
    assert (test.maximum_stress, test.number_of_cycles) == (100, 39637)
    assert test.run_out is False

    # One file for all the specimens, exactly as it was sent.
    [file] = session.query(DataFile)
    assert (file.kind, file.test_id) == ("original upload", None)
    assert file_storage.read(file.path) == SAMPLE.read_bytes()
    assert not (storage / "tests").exists()


def test_run_outs_units_and_the_common_r_ratio(session, send):
    draft_id = send(
        "Run-out;R ratio;Max stress [ksi];Nf\n"
        "yes;0,1;10;1e6\n"
        "No;0,1;20;500\n"
        ";0,1;30;900\n"
    )
    assert get_problems(draft_id) == []
    draft_service.submit_draft(session, draft_id)
    experiment = session.query(Experiment).one()
    assert experiment.fatigue_r_ratio == 0.1
    # The number of cycles goes down: here, each row is another specimen.
    assert [
        (test.number_of_cycles, test.run_out, round(test.maximum_stress, 2))
        for test in experiment.tests
    ] == [(1_000_000, True, 68.95), (500, False, 137.9), (900, False, 206.84)]


@pytest.mark.parametrize(
    "rows, problems",
    [
        ("0.1,100,5.5", [("VALUE_NOT_INTEGER", "error", 2)]),
        ("0.1,100,0", [("VALUE_BELOW_MINIMUM", "error", 2)]),
        ("0.1,100,3000000000", [("CYCLES_TOO_LARGE", "error", 2)]),
        ("0.1,100,", [("VALUE_EMPTY", "error", 2)]),
        ("0.1,x,5", [("VALUE_NOT_NUMERIC", "error", 2)]),
        ("0.1,-100,5", [("STRESS_NOT_POSITIVE", "error", 2)]),
        ("1,100,5", [("R_RATIO_INVALID", "error", 2)]),
        ("0.1,0.05,5\n0.1,9999,5", [("STRESS_IMPLAUSIBLE", "warning", None)]),
        ("0.1,100,5\n0.1,100,5", [("ROWS_DUPLICATED", "warning", 2)]),
        # Once for the file, and not for each row.
        (
            "-1,100,5\n10,90,6\n-1,80,7\n0.5,70,8",
            [("R_RATIO_VS_TEST_TYPE", "warning", None)],
        ),
    ],
)
def test_wrong_values(send, rows, problems):
    assert get_problems(send(f"{HEADER}\n{rows}\n")) == problems


@pytest.mark.parametrize("answer", ["maybe", "5"])
def test_a_run_out_is_yes_or_no(send, answer):
    draft_id = send(f"{HEADER},run_out\n0.1,100,5,{answer}\n")
    assert get_problems(draft_id) == [("VALUE_NOT_BOOLEAN", "error", 2)]


def test_a_missing_column_and_a_missing_file(send):
    draft_id = send("R,N\n0.1,5\n")
    assert get_problems(draft_id) == [("REQUIRED_COLUMN_MISSING", "error", None)]
    empty_id = draft_service.create_draft().draft_id
    feedback = draft_service.save_experiment(empty_id, AGGREGATED)
    assert feedback.form_state.is_aggregated
    assert get_problems(empty_id) == [("FILE_MISSING", "error", None)]


def test_a_file_of_measurements_is_refused(send):
    draft_id = send(f"{HEADER}\n" + "".join(f"0.1,1,{n}\n" for n in range(1, 10_002)))
    assert get_problems(draft_id) == [("TOO_MANY_SPECIMENS", "error", None)]


def test_the_amplitude_should_be_constant(send):
    draft_id = send(f"{HEADER}\n0.1,100,5\n", fatigue_loading_type_flt="VA")
    assert get_problems(draft_id) == [("AGGREGATED_LOADING_TYPE", "warning", None)]


def test_the_corrections(session, send):
    """The columns and the cells are corrected like those of a specimen."""
    draft_id = send("A,sigma_max [MPa],N\n0.1,100,x\n")
    draft_service.correct_column(
        draft_id, draft_id, 0, ColumnOverride(concept_key="stress_ratio")
    )
    with pytest.raises(draft_service.DraftError, match="Unknown column 'Load'"):
        draft_service.correct_column(
            draft_id, draft_id, 0, ColumnOverride(concept_key="Load")
        )
    cell = NewCellValue(row_number=2, column_index=2, new_value="7")
    draft_service.correct_cells(draft_id, draft_id, [cell])
    assert draft_service.get_rows(draft_id, draft_id, 2, 9).rows[0].cells[2] == "7"

    draft_service.submit_draft(session, draft_id)
    [correction] = session.query(Submission).one().corrections
    assert correction["sequential_number"] == 1
    assert [column["concept_key"] for column in correction["columns"]] == [
        "stress_ratio"
    ]
    assert correction["cells"][0]["old_value"] == "x"
    assert session.query(Experiment).one().tests[0].number_of_cycles == 7


def test_both_kinds_of_data_stay_in_the_draft(session, storage):
    """The user can change the kind of data and come back. Only one is stored."""
    draft_id = make_draft()
    draft_service.save_experiment(draft_id, AGGREGATED)
    assert get_problems(draft_id) == [("FILE_MISSING", "error", None)]
    # The page can still save the form of a hidden specimen.
    specimen = draft_service.get_draft(draft_id).specimens[0]
    draft_service.save_specimen(draft_id, specimen.specimen_id, specimen.field_values)

    draft_service.save_data_file(draft_id, draft_id, "a.csv", FILE.encode())
    draft_service.save_experiment(draft_id, EXPERIMENT)
    draft_service.submit_draft(session, draft_id)
    assert [test.specimen_name for test in session.query(Experiment).one().tests] == [
        "S1",
        "S2",
    ]


def test_the_common_file_is_not_a_specimen_of_the_list(send):
    draft_id = send(f"{HEADER}\n0.1,100,5\n")
    for action in (
        lambda: draft_service.remove_specimen(draft_id, draft_id),
        lambda: draft_service.move_specimen(draft_id, draft_id, 0),
        lambda: draft_service.save_specimen(draft_id, draft_id, {}),
    ):
        with pytest.raises(draft_service.NotFoundError):
            action()


def test_an_old_draft_also_has_the_common_file():
    draft = Draft.parse_raw('{"draft_id": "a"}')
    assert draft.aggregated_file.specimen_id == "a"
    assert Draft.parse_raw(draft.json()) == draft
