"""Tests of the submission of an upload, in a temporary database and folder."""
from datetime import date

import pytest
from table_helpers import make_values

from ccfatigue.experiment import processing
from ccfatigue.models.database import DataFile, Experiment, Submission, TestResult
from ccfatigue.services import file_storage
from ccfatigue.upload.drafts import draft_service
from ccfatigue.upload.drafts.draft_messages import NewCellValue
from ccfatigue.upload.drafts.draft_models import ColumnOverride, DraftStatus

EXPERIMENT = make_values(
    laboratory="CCLab",
    researcher_first_name="Ada",
    researcher_last_name="Lovelace",
    uploader_email="ada@example.org",
    date="2021-03",
    experiment_type="FA",
    fa_experiment_type="tensile",
    fatigue_loading_type_flt="CA",
    fatigue_r_ratio=0.1,
    fatigue_frequency=5,
    control_mode="Load Controlled",
    material_tested="Bulk adhesives",
    material_type_sample_type="ASTM D638",
    curing_time=(2, "h"),
    # Hidden for this material: it must not be stored.
    glue="Epoxy",
)
SPECIMEN = make_values(
    test_date="2021-04-02",
    number_of_cycles=3,
    maximum_load=(1, "kN"),
    run_out="no",
    width=(1, "cm"),
    thickness=2,
    measuring_points=[[0, 0], [10, "2,5"]],
)
# In each cycle, the load goes from 100 to 1000 N. One cell is wrong.
CYCLE = [(0.1, 0.01), (0.5, 0.06), (1, 0.1), (0.6, 0.05)]
FILE = "Load,exx [%],N_cycles,Note\n" + "".join(
    f"{load},{strain},{number},n\n" for number in (1, 2, 3) for load, strain in CYCLE
).replace("0.06", "x", 1)
CLEAN_START = b"Load,exx,N_cycles\n100.0,0.0001,1\n500.0,0.0006"


def make_draft():
    """Create a complete upload with two specimens, corrected by the user."""
    draft_id = draft_service.create_draft().draft_id
    draft_service.save_experiment(draft_id, EXPERIMENT)
    for name in ("S1", "S2"):
        draft = draft_service.add_specimen(draft_id)
        place = draft_id, draft.specimens[-1].specimen_id
        answers = {**SPECIMEN, **make_values(specimen_name=name)}
        draft_service.save_specimen(*place, answers)
        draft_service.save_data_file(*place, f"C:\\data/{name}.csv", FILE.encode())
        draft_service.correct_column(*place, 0, ColumnOverride(unit="kN"))
        cell = NewCellValue(row_number=3, column_index=1, new_value="0.06")
        draft_service.correct_cells(*place, [cell])
    return draft_id


@pytest.fixture
def draft_id(storage):
    return make_draft()


def test_the_dataset_is_stored(session, draft_id):
    receipt = draft_service.submit_draft(session, draft_id)
    assert receipt.has_results

    experiment = session.query(Experiment).one()
    assert experiment.researcher == "Ada Lovelace"
    assert experiment.date == "2021-03"
    assert experiment.curing_time == 120
    assert experiment.glue is None

    assert [test.sequential_number for test in experiment.tests] == [1, 2]
    test = experiment.tests[1]
    assert (test.specimen_name, test.test_date) == ("S2", date(2021, 4, 2))
    assert (test.maximum_load, test.width, test.run_out) == (1000, 10, False)
    points = [
        (point.measuring_point_id, point.x_coordinate, point.y_coordinate)
        for point in test.measuring_points
    ]
    assert points == [(1, 0, 0), (2, 10, 2.5)]
    result = session.query(TestResult).filter_by(test_id=test.id).one()
    assert result.stress_at_failure == 50


def test_the_files_are_stored(session, draft_id):
    draft_service.submit_draft(session, draft_id)
    test = session.query(Experiment).one().tests[1]
    files = {
        file.kind: file for file in session.query(DataFile).filter_by(test_id=test.id)
    }
    assert files.keys() == {"original upload", "measurements", "curves"}
    assert files["original upload"].original_name == "S2.csv"
    # The file of the user has not changed, and the measurements are corrected.
    assert file_storage.read(files["original upload"].path) == FILE.encode()
    assert file_storage.read(files["measurements"].path).startswith(CLEAN_START)


def test_the_admin_will_see_the_warnings_and_the_corrections(session, draft_id):
    receipt = draft_service.submit_draft(session, draft_id)
    submission = session.query(Submission).one()
    assert submission.id == receipt.submission_id
    assert submission.status == "waiting for approval"
    assert submission.uploader_email == "ada@example.org"
    codes = [finding["code"] for finding in submission.check_report["findings"]]
    assert "COLUMN_NAME_UNKNOWN" in codes
    first, second = submission.corrections
    assert (first["sequential_number"], second["sequential_number"]) == (1, 2)
    assert [column["unit_symbol"] for column in first["columns"]] == ["kN"]
    [cell] = first["cells"]
    assert (cell["old_value"], cell["new_value"]) == ("x", "0.06")


def test_a_visitor_does_not_see_it(session, draft_id, get):
    draft_service.submit_draft(session, draft_id)
    experiment = session.query(Experiment).one()
    assert get("/experiments")[1]["items"] == []
    path = f"/experiments/{experiment.id}/fatigue/{experiment.tests[0].id}"
    assert get(path)[0] == 404


def test_a_draft_is_submitted_only_once(session, draft_id):
    draft_service.submit_draft(session, draft_id)
    assert draft_service.get_draft(draft_id).status == DraftStatus.SUBMITTED
    with pytest.raises(draft_service.AlreadySubmittedError):
        draft_service.submit_draft(session, draft_id)
    with pytest.raises(draft_service.AlreadySubmittedError):
        draft_service.save_experiment(draft_id, EXPERIMENT)
    assert session.query(Submission).count() == 1


def test_a_draft_with_errors_is_refused(session, draft_id):
    answers = {**EXPERIMENT, **make_values(uploader_email="ada")}
    draft_service.save_experiment(draft_id, answers)
    with pytest.raises(draft_service.DraftHasErrorsError):
        draft_service.submit_draft(session, draft_id)
    assert session.query(Submission).count() == 0
    assert draft_service.get_draft(draft_id).status == DraftStatus.EDITING


def test_a_failed_calculation_keeps_the_dataset(session, draft_id, monkeypatch):
    """The admin can then look at the problem, but nothing is published."""

    def crash(*_args):
        raise ZeroDivisionError

    monkeypatch.setitem(processing.CALCULATIONS, "FA", crash)
    receipt = draft_service.submit_draft(session, draft_id)
    assert not receipt.has_results
    assert session.query(Submission).one().status == "failed"
    assert session.query(TestResult).count() == 0
    kinds = {file.kind for file in session.query(DataFile)}
    assert kinds == {"original upload", "measurements"}


def test_a_problem_of_the_storage_leaves_nothing(
    session, storage, draft_id, monkeypatch
):
    """The user can then submit again."""

    def crash(*_args):
        raise OSError("disk problem")

    with monkeypatch.context() as patch:
        patch.setattr(file_storage, "save_measurements", crash)
        with pytest.raises(OSError):
            draft_service.submit_draft(session, draft_id)
    assert session.query(Experiment).count() == 0
    assert session.query(Submission).count() == 0
    assert not any((storage / "submissions").iterdir())
    assert draft_service.submit_draft(session, draft_id).has_results
