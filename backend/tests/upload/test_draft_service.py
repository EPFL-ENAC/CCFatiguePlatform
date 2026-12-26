"""Tests of the actions of the upload page, in a temporary storage folder."""
from concurrent.futures import ThreadPoolExecutor

import pytest
from table_helpers import make_values

from ccfatigue.upload.drafts import draft_service, draft_storage
from ccfatigue.upload.drafts.draft_messages import NewCellValue
from ccfatigue.upload.drafts.draft_models import ColumnOverride, DraftStatus

pytestmark = pytest.mark.usefixtures("storage")

EXPERIMENT = make_values(
    laboratory="CCLab",
    researcher_first_name="Ada",
    researcher_last_name="Lovelace",
    uploader_email="ada@example.org",
    date="2021-03",
    experiment_type="QS",
    qs_experiment_type="tensile",
    control_mode="Load Controlled",
    material_tested="Laminates",
    material_type_sample_type="ASTM D3039",
)
SPECIMEN = make_values(specimen_name="S1", width=25, thickness=2)
# The rows are 2, 3 and 4, because the header is row 1.
FILE = b"Load [N],exx [-]\n1000,0.001\n2000,x\n3000,0.003\n"


@pytest.fixture
def draft_id():
    """Return a draft with one empty specimen."""
    draft = draft_service.create_draft()
    draft_service.add_specimen(draft.draft_id)
    return draft.draft_id


@pytest.fixture
def specimen_id(draft_id):
    """Return this specimen, now with a file that has one wrong cell."""
    specimen_id = get_specimen(draft_id).specimen_id
    draft_service.save_data_file(draft_id, specimen_id, "data.csv", FILE)
    return specimen_id


def get_specimen(draft_id):
    return draft_service.get_draft(draft_id).specimens[0]


def get_codes(findings):
    return [finding.code for finding in findings]


def correct_cell(draft_id, specimen_id, row, column, value):
    cell = NewCellValue(row_number=row, column_index=column, new_value=value)
    draft_service.correct_cells(draft_id, specimen_id, [cell])


def test_a_complete_upload(draft_id, specimen_id):
    """The user fills the forms, corrects the file, and can submit."""
    feedback = draft_service.save_experiment(draft_id, EXPERIMENT)
    assert feedback.findings == []
    assert "width" in feedback.form_state.required_specimen_fields
    assert "number_of_cycles" not in feedback.form_state.visible_specimen_fields
    assert feedback.field_dimensions["loading_rate"] == "force_rate"
    [specimen] = feedback.specimens_feedback.specimens
    assert "FIELD_REQUIRED" in get_codes(specimen.findings)

    specimen = draft_service.save_specimen(draft_id, specimen_id, SPECIMEN)
    assert get_codes(specimen.findings) == ["VALUE_NOT_NUMERIC"]
    assert specimen.summary.row_count == 3
    assert not draft_service.check_draft(draft_id).can_submit

    correct_cell(draft_id, specimen_id, 3, 1, "0.002")
    assert draft_service.check_specimen(draft_id, specimen_id).findings == []
    assert draft_service.check_draft(draft_id).can_submit


def test_forms_saved_at_the_same_time_are_all_kept(draft_id):
    """The page does it when the user goes to the next step."""
    for _ in range(5):
        draft = draft_service.add_specimen(draft_id)

    def save(specimen):
        answers = make_values(specimen_name=specimen.specimen_id)
        draft_service.save_specimen(draft_id, specimen.specimen_id, answers)

    with ThreadPoolExecutor(7) as pool:
        list(pool.map(save, draft.specimens))
        pool.submit(draft_service.save_experiment, draft_id, EXPERIMENT).result()

    draft = draft_service.get_draft(draft_id)
    assert draft.experiment_values == EXPERIMENT
    for specimen in draft.specimens:
        assert specimen.field_values["specimen_name"].value == specimen.specimen_id


def test_the_answers_come_back_when_a_field_is_shown_again(draft_id, specimen_id):
    """A wrong click on the type of test must not erase the other answers."""
    fatigue = make_values(experiment_type="FA", fatigue_r_ratio=0.1)
    draft_service.save_specimen(draft_id, specimen_id, make_values(run_out=True))
    draft_service.save_experiment(draft_id, fatigue)
    draft_service.save_experiment(
        draft_id, {**fatigue, **make_values(experiment_type="QS")}
    )
    draft = draft_service.get_draft(draft_id)
    assert draft.experiment_values["fatigue_r_ratio"].value == 0.1
    assert draft.specimens[0].field_values["run_out"].value is True


def test_the_list_of_specimens(storage, draft_id, specimen_id):
    second = draft_service.add_specimen(draft_id).specimens[1].specimen_id
    draft = draft_service.move_specimen(draft_id, second, 0)
    assert [s.specimen_id for s in draft.specimens] == [second, specimen_id]
    feedback = draft_service.save_experiment(draft_id, {}).specimens_feedback
    assert [s.summary.specimen_id for s in feedback.specimens] == [second, specimen_id]

    draft_service.remove_specimen(draft_id, specimen_id)
    draft_service.remove_specimen(draft_id, second)
    assert not any((storage / "drafts" / draft_id / "files").iterdir())
    comparison = draft_service.compare_specimens(draft_id)
    assert get_codes(comparison.findings) == ["NO_SPECIMEN"]


def test_a_new_file_replaces_the_old_one(storage, draft_id, specimen_id):
    correct_cell(draft_id, specimen_id, 3, 1, "0.002")
    draft_service.correct_column(
        draft_id, specimen_id, 1, ColumnOverride(is_ignored=True)
    )
    draft_service.save_data_file(draft_id, specimen_id, "new.csv", b"u [mm]\n5\n")

    specimen = get_specimen(draft_id)
    assert specimen.data_file.original_filename == "new.csv"
    # The corrections were for the old file.
    assert specimen.cell_edits == []
    assert specimen.column_overrides == {}
    assert len(list((storage / "drafts" / draft_id / "files").iterdir())) == 1
    assert draft_service.get_rows(draft_id, specimen_id, 1, 9).headers == ["u [mm]"]


def test_the_old_file_is_kept_if_the_draft_cannot_be_saved(
    draft_id, specimen_id, monkeypatch
):
    def crash(_draft):
        raise OSError("disk problem")

    with monkeypatch.context() as patch:
        patch.setattr(draft_storage, "save_draft", crash)
        with pytest.raises(OSError):
            draft_service.save_data_file(draft_id, specimen_id, "new.csv", b"u\n5\n")
    rows = draft_service.get_rows(draft_id, specimen_id, 2, 2).rows
    assert rows[0].cells == ["1000", "0.001"]


def test_a_lost_file_can_be_sent_again(storage, draft_id, specimen_id):
    for file in (storage / "drafts" / draft_id / "files").iterdir():
        file.unlink()
    findings = draft_service.check_specimen(draft_id, specimen_id).findings
    assert "FILE_MISSING" in get_codes(findings)


def test_correct_a_column(draft_id, specimen_id):
    override = ColumnOverride(concept_key="u", unit="mm")
    draft_service.correct_column(draft_id, specimen_id, 1, override)
    columns = draft_service.check_specimen(draft_id, specimen_id).summary.columns
    assert [column.concept_key for column in columns] == ["Load", "u"]
    # An empty correction: back to what we understood
    draft_service.correct_column(draft_id, specimen_id, 1, ColumnOverride())
    assert get_specimen(draft_id).column_overrides == {}


def test_correct_a_cell(draft_id, specimen_id):
    correct_cell(draft_id, specimen_id, 3, 1, "0.5")
    correct_cell(draft_id, specimen_id, 3, 1, "0.002")
    [edit] = get_specimen(draft_id).cell_edits
    # The value of the file, and not of the first correction
    assert (edit.old_value, edit.new_value) == ("x", "0.002")

    rows = draft_service.get_rows(draft_id, specimen_id, 3, 3)
    assert [(row.row_number, row.cells) for row in rows.rows] == [
        (3, ["2000", "0.002"])
    ]
    assert [cell.old_value for cell in rows.edited_cells] == ["x"]

    correct_cell(draft_id, specimen_id, 3, 1, "x")
    assert get_specimen(draft_id).cell_edits == []


@pytest.mark.parametrize(
    "first, last, expected",
    [(2, 4, [2, 3, 4]), (-5, 2, [2]), (4, 99, [4]), (3, 2, []), (50, 60, [])],
)
def test_rows(draft_id, specimen_id, first, last, expected):
    rows = draft_service.get_rows(draft_id, specimen_id, first, last).rows
    assert [row.row_number for row in rows] == expected


def test_the_number_of_rows_is_limited(draft_id, specimen_id):
    content = b"u [mm]\n" + b"1\n" * 500
    draft_service.save_data_file(draft_id, specimen_id, "long.csv", content)
    assert len(draft_service.get_rows(draft_id, specimen_id, 1, 500).rows) == 200


@pytest.mark.parametrize(
    "action, arguments, status_code",
    [
        ("save_specimen", ["unknown", {}], 404),
        ("save_specimen", ["{id}", make_values(color="red")], 422),
        ("move_specimen", ["{id}", 1], 422),
        ("move_specimen", ["{id}", -1], 422),
        ("correct_column", ["{id}", 2, ColumnOverride()], 422),
        ("correct_column", ["{id}", 0, ColumnOverride(concept_key="?")], 422),
        ("save_data_file", ["{id}", "a.csv", b"1" * 101], 413),
    ],
)
def test_refused_requests(
    draft_id, specimen_id, action, arguments, status_code, monkeypatch
):
    monkeypatch.setattr(draft_service, "MAX_FILE_SIZE", 100)
    before = draft_service.get_draft(draft_id)
    arguments = [specimen_id if value == "{id}" else value for value in arguments]
    with pytest.raises(draft_service.DraftError) as error:
        getattr(draft_service, action)(draft_id, *arguments)
    assert error.value.status_code == status_code
    assert draft_service.get_draft(draft_id) == before


@pytest.mark.parametrize("row, column", [(1, 0), (5, 0), (2, 2), (2, -1)])
def test_a_cell_outside_the_data(draft_id, specimen_id, row, column):
    with pytest.raises(draft_service.DraftError, match="not in the data"):
        correct_cell(draft_id, specimen_id, row, column, "1")


def test_corrections_need_a_file_that_can_be_read(draft_id, specimen_id):
    draft_service.save_data_file(draft_id, specimen_id, "a.xlsx", b"garbage")
    with pytest.raises(draft_service.DraftError, match="cannot be read"):
        draft_service.get_rows(draft_id, specimen_id, 1, 5)
    empty = draft_service.add_specimen(draft_id).specimens[1].specimen_id
    with pytest.raises(draft_service.DraftError, match="no data file"):
        draft_service.get_rows(draft_id, empty, 1, 5)


def test_an_unknown_draft():
    with pytest.raises(draft_service.NotFoundError):
        draft_service.get_draft("unknown")
    with pytest.raises(draft_service.NotFoundError):
        draft_service.add_specimen("unknown")


def test_a_submitted_draft_can_only_be_read(draft_id):
    draft = draft_service.get_draft(draft_id)
    draft.status = DraftStatus.SUBMITTED
    draft_storage.save_draft(draft)
    with pytest.raises(draft_service.AlreadySubmittedError):
        draft_service.add_specimen(draft_id)
    assert draft_service.get_draft(draft_id) == draft
