"""Tests of the storage of the drafts, in a temporary folder."""
import os
import time

import pytest

from ccfatigue.intake.drafts import draft_storage
from ccfatigue.intake.drafts.draft_models import (
    CellEdit,
    ColumnOverride,
    SpecimenDraft,
)
from table_helpers import make_values

UNKNOWN_ID = "0f8fad5b-d9cb-469f-a165-70867728950e"

pytestmark = pytest.mark.usefixtures("storage")


@pytest.fixture
def draft():
    """Return a draft that is saved."""
    draft = draft_storage.create_draft()
    draft_storage.save_draft(draft)
    return draft


def test_a_draft_is_read_back_unchanged(draft):
    draft.experiment_values = make_values(laboratory="Zürich", fatigue_r_ratio=0.1)
    draft.specimens = [
        SpecimenDraft(
            specimen_id="a",
            field_values=make_values(width=(2.5, "cm"), measuring_points=[[0, "1,5"]]),
            data_file=draft_storage.save_data_file(draft.draft_id, "a.csv", b"1"),
            column_overrides={2: ColumnOverride(concept_key="Load")},
            cell_edits=[
                CellEdit(row_number=2, column_index=0, old_value="x", new_value="1")
            ],
        )
    ]
    draft_storage.save_draft(draft)
    assert draft_storage.load_draft(draft.draft_id) == draft


@pytest.mark.parametrize("draft_id", [UNKNOWN_ID, "../tests/1", "", "..", "abc"])
def test_an_unknown_draft(draft_id):
    assert draft_storage.load_draft(draft_id) is None


def test_an_id_can_be_written_in_only_one_way(draft):
    """Windows finds the same folder with capital letters."""
    assert draft_storage.load_draft(draft.draft_id.upper()) is None


def test_a_wrong_id_never_reaches_another_folder(storage):
    file = storage / "tests" / "1" / "draft.json"
    file.parent.mkdir(parents=True)
    file.write_text(draft_storage.create_draft().json())
    assert draft_storage.load_draft("../tests/1") is None
    with pytest.raises(ValueError):
        draft_storage.delete_draft("../tests/1")
    assert file.exists()


def test_delete_a_draft(storage, draft):
    other = draft_storage.create_draft()
    draft_storage.save_draft(other)
    draft_storage.save_data_file(draft.draft_id, "a.csv", b"1")
    draft_storage.delete_draft(draft.draft_id)
    assert draft_storage.load_draft(draft.draft_id) is None
    assert [folder.name for folder in (storage / "drafts").iterdir()] == [
        other.draft_id
    ]


def test_a_new_file_does_not_replace_the_old_one(draft):
    """The draft must keep a complete file if something fails."""
    old = draft_storage.save_data_file(draft.draft_id, "My data.CSV", b"old")
    new = draft_storage.save_data_file(draft.draft_id, "My data.CSV", b"new")
    old_file, new_file = (
        draft_storage.get_data_file(draft.draft_id, file) for file in (old, new)
    )
    assert old_file.original_filename == "My data.CSV"
    assert (old_file.read_content(), new_file.read_content()) == (b"old", b"new")
    # The checks use this id to know that the file changed.
    assert old_file.file_id != new_file.file_id

    draft_storage.delete_data_file(draft.draft_id, old)
    # A second time: no error.
    draft_storage.delete_data_file(draft.draft_id, old)
    assert new_file.read_content() == b"new"


def test_the_name_given_by_the_user_is_not_used(draft):
    file = draft_storage.save_data_file(draft.draft_id, "../../evil.csv", b"")
    assert file.stored_filename.endswith(".csv")
    assert "evil" not in file.stored_filename


def test_only_the_old_drafts_are_deleted(storage):
    # Without any draft: no error.
    draft_storage.delete_old_drafts()

    old, recent = draft_storage.create_draft(), draft_storage.create_draft()
    for draft, days in ((old, 31), (recent, 29)):
        draft_storage.save_draft(draft)
        date = time.time() - days * 24 * 3600
        os.utime(storage / "drafts" / draft.draft_id / "draft.json", (date, date))
    # Not a draft: we do not touch it.
    other = storage / "drafts" / "notes" / "draft.json"
    other.parent.mkdir()
    other.write_text("")
    os.utime(other, (0, 0))

    draft_storage.delete_old_drafts()
    assert draft_storage.load_draft(old.draft_id) is None
    assert draft_storage.load_draft(recent.draft_id) == recent
    assert other.exists()
