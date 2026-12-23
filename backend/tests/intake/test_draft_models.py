"""Tests of the description of a draft."""
import pytest

from ccfatigue.intake.drafts.draft_models import (
    CellEdit,
    ColumnOverride,
    DataFileInfo,
    Draft,
    DraftStatus,
    FieldValue,
    SpecimenDraft,
)


@pytest.mark.parametrize("value", [5, 2.5, "2,5", "5", True, [[1.0, 2.0]], None])
def test_an_answer_keeps_its_type(value):
    saved = FieldValue(value=value).json()
    read = FieldValue.parse_raw(saved).value
    assert read == value
    assert type(read) is type(value)


def test_a_draft_can_be_saved_and_read():
    specimen = SpecimenDraft(
        specimen_id="a",
        field_values={"width": FieldValue(value=25, unit="mm")},
        data_file=DataFileInfo(original_filename="a.csv", stored_filename="b.csv"),
        # JSON changes the number 3 to a text: it must be a number again.
        column_overrides={3: ColumnOverride(concept_key="Load", unit="kN")},
        cell_edits=[
            CellEdit(row_number=4, column_index=1, old_value="", new_value="1")
        ],
    )
    draft = Draft(draft_id="d", specimens=[specimen])
    assert draft.status is DraftStatus.EDITING
    assert draft.created_at.tzinfo is not None
    assert Draft.parse_raw(draft.json()) == draft
