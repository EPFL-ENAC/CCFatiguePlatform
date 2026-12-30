"""
Everything that the upload page can do with a draft.
"""
import threading
from contextlib import contextmanager
from typing import Iterator
from uuid import uuid4

from sqlalchemy.orm import Session

from ccfatigue.upload.checks import check_runner
from ccfatigue.upload.checks.experiment_checks import run_experiment_checks
from ccfatigue.upload.drafts import draft_storage
from ccfatigue.upload.drafts.draft_messages import (
    ComparisonFeedback,
    EditedCell,
    ExperimentFeedback,
    FileRow,
    FileRows,
    FormState,
    NewCellValue,
    SpecimensFeedback,
    SubmissionReceipt,
)
from ccfatigue.upload.drafts.draft_models import (
    CellEdit,
    ColumnOverride,
    Draft,
    DraftStatus,
    FieldValue,
    SpecimenDraft,
)
from ccfatigue.upload.findings import CheckReport, SpecimenFeedback
from ccfatigue.upload.normalizing.prepared_table import (
    TABLE_CACHE,
    LoadedFile,
    get_column_list,
)
from ccfatigue.upload.reading.table_reader import (
    FIRST_DATA_ROW_NUMBER,
    RawTable,
    get_row_number,
)
from ccfatigue.upload.submission import store_submission
from ccfatigue.upload.vocabulary.experiment_fields import (
    EXPERIMENT_FIELDS,
    EXPERIMENT_FIELDS_BY_KEY,
    get_field_dimension,
    get_required_experiment_field_keys,
    get_visible_experiment_field_keys,
    is_aggregated,
)
from ccfatigue.upload.vocabulary.specimen_fields import (
    SPECIMEN_FIELDS_BY_KEY,
    get_required_specimen_field_keys,
    get_visible_specimen_field_keys,
)

MAX_FILE_SIZE_MB = 50
MAX_FILE_SIZE = MAX_FILE_SIZE_MB * 1024 * 1024

# Number of rows that the page can ask for at once.
MAX_ROWS = 200


class DraftError(Exception):
    """A request that we refuse. The message is shown to the user."""

    status_code = 422


class NotFoundError(DraftError):
    """The draft or the specimen does not exist."""

    status_code = 404


class AlreadySubmittedError(DraftError):
    """A submitted draft cannot be changed any more."""

    status_code = 409


class DraftHasErrorsError(DraftError):
    """A draft with errors cannot be submitted."""

    status_code = 409


class FileTooLargeError(DraftError):
    """The data file is too large."""

    status_code = 413


# The page saves several forms at the same time, and each save writes the whole
# draft. Without a lock, a save would erase the others. A draft always uses the same
# lock, and a few locks are enough for all the drafts.
_LOCKS = [threading.Lock() for _ in range(64)]


def _get_lock(draft_id: str) -> threading.Lock:
    return _LOCKS[hash(draft_id) % len(_LOCKS)]


def _load_draft(draft_id: str) -> Draft:
    draft = draft_storage.load_draft(draft_id)
    if draft is None:
        raise NotFoundError("This upload does not exist any more.")
    return draft


@contextmanager
def _edit_draft(draft_id: str) -> Iterator[Draft]:
    """Give a draft to change. It is saved at the end, if there is no error."""
    with _get_lock(draft_id):
        draft = _load_draft(draft_id)
        if draft.status is DraftStatus.SUBMITTED:
            raise AlreadySubmittedError("This upload is already submitted.")
        yield draft
        draft_storage.save_draft(draft)


def _find_specimen(draft: Draft, specimen_id: str) -> SpecimenDraft:
    """Find a specimen of the list."""
    for specimen in draft.specimens:
        if specimen.specimen_id == specimen_id:
            return specimen
    raise NotFoundError("This specimen does not exist any more.")


def _find_file_owner(draft: Draft, specimen_id: str) -> SpecimenDraft:
    """Find a specimen, or the file of aggregated data: both have a file to correct."""
    if specimen_id == draft.aggregated_file.specimen_id:
        return draft.aggregated_file
    return _find_specimen(draft, specimen_id)


def _check_keys(answers: dict, fields: dict) -> None:
    """Refuse the fields that we do not know, rather than lose them silently."""
    unknown = sorted(answers.keys() - fields.keys())
    if unknown:
        raise DraftError(f"Unknown fields: {', '.join(unknown)}.")


def _get_file(draft: Draft, specimen: SpecimenDraft) -> LoadedFile | None:
    if specimen.data_file is None:
        return None
    return draft_storage.get_data_file(draft.draft_id, specimen.data_file)


def _get_files(draft: Draft) -> dict[str, LoadedFile | None]:
    return {
        specimen.specimen_id: _get_file(draft, specimen)
        for specimen in check_runner.get_specimens(draft)
    }


def _get_table(draft: Draft, specimen: SpecimenDraft) -> RawTable:
    """Return the file of a specimen, with the corrections of the user."""
    file = _get_file(draft, specimen)
    if file is None:
        raise DraftError("There is no data file.")
    column_list = get_column_list(specimen, draft.experiment_values)
    table = TABLE_CACHE.get(file, specimen, column_list).table
    if table is None:
        raise DraftError("The data file cannot be read.")
    return table.raw_table


# --- The draft and its forms ---


def create_draft() -> Draft:
    """Start an upload. We also use this moment to delete the old drafts."""
    draft_storage.delete_old_drafts()
    draft = draft_storage.create_draft()
    draft_storage.save_draft(draft)
    return draft


def get_draft(draft_id: str) -> Draft:
    """Return a draft, for example when the user comes back later."""
    # Windows cannot replace a file while we read it.
    with _get_lock(draft_id):
        return _load_draft(draft_id)


def save_experiment(
    draft_id: str, answers: dict[str, FieldValue]
) -> ExperimentFeedback:
    """Save the experiment form, and check it with all the specimens."""
    _check_keys(answers, EXPERIMENT_FIELDS_BY_KEY)
    with _edit_draft(draft_id) as draft:
        draft.experiment_values = answers
    return ExperimentFeedback(
        findings=run_experiment_checks(answers),
        form_state=_get_form_state(answers),
        field_dimensions={
            field.key: get_field_dimension(field, answers)
            for field in EXPERIMENT_FIELDS
        },
        specimens_feedback=_check_specimens(draft),
    )


def save_specimen(
    draft_id: str, specimen_id: str, answers: dict[str, FieldValue]
) -> SpecimenFeedback:
    """Save the form of one specimen, and check this specimen."""
    _check_keys(answers, SPECIMEN_FIELDS_BY_KEY)
    with _edit_draft(draft_id) as draft:
        specimen = _find_specimen(draft, specimen_id)
        specimen.field_values = answers
    return _check_specimen(draft, specimen)


# --- The list of specimens ---


def add_specimen(draft_id: str) -> Draft:
    """Add an empty specimen at the end."""
    with _edit_draft(draft_id) as draft:
        draft.specimens.append(SpecimenDraft(specimen_id=uuid4().hex))
    return draft


def move_specimen(draft_id: str, specimen_id: str, position: int) -> Draft:
    """Give a specimen a new position. The first position is 0."""
    with _edit_draft(draft_id) as draft:
        specimen = _find_specimen(draft, specimen_id)
        if not 0 <= position < len(draft.specimens):
            raise DraftError("This position is not in the list of specimens.")
        draft.specimens.remove(specimen)
        draft.specimens.insert(position, specimen)
    return draft


def remove_specimen(draft_id: str, specimen_id: str) -> Draft:
    """Remove a specimen and its file."""
    with _edit_draft(draft_id) as draft:
        specimen = _find_specimen(draft, specimen_id)
        draft.specimens.remove(specimen)
    TABLE_CACHE.forget(specimen_id)
    if specimen.data_file:
        draft_storage.delete_data_file(draft_id, specimen.data_file)
    return draft


# --- The data files and their corrections ---


def save_data_file(
    draft_id: str, specimen_id: str, uploaded_name: str, content: bytes
) -> Draft:
    """Give a file to a specimen. The corrections of the old file are removed."""
    if len(content) > MAX_FILE_SIZE:
        raise FileTooLargeError(f"The file is larger than {MAX_FILE_SIZE_MB} MB.")
    with _edit_draft(draft_id) as draft:
        specimen = _find_file_owner(draft, specimen_id)
        old_file = specimen.data_file
        specimen.data_file = draft_storage.save_data_file(
            draft_id, uploaded_name, content
        )
        specimen.column_overrides = {}
        specimen.cell_edits = []
    # Only now: if the draft was not saved, it would still need its old file.
    if old_file:
        draft_storage.delete_data_file(draft_id, old_file)
    return draft


def correct_column(
    draft_id: str, specimen_id: str, column_index: int, override: ColumnOverride
) -> Draft:
    """Save what the user says about a column. An empty correction removes it."""
    with _edit_draft(draft_id) as draft:
        specimen = _find_file_owner(draft, specimen_id)
        key = override.concept_key
        column_list = get_column_list(specimen, draft.experiment_values)
        if key is not None and key not in column_list.by_key:
            raise DraftError(f"Unknown column '{key}'.")
        if not 0 <= column_index < len(_get_table(draft, specimen).headers):
            raise DraftError("This column is not in the file.")
        specimen.column_overrides[column_index] = override
        if override == ColumnOverride():
            del specimen.column_overrides[column_index]
    return draft


def correct_cells(
    draft_id: str, specimen_id: str, new_values: list[NewCellValue]
) -> Draft:
    """Save the cells corrected by the user. The value of the file removes it."""
    with _edit_draft(draft_id) as draft:
        specimen = _find_file_owner(draft, specimen_id)
        cells = _get_table(draft, specimen).cells
        edits = {
            (edit.row_number, edit.column_index): edit for edit in specimen.cell_edits
        }
        for cell in new_values:
            place = (cell.row_number, cell.column_index)
            row = cell.row_number - FIRST_DATA_ROW_NUMBER
            if not (0 <= row < len(cells) and 0 <= cell.column_index < cells.shape[1]):
                raise DraftError(
                    f"Row {cell.row_number}, column {cell.column_index + 1} is not in "
                    "the data of the file."
                )
            # The table already has the old corrections: keep the value of the file.
            old_edit = edits.pop(place, None)
            old_value = old_edit.old_value if old_edit else cells.iat[row, place[1]]
            if cell.new_value != old_value:
                edits[place] = CellEdit(**cell.dict(), old_value=old_value)
        specimen.cell_edits = list(edits.values())
    return draft


def get_rows(
    draft_id: str, specimen_id: str, first_row: int, last_row: int
) -> FileRows:
    """Return some rows of a file, to show the cells around a problem."""
    draft = get_draft(draft_id)
    specimen = _find_file_owner(draft, specimen_id)
    table = _get_table(draft, specimen)
    start = max(first_row - FIRST_DATA_ROW_NUMBER, 0)
    end = min(last_row - FIRST_DATA_ROW_NUMBER + 1, start + MAX_ROWS)
    rows = table.cells.iloc[start : max(start, end)]
    row_numbers = [get_row_number(row) for row in rows.index]
    return FileRows(
        headers=table.headers,
        rows=[
            FileRow(row_number=number, cells=cells)
            for number, cells in zip(row_numbers, rows.to_numpy().tolist())
        ],
        edited_cells=[
            EditedCell(**edit.dict())
            for edit in specimen.cell_edits
            if edit.row_number in row_numbers
        ],
    )


# --- The checks ---


def check_draft(draft_id: str) -> CheckReport:
    """Run all the checks. The report says if the draft can be submitted."""
    draft = get_draft(draft_id)
    return check_runner.run_all_checks(draft, _get_files(draft))


def submit_draft(session: Session, draft_id: str) -> SubmissionReceipt:
    """
    Store a draft as a dataset. After that, the draft can no longer be changed.

    The draft stays locked during the whole work, so a double click cannot submit twice.
    """
    with _edit_draft(draft_id) as draft:
        files = _get_files(draft)
        report = check_runner.run_all_checks(draft, files)
        if not report.can_submit:
            raise DraftHasErrorsError(
                "This upload still has errors. Correct them before you submit."
            )
        submission = store_submission(session, draft, files, report)
        draft.status = DraftStatus.SUBMITTED
    return SubmissionReceipt(
        submission_id=submission.id, has_results=submission.status != "failed"
    )


def check_specimen(draft_id: str, specimen_id: str) -> SpecimenFeedback:
    """Check one specimen, after a change of its file."""
    draft = get_draft(draft_id)
    return _check_specimen(draft, _find_file_owner(draft, specimen_id))


def compare_specimens(draft_id: str) -> ComparisonFeedback:
    """Compare the specimens with each other, after a change of one form."""
    return _compare_specimens(get_draft(draft_id))


def _check_specimen(draft: Draft, specimen: SpecimenDraft) -> SpecimenFeedback:
    return check_runner.check_specimen(
        specimen, draft.experiment_values, _get_file(draft, specimen)
    )


def _compare_specimens(draft: Draft) -> ComparisonFeedback:
    return ComparisonFeedback(findings=check_runner.compare_specimens(draft))


def _check_specimens(draft: Draft) -> SpecimensFeedback:
    return SpecimensFeedback(
        specimens=[
            _check_specimen(draft, specimen)
            for specimen in check_runner.get_specimens(draft)
        ],
        comparison=_compare_specimens(draft),
    )


def _get_form_state(answers: dict) -> FormState:
    return FormState(
        visible_experiment_fields=sorted(get_visible_experiment_field_keys(answers)),
        required_experiment_fields=sorted(get_required_experiment_field_keys(answers)),
        visible_specimen_fields=sorted(get_visible_specimen_field_keys(answers)),
        required_specimen_fields=sorted(get_required_specimen_field_keys(answers)),
        is_aggregated=is_aggregated(answers),
    )
