"""
Handle /intake requests: the upload of a new dataset.

Each route calls one function of draft_service.py. The routes are not "async",
because the checks of a large file take time: FastAPI then runs them aside, and the
other visitors do not wait.
"""
from fastapi import APIRouter, BackgroundTasks, Depends, File, Request, UploadFile
from fastapi.responses import JSONResponse
from sqlalchemy.orm import Session

from ccfatigue.auth.admin_list import get_admin_emails
from ccfatigue.intake.drafts import draft_service
from ccfatigue.intake.drafts.draft_messages import (
    ComparisonFeedback,
    ExperimentFeedback,
    FileRows,
    NewCellValue,
    SubmissionReceipt,
)
from ccfatigue.intake.drafts.draft_models import ColumnOverride, Draft, FieldValue
from ccfatigue.intake.findings import CheckReport, SpecimenFeedback
from ccfatigue.intake.reading.table_reader import SUPPORTED_EXTENSIONS
from ccfatigue.intake.vocabulary import build_vocabulary_payload
from ccfatigue.services.database import get_sync_session
from ccfatigue.services.emails import announce_submission
from ccfatigue.services.limits import DRAFTS, SUBMISSIONS, get_limited_address

router = APIRouter(
    prefix="/intake",
    tags=["intake"],
)

DRAFT = "/drafts/{draft_id}"
SPECIMEN = f"{DRAFT}/specimens/{{specimen_id}}"


def answer_draft_error(
    _request: Request, error: draft_service.DraftError
) -> JSONResponse:
    """Send the message of a refused request to the page."""
    return JSONResponse(status_code=error.status_code, content={"detail": str(error)})


@router.get("/vocabulary")
def get_vocabulary() -> dict:
    """
    Get the fields, the columns, the units and the types of files
    """
    return {
        **build_vocabulary_payload(),
        "file_extensions": SUPPORTED_EXTENSIONS,
    }


@router.post("/drafts", response_model=Draft)
def create_draft(address: str | None = Depends(get_limited_address)):
    """
    Start a new upload
    """
    with DRAFTS.count(address):
        return draft_service.create_draft()


@router.get(DRAFT, response_model=Draft)
def get_draft(draft_id: str):
    """
    Get an upload, to continue it later
    """
    return draft_service.get_draft(draft_id)


@router.get(f"{DRAFT}/check", response_model=CheckReport)
def check_draft(draft_id: str):
    """
    Run all the checks, and tell if the upload can be submitted
    """
    return draft_service.check_draft(draft_id)


@router.post(f"{DRAFT}/submit", response_model=SubmissionReceipt)
def submit_draft(
    draft_id: str,
    background_tasks: BackgroundTasks,
    address: str | None = Depends(get_limited_address),
    session: Session = Depends(get_sync_session),
):
    """
    Submit an upload. It stays hidden until an admin approves it
    """
    with SUBMISSIONS.count(address):
        receipt = draft_service.submit_draft(session, draft_id)
    # After the answer: the uploader does not wait for the email.
    background_tasks.add_task(
        announce_submission, get_admin_emails(session), receipt.submission_id
    )
    return receipt


@router.put(f"{DRAFT}/experiment", response_model=ExperimentFeedback)
def save_experiment(draft_id: str, answers: dict[str, FieldValue]):
    """
    Save the experiment form, and check it with all the specimens
    """
    return draft_service.save_experiment(draft_id, answers)


@router.post(f"{DRAFT}/specimens", response_model=Draft)
def add_specimen(draft_id: str):
    """
    Add an empty specimen at the end
    """
    return draft_service.add_specimen(draft_id)


@router.get(f"{DRAFT}/specimens/comparison", response_model=ComparisonFeedback)
def compare_specimens(draft_id: str):
    """
    Compare the specimens with each other
    """
    return draft_service.compare_specimens(draft_id)


@router.put(SPECIMEN, response_model=SpecimenFeedback)
def save_specimen(draft_id: str, specimen_id: str, answers: dict[str, FieldValue]):
    """
    Save the form of one specimen, and check it
    """
    return draft_service.save_specimen(draft_id, specimen_id, answers)


@router.delete(SPECIMEN, response_model=Draft)
def remove_specimen(draft_id: str, specimen_id: str):
    """
    Remove a specimen and its file
    """
    return draft_service.remove_specimen(draft_id, specimen_id)


@router.get(f"{SPECIMEN}/check", response_model=SpecimenFeedback)
def check_specimen(draft_id: str, specimen_id: str):
    """
    Check one specimen
    """
    return draft_service.check_specimen(draft_id, specimen_id)


@router.put(f"{SPECIMEN}/position", response_model=Draft)
def move_specimen(draft_id: str, specimen_id: str, position: int):
    """
    Move a specimen in the list. The first position is 0
    """
    return draft_service.move_specimen(draft_id, specimen_id, position)


@router.put(f"{SPECIMEN}/file", response_model=Draft)
def save_data_file(draft_id: str, specimen_id: str, file: UploadFile = File(...)):
    """
    Send the data file of a specimen
    """
    # One byte more than the limit is enough to know that the file is too large.
    content = file.file.read(draft_service.MAX_FILE_SIZE + 1)
    return draft_service.save_data_file(draft_id, specimen_id, file.filename, content)


@router.get(f"{SPECIMEN}/rows", response_model=FileRows)
def get_rows(draft_id: str, specimen_id: str, first_row: int, last_row: int):
    """
    Get some rows of a data file. The header is row 1
    """
    return draft_service.get_rows(draft_id, specimen_id, first_row, last_row)


@router.put(f"{SPECIMEN}/columns/{{column_index}}", response_model=Draft)
def correct_column(
    draft_id: str, specimen_id: str, column_index: int, override: ColumnOverride
):
    """
    Correct the meaning or the unit of a column
    """
    return draft_service.correct_column(draft_id, specimen_id, column_index, override)


@router.patch(f"{SPECIMEN}/cells", response_model=Draft)
def correct_cells(draft_id: str, specimen_id: str, new_values: list[NewCellValue]):
    """
    Correct some cells of a data file
    """
    return draft_service.correct_cells(draft_id, specimen_id, new_values)
