"""
Handle /admin/submissions requests: the review of the submissions, only for the admins
"""
from fastapi import APIRouter, Depends, HTTPException
from fastapi.responses import FileResponse
from sqlalchemy.ext.asyncio import AsyncSession
from sqlalchemy.future import select
from sqlalchemy.orm import Session

from ccfatigue.auth.admin_session import require_admin
from ccfatigue.experiment.fatigue import FatigueTest
from ccfatigue.experiment.quasi_static import QuasiStaticTest
from ccfatigue.experiment.stored_results import read_results
from ccfatigue.models.admin_api import (
    Rejection,
    RejectionReceipt,
    SubmissionDetail,
    SubmissionSummary,
)
from ccfatigue.models.database import Experiment, Submission, Test, UserAccount
from ccfatigue.services import emails, file_storage, review
from ccfatigue.services.database import get_session, get_sync_session

router = APIRouter(
    prefix="/admin/submissions",
    tags=["admin"],
    dependencies=[Depends(require_admin)],
)

RESULT_MODELS = {"FA": FatigueTest, "QS": QuasiStaticTest}


@router.get("", response_model=list[SubmissionSummary])
def get_submissions(session: Session = Depends(get_sync_session)):
    """
    Get all the submissions, those waiting for approval first
    """
    return review.list_submissions(session)


@router.get("/{submission_id}", response_model=SubmissionDetail)
def get_submission(submission_id: int, session: Session = Depends(get_sync_session)):
    """
    Get one submission: its data, warnings, corrections and files
    """
    return review.get_submission(session, submission_id)


@router.get("/{submission_id}/tests/{test_id}")
async def get_submission_test(
    submission_id: int, test_id: int, session: AsyncSession = Depends(get_session)
):
    """
    Get the results of a specimen, as the visitors will see them
    """
    experiment_type = await session.scalar(
        select(Experiment.experiment_type)
        .join(Test, Test.experiment_id == Experiment.id)
        .join(Submission, Submission.experiment_id == Experiment.id)
        .where(Test.id == test_id, Submission.id == submission_id)
    )
    if experiment_type not in RESULT_MODELS:
        raise HTTPException(404, "No results for this test")
    return await read_results(session, test_id, RESULT_MODELS[experiment_type])


# The browser downloads it itself: the generated client does not need it.
@router.get("/{submission_id}/files/{file_id}", include_in_schema=False)
def download_original_file(
    submission_id: int, file_id: int, session: Session = Depends(get_sync_session)
):
    """
    Download a file exactly as it was uploaded
    """
    file = review.get_original_file(session, submission_id, file_id)
    return FileResponse(
        file_storage.full_path(file.path),
        # Saved and never opened by the browser, because it comes from a stranger.
        media_type="application/octet-stream",
        headers={"X-Content-Type-Options": "nosniff"},
        filename=file.original_name or f"file_{file.id}",
    )


@router.post("/{submission_id}/approve", status_code=204)
def approve_submission(
    submission_id: int,
    session: Session = Depends(get_sync_session),
    admin: UserAccount = Depends(require_admin),
) -> None:
    """
    Publish the dataset
    """
    review.approve(session, submission_id, admin)


@router.post("/{submission_id}/reject", response_model=RejectionReceipt)
def reject_submission(
    submission_id: int,
    rejection: Rejection,
    session: Session = Depends(get_sync_session),
    admin: UserAccount = Depends(require_admin),
):
    """
    Refuse the dataset, and send the reason to the uploader
    """
    submission = review.reject(session, submission_id, admin, rejection.reason)
    is_sent = emails.explain_rejection(
        submission.uploader_email, submission_id, rejection.reason
    )
    return RejectionReceipt(is_email_sent=is_sent)
