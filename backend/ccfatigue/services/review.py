"""
The review of the submissions by the admins.

An admin reads a submission, then approves or rejects it. The data cannot be changed.
"""
from datetime import datetime, timezone

from fastapi import HTTPException
from sqlalchemy.orm import Session

from ccfatigue.models.admin_api import (
    OriginalFile,
    SubmissionDetail,
    SubmissionSummary,
)
from ccfatigue.models.database import (
    DataFile,
    Experiment,
    Submission,
    Test,
    UserAccount,
)

WAITING = "waiting for approval"


def list_submissions(session: Session) -> list[SubmissionSummary]:
    """List all the submissions: those that wait first, then the newest."""
    rows = (
        session.query(Submission, Experiment)
        .join(Experiment, Experiment.id == Submission.experiment_id)
        .order_by(Submission.status != WAITING, Submission.id.desc())
    )
    return [SubmissionSummary(**_summarize(*row)) for row in rows]


def get_submission(session: Session, submission_id: int) -> SubmissionDetail:
    """Return all that the admin needs to decide."""
    submission = _find(session, submission_id)
    experiment = session.get(Experiment, submission.experiment_id)
    reviewer = submission.reviewed_by and session.get(
        UserAccount, submission.reviewed_by
    )
    files = (
        session.query(DataFile.id, DataFile.original_name, Test.sequential_number)
        .outerjoin(Test, Test.id == DataFile.test_id)
        .filter(DataFile.submission_id == submission_id)
        .filter(DataFile.kind == "original upload")
        .order_by(DataFile.id)
    )
    return SubmissionDetail(
        **_summarize(submission, experiment),
        uploader_email=submission.uploader_email,
        reviewed_at=submission.reviewed_at,
        reviewed_by=reviewer.email if reviewer else None,
        rejection_reason=submission.rejection_reason,
        check_report=submission.check_report,
        corrections=submission.corrections or [],
        files=[OriginalFile(**file) for file in files],
        experiment=experiment,
        tests=sorted(experiment.tests, key=lambda test: test.sequential_number or 0),
    )


def get_original_file(session: Session, submission_id: int, file_id: int) -> DataFile:
    """Find a file of the uploader. The other files are not for download."""
    file = (
        session.query(DataFile)
        .filter_by(id=file_id, submission_id=submission_id, kind="original upload")
        .one_or_none()
    )
    if file is None:
        raise HTTPException(404, "File not found")
    return file


def approve(session: Session, submission_id: int, admin: UserAccount) -> None:
    """Publish the dataset. It needs its results, so a failed one is refused."""
    _decide(session, submission_id, admin, "approved", [WAITING])


def reject(
    session: Session, submission_id: int, admin: UserAccount, reason: str
) -> Submission:
    """Refuse the dataset. It stays hidden."""
    allowed = [WAITING, "failed"]
    return _decide(session, submission_id, admin, "rejected", allowed, reason)


def _decide(session, submission_id, admin, status, allowed, reason=None) -> Submission:
    # The lock makes a second admin wait, and then read the decision of the first one.
    submission = _find(session, submission_id, with_for_update=True)
    require_status(submission, allowed)
    submission.status = status
    submission.reviewed_at = datetime.now(timezone.utc)
    submission.reviewed_by = admin.id
    submission.rejection_reason = reason
    session.commit()
    return submission


def require_status(submission: Submission, allowed: list[str]) -> None:
    """Refuse an action that does not apply to the status of the submission."""
    if submission.status not in allowed:
        raise HTTPException(
            409, f"This is not possible: the submission is '{submission.status}'."
        )


def _find(session: Session, submission_id: int, **options) -> Submission:
    submission = session.get(Submission, submission_id, **options)
    if submission is None:
        raise HTTPException(404, "Submission not found")
    return submission


def _summarize(submission: Submission, experiment: Experiment) -> dict:
    return {
        "id": submission.id,
        "status": submission.status,
        "created_at": submission.created_at,
        "researcher": experiment.researcher,
        "laboratory": experiment.laboratory,
        "experiment_type": experiment.experiment_type,
    }
