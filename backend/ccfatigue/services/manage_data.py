"""What the admins can do with the published data: hide, show, recalculate, delete."""
import logging

from fastapi import HTTPException
from sqlalchemy import func
from sqlalchemy.orm import Session

from ccfatigue.experiment.processing import process_experiment
from ccfatigue.models.admin_api import ManagedExperiment
from ccfatigue.models.database import DataFile, Experiment, Submission, Test, TestResult
from ccfatigue.services import file_storage
from ccfatigue.services.review import WAITING, require_status

logger = logging.getLogger(__name__)

MANAGED = ["approved", "hidden"]


def list_experiments(session: Session) -> list[ManagedExperiment]:
    """List the published and hidden experiments, the newest first."""
    rows = (
        session.query(
            Experiment.id,
            Experiment.researcher,
            Experiment.laboratory,
            Experiment.experiment_type,
            Experiment.data_level,
            Experiment.date,
            Submission.id.label("submission_id"),
            (Submission.status == "hidden").label("is_hidden"),
            func.min(TestResult.calculated_at).label("calculated_at"),
        )
        .join(Submission, Submission.experiment_id == Experiment.id)
        .outerjoin(Test, Test.experiment_id == Experiment.id)
        .outerjoin(TestResult, TestResult.test_id == Test.id)
        .filter(Submission.status.in_(MANAGED))
        .group_by(Experiment.id, Submission.id)
        .order_by(Experiment.id.desc())
    )
    return [ManagedExperiment(**row) for row in rows]


def hide(session: Session, experiment_id: int) -> None:
    submission = _lock_submission(session, experiment_id, ["approved"])
    submission.status = "hidden"
    session.commit()


def show(session: Session, experiment_id: int) -> None:
    submission = _lock_submission(session, experiment_id, ["hidden"])
    submission.status = "approved"
    session.commit()


def recalculate(session: Session, experiment_id: int) -> None:
    """Replace the results. After an error, the old ones stay."""
    # A submission without results gets another chance, after a correction of the code.
    submission = _lock_submission(session, experiment_id, [*MANAGED, "failed"])
    try:
        process_experiment(session, session.get(Experiment, experiment_id))
        if submission.status == "failed":
            submission.status = WAITING
        session.commit()
    except Exception:
        session.rollback()
        logger.exception("Experiment %s: the calculation failed", experiment_id)
        raise HTTPException(
            409,
            "The calculation failed, so nothing has changed. "
            "The logs of the server contain the error.",
        )


def recalculate_all(session: Session) -> list[int]:
    """Recalculate each experiment. Return the ids of those that failed."""
    failed_ids = []
    for experiment in list_experiments(session):
        try:
            recalculate(session, experiment.id)
        except HTTPException:
            session.rollback()
            failed_ids.append(experiment.id)
    return failed_ids


def delete(session: Session, experiment_id: int) -> None:
    """Delete an experiment with its specimens, results, submission and files."""
    submission = _lock_submission(session, experiment_id, MANAGED)
    experiment = session.get(Experiment, experiment_id)
    submission_id, test_ids = submission.id, [test.id for test in experiment.tests]
    session.query(DataFile).filter_by(submission_id=submission_id).delete()
    session.query(TestResult).filter(TestResult.test_id.in_(test_ids)).delete()
    session.delete(submission)
    session.flush()
    session.delete(experiment)  # with its specimens
    session.commit()
    # The files are last: if the database refuses, nothing is lost.
    file_storage.delete_submission(submission_id)
    for test_id in test_ids:
        file_storage.delete_test(test_id)


def _lock_submission(
    session: Session, experiment_id: int, allowed: list[str]
) -> Submission:
    """Find the submission of an experiment. Another admin waits until we finish."""
    submission = (
        session.query(Submission)
        .filter_by(experiment_id=experiment_id)
        .with_for_update()
        .one_or_none()
    )
    if submission is None:
        raise HTTPException(404, "Experiment not found")
    require_status(submission, allowed)
    return submission
