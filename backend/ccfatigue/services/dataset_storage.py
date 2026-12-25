"""
Store a new dataset: its rows in the database, and its files in the file storage.

Used by the upload page, and by the import of the Data folder.
"""
from contextlib import contextmanager
from typing import Iterator

from sqlalchemy.orm import Session

from ccfatigue.models.database import DataFile, Experiment, Submission
from ccfatigue.services import file_storage


@contextmanager
def store_dataset(
    session: Session, submission: Submission, experiment: Experiment
) -> Iterator[None]:
    """
    Store a dataset completely, or not at all.

    The ids exist inside the "with" block, where the caller stores the files. After an
    error, no row and no file stay behind.
    """
    try:
        session.add_all([submission, experiment])
        # The database gives the ids, needed to name the files.
        session.flush()
        submission.experiment_id = experiment.id
        yield
        session.commit()
    except Exception:
        submission_id, test_ids = submission.id, [test.id for test in experiment.tests]
        session.rollback()
        if submission_id is not None:
            file_storage.delete_submission(submission_id)
        for test_id in test_ids:
            if test_id is not None:
                file_storage.delete_test(test_id)
        raise


def store_measurements(
    session: Session, submission_id: int, test_id: int, name: str, content: bytes
) -> None:
    """Store the clean measurements of a specimen."""
    path = file_storage.save_measurements(test_id, content)
    _add_row(session, submission_id, test_id, "measurements", path, name)


def store_original(
    session: Session,
    submission_id: int,
    test_id: int | None,
    number: int,
    name: str,
    content: bytes,
) -> None:
    """Store a file exactly as the researcher sent it."""
    path = file_storage.save_original(submission_id, number, name, content)
    _add_row(session, submission_id, test_id, "original upload", path, name)


def _add_row(session, submission_id, test_id, kind, path, original_name) -> None:
    session.add(
        DataFile(
            submission_id=submission_id,
            test_id=test_id,
            kind=kind,
            path=path,
            original_name=original_name,
        )
    )
