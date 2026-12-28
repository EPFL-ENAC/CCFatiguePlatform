"""The answers of the admin routes."""
from datetime import datetime

from pydantic import BaseModel, constr

from ccfatigue.models.api import ExperimentModel, TestModel


class SubmissionSummary(BaseModel):
    """One line of the list of submissions."""

    id: int
    status: str
    created_at: datetime
    researcher: str | None
    laboratory: str | None
    experiment_type: str | None


class OriginalFile(BaseModel):
    """A file of the uploader. It has no specimen if it is about the whole dataset."""

    id: int
    original_name: str | None
    sequential_number: int | None


class SubmissionDetail(SubmissionSummary):
    """All that the admin needs to decide."""

    uploader_email: str | None
    reviewed_at: datetime | None
    reviewed_by: str | None  # email of the admin
    rejection_reason: str | None
    check_report: dict | None  # see CheckReport in upload/findings.py
    corrections: list[dict]  # see _list_corrections in upload/submission.py
    files: list[OriginalFile]
    experiment: ExperimentModel
    tests: list[TestModel]


class Rejection(BaseModel):
    """Why the dataset is refused. The uploader receives this text."""

    reason: constr(strip_whitespace=True, min_length=1, max_length=5000)


class RejectionReceipt(BaseModel):
    """If the email was not sent, the admin must write to the uploader."""

    is_email_sent: bool


class ManagedExperiment(BaseModel):
    """A published or hidden experiment."""

    id: int
    submission_id: int
    is_hidden: bool
    data_level: str
    researcher: str | None
    laboratory: str | None
    experiment_type: str | None
    date: str | None
    calculated_at: datetime | None  # the oldest result, None for aggregated data


class RecalculationReceipt(BaseModel):
    """The experiments that keep their old results, because of an error."""

    failed_ids: list[int]


class AdminInList(BaseModel):
    """A person who can log in to the admin pages."""

    id: int
    email: str
    name: str | None

    class Config:
        orm_mode = True


class NewAdmin(BaseModel):
    """The person to add. EPFL confirms this email at the login."""

    email: str
    name: str | None
