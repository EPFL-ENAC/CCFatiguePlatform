"""
Findings: the problems found by the checks, and the report shown to the user.
"""
from datetime import datetime
from enum import Enum
from typing import Literal

from pydantic import BaseModel


class Severity(str, Enum):
    """How serious a finding is. Only an error blocks the submission."""

    ERROR = "error"
    WARNING = "warning"
    INFO = "info"


class FindingLocation(BaseModel):
    """The place of a finding, so that the website can take the user there."""

    scope: Literal["experiment", "specimen", "column", "cell", "draft"]
    field_key: str | None = None
    specimen_id: str | None = None
    column_index: int | None = None  # the first column is 0
    row_number: int | None = None  # as in Excel: the header is row 1


class Finding(BaseModel):
    """One problem, or one piece of information."""

    code: str  # name that never changes, for example "CYCLES_DECREASE"
    severity: Severity
    message: str
    location: FindingLocation
    raw_value: str | None = None  # the value as the user wrote it
    suggestion: str | None = None  # how to correct it


class ColumnSummary(BaseModel):
    """What we understood of one column of a file."""

    column_index: int
    raw_header: str
    concept_key: str | None  # key of the column, see measurement_columns.py
    unit_symbol: str | None
    canonical_unit_symbol: str | None  # the unit that we store
    status: Literal[
        "recognized",
        "unknown_name",
        "unknown_unit",
        "wrong_dimension",
        "ignored",
        "duplicate",
    ]
    source: Literal["automatic", "user"]  # "user": corrected by hand


class SpecimenSummary(BaseModel):
    """What we understood of the file of one specimen."""

    specimen_id: str
    row_count: int
    columns: list[ColumnSummary]


class SpecimenFeedback(BaseModel):
    """The problems of one specimen: its form, its file, and both together."""

    findings: list[Finding]
    summary: SpecimenSummary


class CheckReport(BaseModel):
    """The result of all the checks of one dataset."""

    findings: list[Finding]
    error_count: int
    warning_count: int
    can_submit: bool
    specimens: list[SpecimenSummary]
    checked_at: datetime


def make_finding(
    code: str,
    severity: Severity,
    message: str,
    raw_value: str | None = None,
    suggestion: str | None = None,
    **location,
) -> Finding:
    """Create a finding. The other arguments are those of FindingLocation."""
    return Finding(
        code=code,
        severity=severity,
        message=message,
        location=FindingLocation(**location),
        raw_value=raw_value,
        suggestion=suggestion,
    )
