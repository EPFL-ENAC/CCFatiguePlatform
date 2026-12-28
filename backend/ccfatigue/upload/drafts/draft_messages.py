"""
What the upload page and the backend send to each other, besides the draft.
"""
from pydantic import BaseModel

from ccfatigue.upload.findings import Finding, SpecimenFeedback


class NewCellValue(BaseModel):
    """A cell that the user corrects."""

    row_number: int  # as in Excel: the header is row 1
    column_index: int  # the first column is 0
    new_value: str


class FileRow(BaseModel):
    """One row of a data file."""

    row_number: int
    cells: list[str]


class EditedCell(BaseModel):
    """A cell that was corrected, with its value in the file."""

    row_number: int
    column_index: int
    old_value: str


class FileRows(BaseModel):
    """Some rows of a data file, with the corrections of the user."""

    headers: list[str]
    rows: list[FileRow]
    edited_cells: list[EditedCell]


class FormState(BaseModel):
    """The fields to show and to require. It depends on the kind of test."""

    visible_experiment_fields: list[str]
    required_experiment_fields: list[str]
    visible_specimen_fields: list[str]
    required_specimen_fields: list[str]
    is_aggregated: bool  # one file for all the specimens, instead of their forms


class ComparisonFeedback(BaseModel):
    """The problems found by comparing the specimens with each other."""

    findings: list[Finding]


class SpecimensFeedback(BaseModel):
    """The problems of all the specimens, in the order of the page."""

    specimens: list[SpecimenFeedback]
    comparison: ComparisonFeedback


class SubmissionReceipt(BaseModel):
    """What the user knows after the submission."""

    submission_id: int
    has_results: bool


class ExperimentFeedback(BaseModel):
    """
    The answer after a change of the experiment.

    The experiment decides what a specimen needs, so all of them are checked again.
    """

    findings: list[Finding]
    form_state: FormState
    # Kind of unit of each field: that of the loading rate can change.
    field_dimensions: dict[str, str | None]
    specimens_feedback: SpecimensFeedback
