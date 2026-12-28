"""
What a draft contains: the answers of the forms, the files and the corrections.

The file of the user never changes. The corrections are kept next to it, and
applied each time that we read it.
"""
from datetime import datetime, timezone
from enum import Enum

from pydantic import (
    BaseModel,
    Field,
    StrictBool,
    StrictFloat,
    StrictInt,
    StrictStr,
    validator,
)


def utc_now() -> datetime:
    """Return the current time, with its time zone."""
    return datetime.now(timezone.utc)


class FieldValue(BaseModel):
    """The answer given to one field, exactly as entered."""

    # The strict types keep the answer as it is: 5 does not become "5".
    value: StrictBool | StrictInt | StrictFloat | StrictStr | list | None = None
    unit: str | None = None  # None: the unit that we store

    class Config:
        @staticmethod
        def schema_extra(schema: dict, model) -> None:
            """
            Describe the value as "anything".

            The JavaScript client created from this description would lose the
            value if it had several types.
            """
            schema["properties"]["value"] = {"title": "Value"}


class ColumnOverride(BaseModel):
    """What the user corrected for one column. None keeps what we understood."""

    concept_key: str | None = None  # see ColumnList
    unit: str | None = None
    is_ignored: bool = False


class CellEdit(BaseModel):
    """One cell corrected by the user."""

    row_number: int  # as in Excel: the header is row 1
    column_index: int  # the first column is 0
    old_value: str
    new_value: str
    edited_at: datetime = Field(default_factory=utc_now)


class DataFileInfo(BaseModel):
    """The data file of a specimen."""

    original_filename: str  # on the computer of the user
    stored_filename: str
    uploaded_at: datetime = Field(default_factory=utc_now)


class SpecimenDraft(BaseModel):
    """One specimen."""

    specimen_id: str  # stays the same when the order of the specimens changes
    field_values: dict[str, FieldValue] = Field(default_factory=dict)
    data_file: DataFileInfo | None = None
    column_overrides: dict[int, ColumnOverride] = Field(default_factory=dict)
    cell_edits: list[CellEdit] = Field(default_factory=list)
    is_aggregated: bool = False  # one file for all the specimens, and no form


class DraftStatus(str, Enum):
    """A submitted draft cannot be changed any more."""

    EDITING = "editing"
    SUBMITTED = "submitted"


class Draft(BaseModel):
    """One upload: an experiment and its specimens, in the order of the page."""

    draft_id: str
    status: DraftStatus = DraftStatus.EDITING
    created_at: datetime = Field(default_factory=utc_now)
    experiment_values: dict[str, FieldValue] = Field(default_factory=dict)
    # Both stay when the user changes the kind of data. Only one of them is used.
    specimens: list[SpecimenDraft] = Field(default_factory=list)
    aggregated_file: SpecimenDraft | None = None

    @validator("aggregated_file", always=True)
    def always_have_an_aggregated_file(cls, file, values) -> SpecimenDraft:
        """Its id is the one of the draft, so it never changes."""
        return file or SpecimenDraft(specimen_id=values["draft_id"], is_aggregated=True)
