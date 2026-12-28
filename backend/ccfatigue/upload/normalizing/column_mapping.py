"""
Decide what each column of a file is, and in which unit.

We read it in the header. The corrections of the user always win.
"""
from collections import Counter
from dataclasses import dataclass, field

from ccfatigue.upload.drafts.draft_models import ColumnOverride
from ccfatigue.upload.findings import ColumnSummary
from ccfatigue.upload.reading.headers import (
    ParsedHeader,
    match_column_name,
    parse_header,
)
from ccfatigue.upload.vocabulary.column_list import ColumnDefinition, ColumnList
from ccfatigue.upload.vocabulary.unit_catalog import (
    UNITS_BY_DIMENSION,
    UnitDefinition,
    find_matching_units,
    find_unit,
    get_canonical_unit,
)

STATUS_RECOGNIZED = "recognized"
STATUS_UNKNOWN_NAME = "unknown_name"
STATUS_UNKNOWN_UNIT = "unknown_unit"
STATUS_WRONG_DIMENSION = "wrong_dimension"
STATUS_IGNORED = "ignored"
STATUS_DUPLICATE = "duplicate"

SOURCE_AUTOMATIC = "automatic"
SOURCE_USER = "user"


@dataclass
class ResolvedColumn:
    """What we understood of one column."""

    column_index: int
    parsed_header: ParsedHeader
    concept: ColumnDefinition | None = None
    unit_text: str | None = None  # as written by the user
    unit: UnitDefinition | None = None
    status: str = STATUS_UNKNOWN_NAME
    source: str = SOURCE_AUTOMATIC
    suggestions: list[str] = field(default_factory=list)
    is_known_ignored: bool = False  # column of the old files, not used any more

    @property
    def is_recognized(self) -> bool:
        """Tell if the column can be used."""
        return self.status == STATUS_RECOGNIZED

    @property
    def is_header_empty(self) -> bool:
        """Tell if we cannot know the column because it has no name."""
        return self.status == STATUS_UNKNOWN_NAME and self.parsed_header.name == ""


def _get_unit_status(column: ResolvedColumn) -> str:
    """Return the status of a column whose name is known."""
    if column.unit is not None:
        return STATUS_RECOGNIZED
    # The unit exists, but for something else: "Load [mm]".
    if column.unit_text is not None and find_matching_units(column.unit_text):
        return STATUS_WRONG_DIMENSION
    return STATUS_UNKNOWN_UNIT


def _resolve_column(
    column_index: int,
    raw_header: str,
    override: ColumnOverride,
    column_list: ColumnList,
) -> ResolvedColumn:
    """Find the name and the unit of one column."""
    header = parse_header(raw_header)
    column = ResolvedColumn(column_index, header)
    if override != ColumnOverride():
        column.source = SOURCE_USER

    if override.is_ignored:
        column.status = STATUS_IGNORED
        return column

    if override.concept_key:
        column.concept = column_list.by_key.get(override.concept_key)
    else:
        match = match_column_name(header.name, column_list)
        if match.is_known_ignored:
            column.status = STATUS_IGNORED
            column.is_known_ignored = True
            return column
        column.concept = match.concept
        column.suggestions = match.suggestions
    if column.concept is None:
        return column

    column.unit_text = header.unit if override.unit is None else override.unit
    if column.unit_text is not None:
        column.unit = find_unit(column.unit_text, column.concept.dimension)
    elif (
        column.concept.is_unit_optional
        or len(UNITS_BY_DIMENSION[column.concept.dimension]) == 1
    ):
        # The number of cycles has only one possible unit: do not ask for it.
        column.unit = get_canonical_unit(column.concept.dimension)
    column.status = _get_unit_status(column)
    return column


def resolve_column_mappings(
    headers: list[str],
    overrides: dict[int, ColumnOverride],
    column_list: ColumnList,
) -> list[ResolvedColumn]:
    """
    Find the name and the unit of each column.

    If two columns mean the same thing, we use none of them: the user must choose.
    """
    columns = [
        _resolve_column(
            index, header, overrides.get(index, ColumnOverride()), column_list
        )
        for index, header in enumerate(headers)
    ]
    counts = Counter(column.concept.key for column in columns if column.is_recognized)
    for column in columns:
        if column.is_recognized and counts[column.concept.key] > 1:
            column.status = STATUS_DUPLICATE
    return columns


def to_column_summary(column: ResolvedColumn) -> ColumnSummary:
    """Describe a column for the report."""
    concept = column.concept
    return ColumnSummary(
        column_index=column.column_index,
        raw_header=column.parsed_header.raw_header,
        concept_key=concept.key if concept else None,
        unit_symbol=column.unit.symbol if column.unit else column.unit_text,
        canonical_unit_symbol=(
            get_canonical_unit(concept.dimension).symbol if concept else None
        ),
        status=column.status,
        source=column.source,
    )
