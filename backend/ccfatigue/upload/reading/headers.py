"""
Understand the header of a column: "Load [kN]" is the column Load, in kN.
"""
import difflib
import re
from dataclasses import dataclass, field

from ccfatigue.upload.vocabulary.check_thresholds import (
    COLUMN_NAME_SUGGESTION_COUNT,
    COLUMN_NAME_SUGGESTION_CUTOFF,
)
from ccfatigue.upload.vocabulary.column_list import (
    ColumnDefinition,
    ColumnList,
    normalize_column_name,
)

# "name [unit]" or "name (unit)". The name can also contain brackets:
# "Strain (axial) [%]".
HEADER_PATTERN = re.compile(r"(.+)[\[(]([^\[\]()]*)[\])]", re.DOTALL)


@dataclass(frozen=True)
class ParsedHeader:
    """The name and the unit of a header."""

    raw_header: str  # as written in the file
    name: str
    unit: str | None  # "" for empty brackets, None without brackets


@dataclass(frozen=True)
class ColumnMatch:
    """The column that a name means, if we know it."""

    concept: ColumnDefinition | None
    is_known_ignored: bool = False  # column of the old files, not used any more
    suggestions: list[str] = field(default_factory=list)  # keys of similar columns


def parse_header(raw_header: str) -> ParsedHeader:
    """Separate the name and the unit of a header."""
    text = raw_header.strip()
    match = HEADER_PATTERN.fullmatch(text)
    if match is None:
        return ParsedHeader(raw_header, name=text, unit=None)
    return ParsedHeader(raw_header, name=match[1].strip(), unit=match[2].strip())


def match_column_name(name: str, column_list: ColumnList) -> ColumnMatch:
    """
    Find the column that a name means.

    The name must be one of the accepted names: "units" must not be taken for "u".
    """
    normalized = normalize_column_name(name)
    if normalized in column_list.simplified_ignored_names:
        return ColumnMatch(concept=None, is_known_ignored=True)
    columns_by_name = column_list.by_name
    column = columns_by_name.get(normalized)
    if column is not None:
        return ColumnMatch(concept=column)
    # Several names can mean the same column, so we ask for more than we need.
    similar_names = difflib.get_close_matches(
        normalized,
        columns_by_name,
        n=COLUMN_NAME_SUGGESTION_COUNT * 3,
        cutoff=COLUMN_NAME_SUGGESTION_CUTOFF,
    )
    # A dictionary removes the repeated keys and keeps the order.
    keys = list(dict.fromkeys(columns_by_name[name].key for name in similar_names))
    return ColumnMatch(concept=None, suggestions=keys[:COLUMN_NAME_SUGGESTION_COUNT])
