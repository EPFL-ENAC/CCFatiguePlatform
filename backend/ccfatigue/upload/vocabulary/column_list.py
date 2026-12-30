"""
A list of columns that a data file can contain, and how to find them by name.

Each kind of file has its own list, because the same name can mean something else.
"""
import unicodedata
from dataclasses import dataclass
from functools import cached_property
from typing import Callable


@dataclass(frozen=True)
class ColumnDefinition:
    """One kind of column."""

    key: str  # name used by the calculations
    label: str  # name shown to the user
    description: str
    dimension: str  # kind of unit, see unit_catalog.py
    synonyms: tuple[str, ...]  # names accepted in a file
    is_integer: bool = False
    is_boolean: bool = False  # yes or no
    is_unit_optional: bool = False  # without unit, it is the one that we store
    must_never_decrease: bool = False
    minimum_value: float | None = None  # in the unit that we store


@dataclass(frozen=True)
class ColumnList:
    """The columns of one kind of file."""

    columns: tuple[ColumnDefinition, ...]
    # From the answers of the experiment: one column of each group is needed.
    get_required_groups: Callable[[dict], list[set[str]]] = lambda _answers: []
    # Each row can fill another column of the group: none has to be complete.
    can_mix_required_columns: bool = False
    ignored_names: tuple[str, ...] = ()  # names that we know, but do not use
    ignored_reason: str = ""

    @cached_property
    def by_key(self) -> dict[str, ColumnDefinition]:
        """Find a column with its key."""
        return {column.key: column for column in self.columns}

    @cached_property
    def by_name(self) -> dict[str, ColumnDefinition]:
        """Find a column with one of its accepted names, simplified."""
        return {
            normalize_column_name(name): column
            for column in self.columns
            for name in column.synonyms
        }

    @cached_property
    def simplified_ignored_names(self) -> set[str]:
        """The ignored names, simplified like the others."""
        return {normalize_column_name(name) for name in self.ignored_names}


def normalize_column_name(name: str) -> str:
    """
    Keep only the letters and digits, in lowercase and without accents.

    "Crack_length", "crack length" and "CRACK-LENGTH" become "cracklength".
    """
    # NFKD separates an accent from its letter, so that isalnum() drops it.
    decomposed = unicodedata.normalize("NFKD", name.lower())
    return "".join(character for character in decomposed if character.isalnum())
