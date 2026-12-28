"""
Convert the texts of a data file to numbers, in the units that we store.
"""
from dataclasses import dataclass
from functools import cached_property

import numpy as np
import pandas as pd

from ccfatigue.upload.normalizing.column_mapping import ResolvedColumn
from ccfatigue.upload.normalizing.form_values import BOOLEAN_BY_TEXT
from ccfatigue.upload.reading.table_reader import RawTable
from ccfatigue.upload.vocabulary.column_list import ColumnDefinition
from ccfatigue.upload.vocabulary.unit_catalog import (
    UnitDefinition,
    convert_to_canonical,
)

# "inf", "nan", or a number that is too large for the computer, as "1e999".
NOT_FINITE_PATTERN = (
    r"[-+]?(?:inf|infinity|nan|(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:e[-+]?[0-9]+)?)"
)


@dataclass
class NormalizedColumn:
    """
    One column that we use: where it comes from, and its cells without a number.

    The three last attributes say why a cell has no number: True for the cells
    that have this problem.
    """

    concept: ColumnDefinition
    unit: UnitDefinition  # in the file
    column_index: int
    raw_cells: pd.Series  # as written by the user
    is_empty: pd.Series
    is_not_numeric: pd.Series
    is_not_finite: pd.Series


@dataclass
class NormalizedTable:
    """The columns that we use, by key ("Load", "N_cycles"...)."""

    values: pd.DataFrame  # NaN where a cell has no number
    columns: dict[str, NormalizedColumn]
    raw_table: RawTable

    def has_column(self, key: str) -> bool:
        """Tell if the file has this column."""
        return key in self.columns

    @cached_property
    def blank_rows(self) -> pd.Series:
        """Tell for each row if all its cells are empty."""
        cells = self.raw_table.cells
        return cells.apply(lambda column: column.str.strip().eq("")).all(axis=1)

    @property
    def row_count(self) -> int:
        """Return the number of rows, without the header."""
        return len(self.raw_table.cells)


def _normalize_column(
    column: ResolvedColumn, raw_table: RawTable
) -> tuple[pd.Series, NormalizedColumn]:
    """Return the numbers of a column, and the description of its problems."""
    raw_cells = raw_table.cells[column.column_index]
    cells = raw_cells
    if raw_table.decimal_mark == ",":
        cells = cells.str.replace(",", ".", regex=False)
    if column.concept.is_boolean:
        # Yes is 1 and no is 0.
        numbers = cells.str.strip().str.lower().map(BOOLEAN_BY_TEXT).astype(float)
    else:
        numbers = pd.to_numeric(cells, errors="coerce").astype(float)
    numbers = numbers.where(np.isfinite(numbers))

    # Looking at the text is slow, so we do it only for the cells without a number.
    failed = cells[numbers.isna()].str.strip().str.lower()
    is_empty = failed.eq("")
    is_not_finite = failed.str.fullmatch(NOT_FINITE_PATTERN).astype(bool)

    def for_all_rows(mask: pd.Series) -> pd.Series:
        return mask.reindex(cells.index, fill_value=False)

    return convert_to_canonical(numbers, column.unit), NormalizedColumn(
        concept=column.concept,
        unit=column.unit,
        column_index=column.column_index,
        raw_cells=raw_cells,
        is_empty=for_all_rows(is_empty),
        is_not_numeric=for_all_rows(~is_empty & ~is_not_finite),
        is_not_finite=for_all_rows(is_not_finite),
    )


def normalize_table(
    raw_table: RawTable, resolved_columns: list[ResolvedColumn]
) -> NormalizedTable:
    """Convert the columns that we recognised. The others are left out."""
    values, columns = {}, {}
    for column in resolved_columns:
        if column.is_recognized:
            key = column.concept.key
            values[key], columns[key] = _normalize_column(column, raw_table)
    return NormalizedTable(
        values=pd.DataFrame(values, index=raw_table.cells.index, dtype=float),
        columns=columns,
        raw_table=raw_table,
    )
