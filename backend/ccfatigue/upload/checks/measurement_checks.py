"""
Checks of the values of a data file.

A file can have hundreds of thousands of rows: each check looks at a whole
column at once, and never at one row after the other.
"""
import numpy as np
import pandas as pd

from ccfatigue.upload.checks.file_checker import FileChecker, shorten
from ccfatigue.upload.checks.specimen_checks import VALUE_NOT_INTEGER
from ccfatigue.upload.findings import Finding, Severity
from ccfatigue.upload.normalizing.form_values import format_number
from ccfatigue.upload.normalizing.table_normalizer import (
    NormalizedColumn,
    NormalizedTable,
)
from ccfatigue.upload.reading.table_reader import get_row_number
from ccfatigue.upload.vocabulary.check_thresholds import (
    CRACK_LENGTH_DECREASE_TOLERANCE_MM,
    SPIKE_FACTOR,
    SPIKE_MIN_VALUES,
    SPIKE_WINDOW,
    STRAIN_PLAUSIBLE_MAX_ABS,
)
from ccfatigue.upload.vocabulary.column_list import ColumnList

VALUE_NOT_NUMERIC = "VALUE_NOT_NUMERIC"
VALUE_NOT_BOOLEAN = "VALUE_NOT_BOOLEAN"
VALUE_EMPTY = "VALUE_EMPTY"
VALUE_NOT_FINITE = "VALUE_NOT_FINITE"
ROW_EMPTY = "ROW_EMPTY"
VALUE_BELOW_MINIMUM = "VALUE_BELOW_MINIMUM"
CYCLES_DECREASE = "CYCLES_DECREASE"
CRACK_LENGTH_DECREASE = "CRACK_LENGTH_DECREASE"
TIME_DECREASE = "TIME_DECREASE"
VALUE_SPIKE = "VALUE_SPIKE"
ROWS_DUPLICATED = "ROWS_DUPLICATED"
STRAIN_SUSPICIOUS_MAGNITUDE = "STRAIN_SUSPICIOUS_MAGNITUDE"

# For the columns that cannot go down: the code, and the decrease that we accept.
DECREASE_RULES = {
    "N_cycles": (CYCLES_DECREASE, 0.0),
    "Crack_length": (CRACK_LENGTH_DECREASE, CRACK_LENGTH_DECREASE_TOLERANCE_MM),
    "Time": (TIME_DECREASE, 0.0),
}

STRAIN_KEYS = ("exx", "eyy", "exy")
SPIKE_KEYS = ("Load", "u", "v", *STRAIN_KEYS)


class _ColumnChecker:
    """The checks of the values of one column."""

    def __init__(
        self, checker: FileChecker, column: NormalizedColumn, values: pd.Series
    ):
        self.checker = checker
        self.column = column
        self.values = values  # in the unit that we store
        self.label = column.concept.label

    def _add(self, failed, code, severity, describe, suggestion=None):
        self.checker.add_to_cells(
            self.column.raw_cells,
            self.column.column_index,
            failed,
            code,
            severity,
            describe,
            suggestion,
        )

    def _quote(self, row: int) -> str:
        """Return a cell as the user wrote it: in the file, not converted."""
        return f"'{shorten(self.column.raw_cells[row])}'"

    def check_numbers(self, decimal_mark: str) -> None:
        """Each cell must be empty, or a number. A yes or no is also a number here."""
        if self.column.concept.is_boolean:
            self._add(
                self.column.is_not_numeric | self.column.is_not_finite,
                VALUE_NOT_BOOLEAN,
                Severity.ERROR,
                lambda row: f"{self._quote(row)} in '{self.label}' is not yes or no.",
                "Write yes or no.",
            )
            return
        self._add(
            self.column.is_not_numeric,
            VALUE_NOT_NUMERIC,
            Severity.ERROR,
            lambda row: f"{self._quote(row)} in '{self.label}' is not a number.",
            f"Write a number. The decimal mark of this file is '{decimal_mark}'.",
        )
        self._add(
            self.column.is_not_finite,
            VALUE_NOT_FINITE,
            Severity.ERROR,
            lambda row: f"{self._quote(row)} in '{self.label}' is not a usable number.",
            "Write the measured value, or delete the row.",
        )

    def check_not_empty(self, blank_rows: pd.Series) -> None:
        """No cell can be empty. An empty row is reported only once, elsewhere."""
        self._add(
            self.column.is_empty & ~blank_rows,
            VALUE_EMPTY,
            Severity.ERROR,
            lambda row: f"'{self.label}' is required, but this cell is empty.",
            "Write the value, or delete the row.",
        )

    def check_whole_numbers(self) -> None:
        """A number of cycles has no decimals."""
        self._add(
            self.values.notna() & self.values.ne(self.values.round()),
            VALUE_NOT_INTEGER,
            Severity.ERROR,
            lambda row: f"{self._quote(row)} in '{self.label}' must be a whole number.",
        )

    def check_minimum(self, minimum: float) -> None:
        """A time, a crack length and a number of cycles cannot be negative."""
        self._add(
            self.values < minimum,
            VALUE_BELOW_MINIMUM,
            Severity.ERROR,
            lambda row: f"{self._quote(row)} in '{self.label}' cannot be less than "
            f"{format_number(minimum)}.",
        )

    def check_never_decreases(self) -> None:
        """Each value is compared with the one before. Empty cells are skipped."""
        code, tolerance = DECREASE_RULES[self.column.concept.key]
        filled = self.values.dropna()
        failed = filled.diff() < -tolerance

        def describe(row: int) -> str:
            previous_row = filled.index[filled.index.get_loc(row) - 1]
            return (
                f"'{self.label}' goes down from {self._quote(previous_row)} to "
                f"{self._quote(row)}. It can never decrease."
            )

        self._add(
            failed.reindex(self.values.index, fill_value=False),
            code,
            Severity.ERROR,
            describe,
        )

    def check_spikes(self) -> None:
        """Report a value that is much larger than the values around it."""
        sizes = self.values.abs()
        usual_size = sizes.rolling(
            SPIKE_WINDOW, center=True, min_periods=SPIKE_MIN_VALUES
        ).median()
        self._add(
            (usual_size > 0) & (sizes > SPIKE_FACTOR * usual_size),
            VALUE_SPIKE,
            Severity.WARNING,
            lambda row: f"{self._quote(row)} in '{self.label}' is more than "
            f"{format_number(SPIKE_FACTOR)} times larger than the values around it.",
            "Check if it is a typing mistake or a problem of the sensor.",
        )

    def check_strain_unit(self) -> None:
        """Very large strains without unit are probably percentages."""
        is_large = self.values.abs() > STRAIN_PLAUSIBLE_MAX_ABS
        if self.column.unit.symbol != "-" or not is_large.any():
            return
        # The whole column has the same unit: the first row is enough.
        self._add(
            is_large & (is_large.cumsum() == 1),
            STRAIN_SUSPICIOUS_MAGNITUDE,
            Severity.WARNING,
            lambda row: f"'{self.label}' has {is_large.sum()} values above "
            f"{format_number(STRAIN_PLAUSIBLE_MAX_ABS)} with the unit [-].",
            "If the strain is in percent, change the unit to [%].",
        )


def _check_empty_rows(checker: FileChecker, table: NormalizedTable) -> None:
    """Report the empty rows. Those at the end were removed by the reader."""
    checker.add_to_cells(
        table.raw_table.cells[0],
        0,
        table.blank_rows,
        ROW_EMPTY,
        Severity.ERROR,
        lambda row: "This row is empty.",
        "Delete the row, or write its values.",
    )


def _check_repeated_rows(checker: FileChecker, table: NormalizedTable) -> None:
    """Report the blocks of identical rows, once per block."""
    cells = table.raw_table.cells.to_numpy()
    is_like_next = (cells[:-1] == cells[1:]).all(axis=1) & ~table.blank_rows[1:]
    # A block starts and ends where this changes.
    changes = np.flatnonzero(np.diff(np.r_[False, is_like_next, False]))
    last_rows = dict(zip(changes[::2].tolist(), changes[1::2].tolist()))
    is_first = np.zeros(len(cells), dtype=bool)
    is_first[list(last_rows)] = True
    checker.add_to_cells(
        table.raw_table.cells[0],
        0,
        is_first,
        ROWS_DUPLICATED,
        Severity.WARNING,
        lambda row: f"Rows {get_row_number(row)} to "
        f"{get_row_number(last_rows[row])} are identical.",
        "Check if they were copied twice.",
    )


def _get_columns_to_fill(
    table: NormalizedTable, experiment_answers: dict, column_list: ColumnList
) -> set[str]:
    """
    Return the columns that cannot have empty cells.

    When the test needs a displacement or a strain, one complete column is enough.
    """
    to_fill = set()
    if column_list.can_mix_required_columns:
        return to_fill
    for group in column_list.get_required_groups(experiment_answers):
        present = group & table.columns.keys()
        has_complete_column = any(
            not (table.columns[key].is_empty & ~table.blank_rows).any()
            for key in present
        )
        if not has_complete_column:
            to_fill |= present
    return to_fill


def run_measurement_checks(
    table: NormalizedTable,
    experiment_answers: dict,
    specimen_id: str,
    column_list: ColumnList,
) -> list[Finding]:
    """Check the values of a data file."""
    checker = FileChecker(specimen_id)
    _check_empty_rows(checker, table)
    _check_repeated_rows(checker, table)
    columns_to_fill = _get_columns_to_fill(table, experiment_answers, column_list)
    for key, column in table.columns.items():
        checks = _ColumnChecker(checker, column, table.values[key])
        checks.check_numbers(table.raw_table.decimal_mark)
        if key in columns_to_fill:
            checks.check_not_empty(table.blank_rows)
        if column.concept.is_integer:
            checks.check_whole_numbers()
        if column.concept.minimum_value is not None:
            checks.check_minimum(column.concept.minimum_value)
        if column.concept.must_never_decrease:
            checks.check_never_decreases()
        if key in SPIKE_KEYS:
            checks.check_spikes()
        if key in STRAIN_KEYS:
            checks.check_strain_unit()
    return checker.findings
