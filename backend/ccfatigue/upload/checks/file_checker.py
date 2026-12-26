"""
The problems found in the data file of one specimen.
"""
from typing import Callable

import numpy as np
import pandas as pd

from ccfatigue.upload.findings import Finding, Severity, make_finding
from ccfatigue.upload.reading.table_reader import DATA_FILE_FIELD_KEY, get_row_number
from ccfatigue.upload.vocabulary.check_thresholds import MAX_CELL_FINDINGS_PER_CHECK

MAX_TEXT_LENGTH = 60


def shorten(text: str) -> str:
    """Cut a long text: a message can be repeated for many cells."""
    if len(text) <= MAX_TEXT_LENGTH:
        return text
    return text[: MAX_TEXT_LENGTH - 1] + "…"


class FileChecker:
    """Collects the problems of a file, and says where each one is."""

    def __init__(self, specimen_id: str):
        self.specimen_id = specimen_id
        self.findings: list[Finding] = []

    def add_to_file(
        self,
        code: str,
        message: str,
        suggestion: str,
        severity: Severity = Severity.ERROR,
    ) -> None:
        """Report a problem of the whole file, next to the file in the form."""
        self.add_to_field(DATA_FILE_FIELD_KEY, code, severity, message, suggestion)

    def add_to_field(
        self,
        field_key: str | None,
        code: str,
        severity: Severity,
        message: str,
        suggestion: str | None = None,
    ) -> None:
        """Report that the data do not agree with a field of the specimen."""
        self._add(
            code,
            severity,
            message,
            suggestion=suggestion,
            scope="specimen",
            field_key=field_key,
        )

    def add_to_column(
        self,
        column_index: int,
        code: str,
        severity: Severity,
        message: str,
        raw_value: str | None = None,
        suggestion: str | None = None,
    ) -> None:
        """Report a problem of a header, or of a whole column."""
        self._add(
            code,
            severity,
            message,
            raw_value=raw_value,
            suggestion=suggestion,
            scope="column",
            column_index=column_index,
        )

    def add_to_cells(
        self,
        cells: pd.Series,
        column_index: int,
        failed: pd.Series | np.ndarray,
        code: str,
        severity: Severity,
        describe: Callable[[int], str],
        suggestion: str | None = None,
    ) -> None:
        """
        Report the cells where `failed` is True.

        `describe` gives the message of a row. After many problems, we only give
        their number: nobody reads thousands of messages.
        """
        rows = np.flatnonzero(failed).tolist()
        for row in rows[:MAX_CELL_FINDINGS_PER_CHECK]:
            self._add(
                code,
                severity,
                describe(row),
                raw_value=shorten(cells[row]),
                suggestion=suggestion,
                scope="cell",
                column_index=column_index,
                row_number=get_row_number(row),
            )
        if len(rows) > MAX_CELL_FINDINGS_PER_CHECK:
            self.add_to_column(
                column_index,
                code,
                severity,
                f"{len(rows)} rows have the same problem. We list only the first "
                f"{MAX_CELL_FINDINGS_PER_CHECK}. Row {get_row_number(rows[0])}: "
                f"{describe(rows[0])}",
                suggestion=suggestion,
            )

    def _add(self, code, severity, message, **details):
        self.findings.append(
            make_finding(
                code, severity, message, specimen_id=self.specimen_id, **details
            )
        )
