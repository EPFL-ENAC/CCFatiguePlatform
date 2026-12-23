"""
Read a data file (CSV, text or Excel) into a table of texts.

The numbers are not converted here: the checks can then show each value as the
user wrote it.
"""
import csv
import io
import re
from collections import Counter
from dataclasses import dataclass, field
from itertools import islice
from pathlib import Path

import pandas as pd

from ccfatigue.intake.findings import Finding, Severity, make_finding

FILE_TYPE_NOT_SUPPORTED = "FILE_TYPE_NOT_SUPPORTED"
FILE_UNREADABLE = "FILE_UNREADABLE"
FILE_EMPTY = "FILE_EMPTY"
FILE_EXTRA_SHEETS = "FILE_EXTRA_SHEETS"

TEXT_EXTENSIONS = (".csv", ".txt")
EXCEL_EXTENSIONS = (".xlsx", ".xls")
SUPPORTED_EXTENSIONS = TEXT_EXTENSIONS + EXCEL_EXTENSIONS

# If two separators are possible, the first one wins: a comma can also be part
# of a number or of a name.
SEPARATORS = ("\t", ";", ",")

# Largest table that we accept. One very long line can make a small file huge,
# because every line gets the same number of cells.
MAX_CELL_COUNT = 20_000_000

# As in Excel: the header is row 1.
FIRST_DATA_ROW_NUMBER = 2

# A number with decimals, for example "1,5", "-0.2" or "8,97E-07".
DECIMAL_NUMBER_PATTERN = re.compile(r"\s*[-+]?\d*([.,])\d+([eE][-+]?\d+)?\s*")
# Number of decimal numbers that we read to know the decimal mark.
DECIMAL_MARK_SAMPLE = 1000

# Name of the file input in the specimen form.
DATA_FILE_FIELD_KEY = "data_file"


@dataclass
class RawTable:
    """A data file as a table of texts. The columns are numbered from 0."""

    headers: list[str]
    cells: pd.DataFrame
    decimal_mark: str = "."


@dataclass
class TableReadResult:
    """The table, or None if the file cannot be used, and the findings."""

    table: RawTable | None
    findings: list[Finding] = field(default_factory=list)


class FileError(Exception):
    """The file cannot be used. The message is shown to the user."""

    def __init__(self, code: str, message: str):
        super().__init__(message)
        self.code = code


def get_row_number(row_index: int) -> int:
    """Return the row number seen in Excel, from the position in the table."""
    return row_index + FIRST_DATA_ROW_NUMBER


def _decode(content: bytes) -> str:
    """Return the text of a file."""
    try:
        text = content.decode("utf-8-sig")
    except UnicodeDecodeError:
        # Old Windows files. This encoding accepts any content.
        text = content.decode("latin-1")
    if "\x00" in text:
        raise FileError(
            FILE_UNREADABLE,
            "The file is not a text table. Save it as csv or xlsx and upload it again.",
        )
    return text


def _split_rows(text: str, separator: str):
    """Give the rows of a text table one by one, each as a list of cells."""
    return csv.reader(io.StringIO(text, newline=""), delimiter=separator)


def _detect_separator(text: str) -> str:
    """Return the separator that gives the most columns in the header."""
    text = text.lstrip("\r\n")
    return max(SEPARATORS, key=lambda s: len(next(_split_rows(text, s), [])))


def _detect_decimal_mark(rows: list[list[str]]) -> str:
    """Return "," if most of the decimal numbers are written like "1,5"."""
    matches = (DECIMAL_NUMBER_PATTERN.fullmatch(cell) for row in rows for cell in row)
    marks = (match[1] for match in matches if match)
    counts = Counter(islice(marks, DECIMAL_MARK_SAMPLE))
    return "," if counts[","] > counts["."] else "."


def _read_text(content: bytes) -> tuple[list[list[str]], str]:
    """Return the rows of a text file, and its decimal mark."""
    text = _decode(content)
    try:
        separator = _detect_separator(text)
        rows = list(_split_rows(text, separator))
    except csv.Error as error:
        raise FileError(
            FILE_UNREADABLE, f"The file could not be split into columns: {error}."
        )
    # "1,500" is ambiguous when the comma is also the separator: the checks will
    # report it.
    return rows, "." if separator == "," else _detect_decimal_mark(rows)


def _read_excel(content: bytes) -> tuple[list[list[str]], int]:
    """Return the rows of the first sheet, and the number of sheets."""
    try:
        workbook = pd.ExcelFile(io.BytesIO(content))
        # Without keep_default_na=False, a text such as "NaN" becomes empty.
        sheet = workbook.parse(header=None, dtype=str, keep_default_na=False)
    # A damaged file can cause many kinds of errors.
    except Exception as error:
        raise FileError(
            FILE_UNREADABLE,
            "The file could not be opened as an Excel workbook. It may be damaged "
            f"or have the wrong extension. Details: {error}",
        )
    return sheet.values.tolist(), len(workbook.sheet_names)


def _count_used_columns(row: list[str]) -> int:
    """Return the number of cells of a row, without the empty ones at the end."""
    for count in range(len(row), 0, -1):
        if row[count - 1].strip():
            return count
    return 0


def _build_table(rows: list[list[str]], decimal_mark: str) -> RawTable:
    """
    Create the table, without the empty rows and columns at the end.

    The other empty rows stay, so that the row numbers are those of the file.
    """
    while rows and _count_used_columns(rows[-1]) == 0:
        rows.pop()
    if not rows:
        raise FileError(FILE_EMPTY, "The file does not contain any content.")
    if len(rows) == 1:
        raise FileError(
            FILE_EMPTY, "The file does not contain any data row below the header."
        )
    width = max(_count_used_columns(row) for row in rows)
    if width * len(rows) > MAX_CELL_COUNT:
        raise FileError(
            FILE_UNREADABLE,
            f"The table is too large: {len(rows)} rows and {width} columns.",
        )
    headers, *data = [row[:width] + [""] * (width - len(row)) for row in rows]
    return RawTable(headers, pd.DataFrame(data), decimal_mark)


def read_table(content: bytes, filename: str, specimen_id: str) -> TableReadResult:
    """
    Read the data file of a specimen.

    Only the extension of the filename is used. Only the first sheet of an Excel
    file is read.
    """
    location = {
        "scope": "specimen",
        "specimen_id": specimen_id,
        "field_key": DATA_FILE_FIELD_KEY,
    }
    extension = Path(filename).suffix.lower()
    if extension not in SUPPORTED_EXTENSIONS:
        finding = make_finding(
            FILE_TYPE_NOT_SUPPORTED,
            Severity.ERROR,
            "This type of file is not supported. "
            f"Upload a {', '.join(SUPPORTED_EXTENSIONS)} file.",
            raw_value=filename,
            **location,
        )
        return TableReadResult(None, [finding])

    decimal_mark, sheet_count = ".", 1
    try:
        if extension in TEXT_EXTENSIONS:
            rows, decimal_mark = _read_text(content)
        else:
            rows, sheet_count = _read_excel(content)
        table = _build_table(rows, decimal_mark)
    except FileError as error:
        finding = make_finding(error.code, Severity.ERROR, str(error), **location)
        return TableReadResult(None, [finding])

    findings = []
    if sheet_count > 1:
        findings.append(
            make_finding(
                FILE_EXTRA_SHEETS,
                Severity.INFO,
                f"The workbook has {sheet_count} sheets: only the first one was read.",
                **location,
            )
        )
    return TableReadResult(table, findings)
