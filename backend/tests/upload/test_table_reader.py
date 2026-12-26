"""Tests of the reading of the data files."""
import io

import openpyxl
import pytest

from ccfatigue.upload.findings import Severity
from ccfatigue.upload.reading import table_reader
from ccfatigue.upload.reading.table_reader import (
    FILE_EMPTY,
    FILE_EXTRA_SHEETS,
    FILE_TYPE_NOT_SUPPORTED,
    FILE_UNREADABLE,
    get_row_number,
    read_table,
)


def read(content, filename="data.csv"):
    """Read a file that must be correct, and return its table."""
    if isinstance(content, str):
        content = content.encode()
    result = read_table(content, filename, "s1")
    assert result.findings == []
    return result.table


def read_error(content, filename="data.csv"):
    """Read a file that cannot be used, and return the only finding."""
    result = read_table(content, filename, "s1")
    assert result.table is None
    [finding] = result.findings
    assert finding.severity is Severity.ERROR
    assert finding.location.specimen_id == "s1"
    assert finding.location.field_key == "data_file"
    return finding


def make_xlsx(*sheets):
    """Create an Excel file. Each sheet is a list of rows."""
    workbook = openpyxl.Workbook()
    workbook.remove(workbook.active)
    for rows in sheets:
        sheet = workbook.create_sheet()
        for row in rows:
            sheet.append(row)
    file = io.BytesIO()
    workbook.save(file)
    return file.getvalue()


@pytest.mark.parametrize("separator", [",", ";", "\t"])
def test_separators(separator):
    table = read("Load [N],u [mm]\n1.5,0.1\n2,0.2\n".replace(",", separator))
    assert table.headers == ["Load [N]", "u [mm]"]
    assert table.cells.values.tolist() == [["1.5", "0.1"], ["2", "0.2"]]
    assert table.decimal_mark == "."


@pytest.mark.parametrize(
    "text, headers",
    [
        ("Strain, axial [-];Load [N]\n1;2\n", ["Strain, axial [-]", "Load [N]"]),
        ('"Strain, axial [-]",Load [N]\n1,2\n', ["Strain, axial [-]", "Load [N]"]),
        # The last line has one value too many.
        ("Load [N];u [mm]\n1;2;3,5\n", ["Load [N]", "u [mm]", ""]),
        ("Load [N]\n1,5\n", ["Load [N]"]),
    ],
)
def test_the_separator_is_that_of_the_header(text, headers):
    assert read(text).headers == headers


@pytest.mark.parametrize(
    "row, decimal_mark",
    [
        ("1,5;0,001;2,5", ","),
        # Whole numbers say nothing about the decimal mark.
        ("1,5;3;4", ","),
        ("8,97E-07;1;2", ","),
        ("1.5;3;4", "."),
        ("1;2;3", "."),
        ("12.03.2024;1,5;1", ","),
    ],
)
def test_decimal_mark(row, decimal_mark):
    assert read(f"a;b;c\n{row}\n").decimal_mark == decimal_mark


@pytest.mark.parametrize("encoding", ["utf-8", "utf-8-sig", "latin-1"])
def test_encodings(encoding):
    text = "Temperature [°C];Width [µm]\n20;5\n"
    assert read(text.encode(encoding)).headers == ["Temperature [°C]", "Width [µm]"]


def test_the_values_are_not_changed():
    table = read("a,b,c,d\n007,1e3, 2 ,nan\n")
    assert table.cells.values.tolist() == [["007", "1e3", " 2 ", "nan"]]


def test_only_the_empty_rows_and_columns_at_the_end_are_removed():
    table = read("Load [N],u [mm],,\n1,2,,\n,,,\n3,4,,\n,,,\n\n")
    assert table.headers == ["Load [N]", "u [mm]"]
    assert table.cells.values.tolist() == [["1", "2"], ["", ""], ["3", "4"]]
    # As in Excel, where the header is row 1.
    assert get_row_number(2) == 4


def test_a_value_without_header_is_kept():
    table = read("Load [N],u [mm]\n1,2\n3,4,99\n")
    assert table.headers == ["Load [N]", "u [mm]", ""]
    assert table.cells.values.tolist() == [["1", "2", ""], ["3", "4", "99"]]


def test_excel():
    rows = [["Load [kN]", "u [mm]"], [1.5, 1], [2.5, None], ["NaN", 1e-7]]
    table = read(make_xlsx(rows), "data.XLSX")
    assert table.headers == ["Load [kN]", "u [mm]"]
    # The text "NaN" is not an empty cell: the checks must see it.
    assert table.cells.values.tolist() == [["1.5", "1"], ["2.5", ""], ["NaN", "1e-07"]]


def test_only_the_first_sheet_is_read():
    result = read_table(make_xlsx([["a"], [1]], [["b"], [2]]), "data.xlsx", "s1")
    assert result.table.headers == ["a"]
    [finding] = result.findings
    assert finding.code == FILE_EXTRA_SHEETS
    assert finding.severity is Severity.INFO


def test_unsupported_type():
    assert read_error(b"%PDF-1.4", "report.pdf").code == FILE_TYPE_NOT_SUPPORTED


@pytest.mark.parametrize(
    "content, filename",
    [
        (b"not a workbook", "data.xlsx"),
        (b"not a workbook", "data.xls"),
        # An Excel file renamed to csv
        (b"PK\x03\x04\x00\x00binary", "data.csv"),
    ],
)
def test_unreadable_file(content, filename):
    assert read_error(content, filename).code == FILE_UNREADABLE


def test_a_table_that_is_too_large_is_refused(monkeypatch):
    """One long line gives many cells to every line, even in a small file."""
    monkeypatch.setattr(table_reader, "MAX_CELL_COUNT", 100)
    content = b"a,b\n" + b"1\n" * 20 + b"1," * 10 + b"1\n"
    finding = read_error(content)
    assert finding.code == FILE_UNREADABLE
    assert "22 rows and 11 columns" in finding.message


@pytest.mark.parametrize(
    "content, missing",
    [(b"", "any content"), (b"\n\n", "any content"), (b"a,b\n,\n", "any data row")],
)
def test_empty_file(content, missing):
    finding = read_error(content)
    assert finding.code == FILE_EMPTY
    assert missing in finding.message
