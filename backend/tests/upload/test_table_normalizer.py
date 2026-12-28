"""Tests of the conversion of the data files."""
import numpy as np
import pandas as pd
import pytest
from table_helpers import build_table

from ccfatigue.upload.normalizing.column_mapping import resolve_column_mappings
from ccfatigue.upload.normalizing.table_normalizer import normalize_table
from ccfatigue.upload.reading.table_reader import RawTable
from ccfatigue.upload.vocabulary.measurement_columns import MEASUREMENT_COLUMNS


def convert_cell(text, decimal_mark="."):
    """Convert one cell of a column in N. Return the number and its problem."""
    raw_table = RawTable(["Load [N]"], pd.DataFrame({0: ["1", text]}), decimal_mark)
    columns = resolve_column_mappings(raw_table.headers, {}, MEASUREMENT_COLUMNS)
    table = normalize_table(raw_table, columns)
    column = table.columns["Load"]
    names = ["is_empty", "is_not_numeric", "is_not_finite"]
    # The first row is correct: it must never have a problem.
    assert not any(getattr(column, name)[0] for name in names)
    problems = [name for name in names if getattr(column, name)[1]]
    return table.values["Load"][1], problems


@pytest.mark.parametrize(
    "text, number",
    [("1.5", 1.5), (" 2 ", 2), ("-3e2", -300), ("+4", 4), (".5", 0.5), ("007", 7)],
)
def test_numbers(text, number):
    assert convert_cell(text) == (number, [])


@pytest.mark.parametrize(
    "text, problem",
    [
        ("", "is_empty"),
        ("  ", "is_empty"),
        ("abc", "is_not_numeric"),
        ("1.5 N", "is_not_numeric"),
        ("1 000", "is_not_numeric"),
        ("1,5", "is_not_numeric"),
        ("NA", "is_not_numeric"),
        ("inf", "is_not_finite"),
        (" -Infinity ", "is_not_finite"),
        ("NaN", "is_not_finite"),
        ("1e999", "is_not_finite"),
        # This text took minutes with a less careful search.
        ("1" * 100_000 + "x", "is_not_numeric"),
    ],
    ids=lambda value: value[:15],
)
def test_cells_without_number(text, problem):
    number, problems = convert_cell(text)
    assert np.isnan(number)
    assert problems == [problem]


def test_decimal_comma():
    assert convert_cell("-0,25", ",") == (-0.25, [])
    assert convert_cell("1.234,5", ",")[1] == ["is_not_numeric"]


def test_the_columns_are_converted_and_renamed():
    _, _, table = build_table("Force [kN],Axial strain [%],Strange [mm]\n1.5,0.2,1\n")
    # The unknown column is left out.
    assert table.values.to_dict("list") == {"Load": [1500], "exx": [0.002]}
    assert table.has_column("exx")
    assert not table.has_column("u")
    strain = table.columns["exx"]
    assert strain.concept.key == "exx"
    assert strain.unit.symbol == "%"
    assert strain.column_index == 1
    assert strain.raw_cells.tolist() == ["0.2"]


def test_blank_rows():
    _, _, table = build_table("Load [N],Strange\n1,\n, \n,3\n")
    assert table.blank_rows.tolist() == [False, True, False]
    assert table.row_count == 3
