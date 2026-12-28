"""Tests of the headers of the data files."""
import pytest

from ccfatigue.upload.reading.headers import match_column_name, parse_header
from ccfatigue.upload.vocabulary.column_list import ColumnDefinition, ColumnList
from ccfatigue.upload.vocabulary.measurement_columns import MEASUREMENT_COLUMNS


@pytest.mark.parametrize(
    "header, name, unit",
    [
        ("Load [kN]", "Load", "kN"),
        ("crack length (mm)", "crack length", "mm"),
        ("Force[N]", "Force", "N"),
        ("  Time [ s ]  ", "Time", "s"),
        ("Strain (axial) [%]", "Strain (axial)", "%"),
        # Excel allows a line break in a cell.
        ("Crack\nlength [mm]", "Crack\nlength", "mm"),
        # Empty brackets: the column has no unit.
        ("Strain []", "Strain", ""),
        # No brackets: the unit is missing.
        (" Load kN ", "Load kN", None),
        ("Load [kN] extra", "Load [kN] extra", None),
        ("", "", None),
    ],
)
def test_parse_header(header, name, unit):
    parsed = parse_header(header)
    assert (parsed.name, parsed.unit) == (name, unit)
    assert parsed.raw_header == header


def test_a_very_long_header_is_read_quickly():
    """This text took hours with a less careful search."""
    assert parse_header("a" + " " * 100_000 + "b").unit is None


@pytest.mark.parametrize(
    "name, key",
    [
        ("Load", "Load"),
        ("Force", "Load"),
        ("CRACK-LENGTH", "Crack_length"),
        ("Axial Strain", "exx"),
        ("eps_xx", "exx"),
        ("Displacement", "u"),
        ("t", "Time"),
    ],
)
def test_known_names(name, key):
    match = match_column_name(name, MEASUREMENT_COLUMNS)
    assert match.concept.key == key
    assert match.suggestions == []


@pytest.mark.parametrize(
    "name, suggestion",
    [("Lod", "Load"), ("Crak length", "Crack_length"), ("N_cycels", "N_cycles")],
)
def test_a_typing_mistake_gives_a_suggestion(name, suggestion):
    match = match_column_name(name, MEASUREMENT_COLUMNS)
    assert match.concept is None
    assert match.suggestions[0] == suggestion


def test_suggestions_are_short_and_not_repeated():
    suggestions = match_column_name("strains", MEASUREMENT_COLUMNS).suggestions
    assert 1 < len(suggestions) <= 3
    assert len(set(suggestions)) == len(suggestions)


@pytest.mark.parametrize("name", ["zzzzzzzz", "  "])
def test_unknown_names(name):
    match = match_column_name(name, MEASUREMENT_COLUMNS)
    assert match.concept is None
    assert match.suggestions == []
    assert not match.is_known_ignored


def test_units_is_not_the_displacement_u():
    assert match_column_name("units", MEASUREMENT_COLUMNS).concept is None


@pytest.mark.parametrize("name", ["Specimen_name", "specimen name", "Test_Date"])
def test_columns_of_the_old_files_are_ignored(name):
    match = match_column_name(name, MEASUREMENT_COLUMNS)
    assert match.is_known_ignored
    assert match.concept is None


def test_a_name_depends_on_the_list():
    """The same name can mean something else in another kind of file."""
    failure = ColumnDefinition("cycles_to_failure", "Cycles", "", "count", ("N",))
    other = ColumnList((failure,))
    assert match_column_name("n", other).concept is failure
    assert match_column_name("n", MEASUREMENT_COLUMNS).concept.key == "N_cycles"
    # Unknown in the other list, even as a suggestion.
    match = match_column_name("Specimen_name", other)
    assert (match.concept, match.is_known_ignored, match.suggestions) == (
        None,
        False,
        [],
    )
