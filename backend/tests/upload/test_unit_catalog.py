"""Tests of the units."""
import pandas as pd
import pytest

from ccfatigue.upload.vocabulary.unit_catalog import (
    UNITS,
    UNITS_BY_DIMENSION,
    convert_to_canonical,
    find_matching_units,
    find_unit,
    get_canonical_unit,
)


def test_each_spelling_means_only_one_unit_of_its_dimension():
    for unit in UNITS:
        for spelling in unit.spellings:
            assert find_matching_units(spelling, unit.dimension) == [unit], spelling


def test_only_the_stored_unit_needs_no_conversion():
    for dimension, units in UNITS_BY_DIMENSION.items():
        unchanged = [unit for unit in units if unit.factor == 1 and unit.offset == 0]
        assert unchanged == [get_canonical_unit(dimension)], dimension


@pytest.mark.parametrize(
    "text, dimension, symbol",
    [
        ("MPa", "pressure", "MPa"),
        ("N/mm2", "stress", "MPa"),
        ("GPa", "modulus", "GPa"),
        ("MJ/m3", "energy_density", "MPa"),
        ("m", "length", "m"),
        (" k N ", None, "kN"),
        # Wrong capital letters
        ("KN", None, "kN"),
        ("Mm", "length", "mm"),
        ("MIN", "time", "min"),
        # The three ways to write "micro"
        ("um", None, "µm"),
        ("μm", None, "µm"),
        ("uε", None, "µε"),
        # No unit
        ("", "count", "-"),
    ],
)
def test_find_unit(text, dimension, symbol):
    assert find_unit(text, dimension).symbol == symbol


@pytest.mark.parametrize(
    "text, dimension",
    [
        ("furlong", None),
        ("mm", "force"),
        ("-", None),
        ("MIN", None),
        ("N", "text"),
        ("MPa", None),
    ],
)
def test_unknown_or_ambiguous_unit(text, dimension):
    assert find_unit(text, dimension) is None


def test_an_ambiguous_text_gives_every_possible_unit():
    dimensions = {unit.dimension for unit in find_matching_units("-")}
    assert dimensions == {"strain", "count", "ratio", "no_unit"}


@pytest.mark.parametrize(
    "value, text, dimension, expected",
    [
        (2.5, "kN", "force", 2500),
        (20, "°C", "temperature", 20),
        (293.15, "K", "temperature", 20),
        (68, "°F", "temperature", 20),
        (5, "%", "strain", 0.05),
        (5, "%", "ratio", 0.05),
        (2, "h", "duration_minutes", 120),
        (1, "MPa", "pressure", 10),
        (1, "MPa", "stress", 1),
        (1, "ksi", "stress", 6.894757),
        (1, "in", "length", 25.4),
        (60, "N/min", "force_rate", 0.001),
        (1, "%/s", "strain_rate", 0.6),
    ],
)
def test_convert(value, text, dimension, expected):
    unit = find_unit(text, dimension)
    assert convert_to_canonical(value, unit) == pytest.approx(expected)


def test_convert_a_whole_column():
    kilonewton = find_unit("kN")
    assert list(convert_to_canonical(pd.Series([1.0, 2.0]), kilonewton)) == [1000, 2000]
