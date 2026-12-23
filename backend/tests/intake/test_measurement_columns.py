"""Tests of the columns of the data files."""
import pytest

from ccfatigue.intake.vocabulary.field_options import CONTROL_MODES
from ccfatigue.intake.vocabulary.measurement_columns import (
    CONTROL_MODE_COLUMN,
    KNOWN_IGNORED_COLUMN_NAMES,
    MEASUREMENT_COLUMNS,
    MEASUREMENT_COLUMNS_BY_KEY,
    get_not_applicable_column_keys,
    get_required_column_groups,
    normalize_column_name,
)
from ccfatigue.intake.vocabulary.unit_catalog import UNITS_BY_DIMENSION


@pytest.mark.parametrize(
    "name, expected",
    [
        ("Crack_length", "cracklength"),
        ("CRACK-LENGTH", "cracklength"),
        ("Déplacement", "deplacement"),
    ],
)
def test_normalize_column_name(name, expected):
    assert normalize_column_name(name) == expected


def test_each_name_means_only_one_column():
    owners = {}
    for column in MEASUREMENT_COLUMNS:
        assert column.dimension in UNITS_BY_DIMENSION
        names = {normalize_column_name(name) for name in column.synonyms}
        # The name used by the calculations is always accepted.
        assert normalize_column_name(column.key) in names
        for name in names:
            assert name not in owners, f"{name}: {column.key} and {owners[name]}"
            owners[name] = column.key
    for name in KNOWN_IGNORED_COLUMN_NAMES:
        assert normalize_column_name(name) not in owners


def test_each_control_mode_has_its_column():
    assert set(CONTROL_MODE_COLUMN) == {option.value for option in CONTROL_MODES}
    assert set(CONTROL_MODE_COLUMN.values()) <= set(MEASUREMENT_COLUMNS_BY_KEY)


@pytest.mark.parametrize(
    "experiment_type, test_type, required, not_applicable",
    [
        ("FA", "tensile", [{"Load"}, {"N_cycles"}, {"exx"}], {"Crack_length"}),
        (
            "FA",
            "fracture",
            [{"Load"}, {"N_cycles"}, {"Crack_length"}, {"u"}],
            set(),
        ),
        ("QS", "tensile", [{"Load"}, {"u", "exx"}], {"Crack_length", "N_cycles"}),
        ("QS", "fracture", [{"Load"}, {"u"}, {"Crack_length"}], {"N_cycles"}),
        ("OT", "Fire", [{"Load"}], {"Crack_length"}),
        (None, None, [], {"Crack_length"}),
    ],
)
def test_columns_of_each_kind_of_test(
    experiment_type, test_type, required, not_applicable
):
    values = {
        "experiment_type": experiment_type,
        f"{experiment_type}_experiment_type".lower(): test_type,
    }
    assert get_required_column_groups(values) == required
    assert get_not_applicable_column_keys(values) == not_applicable
