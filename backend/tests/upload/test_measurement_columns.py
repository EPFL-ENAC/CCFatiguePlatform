"""Tests of the columns of the data files."""
import pytest

from ccfatigue.upload.vocabulary.aggregated_columns import (
    AGGREGATED_FATIGUE_COLUMNS,
    AGGREGATED_QUASI_STATIC_COLUMNS,
)
from ccfatigue.upload.vocabulary.column_list import normalize_column_name
from ccfatigue.upload.vocabulary.field_options import CONTROL_MODES
from ccfatigue.upload.vocabulary.measurement_columns import (
    CONTROL_MODE_COLUMN,
    MEASUREMENT_COLUMNS,
    get_not_applicable_column_keys,
    get_required_column_groups,
)
from ccfatigue.upload.vocabulary.unit_catalog import UNITS_BY_DIMENSION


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


@pytest.mark.parametrize(
    "column_list",
    [MEASUREMENT_COLUMNS, AGGREGATED_FATIGUE_COLUMNS, AGGREGATED_QUASI_STATIC_COLUMNS],
)
def test_each_name_means_only_one_column(column_list):
    owners = {}
    for column in column_list.columns:
        assert column.dimension in UNITS_BY_DIMENSION
        names = {normalize_column_name(name) for name in column.synonyms}
        # The name used by the calculations is always accepted.
        assert normalize_column_name(column.key) in names
        for name in names:
            assert name not in owners, f"{name}: {column.key} and {owners[name]}"
            owners[name] = column.key
    for name in column_list.ignored_names:
        assert normalize_column_name(name) not in owners


def test_each_control_mode_has_its_column():
    assert set(CONTROL_MODE_COLUMN) == {option.value for option in CONTROL_MODES}
    assert set(CONTROL_MODE_COLUMN.values()) <= set(MEASUREMENT_COLUMNS.by_key)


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
        (None, None, [], set()),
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
