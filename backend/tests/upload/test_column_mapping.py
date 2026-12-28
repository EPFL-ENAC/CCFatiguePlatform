"""Tests of the recognition of the columns."""
import pytest

from ccfatigue.upload.drafts.draft_models import ColumnOverride
from ccfatigue.upload.normalizing.column_mapping import (
    resolve_column_mappings,
    to_column_summary,
)
from ccfatigue.upload.vocabulary.measurement_columns import MEASUREMENT_COLUMNS


def resolve(header, override=None):
    """Find the name and the unit of a single column."""
    [column] = resolve_column_mappings(
        [header], {0: override} if override else {}, MEASUREMENT_COLUMNS
    )
    return column


@pytest.mark.parametrize(
    "header, status",
    [
        ("Load [kN]", "recognized"),
        ("Strange [mm]", "unknown_name"),
        ("", "unknown_name"),
        ("u", "unknown_unit"),
        # Only one unit is possible.
        ("N_cycles", "recognized"),
        ("exx [furlong]", "unknown_unit"),
        ("N_cycles [mm]", "wrong_dimension"),
        ("Specimen_name", "ignored"),
    ],
)
def test_status(header, status):
    column = resolve(header)
    assert column.status == status
    assert column.source == "automatic"
    assert column.is_header_empty == (header == "")
    assert column.is_known_ignored == (header == "Specimen_name")


def test_recognized_column():
    column = resolve("Force [kN]")
    assert column.concept.key == "Load"
    assert column.unit.symbol == "kN"


def test_a_typing_mistake_gives_a_suggestion():
    assert resolve("Lod [N]").suggestions[0] == "Load"


@pytest.mark.parametrize(
    "header, override, key, unit, status",
    [
        ("Strange [kN]", {"concept_key": "u", "unit": "mm"}, "u", "mm", "recognized"),
        # The unit of the header is kept.
        ("Strange [cm]", {"concept_key": "u"}, "u", "cm", "recognized"),
        ("Load [mm]", {"unit": "kN"}, "Load", "kN", "recognized"),
        ("Load [N]", {"is_ignored": True}, None, None, "ignored"),
        ("Load [N]", {"concept_key": "Nope"}, None, None, "unknown_name"),
    ],
)
def test_the_user_wins(header, override, key, unit, status):
    column = resolve(header, ColumnOverride(**override))
    assert (column.concept.key if column.concept else None) == key
    assert (column.unit.symbol if column.unit else None) == unit
    assert column.status == status
    assert column.source == "user"


def test_an_empty_correction_changes_nothing():
    assert resolve("Load [N]", ColumnOverride()).source == "automatic"


def test_two_columns_with_the_same_meaning():
    headers = ["Load [N]", "Force [kN]", "u [mm]"]
    columns = resolve_column_mappings(headers, {}, MEASUREMENT_COLUMNS)
    assert [column.status for column in columns] == [
        "duplicate",
        "duplicate",
        "recognized",
    ]
    # The user ignores one of them.
    columns = resolve_column_mappings(
        headers, {1: ColumnOverride(is_ignored=True)}, MEASUREMENT_COLUMNS
    )
    assert columns[0].status == "recognized"


def test_summary():
    summary = to_column_summary(resolve("Force [kN]"))
    assert summary.dict() == {
        "column_index": 0,
        "raw_header": "Force [kN]",
        "concept_key": "Load",
        "unit_symbol": "kN",
        "canonical_unit_symbol": "N",
        "status": "recognized",
        "source": "automatic",
    }
    # An unknown unit is shown as written.
    assert to_column_summary(resolve("u [furlong]")).unit_symbol == "furlong"
