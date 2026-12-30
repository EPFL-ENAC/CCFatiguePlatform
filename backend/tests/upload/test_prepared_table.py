"""Tests of the preparation of the files, and of the tables kept in memory."""
from table_helpers import make_file, read_csv_text

from ccfatigue.upload.drafts.draft_models import CellEdit, ColumnOverride, SpecimenDraft
from ccfatigue.upload.normalizing import prepared_table
from ccfatigue.upload.normalizing.prepared_table import (
    LoadedFile,
    PreparedTableCache,
    apply_cell_edits,
    prepare_table,
)
from ccfatigue.upload.vocabulary.aggregated_columns import (
    AGGREGATED_FATIGUE_COLUMNS,
    AGGREGATED_QUASI_STATIC_COLUMNS,
)
from ccfatigue.upload.vocabulary.measurement_columns import MEASUREMENT_COLUMNS

TEXT = "Load [N],u [mm]\n1,x\n3,4\n"


class CountedFile:
    """A file that counts how many times it is read."""

    def __init__(self, text=TEXT, file_id="1"):
        self.read_count = 0
        self.text = text
        self.file = LoadedFile("data.csv", file_id, self.read)

    def read(self):
        self.read_count += 1
        return self.text.encode()


def make_edit(row_number, column_index, new_value):
    return CellEdit(
        row_number=row_number,
        column_index=column_index,
        old_value="",
        new_value=new_value,
    )


def test_corrections_are_applied_to_a_copy():
    table = read_csv_text(TEXT)
    outside = [make_edit(1, 0, "?"), make_edit(99, 0, "?"), make_edit(2, 9, "?")]
    edited = apply_cell_edits(table, [make_edit(2, 1, "2"), *outside])
    assert edited.cells.values.tolist() == [["1", "2"], ["3", "4"]]
    assert table.cells.values.tolist() == [["1", "x"], ["3", "4"]]


def test_prepare_table():
    specimen = SpecimenDraft(
        specimen_id="a",
        cell_edits=[make_edit(2, 1, "2")],
        column_overrides={0: ColumnOverride(unit="kN")},
    )
    prepared = prepare_table(make_file(TEXT), specimen, MEASUREMENT_COLUMNS)
    assert prepared.read_findings == []
    assert len(prepared.resolved_columns) == 2
    assert prepared.table.values.to_dict("list") == {"Load": [1000, 3000], "u": [2, 4]}


def test_a_file_that_cannot_be_read():
    specimen = SpecimenDraft(specimen_id="a")
    prepared = prepare_table(make_file("x", "data.pdf"), specimen, MEASUREMENT_COLUMNS)
    assert [f.code for f in prepared.read_findings] == ["FILE_TYPE_NOT_SUPPORTED"]
    assert prepared.table is None


def test_the_file_is_read_again_only_if_something_changed():
    cache = PreparedTableCache(1_000_000)
    counted = CountedFile()
    specimen = SpecimenDraft(specimen_id="a")
    first = cache.get(counted.file, specimen, MEASUREMENT_COLUMNS)
    # The answers of the form do not change the table.
    assert (
        cache.get(
            counted.file,
            specimen.copy(update={"field_values": {}}),
            MEASUREMENT_COLUMNS,
        )
        is first
    )
    assert counted.read_count == 1

    specimen.cell_edits.append(make_edit(2, 1, "2"))
    assert cache.get(counted.file, specimen, MEASUREMENT_COLUMNS).table.values[
        "u"
    ].tolist() == [2, 4]
    specimen.column_overrides[0] = ColumnOverride(is_ignored=True)
    assert not cache.get(counted.file, specimen, MEASUREMENT_COLUMNS).table.has_column(
        "Load"
    )
    assert counted.read_count == 3

    other = CountedFile("Load [N],u [mm]\n1,2\n", file_id="2")
    assert cache.get(other.file, specimen, MEASUREMENT_COLUMNS).table.row_count == 1


def test_the_file_is_read_again_with_another_list_of_columns():
    cache = PreparedTableCache(1_000_000)
    counted = CountedFile("Max stress [MPa]\n100\n")
    # A choice of the user that does not exist in the second list.
    specimen = SpecimenDraft(
        specimen_id="a", column_overrides={0: ColumnOverride(concept_key="stress_max")}
    )
    keys = [
        list(cache.get(counted.file, specimen, column_list).table.columns)
        for column_list in (AGGREGATED_FATIGUE_COLUMNS, AGGREGATED_QUASI_STATIC_COLUMNS)
    ]
    assert keys == [["stress_max"], ["strength"]]


def test_forget():
    cache = PreparedTableCache(1_000_000)
    counted = CountedFile()
    specimen = SpecimenDraft(specimen_id="a")
    cache.get(counted.file, specimen, MEASUREMENT_COLUMNS)
    cache.forget("a")
    cache.forget("unknown")
    cache.get(counted.file, specimen, MEASUREMENT_COLUMNS)
    assert counted.read_count == 2


def test_the_tables_not_used_for_the_longest_time_are_removed(monkeypatch):
    monkeypatch.setattr(prepared_table, "MIN_CELLS_PER_TABLE", 0)
    # Each table has 4 cells: there is room for two.
    cache = PreparedTableCache(8)
    files = {name: CountedFile() for name in "abc"}
    for name in "abac":
        cache.get(
            files[name].file, SpecimenDraft(specimen_id=name), MEASUREMENT_COLUMNS
        )
    # b was the oldest, so only b is read again.
    for name in "acb":
        cache.get(
            files[name].file, SpecimenDraft(specimen_id=name), MEASUREMENT_COLUMNS
        )
    assert {name: file.read_count for name, file in files.items()} == {
        "a": 1,
        "b": 2,
        "c": 1,
    }


def test_a_table_that_is_too_large_is_not_kept(monkeypatch):
    monkeypatch.setattr(prepared_table, "MIN_CELLS_PER_TABLE", 0)
    cache = PreparedTableCache(3)
    counted = CountedFile()
    for _ in range(2):
        prepared = cache.get(
            counted.file, SpecimenDraft(specimen_id="a"), MEASUREMENT_COLUMNS
        )
        assert prepared.table.row_count == 2
    assert counted.read_count == 2
