"""
Prepare the file of a specimen for the checks, and keep the result in memory.

A large file takes some seconds, and the page asks for a check after each
change in the forms. We read the file again only if the file or the corrections
of the user changed.
"""
import threading
from collections import OrderedDict
from dataclasses import dataclass, field, replace
from typing import Callable

from ccfatigue.upload.drafts.draft_models import CellEdit, SpecimenDraft
from ccfatigue.upload.findings import Finding
from ccfatigue.upload.normalizing.column_mapping import (
    ResolvedColumn,
    resolve_column_mappings,
)
from ccfatigue.upload.normalizing.table_normalizer import (
    NormalizedTable,
    normalize_table,
)
from ccfatigue.upload.reading.table_reader import (
    FIRST_DATA_ROW_NUMBER,
    RawTable,
    read_table,
)
from ccfatigue.upload.vocabulary.aggregated_columns import get_aggregated_columns
from ccfatigue.upload.vocabulary.column_list import ColumnList
from ccfatigue.upload.vocabulary.measurement_columns import MEASUREMENT_COLUMNS

# Number of cells kept in memory: about 1 GB.
MAX_CACHED_CELLS = 12_000_000
# Even a very small table takes some memory.
MIN_CELLS_PER_TABLE = 1_000


@dataclass(frozen=True)
class LoadedFile:
    """The stored file of a specimen. We read its content only if we need it."""

    original_filename: str
    file_id: str  # must change when the content changes
    read_content: Callable[[], bytes]


@dataclass(frozen=True)
class PreparedTable:
    """What the checks need. The table is None if the file cannot be read."""

    read_findings: list[Finding]
    resolved_columns: list[ResolvedColumn] = field(default_factory=list)
    table: NormalizedTable | None = None


def get_column_list(specimen: SpecimenDraft, experiment_answers: dict) -> ColumnList:
    """Return the columns that the file of a specimen can contain."""
    if specimen.is_aggregated:
        return get_aggregated_columns(experiment_answers)
    return MEASUREMENT_COLUMNS


def apply_cell_edits(table: RawTable, edits: list[CellEdit]) -> RawTable:
    """Return a copy of the table with the corrections of the user."""
    cells = table.cells.copy()
    row_count, column_count = cells.shape
    for edit in edits:
        row_index = edit.row_number - FIRST_DATA_ROW_NUMBER
        # A correction outside the table cannot be applied.
        if 0 <= row_index < row_count and 0 <= edit.column_index < column_count:
            cells.iat[row_index, edit.column_index] = edit.new_value
    return replace(table, cells=cells)


def prepare_table(
    loaded_file: LoadedFile, specimen: SpecimenDraft, column_list: ColumnList
) -> PreparedTable:
    """Read the file, apply the corrections, and convert the columns."""
    result = read_table(
        loaded_file.read_content(), loaded_file.original_filename, specimen.specimen_id
    )
    if result.table is None:
        return PreparedTable(result.findings)
    raw_table = apply_cell_edits(result.table, specimen.cell_edits)
    # If the type of experiment changed, some choices of the user do not exist any more.
    overrides = {
        index: override
        for index, override in specimen.column_overrides.items()
        if not override.concept_key or override.concept_key in column_list.by_key
    }
    columns = resolve_column_mappings(raw_table.headers, overrides, column_list)
    table = normalize_table(raw_table, columns)
    return PreparedTable(result.findings, columns, table)


class PreparedTableCache:
    """
    The last tables that we prepared, one for each specimen.

    When there are too many cells, we forget the tables not used for the longest
    time. Several requests can use the cache at the same time, hence the lock.
    """

    def __init__(self, max_cells: int):
        self._max_cells = max_cells
        # specimen_id -> (key, table), the last used at the end
        self._tables: OrderedDict[str, tuple[tuple, PreparedTable]] = OrderedDict()
        self._lock = threading.Lock()

    def get(
        self, loaded_file: LoadedFile, specimen: SpecimenDraft, column_list: ColumnList
    ) -> PreparedTable:
        """Return the table of a specimen. We prepare it only if something changed."""
        specimen_id = specimen.specimen_id
        key = (
            loaded_file.file_id,
            loaded_file.original_filename,
            specimen.json(include={"cell_edits", "column_overrides"}),
            # It changes with the type of experiment.
            column_list,
        )
        with self._lock:
            known_key, prepared = self._tables.get(specimen_id, (None, None))
            if known_key == key:
                self._tables.move_to_end(specimen_id)
                return prepared
        # Without the lock, because the other requests must not wait.
        prepared = prepare_table(loaded_file, specimen, column_list)
        with self._lock:
            self._tables[specimen_id] = (key, prepared)
            self._tables.move_to_end(specimen_id)
            self._remove_oldest_tables()
        return prepared

    def forget(self, specimen_id: str) -> None:
        """Remove the table of a specimen."""
        with self._lock:
            self._tables.pop(specimen_id, None)

    def clear(self) -> None:
        """Remove all the tables."""
        with self._lock:
            self._tables.clear()

    def _remove_oldest_tables(self) -> None:
        """Remove tables until the others fit in the memory that we allow."""
        total = sum(_count_cells(table) for _, table in self._tables.values())
        while total > self._max_cells:
            _, (_, removed) = self._tables.popitem(last=False)
            total -= _count_cells(removed)


def _count_cells(prepared: PreparedTable) -> int:
    """Return the size of a table, in cells."""
    cell_count = 0 if prepared.table is None else prepared.table.raw_table.cells.size
    return max(cell_count, MIN_CELLS_PER_TABLE)


# Shared by all the requests.
TABLE_CACHE = PreparedTableCache(MAX_CACHED_CELLS)
