"""Small files and forms used by the tests of the upload."""
from ccfatigue.upload.drafts.draft_models import ColumnOverride, FieldValue
from ccfatigue.upload.normalizing.column_mapping import resolve_column_mappings
from ccfatigue.upload.normalizing.prepared_table import LoadedFile
from ccfatigue.upload.normalizing.table_normalizer import (
    NormalizedTable,
    normalize_table,
)
from ccfatigue.upload.reading.table_reader import RawTable, read_table
from ccfatigue.upload.vocabulary.measurement_columns import MEASUREMENT_COLUMNS

SPECIMEN_ID = "0123456789ab"


def read_csv_text(text: str) -> RawTable:
    """Read a file given as a text."""
    return read_table(text.encode(), "data.csv", SPECIMEN_ID).table


def make_file(text: str, filename: str = "data.csv") -> LoadedFile:
    """Return the file as the checks receive it."""
    return LoadedFile(filename, file_id=text, read_content=text.encode)


def build_table(
    text: str, overrides: dict[int, ColumnOverride] | None = None
) -> tuple[RawTable, list, NormalizedTable]:
    """Read a file. Return its table of texts, its columns, and its numbers."""
    raw_table = read_csv_text(text)
    columns = resolve_column_mappings(
        raw_table.headers, overrides or {}, MEASUREMENT_COLUMNS
    )
    return raw_table, columns, normalize_table(raw_table, columns)


def make_values(**values) -> dict[str, FieldValue]:
    """Create the answers of a form: width=25, or width=(2.5, "cm") with a unit."""
    return {
        key: FieldValue(value=value[0], unit=value[1])
        if isinstance(value, tuple)
        else FieldValue(value=value)
        for key, value in values.items()
    }
