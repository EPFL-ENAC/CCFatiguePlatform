"""
Checks of the headers of a data file, and of the columns that it must have.
"""
from ccfatigue.upload.checks.file_checker import FileChecker, shorten
from ccfatigue.upload.findings import Finding, Severity
from ccfatigue.upload.normalizing.column_mapping import (
    STATUS_DUPLICATE,
    STATUS_IGNORED,
    STATUS_RECOGNIZED,
    STATUS_UNKNOWN_NAME,
    STATUS_UNKNOWN_UNIT,
    STATUS_WRONG_DIMENSION,
    ResolvedColumn,
)
from ccfatigue.upload.normalizing.form_values import format_number
from ccfatigue.upload.reading.table_reader import RawTable
from ccfatigue.upload.vocabulary.column_list import ColumnList
from ccfatigue.upload.vocabulary.experiment_fields import get_raw_value
from ccfatigue.upload.vocabulary.measurement_columns import (
    CONTROL_MODE_COLUMN,
)
from ccfatigue.upload.vocabulary.unit_catalog import (
    UNITS_BY_DIMENSION,
    get_canonical_unit,
)

FILE_MISSING = "FILE_MISSING"
HEADER_EMPTY = "HEADER_EMPTY"
UNIT_MISSING = "UNIT_MISSING"
COLUMN_NAME_UNKNOWN = "COLUMN_NAME_UNKNOWN"
UNIT_UNKNOWN = "UNIT_UNKNOWN"
UNIT_WRONG_DIMENSION = "UNIT_WRONG_DIMENSION"
COLUMN_DUPLICATE_CONCEPT = "COLUMN_DUPLICATE_CONCEPT"
COLUMN_KNOWN_BUT_IGNORED = "COLUMN_KNOWN_BUT_IGNORED"
UNIT_CONVERTED = "UNIT_CONVERTED"
UNIT_ASSUMED = "UNIT_ASSUMED"
REQUIRED_COLUMN_MISSING = "REQUIRED_COLUMN_MISSING"
CONTROL_MODE_COLUMN_MISSING = "CONTROL_MODE_COLUMN_MISSING"


def _join_labels(keys, column_list: ColumnList) -> str:
    """Write the names of columns, as "'Displacement' or 'Axial strain'"."""
    return " or ".join(f"'{column_list.by_key[key].label}'" for key in keys)


def _describe(column: ResolvedColumn) -> str:
    """Name a column with its position and its header."""
    header = shorten(column.parsed_header.raw_header)
    return f"Column {column.column_index + 1} ('{header}')"


def _check_header(
    checker: FileChecker,
    column: ResolvedColumn,
    raw_table: RawTable,
    column_list: ColumnList,
) -> None:
    """The column must have a name that we know, or it is not used."""

    def add(code: str, severity: Severity, message: str, suggestion=None):
        checker.add_to_column(
            column.column_index,
            code,
            severity,
            message,
            raw_value=shorten(column.parsed_header.raw_header),
            suggestion=suggestion,
        )

    if column.is_known_ignored:
        add(
            COLUMN_KNOWN_BUT_IGNORED,
            Severity.INFO,
            f"{_describe(column)} is not used: {column_list.ignored_reason}.",
        )
    elif column.is_header_empty:
        if raw_table.cells[column.column_index].str.strip().ne("").any():
            add(
                HEADER_EMPTY,
                Severity.ERROR,
                f"Column {column.column_index + 1} has values but no name.",
                "Write a header as 'Name [unit]', or choose the meaning of the "
                "column in the table of the columns, or ignore it.",
            )
    elif column.status == STATUS_UNKNOWN_NAME:
        add(
            COLUMN_NAME_UNKNOWN,
            Severity.WARNING,
            f"We do not know the name of {_describe(column)}. It is not used.",
            f"Did you mean {_join_labels(column.suggestions, column_list)}?"
            if column.suggestions
            else "Choose its meaning in the table of the columns, or ignore it.",
        )


def _check_unit(checker: FileChecker, column: ResolvedColumn) -> None:
    """The unit must exist, and be of the right kind."""
    label, dimension = column.concept.label, column.concept.dimension
    unit = shorten(column.unit_text or "")
    if column.status == STATUS_RECOGNIZED:
        canonical = get_canonical_unit(dimension)
        if column.concept.is_unit_optional and column.unit_text is None:
            checker.add_to_column(
                column.column_index,
                UNIT_ASSUMED,
                Severity.INFO,
                f"{label} has no unit in the file. We read it in {canonical.symbol}.",
                suggestion="If it is wrong, choose the unit in the table of the "
                "columns.",
            )
        elif column.unit != canonical:
            checker.add_to_column(
                column.column_index,
                UNIT_CONVERTED,
                Severity.INFO,
                f"{label} converted from {column.unit.symbol} to {canonical.symbol} "
                f"(×{format_number(column.unit.factor)}).",
            )
        return
    if column.status == STATUS_WRONG_DIMENSION:
        code = UNIT_WRONG_DIMENSION
        message = f"The unit '{unit}' cannot be used for '{label}'."
    elif column.unit_text is None:
        code = UNIT_MISSING
        message = f"There is no unit. Write the header as '{label} [unit]'."
    else:
        code = UNIT_UNKNOWN
        message = f"We do not know the unit '{unit}'."
    symbols = [f"[{allowed.symbol}]" for allowed in UNITS_BY_DIMENSION[dimension]]
    checker.add_to_column(
        column.column_index,
        code,
        Severity.ERROR,
        f"{_describe(column)}: {message}",
        raw_value=shorten(column.parsed_header.raw_header),
        suggestion=f"Allowed units: {', '.join(symbols)}.",
    )


def _check_duplicates(checker: FileChecker, columns: list[ResolvedColumn]) -> None:
    """Two columns cannot have the same meaning."""
    duplicates = [column for column in columns if column.status == STATUS_DUPLICATE]
    positions: dict[str, list[str]] = {}
    for column in duplicates:
        positions.setdefault(column.concept.key, []).append(
            str(column.column_index + 1)
        )
    for column in duplicates:
        checker.add_to_column(
            column.column_index,
            COLUMN_DUPLICATE_CONCEPT,
            Severity.ERROR,
            f"Columns {', '.join(positions[column.concept.key])} are all "
            f"'{column.concept.label}'. Only one can be used.",
            raw_value=shorten(column.parsed_header.raw_header),
            suggestion="Ignore the others in the table of the columns.",
        )


def _check_missing_columns(
    checker: FileChecker,
    columns: list[ResolvedColumn],
    experiment_answers: dict,
    column_list: ColumnList,
) -> None:
    """
    The calculations need some columns.

    They do not need the column of the control mode, so its absence does not block.
    """
    # A column with a wrong unit is not missing: it already has its own error.
    present = {
        column.concept.key
        for column in columns
        if column.concept and column.status != STATUS_IGNORED
    }
    groups = column_list.get_required_groups(experiment_answers)
    for group in groups:
        if not group & present:
            checker.add_to_file(
                REQUIRED_COLUMN_MISSING,
                "This kind of test needs a column "
                f"{_join_labels(sorted(group), column_list)}, but the file has none.",
                "Add the column, or choose it in the table of the columns.",
            )
    control_mode = str(get_raw_value(experiment_answers, "control_mode"))
    controlled = CONTROL_MODE_COLUMN.get(control_mode)
    if (
        controlled in column_list.by_key
        and controlled not in present
        and {controlled} not in groups
    ):
        checker.add_to_file(
            CONTROL_MODE_COLUMN_MISSING,
            f"The control mode is '{control_mode}', but the file has no column "
            f"{_join_labels([controlled], column_list)}.",
            "Add the column, or check the control mode.",
            Severity.WARNING,
        )


def check_file_attached(
    specimen_id: str, is_attached: bool, is_aggregated: bool = False
) -> list[Finding]:
    """Each specimen needs a data file, or all of them together."""
    checker = FileChecker(specimen_id)
    if not is_attached:
        checker.add_to_file(
            FILE_MISSING,
            "There is no file of aggregated data."
            if is_aggregated
            else "This specimen has no data file.",
            "Add a csv or xlsx file. Each column needs a header 'Name [unit]'.",
        )
    return checker.findings


def run_column_checks(
    columns: list[ResolvedColumn],
    raw_table: RawTable,
    experiment_answers: dict,
    specimen_id: str,
    column_list: ColumnList,
) -> list[Finding]:
    """Check the columns of a data file."""
    checker = FileChecker(specimen_id)
    for column in columns:
        if column.concept is None:
            _check_header(checker, column, raw_table, column_list)
        elif column.status in (
            STATUS_RECOGNIZED,
            STATUS_UNKNOWN_UNIT,
            STATUS_WRONG_DIMENSION,
        ):
            _check_unit(checker, column)
    _check_duplicates(checker, columns)
    _check_missing_columns(checker, columns, experiment_answers, column_list)
    return checker.findings
