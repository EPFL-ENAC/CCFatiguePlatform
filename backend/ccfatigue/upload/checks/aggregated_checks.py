"""
Checks of the values of aggregated data: one row for each specimen.
"""
import numpy as np

from ccfatigue.upload.checks.experiment_checks import (
    R_RATIO_INVALID,
    R_RATIO_VS_TEST_TYPE,
    get_usual_r_ratio,
)
from ccfatigue.upload.checks.file_checker import FileChecker
from ccfatigue.upload.findings import Finding, Severity
from ccfatigue.upload.normalizing.column_mapping import ResolvedColumn
from ccfatigue.upload.normalizing.form_values import format_number
from ccfatigue.upload.normalizing.table_normalizer import NormalizedTable
from ccfatigue.upload.vocabulary.aggregated_columns import (
    AGGREGATED_QUASI_STATIC_COLUMNS,
)
from ccfatigue.upload.vocabulary.check_thresholds import (
    STRAIN_PLAUSIBLE_MAX_ABS,
    STRESS_PLAUSIBLE_MAX_MPA,
    STRESS_PLAUSIBLE_MIN_MPA,
    YOUNG_MODULUS_PLAUSIBLE_RANGE_GPA,
)
from ccfatigue.upload.vocabulary.experiment_fields import get_raw_value
from ccfatigue.upload.vocabulary.unit_catalog import get_canonical_unit

STRESS_NOT_POSITIVE = "STRESS_NOT_POSITIVE"
STRESS_IMPLAUSIBLE = "STRESS_IMPLAUSIBLE"
CYCLES_TOO_LARGE = "CYCLES_TOO_LARGE"
TOO_MANY_SPECIMENS = "TOO_MANY_SPECIMENS"
SPECIMEN_WITHOUT_VALUE = "SPECIMEN_WITHOUT_VALUE"
VALUE_IMPLAUSIBLE = "VALUE_IMPLAUSIBLE"

# Usual quasi-static values, in the units that we store. None: no upper limit.
# The Poisson's ratio of a laminate can be negative, or above 0.5: we do not check it.
USUAL_QUASI_STATIC_RANGES = {
    "strength": (STRESS_PLAUSIBLE_MIN_MPA, STRESS_PLAUSIBLE_MAX_MPA),
    "failure_strain": (0.0, STRAIN_PLAUSIBLE_MAX_ABS),
    "young_modulus": YOUNG_MODULUS_PLAUSIBLE_RANGE_GPA,
    "toughness": (0.0, None),
}

# With more rows, it is probably a file of measurements.
MAX_SPECIMENS = 10_000

# Number of unusual R ratios written in the message.
MAX_EXAMPLES = 5

# The largest number of the column in the database.
MAX_CYCLES = 2**31 - 1


class _AggregatedChecker:
    """The checks of one file. A column that is missing has its own error elsewhere."""

    def __init__(self, checker: FileChecker, table: NormalizedTable):
        self.checker = checker
        self.table = table

    def _add_to_cells(self, key, failed, code, message, suggestion):
        column = self.table.columns[key]
        self.checker.add_to_cells(
            column.raw_cells,
            column.column_index,
            failed,
            code,
            Severity.ERROR,
            lambda row: f"'{column.raw_cells[row]}' {message}",
            suggestion,
        )

    def _warn_column(self, key, code, message, suggestion):
        self.checker.add_to_column(
            self.table.columns[key].column_index,
            code,
            Severity.WARNING,
            message,
            suggestion=suggestion,
        )

    def check_row_count(self) -> None:
        if self.table.row_count > MAX_SPECIMENS:
            self.checker.add_to_file(
                TOO_MANY_SPECIMENS,
                f"The file has {self.table.row_count} rows, but one row is one "
                f"specimen. The limit is {MAX_SPECIMENS}.",
                "For the measurements of a specimen, change the kind of data in the "
                "form of the experiment.",
            )

    def check_r_ratios(self, test_type: str | None) -> None:
        if not self.table.has_column("stress_ratio"):
            return
        ratios = self.table.values["stress_ratio"]
        is_one = np.isclose(ratios, 1)
        self._add_to_cells(
            "stress_ratio",
            is_one,
            R_RATIO_INVALID,
            "means that the load never changes.",
            "The R ratio is the minimum stress divided by the maximum stress.",
        )
        # Only one warning: many specimens can have an unusual value.
        usual_by_ratio = {
            ratio: get_usual_r_ratio(test_type, ratio)
            for ratio in sorted(ratios[~is_one].dropna().unique())
        }
        unusual = [ratio for ratio, usual in usual_by_ratio.items() if usual]
        if unusual:
            examples = ", ".join(map(format_number, unusual[:MAX_EXAMPLES]))
            self._warn_column(
                "stress_ratio",
                R_RATIO_VS_TEST_TYPE,
                f"Some R ratios are unusual for a {test_type} test, for example "
                f"{examples} (expected {usual_by_ratio[unusual[0]]}).",
                "Check the R ratios and the fatigue test type.",
            )

    def check_stresses(self) -> None:
        if not self.table.has_column("stress_max"):
            return
        stresses = self.table.values["stress_max"]
        self._add_to_cells(
            "stress_max",
            stresses <= 0,
            STRESS_NOT_POSITIVE,
            "must be more than zero.",
            "In compression too, write the size of the stress without its sign.",
        )
        lowest, highest = STRESS_PLAUSIBLE_MIN_MPA, STRESS_PLAUSIBLE_MAX_MPA
        positive = stresses[stresses > 0]
        unusual = positive[(positive < lowest) | (positive > highest)]
        if not unusual.empty:
            self._warn_column(
                "stress_max",
                STRESS_IMPLAUSIBLE,
                f"{len(unusual)} of the {len(positive)} stresses are unusual, for "
                f"example {format_number(unusual.iloc[0])} MPa. A stress is usually "
                f"between {format_number(lowest)} and {format_number(highest)} MPa.",
                "Check the unit of the stress.",
            )

    def check_cycles(self) -> None:
        if self.table.has_column("cycles_to_failure"):
            self._add_to_cells(
                "cycles_to_failure",
                self.table.values["cycles_to_failure"] > MAX_CYCLES,
                CYCLES_TOO_LARGE,
                f"is too large. The limit is {MAX_CYCLES} cycles.",
                "Check the number of cycles.",
            )

    def check_each_specimen_has_a_value(self) -> None:
        """A quasi-static specimen can have any of the values, but at least one."""
        columns = [
            self.table.columns[key]
            for key in AGGREGATED_QUASI_STATIC_COLUMNS.by_key
            if self.table.has_column(key)
        ]
        if not columns:
            return
        # An empty row has its own error elsewhere.
        has_no_value = ~self.table.blank_rows
        for column in columns:
            has_no_value &= column.is_empty
        labels = [column.label for column in AGGREGATED_QUASI_STATIC_COLUMNS.columns]
        first = min(columns, key=lambda column: column.column_index)
        self.checker.add_to_cells(
            first.raw_cells,
            first.column_index,
            has_no_value,
            SPECIMEN_WITHOUT_VALUE,
            Severity.ERROR,
            lambda _row: "This specimen has no value.",
            f"Write at least one of these: {', '.join(labels)}. Or delete the row.",
        )

    def check_quasi_static_values(self) -> None:
        """Only warnings: a strange value can be right, for example with a sign."""
        for key, (lowest, highest) in USUAL_QUASI_STATIC_RANGES.items():
            if not self.table.has_column(key):
                continue
            column, values = self.table.columns[key], self.table.values[key]
            is_unusual = (values <= 0) | (values < lowest)
            if highest is not None:
                is_unusual |= values > highest
            if not is_unusual.any():
                continue
            limits = (
                f"more than {format_number(lowest)}"
                if highest is None
                else f"between {format_number(lowest)} and {format_number(highest)}"
            )
            unit = get_canonical_unit(column.concept.dimension).symbol
            example = column.raw_cells[is_unusual.idxmax()]
            self._warn_column(
                key,
                VALUE_IMPLAUSIBLE,
                f"{is_unusual.sum()} of the {values.count()} values of "
                f"'{column.concept.label}' are unusual, for example '{example}' "
                f"[{column.unit.symbol}]. They are usually {limits} [{unit}].",
                "Check the values, their sign and the unit.",
            )


def run_aggregated_checks(
    table: NormalizedTable,
    columns: list[ResolvedColumn],
    experiment_answers: dict,
    specimen_id: str,
) -> list[Finding]:
    """Check the values that only a file of aggregated data has."""
    checker = FileChecker(specimen_id)
    checks = _AggregatedChecker(checker, table)
    checks.check_row_count()
    checks.check_r_ratios(get_raw_value(experiment_answers, "fa_experiment_type"))
    checks.check_stresses()
    checks.check_cycles()
    checks.check_quasi_static_values()
    # A column with a wrong unit has no numbers yet: its specimens are not empty.
    if all(column.is_recognized for column in columns if column.concept):
        checks.check_each_specimen_has_a_value()
    return checker.findings
