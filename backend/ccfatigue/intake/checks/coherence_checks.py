"""
Compare the forms with the data files.

Here each value alone looks correct, but they do not agree: for example, the
file has more cycles than the form. If a value is missing we compare nothing,
because another check already reports it.

The values are in the units that we store: N, mm, s, Hz, and ratios for strains.
"""
import numpy as np
import pandas as pd

from ccfatigue.experiment.hysteresis import MAXIMUM_LOAD_TOLERANCE, find_usable_cycles
from ccfatigue.intake.checks.file_checker import FileChecker
from ccfatigue.intake.findings import Finding, Severity
from ccfatigue.intake.normalizing.form_values import format_number
from ccfatigue.intake.normalizing.table_normalizer import NormalizedTable
from ccfatigue.intake.vocabulary.check_thresholds import (
    CYCLES_TOLERANCE,
    FREQUENCY_TOLERANCE,
    INITIAL_CRACK_LENGTH_TOLERANCE_MM,
    MIN_POINTS_PER_CYCLE_FOR_R_RATIO,
    R_RATIO_TOLERANCE,
    STRAIN_VS_DISPLACEMENT_MAX_FACTOR,
    STRESS_PLAUSIBLE_MAX_MPA,
    STRESS_PLAUSIBLE_MIN_MPA,
    YOUNG_MODULUS_FIT_FRACTION,
    YOUNG_MODULUS_PLAUSIBLE_RANGE_GPA,
)
from ccfatigue.intake.vocabulary.experiment_fields import is_fracture_test
from ccfatigue.intake.vocabulary.measurement_columns import (
    CONTROL_MODE_COLUMN,
    get_not_applicable_column_keys,
)

CYCLES_FORM_VS_DATA = "CYCLES_FORM_VS_DATA"
MAXIMUM_LOAD_FORM_VS_DATA = "MAXIMUM_LOAD_FORM_VS_DATA"
INITIAL_CRACK_LENGTH_VS_DATA = "INITIAL_CRACK_LENGTH_VS_DATA"
R_RATIO_VS_DATA = "R_RATIO_VS_DATA"
FREQUENCY_VS_DATA = "FREQUENCY_VS_DATA"
STRESS_IMPLAUSIBLE = "STRESS_IMPLAUSIBLE"
YOUNG_MODULUS_IMPLAUSIBLE = "YOUNG_MODULUS_IMPLAUSIBLE"
STRAIN_VS_DISPLACEMENT = "STRAIN_VS_DISPLACEMENT"
RUN_OUT_FEWER_CYCLES = "RUN_OUT_FEWER_CYCLES"
FIELD_NOT_APPLICABLE_COLUMN = "FIELD_NOT_APPLICABLE_COLUMN"

# A straight line needs a few points.
MIN_POINTS_FOR_MODULUS_FIT = 3


class _Comparison:
    """The forms and the data of one specimen, and the checks that compare them."""

    def __init__(
        self,
        checker: FileChecker,
        experiment: dict,
        specimen: dict,
        table: NormalizedTable,
    ):
        self.checker = checker
        self.experiment = experiment
        self.specimen = specimen
        self.table = table
        self.is_fracture = is_fracture_test(experiment)

    def _get_data(self, *keys: str) -> pd.DataFrame | None:
        """Return the rows that have a value in all these columns, if there are any."""
        if not all(self.table.has_column(key) for key in keys):
            return None
        data = self.table.values[list(keys)].dropna()
        return None if data.empty else data

    def _get_positive(self, key: str) -> float | None:
        """Return an answer of the specimen, if it is more than zero."""
        value = self.specimen.get(key)
        return value if value is not None and value > 0 else None

    def _get_stress(self, loads: pd.Series) -> pd.Series | None:
        """Convert loads to stresses in MPa, if we know the size of the specimen."""
        width, thickness = self._get_positive("width"), self._get_positive("thickness")
        return loads / (width * thickness) if width and thickness else None

    def _warn_field(self, key: str | None, code: str, message: str, suggestion: str):
        self.checker.add_to_field(key, code, Severity.WARNING, message, suggestion)

    def _warn_column(self, key: str, code: str, message: str, suggestion: str):
        self.checker.add_to_column(
            self.table.columns[key].column_index,
            code,
            Severity.WARNING,
            message,
            suggestion=suggestion,
        )

    def check_columns(self) -> None:
        """Some columns make no sense for some tests, as cycles in a static test."""
        for key in get_not_applicable_column_keys(self.experiment):
            if self.table.has_column(key):
                self._warn_column(
                    key,
                    FIELD_NOT_APPLICABLE_COLUMN,
                    f"The column '{self.table.columns[key].concept.label}' is not used "
                    "for this kind of test.",
                    "Check the experiment type, or ignore the column.",
                )

    def check_stress(self) -> None:
        """A wrong unit often gives a stress that is impossible."""
        data = self._get_data("Load")
        stress = None if data is None else self._get_stress(data["Load"])
        if stress is None:
            return
        peak = stress.abs().max()
        if not STRESS_PLAUSIBLE_MIN_MPA <= peak <= STRESS_PLAUSIBLE_MAX_MPA:
            self._warn_column(
                "Load",
                STRESS_IMPLAUSIBLE,
                f"The largest stress is {format_number(peak)} MPa. It is usually "
                f"between {format_number(STRESS_PLAUSIBLE_MIN_MPA)} and "
                f"{format_number(STRESS_PLAUSIBLE_MAX_MPA)} MPa.",
                "Check the units of the load, of the width and of the thickness.",
            )

    def check_number_of_cycles(self) -> None:
        """The file cannot have more cycles than the test."""
        form_cycles = self._get_positive("number_of_cycles")
        data = self._get_data("N_cycles")
        if form_cycles is None or data is None:
            return
        last_cycle = data["N_cycles"].max()
        if last_cycle > form_cycles * (1 + CYCLES_TOLERANCE):
            self.checker.add_to_field(
                "number_of_cycles",
                CYCLES_FORM_VS_DATA,
                Severity.ERROR,
                f"The file goes up to cycle {last_cycle:.0f}, but the form says "
                f"{form_cycles:.0f} cycles.",
                "Check the number of cycles in the form.",
            )
        # The measurements of a run-out can stop before the end of the test.
        elif self.specimen.get("run_out") is False and last_cycle < form_cycles * (
            1 - CYCLES_TOLERANCE
        ):
            self._warn_field(
                "number_of_cycles",
                CYCLES_FORM_VS_DATA,
                f"The file stops at cycle {last_cycle:.0f}, but the specimen failed "
                f"at cycle {form_cycles:.0f}.",
                "Check that the file contains the whole test.",
            )

    def check_maximum_load(self) -> None:
        """The calculation ignores the cycles that are far from the maximum load."""
        maximum_load = self.specimen.get("maximum_load")
        data = self._get_data("N_cycles", "Load")
        if not maximum_load or data is None:
            return
        is_usable = find_usable_cycles(data, maximum_load)
        if is_usable.all():
            return
        if is_usable.any():
            severity = Severity.WARNING
            message = (
                f"{(~is_usable).sum()} of the {len(is_usable)} cycles are not used."
            )
        else:
            severity = Severity.ERROR
            message = "No cycle can be used."
        self.checker.add_to_field(
            "maximum_load",
            MAXIMUM_LOAD_FORM_VS_DATA,
            severity,
            f"{message} A cycle needs at least 2 points, and its maximum load must be "
            f"within {MAXIMUM_LOAD_TOLERANCE:.0%} of the maximum load of the form "
            f"({format_number(maximum_load)} N).",
            "Check the maximum load, and the unit of the load in the file.",
        )

    def check_initial_crack_length(self) -> None:
        """The first crack length of the file is the one before the test."""
        form_length = self.specimen.get("initial_crack_length")
        data = self._get_data("Crack_length")
        if form_length is None or data is None:
            return
        first_length = data["Crack_length"].iloc[0]
        if abs(first_length - form_length) > INITIAL_CRACK_LENGTH_TOLERANCE_MM:
            self._warn_field(
                "initial_crack_length",
                INITIAL_CRACK_LENGTH_VS_DATA,
                f"The first crack length is {format_number(first_length)} mm in the "
                f"file, but {format_number(form_length)} mm in the form.",
                "Check both values and their units.",
            )

    def check_r_ratio(self) -> None:
        """In each cycle, R is the minimum divided by the maximum."""
        form_ratio = self.experiment.get("fatigue_r_ratio")
        key = CONTROL_MODE_COLUMN.get(self.experiment.get("control_mode"))
        data = self._get_data("N_cycles", key) if key else None
        if form_ratio is None or data is None:
            return
        cycles = data.groupby("N_cycles")[key]
        points_per_cycle = len(data) / cycles.ngroups
        if points_per_cycle < MIN_POINTS_PER_CYCLE_FOR_R_RATIO:
            self.checker.add_to_field(
                None,
                R_RATIO_VS_DATA,
                Severity.INFO,
                "We cannot check the R ratio: the file has only "
                f"{format_number(points_per_cycle)} points per cycle.",
            )
            return
        maximums = cycles.max()
        data_ratio = (cycles.min() / maximums)[maximums != 0].median()
        if abs(data_ratio - form_ratio) > R_RATIO_TOLERANCE:
            self._warn_field(
                None,
                R_RATIO_VS_DATA,
                f"The R ratio is about {format_number(data_ratio)} in the file, but "
                f"{format_number(form_ratio)} in the form.",
                "Check the R ratio, the control mode, and the signs in the file.",
            )

    def check_frequency(self) -> None:
        """The frequency is the number of cycles per second."""
        form_frequency = self.experiment.get("fatigue_frequency")
        data = self._get_data("Time", "N_cycles")
        if form_frequency is None or form_frequency <= 0 or data is None:
            return
        # From the start of the first cycle to the start of the last one.
        starts = data.drop_duplicates("N_cycles")
        elapsed = starts.iloc[-1] - starts.iloc[0]
        if elapsed["Time"] <= 0 or elapsed["N_cycles"] <= 0:
            return
        data_frequency = elapsed["N_cycles"] / elapsed["Time"]
        if abs(data_frequency - form_frequency) > FREQUENCY_TOLERANCE * form_frequency:
            self._warn_field(
                None,
                FREQUENCY_VS_DATA,
                f"The frequency is about {format_number(data_frequency)} Hz in the "
                f"file, but {format_number(form_frequency)} Hz in the form.",
                "Check the frequency, and the unit of the time in the file.",
            )

    def check_young_modulus(self) -> None:
        """The modulus is the slope of the stress at the start of the test."""
        data = self._get_data("Load", "exx")
        if data is None:
            return
        peak_position = data["Load"].abs().to_numpy().argmax()
        point_count = int((peak_position + 1) * YOUNG_MODULUS_FIT_FRACTION)
        start = data.iloc[:point_count]
        stress = self._get_stress(start["Load"])
        if (
            stress is None
            or point_count < MIN_POINTS_FOR_MODULUS_FIT
            or start["exx"].nunique() < 2
        ):
            return
        modulus_gpa = abs(np.polyfit(start["exx"], stress, 1)[0]) / 1000
        minimum, maximum = YOUNG_MODULUS_PLAUSIBLE_RANGE_GPA
        if not minimum <= modulus_gpa <= maximum:
            self._warn_column(
                "exx",
                YOUNG_MODULUS_IMPLAUSIBLE,
                f"The data give a Young's modulus of {format_number(modulus_gpa)} GPa. "
                f"It is usually between {format_number(minimum)} and "
                f"{format_number(maximum)} GPa.",
                "Check the units of the strain and of the load.",
            )

    def check_strain(self) -> None:
        """The displacement divided by the length is about the strain."""
        length = self._get_positive("length")
        strains, displacements = self._get_data("exx"), self._get_data("u")
        if length is None or strains is None or displacements is None:
            return
        measured = strains["exx"].abs().max()
        calculated = displacements["u"].abs().max() / length
        smallest, largest = sorted([measured, calculated])
        if 0 < smallest * STRAIN_VS_DISPLACEMENT_MAX_FACTOR < largest:
            self._warn_column(
                "exx",
                STRAIN_VS_DISPLACEMENT,
                f"The largest strain is {format_number(measured)}, but the "
                f"displacement and the length give {format_number(calculated)}.",
                "Check the units of the strain, of the displacement and of the length.",
            )


def run_coherence_checks(
    experiment: dict, specimen: dict, table: NormalizedTable, specimen_id: str
) -> list[Finding]:
    """Compare the forms with the file of one specimen."""
    checker = FileChecker(specimen_id)
    comparison = _Comparison(checker, experiment, specimen, table)
    experiment_type = experiment.get("experiment_type")
    comparison.check_columns()
    comparison.check_stress()
    if experiment_type == "FA":
        comparison.check_number_of_cycles()
        comparison.check_frequency()
        if comparison.is_fracture:
            comparison.check_initial_crack_length()
        else:
            comparison.check_maximum_load()
            comparison.check_r_ratio()
    elif experiment_type == "QS":
        comparison.check_strain()
        if comparison.is_fracture:
            comparison.check_initial_crack_length()
        else:
            comparison.check_young_modulus()
    return checker.findings


def check_run_outs(specimens: dict[str, dict]) -> list[Finding]:
    """
    Compare the run-outs with the specimens that failed.

    A run-out did not fail. It is strange if it was stopped before the others failed.
    """
    with_cycles = {
        specimen_id: values
        for specimen_id, values in specimens.items()
        if "number_of_cycles" in values
    }
    failures = [
        values["number_of_cycles"]
        for values in with_cycles.values()
        if values.get("run_out") is False
    ]
    if not failures:
        return []
    usual_cycles = np.median(failures)
    findings = []
    for specimen_id, values in with_cycles.items():
        if values.get("run_out") and values["number_of_cycles"] < usual_cycles:
            checker = FileChecker(specimen_id)
            checker.add_to_field(
                "run_out",
                RUN_OUT_FEWER_CYCLES,
                Severity.WARNING,
                f"This run-out stopped at cycle {values['number_of_cycles']:.0f}, but "
                f"the other specimens failed around cycle {usual_cycles:.0f}.",
                "Check the run-out and the number of cycles.",
            )
            findings += checker.findings
    return findings
