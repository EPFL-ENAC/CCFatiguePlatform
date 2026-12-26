"""Tests of the comparison of the forms with the data files."""
import pytest
from table_helpers import SPECIMEN_ID, build_table

from ccfatigue.upload.checks.coherence_checks import (
    check_run_outs,
    run_coherence_checks,
)

FATIGUE = {
    "experiment_type": "FA",
    "fa_experiment_type": "tensile",
    "control_mode": "Load Controlled",
    "fatigue_r_ratio": 0.1,
    "fatigue_frequency": 5.0,
}
FATIGUE_FRACTURE = {"experiment_type": "FA", "fa_experiment_type": "fracture"}
QUASI_STATIC = {"experiment_type": "QS", "qs_experiment_type": "tensile"}

SPECIMEN = {
    "number_of_cycles": 3.0,
    "maximum_load": 1000.0,
    "run_out": False,
    "width": 25.0,
    "thickness": 2.0,
    "length": 100.0,
}


def make_fatigue_file(peaks=(1000, 1000, 1000), r_ratio=0.1, frequency=5):
    """Return a file with 4 points for each cycle."""
    rows = ["Load [N],N_cycles [-],Time [s]"]
    for cycle, peak in enumerate(peaks):
        middle = peak * (1 + r_ratio) / 2
        for point, load in enumerate([middle, peak, middle, peak * r_ratio]):
            rows.append(f"{load},{cycle + 1},{(cycle + point / 4) / frequency}")
    return "\n".join(rows)


def make_static_file(modulus_gpa=40, displacement=1.0):
    """Return a straight curve, up to a strain of 1 %, for a section of 50 mm²."""
    rows = ["Load [N],exx [-],u [mm]"]
    for i in range(51):
        strain = 0.01 * i / 50
        load = modulus_gpa * 1000 * strain * 50
        rows.append(f"{load},{strain},{displacement * i / 50}")
    return "\n".join(rows)


def check(text, experiment, **changes):
    """Compare a file with the correct specimen, with some changes."""
    table = build_table(text)[2]
    specimen = {**SPECIMEN, **changes}
    return run_coherence_checks(experiment, specimen, table, SPECIMEN_ID)


@pytest.mark.parametrize(
    "text, experiment, changes",
    [
        (make_fatigue_file(), FATIGUE, {}),
        # The frequency is right even with very few cycles.
        (make_fatigue_file(peaks=(1000, 1000)), FATIGUE, {"number_of_cycles": 2}),
        (make_fatigue_file(peaks=(1000,)), FATIGUE, {"number_of_cycles": 1}),
        (make_fatigue_file(), FATIGUE, {"maximum_load": 950}),
        # A run-out can go on after the last measurement.
        (make_fatigue_file(), FATIGUE, {"number_of_cycles": 10, "run_out": True}),
        (make_static_file(), QUASI_STATIC, {}),
        # The displacement of the machine is not precise.
        (make_static_file(displacement=4), QUASI_STATIC, {}),
        (
            "Load [N],Crack_length [mm],N_cycles [-]\n100,50.5,1\n100,51,3\n",
            FATIGUE_FRACTURE,
            {"initial_crack_length": 50},
        ),
        # The type of test is not chosen yet.
        ("Load [N],Crack_length [mm]\n100,50\n", {}, {}),
    ],
)
def test_forms_and_data_agree(text, experiment, changes):
    assert check(text, experiment, **changes) == []


def test_compression_test():
    """The loads are negative, and the maximum load is the closest to zero."""
    experiment = {**FATIGUE, "fa_experiment_type": "compressive"}
    experiment["fatigue_r_ratio"] = 10
    text = make_fatigue_file(peaks=[-100] * 3, r_ratio=10)
    assert check(text, experiment, maximum_load=-100) == []
    [finding] = check(text, experiment, maximum_load=-200)
    assert finding.code == "MAXIMUM_LOAD_FORM_VS_DATA"


@pytest.mark.parametrize("missing", SPECIMEN)
def test_a_missing_answer_is_not_compared(missing):
    """Another check already reports it."""
    for text, experiment in (
        (make_fatigue_file(), FATIGUE),
        (make_static_file(), QUASI_STATIC),
    ):
        assert check(text, experiment, **{missing: None}) == []


def test_a_missing_column_is_not_compared():
    for experiment in (FATIGUE, FATIGUE_FRACTURE, QUASI_STATIC):
        assert check("v [mm]\n1\n2\n", experiment, initial_crack_length=50) == []


@pytest.mark.parametrize(
    "text, changes, field, code, severity",
    [
        (
            make_fatigue_file(),
            {"number_of_cycles": 2},
            "number_of_cycles",
            "CYCLES_FORM_VS_DATA",
            "error",
        ),
        (
            make_fatigue_file(),
            {"number_of_cycles": 10},
            "number_of_cycles",
            "CYCLES_FORM_VS_DATA",
            "warning",
        ),
        (
            make_fatigue_file(),
            {"maximum_load": 400},
            "maximum_load",
            "MAXIMUM_LOAD_FORM_VS_DATA",
            "error",
        ),
        # Only one cycle is not used.
        (
            make_fatigue_file(peaks=(1000, 1200, 1000)),
            {},
            "maximum_load",
            "MAXIMUM_LOAD_FORM_VS_DATA",
            "warning",
        ),
        (make_fatigue_file(r_ratio=0.5), {}, None, "R_RATIO_VS_DATA", "warning"),
        (make_fatigue_file(frequency=10), {}, None, "FREQUENCY_VS_DATA", "warning"),
    ],
)
def test_fatigue(text, changes, field, code, severity):
    [finding] = check(text, FATIGUE, **changes)
    assert (finding.code, finding.severity) == (code, severity)
    assert finding.location.scope == "specimen"
    assert finding.location.specimen_id == SPECIMEN_ID
    assert finding.location.field_key == field


def test_r_ratio_needs_enough_points():
    text = "Load [N],N_cycles [-]\n1000,1\n100,1\n1000,3\n100,3\n"
    [finding] = check(text, FATIGUE)
    assert (finding.code, finding.severity) == ("R_RATIO_VS_DATA", "info")
    assert "only 2 points per cycle" in finding.message


def test_initial_crack_length():
    text = "Load [N],Crack_length [mm]\n100,55\n100,56\n"
    experiment = {"experiment_type": "QS", "qs_experiment_type": "fracture"}
    [finding] = check(text, experiment, initial_crack_length=50)
    assert finding.code == "INITIAL_CRACK_LENGTH_VS_DATA"
    assert finding.location.field_key == "initial_crack_length"


@pytest.mark.parametrize(
    "text, changes, column, code",
    [
        # A width in m written as mm
        (make_static_file(), {"width": 0.0025}, 0, "STRESS_IMPLAUSIBLE"),
        (make_static_file(modulus_gpa=0.04), {}, 1, "YOUNG_MODULUS_IMPLAUSIBLE"),
        (make_static_file(displacement=100), {}, 1, "STRAIN_VS_DISPLACEMENT"),
        (
            "Load [N],Crack_length [mm]\n100,1\n200,2\n",
            {},
            1,
            "FIELD_NOT_APPLICABLE_COLUMN",
        ),
        (
            "Load [N],N_cycles [-]\n100,1\n200,2\n",
            {},
            1,
            "FIELD_NOT_APPLICABLE_COLUMN",
        ),
    ],
)
def test_quasi_static(text, changes, column, code):
    findings = check(text, QUASI_STATIC, **changes)
    finding = next(finding for finding in findings if finding.code == code)
    assert finding.severity == "warning"
    assert finding.location.scope == "column"
    assert finding.location.column_index == column


def test_a_run_out_stops_after_the_others_fail():
    specimens = {
        "failed 1": {"run_out": False, "number_of_cycles": 9e5},
        "failed 2": {"run_out": False, "number_of_cycles": 1e6},
        "failed 3": {"run_out": False, "number_of_cycles": 1.1e6},
        "short": {"run_out": True, "number_of_cycles": 2e5},
        "long": {"run_out": True, "number_of_cycles": 5e6},
        "not filled": {},
    }
    [finding] = check_run_outs(specimens)
    assert finding.code == "RUN_OUT_FEWER_CYCLES"
    assert finding.location.specimen_id == "short"
    assert "200000" in finding.message
    # Without a failure, there is nothing to compare.
    assert check_run_outs({"short": specimens["short"]}) == []
