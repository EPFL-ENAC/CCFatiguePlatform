"""
Tests of the calculations.

Calculate each specimen of the Data folder, and compare with reference_results.json.
These references were saved before the code was reorganised, so the results
must stay the same.

"""
import json
import math
from pathlib import Path

import pandas as pd
import pytest

from ccfatigue.experiment.fatigue import calculate_fatigue
from ccfatigue.experiment.hysteresis import find_usable_cycles
from ccfatigue.experiment.quasi_static import calculate_quasi_static
from ccfatigue.import_datasets import read_experiment, read_tests
from ccfatigue.models.database import Experiment

TESTS = Path(__file__).resolve().parent
DATA = TESTS.parents[1] / "Data" / "preprocessed"
REFERENCES = json.loads((TESTS / "reference_results.json").read_text())


def calculate(folder, number):
    """Calculate one specimen, directly from its files."""
    experiment = Experiment(**read_experiment(folder))
    test = next(t for t in read_tests(folder) if t.sequential_number == number)
    measurements = pd.read_csv(folder / f"measure_{number:03d}.csv")
    is_fatigue = experiment.experiment_type == "FA"
    function = calculate_fatigue if is_fatigue else calculate_quasi_static
    return function(experiment, test, measurements).dict()


def summarize(value):
    """Replace each list of numbers by its length and its sum, to keep it short."""
    if isinstance(value, dict):
        return {key: summarize(item) for key, item in value.items()}
    if isinstance(value, list):
        if value and isinstance(value[0], dict):
            return [summarize(item) for item in value]
        return {"count": len(value), "sum": math.fsum(value)}
    if isinstance(value, float) and math.isnan(value):
        return None
    return value


def assert_same(value, expected, name):
    """Compare two results. Only a rounding difference is accepted."""
    if isinstance(expected, dict):
        assert value.keys() == expected.keys(), name
        for key in expected:
            assert_same(value[key], expected[key], f"{name}.{key}")
    elif isinstance(expected, list):
        assert len(value) == len(expected), name
        for index, item in enumerate(expected):
            assert_same(value[index], item, f"{name}[{index}]")
    elif isinstance(expected, float):
        assert value == pytest.approx(expected, rel=1e-6, abs=1e-9), name
    else:
        assert value == expected, name


def test_every_specimen_has_a_reference():
    """A new dataset in the Data folder needs a reference too."""
    specimens = [
        f"{path.parent.name}/{path.stem}" for path in DATA.glob("*/measure_*.csv")
    ]
    assert sorted(specimens) == sorted(REFERENCES)


@pytest.mark.parametrize("specimen", REFERENCES)
def test_results_are_unchanged(specimen):
    """The graphs and the values of the website stay the same."""
    folder, file = specimen.split("/")
    results = calculate(DATA / folder, int(file[-3:]))
    assert_same(summarize(results), REFERENCES[specimen], specimen)


def test_a_wrong_maximum_load_gives_a_clear_error():
    """No cycle can be used if the maximum load does not match the measurements."""
    folder = DATA / "TST_Mannino_2023-10_FA"
    test = read_tests(folder)[0]
    test.maximum_load *= 10
    with pytest.raises(ValueError, match="maximum load"):
        calculate_fatigue(
            Experiment(**read_experiment(folder)),
            test,
            pd.read_csv(folder / "measure_001.csv"),
        )


@pytest.mark.parametrize("maximum_load", [1000, -1000])
def test_usable_cycles(maximum_load):
    """The maximum load is negative in a compression test."""
    measurements = pd.DataFrame(
        # Cycle 2 has only one point, and cycle 3 goes too high.
        {"N_cycles": [1, 1, 2, 3, 3], "Load": [0.95, 0.95, 1, 1.2, 1.2]}
    )
    measurements["Load"] *= maximum_load
    is_usable = find_usable_cycles(measurements, maximum_load)
    assert is_usable.to_dict() == {1: True, 2: False, 3: False}
