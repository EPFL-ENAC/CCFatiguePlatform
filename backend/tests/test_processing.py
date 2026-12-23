"""
Tests of the processing of an experiment.

The real datasets are imported in a temporary database and folder. Then the
stored results are compared with a new calculation.

"""
import json
import math

import pandas as pd
import pytest

from ccfatigue.experiment import processing
from ccfatigue.experiment.processing import RESULT_NAMES, get_key_results
from ccfatigue.import_datasets import import_datasets
from ccfatigue.models.database import DataFile, Experiment, Test, TestResult
from ccfatigue.services import file_storage


@pytest.fixture
def imported(session):
    """Open a temporary database that contains the datasets."""
    import_datasets(session)
    return session


def recalculate(session, test):
    """Calculate a specimen again, without storing anything."""
    file = processing.find_file(session, test, "measurements").one()
    measurements = pd.read_csv(file_storage.full_path(file.path))
    calculate = processing.CALCULATIONS[test.experiment.experiment_type]
    return calculate(test.experiment, test, measurements).dict()


def test_nothing_is_lost(imported):
    """Each result is stored in the table test_result or in curves.json."""
    tests = imported.query(Test).all()
    assert imported.query(TestResult).count() == len(tests)

    for test in tests:
        row = imported.query(TestResult).filter_by(test_id=test.id).one()
        assert row.code_version and row.calculated_at
        file = processing.find_file(imported, test, "curves").one()
        stored = json.loads(file_storage.read(file.path))
        for column in TestResult.__table__.columns.keys():
            stored[RESULT_NAMES.get(column, column)] = getattr(row, column)

        for name, value in recalculate(imported, test).items():
            # These values are already in the table test.
            if name in ("specimen_id", "specimen_name", "run_out"):
                continue
            if name == "initial_crack_length":
                continue
            if isinstance(value, float) and math.isnan(value):
                value = None
            assert stored[name] == value, f"{test.specimen_name}: {name}"


def test_new_results_replace_the_old_ones(imported):
    """Processing again adds no line, and corrects a wrong value."""
    row = imported.query(TestResult).filter(TestResult.toughness.is_not(None)).first()
    expected, row.toughness = row.toughness, -1
    test = imported.query(Test).filter_by(id=row.test_id).one()
    counts = [imported.query(table).count() for table in (TestResult, DataFile)]

    processing.process_experiment(imported, test.experiment)
    imported.commit()

    assert row.toughness == expected
    assert counts == [imported.query(table).count() for table in (TestResult, DataFile)]


def test_a_failed_calculation_changes_nothing(imported):
    """If one specimen fails, the results of the others are not replaced."""
    experiment = imported.query(Experiment).filter_by(researcher="Michael Nehme").one()
    paths = [
        processing.find_file(imported, test, "curves").one().path
        for test in experiment.tests
    ]
    dates = [file_storage.full_path(path).stat().st_mtime_ns for path in paths]

    experiment.tests[-1].maximum_load *= 10
    with pytest.raises(ValueError, match="maximum load"):
        processing.process_experiment(imported, experiment)

    after = [file_storage.full_path(path).stat().st_mtime_ns for path in paths]
    assert after == dates


def test_the_other_tests_have_no_results(session):
    """An "OT" experiment is accepted, and nothing is calculated."""
    experiment = Experiment(experiment_type="OT", tests=[Test()])
    session.add(experiment)
    session.flush()
    processing.process_experiment(session, experiment)
    assert session.query(TestResult).count() == 0


def test_a_value_that_is_not_a_number_is_empty():
    """Some specimens have no plateau: the cell stays empty."""

    class Results:
        toughness = 1.5
        g_plateau_mbt = math.nan
        bridginglength_mbt = 3.0

    values = get_key_results(Results())
    assert values["toughness"] == 1.5
    assert values["g_plateau_mbt"] is None
    assert values["bridging_length_mbt"] == 3.0
