"""
Processing of an experiment: calculate its results once, and store them.

The key results go in the table test_result. The points of the graphs go in the
file curves.json of each specimen. The pages will only have to read them.
"""
import io
import json
import math
from datetime import datetime, timezone
from typing import Any, Dict, Union

import pandas as pd
from sqlalchemy.orm import Session

from ccfatigue import __version__
from ccfatigue.experiment.fatigue import FatigueTest, calculate_fatigue
from ccfatigue.experiment.quasi_static import QuasiStaticTest, calculate_quasi_static
from ccfatigue.models.database import DataFile, Experiment, Test, TestResult
from ccfatigue.services import file_storage

Results = Union[FatigueTest, QuasiStaticTest]

# The "other" tests (OT) have no calculation.
CALCULATIONS = {"FA": calculate_fatigue, "QS": calculate_quasi_static}

# Columns of the table test_result that are not results.
OTHER_COLUMNS = {"id", "test_id", "code_version", "calculated_at"}

# Columns that have another name in the results.
RESULT_NAMES = {
    column + method: name + method
    for column, name in [("g_th_", "G_th_"), ("bridging_length_", "bridginglength_")]
    for method in ("mbt", "mcc", "ecm")
}


def process_experiment(session: Session, experiment: Experiment) -> None:
    """
    Calculate and store the results of all the specimens of an experiment.

    New results replace the old ones. The caller must commit the session.
    """
    # Aggregated data are already results.
    if experiment.data_level == "aggregated":
        return
    calculate = CALCULATIONS.get(experiment.experiment_type)
    if calculate is None:
        return
    # Calculate everything first: after an error, the old results are still there.
    all_results = []
    for test in experiment.tests:
        source = find_file(session, test, "measurements").one()
        measurements = pd.read_csv(io.BytesIO(file_storage.read(source.path)))
        results = calculate(experiment, test, measurements)
        all_results.append((test, source, get_key_results(results), to_json(results)))

    for test, source, key_results, curves in all_results:
        store_key_results(session, test, key_results)
        store_curves(session, test, source.submission_id, curves)


def find_file(session: Session, test: Test, kind: str):
    """Look for the file of a specimen that has this kind."""
    return session.query(DataFile).filter_by(test_id=test.id, kind=kind)


def get_key_results(results: Results) -> Dict[str, Any]:
    """Give the value of each result column of the table test_result."""
    values = {}
    for column in TestResult.__table__.columns.keys():
        if column not in OTHER_COLUMNS:
            value = getattr(results, RESULT_NAMES.get(column, column), None)
            # "Not a number" means that there is no result, like an empty cell.
            is_nan = isinstance(value, float) and math.isnan(value)
            values[column] = None if is_nan else value
    return values


def to_json(results: Results) -> bytes:
    """Write the points of the graphs: all the results that are lists."""
    curves = {
        name: value
        for name, value in results.dict().items()
        if isinstance(value, (list, dict))
    }
    # A point that is not a number cannot be drawn: it stops with an error.
    return json.dumps(curves, allow_nan=False, separators=(",", ":")).encode()


def store_key_results(session: Session, test: Test, values: Dict[str, Any]) -> None:
    """Write the line of a specimen in the table test_result."""
    row = session.query(TestResult).filter_by(test_id=test.id).one_or_none()
    if row is None:
        row = TestResult(test_id=test.id)
        session.add(row)
    for column, value in values.items():
        setattr(row, column, value)
    row.code_version = __version__
    row.calculated_at = datetime.now(timezone.utc)


def store_curves(
    session: Session, test: Test, submission_id: int, content: bytes
) -> None:
    """Write curves.json, and its line in the table data_file."""
    path = file_storage.save_curves(test.id, content)
    row = find_file(session, test, "curves").one_or_none()
    if row is None:
        row = DataFile(
            submission_id=submission_id, test_id=test.id, kind="curves", path=path
        )
        session.add(row)
    row.created_at = datetime.now(timezone.utc)
