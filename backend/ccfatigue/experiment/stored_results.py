"""Read the stored results of a specimen, for its page. Nothing is calculated."""
import json
from typing import Type, TypeVar

from fastapi import HTTPException
from sqlalchemy.ext.asyncio import AsyncSession
from sqlalchemy.future import select

from ccfatigue.experiment.fatigue import FatigueTest
from ccfatigue.experiment.processing import RESULT_NAMES
from ccfatigue.experiment.quasi_static import QuasiStaticTest
from ccfatigue.models.database import DataFile, Experiment, Test, TestResult
from ccfatigue.services import file_storage

R = TypeVar("R", FatigueTest, QuasiStaticTest)

EXPERIMENT_TYPES = {FatigueTest: "FA", QuasiStaticTest: "QS"}


async def read_results(session: AsyncSession, test_id: int, model: Type[R]) -> R:
    """Put together the specimen, its key results and the points of its graphs."""
    rows = await session.execute(
        select(Test, TestResult, DataFile.path)
        .join(Experiment, Experiment.id == Test.experiment_id)
        .join(TestResult, TestResult.test_id == Test.id)
        .join(DataFile, DataFile.test_id == Test.id)
        .where(Test.id == test_id)
        .where(Experiment.experiment_type == EXPERIMENT_TYPES[model])
        .where(DataFile.kind == "curves")
    )
    row = rows.one_or_none()
    if row is None:
        raise HTTPException(status_code=404, detail="No results for this test")
    test, key_results, path = row

    values = json.loads(file_storage.read(path))
    for column in TestResult.__table__.columns.keys():
        values[RESULT_NAMES.get(column, column)] = getattr(key_results, column)
    values["specimen_id"] = test.sequential_number
    values["specimen_name"] = test.specimen_name or test.sequential_number
    values["run_out"] = test.run_out
    values["initial_crack_length"] = test.initial_crack_length
    # The model keeps only the values that the page needs.
    return model(**values)
