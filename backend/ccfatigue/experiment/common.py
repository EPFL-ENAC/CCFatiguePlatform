"""Read a specimen and its measurements, before the calculations."""
import os
from typing import Tuple

import pandas as pd
from sqlalchemy.ext.asyncio import AsyncSession
from sqlalchemy.future import select

from ccfatigue.config import settings
from ccfatigue.models.database import Experiment, Test

DATA_DIRECTORY: str = os.path.join(settings.data_path, "preprocessed")  # type: ignore


async def load_specimen(
    session: AsyncSession, experiment_id: int, test_id: int
) -> Tuple[Experiment, Test]:
    """Read a specimen and its experiment in the database."""
    result = await session.execute(
        select(Experiment, Test)
        .join(Test, Test.experiment_id == Experiment.id)
        .where(Experiment.id == experiment_id)
        .where(Test.id == test_id)
    )
    return result.one()  # type: ignore


def read_measurements(experiment: Experiment, test: Test) -> pd.DataFrame:
    """Read the measurements of a specimen in the Data folder."""
    researcher = experiment.researcher.split(" ")[-1]
    folder = f"TST_{researcher}_{experiment.date}_{experiment.experiment_type}"
    filename = f"measure_{test.sequential_number:03d}.csv"
    return pd.read_csv(os.path.join(DATA_DIRECTORY, folder, filename))
