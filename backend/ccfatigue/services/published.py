"""
Published experiments: the only ones that visitors can see.

An experiment is published if its submission is approved. Every public route
that reads experiments or tests must use this file.
"""
from fastapi import Depends, HTTPException
from sqlalchemy.ext.asyncio import AsyncSession
from sqlalchemy.future import select

from ccfatigue.models.database import Submission, Test
from ccfatigue.services.database import get_session

# To use in a query: .where(Experiment.id.in_(PUBLISHED_EXPERIMENT_IDS))
PUBLISHED_EXPERIMENT_IDS = select(Submission.experiment_id).where(
    Submission.status == "approved"
)


async def require_published_test(
    experiment_id: int,
    test_id: int,
    session: AsyncSession = Depends(get_session),
) -> None:
    """Answer "not found" if the test does not exist or is not published."""
    test = await session.scalar(
        select(Test.id)
        .where(Test.id == test_id)
        .where(Test.experiment_id == experiment_id)
        .where(Test.experiment_id.in_(PUBLISHED_EXPERIMENT_IDS))
    )
    # The same answer in both cases: a visitor cannot guess what is hidden.
    if test is None:
        raise HTTPException(status_code=404, detail="Test not found")
