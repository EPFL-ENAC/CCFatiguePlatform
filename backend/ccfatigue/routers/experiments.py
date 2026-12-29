"""
Handle /experiments requests
"""

from typing import Any, List, Optional

from fastapi import APIRouter, Depends, Path, Query
from fastapi_pagination import Page
from fastapi_pagination.ext.async_sqlalchemy import paginate
from sqlalchemy.ext.asyncio import AsyncSession
from sqlalchemy.future import select

from ccfatigue.experiment.fatigue import FatigueTest
from ccfatigue.experiment.quasi_static import QuasiStaticTest
from ccfatigue.experiment.stored_results import read_results
from ccfatigue.models.api import ExperimentFieldNames, ExperimentModel, SnPointModel
from ccfatigue.models.database import Experiment, Test
from ccfatigue.services.database import get_session
from ccfatigue.services.published import (
    PUBLISHED_EXPERIMENT_IDS,
    require_published_test,
)
from ccfatigue.utils.search_filters import get_text_clause, get_where_clauses

router = APIRouter(
    prefix="/experiments",
    tags=["experiments"],
)


@router.get("", response_model=Page[ExperimentModel])
async def get_experiments(
    session: AsyncSession = Depends(get_session),
    query: Optional[str] = Query(""),
    text_search: Optional[str] = Query(""),
):
    """
    Get all experiments
    """
    query_where_clauses: List[Any] = get_where_clauses(query, Experiment)
    text_search_where_clauses: List[Any] = (
        [get_text_clause(f"%{text_search}%", Experiment)] if text_search else []
    )
    return await paginate(
        session,
        select(Experiment).where(
            Experiment.id.in_(PUBLISHED_EXPERIMENT_IDS),
            *query_where_clauses,
            *text_search_where_clauses,
        ),
    )


@router.get("/{field}/distinct", response_model=List[str])
async def get_field_distinct(
    session: AsyncSession = Depends(get_session),
    field: ExperimentFieldNames = Path(...),
):
    """
    Get all distinct values for field column, sorted
    """
    return sorted(
        [
            item[0]
            for item in await session.execute(
                select(Experiment.__dict__[field.value])
                .where(Experiment.id.in_(PUBLISHED_EXPERIMENT_IDS))
                .distinct()
            )  # type: ignore
            if item[0] is not None
        ]
    )


@router.get("/{experiment_id}/sn-points", response_model=List[SnPointModel])
async def get_sn_points(
    session: AsyncSession = Depends(get_session),
    experiment_id: int = Path(...),
):
    """
    Get all the points of an experiment with aggregated fatigue data
    """
    points = await session.scalars(
        select(Test)
        .join(Experiment, Experiment.id == Test.experiment_id)
        .where(Experiment.id == experiment_id)
        .where(Experiment.id.in_(PUBLISHED_EXPERIMENT_IDS))
        .where(Experiment.data_level == "aggregated")
        # The other types have no S-N graph.
        .where(Experiment.experiment_type == "FA")
        .order_by(Test.sequential_number)
    )
    return points.all()


@router.get(
    "/{experiment_id}/fatigue/{test_id}",
    response_model=FatigueTest,
    dependencies=[Depends(require_published_test)],
)
async def get_fatigue_test(
    session: AsyncSession = Depends(get_session),
    experiment_id: int = Path(...),
    test_id: int = Path(),
) -> FatigueTest:
    """
    Return test result data
    """
    return await read_results(session, test_id, FatigueTest)


@router.get(
    "/{experiment_id}/quasi-static/{test_id}",
    response_model=QuasiStaticTest,
    dependencies=[Depends(require_published_test)],
)
async def get_quasi_static_test(
    session: AsyncSession = Depends(get_session),
    experiment_id: int = Path(...),
    test_id: int = Path(),
) -> QuasiStaticTest:
    """
    Return quasi static test
    """
    return await read_results(session, test_id, QuasiStaticTest)
