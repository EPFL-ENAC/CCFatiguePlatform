"""
Handle /admin/experiments requests: the published data, only for the admins
"""
from fastapi import APIRouter, Depends
from sqlalchemy.orm import Session

from ccfatigue.auth.admin_session import require_admin
from ccfatigue.models.admin_api import ManagedExperiment, RecalculationReceipt
from ccfatigue.services import published_data
from ccfatigue.services.database import get_sync_session

router = APIRouter(
    prefix="/admin/experiments",
    tags=["admin"],
    dependencies=[Depends(require_admin)],
)


@router.get("", response_model=list[ManagedExperiment])
def get_managed_experiments(session: Session = Depends(get_sync_session)):
    """
    Get the published and hidden experiments
    """
    return published_data.list_experiments(session)


@router.post("/recalculate", response_model=RecalculationReceipt)
def recalculate_all_experiments(session: Session = Depends(get_sync_session)):
    """
    Calculate the results of all the experiments again
    """
    return RecalculationReceipt(failed_ids=published_data.recalculate_all(session))


@router.post("/{experiment_id}/recalculate", status_code=204)
def recalculate_experiment(
    experiment_id: int, session: Session = Depends(get_sync_session)
) -> None:
    """
    Calculate the results of an experiment again
    """
    published_data.recalculate(session, experiment_id)


@router.post("/{experiment_id}/hide", status_code=204)
def hide_experiment(
    experiment_id: int, session: Session = Depends(get_sync_session)
) -> None:
    """
    Hide an experiment from the visitors
    """
    published_data.hide(session, experiment_id)


@router.post("/{experiment_id}/show", status_code=204)
def show_experiment(
    experiment_id: int, session: Session = Depends(get_sync_session)
) -> None:
    """
    Show a hidden experiment again
    """
    published_data.show(session, experiment_id)


@router.delete("/{experiment_id}", status_code=204)
def delete_experiment(
    experiment_id: int, session: Session = Depends(get_sync_session)
) -> None:
    """
    Delete an experiment permanently
    """
    published_data.delete(session, experiment_id)
