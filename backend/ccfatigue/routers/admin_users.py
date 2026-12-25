"""
Handle /admin/users requests: the list of admins, only for the admins
"""
from fastapi import APIRouter, Depends
from sqlalchemy.orm import Session

from ccfatigue.auth import admin_list
from ccfatigue.auth.admin_session import require_admin
from ccfatigue.models.admin_api import AdminInList, NewAdmin
from ccfatigue.services.database import get_sync_session

router = APIRouter(
    prefix="/admin/users",
    tags=["admin"],
    dependencies=[Depends(require_admin)],
)


@router.get("", response_model=list[AdminInList])
def get_admins(session: Session = Depends(get_sync_session)):
    """
    Get the list of admins
    """
    return admin_list.list_admins(session)


@router.post("", status_code=204)
def add_admin(admin: NewAdmin, session: Session = Depends(get_sync_session)) -> None:
    """
    Add an admin
    """
    admin_list.add_admin(session, admin.email, admin.name)


@router.delete("/{user_id}", status_code=204)
def remove_admin(user_id: int, session: Session = Depends(get_sync_session)) -> None:
    """
    Remove an admin. Refused for the last one
    """
    admin_list.remove_admin(session, user_id)
