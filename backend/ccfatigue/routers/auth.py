"""
Handle /auth requests: the login of the admins
"""
import logging

from fastapi import APIRouter, Depends, Request, Response
from fastapi.responses import RedirectResponse
from pydantic import BaseModel
from sqlalchemy.orm import Session

from ccfatigue.auth import epfl_login
from ccfatigue.auth.admin_session import (
    LoginRefusedError,
    close_session,
    open_session,
    require_admin,
)
from ccfatigue.config import settings
from ccfatigue.models.database import UserAccount
from ccfatigue.services.database import get_sync_session

logger = logging.getLogger(__name__)

# The page of the website where the admins log in.
ADMIN_PAGE = "/admin"

router = APIRouter(prefix="/auth", tags=["auth"])


class AdminModel(BaseModel):
    """The admin who is logged in."""

    email: str
    name: str | None

    class Config:
        orm_mode = True


def answer_login_refused(_request: Request, error: LoginRefusedError) -> Response:
    """Go back to the admin page, which explains the reason."""
    return RedirectResponse(f"{ADMIN_PAGE}?refused={error.reason}", 303)


# The browser opens these two addresses itself: the generated client does not need them.
@router.get("/login", include_in_schema=False)
def login(request: Request, session: Session = Depends(get_sync_session)):
    """
    Send the admin to the EPFL login page
    """
    if settings.dev_login_email:
        logger.warning("DEVELOPMENT LOGIN: a session is opened without any password.")
        return _enter(session, settings.dev_login_email)
    return epfl_login.send_to_epfl(request)


@router.get("/callback", include_in_schema=False)
def callback(request: Request, session: Session = Depends(get_sync_session)):
    """
    Receive the answer of EPFL and open the session, if the person is an admin
    """
    return _enter(session, epfl_login.read_email(request))


@router.get("/me", response_model=AdminModel)
def get_logged_in_admin(admin: UserAccount = Depends(require_admin)):
    """
    Get the admin who is logged in
    """
    return admin


@router.post("/logout", status_code=204)
def logout(request: Request, session: Session = Depends(get_sync_session)) -> Response:
    """
    Close the session
    """
    response = Response(status_code=204)
    close_session(session, request, response)
    return response


def _enter(session: Session, email: str) -> Response:
    """Open the session, and go to the admin page."""
    response = RedirectResponse(ADMIN_PAGE, 303)
    open_session(session, response, email)
    return response
