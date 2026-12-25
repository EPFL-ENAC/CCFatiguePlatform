"""
The session of an admin, from the login to the logout.

The browser keeps a random token in a cookie. The database keeps only its hash, so a
copy of the database does not open any session.
"""
import hashlib
import logging
import secrets
from datetime import datetime, timedelta, timezone

from fastapi import Depends, HTTPException, Request
from fastapi.responses import Response
from sqlalchemy import func
from sqlalchemy.dialects.postgresql import insert
from sqlalchemy.orm import Session

from ccfatigue.models.database import AdminSession, UserAccount
from ccfatigue.services.database import get_sync_session

logger = logging.getLogger(__name__)

COOKIE = "ccfatigue_session"
DURATION = timedelta(hours=8)
# Scripts cannot read the cookie, and other websites cannot use it for an action.
COOKIE_OPTIONS = {"httponly": True, "secure": True, "samesite": "lax"}


class LoginRefusedError(Exception):
    """The person cannot log in. The page explains the reason."""

    def __init__(self, reason: str):
        super().__init__(reason)
        self.reason = reason  # "unavailable" or "not_admin"


def add_first_admin(session: Session, email: str) -> None:
    """Add the admin of the settings, only if there is no admin at all."""
    email = email.strip().lower()
    if email and session.query(UserAccount).first() is None:
        # Two servers can start at the same time.
        row = insert(UserAccount).values(email=email, role="admin")
        session.execute(row.on_conflict_do_nothing())
        session.commit()
        logger.warning("The first admin was added from the settings.")


def get_admin_emails(session: Session) -> list[str]:
    """List the people to inform when a dataset arrives."""
    return [email for email, in session.query(UserAccount.email)]


def open_session(session: Session, response: Response, email: str) -> None:
    """Log in a person whose email is confirmed, if this person is an admin."""
    admin = (
        session.query(UserAccount)
        .filter(func.lower(UserAccount.email) == email.strip().lower())
        .one_or_none()
    )
    if admin is None:
        raise LoginRefusedError("not_admin")
    now = datetime.now(timezone.utc)
    session.query(AdminSession).filter(AdminSession.expires_at <= now).delete()
    token = secrets.token_urlsafe(32)
    session.add(
        AdminSession(
            token_hash=_hash(token), user_id=admin.id, expires_at=now + DURATION
        )
    )
    session.commit()
    max_age = int(DURATION.total_seconds())
    response.set_cookie(COOKIE, token, max_age=max_age, **COOKIE_OPTIONS)


def close_session(session: Session, request: Request, response: Response) -> None:
    """Log out: the token no longer works, even if someone copied it."""
    token_hash = _hash(request.cookies.get(COOKIE, ""))
    session.query(AdminSession).filter_by(token_hash=token_hash).delete()
    session.commit()
    response.delete_cookie(COOKIE, **COOKIE_OPTIONS)


def require_admin(
    request: Request, session: Session = Depends(get_sync_session)
) -> UserAccount:
    """
    Return the admin who sends the request, or refuse it.

    Every admin route depends on this function. It reads the list of admins each time:
    an admin who is removed loses the access immediately.
    """
    # The cookie is also sent by the other websites of epfl.ch.
    origin = request.headers.get("sec-fetch-site", "same-origin")
    if request.method != "GET" and origin != "same-origin":
        raise HTTPException(403, "This action must come from the CCFatigue website.")
    admin = (
        session.query(UserAccount)
        .join(AdminSession, AdminSession.user_id == UserAccount.id)
        .filter(
            AdminSession.token_hash == _hash(request.cookies.get(COOKIE, "")),
            AdminSession.expires_at > datetime.now(timezone.utc),
        )
        .one_or_none()
    )
    if admin is None:
        raise HTTPException(401, "You are not logged in.")
    return admin


def _hash(token: str) -> str:
    return hashlib.sha256(token.encode()).hexdigest()
