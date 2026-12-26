"""The list of admins. There is always at least one."""
import logging

from fastapi import HTTPException
from sqlalchemy.dialects.postgresql import insert
from sqlalchemy.orm import Session

from ccfatigue.models.database import Submission, UserAccount
from ccfatigue.upload.checks.experiment_checks import EMAIL_PATTERN

logger = logging.getLogger(__name__)


def add_first_admin(session: Session, email: str) -> None:
    """Add the admin of the settings, only if there is no admin at all."""
    if email.strip() and session.query(UserAccount).first() is None:
        # Two servers can start at the same time: the second one changes nothing.
        _insert(session, email)
        logger.warning("The first admin was added from the settings.")


def get_admin_emails(session: Session) -> list[str]:
    """List the people to inform when a dataset arrives."""
    return [admin.email for admin in list_admins(session)]


def list_admins(session: Session) -> list[UserAccount]:
    return session.query(UserAccount).order_by(UserAccount.id).all()


def add_admin(session: Session, email: str, name: str | None) -> None:
    if not EMAIL_PATTERN.fullmatch(email.strip()):
        raise HTTPException(422, "This is not an email address.")
    if not _insert(session, email, name):
        raise HTTPException(409, "This person is already an admin.")


def remove_admin(session: Session, admin_id: int) -> None:
    """Remove an admin, who loses the access immediately."""
    # The lock matters if two admins remove each other at the same moment.
    admins = session.query(UserAccount).with_for_update().all()
    admin = next((admin for admin in admins if admin.id == admin_id), None)
    if admin is None:
        raise HTTPException(404, "Admin not found")
    if len(admins) == 1:
        raise HTTPException(409, "The last admin cannot be removed.")
    # Their decisions stay, without a name.
    session.query(Submission).filter_by(reviewed_by=admin_id).update(
        {"reviewed_by": None}
    )
    session.delete(admin)
    session.commit()


def _insert(session: Session, email: str, name: str | None = None) -> bool:
    """Add an admin. Return False if the email is already in the list."""
    values = {"email": email.strip().lower(), "name": name, "role": "admin"}
    row = insert(UserAccount).values(**values).on_conflict_do_nothing()
    is_added = session.execute(row).rowcount == 1
    session.commit()
    return is_added
