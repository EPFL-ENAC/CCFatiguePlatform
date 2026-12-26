import logging

from fastapi import FastAPI
from fastapi_pagination import add_pagination
from sqlalchemy.orm import Session

from ccfatigue import __name__, __version__
from ccfatigue.auth.admin_list import add_first_admin
from ccfatigue.auth.admin_session import LoginRefusedError
from ccfatigue.config import settings
from ccfatigue.routers import (
    admin_experiments,
    admin_submissions,
    admin_users,
    analysis,
    auth,
    experiments,
    root,
    tests,
    upload,
)
from ccfatigue.services.database import sync_engine
from ccfatigue.upload.drafts.draft_service import DraftError
from ccfatigue.utils.fastapi import (
    answer_unexpected_error,
    use_route_names_as_operation_ids,
)
from init_db import upgrade_database

upgrade_database()
with Session(sync_engine) as session:
    add_first_admin(session, settings.first_admin_email)

if settings.dev_login_email:
    logging.getLogger(__name__).warning(
        "DEVELOPMENT LOGIN is on: everyone can log in as an admin. "
        "Never use DEV_LOGIN_EMAIL on a server."
    )

app = FastAPI(
    title=__name__,
    version=__version__,
    root_path=settings.root_path,
)

app.include_router(root.router)
app.include_router(experiments.router)
app.include_router(tests.router)
app.include_router(analysis.router)
app.include_router(upload.router)
app.include_router(auth.router)
app.include_router(admin_submissions.router)
app.include_router(admin_experiments.router)
app.include_router(admin_users.router)
app.add_exception_handler(DraftError, upload.answer_draft_error)
app.add_exception_handler(LoginRefusedError, auth.answer_login_refused)
app.add_exception_handler(Exception, answer_unexpected_error)
add_pagination(app)
use_route_names_as_operation_ids(app)
