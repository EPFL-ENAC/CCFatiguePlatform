"""Tests of the login of the admins, in a temporary database."""
import json
import logging
from datetime import datetime, timedelta, timezone
from types import SimpleNamespace

import pytest
from fastapi import Depends, FastAPI

from ccfatigue.auth import epfl_login
from ccfatigue.auth.admin_list import add_first_admin
from ccfatigue.auth.admin_session import DURATION, LoginRefusedError, require_admin
from ccfatigue.models.database import AdminSession, UserAccount
from ccfatigue.routers import auth
from ccfatigue.services.database import get_sync_session
from ccfatigue.utils.fastapi import answer_unexpected_error
from conftest import send_raw_request

ADMIN = "ada@example.org"


@pytest.fixture
def dev_login(monkeypatch):
    """Give a function that turns the development login on."""

    def turn_on(email):
        settings = SimpleNamespace(dev_login_email=email)
        monkeypatch.setattr(auth, "settings", settings)

    turn_on("")
    return turn_on


@pytest.fixture
def call(session, dev_login):
    """Give a function that sends a request with some headers."""
    app = FastAPI()
    app.include_router(auth.router)
    app.add_exception_handler(LoginRefusedError, auth.answer_login_refused)
    app.dependency_overrides[get_sync_session] = lambda: session
    app.post("/action", dependencies=[Depends(require_admin)])(lambda: "done")
    add_first_admin(session, ADMIN)

    def call(method, path, **headers):
        headers = {name.replace("_", "-"): text for name, text in headers.items()}
        return send_raw_request(app, method, path, headers)

    return call


def log_in(call, dev_login, email=ADMIN):
    """Log in, and return the cookie."""
    dev_login(email)
    status, headers, _ = call("GET", "/auth/login")
    assert (status, headers["location"]) == (303, "/admin")
    return headers["set-cookie"].split(";")[0]


@pytest.mark.parametrize("path", ["/auth/login", "/auth/callback"])
def test_everyone_is_refused_by_default(session, call, path):
    status, headers, _ = call("GET", path)
    assert (status, headers["location"]) == (303, "/admin?refused=unavailable")
    assert "set-cookie" not in headers
    assert session.query(AdminSession).count() == 0


def test_an_admin_logs_in_and_out(session, call, dev_login, caplog):
    cookie = log_in(call, dev_login, " Ada@Example.org ")
    assert "DEVELOPMENT LOGIN" in caplog.text
    status, _, content = call("GET", "/auth/me", cookie=cookie)
    assert (status, json.loads(content)) == (200, {"email": ADMIN, "name": None})

    status, headers, _ = call("POST", "/auth/logout", cookie=cookie)
    assert status == 204
    assert "Max-Age=0" in headers["set-cookie"]
    # The old cookie no longer works.
    assert call("GET", "/auth/me", cookie=cookie)[0] == 401
    assert session.query(AdminSession).count() == 0


def test_the_cookie_is_protected(session, call, dev_login):
    dev_login(ADMIN)
    cookie = call("GET", "/auth/login")[1]["set-cookie"]
    for option in ("HttpOnly", "Secure", "SameSite=lax", "Max-Age=28800", "Path=/"):
        assert option in cookie
    # The database does not contain the token.
    token = cookie.split(";")[0].split("=")[1]
    assert session.query(AdminSession).one().token_hash != token


def test_the_real_login_only_needs_the_email(call, monkeypatch):
    """The day EPFL confirms the login, only epfl_login.py changes."""
    monkeypatch.setattr(epfl_login, "read_email", lambda request: ADMIN)
    status, headers, _ = call("GET", "/auth/callback")
    assert (status, headers["location"]) == (303, "/admin")
    cookie = headers["set-cookie"].split(";")[0]
    assert call("GET", "/auth/me", cookie=cookie)[0] == 200


def test_a_person_who_is_not_an_admin_is_refused(call, dev_login):
    dev_login("other@example.org")
    status, headers, _ = call("GET", "/auth/login")
    assert (status, headers["location"]) == (303, "/admin?refused=not_admin")
    assert "set-cookie" not in headers


@pytest.mark.parametrize("cookie", ["", "ccfatigue_session=", "ccfatigue_session=x"])
def test_a_wrong_cookie_is_refused(call, cookie):
    assert call("GET", "/auth/me", cookie=cookie)[0] == 401


def test_a_session_ends_after_8_hours(session, call, dev_login):
    cookie = log_in(call, dev_login)
    row = session.query(AdminSession).one()
    now = datetime.now(timezone.utc)
    assert now + DURATION - timedelta(minutes=1) < row.expires_at <= now + DURATION
    row.expires_at = now
    session.commit()
    assert call("GET", "/auth/me", cookie=cookie)[0] == 401
    # The next login deletes the old session.
    log_in(call, dev_login)
    assert session.query(AdminSession).count() == 1


def test_a_removed_admin_loses_the_access(session, call, dev_login):
    cookie = log_in(call, dev_login)
    session.query(UserAccount).delete()
    session.commit()
    assert call("GET", "/auth/me", cookie=cookie)[0] == 401


def test_another_website_cannot_act_for_an_admin(call, dev_login):
    cookie = log_in(call, dev_login)
    assert call("POST", "/action")[0] == 401
    assert call("POST", "/action", cookie=cookie)[0] == 200
    for origin, status in [("same-origin", 200), ("same-site", 403)]:
        answer = call("POST", "/action", cookie=cookie, sec_fetch_site=origin)
        assert answer[0] == status


def test_the_first_admin(session):
    add_first_admin(session, "")
    assert session.query(UserAccount).count() == 0
    add_first_admin(session, " Ada@Example.org ")
    # The setting does nothing when there is already an admin.
    add_first_admin(session, "other@example.org")
    [admin] = session.query(UserAccount)
    assert (admin.email, admin.role) == (ADMIN, "admin")


def test_the_migrations_keep_the_logs(session):
    """They run when the backend starts, and used to turn all the logs off."""
    assert not logging.getLogger("ccfatigue.auth.admin_session").disabled


def test_a_crash_shows_a_neutral_message():
    answer = answer_unexpected_error(None, ValueError("secret path"))
    assert answer.status_code == 500
    assert b"secret" not in answer.body
