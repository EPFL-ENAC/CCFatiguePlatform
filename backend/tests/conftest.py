"""
Settings shared by all the backend tests.

Dummy values written to be able to run tests easily on any computer because the
backend needs a database password and email setting to start.

"""
import asyncio
import json
import os
from pathlib import Path
from types import SimpleNamespace
from uuid import uuid4

import pytest
from fastapi import FastAPI
from fastapi_pagination import add_pagination
from sqlalchemy import create_engine, text
from sqlalchemy.engine import make_url
from sqlalchemy.exc import OperationalError
from sqlalchemy.ext.asyncio import AsyncSession, create_async_engine
from sqlalchemy.orm import Session
from sqlalchemy.pool import NullPool

# The backend does not start without these values.
# They are dummy values.
DUMMY_SECRETS = {
    "POSTGRES_PASSWORD": "test-password",
    "MAIL_FROM": "sender@example.org",
    "MAIL_USERNAME": "sender@example.org",
    "MAIL_PASSWORD": "test-password",
}

# Give each fake value to the backend.
for name, value in DUMMY_SECRETS.items():
    # If a real value already exists, keep it.
    os.environ.setdefault(name, value)


def send_request(app, method, path, query="", body=b"", content_type=""):
    """Send a request to an app, and return the status and the content."""
    headers = {"content-type": content_type}
    status, _, content = send_raw_request(app, method, path, headers, query, body)
    return status, json.loads(content)


def send_raw_request(app, method, path, headers, query="", body=b""):
    """Send a request to an app, and return the status, the headers and the bytes."""
    messages = []
    scope = {
        "type": "http",
        "method": method,
        "path": path,
        "query_string": query.encode(),
        "headers": [(name.encode(), text.encode()) for name, text in headers.items()],
    }

    async def receive():
        return {"type": "http.request", "body": body}

    async def send(message):
        messages.append(message)

    asyncio.run(app(scope, receive, send))
    content = b"".join(message.get("body", b"") for message in messages)
    answer = {name.decode(): text.decode() for name, text in messages[0]["headers"]}
    return messages[0]["status"], answer, content


@pytest.fixture
def engine(monkeypatch):
    """Give an empty temporary database to a test."""
    # Imported here, because it needs the values above.
    from ccfatigue.services import database

    url = make_url(database.sync_url)
    # A random name: a real database is never touched.
    name = f"ccfatigue_test_{uuid4().hex}"
    server = create_engine(url.set(database="postgres"), isolation_level="AUTOCOMMIT")
    try:
        with server.connect() as connection:
            connection.execute(text(f"CREATE DATABASE {name}"))
    except OperationalError as error:
        pytest.skip(f"PostgreSQL is not available: {error.orig}")

    test_url = url.set(database=name)
    # The migrations read their address here.
    monkeypatch.setattr(
        database, "sync_url", test_url.render_as_string(hide_password=False)
    )
    engine = create_engine(test_url)
    yield engine

    engine.dispose()
    with server.connect() as connection:
        connection.execute(text(f"DROP DATABASE {name}"))
    server.dispose()


@pytest.fixture
def storage(tmp_path, monkeypatch):
    """Read the real Data folder, and write in a temporary storage folder."""
    from ccfatigue import import_datasets
    from ccfatigue.services import file_storage

    folder = tmp_path / "storage"
    data = Path(__file__).resolve().parents[2] / "Data"
    settings = SimpleNamespace(data_path=str(data), storage_path=str(folder))
    monkeypatch.setattr(import_datasets, "settings", settings)
    monkeypatch.setattr(file_storage, "settings", settings)
    return folder


@pytest.fixture
def session(engine, storage):
    """Open a temporary database that has its tables."""
    from init_db import upgrade_database

    upgrade_database()
    with Session(engine) as session:
        yield session


@pytest.fixture
def async_engine(engine):
    """Open the temporary database like the routes do."""
    from init_db import upgrade_database

    upgrade_database()
    url = engine.url.set(drivername="postgresql+asyncpg")
    # NullPool: each request opens its own connection.
    return create_async_engine(url, poolclass=NullPool)


@pytest.fixture
def get(async_engine):
    """Give a function that calls a route, and returns its status and content."""
    from ccfatigue.routers import experiments, tests
    from ccfatigue.services.database import get_session

    app = FastAPI()
    app.include_router(experiments.router)
    app.include_router(tests.router)
    add_pagination(app)

    async def session():
        async with AsyncSession(async_engine) as session:
            yield session

    app.dependency_overrides[get_session] = session

    return lambda path, query="": send_request(app, "GET", path, query)


@pytest.fixture
def sent(monkeypatch):
    """Remember the emails instead of sending them."""
    from ccfatigue.services import emails

    sent = []

    def send(recipients, subject, text):
        sent.append((recipients, text))
        return True

    monkeypatch.setattr(emails, "_send", send)
    return sent


@pytest.fixture
def app(session, async_engine):
    """Give the routes of the admins and of the upload."""
    from ccfatigue.routers import (
        admin_experiments,
        admin_submissions,
        admin_users,
        upload,
    )
    from ccfatigue.services.database import get_session, get_sync_session

    app = FastAPI()
    for module in (admin_submissions, admin_experiments, admin_users, upload):
        app.include_router(module.router)

    async def open_async_session():
        async with AsyncSession(async_engine) as async_session:
            yield async_session

    app.dependency_overrides[get_sync_session] = lambda: session
    app.dependency_overrides[get_session] = open_async_session
    return app


@pytest.fixture
def call(app, session):
    """Give a function that sends the requests of an admin."""
    from ccfatigue.auth.admin_session import require_admin
    from ccfatigue.models.database import UserAccount

    admin = UserAccount(email="admin@example.org", role="admin")
    session.add(admin)
    session.commit()
    app.dependency_overrides[require_admin] = lambda: admin

    def call(method, path, body=None):
        content = b"" if body is None else json.dumps(body).encode()
        headers = {"content-type": "application/json"}
        status, _, answer = send_raw_request(app, method, path, headers, "", content)
        return status, json.loads(answer) if answer else None

    return call
