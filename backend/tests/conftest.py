"""
Settings shared by all the backend tests.

Dummy values written to be able to run tests easily on any computer because the
backend needs a database password and email setting to start.

"""
import os
from pathlib import Path
from types import SimpleNamespace
from uuid import uuid4

import pytest
from sqlalchemy import create_engine, text
from sqlalchemy.engine import make_url
from sqlalchemy.exc import OperationalError
from sqlalchemy.orm import Session

# The backend does not start without these values.
# They are dummy values.
DUMMY_SECRETS = {
    "POSTGRES_PASSWORD": "test-password",
    "MAIL_FROM": "sender@example.org",
    "MAIL_USERNAME": "sender@example.org",
    "MAIL_PASSWORD": "test-password",
    "RECIPIENT_EMAIL": "admin@example.org",
}

# Give each fake value to the backend.
for name, value in DUMMY_SECRETS.items():
    # If a real value already exists, keep it.
    os.environ.setdefault(name, value)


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
