"""
Tests of the database structure.

Run the migrations on a temporary PostgreSQL database, deleted at the end.
Without a PostgreSQL server, these tests are skipped.

"""
from pathlib import Path
from uuid import uuid4

import pytest
from alembic.autogenerate import compare_metadata
from alembic.command import downgrade, upgrade
from alembic.config import Config
from alembic.migration import MigrationContext
from sqlalchemy import create_engine, inspect, text
from sqlalchemy.engine import make_url
from sqlalchemy.exc import OperationalError

from ccfatigue.models.database import Base
from ccfatigue.services import database

BACKEND = Path(__file__).resolve().parents[1]

# The last migration before the new tables.
OLD_VERSION = "e0c0f0f3af64"

TABLES = {
    "submission",
    "experiment",
    "test",
    "measuring_point",
    "test_result",
    "data_file",
    "user_account",
}


@pytest.fixture
def engine(monkeypatch):
    """Give an empty temporary database to a test."""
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
def alembic_config():
    """Settings of the migrations, valid from any folder."""
    config = Config()
    config.set_main_option("script_location", str(BACKEND / "alembic"))
    return config


def test_migrations_create_the_tables_of_the_models(engine, alembic_config):
    """The migrations and the models must describe the same database."""
    upgrade(alembic_config, "head")

    tables = set(inspect(engine).get_table_names())
    # Alembic adds its own table.
    assert tables == TABLES | {"alembic_version"}
    with engine.connect() as connection:
        context = MigrationContext.configure(connection)
        assert compare_metadata(context, Base.metadata) == []


def test_choices_of_the_models_are_accepted(engine, alembic_config):
    """The database must accept every choice written in the models."""
    upgrade(alembic_config, "head")

    choices = {enum["name"]: enum["labels"] for enum in inspect(engine).get_enums()}
    for table in Base.metadata.sorted_tables:
        for column in table.columns:
            if hasattr(column.type, "enums"):
                missing = set(column.type.enums) - set(choices[column.type.name])
                assert not missing, f"{table.name}.{column.name}"


def test_migration_keeps_the_existing_data(engine, alembic_config):
    """The rows written before the migration are still there after it."""
    upgrade(alembic_config, OLD_VERSION)
    with engine.begin() as connection:
        connection.execute(text("INSERT INTO experiment (researcher) VALUES ('A')"))
        connection.execute(text("INSERT INTO test (experiment_id) VALUES (1)"))
        connection.execute(
            text(
                "INSERT INTO test_measuring_point (test_id, x_coordinate)"
                " VALUES (1, 2.5)"
            )
        )

    upgrade(alembic_config, "head")
    with engine.begin() as connection:
        rows = connection.execute(
            text("SELECT id, test_id, x_coordinate FROM measuring_point")
        )
        assert [tuple(row) for row in rows] == [(1, 1, 2.5)]
        # The numbering continues after the existing rows.
        new_id = connection.execute(
            text("INSERT INTO measuring_point (test_id) VALUES (1) RETURNING id")
        )
        assert new_id.scalar() == 2

    # Going back keeps the rows too.
    downgrade(alembic_config, OLD_VERSION)
    with engine.connect() as connection:
        count = connection.execute(text("SELECT count(*) FROM test_measuring_point"))
        assert count.scalar() == 2
