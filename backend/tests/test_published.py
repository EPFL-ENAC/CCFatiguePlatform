"""
Tests of what visitors can see.

One experiment is approved, and the other one is not. The public routes must
only show the first one.

"""
import asyncio
import json

import pytest
from fastapi import FastAPI
from fastapi_pagination import add_pagination
from sqlalchemy.ext.asyncio import AsyncSession, create_async_engine
from sqlalchemy.orm import Session
from sqlalchemy.pool import NullPool

from ccfatigue.models.database import Experiment, Submission, Test
from ccfatigue.routers import experiments, tests
from ccfatigue.services.database import get_session
from ccfatigue.services.published import require_published_test
from init_db import upgrade_database

# None: the experiment has no submission at all.
NOT_PUBLISHED = [
    "checking",
    "failed",
    "waiting for approval",
    "rejected",
    "hidden",
    None,
]


@pytest.fixture
def async_engine(engine):
    """Open the temporary database like the routes do."""
    upgrade_database()
    url = engine.url.set(drivername="postgresql+asyncpg")
    # NullPool: each request opens its own connection.
    return create_async_engine(url, poolclass=NullPool)


@pytest.fixture
def get(async_engine):
    """Give a function that calls a route, and returns its status and content."""
    app = FastAPI()
    app.include_router(experiments.router)
    app.include_router(tests.router)
    add_pagination(app)

    async def session():
        async with AsyncSession(async_engine) as session:
            yield session

    app.dependency_overrides[get_session] = session

    def call(path, query=""):
        messages = []
        scope = {
            "type": "http",
            "method": "GET",
            "path": path,
            "query_string": query.encode(),
            "headers": [],
        }

        async def receive():
            return {"type": "http.request", "body": b""}

        async def send(message):
            messages.append(message)

        asyncio.run(app(scope, receive, send))
        body = b"".join(message.get("body", b"") for message in messages)
        return messages[0]["status"], json.loads(body)

    return call


def add_experiment(engine, material, status):
    """Add an experiment with one test, and return their ids."""
    with Session(engine) as session:
        experiment = Experiment(
            researcher="Somebody",
            experiment_type="FA",
            material_tested=material,
            tests=[Test()],
        )
        session.add(experiment)
        session.flush()
        if status is not None:
            session.add(Submission(status=status, experiment_id=experiment.id))
        ids = experiment.id, experiment.tests[0].id
        session.commit()
    return ids


@pytest.mark.parametrize("status", NOT_PUBLISHED)
def test_only_approved_experiments_are_shown(engine, get, status):
    """The search, the filters and the tests ignore the other experiments."""
    shown, shown_test = add_experiment(engine, "Shown", "approved")
    secret, secret_test = add_experiment(engine, "Secret", status)

    # The search, without and with words or filters.
    queries = ["", "text_search=e", "query=experiment_type:FA", f"query=id:{secret}"]
    found = [
        [item["id"] for item in get("/experiments", query)[1]["items"]]
        for query in queries
    ]
    assert found == [[shown], [shown], [shown], []]

    # The choices of the filters.
    assert get("/experiments/material_tested/distinct") == (200, ["Shown"])

    # The list of tests.
    items = get("/tests", f"experiment_id={shown}")[1]["items"]
    assert [item["id"] for item in items] == [shown_test]
    assert get("/tests", f"experiment_id={secret}")[1]["items"] == []

    # The direct address of a test, also through the approved experiment.
    for kind in ("fatigue", "quasi-static"):
        for experiment in (secret, shown):
            path = f"/experiments/{experiment}/{kind}/{secret_test}"
            assert get(path) == (404, {"detail": "Test not found"})


def test_an_approved_test_is_accepted(engine, async_engine):
    """The check lets the visitors open a published test."""
    experiment_id, test_id = add_experiment(engine, "Shown", "approved")

    async def check():
        async with AsyncSession(async_engine) as session:
            await require_published_test(experiment_id, test_id, session)

    asyncio.run(check())
