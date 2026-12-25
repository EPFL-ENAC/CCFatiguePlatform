"""Tests of the review of a submission, in a temporary database and folder."""
import json

import pytest
from fastapi import FastAPI
from sqlalchemy.ext.asyncio import AsyncSession

from ccfatigue.auth.admin_session import require_admin
from ccfatigue.intake.drafts import draft_service
from ccfatigue.models.database import DataFile, Experiment, Submission, UserAccount
from ccfatigue.routers import admin_submissions, intake
from ccfatigue.services import emails
from ccfatigue.services.database import get_session, get_sync_session
from conftest import send_raw_request
from test_submission import FILE, make_draft

LIST = "/admin/submissions"


@pytest.fixture
def sent(monkeypatch):
    """Remember the emails instead of sending them."""
    sent = []

    def send(recipients, subject, text):
        sent.append((recipients, text))
        return True

    monkeypatch.setattr(emails, "_send", send)
    return sent


@pytest.fixture
def app(session, async_engine):
    """Give the routes of the admins and of the upload."""
    app = FastAPI()
    app.include_router(admin_submissions.router)
    app.include_router(intake.router)

    async def open_async_session():
        async with AsyncSession(async_engine) as async_session:
            yield async_session

    app.dependency_overrides[get_sync_session] = lambda: session
    app.dependency_overrides[get_session] = open_async_session
    return app


@pytest.fixture
def call(app, session):
    """Give a function that sends the requests of an admin."""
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


@pytest.fixture
def path(session, call, sent):
    """Submit an upload, and return the address of its review."""
    receipt = draft_service.submit_draft(session, make_draft())
    return f"{LIST}/{receipt.submission_id}"


def test_a_visitor_is_refused_everywhere(app):
    routes = admin_submissions.router.routes
    assert len(routes) == 6
    for route in routes:
        path = route.path.format(submission_id=1, test_id=1, file_id=1)
        [method] = route.methods
        assert send_raw_request(app, method, path, {})[0] == 401, path


def test_the_admins_are_informed(call, sent):
    status, receipt = call("POST", f"/intake/drafts/{make_draft()}/submit")
    assert status == 200
    [(recipients, text)] = sent
    assert recipients == ["admin@example.org"]
    assert f"/admin/submissions/{receipt['submission_id']}" in text


def test_those_that_wait_are_first(session, call):
    for status in ("waiting for approval", "approved", "waiting for approval"):
        experiment = Experiment(researcher="Ada", experiment_type="QS")
        session.add(experiment)
        session.flush()
        session.add(Submission(status=status, experiment_id=experiment.id))
        session.commit()
    status, submissions = call("GET", LIST)
    assert status == 200
    assert [submission["id"] for submission in submissions] == [3, 1, 2]
    assert submissions[0]["researcher"] == "Ada"


def test_the_admin_sees_everything(call, path):
    status, submission = call("GET", path)
    assert status == 200
    assert submission["status"] == "waiting for approval"
    assert submission["uploader_email"] == "ada@example.org"
    assert submission["experiment"]["researcher"] == "Ada Lovelace"
    assert [test["specimen_name"] for test in submission["tests"]] == ["S1", "S2"]
    assert submission["check_report"]["error_count"] == 0
    assert submission["corrections"][0]["cells"][0]["old_value"] == "x"
    files = [
        (file["original_name"], file["sequential_number"])
        for file in submission["files"]
    ]
    assert files == [("S1.csv", 1), ("S2.csv", 2)]


def test_the_preview_is_what_the_visitors_will_see(call, get, path):
    submission = call("GET", path)[1]
    experiment_id = submission["experiment"]["id"]
    test_id = submission["tests"][0]["id"]
    public = f"/experiments/{experiment_id}/fatigue/{test_id}"
    status, preview = call("GET", f"{path}/tests/{test_id}")
    assert status == 200
    assert preview["stress_at_failure"] == 50
    assert get(public)[0] == 404

    assert call("POST", f"{path}/approve") == (204, None)
    assert get(public) == (200, preview)
    assert get("/experiments")[1]["total"] == 1


def test_the_original_files(session, app, call, path):
    file = call("GET", path)[1]["files"][1]
    address = f"{path}/files/{file['id']}"
    status, headers, content = send_raw_request(app, "GET", address, {})
    assert (status, content) == (200, FILE.encode())
    assert headers["content-disposition"] == 'attachment; filename="S2.csv"'
    assert headers["content-type"] == "application/octet-stream"
    # Not a file of the uploader, or a file of another submission.
    other = session.query(DataFile).filter_by(kind="curves").first()
    assert call("GET", f"{path}/files/{other.id}")[0] == 404
    assert call("GET", f"{LIST}/99/files/{file['id']}")[0] == 404


def test_reject(session, call, get, path, sent):
    for reason in ("", "  "):
        assert call("POST", f"{path}/reject", {"reason": reason})[0] == 422
    status, receipt = call("POST", f"{path}/reject", {"reason": " Wrong unit. "})
    assert (status, receipt) == (200, {"is_email_sent": True})
    [(recipients, text)] = sent
    assert recipients == ["ada@example.org"]
    assert "Wrong unit." in text

    submission = call("GET", path)[1]
    assert submission["status"] == "rejected"
    assert submission["rejection_reason"] == "Wrong unit."
    assert submission["reviewed_by"] == "admin@example.org"
    assert submission["reviewed_at"]
    assert get("/experiments")[1]["total"] == 0


@pytest.mark.parametrize("first", ["approve", "reject"])
def test_a_decision_is_taken_only_once(call, path, sent, first):
    assert call("POST", f"{path}/{first}", {"reason": "No"})[0] < 300
    sent.clear()
    assert call("POST", f"{path}/approve")[0] == 409
    assert call("POST", f"{path}/reject", {"reason": "No"})[0] == 409
    assert sent == []


def test_a_dataset_without_results_can_only_be_rejected(session, call, path):
    session.query(Submission).one().status = "failed"
    session.commit()
    assert call("POST", f"{path}/approve")[0] == 409
    assert call("POST", f"{path}/reject", {"reason": "No"})[0] == 200


def test_an_unknown_submission(call):
    assert call("GET", f"{LIST}/99")[0] == 404
    assert call("GET", f"{LIST}/99/tests/1")[0] == 404
    assert call("POST", f"{LIST}/99/approve")[0] == 404
