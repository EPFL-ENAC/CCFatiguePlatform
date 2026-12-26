"""Tests of the review of a submission, in a temporary database and folder."""

import pytest
from conftest import send_raw_request
from test_submission import FILE, make_draft

from ccfatigue.models.database import DataFile, Experiment, Submission
from ccfatigue.routers import admin_experiments, admin_submissions, admin_users
from ccfatigue.upload.drafts import draft_service

LIST = "/admin/submissions"


@pytest.fixture
def path(session, call, sent):
    """Submit an upload, and return the address of its review."""
    receipt = draft_service.submit_draft(session, make_draft())
    return f"{LIST}/{receipt.submission_id}"


def test_a_visitor_is_refused_everywhere(app):
    routers = admin_submissions, admin_experiments, admin_users
    routes = [route for module in routers for route in module.router.routes]
    assert len(routes) == 15
    ids = ("submission_id", "test_id", "file_id", "experiment_id", "user_id")
    for route in routes:
        path = route.path.format(**dict.fromkeys(ids, 1))
        [method] = route.methods
        assert send_raw_request(app, method, path, {})[0] == 401, path


def test_the_admins_are_informed(call, sent):
    status, receipt = call("POST", f"/upload/drafts/{make_draft()}/submit")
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
