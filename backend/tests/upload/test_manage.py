"""Tests of the published data and of the list of admins, in a temporary database."""
import pytest
from test_submission import make_draft

from ccfatigue.experiment import processing
from ccfatigue.models.database import (
    AdminSession,
    Base,
    Submission,
    TestResult,
    UserAccount,
)
from ccfatigue.upload.drafts import draft_service

EXPERIMENTS = "/admin/experiments"
USERS = "/admin/users"


@pytest.fixture
def publish(session, call, sent):
    """Give a function that publishes a dataset, and returns its address."""

    def publish():
        receipt = draft_service.submit_draft(session, make_draft())
        path = f"/admin/submissions/{receipt.submission_id}"
        assert call("POST", f"{path}/approve")[0] == 204
        return f"{EXPERIMENTS}/{call('GET', path)[1]['experiment']['id']}"

    return publish


def crash(*_args):
    raise ZeroDivisionError


def test_hide_and_show_again(call, get, publish):
    path = publish()
    [experiment] = call("GET", EXPERIMENTS)[1]
    assert experiment["researcher"] == "Ada Lovelace"
    assert (experiment["is_hidden"], bool(experiment["calculated_at"])) == (False, True)

    assert call("POST", f"{path}/show")[0] == 409
    assert call("POST", f"{path}/hide")[0] == 204
    assert get("/experiments")[1]["total"] == 0
    assert call("GET", EXPERIMENTS)[1][0]["is_hidden"] is True

    assert call("POST", f"{path}/show")[0] == 204
    assert get("/experiments")[1]["total"] == 1


def test_delete_removes_everything(session, storage, call, publish):
    path, other = publish(), publish()
    assert call("DELETE", path)[0] == 204
    assert [f"{EXPERIMENTS}/{row['id']}" for row in call("GET", EXPERIMENTS)[1]] == [
        other
    ]
    assert call("DELETE", path)[0] == 404
    assert call("DELETE", other)[0] == 204
    for table in Base.metadata.sorted_tables:
        expected = 1 if table.name == "user_account" else 0
        assert session.query(table).count() == expected, table.name
    assert not any((storage / "submissions").iterdir())
    assert not any((storage / "tests").iterdir())


def test_recalculate(session, call, publish):
    path = publish()
    row = session.query(TestResult).first()
    expected, row.stress_at_failure = row.stress_at_failure, -1
    session.commit()
    assert call("POST", f"{path}/recalculate")[0] == 204
    assert row.stress_at_failure == expected


def test_a_failed_calculation_keeps_the_old_results(
    session, call, publish, monkeypatch
):
    path = publish()
    monkeypatch.setitem(processing.CALCULATIONS, "FA", crash)
    status, answer = call("POST", f"{path}/recalculate")
    assert status == 409
    assert "nothing has changed" in answer["detail"]
    assert session.query(TestResult).count() == 2
    assert session.query(Submission).one().status == "approved"


def test_recalculate_all_continues_after_an_error(session, call, publish, monkeypatch):
    first, second = (int(publish().split("/")[-1]) for _ in range(2))
    session.query(TestResult).update({"stress_at_failure": -1})
    session.commit()
    calculate = processing.CALCULATIONS["FA"]

    def crash_once(experiment, *args):
        return (crash if experiment.id == second else calculate)(experiment, *args)

    monkeypatch.setitem(processing.CALCULATIONS, "FA", crash_once)
    status, answer = call("POST", f"{EXPERIMENTS}/recalculate")
    assert (status, answer) == (200, {"failed_ids": [second]})
    values = {
        row.stress_at_failure for row in session.query(TestResult).order_by("test_id")
    }
    assert values == {50, -1}


def test_a_submission_without_results_gets_another_chance(
    session, call, sent, monkeypatch
):
    with monkeypatch.context() as patch:
        patch.setitem(processing.CALCULATIONS, "FA", crash)
        draft_service.submit_draft(session, make_draft())
    submission = session.query(Submission).one()
    path = f"{EXPERIMENTS}/{submission.experiment_id}"
    # It is not in the published data, so the other actions are refused.
    assert call("GET", EXPERIMENTS)[1] == []
    assert call("DELETE", path)[0] == 409
    assert call("POST", f"{path}/show")[0] == 409

    assert call("POST", f"{path}/recalculate")[0] == 204
    assert submission.status == "waiting for approval"
    assert call("POST", f"{path}/recalculate")[0] == 409


def test_add_and_remove_an_admin(session, call, publish):
    publish()
    new = {"email": " Grace@Example.org ", "name": "Grace Hopper"}
    assert call("POST", USERS, new)[0] == 204
    assert call("POST", USERS, new)[0] == 409
    assert call("POST", USERS, {"email": "grace"})[0] == 422
    first, second = call("GET", USERS)[1]
    assert (second["email"], second["name"]) == ("grace@example.org", "Grace Hopper")

    # The first one is logged in and took a decision, which stays.
    session.add(
        AdminSession(token_hash="x", user_id=first["id"], expires_at="2100-1-1")
    )
    session.commit()
    assert call("DELETE", f"{USERS}/{first['id']}")[0] == 204
    assert session.query(AdminSession).count() == 0
    session.expire_all()
    submission = session.query(Submission).one()
    assert (submission.status, submission.reviewed_by) == ("approved", None)

    assert call("DELETE", f"{USERS}/{first['id']}")[0] == 404
    status, answer = call("DELETE", f"{USERS}/{second['id']}")
    assert (status, answer["detail"]) == (409, "The last admin cannot be removed.")
    assert session.query(UserAccount).count() == 1
