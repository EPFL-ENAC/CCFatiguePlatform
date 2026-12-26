"""
Tests of the routes of the upload.

The actions have their own tests: here we test the addresses and the answers.
"""
import json

import pytest
from conftest import send_request
from fastapi import FastAPI

from ccfatigue.routers import upload
from ccfatigue.services import limits
from ccfatigue.services.database import get_sync_session
from ccfatigue.upload.drafts import draft_service

FILE = b"Load [kN],exx [-]\n1,0.001\n2,x\n"


@pytest.fixture
def call(storage):
    """Give a function that sends a request, and returns its status and content."""
    app = FastAPI()
    app.include_router(upload.router)
    # The submissions have their own tests, with a database.
    app.dependency_overrides[get_sync_session] = lambda: None
    app.add_exception_handler(draft_service.DraftError, upload.answer_draft_error)

    def call(method, path, body=None, query=""):
        content = b"" if body is None else json.dumps(body).encode()
        path = f"/upload{path}"
        return send_request(app, method, path, query, content, "application/json")

    call.app = app
    return call


@pytest.fixture
def draft(call):
    """Return the address of a new upload."""
    status, draft = call("POST", "/drafts")
    assert status == 200
    return f"/drafts/{draft['draft_id']}"


@pytest.fixture
def specimen(call, draft):
    """Return the address of a specimen that has a file."""
    _, content = call("POST", f"{draft}/specimens")
    specimen = f"{draft}/specimens/{content['specimens'][0]['specimen_id']}"
    status, _ = send_file(call, specimen, FILE)
    assert status == 200
    return specimen


def send_file(call, specimen, content):
    """Send a file as a browser does."""
    body = (
        b"--limit\r\n"
        b'Content-Disposition: form-data; name="file"; filename="data.csv"\r\n\r\n'
        + content
        + b"\r\n--limit--\r\n"
    )
    content_type = "multipart/form-data; boundary=limit"
    path = f"/upload{specimen}/file"
    return send_request(call.app, "PUT", path, body=body, content_type=content_type)


def test_vocabulary(call):
    status, vocabulary = call("GET", "/vocabulary")
    assert status == 200
    assert ".xlsx" in vocabulary["file_extensions"]
    assert "specimen_fields" in vocabulary


def test_forms(call, draft, specimen):
    status, feedback = call(
        "PUT", f"{draft}/experiment", {"laboratory": {"value": "CCLab"}}
    )
    assert status == 200
    assert "laboratory" in feedback["form_state"]["visible_experiment_fields"]
    answers = {"width": {"value": 2.5, "unit": "cm"}, "thickness": {"value": "x"}}
    status, feedback = call("PUT", specimen, answers)
    assert status == 200
    assert "NUMBER_INVALID" in [finding["code"] for finding in feedback["findings"]]

    _, content = call("GET", draft)
    assert content["experiment_values"]["laboratory"]["value"] == "CCLab"
    # The number stays a number.
    assert content["specimens"][0]["field_values"]["width"] == answers["width"]


def test_specimens(call, draft, specimen):
    _, content = call("POST", f"{draft}/specimens")
    first, second = (item["specimen_id"] for item in content["specimens"])
    status, content = call("PUT", f"{specimen}/position", query="position=1")
    assert status == 200
    assert [item["specimen_id"] for item in content["specimens"]] == [second, first]
    status, content = call("DELETE", specimen)
    assert status == 200
    assert [item["specimen_id"] for item in content["specimens"]] == [second]


def test_corrections(call, specimen):
    cell = {"row_number": 3, "column_index": 1, "new_value": "0.002"}
    status, _ = call("PATCH", f"{specimen}/cells", [cell])
    assert status == 200
    status, rows = call("GET", f"{specimen}/rows", query="first_row=3&last_row=9")
    assert status == 200
    assert rows["rows"] == [{"row_number": 3, "cells": ["2", "0.002"]}]

    status, content = call("PUT", f"{specimen}/columns/0", {"unit": "N"})
    assert status == 200
    assert content["specimens"][0]["column_overrides"]["0"]["unit"] == "N"


def test_checks(call, draft, specimen):
    status, feedback = call("GET", f"{specimen}/check")
    assert status == 200
    assert feedback["summary"]["row_count"] == 2
    status, comparison = call("GET", f"{draft}/specimens/comparison")
    assert (status, comparison) == (200, {"findings": []})
    status, report = call("GET", f"{draft}/check")
    assert status == 200
    assert report["can_submit"] is False
    status, answer = call("POST", f"{draft}/submit")
    assert status == 409
    assert "still has errors" in answer["detail"]


def test_too_many_uploads(call, monkeypatch):
    monkeypatch.setattr(limits, "settings", {"max_drafts_per_hour": 1})
    monkeypatch.setattr(limits.DRAFTS, "times", {})
    assert call("POST", "/drafts")[0] == 200
    status, answer = call("POST", "/drafts")
    assert status == 429
    assert "too many uploads" in answer["detail"]


def test_errors(call, draft, specimen, monkeypatch):
    assert call("GET", "/drafts/unknown") == (
        404,
        {"detail": "This upload does not exist any more."},
    )
    assert call("PUT", specimen, {"color": {"value": "red"}}) == (
        422,
        {"detail": "Unknown fields: color."},
    )
    monkeypatch.setattr(draft_service, "MAX_FILE_SIZE", 10)
    status, content = send_file(call, specimen, FILE)
    assert status == 413
    assert "larger than" in content["detail"]
