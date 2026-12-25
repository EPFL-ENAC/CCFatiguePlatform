"""Tests of the emails. Nothing is really sent."""
import smtplib
from types import SimpleNamespace

import pytest

from ccfatigue.services import emails


@pytest.fixture
def server(monkeypatch):
    """Replace the mail server, and remember what it receives."""
    server = SimpleNamespace(messages=[], calls=[], error=None)

    class FakeSmtp:
        def __init__(self, host, port, timeout, context=None):
            server.calls.append("encrypted" if context else "plain")

        def __enter__(self):
            return self

        def __exit__(self, *_error):
            pass

        def starttls(self, context):
            server.calls.append("starttls")

        def login(self, _username, _password):
            server.calls.append("login")

        def send_message(self, message):
            if server.error:
                raise server.error
            server.messages.append(message)

    monkeypatch.setattr(smtplib, "SMTP", FakeSmtp)
    monkeypatch.setattr(smtplib, "SMTP_SSL", FakeSmtp)
    return server


def use_settings(monkeypatch, **changes):
    values = {
        "website_url": "https://site.example",
        "mail_from": "site@example.org",
        "mail_username": "user",
        "mail_password": "test-password",
        "mail_server": "mail.example",
        "mail_port": 587,
        "mail_tls": True,
        "mail_ssl": False,
        **changes,
    }
    monkeypatch.setattr(emails, "settings", SimpleNamespace(**values))


def test_the_admins_receive_the_link(server, monkeypatch):
    use_settings(monkeypatch)
    emails.announce_submission(["a@example.org", "b@example.org"], 7)
    [message] = server.messages
    assert message["To"] == "a@example.org, b@example.org"
    assert "https://site.example/admin/submissions/7" in message.get_content()


def test_without_admin_nothing_is_sent(server, monkeypatch, caplog):
    use_settings(monkeypatch)
    emails.announce_submission([], 7)
    assert server.calls == []
    assert "no admin" in caplog.text


def test_the_uploader_receives_the_reason(server, monkeypatch):
    use_settings(monkeypatch)
    assert emails.explain_rejection("ada@example.org", 7, "Wrong unité.\nSee row 3.")
    [message] = server.messages
    assert message["To"] == "ada@example.org"
    assert "Wrong unité.\nSee row 3." in message.get_content()


@pytest.mark.parametrize(
    "mail_tls, mail_ssl, calls",
    [
        # The connection is encrypted before the password is sent.
        (True, False, ["plain", "starttls", "login"]),
        (True, True, ["encrypted", "login"]),
        (False, False, ["plain", "login"]),
    ],
)
def test_the_connection(server, monkeypatch, mail_tls, mail_ssl, calls):
    use_settings(monkeypatch, mail_tls=mail_tls, mail_ssl=mail_ssl)
    assert emails.explain_rejection("ada@example.org", 7, "No")
    assert server.calls == calls


@pytest.mark.parametrize("error", [OSError("no network"), smtplib.SMTPException()])
def test_a_problem_does_not_stop_the_website(server, monkeypatch, caplog, error):
    use_settings(monkeypatch)
    server.error = error
    assert emails.explain_rejection("ada@example.org", 7, "No") is False
    assert "was not sent" in caplog.text


def test_a_strange_address_cannot_add_a_header(server, monkeypatch):
    use_settings(monkeypatch)
    address = "ada@example.org\nBcc: other@example.org"
    assert emails.explain_rejection(address, 7, "No") is False
    assert server.messages == []
