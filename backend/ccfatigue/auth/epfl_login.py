"""
PLACEHOLDER: the login with an EPFL account (Microsoft Entra ID, OpenID Connect).

EPFL has not confirmed this login yet, so these two functions refuse everyone. To
connect the real login, change only this file.
"""
from fastapi import Request
from fastapi.responses import Response

from ccfatigue.auth.admin_session import LoginRefusedError


def send_to_epfl(request: Request) -> Response:
    """
    Send the browser to the login page of EPFL.

    The real version also puts a random "state" and "nonce" in a short cookie.
    """
    raise LoginRefusedError("unavailable")


def read_email(request: Request) -> str:
    """
    Return the email that EPFL confirms, when the browser comes back.

    The real version must verify the "state", and the signature, the audience, the date
    and the "nonce" of the token, before it trusts the email.
    """
    raise LoginRefusedError("unavailable")
