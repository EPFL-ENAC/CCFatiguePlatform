"""
Limit what one address can create in an hour, because the upload is open to everyone.

The counts are in the memory of the server: a restart empties them.
"""
import threading
import time
from contextlib import contextmanager
from ipaddress import IPv6Address, ip_address, ip_network
from typing import Iterator

from fastapi import Depends, HTTPException, Request
from sqlalchemy.orm import Session

from ccfatigue.auth.admin_session import find_admin
from ccfatigue.config import settings
from ccfatigue.services.database import get_sync_session

HOUR = 3600


class HourlyLimit:
    """Count one kind of action for each address."""

    def __init__(self, setting: str, name: str):
        self.setting = setting  # the maximum is in the settings
        self.name = name
        self.times: dict[str, list[float]] = {}
        self.lock = threading.Lock()

    @contextmanager
    def count(self, address: str | None) -> Iterator[None]:
        """
        Count the action in the "with" block, or refuse it.

        An action that fails is not counted. Without address, there is no limit.
        """
        if address is None:
            yield
            return
        now = time.time()
        with self.lock:
            self._forget_old_times(now)
            times = self.times.setdefault(address, [])
            if len(times) >= settings[self.setting]:
                minutes = int((times[0] + HOUR - now) / 60) + 1
                raise HTTPException(
                    429,
                    f"You created too many {self.name} in one hour. "
                    f"Try again in {minutes} min.",
                )
            times.append(now)
        try:
            yield
        except Exception:
            with self.lock:
                self.times[address].remove(now)
            raise

    def _forget_old_times(self, now: float) -> None:
        self.times = {
            address: recent
            for address, times in self.times.items()
            if (recent := [moment for moment in times if moment > now - HOUR])
        }


DRAFTS = HourlyLimit("max_drafts_per_hour", "uploads")
SUBMISSIONS = HourlyLimit("max_submissions_per_hour", "submissions")


def get_limited_address(
    request: Request, session: Session = Depends(get_sync_session)
) -> str | None:
    """Return the address of the visitor, or None for an admin: no limit."""
    if find_admin(request, session) is not None:
        return None
    if request.client is None:
        return "unknown"
    try:
        address = ip_address(request.client.host)
    except ValueError:
        return request.client.host
    # With IPv6, one person has a whole network of addresses.
    if isinstance(address, IPv6Address):
        return str(ip_network((address, 64), strict=False))
    return str(address)
