"""Tests of the limits for one address."""
from types import SimpleNamespace

import pytest
from fastapi import HTTPException

from ccfatigue.services import limits
from ccfatigue.services.limits import HourlyLimit, get_limited_address


@pytest.fixture
def clock(monkeypatch):
    """Control the time, with 2 actions in an hour at most."""
    clock = SimpleNamespace(now=1000.0)
    monkeypatch.setattr(limits, "time", SimpleNamespace(time=lambda: clock.now))
    monkeypatch.setattr(limits, "settings", {"maximum": 2})
    return clock


def use(limit, address="1.1.1.1", error=None):
    with limit.count(address):
        if error:
            raise error


def test_the_limit(clock):
    limit = HourlyLimit("maximum", "uploads")
    use(limit)
    clock.now += 600
    use(limit)
    with pytest.raises(HTTPException) as refusal:
        use(limit)
    assert refusal.value.status_code == 429
    assert "too many uploads" in refusal.value.detail
    assert "50 min" in refusal.value.detail or "51 min" in refusal.value.detail
    # The other addresses and the admins continue.
    use(limit, "2.2.2.2")
    for _ in range(3):
        use(limit, None)
    # One hour after the first one, one more is possible.
    clock.now += 3001
    use(limit)
    with pytest.raises(HTTPException):
        use(limit)


def test_a_failed_action_is_not_counted(clock):
    limit = HourlyLimit("maximum", "uploads")
    for _ in range(3):
        with pytest.raises(ValueError):
            use(limit, error=ValueError())
    use(limit)
    use(limit)


def test_a_failure_during_another_action(clock):
    limit = HourlyLimit("maximum", "uploads")
    with pytest.raises(ValueError):
        with limit.count("1.1.1.1"):
            use(limit)
            raise ValueError
    use(limit)


def test_the_old_addresses_are_forgotten(clock):
    limit = HourlyLimit("maximum", "uploads")
    use(limit)
    clock.now += 3601
    use(limit, "2.2.2.2")
    assert limit.times.keys() == {"2.2.2.2"}


@pytest.mark.parametrize(
    "host, expected",
    [
        ("1.2.3.4", "1.2.3.4"),
        ("2001:db8:1:2:3:4:5:6", "2001:db8:1:2::/64"),
        ("testclient", "testclient"),
    ],
)
def test_the_address(host, expected):
    request = SimpleNamespace(client=SimpleNamespace(host=host), cookies={})
    assert get_limited_address(request, session=None) == expected


def test_an_admin_has_no_limit(monkeypatch):
    monkeypatch.setattr(limits, "find_admin", lambda *_args: object())
    assert get_limited_address(SimpleNamespace(client=None)) is None
