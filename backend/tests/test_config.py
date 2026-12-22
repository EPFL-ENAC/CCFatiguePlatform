"""
Tests of the backend settings.

Check that the settings load and that each required one has a value.

"""
import pytest

from ccfatigue.config import settings

# The settings that must always have a value.
REQUIRED_SETTINGS = [
    "postgres_password",
    "mail_from",
    "mail_username",
    "mail_password",
    "recipient_email",
]


# Run the same test once for each setting.
@pytest.mark.parametrize("name", REQUIRED_SETTINGS)
def test_required_setting_has_a_value(name):
    """A required setting must not be empty."""
    assert settings[name]
