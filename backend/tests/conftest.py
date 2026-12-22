"""
Settings shared by all the backend tests.

Dummy values written to be able to run tests easily on any computer because the
backend needs a database password and email setting to start.

"""
import os

# The backend does not start without these values.
# They are dummy values.
DUMMY_SECRETS = {
    "POSTGRES_PASSWORD": "test-password",
    "MAIL_FROM": "sender@example.org",
    "MAIL_USERNAME": "sender@example.org",
    "MAIL_PASSWORD": "test-password",
    "RECIPIENT_EMAIL": "admin@example.org",
}

# Give each fake value to the backend.
for name, value in DUMMY_SECRETS.items():
    # If a real value already exists, keep it.
    os.environ.setdefault(name, value)
