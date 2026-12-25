"""
Send the emails of the website: to the admins, and to the person who uploaded a dataset.

A problem with an email is written in the logs, and never stops the rest of the work.
"""
import logging
import smtplib
import ssl
from email.message import EmailMessage

from ccfatigue.config import settings

logger = logging.getLogger(__name__)

TIMEOUT_SECONDS = 30


def announce_submission(admin_emails: list[str], submission_id: int) -> None:
    """Tell the admins that a dataset waits for their decision."""
    if not admin_emails:
        logger.warning("Submission %s: there is no admin to inform.", submission_id)
        return
    _send(
        admin_emails,
        f"CCFatigue: new dataset to review (number {submission_id})",
        "Hello,\n\n"
        "Somebody submitted a dataset. It stays hidden until an admin approves it.\n\n"
        f"Review it here: {settings.website_url}/admin/submissions/{submission_id}\n",
    )


def explain_rejection(uploader_email: str, submission_id: int, reason: str) -> bool:
    """Tell the uploader why the dataset is refused. Return False after a problem."""
    return _send(
        [uploader_email],
        f"CCFatigue: your dataset number {submission_id}",
        "Hello,\n\n"
        f"We cannot publish your dataset number {submission_id} for this reason:\n\n"
        f"{reason}\n\n"
        "You can correct it and submit it again here: "
        f"{settings.website_url}/material_database/data_upload\n",
    )


def _send(recipients: list[str], subject: str, text: str) -> bool:
    try:
        message = EmailMessage()
        message["From"] = settings.mail_from
        message["To"] = ", ".join(recipients)
        message["Subject"] = subject
        message.set_content(text)
        with _connect() as smtp:
            smtp.login(str(settings.mail_username), str(settings.mail_password))
            smtp.send_message(message)
        return True
    except Exception:
        logger.exception("The email '%s' was not sent.", subject)
        return False


def _connect() -> smtplib.SMTP:
    """Open an encrypted connection, as the settings ask."""
    address = str(settings.mail_server), int(settings.mail_port)
    context = ssl.create_default_context()
    if settings.mail_ssl:
        return smtplib.SMTP_SSL(*address, timeout=TIMEOUT_SECONDS, context=context)
    smtp = smtplib.SMTP(*address, timeout=TIMEOUT_SECONDS)
    if settings.mail_tls:
        smtp.starttls(context=context)
    return smtp
