"""SMTP email sender."""

from __future__ import annotations

import logging
import smtplib
from email.message import EmailMessage

from .config import EmailConfig

logger = logging.getLogger(__name__)


class EmailSender:
    def __init__(self, config: EmailConfig, dry_run: bool = False) -> None:
        self._config = config
        self._dry_run = dry_run

    def send(self, to_address: str, subject: str, body: str) -> None:
        message = EmailMessage()
        message["From"] = self._config.from_address
        message["To"] = to_address
        message["Subject"] = subject
        message.set_content(body)

        if self._dry_run:
            logger.info(
                "[DRY RUN] Would send email to %s with subject %r", to_address, subject
            )
            return

        with smtplib.SMTP(self._config.host, self._config.port) as smtp:
            smtp.ehlo()
            if self._config.use_tls:
                smtp.starttls()
                smtp.ehlo()
            smtp.login(self._config.username, self._config.password)
            smtp.send_message(message)
        logger.info("Sent email to %s", to_address)
