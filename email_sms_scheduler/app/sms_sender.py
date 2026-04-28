"""Twilio-backed SMS sender."""

from __future__ import annotations

import logging

from twilio.rest import Client

from .config import SmsConfig

logger = logging.getLogger(__name__)

# Twilio caps a single SMS body at 1600 characters.
SMS_MAX_LENGTH = 1600


class SmsSender:
    def __init__(self, config: SmsConfig, dry_run: bool = False) -> None:
        self._config = config
        self._dry_run = dry_run
        self._client: Client | None = None if dry_run else Client(
            config.account_sid, config.auth_token
        )

    def send(self, to_number: str, body: str) -> None:
        truncated = body if len(body) <= SMS_MAX_LENGTH else body[:SMS_MAX_LENGTH]

        if self._dry_run or self._client is None:
            logger.info("[DRY RUN] Would send SMS to %s", to_number)
            return

        message = self._client.messages.create(
            from_=self._config.from_number,
            to=to_number,
            body=truncated,
        )
        logger.info("Sent SMS to %s (sid=%s)", to_number, message.sid)
