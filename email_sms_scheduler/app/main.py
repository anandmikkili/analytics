"""Entry point: render a template and send daily email + SMS to all recipients."""

from __future__ import annotations

import argparse
import datetime as dt
import logging
import sys
import time

import schedule

from .config import AppConfig, EmailConfig, SmsConfig
from .email_sender import EmailSender
from .recipients import Recipient, load_recipients
from .sms_sender import SmsSender
from .template_loader import RenderedMessage, TemplateLoader

logger = logging.getLogger(__name__)


def _build_context(recipient: Recipient, today: dt.date) -> dict[str, object]:
    return {
        "name": recipient.name,
        "date": today.isoformat(),
        "weekday": today.strftime("%A"),
    }


def run_once(
    app_config: AppConfig,
    email_sender: EmailSender,
    sms_sender: SmsSender,
    template_loader: TemplateLoader,
) -> None:
    today = dt.date.today()
    template_name = template_loader.pick_template(
        strategy=app_config.template_strategy, today=today
    )
    logger.info("Using template %s", template_name)

    recipients = load_recipients(app_config.recipients_file)
    if not recipients:
        logger.warning("No recipients configured; nothing to send")
        return

    sent_email = sent_sms = errors = 0
    for recipient in recipients:
        message: RenderedMessage = template_loader.render(
            template_name, _build_context(recipient, today)
        )
        if recipient.email:
            try:
                email_sender.send(recipient.email, message.subject, message.body)
                sent_email += 1
            except Exception:
                errors += 1
                logger.exception("Failed to send email to %s", recipient.email)
        if recipient.phone:
            try:
                sms_sender.send(recipient.phone, message.body)
                sent_sms += 1
            except Exception:
                errors += 1
                logger.exception("Failed to send SMS to %s", recipient.phone)

    logger.info(
        "Run complete: emails=%d sms=%d errors=%d", sent_email, sent_sms, errors
    )


def _build_senders(
    app_config: AppConfig,
) -> tuple[EmailSender, SmsSender, TemplateLoader]:
    email_sender = EmailSender(EmailConfig.from_env(), dry_run=app_config.dry_run)
    sms_sender = SmsSender(SmsConfig.from_env(), dry_run=app_config.dry_run)
    template_loader = TemplateLoader(
        app_config.templates_dir, app_config.default_subject
    )
    return email_sender, sms_sender, template_loader


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description="Daily email + SMS sender")
    parser.add_argument(
        "--once",
        action="store_true",
        help="Run a single send cycle instead of starting the daily scheduler",
    )
    parser.add_argument(
        "--log-level",
        default="INFO",
        help="Logging level (DEBUG, INFO, WARNING, ERROR)",
    )
    args = parser.parse_args(argv)

    logging.basicConfig(
        level=args.log_level.upper(),
        format="%(asctime)s %(levelname)s %(name)s - %(message)s",
    )

    app_config = AppConfig.from_env()
    email_sender, sms_sender, template_loader = _build_senders(app_config)

    if args.once:
        run_once(app_config, email_sender, sms_sender, template_loader)
        return 0

    logger.info("Scheduling daily run at %s", app_config.schedule_time)
    schedule.every().day.at(app_config.schedule_time).do(
        run_once, app_config, email_sender, sms_sender, template_loader
    )

    while True:
        schedule.run_pending()
        time.sleep(30)


if __name__ == "__main__":
    sys.exit(main())
