"""Configuration loaded from environment variables."""

from __future__ import annotations

import os
from dataclasses import dataclass
from pathlib import Path

from dotenv import load_dotenv

load_dotenv()

PROJECT_ROOT = Path(__file__).resolve().parent.parent


def _get_required(name: str) -> str:
    value = os.environ.get(name)
    if not value:
        raise RuntimeError(f"Missing required environment variable: {name}")
    return value


def _get_int(name: str, default: int) -> int:
    raw = os.environ.get(name)
    if raw is None or raw == "":
        return default
    return int(raw)


@dataclass(frozen=True)
class EmailConfig:
    host: str
    port: int
    username: str
    password: str
    from_address: str
    use_tls: bool

    @classmethod
    def from_env(cls) -> "EmailConfig":
        return cls(
            host=_get_required("SMTP_HOST"),
            port=_get_int("SMTP_PORT", 587),
            username=_get_required("SMTP_USERNAME"),
            password=_get_required("SMTP_PASSWORD"),
            from_address=_get_required("EMAIL_FROM"),
            use_tls=os.environ.get("SMTP_USE_TLS", "true").lower() == "true",
        )


@dataclass(frozen=True)
class SmsConfig:
    account_sid: str
    auth_token: str
    from_number: str

    @classmethod
    def from_env(cls) -> "SmsConfig":
        return cls(
            account_sid=_get_required("TWILIO_ACCOUNT_SID"),
            auth_token=_get_required("TWILIO_AUTH_TOKEN"),
            from_number=_get_required("TWILIO_FROM_NUMBER"),
        )


@dataclass(frozen=True)
class AppConfig:
    templates_dir: Path
    recipients_file: Path
    schedule_time: str
    template_strategy: str
    default_subject: str
    dry_run: bool

    @classmethod
    def from_env(cls) -> "AppConfig":
        templates_dir = Path(
            os.environ.get("TEMPLATES_DIR", PROJECT_ROOT / "templates")
        )
        recipients_file = Path(
            os.environ.get("RECIPIENTS_FILE", PROJECT_ROOT / "recipients.yaml")
        )
        return cls(
            templates_dir=templates_dir,
            recipients_file=recipients_file,
            schedule_time=os.environ.get("SCHEDULE_TIME", "09:00"),
            template_strategy=os.environ.get("TEMPLATE_STRATEGY", "rotate"),
            default_subject=os.environ.get(
                "DEFAULT_SUBJECT", "Your daily message"
            ),
            dry_run=os.environ.get("DRY_RUN", "false").lower() == "true",
        )
