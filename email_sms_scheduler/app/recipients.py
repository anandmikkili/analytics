"""Recipients loader."""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path

import yaml


@dataclass(frozen=True)
class Recipient:
    name: str
    email: str | None
    phone: str | None

    def __post_init__(self) -> None:
        if not self.email and not self.phone:
            raise ValueError(
                f"Recipient {self.name!r} must have at least an email or phone"
            )


def load_recipients(path: Path) -> list[Recipient]:
    if not path.is_file():
        raise FileNotFoundError(f"Recipients file not found: {path}")
    with path.open("r", encoding="utf-8") as f:
        data = yaml.safe_load(f) or []
    if not isinstance(data, list):
        raise ValueError(
            f"Recipients file {path} must contain a YAML list at the top level"
        )
    recipients: list[Recipient] = []
    for entry in data:
        if not isinstance(entry, dict):
            raise ValueError(f"Each recipient must be a mapping, got: {entry!r}")
        recipients.append(
            Recipient(
                name=str(entry.get("name", "")).strip() or "friend",
                email=(entry.get("email") or None),
                phone=(entry.get("phone") or None),
            )
        )
    return recipients
