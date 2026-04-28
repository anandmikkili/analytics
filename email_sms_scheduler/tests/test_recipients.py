from pathlib import Path

import pytest

from app.recipients import load_recipients


def test_load_recipients(tmp_path: Path) -> None:
    path = tmp_path / "recipients.yaml"
    path.write_text(
        """
- name: Jane
  email: jane@example.com
  phone: "+15551234567"
- name: John
  email: john@example.com
""".strip(),
        encoding="utf-8",
    )
    recipients = load_recipients(path)
    assert len(recipients) == 2
    assert recipients[0].name == "Jane"
    assert recipients[0].email == "jane@example.com"
    assert recipients[0].phone == "+15551234567"
    assert recipients[1].phone is None


def test_recipient_requires_email_or_phone(tmp_path: Path) -> None:
    path = tmp_path / "recipients.yaml"
    path.write_text("- name: Ghost\n", encoding="utf-8")
    with pytest.raises(ValueError):
        load_recipients(path)


def test_missing_file_raises(tmp_path: Path) -> None:
    with pytest.raises(FileNotFoundError):
        load_recipients(tmp_path / "missing.yaml")
