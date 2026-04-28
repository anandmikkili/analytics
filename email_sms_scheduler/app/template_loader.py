"""Load message templates from a folder and render them with Jinja2."""

from __future__ import annotations

import datetime as dt
import random
from dataclasses import dataclass
from pathlib import Path
from typing import Mapping

from jinja2 import Environment, FileSystemLoader, StrictUndefined, select_autoescape

TEMPLATE_SUFFIXES = (".txt", ".j2", ".jinja", ".jinja2")


@dataclass(frozen=True)
class RenderedMessage:
    template_name: str
    subject: str
    body: str


class TemplateLoader:
    """Load and render message templates from a directory."""

    def __init__(self, templates_dir: Path, default_subject: str) -> None:
        if not templates_dir.is_dir():
            raise FileNotFoundError(
                f"Templates directory does not exist: {templates_dir}"
            )
        self._templates_dir = templates_dir
        self._default_subject = default_subject
        self._env = Environment(
            loader=FileSystemLoader(str(templates_dir)),
            autoescape=select_autoescape(disabled_extensions=("txt",)),
            undefined=StrictUndefined,
            trim_blocks=True,
            lstrip_blocks=True,
        )

    def list_templates(self) -> list[str]:
        names = sorted(
            p.name
            for p in self._templates_dir.iterdir()
            if p.is_file() and p.suffix.lower() in TEMPLATE_SUFFIXES
        )
        if not names:
            raise FileNotFoundError(
                f"No templates found in {self._templates_dir}"
            )
        return names

    def pick_template(
        self,
        strategy: str = "rotate",
        today: dt.date | None = None,
    ) -> str:
        templates = self.list_templates()
        if strategy == "random":
            return random.choice(templates)
        if strategy == "first":
            return templates[0]
        # default: rotate by day-of-year so each day picks the next one
        today = today or dt.date.today()
        index = today.toordinal() % len(templates)
        return templates[index]

    def render(
        self,
        template_name: str,
        context: Mapping[str, object] | None = None,
    ) -> RenderedMessage:
        template = self._env.get_template(template_name)
        rendered = template.render(**(context or {}))
        subject, body = self._split_subject(rendered)
        return RenderedMessage(
            template_name=template_name,
            subject=subject,
            body=body,
        )

    def _split_subject(self, rendered: str) -> tuple[str, str]:
        """Pull a leading "Subject: ..." line out of the rendered template."""
        first_newline = rendered.find("\n")
        if first_newline == -1:
            return self._default_subject, rendered.strip()
        first_line = rendered[:first_newline].strip()
        if first_line.lower().startswith("subject:"):
            subject = first_line.split(":", 1)[1].strip()
            body = rendered[first_newline + 1 :].lstrip("\n")
            return subject or self._default_subject, body
        return self._default_subject, rendered
