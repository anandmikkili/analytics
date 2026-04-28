import datetime as dt
from pathlib import Path

import pytest

from app.template_loader import TemplateLoader


@pytest.fixture()
def templates_dir(tmp_path: Path) -> Path:
    (tmp_path / "alpha.txt").write_text(
        "Subject: Hello {{ name }}\n\nHi {{ name }}, today is {{ weekday }}.\n",
        encoding="utf-8",
    )
    (tmp_path / "beta.txt").write_text(
        "Subject: Beta\n\nBeta body for {{ name }}.\n",
        encoding="utf-8",
    )
    return tmp_path


def test_list_templates_sorted(templates_dir: Path) -> None:
    loader = TemplateLoader(templates_dir, default_subject="default")
    assert loader.list_templates() == ["alpha.txt", "beta.txt"]


def test_pick_template_rotates_by_day(templates_dir: Path) -> None:
    loader = TemplateLoader(templates_dir, default_subject="default")
    day_a = dt.date(2024, 1, 1)
    day_b = dt.date(2024, 1, 2)
    pick_a = loader.pick_template("rotate", today=day_a)
    pick_b = loader.pick_template("rotate", today=day_b)
    assert pick_a != pick_b
    assert {pick_a, pick_b} == {"alpha.txt", "beta.txt"}


def test_render_extracts_subject(templates_dir: Path) -> None:
    loader = TemplateLoader(templates_dir, default_subject="default")
    rendered = loader.render(
        "alpha.txt", {"name": "Jane", "weekday": "Monday", "date": "2024-01-01"}
    )
    assert rendered.subject == "Hello Jane"
    assert "Hi Jane, today is Monday." in rendered.body
    assert not rendered.body.startswith("Subject:")


def test_render_uses_default_subject_when_missing(tmp_path: Path) -> None:
    (tmp_path / "plain.txt").write_text("Hello {{ name }}", encoding="utf-8")
    loader = TemplateLoader(tmp_path, default_subject="Fallback")
    rendered = loader.render("plain.txt", {"name": "Sam"})
    assert rendered.subject == "Fallback"
    assert rendered.body == "Hello Sam"


def test_missing_directory_raises(tmp_path: Path) -> None:
    with pytest.raises(FileNotFoundError):
        TemplateLoader(tmp_path / "nope", default_subject="x")


def test_no_templates_raises(tmp_path: Path) -> None:
    loader = TemplateLoader(tmp_path, default_subject="x")
    with pytest.raises(FileNotFoundError):
        loader.list_templates()
