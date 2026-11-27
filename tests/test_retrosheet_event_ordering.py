"""Retrosheet columns are text: ordering by EVENT_ID must cast it, or "100" sorts before "11"."""

import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
# Upper case is the raw text column; a lower-case `event_id` alias is one already cast to integer.
TEXT_ORDER = re.compile(r"(?i:ORDER\s+BY)\s+(?:\w+\.)?EVENT_ID\b")


def test_event_id_is_never_ordered_as_text():
    offenders = [
        f"{path.relative_to(ROOT)}:{number}"
        for folder in ("models", "workbooks", "pkg/mlbr/R", "R", "sql", "site/analyses")
        for path in sorted((ROOT / folder).rglob("*"))
        if path.suffix in {".R", ".sql", ".qmd"}
        for number, line in enumerate(path.read_text().splitlines(), start=1)
        if TEXT_ORDER.search(line)
    ]
    assert offenders == []
