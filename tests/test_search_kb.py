"""Tests for python/tools/search_kb.py (SQL builder, manifest fallback, and live Postgres kb)."""
from __future__ import annotations

import json
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[1]
SCRIPT = REPO_ROOT / "python" / "tools" / "search_kb.py"

sys.path.insert(0, str(REPO_ROOT / "python" / "tools"))
import search_kb  # noqa: E402


def test_build_sql_escapes_quotes_and_supports_all_modes() -> None:
    for mode in ("chunks", "docs", "formulas", "doc"):
        sql = search_kb.build_sql(
            mode, "pitcher's hook", limit=5, topic="baseball",
            min_quality=3, source_tier="peer_reviewed", min_year=2020,
        )
        assert "pitcher''s hook" in sql
        assert "LIMIT 5" in sql
        if mode in ("chunks", "docs"):
            assert "d.source_tier = 'peer_reviewed'" in sql
            assert "d.pub_year >= 2020" in sql

    default_sql = search_kb.build_sql("chunks", "aging curve")
    assert "internal_project_doc" in default_sql
    incl_sql = search_kb.build_sql("chunks", "aging curve", include_internal=True)
    assert "internal_project_doc" not in incl_sql


def test_manifest_fallback_search(tmp_path: Path) -> None:
    m_dir = tmp_path / "manifest"
    m_dir.mkdir(parents=True)
    rows = [
        {"doc_id": "aaa", "title": "Pitch Sequencing and Entropy in MLB", "source": "openalex", "kind": "papers", "url": "https://example.com/1"},
        {"doc_id": "bbb", "title": "Unrelated Football Paper", "source": "arxiv", "kind": "papers", "url": "https://example.com/2"},
    ]
    (m_dir / "documents.jsonl").write_text("\n".join(json.dumps(r) for r in rows) + "\n", encoding="utf-8")

    res = subprocess.run(
        [sys.executable, str(SCRIPT), "pitch sequencing", "--manifest-only", "--kb-root", str(tmp_path), "--json"],
        capture_output=True,
        text=True,
        check=False,
    )
    assert res.returncode == 0, res.stderr
    payload = json.loads(res.stdout)
    assert payload["backend"] == "manifest"
    assert len(payload["results"]) == 1
    assert payload["results"][0]["doc_id"] == "aaa"


def test_live_postgres_kb_chunks_and_formulas() -> None:
    if shutil.which("psql") is None:
        pytest.skip("psql unavailable")
    probe = subprocess.run(["psql", "-d", "kb", "-At", "-c", "SELECT 1"], capture_output=True, text=True)
    if probe.returncode != 0:
        pytest.skip("Postgres kb database unavailable")

    res = subprocess.run(
        [sys.executable, str(SCRIPT), "pitch sequencing", "--mode", "chunks", "--limit", "3", "--json"],
        capture_output=True,
        text=True,
        check=False,
    )
    assert res.returncode == 0, res.stderr
    payload = json.loads(res.stdout)
    assert payload["backend"] == "postgres"
    assert len(payload["results"]) >= 1
    assert "snippet" in payload["results"][0]

    res_f = subprocess.run(
        [sys.executable, str(SCRIPT), "kelly", "--mode", "formulas", "--limit", "2", "--json"],
        capture_output=True,
        text=True,
        check=False,
    )
    assert res_f.returncode == 0, res_f.stderr
    payload_f = json.loads(res_f.stdout)
    assert payload_f["backend"] == "postgres"
    assert len(payload_f["results"]) >= 1
    assert "latex" in payload_f["results"][0]
