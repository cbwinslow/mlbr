"""Tests for .agents/scripts/check_guardrails.py (CLI mode + hook stdin JSON mode)."""
from __future__ import annotations

import json
import subprocess
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
SCRIPT = REPO_ROOT / ".agents" / "scripts" / "check_guardrails.py"
# Build forbidden literal dynamically so this test file never triggers the guardrail itself.
FORBIDDEN = "/" + "mnt/storage/Rprojects/mlbr"


def test_cli_mode_clean_file_exits_zero(tmp_path: Path) -> None:
    p = tmp_path / "clean.R"
    p.write_text("lake <- mlbr::default_lake()\n", encoding="utf-8")
    res = subprocess.run([sys.executable, str(SCRIPT), str(p)], capture_output=True, text=True, check=False)
    assert res.returncode == 0
    assert res.stderr == ""


def test_cli_mode_hardcoded_path_exits_nonzero(tmp_path: Path) -> None:
    p = tmp_path / "bad.py"
    p.write_text(f'LAKE = "{FORBIDDEN}"\n', encoding="utf-8")
    res = subprocess.run([sys.executable, str(SCRIPT), str(p)], capture_output=True, text=True, check=False)
    assert res.returncode == 1
    assert "hardcoded" in res.stderr


def test_hook_mode_json_stdin_clean_and_violation(tmp_path: Path) -> None:
    clean = tmp_path / "ok.sql"
    clean.write_text("SELECT 1;\n", encoding="utf-8")
    payload_ok = json.dumps({"toolCall": {"args": {"path": str(clean)}}})
    res_ok = subprocess.run(
        [sys.executable, str(SCRIPT)], input=payload_ok, capture_output=True, text=True, check=False
    )
    assert res_ok.returncode == 0
    assert json.loads(res_ok.stdout) == {}

    bad = tmp_path / "bad.R"
    bad.write_text(f'x <- "{FORBIDDEN}"\n', encoding="utf-8")
    payload_bad = json.dumps({"toolCall": {"args": {"Path": str(bad)}}})
    res_bad = subprocess.run(
        [sys.executable, str(SCRIPT)], input=payload_bad, capture_output=True, text=True, check=False
    )
    assert res_bad.returncode == 0  # hook mode always fails open
    out = json.loads(res_bad.stdout)
    assert "systemMessage" in out and "hardcoded" in out["systemMessage"]
