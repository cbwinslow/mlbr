"""Checks for the generated data dictionary (python/tools/generate_data_dictionary.py).

Run `make data-dictionary` first. The tests skip when the data lake is not on this
machine (no data/raw), and fail when the lake exists but the dictionary is missing,
stale (a mounted view is absent) or incomplete.
"""
from __future__ import annotations

import csv
import json
import os
import shutil
import subprocess
from pathlib import Path

import pytest

ROOT = Path(os.environ.get("MLBR_LAKE_ROOT") or Path(__file__).resolve().parents[1])
DD_JSON = ROOT / "data/manifest/data_dictionary.json"
DD_CSV = ROOT / "data/manifest/data_dictionary_columns.csv"
UNDOC = "UNDOCUMENTED"

pytestmark = pytest.mark.skipif(not (ROOT / "data/raw").is_dir(), reason="data lake not present")


@pytest.fixture(scope="module")
def dd() -> dict:
    assert DD_JSON.exists(), "data_dictionary.json missing: run `make data-dictionary`"
    return json.loads(DD_JSON.read_text())


@pytest.fixture(scope="module")
def mounted_views() -> list[str]:
    if shutil.which("Rscript") is None:
        pytest.skip("Rscript not available")
    r = ("suppressMessages({con <- mlbr::lake_duckdb()});"
         "cat(DBI::dbGetQuery(con, \"SELECT view_name FROM duckdb_views() WHERE NOT internal "
         "AND starts_with(view_name, 'v_')\")$view_name, sep = '\\n');"
         "DBI::dbDisconnect(con, shutdown = TRUE)")
    res = subprocess.run(["Rscript", "-e", r], capture_output=True, text=True, timeout=600,
                         env=dict(os.environ, MLBR_LAKE_ROOT=str(ROOT)))
    if res.returncode != 0:
        pytest.skip(f"mlbr::lake_duckdb() unavailable: {res.stderr[-300:]}")
    views = [v for v in res.stdout.split() if v.startswith("v_")]
    assert views, "mlbr::lake_duckdb() mounted no views"
    return views


def test_every_mounted_view_is_documented(dd, mounted_views):
    names = {t["name"] for t in dd["tables"]}
    missing = sorted(set(mounted_views) - names)
    assert not missing, f"views missing from the dictionary (re-run make data-dictionary): {missing}"
    for t in dd["tables"]:
        if t["name"] in mounted_views:
            assert t["kind"] == "view"
            assert t["columns"], f"{t['name']}: no columns ({t.get('error')})"


def test_every_column_has_a_type(dd):
    bad = [(t["name"], c["name"]) for t in dd["tables"] for c in t["columns"]
           if not str(c.get("type") or "").strip()]
    assert not bad, f"columns without a DuckDB type: {bad[:20]}"


def test_no_blank_descriptions(dd):
    blank = [(t["name"], c["name"]) for t in dd["tables"] for c in t["columns"]
             if not str(c.get("description") or "").strip()
             or not str(c.get("description_source") or "").strip()]
    assert not blank, f"blank description or description_source: {blank[:20]}"
    # UNDOCUMENTED text and source go together: no description without a cited source.
    mismatch = [(t["name"], c["name"]) for t in dd["tables"] for c in t["columns"]
                if (c["description"] == UNDOC) != (c["description_source"] == UNDOC)]
    assert not mismatch, f"description/source UNDOCUMENTED mismatch: {mismatch[:20]}"


def test_tables_have_tier_and_counts(dd):
    for t in dd["tables"]:
        assert t["tier"] in {"Bronze", "Silver", "Gold"}, t["name"]
        if t["error"] is None:
            assert t["total_rows"] is not None, t["name"]
            assert t["file_count"] >= 1, t["name"]


@pytest.mark.parametrize("view", ["v_statcast_pitchnet", "v_pitchnet_checkpoints"])
def test_pitchnet_tag_columns_are_described(dd, view):
    t = next(t for t in dd["tables"] if t["name"] == view)
    cols = {c["name"]: c for c in t["columns"]}
    for col in ("game_type", "pn_split", "model_version", "model_sha256"):
        assert col in cols, f"{view}.{col} missing"
        assert cols[col]["description"] != UNDOC, f"{view}.{col} is UNDOCUMENTED"
        assert "materialize_silver.py" in cols[col]["description_source"]


def test_market_history_values_are_not_published(dd):
    for t in dd["tables"]:
        if t["storage"].startswith("data/raw/markets_history"):
            assert t["values_suppressed"], t["name"]
            assert all(not c["examples"] and c["min"] is None and c["max"] is None for c in t["columns"]), t["name"]


def test_csv_matches_json(dd):
    with open(DD_CSV, newline="") as fh:
        rows = list(csv.DictReader(fh))
    assert len(rows) == sum(len(t["columns"]) for t in dd["tables"])
