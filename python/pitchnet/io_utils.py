"""Pure-DuckDB & CSV I/O helpers for PitchNet (zero pandas/pyarrow dependency)."""
from __future__ import annotations

import csv
import hashlib
import os
import tempfile
from pathlib import Path

import duckdb


def write_rows_csv(rows: list[dict], path: str | Path) -> None:
    """Write a non-empty list of dicts to CSV."""
    if not rows:
        raise ValueError("write_rows_csv(): cannot write empty rows list.")
    out_path = Path(path)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    fieldnames = list(rows[0].keys())
    with out_path.open("w", newline="", encoding="utf-8") as fh:
        writer = csv.DictWriter(fh, fieldnames=fieldnames)
        writer.writeheader()
        writer.writerows(rows)


def write_rows_parquet(rows: list[dict], path: str | Path) -> None:
    """Atomically write a non-empty list of dicts to ADR-001 ZSTD Parquet via DuckDB."""
    if not rows:
        raise ValueError("write_rows_parquet(): cannot write empty rows list.")
    out_path = Path(path)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp_csv = tempfile.mkstemp(suffix=".csv")
    os.close(fd)
    tmp_pq = Path(f"{out_path}.tmp.{os.getpid()}")
    try:
        write_rows_csv(rows, tmp_csv)
        con = duckdb.connect()
        esc_csv = tmp_csv.replace("'", "''")
        esc_tmp = str(tmp_pq).replace("'", "''")
        con.execute(
            f"COPY (SELECT * FROM read_csv_auto('{esc_csv}')) "
            f"TO '{esc_tmp}' (FORMAT PARQUET, COMPRESSION ZSTD, ROW_GROUP_SIZE 100000)"
        )
        con.close()
        os.replace(tmp_pq, out_path)
    finally:
        if os.path.exists(tmp_csv):
            os.remove(tmp_csv)
        if tmp_pq.exists():
            tmp_pq.unlink()


def file_sha256(path: str | Path) -> str:
    """Hex SHA-256 of a file (identifies the exact checkpoint that scored a partition)."""
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()
