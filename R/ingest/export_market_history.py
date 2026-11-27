#!/usr/bin/env python3
"""Export Kalshi and Polymarket history from the local `mlb` Postgres to Bronze Parquet.

The `mlb-baseball` project already collects this history, so mlbr copies it rather
than calling the venues again. Postgres is only read (attached READ_ONLY).

Output: data/raw/markets_history/<venue>/<table>/[<partition>=<value>/]*.parquet
(ZSTD, every source column kept, rows sorted inside each partition, ADR-001).

    python3 R/ingest/export_market_history.py --smoke    # 20k rows/table to a temp dir
    python3 R/ingest/export_market_history.py --full     # every row into the lake

Existing tables are never overwritten. To refresh one, delete that table's
directory and re-run. Connection settings come from libpq (env MLBR_MARKETS_PG_DSN,
default "dbname=mlb"); no password is read or stored here.

Source rights (recorded in the mlb project's docs/SOURCE_RIGHTS.md): Kalshi and
Polymarket data is for local research only. Do not publish or redistribute it.
"""

from __future__ import annotations

import argparse
from collections.abc import Callable, Iterator
from contextlib import contextmanager
from dataclasses import dataclass
from datetime import datetime, timezone
import fcntl
import json
import os
from pathlib import Path
import re
import shutil
import signal
import tempfile
import time

import duckdb

ROW_GROUP_SIZE = 100_000
SMOKE_ROWS = 20_000
# One lock for the source, whatever the output directory (one ingest per source).
LOCK_PATH = Path(tempfile.gettempdir()) / "mlbr_export_market_history.lock"


class ExportError(Exception):
    """Base exception for the market history export."""


class RowCountMismatch(ExportError):
    """Raised when the rows written do not account for the rows in the source."""


class ExportAlreadyRunning(ExportError):
    """Raised when another export from the same source is running."""


class EmptySource(ExportError):
    """Raised when there is nothing to publish."""


class IncompleteTable(ExportError):
    """Raised when a published table no longer matches its manifest."""


class Terminated(BaseException):
    """Raised on SIGTERM so staging directories are cleaned up."""


@dataclass(frozen=True, slots=True)
class TableSpec:
    """One source table and its Parquet layout."""

    name: str
    venue: str
    sort_by: tuple[str, ...]
    partition_name: str | None = None
    partition_expr: str | None = None


@dataclass(frozen=True, slots=True)
class ExportResult:
    """Outcome of exporting one table."""

    table: str
    status: str
    rows: int


_SERIES = "split_part(ticker, '-', 1)"
_CAPTURE_MONTH = "substr(CAST(captured_at AS VARCHAR), 1, 7)"
_UNIX_MONTH = "strftime(make_timestamp(TRY_CAST({} AS BIGINT) * 1000000), '%Y-%m')"
_PRICE_MONTH = _UNIX_MONTH.format("ts")
_TRADE_MONTH = _UNIX_MONTH.format('"timestamp"')

# Smallest first, so a failure shows up before the very large tables are read.
# The trade tables exist only after the collector's `--mode trades` has run; they come
# last so a run before then publishes everything else and then fails loudly.
TABLES: tuple[TableSpec, ...] = (
    TableSpec("kalshi_series", "kalshi", ("ticker",)),
    TableSpec("kalshi_event", "kalshi", ("event_ticker",)),
    TableSpec("polymarket_event", "polymarket", ("id",)),
    TableSpec("polymarket_outcome", "polymarket", ("market_id", "outcome")),
    TableSpec("polymarket_market", "polymarket", ("id",)),
    TableSpec("kalshi_market", "kalshi", ("ticker",), "series", _SERIES),
    TableSpec("kalshi_snapshot", "kalshi", ("ticker", "captured_at"), "capture_month", _CAPTURE_MONTH),
    TableSpec(
        "polymarket_snapshot", "polymarket", ("market_id", "captured_at"), "capture_month", _CAPTURE_MONTH
    ),
    TableSpec("kalshi_candle", "kalshi", ("ticker", "ts"), "series", _SERIES),
    TableSpec("polymarket_price", "polymarket", ("clob_token_id", "ts"), "price_month", _PRICE_MONTH),
    TableSpec("kalshi_trade", "kalshi", ("ticker", "created_time"), "series", _SERIES),
    TableSpec(
        "polymarket_trade", "polymarket", ("token_id", '"timestamp"'), "trade_month", _TRADE_MONTH
    ),
)


def resolve_lake_root(explicit: str | None = None) -> Path:
    """Resolve the lake root: argument, then MLBR_DATA_PATH, then this checkout."""
    chosen = explicit or os.environ.get("MLBR_DATA_PATH")
    if chosen:
        return Path(chosen).expanduser().resolve()
    return Path(__file__).resolve().parents[2]


def resolve_dsn() -> str:
    """libpq connection string: explicit env var, else the local `mlb` database.

    DuckDB bundles a libpq whose default socket directory is not the system one,
    so `localhost` is named when nothing else says where the server is. libpq
    reads any password from the user's own password file.
    """
    explicit = os.environ.get("MLBR_MARKETS_PG_DSN")
    if explicit:
        return explicit
    return "dbname=mlb" if "PGHOST" in os.environ else "dbname=mlb host=localhost"


@contextmanager
def export_lock() -> Iterator[None]:
    """Hold an exclusive lock so only one export reads the source at a time."""
    with open(LOCK_PATH, "a") as handle:
        try:
            fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError as exc:
            raise ExportAlreadyRunning(f"another export holds {LOCK_PATH}") from exc
        yield


@contextmanager
def terminate_as_exception() -> Iterator[None]:
    """Turn SIGTERM into `Terminated` for the duration of the block."""

    def _raise(signum: int, frame: object) -> None:
        raise Terminated(f"received signal {signum}")

    previous = signal.signal(signal.SIGTERM, _raise)
    try:
        yield
    finally:
        signal.signal(signal.SIGTERM, previous)


def redact(message: str) -> str:
    """Remove passwords from a connection string or error message."""
    message = re.sub(r"(password\s*=\s*)('[^']*'|[^\s\"]+)", r"\1***", message)
    return re.sub(r"(://[^:/@\s]+:)[^@\s]+@", r"\1***@", message)


def _quote(path: Path) -> str:
    return "'" + path.as_posix().replace("'", "''") + "'"


def _parquet_options(extra: str = "") -> str:
    return f"(FORMAT PARQUET, COMPRESSION ZSTD, ROW_GROUP_SIZE {ROW_GROUP_SIZE}{extra})"


def _parquet_rows(con: duckdb.DuckDBPyConnection, directory: Path) -> int:
    files = list(directory.rglob("*.parquet"))
    if not files:
        return 0
    listing = ", ".join(_quote(f) for f in files)
    return con.execute(f"SELECT coalesce(sum(num_rows), 0) FROM parquet_file_metadata([{listing}])").fetchone()[0]


def _verify_published(con: duckdb.DuckDBPyConnection, table_dir: Path) -> int:
    """Return the row count of a published table after checking it against its manifest."""
    try:
        expected = json.loads((table_dir / "_manifest.json").read_text())["rows"]
    except (OSError, ValueError, KeyError) as exc:
        raise IncompleteTable(f"{table_dir} has no readable manifest; delete it and re-run") from exc
    found = _parquet_rows(con, table_dir)
    if found != expected:
        raise IncompleteTable(
            f"{table_dir} holds {found} rows but its manifest says {expected}; delete it and re-run"
        )
    return found


def export_table(
    con: duckdb.DuckDBPyConnection,
    spec: TableSpec,
    source: str,
    out_root: Path,
    count_rows: Callable[[], int],
    limit: int | None = None,
) -> ExportResult:
    """Copy one source relation to sorted ZSTD Parquet and publish it atomically.

    The count and the scan run in one transaction, so they see the same snapshot
    and the written rows must equal the count exactly. With ``limit`` (smoke
    runs) only that many rows are read and the source is not counted.
    """
    final = out_root / spec.venue / spec.name
    if final.exists():
        return ExportResult(spec.name, "skipped", _verify_published(con, final))

    staging_root = out_root / "_staging"
    for stale in staging_root.glob(f"{spec.venue}.{spec.name}.*"):
        shutil.rmtree(stale)  # left by a killed run; the lock rules out a live one
    staging = staging_root / f"{spec.venue}.{spec.name}.{os.getpid()}"
    raw, ordered = staging / "raw", staging / "ordered"
    raw.mkdir(parents=True)
    ordered.mkdir()
    try:
        columns = [d[0] for d in con.execute(f"SELECT * FROM {source} LIMIT 0").description]
        if spec.partition_name in columns:
            raise ExportError(f"{spec.name}: partition name {spec.partition_name} is already a column")
        tail = f" LIMIT {int(limit)}" if limit is not None else ""

        con.execute("BEGIN TRANSACTION")
        try:
            expected = count_rows() if limit is None else None
            if spec.partition_name is None:
                target, options = raw / "scan.parquet", _parquet_options()
                select = f"SELECT * FROM {source}{tail}"
            else:
                target = raw / "scan"
                options = _parquet_options(f", PARTITION_BY ({spec.partition_name})")
                select = (
                    f"SELECT *, coalesce(nullif({spec.partition_expr}, ''), 'unknown') "
                    f"AS {spec.partition_name} FROM {source}{tail}"
                )
            con.execute(f"COPY ({select}) TO {_quote(target)} {options}")
        finally:
            con.execute("ROLLBACK")  # read-only work: release the source snapshot

        read = _parquet_rows(con, raw)
        if read == 0:
            raise EmptySource(f"{spec.name}: {source} returned no rows; nothing published")
        if expected is not None and read != expected:
            raise RowCountMismatch(f"{spec.name}: scanned {read} rows, source holds {expected}")

        if spec.partition_name is None:
            groups = [(raw, ordered)]
        else:
            groups = [(d, ordered / d.name) for d in sorted((raw / "scan").glob("*")) if d.is_dir()]
        order = ", ".join(spec.sort_by)
        for unsorted_dir, sorted_dir in groups:
            sorted_dir.mkdir(exist_ok=True)
            con.execute(
                f"COPY (SELECT * FROM read_parquet({_quote(unsorted_dir / '*.parquet')}, "
                f"hive_partitioning = false) ORDER BY {order}) "
                f"TO {_quote(sorted_dir / 'part-0.parquet')} {_parquet_options()}"
            )
            shutil.rmtree(unsorted_dir)  # free disk as we go

        written = _parquet_rows(con, ordered)
        if written != read:
            raise RowCountMismatch(f"{spec.name}: wrote {written} rows after scanning {read}")

        manifest = {
            "table": spec.name,
            "source": source,
            "rows": written,
            "columns": columns,
            "sort_by": list(spec.sort_by),
            "partition_name": spec.partition_name,
            "partition_expr": spec.partition_expr,
            "source_rows": expected,
            "row_limit": limit,
            "exported_at_utc": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        }
        (ordered / "_manifest.json").write_text(json.dumps(manifest, indent=2) + "\n")
        final.parent.mkdir(parents=True, exist_ok=True)
        ordered.rename(final)
        return ExportResult(spec.name, "exported", written)
    finally:
        shutil.rmtree(staging, ignore_errors=True)
        try:
            staging_root.rmdir()
        except OSError:
            pass


def connect_source(dsn: str, work_dir: Path, memory_limit: str, threads: int) -> duckdb.DuckDBPyConnection:
    """Open DuckDB with the Postgres database attached read-only as `pg`."""
    con = duckdb.connect()
    con.execute("INSTALL postgres; LOAD postgres")
    con.execute(f"SET memory_limit = '{memory_limit}'")
    con.execute(f"SET threads = {int(threads)}")
    con.execute(f"SET temp_directory = {_quote(work_dir / '_duckdb_tmp')}")
    con.execute("SET preserve_insertion_order = false")
    con.execute(f"SET pg_connection_limit = {int(threads)}")  # leave room for the collectors
    safe_dsn = dsn.replace("'", "''")
    try:
        con.execute(f"ATTACH '{safe_dsn}' AS pg (TYPE postgres, READ_ONLY)")
    except duckdb.Error as exc:
        con.close()
        raise ExportError(redact(str(exc))) from None
    return con


def _server_count(con: duckdb.DuckDBPyConnection, table: str) -> int:
    # Counted by Postgres itself, so a scan that silently returns nothing is caught.
    return con.execute(f"SELECT * FROM postgres_query('pg', 'SELECT count(*) FROM raw.{table}')").fetchone()[0]


def main() -> None:
    parser = argparse.ArgumentParser(description="Export Kalshi/Polymarket history from Postgres to Parquet.")
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--smoke", action="store_true", help=f"{SMOKE_ROWS} rows per table into a temp directory")
    mode.add_argument("--full", action="store_true", help="every row into the lake")
    parser.add_argument("--lake", default=None, help="mlbr lake root")
    parser.add_argument("--tables", default=None, help="comma-separated subset of table names")
    parser.add_argument("--memory-limit", default="24GB")
    parser.add_argument("--threads", type=int, default=8)
    args = parser.parse_args()

    wanted = set(args.tables.split(",")) if args.tables else {s.name for s in TABLES}
    unknown = wanted - {s.name for s in TABLES}
    if unknown:
        parser.error(f"unknown table(s): {', '.join(sorted(unknown))}")

    if args.smoke:
        out_root = Path(tempfile.mkdtemp(prefix="mlbr_market_smoke_"))
    else:
        out_root = resolve_lake_root(args.lake) / "data" / "raw" / "markets_history"
    dsn = resolve_dsn()

    with terminate_as_exception(), export_lock():
        out_root.mkdir(parents=True, exist_ok=True)
        shutil.rmtree(out_root / "_duckdb_tmp", ignore_errors=True)
        con = connect_source(dsn, out_root, args.memory_limit, args.threads)
        try:
            for spec in (s for s in TABLES if s.name in wanted):
                started = time.monotonic()
                result = export_table(
                    con,
                    spec,
                    f"pg.raw.{spec.name}",
                    out_root,
                    lambda name=spec.name: _server_count(con, name),
                    limit=SMOKE_ROWS if args.smoke else None,
                )
                size = sum(f.stat().st_size for f in (out_root / spec.venue / spec.name).rglob("*.parquet"))
                print(
                    f"{datetime.now(timezone.utc):%H:%M:%S} {result.status:8s} {spec.name:20s} "
                    f"rows={result.rows:>12,d} size={size / 1e6:>10,.1f}MB "
                    f"seconds={time.monotonic() - started:,.0f}",
                    flush=True,
                )
        finally:
            con.close()
            shutil.rmtree(out_root / "_duckdb_tmp", ignore_errors=True)
    if args.smoke:
        shutil.rmtree(out_root, ignore_errors=True)
        print("SMOKE PASS")


if __name__ == "__main__":
    main()
