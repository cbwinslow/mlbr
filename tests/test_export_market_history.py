"""Tests for the Postgres -> Bronze Parquet market-history export.

The export only needs "a DuckDB connection that can read a source relation", so
these tests use real in-memory DuckDB tables as the source (no mocks, no server).
"""

import json
from pathlib import Path
import signal
import sys

import duckdb
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "R" / "ingest"))
import export_market_history as emh

CANDLES = emh.TableSpec(
    name="kalshi_candle",
    venue="kalshi",
    partition_name="series",
    partition_expr="split_part(ticker, '-', 1)",
    sort_by=("ticker", "ts"),
)


@pytest.fixture()
def con():
    c = duckdb.connect()
    c.execute("CREATE TABLE src (ticker VARCHAR, ts VARCHAR, price VARCHAR, always_null VARCHAR)")
    c.execute(
        """INSERT INTO src VALUES
           ('KXMLBKS-B', '200', '0.40', NULL),
           ('KXMLBKS-A', '300', NULL,   NULL),
           ('KXMLBKS-A', '100', '0.55', NULL),
           ('KXMLBHR-Z', '100', '0.10', NULL),
           (NULL,        '100', '0.99', NULL)"""
    )
    yield c
    c.close()


def _count(c) -> int:
    return c.execute("SELECT count(*) FROM src").fetchone()[0]


def _read(c, table_dir: Path, tail: str = "") -> list[tuple]:
    glob = (table_dir / "**" / "*.parquet").as_posix()
    return c.execute(f"SELECT * FROM read_parquet('{glob}', hive_partitioning = true) {tail}").fetchall()


def test_export_keeps_every_row_and_column_including_null_keys(con, tmp_path: Path) -> None:
    result = emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con))

    table_dir = tmp_path / "kalshi" / "kalshi_candle"
    assert (result.status, result.rows) == ("exported", 5)
    got = _read(con, table_dir, "ORDER BY price NULLS LAST")
    assert len(got) == 5
    columns = [d[0] for d in con.description]
    assert columns == ["ticker", "ts", "price", "always_null", "series"]
    assert (None, "100", "0.99", None, "unknown") in got


def test_export_partitions_by_key_and_sorts_rows_inside_each_partition(con, tmp_path: Path) -> None:
    emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con))

    table_dir = tmp_path / "kalshi" / "kalshi_candle"
    partitions = sorted(p.name for p in table_dir.iterdir() if p.is_dir())
    assert partitions == ["series=KXMLBHR", "series=KXMLBKS", "series=unknown"]
    files = list((table_dir / "series=KXMLBKS").glob("*.parquet"))
    assert len(files) == 1
    rows = con.execute(f"SELECT ticker, ts FROM read_parquet('{files[0].as_posix()}')").fetchall()
    assert rows == [("KXMLBKS-A", "100"), ("KXMLBKS-A", "300"), ("KXMLBKS-B", "200")]


def test_export_writes_zstd_and_a_manifest(con, tmp_path: Path) -> None:
    emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con))

    table_dir = tmp_path / "kalshi" / "kalshi_candle"
    glob = (table_dir / "**" / "*.parquet").as_posix()
    codecs = con.execute(f"SELECT DISTINCT compression FROM parquet_metadata('{glob}')").fetchall()
    assert codecs == [("ZSTD",)]
    manifest = json.loads((table_dir / "_manifest.json").read_text())
    assert manifest["rows"] == 5
    assert manifest["source"] == "src"
    assert manifest["columns"] == ["ticker", "ts", "price", "always_null"]


def test_export_never_overwrites_an_existing_table(con, tmp_path: Path) -> None:
    emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con))
    con.execute("INSERT INTO src VALUES ('KXMLBKS-C', '400', '0.20', NULL)")

    second = emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con))

    assert second.status == "skipped"
    assert len(_read(con, tmp_path / "kalshi" / "kalshi_candle")) == 5


def test_export_leaves_nothing_published_when_rows_are_missing(con, tmp_path: Path) -> None:
    with pytest.raises(emh.RowCountMismatch):
        emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con) + 1)

    assert not (tmp_path / "kalshi" / "kalshi_candle").exists()
    assert not list(tmp_path.rglob("*.parquet"))


def test_export_rejects_extra_rows(con, tmp_path: Path) -> None:
    with pytest.raises(emh.RowCountMismatch):
        emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con) - 1)


def test_export_counts_and_scans_the_same_snapshot(con, tmp_path: Path) -> None:
    writer = con.cursor()

    def count_then_append() -> int:
        n = _count(con)
        writer.execute("INSERT INTO src VALUES ('KXMLBKS-LATE', '500', '0.30', NULL)")
        return n

    result = emh.export_table(con, CANDLES, "src", tmp_path, count_then_append)

    assert result.rows == 5
    assert _count(con) == 6


def test_export_single_file_table_without_partition(con, tmp_path: Path) -> None:
    spec = emh.TableSpec(name="kalshi_series", venue="kalshi", sort_by=("ticker",))

    emh.export_table(con, spec, "src", tmp_path, lambda: _count(con))

    files = list((tmp_path / "kalshi" / "kalshi_series").glob("*.parquet"))
    assert len(files) == 1
    assert len(_read(con, tmp_path / "kalshi" / "kalshi_series")) == 5


def test_export_with_limit_reads_only_that_many_rows(con, tmp_path: Path) -> None:
    result = emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con), limit=2)

    assert result.rows == 2


def test_table_registry_covers_every_market_table() -> None:
    names = {spec.name for spec in emh.TABLES}
    assert names == {
        "kalshi_series", "kalshi_event", "kalshi_market", "kalshi_candle", "kalshi_snapshot",
        "kalshi_trade", "polymarket_event", "polymarket_market", "polymarket_outcome",
        "polymarket_price", "polymarket_snapshot", "polymarket_trade",
    }


def test_trade_tables_are_grouped_like_prices_and_ordered_by_market_then_time(
    tmp_path: Path,
) -> None:
    c = duckdb.connect()
    c.execute('CREATE TABLE poly (condition_id VARCHAR, token_id VARCHAR, "timestamp" VARCHAR)')
    c.execute(
        """INSERT INTO poly VALUES
           ('m', 'B', '1790812800'), ('m', 'A', '1790812900'), ('m', 'A', '1790812800')"""
    )
    c.execute("CREATE TABLE kalshi (ticker VARCHAR, created_time VARCHAR)")
    c.execute(
        """INSERT INTO kalshi VALUES
           ('KXMLBKS-A', '2026-09-30T02:00:00Z'), ('KXMLBKS-A', '2026-09-30T01:00:00Z')"""
    )
    specs = {s.name: s for s in emh.TABLES}

    emh.export_table(c, specs["polymarket_trade"], "poly", tmp_path, lambda: 3)
    emh.export_table(c, specs["kalshi_trade"], "kalshi", tmp_path, lambda: 2)

    poly = tmp_path / "polymarket" / "polymarket_trade" / "trade_month=2026-10" / "part-0.parquet"
    assert c.execute(
        f"""SELECT token_id, "timestamp" FROM read_parquet('{poly.as_posix()}')"""
    ).fetchall() == [("A", "1790812800"), ("A", "1790812900"), ("B", "1790812800")]
    kalshi = tmp_path / "kalshi" / "kalshi_trade" / "series=KXMLBKS" / "part-0.parquet"
    assert c.execute(f"SELECT created_time FROM read_parquet('{kalshi.as_posix()}')").fetchall() == [
        ("2026-09-30T01:00:00Z",),
        ("2026-09-30T02:00:00Z",),
    ]


def test_only_one_export_runs_at_a_time_whatever_the_output(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.setattr(emh, "LOCK_PATH", tmp_path / "export.lock")
    with emh.export_lock():
        with pytest.raises(emh.ExportAlreadyRunning):
            with emh.export_lock():
                pass


def test_lake_root_prefers_argument_then_environment_then_checkout(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.setenv("MLBR_DATA_PATH", str(tmp_path / "env"))
    assert emh.resolve_lake_root(str(tmp_path / "arg")) == tmp_path / "arg"
    assert emh.resolve_lake_root(None) == tmp_path / "env"
    monkeypatch.delenv("MLBR_DATA_PATH")
    assert emh.resolve_lake_root(None) == Path(__file__).resolve().parents[1]


def test_partition_expressions_group_by_series_and_utc_month() -> None:
    c = duckdb.connect()
    specs = {s.name: s for s in emh.TABLES}
    price = c.execute(
        f"SELECT {specs['polymarket_price'].partition_expr} FROM (SELECT '1790812800' AS ts)"
    ).fetchone()[0]
    snap = c.execute(
        f"SELECT {specs['kalshi_snapshot'].partition_expr} "
        "FROM (SELECT '2026-09-30 23:59:59+00' AS captured_at)"
    ).fetchone()[0]
    assert (price, snap) == ("2026-10", "2026-09")


def test_default_dsn_uses_localhost_unless_overridden(monkeypatch: pytest.MonkeyPatch) -> None:
    monkeypatch.delenv("MLBR_MARKETS_PG_DSN", raising=False)
    monkeypatch.delenv("PGHOST", raising=False)
    assert emh.resolve_dsn() == "dbname=mlb host=localhost"
    monkeypatch.setenv("PGHOST", "db.internal")
    assert emh.resolve_dsn() == "dbname=mlb"
    monkeypatch.setenv("MLBR_MARKETS_PG_DSN", "service=markets")
    assert emh.resolve_dsn() == "service=markets"


@pytest.mark.parametrize("partitioned", [True, False])
def test_export_refuses_to_publish_an_empty_table(con, tmp_path: Path, partitioned: bool) -> None:
    con.execute("DELETE FROM src")
    spec = CANDLES if partitioned else emh.TableSpec("kalshi_series", "kalshi", ("ticker",))

    with pytest.raises(emh.EmptySource):
        emh.export_table(con, spec, "src", tmp_path, lambda: 0)

    assert not (tmp_path / spec.venue / spec.name).exists()


def test_skip_fails_loudly_when_a_published_table_has_lost_files(con, tmp_path: Path) -> None:
    emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con))
    next((tmp_path / "kalshi" / "kalshi_candle" / "series=KXMLBHR").glob("*.parquet")).unlink()

    with pytest.raises(emh.IncompleteTable):
        emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con))


def test_skip_fails_loudly_when_the_manifest_is_missing(con, tmp_path: Path) -> None:
    (tmp_path / "kalshi" / "kalshi_candle").mkdir(parents=True)

    with pytest.raises(emh.IncompleteTable):
        emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con))


def test_export_clears_staging_left_by_a_killed_run(con, tmp_path: Path) -> None:
    stale = tmp_path / "_staging" / "kalshi.kalshi_candle.99999" / "raw"
    stale.mkdir(parents=True)
    (stale / "partial.parquet").write_bytes(b"partial")

    emh.export_table(con, CANDLES, "src", tmp_path, lambda: _count(con))

    assert not (tmp_path / "_staging").exists()


def test_sigterm_becomes_an_exception_so_cleanup_runs() -> None:
    previous = signal.getsignal(signal.SIGTERM)
    with pytest.raises(emh.Terminated):
        with emh.terminate_as_exception():
            signal.raise_signal(signal.SIGTERM)
    assert signal.getsignal(signal.SIGTERM) == previous


def test_connection_errors_never_repeat_the_password(tmp_path: Path) -> None:
    dsn = "host=127.0.0.1 port=1 dbname=none user=nobody password=hunter2"

    with pytest.raises(emh.ExportError) as caught:
        emh.connect_source(dsn, tmp_path, "1GB", 1)

    assert "hunter2" not in str(caught.value)
    assert caught.value.__suppress_context__
    assert "s3cret" not in emh.redact("could not connect: postgresql://me:s3cret@db/mlb")
