"""Unit tests for the read-only MLB lineup and prediction market snapshot archiver."""

from pathlib import Path
import sys

import pyarrow.parquet as pq
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "R" / "ingest"))
import archive_market_snapshots as ams


def test_parse_mlb_lineups_extracts_pitcher_and_order() -> None:
    payload = {
        "dates": [
            {
                "date": "2026-07-04",
                "games": [
                    {
                        "gamePk": 777123,
                        "gameType": "R",
                        "status": {"abstractGameState": "Preview"},
                        "teams": {
                            "home": {
                                "team": {"id": 147, "name": "New York Yankees"},
                                "probablePitcher": {"id": 543037, "fullName": "Gerrit Cole"},
                            },
                            "away": {
                                "team": {"id": 111, "name": "Boston Red Sox"},
                                "probablePitcher": {"id": 676979, "fullName": "Garrett Crochet"},
                            },
                        },
                        "lineups": {
                            "homePlayers": [
                                {"id": 592450, "fullName": "Aaron Judge", "primaryPosition": {"abbreviation": "CF"}}
                            ],
                            "awayPlayers": [],
                        },
                    }
                ],
            }
        ]
    }
    rows = ams.parse_mlb_lineups(payload, "2026-07-04T15:00:00Z")
    assert len(rows) == 2
    assert rows[0]["side"] == "home"
    assert rows[0]["probable_pitcher_id"] == 543037
    assert rows[0]["batting_order_slot"] == 1
    assert rows[0]["batter_name"] == "Aaron Judge"
    assert rows[1]["side"] == "away"
    assert rows[1]["batting_order_slot"] is None


def test_parse_polymarket_and_kalshi_filter_and_zstd_roundtrip(tmp_path: Path) -> None:
    poly_events = [
        {
            "id": "ev1",
            "title": "2026 MLB World Series Winner",
            "slug": "mlb-world-series-2026",
            "volume24hr": 12500.5,
            "liquidityClob": 84000.0,
            "markets": [
                {
                    "id": "m1",
                    "slug": "yankees-ws",
                    "question": "Will the Yankees win the World Series?",
                    "outcomes": ["Yes", "No"],
                    "outcomePrices": ["0.14", "0.86"],
                    "bestAsk": 0.15,
                    "lastTradePrice": 0.14,
                    "spread": 0.02,
                    "active": True,
                    "closed": False,
                }
            ],
        },
        {
            "id": "ev2",
            "title": "US CPI Inflation November",
            "slug": "us-cpi-nov",
            "markets": [{"id": "m2", "question": "CPI > 3%?"}],
        },
    ]
    kalshi_payload = {
        "markets": [
            {
                "ticker": "MLB-26-WS-NYY",
                "event_ticker": "MLB-26-WS",
                "title": "MLB Baseball World Series Champion",
                "yes_sub_title": "New York Yankees",
                "yes_bid_dollars": "0.1300",
                "yes_ask_dollars": "0.1500",
                "last_price_dollars": "0.1400",
                "volume_24h_fp": "410.00",
                "open_interest_fp": "2500.00",
                "status": "active",
            },
            {
                "ticker": "ECON-CPI",
                "event_ticker": "ECON",
                "title": "CPI Release",
            },
        ]
    }

    poly_rows = ams.parse_polymarket_events(poly_events, "2026-11-18T00:00:00Z")
    kalshi_rows = ams.parse_kalshi_markets(kalshi_payload, "2026-11-18T00:00:00Z")

    assert len(poly_rows) == 1
    assert poly_rows[0]["market_id"] == "m1"
    assert len(kalshi_rows) == 1
    assert abs((kalshi_rows[0]["spread"] or 0.0) - 0.02) < 1e-9

    out_file = tmp_path / "markets.parquet"
    ams.write_zstd_parquet(poly_rows + kalshi_rows, out_file, append=True)
    ams.write_zstd_parquet(kalshi_rows, out_file, append=True)

    meta = pq.read_metadata(out_file)
    assert meta.num_rows == 3
    assert meta.row_group(0).column(0).compression == "ZSTD"


def test_select_baseball_series_uses_tags_and_excludes_esports() -> None:
    series = [
        {"ticker": "KXMLBKS", "tags": ["Baseball"]},
        {"ticker": "KXNPB", "tags": ["Baseball"]},
        {"ticker": "KXMLBDIVWINNER", "tags": None},
        {"ticker": "KXMLBBGAME", "tags": ["Esports"]},
        {"ticker": "KXNBAMVP", "tags": ["Basketball"]},
    ]
    assert ams.select_baseball_series(series) == ["KXMLBDIVWINNER", "KXMLBKS", "KXNPB"]


def _run_with_fake_kalshi(tmp_path: Path, monkeypatch, failing: set[str]) -> dict[str, int]:
    async def fake_fetch(client, url, params=None, max_retries=3):
        params = params or {}
        if url == ams.KALSHI_SERIES_URL:
            return {"series": [{"ticker": t, "tags": ["Baseball"]} for t in ("KXMLBGAME", "KXMLBKS")]}
        if url == ams.KALSHI_EVENTS_URL:
            ticker = params["series_ticker"]
            if ticker in failing:
                raise ams.UpstreamFetchError(f"boom {ticker}")
            page = 2 if params.get("cursor") else 1
            # Title deliberately has no baseball keyword: series membership is what selects it.
            market = {"ticker": f"{ticker}-{page}", "yes_bid_dollars": "0.40", "yes_ask_dollars": "0.42"}
            return {
                "events": [{"event_ticker": f"{ticker}-EV", "title": "A vs B", "markets": [market]}],
                "cursor": "next" if page == 1 else "",
            }
        if url == ams.POLYMARKET_EVENTS_URL:
            return []
        return {"dates": []}

    async def no_sleep(_seconds):
        return None

    monkeypatch.setattr(ams, "fetch_json", fake_fetch)
    monkeypatch.setattr(ams.asyncio, "sleep", no_sleep)
    cfg = ams.SnapshotConfig(lake_root=tmp_path, target_date="2026-07-04")
    return ams.asyncio.run(ams.run_snapshot(cfg))


def test_run_snapshot_pages_every_baseball_series(tmp_path: Path, monkeypatch) -> None:
    counts = _run_with_fake_kalshi(tmp_path, monkeypatch, failing=set())
    assert counts["kalshi_rows"] == 4


def test_run_snapshot_saves_partial_data_then_fails_loudly(tmp_path: Path, monkeypatch) -> None:
    with pytest.raises(ams.UpstreamFetchError, match="KXMLBKS"):
        _run_with_fake_kalshi(tmp_path, monkeypatch, failing={"KXMLBKS"})
    saved = pq.read_table(tmp_path / "data" / "raw" / "markets" / "kalshi-2026-07.parquet")
    assert saved.num_rows == 2


def test_polymarket_keeps_best_bid_and_does_not_double_encode() -> None:
    events = [{"id": "e", "title": "MLB", "markets": [{
        "id": "m", "outcomes": '["Yes", "No"]', "outcomePrices": '["0.4", "0.6"]',
        "bestBid": 0.39, "bestAsk": 0.41,
    }]}]
    row = ams.parse_polymarket_events(events, "2026-07-04T00:00:00Z")[0]
    assert row["outcomes_json"] == '["Yes", "No"]'
    assert row["outcome_prices_json"] == '["0.4", "0.6"]'
    assert row["yes_bid"] == 0.39


def test_series_list_outage_still_saves_other_sources(tmp_path: Path, monkeypatch) -> None:
    async def fake_fetch(client, url, params=None, max_retries=3):
        if url == ams.KALSHI_SERIES_URL:
            raise ams.UpstreamFetchError("503 from series")
        if url == ams.POLYMARKET_EVENTS_URL:
            return [{"id": "e", "title": "MLB", "markets": [{"id": "m"}]}]
        return {"dates": []}

    monkeypatch.setattr(ams, "fetch_json", fake_fetch)
    cfg = ams.SnapshotConfig(lake_root=tmp_path, target_date="2026-07-04")
    with pytest.raises(ams.UpstreamFetchError, match="503 from series"):
        ams.asyncio.run(ams.run_snapshot(cfg))
    assert pq.read_table(tmp_path / "data" / "raw" / "markets" / "polymarket-2026-07.parquet").num_rows == 1
