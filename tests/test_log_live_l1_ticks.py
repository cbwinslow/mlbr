"""Deterministic unit tests for R/ingest/log_live_l1_ticks.py (EXP-092)."""

from __future__ import annotations

import asyncio
import importlib.util
from pathlib import Path
import sys

import httpx
import pyarrow.parquet as pq
import pytest

MODULE_PATH = Path(__file__).resolve().parents[1] / "R" / "ingest" / "log_live_l1_ticks.py"
spec = importlib.util.spec_from_file_location("log_live_l1_ticks", MODULE_PATH)
assert spec is not None and spec.loader is not None
mod = importlib.util.module_from_spec(spec)
sys.modules["log_live_l1_ticks"] = mod
spec.loader.exec_module(mod)


def test_adr021_output_dir_guard(tmp_path: Path) -> None:
    lake = tmp_path / "mlbr"
    good = lake / "data" / "raw" / "markets_history" / "kalshi" / "live_l1_ticks"
    assert mod.validate_output_dir(good, lake) == good.resolve()

    bad = lake / "site" / "assets"
    with pytest.raises(mod.PrivacyGuardError, match="ADR-021 VIOLATION"):
        mod.validate_output_dir(bad, lake)


def test_poll_rate_limit_floor(tmp_path: Path) -> None:
    with pytest.raises(mod.TickLoggerError, match="rate-limit floor"):
        mod.validate_config(
            mod.LoggerConfig(
                lake_root=tmp_path,
                out_dir=tmp_path / "tmp",
                series=("KXMLBKS",),
                target_date="2027-03-01",
                poll_sec=0.1,
                allow_temp_dir=True,
            )
        )


def test_parse_kalshi_l1_dollars_and_legacy_cents() -> None:
    markets = [
        {
            "ticker": "KXMLBKS-27MAR01-TEST-5",
            "event_ticker": "KXMLBKS-27MAR01-TEST",
            "status": "open",
            "yes_bid_dollars": "0.42",
            "yes_ask_dollars": "0.45",
            "yes_bid_size_fp": "32.0",
            "yes_ask_size_fp": "18.0",
            "last_price_dollars": "0.44",
            "volume_fp": "120.0",
            "open_interest_fp": "85.0",
        },
        {
            "ticker": "KXMLBKS-27MAR01-TEST-6",
            "event_ticker": "KXMLBKS-27MAR01-TEST",
            "status": "open",
            "yes_bid": 1,
            "yes_ask": 3,
            "yes_bid_size": 25,
            "yes_ask_size": 40,
        },
    ]
    rows = mod.parse_kalshi_l1_markets(
        markets,
        series="KXMLBKS",
        recv_ts_utc_ms=1_800_000_000_000,
        mono_ns=123_456,
        rtt_ms=14.2,
        http_clock_skew_ms=-12.5,
        ntp_synced=True,
    )
    assert len(rows) == 2
    assert rows[0]["yes_bid"] == pytest.approx(0.42)
    assert rows[0]["yes_ask"] == pytest.approx(0.45)
    assert rows[0]["no_ask"] == pytest.approx(0.58)
    assert rows[0]["spread"] == pytest.approx(0.03)
    assert rows[0]["yes_bid_size"] == pytest.approx(32.0)
    # Legacy integer 1 cent must convert to $0.01, never $1.00
    assert rows[1]["yes_bid"] == pytest.approx(0.01)
    assert rows[1]["yes_ask"] == pytest.approx(0.03)
    assert rows[1]["no_ask"] == pytest.approx(0.99)


def test_parse_mlb_pitch_events_dedup_and_feed_lag() -> None:
    payload = {
        "liveData": {
            "plays": {
                "allPlays": [
                    {
                        "about": {"atBatIndex": 4, "inning": 2, "isTopInning": True},
                        "matchup": {
                            "pitcher": {"id": 669203, "fullName": "Corbin Burnes"},
                            "batter": {"id": 660271},
                        },
                        "result": {"eventType": "strikeout"},
                        "playEvents": [
                            {
                                "isPitch": True,
                                "pitchNumber": 1,
                                "startTime": "2027-03-01T18:05:00.000Z",
                                "endTime": "2027-03-01T18:05:02.000Z",
                                "details": {"call": {"code": "S"}},
                            },
                            {
                                "isPitch": True,
                                "pitchNumber": 2,
                                "startTime": "2027-03-01T18:05:20.000Z",
                                "endTime": "2027-03-01T18:05:22.000Z",
                                "details": {"call": {"code": "S"}},
                            },
                        ],
                    }
                ]
            }
        }
    }
    seen: set[tuple[int, int, int]] = set()
    end2_ms = mod._iso_to_epoch_ms("2027-03-01T18:05:22.000Z")
    assert end2_ms is not None
    recv_ms = end2_ms + 4600  # exactly 4.6s feed lag

    rows1 = mod.parse_mlb_pitch_events(
        payload,
        game_pk=900001,
        game_date="2027-03-01",
        seen_keys=seen,
        recv_ts_utc_ms=recv_ms,
        mono_ns=500,
        rtt_ms=22.0,
        ntp_synced=True,
    )
    assert len(rows1) == 2
    assert rows1[0]["is_strikeout_event"] is False
    assert rows1[1]["is_strikeout_event"] is True
    assert rows1[1]["feed_lag_sec"] == pytest.approx(4.6)

    # Re-polling the same feed returns 0 duplicate pitches
    rows2 = mod.parse_mlb_pitch_events(
        payload,
        game_pk=900001,
        game_date="2027-03-01",
        seen_keys=seen,
        recv_ts_utc_ms=recv_ms + 1000,
        mono_ns=600,
        rtt_ms=20.0,
        ntp_synced=True,
    )
    assert rows2 == []


def test_http_clock_skew_calculation() -> None:
    # Mon, 01 Mar 2027 18:00:00 GMT == 1803924000000 ms
    skew = mod.compute_http_clock_skew_ms(
        "Mon, 01 Mar 2027 18:00:00 GMT",
        req_start_ms=1_803_924_000_020,
        req_end_ms=1_803_924_000_060,
    )
    assert skew == pytest.approx(40.0)


def test_end_to_end_mock_logger_writes_zstd_parquet(tmp_path: Path) -> None:
    def handler(request: httpx.Request) -> httpx.Response:
        url = str(request.url)
        headers = {"Date": "Mon, 01 Mar 2027 18:05:27 GMT"}
        if "statsapi.mlb.com/api/v1/schedule" in url:
            return httpx.Response(
                200,
                headers=headers,
                json={"dates": [{"games": [{"gamePk": 900001, "status": {"abstractGameState": "Live"}}]}]},
            )
        if "statsapi.mlb.com/api/v1.1/game/900001/feed/live" in url:
            return httpx.Response(
                200,
                headers=headers,
                json={
                    "liveData": {
                        "plays": {
                            "allPlays": [
                                {
                                    "about": {"atBatIndex": 0, "inning": 1, "isTopInning": True},
                                    "matchup": {"pitcher": {"id": 123, "fullName": "Test SP"}, "batter": {"id": 456}},
                                    "result": {"eventType": "strikeout"},
                                    "playEvents": [
                                        {
                                            "isPitch": True,
                                            "pitchNumber": 1,
                                            "startTime": "2027-03-01T18:05:20.000Z",
                                            "endTime": "2027-03-01T18:05:22.000Z",
                                            "details": {"call": {"code": "C"}},
                                        }
                                    ],
                                }
                            ]
                        }
                    }
                },
            )
        if "api.elections.kalshi.com/trade-api/v2/markets" in url:
            return httpx.Response(
                200,
                headers=headers,
                json={
                    "markets": [
                        {
                            "ticker": "KXMLBKS-27MAR01-TEST-5",
                            "event_ticker": "KXMLBKS-27MAR01-TEST",
                            "status": "open",
                            "yes_bid_dollars": "0.51",
                            "yes_ask_dollars": "0.53",
                            "yes_bid_size_fp": "25.0",
                            "yes_ask_size_fp": "30.0",
                        }
                    ]
                },
            )
        return httpx.Response(404)

    cfg = mod.LoggerConfig(
        lake_root=tmp_path,
        out_dir=tmp_path / "ticks_out",
        series=("KXMLBKS",),
        target_date="2027-03-01",
        poll_sec=0.5,
        flush_sec=1.0,
        max_ticks=2,
        dry_run=False,
        allow_temp_dir=True,
    )
    summary = asyncio.run(mod.run_logger(cfg, transport=httpx.MockTransport(handler)))
    assert summary["ticks"] == 2
    assert summary["live_games"] == 1
    assert summary["kalshi_rows"] == 2
    assert summary["mlb_pitch_rows"] == 1  # deduplicated on tick 2
    assert len(summary["files_written"]) == 2

    k_files = list((tmp_path / "ticks_out" / "kalshi_l1" / "date=2027-03-01").glob("*.parquet"))
    m_files = list((tmp_path / "ticks_out" / "mlb_pitches" / "date=2027-03-01").glob("*.parquet"))
    assert len(k_files) == 1
    assert len(m_files) == 1
    assert pq.read_table(k_files[0]).num_rows == 2
    assert pq.read_table(m_files[0]).num_rows == 1


def test_parse_args_multi_series_2027_queue(tmp_path: Path) -> None:
    cfg = mod.parse_args(
        [
            "--lake-root",
            str(tmp_path),
            "--series",
            "KXMLBKS,KXMLBHIT,KXMLBHR,KXMLBF5TOTAL,KXMLBGAME",
            "--date",
            "2027-03-01",
            "--poll-sec",
            "1.0",
            "--dry-run",
        ]
    )
    assert cfg.series == ("KXMLBKS", "KXMLBHIT", "KXMLBHR", "KXMLBF5TOTAL", "KXMLBGAME")
    assert cfg.dry_run is True
