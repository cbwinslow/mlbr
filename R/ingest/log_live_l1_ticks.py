#!/usr/bin/env python3
"""Read-only sub-second Kalshi L1 & MLB StatsAPI pitch-end tick logger (EXP-092).

Captures live Kalshi public market top-of-book L1 quotes (bid/ask/size) alongside
MLB StatsAPI pitch-end timestamps and first-seen arrival timestamps so EXP-092 can
directly measure empirical KXMLBKS feed lag, top-of-book depth (Q_max = 25 fill
rate), and second-level adverse selection during 2027 Spring Training & Regular Season.

Invariants:
- Strictly read-only public REST endpoints (zero auth keys, zero order placement).
- ADR-001: Append-only ZSTD-compressed Hive-partitioned Apache Parquet files.
- ADR-021: Writes exclusively inside gitignored data/raw/markets_history/kalshi/live_l1_ticks/.
- Polite rate-limiting: hard floor poll_sec >= 0.5s with exponential 429/503 backoff.
"""

from __future__ import annotations

import argparse
import asyncio
from dataclasses import dataclass
from datetime import datetime, timezone
from email.utils import parsedate_to_datetime
import os
from pathlib import Path
import subprocess
import time
from typing import Any, Mapping, Sequence

import httpx
import pyarrow as pa
import pyarrow.parquet as pq

KALSHI_MARKETS_URL = "https://api.elections.kalshi.com/trade-api/v2/markets"
MLB_SCHEDULE_URL = "https://statsapi.mlb.com/api/v1/schedule"
MLB_LIVE_FEED_URL = "https://statsapi.mlb.com/api/v1.1/game/{game_pk}/feed/live"

MIN_POLL_SEC = 0.5
ALLOWED_REL_OUT_DIR = Path("data/raw/markets_history/kalshi/live_l1_ticks")


class TickLoggerError(Exception):
    """Base exception for live L1 tick logging."""


class PrivacyGuardError(TickLoggerError):
    """Raised when an output path violates ADR-021 raw market storage boundaries."""


@dataclass(frozen=True, slots=True)
class LoggerConfig:
    """Validated runtime configuration for the read-only L1 tick logger."""

    lake_root: Path
    out_dir: Path
    series: tuple[str, ...]
    target_date: str
    poll_sec: float = 1.0
    flush_sec: float = 30.0
    max_ticks: int | None = None
    timeout_sec: float = 8.0
    dry_run: bool = False
    allow_temp_dir: bool = False


KALSHI_L1_SCHEMA = pa.schema(
    [
        ("recv_ts_utc_ms", pa.int64()),
        ("mono_ns", pa.int64()),
        ("rtt_ms", pa.float64()),
        ("http_clock_skew_ms", pa.float64()),
        ("ntp_synced", pa.bool_()),
        ("series", pa.string()),
        ("ticker", pa.string()),
        ("event_ticker", pa.string()),
        ("status", pa.string()),
        ("yes_bid", pa.float64()),
        ("yes_ask", pa.float64()),
        ("yes_bid_size", pa.float64()),
        ("yes_ask_size", pa.float64()),
        ("no_bid", pa.float64()),
        ("no_ask", pa.float64()),
        ("spread", pa.float64()),
        ("last_price", pa.float64()),
        ("volume", pa.float64()),
        ("open_interest", pa.float64()),
    ]
)

MLB_PITCH_SCHEMA = pa.schema(
    [
        ("first_seen_ts_utc_ms", pa.int64()),
        ("mono_ns", pa.int64()),
        ("rtt_ms", pa.float64()),
        ("ntp_synced", pa.bool_()),
        ("game_pk", pa.int64()),
        ("game_date", pa.string()),
        ("at_bat_index", pa.int32()),
        ("pitch_number", pa.int32()),
        ("inning", pa.int32()),
        ("is_top_inning", pa.bool_()),
        ("pitcher_id", pa.int64()),
        ("pitcher_name", pa.string()),
        ("batter_id", pa.int64()),
        ("pitch_start_ts_utc", pa.string()),
        ("pitch_end_ts_utc", pa.string()),
        ("pitch_end_epoch_ms", pa.int64()),
        ("feed_lag_sec", pa.float64()),
        ("call_code", pa.string()),
        ("is_strikeout_event", pa.bool_()),
    ]
)


def resolve_lake_root(explicit: str | None = None) -> Path:
    """Resolve the canonical mlbr data lake root directory dynamically."""
    if explicit:
        return Path(explicit).expanduser().resolve()
    for env_key in ("MLBR_LAKE_ROOT", "MLBR_DATA_PATH"):
        val = os.environ.get(env_key)
        if val:
            return Path(val).expanduser().resolve()
    return Path(__file__).resolve().parents[2]


def validate_output_dir(out_dir: Path, lake_root: Path, allow_temp_dir: bool = False) -> Path:
    """Enforce ADR-021: raw market ticks must live inside gitignored live_l1_ticks/."""
    resolved_out = out_dir.expanduser().resolve()
    if allow_temp_dir:
        return resolved_out
    allowed_root = (lake_root.expanduser().resolve() / ALLOWED_REL_OUT_DIR).resolve()
    if resolved_out != allowed_root and allowed_root not in resolved_out.parents:
        raise PrivacyGuardError(
            f"ADR-021 VIOLATION: out_dir={resolved_out} must be inside {allowed_root}"
        )
    return resolved_out


def validate_config(cfg: LoggerConfig) -> LoggerConfig:
    """Validate runtime bounds (rate limit floor, series list, ADR-021 path)."""
    if cfg.poll_sec < MIN_POLL_SEC:
        raise TickLoggerError(
            f"poll_sec={cfg.poll_sec} violates polite rate-limit floor (>= {MIN_POLL_SEC}s)"
        )
    if cfg.flush_sec <= 0:
        raise TickLoggerError(f"flush_sec must be positive, got {cfg.flush_sec}")
    if not cfg.series:
        raise TickLoggerError("At least one Kalshi series must be specified")
    validate_output_dir(cfg.out_dir, cfg.lake_root, allow_temp_dir=cfg.allow_temp_dir)
    return cfg


def probe_ntp_synced() -> bool | None:
    """Return True if local system clock reports NTP synchronization via timedatectl."""
    try:
        proc = subprocess.run(
            ["timedatectl", "show", "-p", "NTPSynchronized", "--value"],
            capture_output=True,
            text=True,
            timeout=2.0,
            check=False,
        )
        val = proc.stdout.strip().lower()
        if val == "yes":
            return True
        if val == "no":
            return False
    except (OSError, subprocess.SubprocessError):
        return None
    return None


def compute_http_clock_skew_ms(
    date_header: str | None, req_start_ms: int, req_end_ms: int
) -> float | None:
    """Estimate local minus server clock skew (ms) from an HTTP Date header."""
    if not date_header:
        return None
    try:
        srv_dt = parsedate_to_datetime(date_header)
        if srv_dt.tzinfo is None:
            srv_dt = srv_dt.replace(tzinfo=timezone.utc)
        srv_ms = srv_dt.timestamp() * 1000.0
        mid_local_ms = 0.5 * (req_start_ms + req_end_ms)
        return round(mid_local_ms - srv_ms, 2)
    except (TypeError, ValueError):
        return None


def _to_float(val: Any) -> float | None:
    if val is None or val == "":
        return None
    try:
        out = float(val)
        return out if out == out else None
    except (TypeError, ValueError):
        return None


def _parse_kalshi_price(mkt: Mapping[str, Any], dollar_key: str, cent_key: str) -> float | None:
    """Parse Kalshi price in dollars [0, 1], preferring explicit *_dollars fields."""
    d_val = _to_float(mkt.get(dollar_key))
    if d_val is not None:
        return d_val
    c_val = _to_float(mkt.get(cent_key))
    if c_val is None:
        return None
    # Legacy integer cent fields are in [0, 100]; normalize to dollars [0, 1].
    return c_val / 100.0 if c_val > 1.0 or isinstance(mkt.get(cent_key), int) else c_val


def parse_kalshi_l1_markets(
    markets: Sequence[Mapping[str, Any]],
    series: str,
    recv_ts_utc_ms: int,
    mono_ns: int,
    rtt_ms: float,
    http_clock_skew_ms: float | None = None,
    ntp_synced: bool | None = None,
) -> list[dict[str, Any]]:
    """Extract normalized L1 top-of-book records from Kalshi v2 /markets payloads."""
    rows: list[dict[str, Any]] = []
    for mkt in markets:
        ticker = str(mkt.get("ticker") or "").strip()
        if not ticker:
            continue
        yes_bid = _parse_kalshi_price(mkt, "yes_bid_dollars", "yes_bid")
        yes_ask = _parse_kalshi_price(mkt, "yes_ask_dollars", "yes_ask")
        no_bid = _parse_kalshi_price(mkt, "no_bid_dollars", "no_bid")
        no_ask = _parse_kalshi_price(mkt, "no_ask_dollars", "no_ask")
        last_px = _parse_kalshi_price(mkt, "last_price_dollars", "last_price")
        if no_bid is None and yes_ask is not None:
            no_bid = round(1.0 - yes_ask, 4)
        if no_ask is None and yes_bid is not None:
            no_ask = round(1.0 - yes_bid, 4)
        spread = (
            round(yes_ask - yes_bid, 4)
            if (yes_bid is not None and yes_ask is not None)
            else None
        )
        rows.append(
            {
                "recv_ts_utc_ms": int(recv_ts_utc_ms),
                "mono_ns": int(mono_ns),
                "rtt_ms": float(rtt_ms),
                "http_clock_skew_ms": http_clock_skew_ms,
                "ntp_synced": ntp_synced,
                "series": series,
                "ticker": ticker,
                "event_ticker": str(mkt.get("event_ticker") or ""),
                "status": str(mkt.get("status") or ""),
                "yes_bid": yes_bid,
                "yes_ask": yes_ask,
                "yes_bid_size": _to_float(mkt.get("yes_bid_size_fp") or mkt.get("yes_bid_size")),
                "yes_ask_size": _to_float(mkt.get("yes_ask_size_fp") or mkt.get("yes_ask_size")),
                "no_bid": no_bid,
                "no_ask": no_ask,
                "spread": spread,
                "last_price": last_px,
                "volume": _to_float(mkt.get("volume_fp") or mkt.get("volume")),
                "open_interest": _to_float(
                    mkt.get("open_interest_fp") or mkt.get("open_interest")
                ),
            }
        )
    return rows


def _iso_to_epoch_ms(ts_str: str | None) -> int | None:
    if not ts_str:
        return None
    try:
        dt = datetime.fromisoformat(ts_str.replace("Z", "+00:00"))
        if dt.tzinfo is None:
            dt = dt.replace(tzinfo=timezone.utc)
        return int(round(dt.timestamp() * 1000.0))
    except ValueError:
        return None


def parse_mlb_pitch_events(
    feed_payload: Mapping[str, Any],
    game_pk: int,
    game_date: str,
    seen_keys: set[tuple[int, int, int]],
    recv_ts_utc_ms: int,
    mono_ns: int,
    rtt_ms: float,
    ntp_synced: bool | None = None,
) -> list[dict[str, Any]]:
    """Extract newly observed completed pitches and their empirical MLB feed lag."""
    all_plays = (
        feed_payload.get("liveData", {})
        .get("plays", {})
        .get("allPlays", [])
    )
    rows: list[dict[str, Any]] = []
    for play in all_plays:
        about = play.get("about", {})
        matchup = play.get("matchup", {})
        result = play.get("result", {})
        ab_idx = int(about.get("atBatIndex", -1))
        if ab_idx < 0:
            continue
        inning = int(about.get("inning", 0))
        is_top = bool(about.get("isTopInning", False))
        pitcher = matchup.get("pitcher", {}) or {}
        batter = matchup.get("batter", {}) or {}
        pitcher_id = int(pitcher.get("id", 0))
        pitcher_name = str(pitcher.get("fullName") or "")
        batter_id = int(batter.get("id", 0))
        is_k_play = str(result.get("eventType") or "").startswith("strikeout")

        events = play.get("playEvents", []) or []
        pitches = [ev for ev in events if ev.get("isPitch")]
        n_pitches = len(pitches)
        for idx, ev in enumerate(pitches):
            p_num = int(ev.get("pitchNumber") or (idx + 1))
            key = (int(game_pk), ab_idx, p_num)
            if key in seen_keys:
                continue
            start_ts = ev.get("startTime")
            end_ts = ev.get("endTime")
            end_ms = _iso_to_epoch_ms(end_ts)
            if end_ms is None:
                continue
            seen_keys.add(key)
            details = ev.get("details", {}) or {}
            call = details.get("call", {}) or {}
            lag_sec = round((recv_ts_utc_ms - end_ms) / 1000.0, 3)
            rows.append(
                {
                    "first_seen_ts_utc_ms": int(recv_ts_utc_ms),
                    "mono_ns": int(mono_ns),
                    "rtt_ms": float(rtt_ms),
                    "ntp_synced": ntp_synced,
                    "game_pk": int(game_pk),
                    "game_date": game_date,
                    "at_bat_index": ab_idx,
                    "pitch_number": p_num,
                    "inning": inning,
                    "is_top_inning": is_top,
                    "pitcher_id": pitcher_id,
                    "pitcher_name": pitcher_name,
                    "batter_id": batter_id,
                    "pitch_start_ts_utc": str(start_ts or ""),
                    "pitch_end_ts_utc": str(end_ts or ""),
                    "pitch_end_epoch_ms": end_ms,
                    "feed_lag_sec": lag_sec,
                    "call_code": str(call.get("code") or ""),
                    "is_strikeout_event": bool(is_k_play and (idx == n_pitches - 1)),
                }
            )
    return rows


def flush_parquet_batch(
    rows: Sequence[Mapping[str, Any]],
    schema: pa.Schema,
    out_dir: Path,
    subdir: str,
    target_date: str,
    prefix: str,
) -> Path | None:
    """Write a buffered batch to an append-only ZSTD Parquet file (ADR-001)."""
    if not rows:
        return None
    part_dir = out_dir / subdir / f"date={target_date}"
    part_dir.mkdir(parents=True, exist_ok=True)
    ts_ms = int(time.time() * 1000)
    out_path = part_dir / f"{prefix}_{ts_ms}_{time.monotonic_ns() % 100000:05d}.parquet"
    table = pa.Table.from_pylist(list(rows), schema=schema)
    pq.write_table(table, out_path, compression="zstd")
    return out_path


async def fetch_json_timed(
    client: httpx.AsyncClient,
    url: str,
    params: dict[str, Any] | None = None,
    max_retries: int = 2,
) -> tuple[Any, int, int, float, float | None]:
    """Perform a timed GET returning (json, recv_ts_ms, mono_ns, rtt_ms, skew_ms)."""
    for attempt in range(max_retries):
        t0_ms = int(time.time() * 1000)
        m0 = time.monotonic_ns()
        try:
            resp = await client.get(url, params=params)
            m1 = time.monotonic_ns()
            t1_ms = int(time.time() * 1000)
            if resp.status_code in (429, 503) and attempt + 1 < max_retries:
                await asyncio.sleep(1.0 * (2**attempt))
                continue
            resp.raise_for_status()
            rtt_ms = round((m1 - m0) / 1e6, 2)
            skew_ms = compute_http_clock_skew_ms(resp.headers.get("date"), t0_ms, t1_ms)
            return resp.json(), t1_ms, m1, rtt_ms, skew_ms
        except httpx.HTTPError as exc:
            if attempt + 1 < max_retries:
                await asyncio.sleep(0.75 * (2**attempt))
                continue
            raise TickLoggerError(f"HTTP error fetching {url}: {exc}") from exc
    raise TickLoggerError(f"Exhausted retries fetching {url}")


async def discover_live_game_pks(client: httpx.AsyncClient, target_date: str) -> list[int]:
    """Return MLB game_pk values currently in Live status for target_date."""
    payload, _, _, _, _ = await fetch_json_timed(
        client, MLB_SCHEDULE_URL, params={"sportId": 1, "date": target_date}
    )
    live_pks: list[int] = []
    for d_obj in payload.get("dates", []) or []:
        for g in d_obj.get("games", []) or []:
            state = str(g.get("status", {}).get("abstractGameState") or "")
            if state == "Live" and g.get("gamePk") is not None:
                live_pks.append(int(g["gamePk"]))
    return live_pks


async def run_logger(
    cfg: LoggerConfig,
    transport: httpx.AsyncBaseTransport | None = None,
) -> dict[str, Any]:
    """Run the async sub-second polling loop until max_ticks or cancellation."""
    validate_config(cfg)
    ntp_synced = probe_ntp_synced()
    seen_pitches: set[tuple[int, int, int]] = set()
    kalshi_buf: list[dict[str, Any]] = []
    mlb_buf: list[dict[str, Any]] = []
    written_files: list[str] = []
    total_kalshi = 0
    total_pitches = 0
    ticks_done = 0
    last_flush = time.monotonic()

    client_kwargs: dict[str, Any] = {"timeout": cfg.timeout_sec}
    if transport is not None:
        client_kwargs["transport"] = transport

    async with httpx.AsyncClient(**client_kwargs) as client:
        live_pks = await discover_live_game_pks(client, cfg.target_date)
        last_sched_refresh = time.monotonic()

        while cfg.max_ticks is None or ticks_done < cfg.max_ticks:
            tick_start = time.monotonic()

            if tick_start - last_sched_refresh >= 60.0:
                live_pks = await discover_live_game_pks(client, cfg.target_date)
                last_sched_refresh = tick_start

            # Poll Kalshi open markets for each configured series
            for ser in cfg.series:
                data, recv_ms, mono_ns, rtt_ms, skew_ms = await fetch_json_timed(
                    client,
                    KALSHI_MARKETS_URL,
                    params={"series_ticker": ser, "status": "open", "limit": 200},
                )
                rows = parse_kalshi_l1_markets(
                    data.get("markets", []) or [],
                    series=ser,
                    recv_ts_utc_ms=recv_ms,
                    mono_ns=mono_ns,
                    rtt_ms=rtt_ms,
                    http_clock_skew_ms=skew_ms,
                    ntp_synced=ntp_synced,
                )
                kalshi_buf.extend(rows)
                total_kalshi += len(rows)

            # Poll live MLB StatsAPI feeds concurrently
            for gpk in live_pks:
                feed, recv_ms, mono_ns, rtt_ms, _ = await fetch_json_timed(
                    client, MLB_LIVE_FEED_URL.format(game_pk=gpk)
                )
                p_rows = parse_mlb_pitch_events(
                    feed,
                    game_pk=gpk,
                    game_date=cfg.target_date,
                    seen_keys=seen_pitches,
                    recv_ts_utc_ms=recv_ms,
                    mono_ns=mono_ns,
                    rtt_ms=rtt_ms,
                    ntp_synced=ntp_synced,
                )
                mlb_buf.extend(p_rows)
                total_pitches += len(p_rows)

            ticks_done += 1
            now_mono = time.monotonic()
            should_flush = (now_mono - last_flush >= cfg.flush_sec) or (
                cfg.max_ticks is not None and ticks_done >= cfg.max_ticks
            )
            if should_flush and not cfg.dry_run:
                k_path = flush_parquet_batch(
                    kalshi_buf, KALSHI_L1_SCHEMA, cfg.out_dir, "kalshi_l1", cfg.target_date, "l1"
                )
                m_path = flush_parquet_batch(
                    mlb_buf, MLB_PITCH_SCHEMA, cfg.out_dir, "mlb_pitches", cfg.target_date, "pitches"
                )
                if k_path:
                    written_files.append(str(k_path))
                if m_path:
                    written_files.append(str(m_path))
                kalshi_buf.clear()
                mlb_buf.clear()
                last_flush = now_mono

            if cfg.max_ticks is not None and ticks_done >= cfg.max_ticks:
                break
            elapsed = time.monotonic() - tick_start
            if elapsed < cfg.poll_sec:
                await asyncio.sleep(cfg.poll_sec - elapsed)

    return {
        "ticks": ticks_done,
        "live_games": len(live_pks),
        "kalshi_rows": total_kalshi,
        "mlb_pitch_rows": total_pitches,
        "files_written": written_files,
        "ntp_synced": ntp_synced,
        "dry_run": cfg.dry_run,
    }


def parse_args(argv: Sequence[str] | None = None) -> LoggerConfig:
    parser = argparse.ArgumentParser(
        description="Read-only sub-second Kalshi L1 & MLB pitch-end tick logger (EXP-092)."
    )
    parser.add_argument("--lake-root", default=None, help="Canonical mlbr lake root")
    parser.add_argument("--out-dir", default=None, help="Output dir inside live_l1_ticks/")
    parser.add_argument("--series", default="KXMLBKS", help="Comma-separated Kalshi series")
    parser.add_argument(
        "--date",
        default=datetime.now(timezone.utc).strftime("%Y-%m-%d"),
        help="Target MLB schedule date (YYYY-MM-DD)",
    )
    parser.add_argument("--poll-sec", type=float, default=1.0, help="Polling interval (>= 0.5s)")
    parser.add_argument("--flush-sec", type=float, default=30.0, help="Parquet flush interval (s)")
    parser.add_argument("--max-ticks", type=int, default=None, help="Stop after N polling cycles")
    parser.add_argument("--timeout-sec", type=float, default=8.0, help="HTTP request timeout (s)")
    parser.add_argument("--dry-run", action="store_true", help="Poll and parse without writing files")
    parser.add_argument("--allow-temp-dir", action="store_true", help="Test-only temp dir escape")
    ns = parser.parse_args(argv)

    lake = resolve_lake_root(ns.lake_root)
    out_dir = Path(ns.out_dir) if ns.out_dir else (lake / ALLOWED_REL_OUT_DIR)
    series = tuple(s.strip().upper() for s in ns.series.split(",") if s.strip())
    return validate_config(
        LoggerConfig(
            lake_root=lake,
            out_dir=out_dir,
            series=series,
            target_date=ns.date,
            poll_sec=ns.poll_sec,
            flush_sec=ns.flush_sec,
            max_ticks=ns.max_ticks,
            timeout_sec=ns.timeout_sec,
            dry_run=ns.dry_run,
            allow_temp_dir=ns.allow_temp_dir,
        )
    )


def main(argv: Sequence[str] | None = None) -> int:
    cfg = parse_args(argv)
    summary = asyncio.run(run_logger(cfg))
    print(
        f"[log_live_l1_ticks] ticks={summary['ticks']} live_games={summary['live_games']} "
        f"kalshi_rows={summary['kalshi_rows']} mlb_pitches={summary['mlb_pitch_rows']} "
        f"files={len(summary['files_written'])} ntp_synced={summary['ntp_synced']} "
        f"dry_run={summary['dry_run']}"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
