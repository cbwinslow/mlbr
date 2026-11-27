#!/usr/bin/env python3
"""Actual first-pitch times for one season, from the public MLB Stats API.

Writes ``data/raw/mlbmeta/first_pitch-<season>.parquet`` (one row per played,
non-spring game) once; delete that file to refresh it. Run from the lake root:
``python3 R/ingest/fetch_first_pitch.py 2026``.
"""

from __future__ import annotations

import argparse
from collections.abc import Callable, Sequence
from concurrent.futures import ThreadPoolExecutor, as_completed
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import time
import urllib.request

import pyarrow as pa
import pyarrow.compute as pc
import pyarrow.parquet as pq

FEED_URL = (
    "https://statsapi.mlb.com/api/v1.1/game/{game_pk}/feed/live"
    "?fields=gamePk,gameData,gameInfo,firstPitch,datetime,dateTime"
)
GAME_TYPES = ("R", "F", "D", "L", "W")
PLAYED_STATES = ("Final", "Game Over", "Completed Early")
SCHEMA = pa.schema(
    [
        ("game_pk", pa.int64()),
        ("first_pitch_utc", pa.string()),
        ("scheduled_utc", pa.string()),
        ("fetched_at", pa.string()),
        ("response_json", pa.string()),
    ]
)


def games_to_fetch(schedule: Path) -> list[int]:
    """Played regular-season and postseason games in a season's schedule file."""
    table = pq.read_table(schedule, columns=["game_pk", "game_type", "status_detailed_state"])
    keep = [
        row["game_pk"]
        for row in table.to_pylist()
        if row["game_type"] in GAME_TYPES
        and str(row["status_detailed_state"]).startswith(PLAYED_STATES)
    ]
    return sorted({int(game_pk) for game_pk in keep})


def parse_row(game_pk: int, payload: dict) -> dict:
    if payload.get("gamePk") != game_pk:
        raise ValueError(f"asked for game {game_pk}, got {payload.get('gamePk')}")
    data = payload.get("gameData") or {}
    return {
        "game_pk": game_pk,
        "first_pitch_utc": (data.get("gameInfo") or {}).get("firstPitch"),
        "scheduled_utc": (data.get("datetime") or {}).get("dateTime"),
        "fetched_at": datetime.now(timezone.utc).isoformat(timespec="seconds"),
        "response_json": json.dumps(payload, separators=(",", ":"), sort_keys=True),
    }


def get_feed(game_pk: int, attempts: int = 4) -> dict:
    request = urllib.request.Request(
        FEED_URL.format(game_pk=game_pk), headers={"User-Agent": "research-client"}
    )
    for attempt in range(attempts):
        try:
            with urllib.request.urlopen(request, timeout=30) as response:
                payload = json.load(response)
            time.sleep(0.2)
            return payload
        except (OSError, ValueError):
            if attempt + 1 == attempts:
                raise
            time.sleep(2**attempt)
    raise AssertionError("unreachable")


def fetch_all(
    game_pks: Sequence[int], get: Callable[[int], dict] = get_feed, workers: int = 4
) -> list[dict]:
    """Every game's row, ordered by ``game_pk``. Raises if any game failed."""
    rows: list[dict] = []
    failed: list[int] = []
    with ThreadPoolExecutor(max_workers=workers) as pool:
        futures = {pool.submit(lambda pk: parse_row(pk, get(pk)), pk): pk for pk in game_pks}
        for future in as_completed(futures):
            try:
                rows.append(future.result())
            except (OSError, ValueError):
                failed.append(futures[future])
    if failed:
        raise RuntimeError(
            f"{len(failed)} of {len(game_pks)} games failed, nothing saved: "
            f"{sorted(failed)[:20]}"
        )
    return sorted(rows, key=lambda row: row["game_pk"])


def write_once(rows: list[dict], out: Path) -> None:
    if out.exists():
        raise FileExistsError(f"{out} exists; raw data is never overwritten")
    out.parent.mkdir(parents=True, exist_ok=True)
    partial = out.with_suffix(".partial")
    pq.write_table(pa.Table.from_pylist(rows, schema=SCHEMA), partial, compression="zstd")
    os.replace(partial, out)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("season", type=int)
    parser.add_argument("--lake", type=Path, default=Path.cwd())
    args = parser.parse_args()
    meta = args.lake / "data" / "raw" / "mlbmeta"
    out = meta / f"first_pitch-{args.season}.parquet"
    if out.exists():
        print(f"{out} already exists; nothing to do")
        return
    games = games_to_fetch(meta / f"schedule-{args.season}.parquet")
    if not games:
        raise SystemExit("no played games in the schedule file")
    print(f"fetching {len(games)} games")
    write_once(fetch_all(games), out)
    saved = pq.read_table(out, columns=["first_pitch_utc"]).column(0)
    print(f"saved {len(saved)} games to {out}; with a first-pitch time: "
          f"{len(saved) - pc.sum(pc.is_null(saved)).as_py()}")


if __name__ == "__main__":
    main()
