"""Unit tests for the actual-first-pitch-time fetcher (MLB Stats API)."""

from pathlib import Path
import sys

import pyarrow as pa
import pyarrow.parquet as pq
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "R" / "ingest"))
import fetch_first_pitch as ffp


def _payload(game_pk: int, first_pitch: str | None) -> dict:
    info = {"firstPitch": first_pitch} if first_pitch else {}
    return {
        "gamePk": game_pk,
        "gameData": {"datetime": {"dateTime": "2026-03-26T00:05:00Z"}, "gameInfo": info},
    }


def _schedule(path: Path, rows: list[tuple[int, str, str]]) -> None:
    pq.write_table(
        pa.table(
            {
                "game_pk": [r[0] for r in rows],
                "game_type": [r[1] for r in rows],
                "status_detailed_state": [r[2] for r in rows],
            }
        ),
        path,
    )


def test_row_keeps_both_times_and_the_reply() -> None:
    row = ffp.parse_row(7, _payload(7, "2026-03-26T00:25:00.000Z"))
    assert row["game_pk"] == 7
    assert row["first_pitch_utc"] == "2026-03-26T00:25:00.000Z"
    assert row["scheduled_utc"] == "2026-03-26T00:05:00Z"
    assert '"firstPitch"' in row["response_json"]


def test_missing_first_pitch_is_recorded_as_null() -> None:
    assert ffp.parse_row(7, _payload(7, None))["first_pitch_utc"] is None


def test_reply_for_another_game_is_rejected() -> None:
    with pytest.raises(ValueError, match="game 8"):
        ffp.parse_row(8, _payload(7, None))


def test_only_played_non_spring_games_are_fetched(tmp_path: Path) -> None:
    schedule = tmp_path / "schedule-2026.parquet"
    _schedule(
        schedule,
        [
            (3, "R", "Final"),
            (1, "R", "Postponed"),
            (1, "R", "Final"),
            (2, "R", "Cancelled"),
            (4, "S", "Final"),
            (5, "W", "Completed Early"),
            (6, "R", "Scheduled"),
        ],
    )
    assert ffp.games_to_fetch(schedule) == [1, 3, 5]


def test_saved_once_and_never_overwritten(tmp_path: Path) -> None:
    out = tmp_path / "first_pitch-2026.parquet"
    rows = ffp.fetch_all([2, 1], lambda pk: _payload(pk, "2026-03-26T00:25:00.000Z"))
    ffp.write_once(rows, out)
    assert pq.read_table(out).column("game_pk").to_pylist() == [1, 2]
    with pytest.raises(FileExistsError):
        ffp.write_once(rows, out)


def test_a_failed_game_stops_the_run_before_anything_is_saved() -> None:
    def get(pk: int) -> dict:
        if pk == 2:
            raise OSError("source went away")
        return _payload(pk, None)

    with pytest.raises(RuntimeError, match="1 of 2 games failed.*2"):
        ffp.fetch_all([1, 2], get)
