"""Unit and Silver-parity tests for pure-ONNX real-time PitchNet v2.1 live scorer."""
from __future__ import annotations

import csv
import subprocess
import sys
from pathlib import Path

import duckdb
import pytest

REPO_ROOT = Path(__file__).resolve().parents[1]
ONNX_PATH = REPO_ROOT / "models" / "pitchnet_v21.onnx"
META_PATH = REPO_ROOT / "models" / "pitchnet_v21_meta.json"

sys.path.insert(0, str(REPO_ROOT / "python"))
from pitchnet.score_live_v21 import (
    CHECKPOINT_FIELDS_V21,
    normalize_live_feed_rows,
    score_live_v21_rows,
)


def test_zero_torch_dependency() -> None:
    """Importing and running score_live_v21 must never import PyTorch."""
    cmd = [
        sys.executable,
        "-c",
        (
            "import sys; sys.path.insert(0, 'python'); "
            "import pitchnet.score_live_v21 as s; "
            "assert 'torch' not in sys.modules, 'torch was imported!'"
        ),
    ]
    res = subprocess.run(cmd, cwd=REPO_ROOT, capture_output=True, text=True, check=False)
    assert res.returncode == 0, res.stderr


def test_normalize_live_feed_rows_prepitch_count_and_pfx() -> None:
    raw = [
        {"game_pk": 100, "at_bat_index": 1, "pitch_number": 1, "call_code": "B", "balls": 1, "strikes": 0, "pfx_x": 0.0, "pfx_z": 10.0},
        {"game_pk": 100, "at_bat_index": 1, "pitch_number": 2, "call_code": "S", "balls": 1, "strikes": 1, "pfx_x": -5.0, "pfx_z": 5.0},
        {"game_pk": 100, "at_bat_index": 2, "pitch_number": 1, "call_code": "C", "balls": 0, "strikes": 1, "pfx_x": 2.0, "pfx_z": 0.0},
    ]
    norm = normalize_live_feed_rows(raw)
    assert (norm[0]["balls"], norm[0]["strikes"]) == (0, 0)
    assert (norm[1]["balls"], norm[1]["strikes"]) == (1, 0)
    assert (norm[2]["balls"], norm[2]["strikes"]) == (0, 0)
    assert abs(norm[0]["pfx_z"] - (0.1444 * 10.0 - 0.019)) < 1e-6
    assert abs(norm[1]["pfx_x"] - (0.1405 * -5.0 + 0.025)) < 1e-6


def test_score_live_v21_synthetic_and_cli_roundtrip(tmp_path: Path) -> None:
    assert ONNX_PATH.exists() and META_PATH.exists()
    rows = []
    pnum = 0
    for inn in (1, 2):
        for ab in range(1, 4):
            for k in (1, 2):
                pnum += 1
                rows.append({
                    "game_pk": 999001,
                    "pitcher_id": 605151,
                    "half_inning": "top",
                    "inning": inn,
                    "at_bat_index": (inn - 1) * 3 + ab,
                    "pitch_number": k,
                    "call_code": "S" if k == 1 else "B",
                    "balls": 0 if k == 1 else 1,
                    "strikes": 1 if k == 1 else 1,
                    "outs_before": ab - 1,
                    "pitch_type": "FF" if k == 1 else "SL",
                    "p_throws": "R",
                    "stand": "L" if ab % 2 == 0 else "R",
                    "start_speed": 95.5 if k == 1 else 86.0,
                    "spin_rate": 2400.0 if k == 1 else 2650.0,
                    "spin_direction": 210.0 if k == 1 else 60.0,
                    "pfx_x": -5.0 if k == 1 else 6.0,
                    "pfx_z": 11.0 if k == 1 else 1.5,
                    "rel_x": -1.8,
                    "rel_z": 5.9,
                    "extension": 6.5,
                    "plate_x": 0.2 if k == 1 else 0.7,
                    "plate_z": 2.6 if k == 1 else 1.9,
                    "sz_top": 3.4,
                    "sz_bot": 1.6,
                })

    out = score_live_v21_rows(rows, ONNX_PATH, META_PATH, max_inning=5)
    assert len(out) == 2
    assert list(out[0].keys()) == CHECKPOINT_FIELDS_V21
    assert out[0]["pn21_n_cum"] == 6
    assert out[1]["pn21_n_cum"] == 12
    assert 0.0 < out[0]["pn21_csw_cum"] < 2.0
    assert 0.0 < out[0]["pn21_csw_marginal_cum"] <= 1.0
    assert 0.0 < out[0]["pn21_ewoba_cum"] < 2.08
    assert out[0]["pn21_ent_cum"] > 0.0
    assert out[0]["pn21_csw_delta_inn"] == 0.0

    # Causal truncation invariance (review B-P2-9): scoring rows up to inning 1 must equal full-outing inning-1 checkpoint
    inn1_only = score_live_v21_rows([r for r in rows if r["inning"] == 1], ONNX_PATH, META_PATH, max_inning=5)
    assert len(inn1_only) == 1
    assert abs(inn1_only[0]["pn21_csw_cum"] - out[0]["pn21_csw_cum"]) < 1e-5
    assert abs(inn1_only[0]["pn21_csw_marginal_cum"] - out[0]["pn21_csw_marginal_cum"]) < 1e-5
    assert abs(inn1_only[0]["pn21_whiff_cum"] - out[0]["pn21_whiff_cum"]) < 1e-5
    assert abs(inn1_only[0]["pn21_k_cum"] - out[0]["pn21_k_cum"]) < 1e-5
    assert abs(inn1_only[0]["pn21_ewoba_cum"] - out[0]["pn21_ewoba_cum"]) < 1e-5

    # CLI round-trip
    in_csv = tmp_path / "in.csv"
    out_csv = tmp_path / "out.csv"
    with in_csv.open("w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=list(rows[0].keys()))
        w.writeheader()
        w.writerows(rows)

    res = subprocess.run(
        [
            sys.executable,
            "-m",
            "python.pitchnet.score_live_v21",
            "--input",
            str(in_csv),
            "--output",
            str(out_csv),
            "--onnx",
            str(ONNX_PATH),
            "--meta",
            str(META_PATH),
            "--max-inning",
            "5",
        ],
        cwd=REPO_ROOT,
        capture_output=True,
        text=True,
        check=False,
    )
    assert res.returncode == 0, res.stderr
    with out_csv.open("r", encoding="utf-8", newline="") as fh:
        cli_rows = list(csv.DictReader(fh))
    assert len(cli_rows) == 2
    assert abs(float(cli_rows[1]["pn21_csw_cum"]) - out[1]["pn21_csw_cum"]) < 1e-6


def test_silver_v21_numerical_parity_on_real_2026_outing() -> None:
    """Verify exact numerical parity (<1e-4) vs materialized Silver v_statcast_pitchnet_v21."""
    silver_glob = REPO_ROOT / "data/features/statcast_pitchnet_v21/game_year=2026/*.parquet"
    raw_glob = REPO_ROOT / "data/raw/statcast/statcast-2026*.parquet"
    if not list(silver_glob.parent.glob("*.parquet")):
        pytest.skip("Silver 2026 statcast_pitchnet_v21 not present.")

    con = duckdb.connect()
    # Pick one clean 2026 outing with <= 128 pitches and join prior-year batter priors
    sample_key = con.execute(f"""
        SELECT game_pk, pitcher
        FROM read_parquet('{silver_glob}')
        WHERE game_type = 'R'
        GROUP BY game_pk, pitcher
        HAVING COUNT(*) BETWEEN 60 AND 95
        ORDER BY game_pk, pitcher
        LIMIT 1
    """).fetchone()
    assert sample_key is not None
    gpk, pid = int(sample_key[0]), int(sample_key[1])

    q = con.execute(f"""
        WITH bio_lag AS (
          SELECT
            CAST(batter AS BIGINT) AS batter_id,
            CAST((SUM(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN TRY_CAST(bat_speed AS DOUBLE) END) + 30.0 * 71.5) /
                 (COUNT(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN 1 END) + 30.0) AS FLOAT) AS bat_speed_prior,
            CAST((SUM(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN TRY_CAST(swing_length AS DOUBLE) END) + 30.0 * 7.3) /
                 (COUNT(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN 1 END) + 30.0) AS FLOAT) AS swing_length_prior,
            CAST((SUM(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) IS NOT NULL THEN TRY_CAST(launch_speed AS DOUBLE) END) + 30.0 * 88.5) /
                 (COUNT(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) IS NOT NULL THEN 1 END) + 30.0) AS FLOAT) AS ev_prior,
            CAST((SUM(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) >= 95.0 THEN 1.0 ELSE 0.0 END) + 30.0 * 0.38) /
                 (COUNT(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) IS NOT NULL THEN 1 END) + 30.0) AS FLOAT) AS hardhit_prior
          FROM read_parquet('{REPO_ROOT}/data/raw/statcast/statcast-2025*.parquet', union_by_name=true)
          WHERE game_year = 2025 AND game_type = 'R'
          GROUP BY 1
        )
        SELECT
          CAST(s.game_pk AS BIGINT) AS game_pk,
          CAST(s.pitcher AS BIGINT) AS pitcher,
          s.inning_topbot, CAST(s.inning AS INTEGER) AS inning,
          CAST(s.at_bat_number AS INTEGER) AS at_bat_number,
          CAST(s.pitch_number AS INTEGER) AS pitch_number,
          s.release_speed, s.release_spin_rate, s.spin_axis,
          s.pfx_x, s.pfx_z, s.release_pos_x, s.release_pos_z, s.release_extension,
          s.plate_x, s.plate_z, s.sz_top, s.sz_bot,
          s.vx0, s.vy0, s.vz0, s.ax, s.ay, s.az,
          s.pitch_type, s.p_throws, s.stand, s.balls, s.strikes, s.outs_when_up,
          s.on_1b, s.on_2b, s.on_3b,
          COALESCE(b.bat_speed_prior, 71.5) AS bat_speed_prior,
          COALESCE(b.swing_length_prior, 7.3) AS swing_length_prior,
          COALESCE(b.ev_prior, 88.5) AS ev_prior,
          COALESCE(b.hardhit_prior, 0.38) AS hardhit_prior,
          p.pn21_p_cs + p.pn21_p_whiff AS silver_csw,
          p.pn21_p_swing * p.pn21_p_whiff + (1.0 - p.pn21_p_swing) * p.pn21_p_cs AS silver_csw_marg,
          p.pn21_p_whiff AS silver_whiff,
          p.pn21_p_k AS silver_k,
          p.pn21_ewoba_bip AS silver_ewoba,
          p.pn21_next_entropy AS silver_ent
        FROM read_parquet('{raw_glob}', union_by_name=true) s
        INNER JOIN read_parquet('{silver_glob}') p
          ON CAST(s.game_pk AS BIGINT) = p.game_pk
         AND CAST(s.at_bat_number AS INTEGER) = p.at_bat_number
         AND CAST(s.pitch_number AS INTEGER) = p.pitch_number
        LEFT JOIN bio_lag b ON CAST(s.batter AS BIGINT) = b.batter_id
        WHERE CAST(s.game_pk AS BIGINT) = {gpk} AND CAST(s.pitcher AS BIGINT) = {pid}
        ORDER BY at_bat_number, pitch_number
    """)
    cols = [d[0] for d in q.description]
    raw_rows = [dict(zip(cols, r)) for r in q.fetchall()]
    con.close()

    live_ckpts = score_live_v21_rows(raw_rows, ONNX_PATH, META_PATH, max_inning=5)
    assert len(live_ckpts) >= 1

    # Compare final checkpoint (highest inning <= 5) against Silver cumulative averages
    last_ckpt = live_ckpts[-1]
    inn_cap = last_ckpt["inning"]
    sub = [r for r in raw_rows if r["inning"] <= inn_cap]
    assert last_ckpt["pn21_n_cum"] == len(sub)
    silver_csw = sum(r["silver_csw"] for r in sub) / len(sub)
    # ADR-074: the K-prop model reads the marginal, so live and Silver must agree on it.
    silver_csw_m = sum(r["silver_csw_marg"] for r in sub) / len(sub)
    silver_wh = sum(r["silver_whiff"] for r in sub) / len(sub)
    silver_k = sum(r["silver_k"] for r in sub) / len(sub)
    silver_ew = sum(r["silver_ewoba"] for r in sub) / len(sub)
    silver_ent = sum(r["silver_ent"] for r in sub) / len(sub)

    assert abs(last_ckpt["pn21_csw_cum"] - silver_csw) < 1e-4
    assert abs(last_ckpt["pn21_csw_marginal_cum"] - silver_csw_m) < 1e-4
    assert abs(last_ckpt["pn21_whiff_cum"] - silver_wh) < 1e-4
    assert abs(last_ckpt["pn21_k_cum"] - silver_k) < 1e-4
    assert abs(last_ckpt["pn21_ewoba_cum"] - silver_ew) < 1e-4
    assert abs(last_ckpt["pn21_ent_cum"] - silver_ent) < 1e-4
