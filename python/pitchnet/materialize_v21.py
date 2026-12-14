#!/usr/bin/env python3
"""Materialize Silver Tier `data/features/statcast_pitchnet_v21/` using pure
ONNXRuntime + DuckDB + NumPy (zero PyTorch dependency at inference time).

Enforces ADR-001 Parquet invariants:
  - Composite key: (game_pk, at_bat_number, pitch_number)
  - Hive-partitioned by `game_year` (2020-2026)
  - ZSTD compression, ROW_GROUP_SIZE = 100000
  - Sorted within each partition by (pitcher, game_date, game_pk, at_bat_number, pitch_number)
  - Strict split & provenance tags: pn_split ('train'/'val'/'test'), model_version, model_sha256

Usage:
  python3 python/pitchnet/materialize_v21.py --smoke
  python3 python/pitchnet/materialize_v21.py --full
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import sys
import tempfile
import time
from pathlib import Path

import duckdb
import numpy as np
import onnxruntime as ort

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from pitchnet.model import CAT_CARDINALITIES, PT_MAP, pitchnet_split
from pitchnet.model_v21 import BIP_WOBA_WEIGHTS, NUM_FEATURES_V21


def sigmoid_np(x: np.ndarray) -> np.ndarray:
    x_c = np.clip(x, -30.0, 30.0)
    return 1.0 / (1.0 + np.exp(-x_c))


def softmax_np(x: np.ndarray) -> np.ndarray:
    x_shift = x - np.max(x, axis=-1, keepdims=True)
    ex = np.exp(np.clip(x_shift, -30.0, 0.0))
    return ex / np.sum(ex, axis=-1, keepdims=True)


def build_outing_slices(game_pk: np.ndarray, pitcher_id: np.ndarray, max_len: int = 128) -> list[tuple[int, int]]:
    change = np.empty(len(game_pk), dtype=bool)
    change[0] = True
    change[1:] = (game_pk[1:] != game_pk[:-1]) | (pitcher_id[1:] != pitcher_id[:-1])
    starts = np.flatnonzero(change)
    ends = np.append(starts[1:], len(game_pk))
    slices: list[tuple[int, int]] = []
    for s, e in zip(starts, ends):
        pos = int(s)
        e_int = int(e)
        while pos < e_int:
            nxt = min(pos + max_len, e_int)
            slices.append((pos, nxt))
            pos = nxt
    return slices


def load_year_pitches(con: duckdb.DuckDBPyConnection, lake_root: str, year: int, smoke: bool) -> dict[str, np.ndarray]:
    pt_case = " ".join([f"WHEN s.pitch_type = '{pt}' THEN {idx}" for pt, idx in PT_MAP.items()])
    smoke_filter = "AND MOD(CAST(s.game_pk AS BIGINT), 25) = 0" if smoke else ""
    sql = f"""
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
      FROM read_parquet('{lake_root}/data/raw/statcast/statcast-202*.parquet', union_by_name=true)
      WHERE game_year = {year - 1} AND game_type = 'R'
      GROUP BY 1
    ),
    base AS (
      SELECT
        CAST(s.game_pk AS BIGINT) AS game_pk,
        CAST(s.game_date AS VARCHAR) AS game_date,
        CAST(s.game_type AS VARCHAR) AS game_type,
        CAST(s.pitcher AS BIGINT) AS pitcher,
        CAST(s.at_bat_number AS INTEGER) AS at_bat_number,
        CAST(s.pitch_number AS INTEGER) AS pitch_number,
        CAST(s.release_speed AS FLOAT) AS release_speed,
        COALESCE(CAST(s.release_spin_rate AS FLOAT), 2250.0) AS release_spin_rate,
        CAST(SIN(RADIANS(COALESCE(CAST(s.spin_axis AS DOUBLE), 180.0))) AS FLOAT) AS spin_sin,
        CAST(COS(RADIANS(COALESCE(CAST(s.spin_axis AS DOUBLE), 180.0))) AS FLOAT) AS spin_cos,
        CAST(s.pfx_x AS FLOAT) AS pfx_x,
        CAST(s.pfx_z AS FLOAT) AS pfx_z,
        COALESCE(CAST(s.release_pos_x AS FLOAT), 0.0) AS release_pos_x,
        COALESCE(CAST(s.release_pos_z AS FLOAT), 5.8) AS release_pos_z,
        COALESCE(CAST(s.release_extension AS FLOAT), 6.3) AS release_extension,
        CAST(s.plate_x AS FLOAT) AS plate_x,
        CAST(s.plate_z AS FLOAT) AS plate_z,
        CAST((CAST(s.plate_z AS DOUBLE) - COALESCE(CAST(s.sz_bot AS DOUBLE), 1.55)) /
          GREATEST(COALESCE(CAST(s.sz_top AS DOUBLE), 3.40) - COALESCE(CAST(s.sz_bot AS DOUBLE), 1.55), 0.8) AS FLOAT) AS plate_z_rel,
        COALESCE(CAST(s.vx0 AS FLOAT), 0.0) AS vx0,
        COALESCE(CAST(s.vy0 AS FLOAT), -130.0) AS vy0,
        COALESCE(CAST(s.vz0 AS FLOAT), -5.0) AS vz0,
        COALESCE(CAST(s.ax AS FLOAT), 0.0) AS ax,
        COALESCE(CAST(s.ay AS FLOAT), 28.0) AS ay,
        COALESCE(CAST(s.az AS FLOAT), -20.0) AS az,
        COALESCE(b.bat_speed_prior, 71.5) AS bat_speed_prior,
        COALESCE(b.swing_length_prior, 7.3) AS swing_length_prior,
        COALESCE(b.ev_prior, 88.5) AS ev_prior,
        COALESCE(b.hardhit_prior, 0.38) AS hardhit_prior,
        CASE {pt_case} ELSE 0 END AS pitch_type_idx,
        CASE WHEN s.p_throws = 'R' THEN 1 WHEN s.p_throws = 'L' THEN 2 ELSE 0 END AS p_throws_idx,
        CASE WHEN s.stand = 'R' THEN 1 WHEN s.stand = 'L' THEN 2 ELSE 0 END AS stand_idx,
        LEAST(GREATEST(COALESCE(CAST(s.balls AS INTEGER), 0), 0), 4) AS balls_idx,
        LEAST(GREATEST(COALESCE(CAST(s.strikes AS INTEGER), 0), 0), 3) AS strikes_idx,
        LEAST(GREATEST(COALESCE(CAST(s.outs_when_up AS INTEGER), 0), 0), 3) AS outs_idx,
        (CASE WHEN s.on_1b IS NOT NULL THEN 1 ELSE 0 END) +
        (CASE WHEN s.on_2b IS NOT NULL THEN 2 ELSE 0 END) +
        (CASE WHEN s.on_3b IS NOT NULL THEN 4 ELSE 0 END) AS base_state_idx,
        LEAST(GREATEST(COALESCE(CAST(s.inning AS INTEGER), 1), 1), 10) AS inning_idx
      FROM read_parquet('{lake_root}/data/raw/statcast/statcast-{year}*.parquet', union_by_name=true) s
      LEFT JOIN bio_lag b ON CAST(s.batter AS BIGINT) = b.batter_id
      WHERE s.game_year = {year}
        AND s.game_type = 'R'
        AND s.release_speed IS NOT NULL
        AND s.pfx_x IS NOT NULL
        AND s.pfx_z IS NOT NULL
        AND s.plate_x IS NOT NULL
        AND s.plate_z IS NOT NULL
        AND s.description IS NOT NULL
        AND s.description NOT IN ('automatic_ball', 'automatic_strike', 'pitchout')
        {smoke_filter}
    ),
    seq AS (
      SELECT
        *,
        CAST(COALESCE(release_speed - LAG(release_speed) OVER w, 0.0) AS FLOAT) AS delta_velo,
        CAST(COALESCE(pfx_x - LAG(pfx_x) OVER w, 0.0) AS FLOAT) AS delta_pfx_x,
        CAST(COALESCE(pfx_z - LAG(pfx_z) OVER w, 0.0) AS FLOAT) AS delta_pfx_z,
        CAST(COALESCE(plate_x - LAG(plate_x) OVER w, 0.0) AS FLOAT) AS delta_plate_x,
        CAST(COALESCE(plate_z - LAG(plate_z) OVER w, 0.0) AS FLOAT) AS delta_plate_z,
        CAST(COALESCE(release_pos_x - LAG(release_pos_x) OVER w, 0.0) AS FLOAT) AS delta_rel_x,
        CAST(COALESCE(release_pos_z - LAG(release_pos_z) OVER w, 0.0) AS FLOAT) AS delta_rel_z,
        CAST(CASE WHEN pitch_type_idx = LAG(pitch_type_idx) OVER w THEN 1.0 ELSE 0.0 END AS FLOAT) AS same_pitch_type_prev,
        CAST(ROW_NUMBER() OVER w / 100.0 AS FLOAT) AS pitch_num_game_norm,
        CAST(LEAST(pitch_number, 12) / 12.0 AS FLOAT) AS pitch_num_pa_norm,
        CAST(COALESCE(LEAD(balls_idx) OVER w, 0) / 3.0 AS FLOAT) AS next_balls_norm,
        CAST(COALESCE(LEAD(strikes_idx) OVER w, 0) / 2.0 AS FLOAT) AS next_strikes_norm,
        CAST(CASE WHEN LEAD(at_bat_number) OVER w = at_bat_number THEN 1.0 ELSE 0.0 END AS FLOAT) AS next_same_pa
      FROM base
      WINDOW w AS (PARTITION BY game_pk, pitcher ORDER BY at_bat_number ASC, pitch_number ASC)
    )
    SELECT * FROM seq
    ORDER BY game_pk, pitcher, at_bat_number, pitch_number
    """
    return con.execute(sql).fetchnumpy()


def score_year_onnx(
    sess: ort.InferenceSession,
    cols: dict[str, np.ndarray],
    mu: np.ndarray,
    sd: np.ndarray,
    batch_size: int = 256,
) -> dict[str, np.ndarray]:
    n = len(cols["game_pk"])
    x_num = np.column_stack([cols[f].astype(np.float32) for f in NUM_FEATURES_V21])
    x_num = np.clip((np.nan_to_num(x_num, nan=0.0, posinf=0.0, neginf=0.0) - mu) / sd, -8.0, 8.0).astype(np.float32)
    cat_names = list(CAT_CARDINALITIES.keys())
    x_cat = np.column_stack([cols[c].astype(np.int64) for c in cat_names])
    next_ctx = np.column_stack([
        cols["next_balls_norm"].astype(np.float32),
        cols["next_strikes_norm"].astype(np.float32),
        cols["next_same_pa"].astype(np.float32),
    ])

    slices = build_outing_slices(cols["game_pk"], cols["pitcher"], max_len=128)
    slices_sorted = sorted(slices, key=lambda x: x[1] - x[0])

    out_bin = np.empty((n, 5), dtype=np.float32)
    out_bip = np.empty((n, 4), dtype=np.float32)
    out_ent = np.empty(n, dtype=np.float32)
    out_top1 = np.empty(n, dtype=np.float32)

    for b_start in range(0, len(slices_sorted), batch_size):
        batch = slices_sorted[b_start:b_start + batch_size]
        bsz = len(batch)
        max_l = max(e - s for s, e in batch)
        bn = np.zeros((bsz, max_l, x_num.shape[1]), dtype=np.float32)
        bc = np.zeros((bsz, max_l, x_cat.shape[1]), dtype=np.int64)
        bx = np.zeros((bsz, max_l, 3), dtype=np.float32)
        for i, (s, e) in enumerate(batch):
            L = e - s
            bn[i, :L] = x_num[s:e]
            bc[i, :L] = x_cat[s:e]
            bx[i, :L] = next_ctx[s:e]

        bl, bipl, nxtl = sess.run(None, {"x_num": bn, "x_cat": bc, "next_ctx": bx})
        pb = sigmoid_np(bl)
        pbip = softmax_np(bipl)
        pnxt = softmax_np(nxtl)
        ent = -np.sum(pnxt * np.log(np.clip(pnxt, 1e-9, 1.0)), axis=-1)
        top1 = np.max(pnxt, axis=-1)

        for i, (s, e) in enumerate(batch):
            L = e - s
            out_bin[s:e] = pb[i, :L]
            out_bip[s:e] = pbip[i, :L]
            out_ent[s:e] = ent[i, :L]
            out_top1[s:e] = top1[i, :L]

    w_vec = np.array(BIP_WOBA_WEIGHTS, dtype=np.float32)
    ewoba = (out_bip @ w_vec).astype(np.float32)

    return {
        "game_pk": cols["game_pk"].astype(np.int64),
        "at_bat_number": cols["at_bat_number"].astype(np.int32),
        "pitch_number": cols["pitch_number"].astype(np.int32),
        "pitcher": cols["pitcher"].astype(np.int64),
        "game_date": cols["game_date"],
        "game_type": cols["game_type"],
        "pn21_p_swing": out_bin[:, 0],
        "pn21_p_whiff": out_bin[:, 1],
        "pn21_p_cs": out_bin[:, 2],
        "pn21_p_k": out_bin[:, 3],
        "pn21_p_in_play": out_bin[:, 4],
        "pn21_p_bip_out": out_bip[:, 0],
        "pn21_p_bip_1b": out_bip[:, 1],
        "pn21_p_bip_xbh": out_bip[:, 2],
        "pn21_p_bip_hr": out_bip[:, 3],
        "pn21_ewoba_bip": ewoba,
        "pn21_next_entropy": out_ent,
        "pn21_next_top1_p": out_top1,
    }


def write_sorted_adr001_parquet(
    con: duckdb.DuckDBPyConnection,
    scored: dict[str, np.ndarray],
    out_file: Path,
    pn_split: str,
    model_version: str,
    model_sha256: str,
) -> None:
    """Write ADR-001 ZSTD Parquet sorted by (pitcher, game_date, game_pk, at_bat_number, pitch_number)."""
    out_file.parent.mkdir(parents=True, exist_ok=True)
    n = len(scored["game_pk"])
    # Sort strictly per ADR-001 using numpy lexsort (zero pandas/pyarrow.array)
    order = np.lexsort((
        scored["pitch_number"],
        scored["at_bat_number"],
        scored["game_pk"],
        scored["game_date"],
        scored["pitcher"],
    ))
    with tempfile.NamedTemporaryFile(mode="w", suffix=".csv", delete=False) as tf:
        tmp_csv = Path(tf.name)
        tf.write(
            "game_pk,at_bat_number,pitch_number,pitcher,game_date,game_type,"
            "pn21_p_swing,pn21_p_whiff,pn21_p_cs,pn21_p_k,pn21_p_in_play,"
            "pn21_p_bip_out,pn21_p_bip_1b,pn21_p_bip_xbh,pn21_p_bip_hr,"
            "pn21_ewoba_bip,pn21_next_entropy,pn21_next_top1_p,"
            "pn_split,model_version,model_sha256\n"
        )
        gpk = scored["game_pk"][order]
        ab = scored["at_bat_number"][order]
        pn = scored["pitch_number"][order]
        pit = scored["pitcher"][order]
        gdt = scored["game_date"][order]
        gtp = scored["game_type"][order]
        f0 = scored["pn21_p_swing"][order]
        f1 = scored["pn21_p_whiff"][order]
        f2 = scored["pn21_p_cs"][order]
        f3 = scored["pn21_p_k"][order]
        f4 = scored["pn21_p_in_play"][order]
        f5 = scored["pn21_p_bip_out"][order]
        f6 = scored["pn21_p_bip_1b"][order]
        f7 = scored["pn21_p_bip_xbh"][order]
        f8 = scored["pn21_p_bip_hr"][order]
        f9 = scored["pn21_ewoba_bip"][order]
        f10 = scored["pn21_next_entropy"][order]
        f11 = scored["pn21_next_top1_p"][order]

        chunk_lines = []
        for i in range(n):
            chunk_lines.append(
                f"{gpk[i]},{ab[i]},{pn[i]},{pit[i]},{gdt[i]},{gtp[i]},"
                f"{f0[i]:.6f},{f1[i]:.6f},{f2[i]:.6f},{f3[i]:.6f},{f4[i]:.6f},"
                f"{f5[i]:.6f},{f6[i]:.6f},{f7[i]:.6f},{f8[i]:.6f},"
                f"{f9[i]:.6f},{f10[i]:.6f},{f11[i]:.6f},"
                f"{pn_split},{model_version},{model_sha256}\n"
            )
            if len(chunk_lines) >= 50000:
                tf.writelines(chunk_lines)
                chunk_lines.clear()
        if chunk_lines:
            tf.writelines(chunk_lines)

    tmp_out = out_file.with_suffix(".parquet.tmp")
    try:
        con.execute(f"""
            COPY (
              SELECT
                CAST(game_pk AS BIGINT) AS game_pk,
                CAST(at_bat_number AS INTEGER) AS at_bat_number,
                CAST(pitch_number AS INTEGER) AS pitch_number,
                CAST(pitcher AS BIGINT) AS pitcher,
                CAST(game_date AS VARCHAR) AS game_date,
                CAST(game_type AS VARCHAR) AS game_type,
                CAST(pn21_p_swing AS FLOAT) AS pn21_p_swing,
                CAST(pn21_p_whiff AS FLOAT) AS pn21_p_whiff,
                CAST(pn21_p_cs AS FLOAT) AS pn21_p_cs,
                CAST(pn21_p_k AS FLOAT) AS pn21_p_k,
                CAST(pn21_p_in_play AS FLOAT) AS pn21_p_in_play,
                CAST(pn21_p_bip_out AS FLOAT) AS pn21_p_bip_out,
                CAST(pn21_p_bip_1b AS FLOAT) AS pn21_p_bip_1b,
                CAST(pn21_p_bip_xbh AS FLOAT) AS pn21_p_bip_xbh,
                CAST(pn21_p_bip_hr AS FLOAT) AS pn21_p_bip_hr,
                CAST(pn21_ewoba_bip AS FLOAT) AS pn21_ewoba_bip,
                CAST(pn21_next_entropy AS FLOAT) AS pn21_next_entropy,
                CAST(pn21_next_top1_p AS FLOAT) AS pn21_next_top1_p,
                CAST(pn_split AS VARCHAR) AS pn_split,
                CAST(model_version AS VARCHAR) AS model_version,
                CAST(model_sha256 AS VARCHAR) AS model_sha256
              FROM read_csv_auto('{tmp_csv}', header=true)
            )
            TO '{tmp_out}' (FORMAT PARQUET, COMPRESSION ZSTD, ROW_GROUP_SIZE 100000)
        """)
        n_rows, n_keys = con.execute(f"""
            SELECT COUNT(*), COUNT(DISTINCT (game_pk, at_bat_number, pitch_number))
            FROM read_parquet('{tmp_out}')
        """).fetchone()
        if n_rows != n or n_keys != n:
            raise RuntimeError(
                f"ADR-001 key uniqueness / row count check failed for {out_file}: "
                f"expected={n}, rows={n_rows}, distinct_keys={n_keys}"
            )
        os.replace(tmp_out, out_file)
    except Exception:
        tmp_out.unlink(missing_ok=True)
        raise
    finally:
        tmp_csv.unlink(missing_ok=True)


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--smoke", action="store_true")
    parser.add_argument("--full", action="store_true")
    args = parser.parse_args()
    smoke = not args.full

    t0 = time.time()
    repo_root = Path(__file__).resolve().parents[2]
    lake_root = os.environ.get("MLBR_LAKE_ROOT") or os.environ.get("MLBR_DATA_PATH") or str(repo_root)
    onnx_path = repo_root / "models" / "pitchnet_v21.onnx"
    meta_path = repo_root / "models" / "pitchnet_v21_meta.json"

    meta = json.loads(meta_path.read_text())
    actual_sha = hashlib.sha256(onnx_path.read_bytes()).hexdigest()
    assert actual_sha == meta["onnx_sha256"], "ONNX SHA-256 mismatch with pitchnet_v21_meta.json!"

    mu = np.array(meta["scaler_mean"], dtype=np.float32)
    sd = np.array(meta["scaler_sd"], dtype=np.float32)

    so = ort.SessionOptions()
    so.intra_op_num_threads = min(os.cpu_count() or 8, 16)
    sess = ort.InferenceSession(str(onnx_path), sess_options=so, providers=["CPUExecutionProvider"])

    years = [2026] if smoke else list(range(2020, 2027))
    out_base = Path(lake_root) / "data" / "features" / ("statcast_pitchnet_v21_smoke" if smoke else "statcast_pitchnet_v21")
    con = duckdb.connect()
    con.execute("PRAGMA threads=16")

    total_rows = 0
    print(f"=== Materializing Silver statcast_pitchnet_v21 [{'SMOKE' if smoke else 'FULL'} | ONNX {actual_sha[:12]}] ===", flush=True)
    for yr in years:
        ty = time.time()
        cols = load_year_pitches(con, lake_root, yr, smoke=smoke)
        scored = score_year_onnx(sess, cols, mu, sd, batch_size=256)
        out_fp = out_base / f"game_year={yr}" / "part-0.parquet"
        write_sorted_adr001_parquet(
            con, scored, out_fp,
            pn_split=pitchnet_split(yr),
            model_version=meta["model_version"],
            model_sha256=actual_sha,
        )
        n_yr = len(scored["game_pk"])
        total_rows += n_yr
        print(f"  game_year={yr} ({pitchnet_split(yr):5s}) | {n_yr:>7,} pitches | {out_fp.stat().st_size / (1024*1024):.1f} MB | {time.time() - ty:.1f}s", flush=True)

    con.close()
    print(f"=== Silver statcast_pitchnet_v21 COMPLETE: {total_rows:,} pitches in {time.time() - t0:.1f}s ===", flush=True)


if __name__ == "__main__":
    main()
