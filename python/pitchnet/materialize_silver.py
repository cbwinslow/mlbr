#!/usr/bin/env python3
"""Full-Population Silver Materialization for PitchNet (ADR-001 / ADR-002 / ADR-053).

Scores 100% of Hawk-Eye Statcast pitches (2020-2026, ~4.96M pitches) through the
strictly causal PitchNet GRU (`models/pitchnet_v1.pt`) season-by-season and writes:
  1. Silver pitch-level neural features (`data/features/statcast_pitchnet/game_year=YYYY/part-0.parquet`),
     keyed by immutable Bronze composite key `(game_pk, at_bat_number, pitch_number)`,
     ZSTD-compressed, `ROW_GROUP_SIZE 100000`, sorted by
     `(pitcher, game_date, game_pk, at_bat_number, pitch_number)` per ADR-001.
  2. Multi-season Silver Feature Bus checkpoints
     (`data/silver/feature_bus/pitchnet_checkpoints/game_year=YYYY/part-0.parquet`)
     for Innings 1-5 across all 2020-2026 seasons.

Every row carries `game_type` (R/F/D/L/W/S; spring training is NOT filtered out),
`pn_split` (`train` <= 2024, `val` 2025, `test` >= 2026: the pitchnet_v1 training role of
the season, so train/val rows are in-sample) and `model_sha256` (SHA-256 of the checkpoint
file). Partitions are staged as `part-0.parquet.tmp` and only replace the live file after
the row-count and key-uniqueness checks pass.

Supports the ADR-006 two-stage CLI contract (`--smoke` vs `--full`).
"""
from __future__ import annotations

import argparse
import csv
import os
import sys
import tempfile
import time
from pathlib import Path

import duckdb
import numpy as np
import torch
from sklearn.metrics import log_loss, roc_auc_score

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from pitchnet.io_utils import file_sha256
from pitchnet.model import CAT_CARDINALITIES, NUM_FEATURES, PT_MAP, PitchNet, pitchnet_split
from pitchnet.train_and_export import build_outing_slices, predict_pitchnet


ALL_SEASONS = [2020, 2021, 2022, 2023, 2024, 2025, 2026]
MODEL_VERSION = "pitchnet_v1_causal_gru"


def load_season_pitches(lake_root: str, year: int, limit_games: int | None = None) -> dict[str, np.ndarray]:
    """Load a single Hawk-Eye season with strictly causal within-outing deltas."""
    con = duckdb.connect()
    con.execute("PRAGMA threads=16")
    pt_case = " ".join([f"WHEN pitch_type = '{pt}' THEN {idx}" for pt, idx in PT_MAP.items()])
    game_filter = ""
    if limit_games is not None and limit_games > 0:
        game_filter = f"""
        AND CAST(game_pk AS BIGINT) IN (
          SELECT DISTINCT CAST(game_pk AS BIGINT)
          FROM read_parquet('{lake_root}/data/raw/statcast/statcast-{year}*.parquet', union_by_name=true)
          ORDER BY 1
          LIMIT {int(limit_games)}
        )
        """
    sql = f"""
    WITH base AS (
      SELECT
        CAST(game_pk AS BIGINT) AS game_pk,
        CAST(game_year AS INTEGER) AS game_year,
        CAST(game_type AS VARCHAR) AS game_type,
        CAST(game_date AS DATE) AS game_date,
        CAST(pitcher AS BIGINT) AS pitcher_id,
        LOWER(CASE WHEN inning_topbot = 'Top' THEN 'top' ELSE 'bottom' END) AS half_inning,
        CAST(inning AS INTEGER) AS inning,
        CAST(at_bat_number AS INTEGER) AS at_bat_number,
        CAST(pitch_number AS INTEGER) AS pitch_number,
        CAST(release_speed AS FLOAT) AS release_speed,
        COALESCE(CAST(release_spin_rate AS FLOAT), 2250.0) AS release_spin_rate,
        CAST(SIN(RADIANS(COALESCE(CAST(spin_axis AS DOUBLE), 180.0))) AS FLOAT) AS spin_sin,
        CAST(COS(RADIANS(COALESCE(CAST(spin_axis AS DOUBLE), 180.0))) AS FLOAT) AS spin_cos,
        CAST(pfx_x AS FLOAT) AS pfx_x,
        CAST(pfx_z AS FLOAT) AS pfx_z,
        COALESCE(CAST(release_pos_x AS FLOAT), 0.0) AS release_pos_x,
        COALESCE(CAST(release_pos_z AS FLOAT), 5.8) AS release_pos_z,
        COALESCE(CAST(release_extension AS FLOAT), 6.3) AS release_extension,
        CAST(plate_x AS FLOAT) AS plate_x,
        CAST(plate_z AS FLOAT) AS plate_z,
        CAST((CAST(plate_z AS DOUBLE) - COALESCE(CAST(sz_bot AS DOUBLE), 1.55)) /
          GREATEST(COALESCE(CAST(sz_top AS DOUBLE), 3.40) - COALESCE(CAST(sz_bot AS DOUBLE), 1.55), 0.8) AS FLOAT) AS plate_z_rel,
        COALESCE(CAST(vx0 AS FLOAT), 0.0) AS vx0,
        COALESCE(CAST(vy0 AS FLOAT), -130.0) AS vy0,
        COALESCE(CAST(vz0 AS FLOAT), -5.0) AS vz0,
        COALESCE(CAST(ax AS FLOAT), 0.0) AS ax,
        COALESCE(CAST(ay AS FLOAT), 28.0) AS ay,
        COALESCE(CAST(az AS FLOAT), -20.0) AS az,
        CASE {pt_case} ELSE 0 END AS pitch_type_idx,
        CASE WHEN p_throws = 'R' THEN 1 WHEN p_throws = 'L' THEN 2 ELSE 0 END AS p_throws_idx,
        CASE WHEN stand = 'R' THEN 1 WHEN stand = 'L' THEN 2 ELSE 0 END AS stand_idx,
        LEAST(GREATEST(COALESCE(CAST(balls AS INTEGER), 0), 0), 4) AS balls_idx,
        LEAST(GREATEST(COALESCE(CAST(strikes AS INTEGER), 0), 0), 3) AS strikes_idx,
        LEAST(GREATEST(COALESCE(CAST(outs_when_up AS INTEGER), 0), 0), 3) AS outs_idx,
        (CASE WHEN on_1b IS NOT NULL THEN 1 ELSE 0 END) +
        (CASE WHEN on_2b IS NOT NULL THEN 2 ELSE 0 END) +
        (CASE WHEN on_3b IS NOT NULL THEN 4 ELSE 0 END) AS base_state_idx,
        LEAST(GREATEST(COALESCE(CAST(inning AS INTEGER), 1), 1), 10) AS inning_idx,
        CASE WHEN description IN ('swinging_strike','swinging_strike_blocked','foul','foul_tip',
                                  'hit_into_play','foul_bunt','missed_bunt','bunt_foul_tip')
             THEN 1 ELSE 0 END AS y_swing,
        CASE WHEN description IN ('swinging_strike','swinging_strike_blocked','foul_tip',
                                  'missed_bunt','bunt_foul_tip')
             THEN 1 ELSE 0 END AS y_whiff,
        CASE WHEN description = 'called_strike' THEN 1 ELSE 0 END AS y_cs,
        CASE WHEN events LIKE 'strikeout%' THEN 1 ELSE 0 END AS y_k
      FROM read_parquet('{lake_root}/data/raw/statcast/statcast-{year}*.parquet', union_by_name=true)
      WHERE game_year = {int(year)}
        AND release_speed IS NOT NULL
        AND pfx_x IS NOT NULL
        AND pfx_z IS NOT NULL
        AND plate_x IS NOT NULL
        AND plate_z IS NOT NULL
        AND description IS NOT NULL
        AND description NOT IN ('automatic_ball', 'automatic_strike', 'pitchout')
        {game_filter}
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
        CAST(LEAST(pitch_number, 12) / 12.0 AS FLOAT) AS pitch_num_pa_norm
      FROM base
      WINDOW w AS (PARTITION BY game_pk, pitcher_id ORDER BY at_bat_number ASC, pitch_number ASC)
    )
    SELECT * FROM seq
    ORDER BY game_pk, pitcher_id, at_bat_number, pitch_number
    """
    cols = con.execute(sql).fetchnumpy()
    con.close()
    return cols


def materialize_season(
    model: PitchNet,
    mu: np.ndarray,
    sd: np.ndarray,
    lake_root: str,
    year: int,
    pitch_out_root: Path,
    ckpt_out_root: Path,
    limit_games: int | None = None,
    model_sha256: str = "",
) -> dict[str, float | int]:
    """Score one season and write ADR-001 Silver pitch & checkpoint Parquet partitions."""
    t0 = time.time()
    cols = load_season_pitches(lake_root, year, limit_games=limit_games)
    n = len(cols["game_pk"])
    if n == 0:
        raise RuntimeError(f"Zero Hawk-Eye pitches loaded for season {year}.")

    cat_cols = list(CAT_CARDINALITIES.keys())
    y_cols = ["y_swing", "y_whiff", "y_cs", "y_k"]

    arr_num = np.column_stack([cols[c].astype(np.float32, copy=False) for c in NUM_FEATURES])
    x_num = np.clip(np.nan_to_num((arr_num - mu) / sd, nan=0.0), -8.0, 8.0)
    x_cat = np.column_stack([cols[c].astype(np.int64, copy=False) for c in cat_cols])
    y_arr = np.column_stack([cols[c].astype(np.float32, copy=False) for c in y_cols])

    slices = build_outing_slices(cols["game_pk"], cols["pitcher_id"])
    probs = predict_pitchnet(model, slices, x_num, x_cat, y_arr)

    if not np.all(np.isfinite(probs)) or np.any(probs < 0.0) or np.any(probs > 1.0):
        raise ValueError(f"Non-finite or out-of-bounds PitchNet probabilities in season {year}.")

    p_sw = probs[:, 0].astype(np.float32)
    p_wh = probs[:, 1].astype(np.float32)
    p_cs = probs[:, 2].astype(np.float32)
    p_k = probs[:, 3].astype(np.float32)
    p_csw = (p_sw * p_wh + (1.0 - p_sw) * p_cs).astype(np.float32)
    p_wh_all = (p_sw * p_wh).astype(np.float32)

    act_wh = y_arr[:, 1].astype(np.float32)
    act_csw = np.clip(y_arr[:, 1] + y_arr[:, 2], 0.0, 1.0).astype(np.float32)
    csw_surprise = (act_csw - p_csw).astype(np.float32)
    whiff_surprise = (act_wh - p_wh_all).astype(np.float32)

    # Pitch-level metrics verification
    ll_csw = float(log_loss(act_csw, np.clip(p_csw, 1e-6, 1.0 - 1e-6)))
    auc_csw = float(roc_auc_score(act_csw, p_csw))
    sw_mask = y_arr[:, 0] == 1.0
    ll_wh = float(log_loss(act_wh[sw_mask], np.clip(p_wh[sw_mask], 1e-6, 1.0 - 1e-6)))
    auc_wh = float(roc_auc_score(act_wh[sw_mask], p_wh[sw_mask]))

    # Stream scored pitches to ephemeral CSV and let DuckDB COPY write strict ADR-001
    # ZSTD Parquet (ROW_GROUP_SIZE=100000, canonical key sort) with zero pyarrow/pandas shim.
    pitch_part_dir = pitch_out_root / f"game_year={year}"
    pitch_part_dir.mkdir(parents=True, exist_ok=True)
    pitch_out_file = pitch_part_dir / "part-0.parquet"
    pitch_tmp_file = pitch_part_dir / "part-0.parquet.tmp"

    ckpt_part_dir = ckpt_out_root / f"game_year={year}"
    ckpt_part_dir.mkdir(parents=True, exist_ok=True)
    ckpt_out_file = ckpt_part_dir / "part-0.parquet"
    ckpt_tmp_file = ckpt_part_dir / "part-0.parquet.tmp"
    split = pitchnet_split(year)
    sql_tag = (
        f"'{split}' AS pn_split, '{MODEL_VERSION}' AS model_version, "
        f"'{model_sha256}' AS model_sha256"
    )

    gdates_str = np.datetime_as_string(cols["game_date"], unit="D")
    with tempfile.NamedTemporaryFile("w", suffix=".csv", delete=False, newline="") as tf:
        tmp_path = tf.name
        w = csv.writer(tf)
        w.writerow([
            "game_pk", "at_bat_number", "pitch_number", "pitcher", "game_date", "game_type",
            "inning", "half_inning", "pn_p_swing", "pn_p_whiff_given_swing",
            "pn_p_cs_given_take", "pn_p_k", "pn_p_csw", "pn_p_whiff_all",
            "pn_csw_surprise", "pn_whiff_surprise", "actual_whiff",
        ])
        for row in zip(
            cols["game_pk"].tolist(),
            cols["at_bat_number"].tolist(),
            cols["pitch_number"].tolist(),
            cols["pitcher_id"].tolist(),
            gdates_str.tolist(),
            cols["game_type"].tolist(),
            cols["inning"].tolist(),
            cols["half_inning"].tolist(),
            np.round(p_sw, 6).tolist(),
            np.round(p_wh, 6).tolist(),
            np.round(p_cs, 6).tolist(),
            np.round(p_k, 6).tolist(),
            np.round(p_csw, 6).tolist(),
            np.round(p_wh_all, 6).tolist(),
            np.round(csw_surprise, 6).tolist(),
            np.round(whiff_surprise, 6).tolist(),
            act_wh.astype(np.int8).tolist(),
        ):
            w.writerow(row)
    try:
        con = duckdb.connect()
        con.execute("PRAGMA threads=16")
        con.execute("SET memory_limit = '12GB'")

        # 1) ADR-001 Silver pitch-level partition
        con.execute(
            f"""
            COPY (
              SELECT
                CAST(game_pk AS BIGINT) AS game_pk,
                CAST(at_bat_number AS INTEGER) AS at_bat_number,
                CAST(pitch_number AS INTEGER) AS pitch_number,
                CAST(pitcher AS BIGINT) AS pitcher,
                CAST(game_date AS DATE) AS game_date,
                CAST(game_type AS VARCHAR) AS game_type,
                CAST(inning AS INTEGER) AS inning,
                CAST(half_inning AS VARCHAR) AS half_inning,
                CAST(pn_p_swing AS FLOAT) AS pn_p_swing,
                CAST(pn_p_whiff_given_swing AS FLOAT) AS pn_p_whiff_given_swing,
                CAST(pn_p_cs_given_take AS FLOAT) AS pn_p_cs_given_take,
                CAST(pn_p_k AS FLOAT) AS pn_p_k,
                CAST(pn_p_csw AS FLOAT) AS pn_p_csw,
                CAST(pn_p_whiff_all AS FLOAT) AS pn_p_whiff_all,
                CAST(pn_csw_surprise AS FLOAT) AS pn_csw_surprise,
                CAST(pn_whiff_surprise AS FLOAT) AS pn_whiff_surprise,
                {sql_tag}
              FROM read_csv_auto('{tmp_path}', types={{'game_type': 'VARCHAR', 'half_inning': 'VARCHAR'}})
              ORDER BY pitcher, game_date, game_pk, at_bat_number, pitch_number
            ) TO '{pitch_tmp_file}' (FORMAT PARQUET, COMPRESSION ZSTD, ROW_GROUP_SIZE 100000)
            """
        )

        # 2) Multi-season Silver Feature Bus checkpoints (Innings 1-5)
        con.execute(
            f"""
            COPY (
              WITH inn_agg AS (
                SELECT
                  CAST(game_pk AS BIGINT) AS game_pk,
                  CAST(pitcher AS BIGINT) AS pitcher_id,
                  CAST(game_date AS DATE) AS game_date,
                  CAST(game_type AS VARCHAR) AS game_type,
                  CAST(half_inning AS VARCHAR) AS half_inning,
                  CAST(inning AS INTEGER) AS inning,
                  COUNT(*) AS n_p_inn,
                  SUM(CAST(pn_p_csw AS DOUBLE)) AS sum_csw_p,
                  SUM(CAST(pn_p_whiff_all AS DOUBLE)) AS sum_wh_p,
                  SUM(CAST(pn_p_k AS DOUBLE)) AS sum_k_p,
                  SUM(CAST(actual_whiff AS DOUBLE)) AS sum_act_wh,
                  AVG(CAST(pn_p_csw AS DOUBLE)) AS pn_csw_inn
                FROM read_csv_auto('{tmp_path}', types={{'game_type': 'VARCHAR', 'half_inning': 'VARCHAR'}})
                WHERE CAST(inning AS INTEGER) BETWEEN 1 AND 5
                GROUP BY 1, 2, 3, 4, 5, 6
              ),
              cum AS (
                SELECT
                  game_pk,
                  pitcher_id,
                  game_date,
                  game_type,
                  half_inning,
                  inning,
                  CAST(SUM(n_p_inn) OVER w AS INTEGER) AS pn_n_pitches_cum,
                  SUM(sum_csw_p) OVER w / SUM(n_p_inn) OVER w AS pn_csw_p_cum,
                  SUM(sum_wh_p) OVER w / SUM(n_p_inn) OVER w AS pn_whiff_p_cum,
                  SUM(sum_k_p) OVER w / SUM(n_p_inn) OVER w AS pn_k_p_cum,
                  (SUM(sum_act_wh) OVER w - SUM(sum_wh_p) OVER w) / SUM(n_p_inn) OVER w AS pn_whiff_resid_cum,
                  pn_csw_inn - FIRST_VALUE(pn_csw_inn) OVER (
                    PARTITION BY game_pk, pitcher_id, half_inning ORDER BY inning ASC
                  ) AS pn_csw_delta_inn,
                  {sql_tag}
                FROM inn_agg
                WINDOW w AS (
                  PARTITION BY game_pk, pitcher_id, half_inning
                  ORDER BY inning ASC
                  ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW
                )
              )
              SELECT * FROM cum
              ORDER BY pitcher_id, game_date, game_pk, half_inning, inning
            ) TO '{ckpt_tmp_file}' (FORMAT PARQUET, COMPRESSION ZSTD, ROW_GROUP_SIZE 100000)
            """
        )

        n_pitch_written = int(con.execute(f"SELECT COUNT(*) FROM read_parquet('{pitch_tmp_file}')").fetchone()[0])
        n_ckpt_written = int(con.execute(f"SELECT COUNT(*) FROM read_parquet('{ckpt_tmp_file}')").fetchone()[0])
        n_distinct_keys = int(
            con.execute(
                f"SELECT COUNT(*) FROM (SELECT DISTINCT game_pk, at_bat_number, pitch_number FROM read_parquet('{pitch_tmp_file}'))"
            ).fetchone()[0]
        )
        con.close()
    finally:
        if os.path.exists(tmp_path):
            os.unlink(tmp_path)

    # Validate the staged files before they replace the live partition, so a bad run
    # never overwrites good Silver data.
    try:
        if n_pitch_written != n:
            raise RuntimeError(f"Row count mismatch in season {year}: wrote {n_pitch_written} vs scored {n}.")
        if n_distinct_keys != n:
            raise RuntimeError(
                f"Duplicate (game_pk, at_bat_number, pitch_number) keys in season {year}: "
                f"{n_distinct_keys:,} distinct of {n:,}."
            )
    except Exception:
        for f in (pitch_tmp_file, ckpt_tmp_file):
            if f.exists():
                f.unlink()
        raise
    os.replace(pitch_tmp_file, pitch_out_file)
    os.replace(ckpt_tmp_file, ckpt_out_file)

    elapsed = time.time() - t0
    print(
        f"[{year}] pitches={n_pitch_written:,} (distinct_keys={n_distinct_keys:,}) | "
        f"checkpoints={n_ckpt_written:,} | CSW LL={ll_csw:.5f} AUC={auc_csw:.5f} | "
        f"Whiff|Sw LL={ll_wh:.5f} AUC={auc_wh:.5f} | {elapsed:.1f}s",
        flush=True,
    )
    return {
        "game_year": year,
        "n_pitches": n_pitch_written,
        "n_distinct_keys": n_distinct_keys,
        "n_checkpoints": n_ckpt_written,
        "pn_split": split,
        "csw_logloss": ll_csw,
        "csw_auc": auc_csw,
        "whiff_given_swing_logloss": ll_wh,
        "whiff_given_swing_auc": auc_wh,
        "elapsed_sec": elapsed,
    }


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    p = argparse.ArgumentParser(description="Materialize PitchNet Silver Parquet across Hawk-Eye seasons (2020-2026).")
    mode = p.add_mutually_exclusive_group(required=True)
    mode.add_argument("--smoke", action="store_true", help="Fast smoke test (25 games of 2026 into temp directory).")
    mode.add_argument("--full", action="store_true", help="Full-population materialization across all 2020-2026 seasons.")
    p.add_argument("--years", nargs="+", type=int, default=ALL_SEASONS, help="Seasons to materialize in --full mode.")
    p.add_argument("--lake-root", type=str, default=os.environ.get("MLBR_LAKE_ROOT", ""), help="Lake root path.")
    p.add_argument("--checkpoint", type=str, default="", help="Path to pitchnet_v1.pt checkpoint.")
    return p.parse_args(argv)


def main(argv: list[str] | None = None) -> None:
    args = parse_args(argv)
    lake_root = args.lake_root or str(Path(__file__).resolve().parents[2])
    ckpt_path = args.checkpoint or os.path.join(lake_root, "models", "pitchnet_v1.pt")
    if not os.path.exists(ckpt_path):
        raise FileNotFoundError(f"PitchNet checkpoint not found: {ckpt_path}")

    torch.backends.mkldnn.enabled = False
    torch.set_num_threads(24)

    model_sha256 = file_sha256(ckpt_path)
    print(f"PitchNet checkpoint {ckpt_path} sha256={model_sha256}", flush=True)
    ckpt = torch.load(ckpt_path, weights_only=False)
    mu = ckpt["mu"]
    sd = ckpt["sd"]
    model = PitchNet(n_num=len(NUM_FEATURES), d_model=ckpt["d_model"], num_layers=ckpt["num_layers"], dropout=0.10)
    model.load_state_dict(ckpt["state_dict"])
    model.eval()

    if args.smoke:
        with tempfile.TemporaryDirectory(prefix="pitchnet_silver_smoke_") as td:
            print("=== PitchNet Silver Materialization [--smoke | 25 games of 2026] ===", flush=True)
            res = materialize_season(
                model, mu, sd, lake_root, 2026,
                pitch_out_root=Path(td) / "statcast_pitchnet",
                ckpt_out_root=Path(td) / "pitchnet_checkpoints",
                limit_games=25,
                model_sha256=model_sha256,
            )
            assert res["n_pitches"] > 5000, f"Unexpectedly few smoke pitches: {res['n_pitches']}"
            assert res["n_checkpoints"] > 100, f"Unexpectedly few smoke checkpoints: {res['n_checkpoints']}"
            con = duckdb.connect()
            for sub in ("statcast_pitchnet", "pitchnet_checkpoints"):
                f = Path(td) / sub / "game_year=2026" / "part-0.parquet"
                tags = con.execute(
                    f"SELECT DISTINCT pn_split, model_sha256, game_type IS NULL FROM read_parquet('{f}')"
                ).fetchall()
                assert {t[0] for t in tags} == {"test"}, f"{sub}: bad pn_split {tags}"
                assert {t[1] for t in tags} == {model_sha256}, f"{sub}: bad model_sha256"
                assert not any(t[2] for t in tags), f"{sub}: NULL game_type"
            con.close()
            print("SMOKE PASS: ADR-001 ZSTD Parquet layout, bounds, and counts verified.", flush=True)
        return

    pitch_out_root = Path(lake_root) / "data" / "features" / "statcast_pitchnet"
    ckpt_out_root = Path(lake_root) / "data" / "silver" / "feature_bus" / "pitchnet_checkpoints"
    print(f"=== PitchNet Full-Population Silver Materialization [--full | seasons={args.years}] ===", flush=True)
    t_all = time.time()
    summaries = []
    for yr in args.years:
        summaries.append(
            materialize_season(
                model, mu, sd, lake_root, yr, pitch_out_root, ckpt_out_root,
                limit_games=None, model_sha256=model_sha256,
            )
        )
    tot_p = sum(int(s["n_pitches"]) for s in summaries)
    tot_c = sum(int(s["n_checkpoints"]) for s in summaries)
    print(
        f"\n=== FULL MATERIALIZATION COMPLETE: {tot_p:,} pitches & {tot_c:,} causal checkpoints "
        f"across {len(summaries)} seasons in {time.time() - t_all:.1f}s ===",
        flush=True,
    )


if __name__ == "__main__":
    main()
