#!/usr/bin/env python3
"""Load trained models/pitchnet_v1.pt, benchmark head-to-head against matched-feature
XGBoost Hist on locked 2026 OOS (818,836 pitches), and export the interoperable
Python -> R Feature Bus (data/silver/feature_bus/pitchnet_live_2026.parquet) using
pure DuckDB (zero pandas/pyarrow-shim dependency).
"""
from __future__ import annotations

import csv
import os
import sys
import tempfile
import time
from pathlib import Path

import duckdb
import numpy as np
import torch
import xgboost as xgb
from sklearn.metrics import log_loss, roc_auc_score

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from pitchnet.model import PitchNet, NUM_FEATURES, CAT_CARDINALITIES
from pitchnet.train_and_export import (
    load_statcast_hawk_eye,
    build_outing_slices,
    predict_pitchnet,
    eval_metrics,
)


def write_rows_via_duckdb(rows: list[dict], parquet_path: str) -> None:
    Path(parquet_path).parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", suffix=".csv", delete=False, newline="") as tf:
        w = csv.DictWriter(tf, fieldnames=list(rows[0].keys()))
        w.writeheader()
        w.writerows(rows)
        tmp_csv = tf.name
    con = duckdb.connect()
    con.execute(f"COPY (SELECT * FROM read_csv_auto('{tmp_csv}')) TO '{parquet_path}' (FORMAT PARQUET)")
    con.close()
    os.unlink(tmp_csv)


def main() -> None:
    lake = os.environ.get("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
    os.chdir(lake)
    torch.backends.mkldnn.enabled = False
    torch.set_num_threads(24)

    ckpt = torch.load("models/pitchnet_v1.pt", weights_only=False)
    if "curve_rows" in ckpt and ckpt["curve_rows"]:
        write_rows_via_duckdb(ckpt["curve_rows"], "data/gold/pitchnet_training_curve.parquet")
    mu = ckpt["mu"]
    sd = ckpt["sd"]
    model = PitchNet(n_num=len(NUM_FEATURES), d_model=ckpt["d_model"], num_layers=ckpt["num_layers"], dropout=0.10)
    model.load_state_dict(ckpt["state_dict"])
    model.eval()

    cols = load_statcast_hawk_eye(lake)
    cat_cols = list(CAT_CARDINALITIES.keys())
    y_cols = ["y_swing", "y_whiff", "y_cs", "y_k"]

    yr = cols["game_year"]
    tr_m = yr <= 2024
    va_m = yr == 2025
    te_m = yr == 2026

    def stack_num(m):
        arr = np.column_stack([cols[c][m].astype(np.float32, copy=False) for c in NUM_FEATURES])
        return np.clip(np.nan_to_num((arr - mu) / sd, nan=0.0), -8.0, 8.0)

    def stack_cat(m):
        return np.column_stack([cols[c][m].astype(np.int64, copy=False) for c in cat_cols])

    def stack_y(m):
        return np.column_stack([cols[c][m].astype(np.float32, copy=False) for c in y_cols])

    xn_tr, xn_va, xn_te = stack_num(tr_m), stack_num(va_m), stack_num(te_m)
    xc_tr, xc_va, xc_te = stack_cat(tr_m), stack_cat(va_m), stack_cat(te_m)
    y_tr, y_va, y_te = stack_y(tr_m), stack_y(va_m), stack_y(te_m)

    sl_te = build_outing_slices(cols["game_pk"][te_m], cols["pitcher_id"][te_m])
    te_gpk = cols["game_pk"][te_m].astype(np.int64)
    te_pid = cols["pitcher_id"][te_m].astype(np.int64)
    te_half = cols["half_inning"][te_m].astype(str)
    te_inn = cols["inning"][te_m].astype(np.int32)
    del cols

    t0 = time.time()
    p_te_pn = predict_pitchnet(model, sl_te, xn_te, xc_te, y_te)
    print(f"PitchNet 2026 OOS inference ({len(xn_te):,} pitches) finished in {time.time() - t0:.1f}s", flush=True)
    bench_rows = eval_metrics(y_te, p_te_pn, "PitchNet_CausalGRU", "test_2026")

    # Matched-Feature XGBoost Hist Baseline (4 heads, identical 2020-2024 train, 2025 early stopping)
    print("\n=== Training Matched-Feature XGBoost Hist Baseline (4 heads, 24 threads) ===", flush=True)
    X_tr_xgb = np.hstack([xn_tr, xc_tr.astype(np.float32)])
    X_va_xgb = np.hstack([xn_va, xc_va.astype(np.float32)])
    X_te_xgb = np.hstack([xn_te, xc_te.astype(np.float32)])

    p_te_xgb = np.zeros((len(xn_te), 4), dtype=np.float32)
    xgb_params = dict(
        n_estimators=400,
        max_depth=6,
        learning_rate=0.07,
        subsample=0.8,
        colsample_bytree=0.8,
        tree_method="hist",
        n_jobs=24,
        random_state=55,
        eval_metric="logloss",
        early_stopping_rounds=25,
    )
    for col_idx, (tname, mask_fn) in enumerate(
        [
            ("swing", lambda y: np.ones(len(y), dtype=bool)),
            ("whiff_given_swing", lambda y: y[:, 0] == 1),
            ("called_strike_given_take", lambda y: y[:, 0] == 0),
            ("strikeout_pitch", lambda y: np.ones(len(y), dtype=bool)),
        ]
    ):
        t_x = time.time()
        m_tr = mask_fn(y_tr)
        m_va = mask_fn(y_va)
        clf = xgb.XGBClassifier(**xgb_params)
        clf.fit(
            X_tr_xgb[m_tr],
            y_tr[m_tr, col_idx],
            eval_set=[(X_va_xgb[m_va], y_va[m_va, col_idx])],
            verbose=False,
        )
        p_te_xgb[:, col_idx] = clf.predict_proba(X_te_xgb)[:, 1]
        print(f"  XGB head '{tname}' done in {time.time() - t_x:.1f}s (best_iter={clf.best_iteration})", flush=True)

    bench_rows.extend(eval_metrics(y_te, p_te_xgb, "XGB_PitchBaseline", "test_2026"))
    write_rows_via_duckdb(bench_rows, "data/gold/pitchnet_2026_pitch_level_benchmark.parquet")

    print("\n=== LOCKED 2026 OOS PITCH-LEVEL BENCHMARK (N = 818,836 pitches) ===")
    for r in bench_rows:
        print(
            f"  {r['model_id']:18s} | {r['task']:25s} | n={r['n_eval']:7d} | "
            f"LL={r['logloss']:.5f} | AUC={r['roc_auc']:.5f}",
            flush=True,
        )

    # Export Interoperable Feature Bus via DuckDB SQL (using temp CSV -> zero pyarrow/pandas shim!)
    print("\n=== Exporting Python -> R Interoperable Feature Bus (2026 Live Innings 1-5) ===", flush=True)
    p_sw, p_wh, p_cs, p_k = p_te_pn[:, 0], p_te_pn[:, 1], p_te_pn[:, 2], p_te_pn[:, 3]
    p_csw = p_sw * p_wh + (1.0 - p_sw) * p_cs
    p_wh_all = p_sw * p_wh
    act_wh = y_te[:, 1]
    keep = (te_inn >= 1) & (te_inn <= 5)

    with tempfile.NamedTemporaryFile("w", suffix=".csv", delete=False, newline="") as tf:
        w = csv.writer(tf)
        w.writerow(["game_pk", "pitcher_id", "half_inning", "inning", "pn_csw_p", "pn_whiff_all_p", "pn_k_p", "actual_whiff"])
        for g, p, h, inn, csw, wha, kp, aw in zip(
            te_gpk[keep], te_pid[keep], te_half[keep], te_inn[keep],
            p_csw[keep], p_wh_all[keep], p_k[keep], act_wh[keep]
        ):
            w.writerow([int(g), int(p), str(h), int(inn), f"{csw:.6f}", f"{wha:.6f}", f"{kp:.6f}", int(aw)])
        tmp_bus = tf.name

    bus_path = "data/silver/feature_bus/pitchnet_live_2026.parquet"
    Path(bus_path).parent.mkdir(parents=True, exist_ok=True)
    con = duckdb.connect()
    con.execute(
        f"""
        COPY (
          WITH inn_agg AS (
            SELECT
              CAST(game_pk AS BIGINT) AS game_pk,
              CAST(pitcher_id AS BIGINT) AS pitcher_id,
              CAST(half_inning AS VARCHAR) AS half_inning,
              CAST(inning AS INTEGER) AS inning,
              COUNT(*) AS n_p_inn,
              SUM(pn_csw_p) AS sum_csw_p,
              SUM(pn_whiff_all_p) AS sum_wh_p,
              SUM(pn_k_p) AS sum_k_p,
              SUM(actual_whiff) AS sum_act_wh,
              AVG(pn_csw_p) AS pn_csw_inn
            FROM read_csv_auto('{tmp_bus}')
            GROUP BY 1, 2, 3, 4
          ),
          cum AS (
            SELECT
              game_pk,
              pitcher_id,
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
              'pitchnet_v1_causal_gru' AS model_version
            FROM inn_agg
            WINDOW w AS (
              PARTITION BY game_pk, pitcher_id, half_inning
              ORDER BY inning ASC
              ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW
            )
          )
          SELECT * FROM cum
          ORDER BY game_pk, pitcher_id, half_inning, inning
        ) TO '{bus_path}' (FORMAT PARQUET)
        """
    )
    n_bus = con.execute(f"SELECT COUNT(*) FROM read_parquet('{bus_path}')").fetchone()[0]
    con.close()
    os.unlink(tmp_bus)
    print(f"Wrote {n_bus:,} strictly causal checkpoints to {bus_path}", flush=True)


if __name__ == "__main__":
    main()
