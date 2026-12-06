#!/usr/bin/env python3
"""EXP-055: Train PitchNet (Causal Pitch-Sequence GRU) + Matched XGBoost Baseline
on 2020-2024 Statcast (3.35M pitches), validate on 2025 (791k), test OOS on 2026
(819k), and export the interoperable Python -> R Feature Bus for 2026 live games.
Uses pure DuckDB + NumPy + PyArrow + PyTorch + XGBoost (zero pandas dependency).
"""
from __future__ import annotations

import csv
import math
import os
import sys
import tempfile
import time
from pathlib import Path

import duckdb
import numpy as np
import torch
import torch.nn as nn
import torch.nn.functional as F
import xgboost as xgb
from sklearn.metrics import log_loss, roc_auc_score

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from pitchnet.model import PitchNet, NUM_FEATURES, CAT_CARDINALITIES

PITCH_TYPES = [
    "FF", "SI", "FC", "SL", "ST", "CU", "KC", "CH", "FS", "SV", "KN", "EP", "SC", "FO", "CS"
]
PT_MAP = {pt: i + 1 for i, pt in enumerate(PITCH_TYPES)}  # 0 = unknown/other


def load_statcast_hawk_eye(lake_root: str) -> dict[str, np.ndarray]:
    """Load 2020-2026 Statcast pitches with strictly causal within-outing deltas as NumPy dict."""
    t0 = time.time()
    con = duckdb.connect()
    con.execute("PRAGMA threads=16")
    pt_case = " ".join([f"WHEN pitch_type = '{pt}' THEN {idx}" for pt, idx in PT_MAP.items()])
    sql = f"""
    WITH base AS (
      SELECT
        CAST(game_pk AS BIGINT) AS game_pk,
        CAST(game_year AS INTEGER) AS game_year,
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
      FROM read_parquet('{lake_root}/data/raw/statcast/statcast-202*.parquet', union_by_name=true)
      WHERE game_year >= 2020
        AND release_speed IS NOT NULL
        AND pfx_x IS NOT NULL
        AND pfx_z IS NOT NULL
        AND plate_x IS NOT NULL
        AND plate_z IS NOT NULL
        AND description IS NOT NULL
        AND description NOT IN ('automatic_ball', 'automatic_strike', 'pitchout')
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
    ORDER BY game_year, game_pk, pitcher_id, at_bat_number, pitch_number
    """
    cols = con.execute(sql).fetchnumpy()
    con.close()
    n = len(cols["game_pk"])
    print(f"Loaded {n:,} Hawk-Eye pitches (2020-2026) in {time.time() - t0:.1f}s", flush=True)
    return cols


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


def iter_length_sorted_batches(slices, batch_size, shuffle, rng):
    order = sorted(slices, key=lambda x: x[1] - x[0])
    batches = [order[i : i + batch_size] for i in range(0, len(order), batch_size)]
    if shuffle:
        for i in rng.permutation(len(batches)):
            yield batches[int(i)]
    else:
        for b in batches:
            yield b


def collate_batch(batch_slices, x_num_arr, x_cat_arr, y_arr):
    B = len(batch_slices)
    L = max(e - s for s, e in batch_slices)
    xn = np.zeros((B, L, x_num_arr.shape[1]), dtype=np.float32)
    xc = np.zeros((B, L, x_cat_arr.shape[1]), dtype=np.int64)
    yb = np.zeros((B, L, 4), dtype=np.float32)
    mask = np.zeros((B, L), dtype=np.float32)
    for i, (s, e) in enumerate(batch_slices):
        ln = e - s
        xn[i, :ln] = x_num_arr[s:e]
        xc[i, :ln] = x_cat_arr[s:e]
        yb[i, :ln] = y_arr[s:e]
        mask[i, :ln] = 1.0
    return torch.from_numpy(xn), torch.from_numpy(xc), torch.from_numpy(yb), torch.from_numpy(mask)


def multitask_loss(logits: torch.Tensor, y: torch.Tensor, mask: torch.Tensor) -> torch.Tensor:
    y_sw, y_wh, y_cs, y_k = y[..., 0], y[..., 1], y[..., 2], y[..., 3]
    l_sw = F.binary_cross_entropy_with_logits(logits[..., 0], y_sw, reduction="none") * mask
    sw_mask = mask * y_sw
    l_wh = F.binary_cross_entropy_with_logits(logits[..., 1], y_wh, reduction="none") * sw_mask
    tk_mask = mask * (1.0 - y_sw)
    l_cs = F.binary_cross_entropy_with_logits(logits[..., 2], y_cs, reduction="none") * tk_mask
    l_k = F.binary_cross_entropy_with_logits(logits[..., 3], y_k, reduction="none") * mask
    return (
        l_sw.sum() / mask.sum().clamp_min(1.0)
        + 1.5 * l_wh.sum() / sw_mask.sum().clamp_min(1.0)
        + 1.2 * l_cs.sum() / tk_mask.sum().clamp_min(1.0)
        + 1.0 * l_k.sum() / mask.sum().clamp_min(1.0)
    )


@torch.no_grad()
def predict_pitchnet(model, slices, x_num, x_cat, y, batch_size=512) -> np.ndarray:
    model.eval()
    preds = np.zeros((len(x_num), 4), dtype=np.float32)
    rng = np.random.default_rng(0)
    for batch in iter_length_sorted_batches(slices, batch_size, shuffle=False, rng=rng):
        xn, xc, _, _ = collate_batch(batch, x_num, x_cat, y)
        probs = torch.sigmoid(model(xn, xc)).numpy()
        for i, (s, e) in enumerate(batch):
            preds[s:e] = probs[i, : (e - s)]
    return preds


def eval_metrics(y_true: np.ndarray, p_pred: np.ndarray, model_name: str, split_name: str) -> list[dict]:
    y_sw, y_wh, y_cs, y_k = y_true[:, 0], y_true[:, 1], y_true[:, 2], y_true[:, 3]
    p_sw = np.clip(p_pred[:, 0], 1e-5, 1 - 1e-5)
    p_wh = np.clip(p_pred[:, 1], 1e-5, 1 - 1e-5)
    p_cs = np.clip(p_pred[:, 2], 1e-5, 1 - 1e-5)
    p_k = np.clip(p_pred[:, 3], 1e-5, 1 - 1e-5)
    y_csw = np.clip(y_wh + y_cs, 0, 1)
    p_csw = np.clip(p_sw * p_wh + (1.0 - p_sw) * p_cs, 1e-5, 1 - 1e-5)
    sw_idx = y_sw == 1
    tk_idx = y_sw == 0
    rows = []
    for tname, yt, pp in [
        ("swing", y_sw, p_sw),
        ("whiff_given_swing", y_wh[sw_idx], p_wh[sw_idx]),
        ("called_strike_given_take", y_cs[tk_idx], p_cs[tk_idx]),
        ("csw_composite", y_csw, p_csw),
        ("strikeout_pitch", y_k, p_k),
    ]:
        rows.append(
            {
                "model_id": model_name,
                "split": split_name,
                "task": tname,
                "n_eval": int(len(yt)),
                "base_rate": float(yt.mean()),
                "logloss": float(log_loss(yt, pp)),
                "roc_auc": float(roc_auc_score(yt, pp)),
            }
        )
    return rows


def write_rows_parquet(rows: list[dict], path: str) -> None:
    Path(path).parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", suffix=".csv", delete=False, newline="") as tf:
        w = csv.DictWriter(tf, fieldnames=list(rows[0].keys()))
        w.writeheader()
        w.writerows(rows)
        tmp_csv = tf.name
    con = duckdb.connect()
    con.execute(f"COPY (SELECT * FROM read_csv_auto('{tmp_csv}')) TO '{path}' (FORMAT PARQUET)")
    con.close()
    os.unlink(tmp_csv)


def main() -> None:
    lake = os.environ.get("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
    os.chdir(lake)
    torch.backends.mkldnn.enabled = False
    torch.set_num_threads(24)
    torch.manual_seed(55)
    np.random.seed(55)

    cols = load_statcast_hawk_eye(lake)
    cat_cols = list(CAT_CARDINALITIES.keys())
    y_cols = ["y_swing", "y_whiff", "y_cs", "y_k"]

    yr = cols["game_year"]
    tr_m = yr <= 2024
    va_m = yr == 2025
    te_m = yr == 2026

    def stack_num(m):
        return np.column_stack([cols[c][m].astype(np.float32, copy=False) for c in NUM_FEATURES])

    def stack_cat(m):
        return np.column_stack([cols[c][m].astype(np.int64, copy=False) for c in cat_cols])

    def stack_y(m):
        return np.column_stack([cols[c][m].astype(np.float32, copy=False) for c in y_cols])

    xn_tr = stack_num(tr_m)
    mu = np.nanmean(xn_tr, axis=0)
    sd = np.nanstd(xn_tr, axis=0)
    sd = np.where(sd < 1e-6, 1.0, sd)

    xn_tr = np.clip(np.nan_to_num((xn_tr - mu) / sd, nan=0.0), -8.0, 8.0)
    xn_va = np.clip(np.nan_to_num((stack_num(va_m) - mu) / sd, nan=0.0), -8.0, 8.0)
    xn_te = np.clip(np.nan_to_num((stack_num(te_m) - mu) / sd, nan=0.0), -8.0, 8.0)

    xc_tr, xc_va, xc_te = stack_cat(tr_m), stack_cat(va_m), stack_cat(te_m)
    y_tr, y_va, y_te = stack_y(tr_m), stack_y(va_m), stack_y(te_m)

    sl_tr = build_outing_slices(cols["game_pk"][tr_m], cols["pitcher_id"][tr_m])
    sl_va = build_outing_slices(cols["game_pk"][va_m], cols["pitcher_id"][va_m])
    sl_te = build_outing_slices(cols["game_pk"][te_m], cols["pitcher_id"][te_m])

    # Retain 2026 keys for Feature Bus export, then free raw dict
    te_gpk = cols["game_pk"][te_m].astype(np.int64)
    te_pid = cols["pitcher_id"][te_m].astype(np.int64)
    te_half = cols["half_inning"][te_m].astype(str)
    te_inn = cols["inning"][te_m].astype(np.int32)
    del cols

    print(
        f"Splits: Train={len(xn_tr):,} ({len(sl_tr):,} outings) | "
        f"Val={len(xn_va):,} ({len(sl_va):,} outings) | "
        f"Test={len(xn_te):,} ({len(sl_te):,} outings)",
        flush=True,
    )

    model = PitchNet(n_num=len(NUM_FEATURES), d_model=96, num_layers=2, dropout=0.10)
    print(f"PitchNet parameters: {sum(p.numel() for p in model.parameters()):,}", flush=True)

    n_epochs = 5
    opt = torch.optim.AdamW(model.parameters(), lr=2.5e-3, weight_decay=1e-4)
    sched = torch.optim.lr_scheduler.CosineAnnealingLR(opt, T_max=n_epochs, eta_min=2e-4)
    rng = np.random.default_rng(55)

    best_val_score = math.inf
    best_state = None
    curve_rows = []

    for ep in range(1, n_epochs + 1):
        t_ep = time.time()
        model.train()
        tot_loss, n_steps = 0.0, 0
        for batch in iter_length_sorted_batches(sl_tr, batch_size=256, shuffle=True, rng=rng):
            xn, xc, yb, mask = collate_batch(batch, xn_tr, xc_tr, y_tr)
            opt.zero_grad(set_to_none=True)
            loss = multitask_loss(model(xn, xc), yb, mask)
            loss.backward()
            nn.utils.clip_grad_norm_(model.parameters(), 2.0)
            opt.step()
            tot_loss += float(loss.item())
            n_steps += 1
        sched.step()
        tr_loss = tot_loss / max(n_steps, 1)

        p_va = predict_pitchnet(model, sl_va, xn_va, xc_va, y_va)
        va_m_d = {r["task"]: r["logloss"] for r in eval_metrics(y_va, p_va, "PitchNet", "val_2025")}
        val_score = va_m_d["whiff_given_swing"] + va_m_d["csw_composite"]
        elapsed = time.time() - t_ep
        print(
            f"Epoch {ep}/{n_epochs} ({elapsed:.1f}s) | tr_loss={tr_loss:.4f} | "
            f"val25 whiff_ll={va_m_d['whiff_given_swing']:.5f} cs_ll={va_m_d['called_strike_given_take']:.5f} "
            f"csw_ll={va_m_d['csw_composite']:.5f} k_ll={va_m_d['strikeout_pitch']:.5f}",
            flush=True,
        )
        curve_rows.append(
            {
                "epoch": ep,
                "train_multitask_loss": tr_loss,
                "val25_swing_ll": va_m_d["swing"],
                "val25_whiff_ll": va_m_d["whiff_given_swing"],
                "val25_cs_ll": va_m_d["called_strike_given_take"],
                "val25_csw_ll": va_m_d["csw_composite"],
                "val25_k_ll": va_m_d["strikeout_pitch"],
                "elapsed_sec": elapsed,
            }
        )
        if val_score < best_val_score:
            best_val_score = val_score
            best_state = {k: v.cpu().clone() for k, v in model.state_dict().items()}

    model.load_state_dict(best_state)
    torch.save(
        {
            "state_dict": best_state,
            "num_features": NUM_FEATURES,
            "cat_cardinalities": CAT_CARDINALITIES,
            "mu": mu,
            "sd": sd,
            "pitch_types": PITCH_TYPES,
            "d_model": 96,
            "num_layers": 2,
            "curve_rows": curve_rows,
        },
        "models/pitchnet_v1.pt",
    )
    write_rows_parquet(curve_rows, "data/gold/pitchnet_training_curve.parquet")

    p_te_pn = predict_pitchnet(model, sl_te, xn_te, xc_te, y_te)
    bench_rows = eval_metrics(y_te, p_te_pn, "PitchNet_CausalGRU", "test_2026")

    # 2. Matched-Feature XGBoost Hist Baseline (4 heads)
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
    write_rows_parquet(bench_rows, "data/gold/pitchnet_2026_pitch_level_benchmark.parquet")
    print("\n=== LOCKED 2026 OOS PITCH-LEVEL BENCHMARK ===")
    for r in bench_rows:
        print(
            f"  {r['model_id']:18s} | {r['task']:25s} | n={r['n_eval']:7d} | "
            f"LL={r['logloss']:.5f} | AUC={r['roc_auc']:.5f}",
            flush=True,
        )

    # 3. Export Interoperable Feature Bus via DuckDB SQL (zero pandas)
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
    con = duckdb.connect()
    bus_path = "data/silver/feature_bus/pitchnet_live_2026.parquet"
    Path(bus_path).parent.mkdir(parents=True, exist_ok=True)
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
