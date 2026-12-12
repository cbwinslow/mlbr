#!/usr/bin/env python3
"""EXP-067 / SPEC-67: Train PitchNet v2 (8-Head Multi-Task Causal GRU with
Contact-Quality / Run-Value Heads, Generative 10-Class Next-Pitch Head,
Causal Batter Biomechanics Conditioning & ONNX Export).

Usage:
  MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr python3 python/pitchnet/train_v2.py --smoke
  MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr python3 python/pitchnet/train_v2.py --full
"""
from __future__ import annotations

import argparse
import math
import os
import sys
import time
from pathlib import Path

import duckdb
import numpy as np
import torch
import torch.nn as nn
import torch.nn.functional as F
from sklearn.metrics import log_loss, roc_auc_score

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from pitchnet.io_utils import write_rows_parquet
from pitchnet.model import (
    CAT_CARDINALITIES,
    PT_MAP,
    TRAIN_MAX_YEAR,
    VAL_YEAR,
)
from pitchnet.model_v2 import (
    CANON_PITCH_CLASSES,
    CANON_PT_MAP,
    N_CANON_CLASSES,
    NUM_FEATURES_V2,
    PitchNetV2,
    export_pitchnet_v2_onnx,
)
from pitchnet.train_and_export import build_outing_slices, iter_length_sorted_batches


def load_statcast_v2(lake_root: str, smoke: bool = False) -> dict[str, np.ndarray]:
    """Load 2020-2026 regular-season Hawk-Eye Statcast + causal prior-season batter biomechanics."""
    t0 = time.time()
    con = duckdb.connect()
    con.execute("PRAGMA threads=16")

    pt_case = " ".join([f"WHEN s.pitch_type = '{pt}' THEN {idx}" for pt, idx in PT_MAP.items()])
    canon_case = " ".join([
        "WHEN UPPER(TRIM(s.pitch_type)) IN ('FF','FA') THEN 0",
        "WHEN UPPER(TRIM(s.pitch_type)) = 'SI' THEN 1",
        "WHEN UPPER(TRIM(s.pitch_type)) = 'FC' THEN 2",
        "WHEN UPPER(TRIM(s.pitch_type)) IN ('SL','SV') THEN 3",
        "WHEN UPPER(TRIM(s.pitch_type)) = 'ST' THEN 4",
        "WHEN UPPER(TRIM(s.pitch_type)) = 'CU' THEN 5",
        "WHEN UPPER(TRIM(s.pitch_type)) = 'KC' THEN 6",
        "WHEN UPPER(TRIM(s.pitch_type)) = 'CH' THEN 7",
        "WHEN UPPER(TRIM(s.pitch_type)) = 'FS' THEN 8",
        "ELSE 9",
    ])
    smoke_filter = "AND s.game_year >= 2024 AND MOD(CAST(s.game_pk AS BIGINT), 12) = 0" if smoke else ""

    sql = f"""
    WITH bio_lag AS (
      -- Strictly prior-season (season + 1) EB-shrunk batter swing kinematics (zero leakage)
      SELECT
        CAST(batter AS BIGINT) AS batter_id,
        CAST(game_year AS INTEGER) + 1 AS target_year,
        CAST((SUM(CAST(bat_speed AS DOUBLE)) + 30.0 * 71.5) / (COUNT(bat_speed) + 30.0) AS FLOAT) AS bat_speed_prior,
        CAST((SUM(CAST(swing_length AS DOUBLE)) + 30.0 * 7.3) / (COUNT(swing_length) + 30.0) AS FLOAT) AS swing_length_prior
      FROM read_parquet('{lake_root}/data/raw/statcast/statcast-202*.parquet', union_by_name=true)
      WHERE game_year BETWEEN 2020 AND 2025
        AND game_type = 'R'
        AND bat_speed IS NOT NULL
        AND swing_length IS NOT NULL
        AND CAST(bat_speed AS DOUBLE) >= 55.0
      GROUP BY 1, 2
    ),
    base AS (
      SELECT
        CAST(s.game_pk AS BIGINT) AS game_pk,
        CAST(s.game_year AS INTEGER) AS game_year,
        CAST(s.pitcher AS BIGINT) AS pitcher_id,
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
        CASE {pt_case} ELSE 0 END AS pitch_type_idx,
        CASE {canon_case} END AS canon_pt_idx,
        CASE WHEN s.p_throws = 'R' THEN 1 WHEN s.p_throws = 'L' THEN 2 ELSE 0 END AS p_throws_idx,
        CASE WHEN s.stand = 'R' THEN 1 WHEN s.stand = 'L' THEN 2 ELSE 0 END AS stand_idx,
        LEAST(GREATEST(COALESCE(CAST(s.balls AS INTEGER), 0), 0), 4) AS balls_idx,
        LEAST(GREATEST(COALESCE(CAST(s.strikes AS INTEGER), 0), 0), 3) AS strikes_idx,
        LEAST(GREATEST(COALESCE(CAST(s.outs_when_up AS INTEGER), 0), 0), 3) AS outs_idx,
        (CASE WHEN s.on_1b IS NOT NULL THEN 1 ELSE 0 END) +
        (CASE WHEN s.on_2b IS NOT NULL THEN 2 ELSE 0 END) +
        (CASE WHEN s.on_3b IS NOT NULL THEN 4 ELSE 0 END) AS base_state_idx,
        LEAST(GREATEST(COALESCE(CAST(s.inning AS INTEGER), 1), 1), 10) AS inning_idx,
        CASE WHEN s.description IN ('swinging_strike','swinging_strike_blocked','foul','foul_tip',
                                    'hit_into_play','foul_bunt','missed_bunt','bunt_foul_tip')
             THEN 1 ELSE 0 END AS y_swing,
        CASE WHEN s.description IN ('swinging_strike','swinging_strike_blocked','foul_tip',
                                    'missed_bunt','bunt_foul_tip')
             THEN 1 ELSE 0 END AS y_whiff,
        CASE WHEN s.description = 'called_strike' THEN 1 ELSE 0 END AS y_cs,
        CASE WHEN s.events LIKE 'strikeout%' THEN 1 ELSE 0 END AS y_k,
        CASE WHEN s.description = 'hit_into_play' THEN 1 ELSE 0 END AS y_in_play,
        COALESCE(CAST(s.estimated_woba_using_speedangle AS FLOAT), 0.0) AS y_xwoba,
        CASE WHEN s.description = 'hit_into_play' AND s.estimated_woba_using_speedangle IS NOT NULL
             THEN 1 ELSE 0 END AS y_xwoba_valid,
        CASE WHEN s.events = 'home_run' THEN 1 ELSE 0 END AS y_hr
      FROM read_parquet('{lake_root}/data/raw/statcast/statcast-202*.parquet', union_by_name=true) s
      LEFT JOIN bio_lag b
        ON CAST(s.batter AS BIGINT) = b.batter_id
       AND CAST(s.game_year AS INTEGER) = b.target_year
      WHERE s.game_year BETWEEN 2020 AND 2026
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
        -- Strictly causal next-pitch targets within the same pitcher outing
        COALESCE(LEAD(canon_pt_idx) OVER w, -1) AS y_next_pt,
        CAST(COALESCE(LEAD(balls_idx) OVER w, 0) / 3.0 AS FLOAT) AS next_balls_norm,
        CAST(COALESCE(LEAD(strikes_idx) OVER w, 0) / 2.0 AS FLOAT) AS next_strikes_norm,
        CAST(CASE WHEN LEAD(at_bat_number) OVER w = at_bat_number THEN 1.0 ELSE 0.0 END AS FLOAT) AS next_same_pa
      FROM base
      WINDOW w AS (PARTITION BY game_pk, pitcher_id ORDER BY at_bat_number ASC, pitch_number ASC)
    )
    SELECT * FROM seq
    ORDER BY game_year, game_pk, pitcher_id, at_bat_number, pitch_number
    """
    cols = con.execute(sql).fetchnumpy()
    con.close()
    print(f"Loaded {len(cols['game_pk']):,} Hawk-Eye pitches (v2) in {time.time() - t0:.1f}s", flush=True)
    return cols


def prepare_tensors(cols: dict[str, np.ndarray], train_mask: np.ndarray):
    """Stack numeric, categorical, next-context, and targets; fit scaler strictly on train."""
    x_num = np.column_stack([cols[f].astype(np.float32) for f in NUM_FEATURES_V2])
    # Replace any non-finite values with 0 before scaling
    x_num = np.nan_to_num(x_num, nan=0.0, posinf=0.0, neginf=0.0)
    mu = x_num[train_mask].mean(axis=0).astype(np.float32)
    sd = x_num[train_mask].std(axis=0).astype(np.float32)
    sd = np.where(sd < 1e-6, 1.0, sd).astype(np.float32)
    x_num = np.clip((x_num - mu) / sd, -8.0, 8.0).astype(np.float32)

    cat_names = list(CAT_CARDINALITIES.keys())
    x_cat = np.column_stack([cols[c].astype(np.int64) for c in cat_names])
    next_ctx = np.column_stack([
        cols["next_balls_norm"].astype(np.float32),
        cols["next_strikes_norm"].astype(np.float32),
        cols["next_same_pa"].astype(np.float32),
    ])
    targets = {
        "swing": cols["y_swing"].astype(np.float32),
        "whiff": cols["y_whiff"].astype(np.float32),
        "cs": cols["y_cs"].astype(np.float32),
        "k": cols["y_k"].astype(np.float32),
        "in_play": cols["y_in_play"].astype(np.float32),
        "xwoba": cols["y_xwoba"].astype(np.float32),
        "xwoba_valid": cols["y_xwoba_valid"].astype(np.float32),
        "hr": cols["y_hr"].astype(np.float32),
        "next_pt": cols["y_next_pt"].astype(np.int64),
    }
    return x_num, x_cat, next_ctx, targets, mu, sd


def collate_batch(batch_slices, x_num, x_cat, next_ctx, targets):
    bsz = len(batch_slices)
    max_l = max(e - s for s, e in batch_slices)
    bn = np.zeros((bsz, max_l, x_num.shape[1]), dtype=np.float32)
    bc = np.zeros((bsz, max_l, x_cat.shape[1]), dtype=np.int64)
    bx = np.zeros((bsz, max_l, 3), dtype=np.float32)
    mask = np.zeros((bsz, max_l), dtype=np.float32)

    bt = {
        k: np.zeros((bsz, max_l), dtype=np.int64 if k == "next_pt" else np.float32)
        for k in targets
    }
    bt["next_pt"].fill(-1)

    for i, (s, e) in enumerate(batch_slices):
        L = e - s
        bn[i, :L] = x_num[s:e]
        bc[i, :L] = x_cat[s:e]
        bx[i, :L] = next_ctx[s:e]
        mask[i, :L] = 1.0
        for k, arr in targets.items():
            bt[k][i, :L] = arr[s:e]

    return (
        torch.from_numpy(bn),
        torch.from_numpy(bc),
        torch.from_numpy(bx),
        torch.from_numpy(mask),
        {k: torch.from_numpy(v) for k, v in bt.items()},
    )


def compute_multitask_loss(out_logits, nxt_logits, mask, bt):
    eps = 1e-6
    m_all = mask
    m_sw = mask * bt["swing"]
    m_tk = mask * (1.0 - bt["swing"])
    m_ip = mask * bt["in_play"]
    m_xw = mask * bt["xwoba_valid"]

    l_sw = (F.binary_cross_entropy_with_logits(out_logits[..., 0], bt["swing"], reduction="none") * m_all).sum() / (m_all.sum() + eps)
    l_wh = (F.binary_cross_entropy_with_logits(out_logits[..., 1], bt["whiff"], reduction="none") * m_sw).sum() / (m_sw.sum() + eps)
    l_cs = (F.binary_cross_entropy_with_logits(out_logits[..., 2], bt["cs"], reduction="none") * m_tk).sum() / (m_tk.sum() + eps)
    l_k = (F.binary_cross_entropy_with_logits(out_logits[..., 3], bt["k"], reduction="none") * m_all).sum() / (m_all.sum() + eps)
    l_ip = (F.binary_cross_entropy_with_logits(out_logits[..., 4], bt["in_play"], reduction="none") * m_sw).sum() / (m_sw.sum() + eps)

    xw_pred = 2.0 * torch.sigmoid(out_logits[..., 5])
    l_xw = (F.huber_loss(xw_pred, bt["xwoba"], delta=0.25, reduction="none") * m_xw).sum() / (m_xw.sum() + eps)
    l_hr = (F.binary_cross_entropy_with_logits(out_logits[..., 6], bt["hr"], reduction="none") * m_ip).sum() / (m_ip.sum() + eps)

    # Next-pitch cross-entropy over valid transitions (y_next_pt >= 0)
    nxt_flat = nxt_logits.reshape(-1, N_CANON_CLASSES)
    tgt_flat = bt["next_pt"].reshape(-1)
    l_nxt = F.cross_entropy(nxt_flat, tgt_flat, ignore_index=-1)

    total = l_sw + l_wh + l_cs + l_k + l_ip + 2.0 * l_xw + l_hr + 0.5 * l_nxt
    return total


@torch.no_grad()
def evaluate_split(model, slices, x_num, x_cat, next_ctx, targets, batch_size: int = 256):
    model.eval()
    n_total = sum(e - s for s, e in slices)
    p_out = np.empty((n_total, 7), dtype=np.float32)
    p_nxt = np.empty((n_total, N_CANON_CLASSES), dtype=np.float32)
    y_all = {k: np.empty(n_total, dtype=np.int64 if k == "next_pt" else np.float32) for k in targets}

    pos = 0
    for batch in iter_length_sorted_batches(slices, batch_size=batch_size, shuffle=False, rng=np.random.default_rng(0)):
        bn, bc, bx, mask, bt = collate_batch(batch, x_num, x_cat, next_ctx, targets)
        out_l, nxt_l = model(bn, bc, bx)
        probs_bin = torch.sigmoid(out_l).numpy()
        probs_bin[..., 5] = 2.0 * probs_bin[..., 5]  # xwOBA in [0, 2.0]
        probs_nxt = F.softmax(nxt_l, dim=-1).numpy()

        for i, (s, e) in enumerate(batch):
            L = e - s
            p_out[pos:pos + L] = probs_bin[i, :L]
            p_nxt[pos:pos + L] = probs_nxt[i, :L]
            for k, arr in targets.items():
                y_all[k][pos:pos + L] = arr[s:e]
            pos += L

    def bin_metrics(y, p, idx_mask=None):
        if idx_mask is not None:
            y = y[idx_mask]
            p = p[idx_mask]
        pc = np.clip(p, 1e-7, 1.0 - 1e-7)
        return {
            "n": int(len(y)),
            "logloss": float(log_loss(y, pc, labels=[0, 1])),
            "brier": float(np.mean((pc - y) ** 2)),
            "auc": float(roc_auc_score(y, pc)) if len(np.unique(y)) == 2 else float("nan"),
        }

    sw_m = y_all["swing"] == 1.0
    tk_m = y_all["swing"] == 0.0
    ip_m = y_all["in_play"] == 1.0
    xw_m = y_all["xwoba_valid"] == 1.0
    nx_m = y_all["next_pt"] >= 0

    res = {
        "swing": bin_metrics(y_all["swing"], p_out[:, 0]),
        "whiff_given_swing": bin_metrics(y_all["whiff"], p_out[:, 1], sw_m),
        "cs_given_take": bin_metrics(y_all["cs"], p_out[:, 2], tk_m),
        "k_pitch": bin_metrics(y_all["k"], p_out[:, 3]),
        "in_play_given_swing": bin_metrics(y_all["in_play"], p_out[:, 4], sw_m),
        "hr_given_in_play": bin_metrics(y_all["hr"], p_out[:, 6], ip_m),
    }

    # xwOBA | in_play continuous metrics
    yx = y_all["xwoba"][xw_m]
    px = p_out[:, 5][xw_m]
    rmse_xw = float(np.sqrt(np.mean((px - yx) ** 2)))
    mae_xw = float(np.mean(np.abs(px - yx)))
    r2_xw = float(1.0 - np.sum((px - yx) ** 2) / max(np.sum((yx - yx.mean()) ** 2), 1e-12))
    res["xwoba_given_in_play"] = {"n": int(len(yx)), "rmse": rmse_xw, "mae": mae_xw, "r2": r2_xw}

    # Next-pitch 10-class metrics (directly comparable to EXP-065!)
    yn = y_all["next_pt"][nx_m]
    pn = np.clip(p_nxt[nx_m], 1e-9, 1.0)
    pn = pn / pn.sum(axis=1, keepdims=True)
    p_true = pn[np.arange(len(yn)), yn]
    mc_ll = float(-np.mean(np.log(p_true)))
    mc_brier = float(np.mean(np.sum(pn ** 2, axis=1) - 2.0 * p_true + 1.0))
    top2_idx = np.argpartition(-pn, 2, axis=1)[:, :2]
    top1_idx = np.argmax(pn, axis=1)
    top1 = float(np.mean(top1_idx == yn))
    top2 = float(np.mean((top2_idx[:, 0] == yn) | (top2_idx[:, 1] == yn)))
    res["next_pitch_10class"] = {
        "n": int(len(yn)),
        "logloss": mc_ll,
        "brier": mc_brier,
        "top1_acc": top1,
        "top2_acc": top2,
    }

    # Composite validation score (lower is better)
    res["val_composite"] = (
        res["swing"]["logloss"]
        + res["whiff_given_swing"]["logloss"]
        + res["cs_given_take"]["logloss"]
        + res["k_pitch"]["logloss"]
        + res["in_play_given_swing"]["logloss"]
        + 2.0 * res["xwoba_given_in_play"]["rmse"]
        + res["hr_given_in_play"]["logloss"]
        + 0.5 * res["next_pitch_10class"]["logloss"]
    )
    return res


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--smoke", action="store_true")
    parser.add_argument("--full", action="store_true")
    parser.add_argument("--epochs", type=int, default=None)
    parser.add_argument("--d-model", type=int, default=128)
    args = parser.parse_args()

    smoke = not args.full
    epochs = args.epochs if args.epochs is not None else (2 if smoke else 5)
    batch_size_tr = 128 if smoke else 256
    torch.set_num_threads(min(os.cpu_count() or 8, 20))
    torch.manual_seed(2026067)
    rng = np.random.default_rng(2026067)

    lake_root = os.environ.get("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
    repo_root = Path(__file__).resolve().parents[2]
    print(f"=== EXP-067: PitchNet v2 Training [{'SMOKE' if smoke else 'FULL'} | epochs={epochs} | d_model={args.d_model}] ===", flush=True)

    cols = load_statcast_v2(lake_root, smoke=smoke)
    yrs = cols["game_year"]
    tr_mask = yrs <= TRAIN_MAX_YEAR
    va_mask = yrs == VAL_YEAR
    te_mask = yrs > VAL_YEAR

    x_num, x_cat, next_ctx, targets, mu, sd = prepare_tensors(cols, tr_mask)
    all_slices = build_outing_slices(cols["game_pk"], cols["pitcher_id"], max_len=128)
    tr_slices = [s for s in all_slices if yrs[s[0]] <= TRAIN_MAX_YEAR]
    va_slices = [s for s in all_slices if yrs[s[0]] == VAL_YEAR]
    te_slices = [s for s in all_slices if yrs[s[0]] > VAL_YEAR]
    print(f"Slices -> Train: {len(tr_slices):,} | Val (2025): {len(va_slices):,} | Test (2026): {len(te_slices):,}", flush=True)

    model = PitchNetV2(n_num=len(NUM_FEATURES_V2), d_model=args.d_model, num_layers=2, dropout=0.10)
    opt = torch.optim.AdamW(model.parameters(), lr=2.5e-3, weight_decay=1e-4)
    sched = torch.optim.lr_scheduler.CosineAnnealingLR(opt, T_max=epochs, eta_min=2e-4)

    best_val = float("inf")
    best_state = None
    curve_rows = []

    for ep in range(1, epochs + 1):
        t_ep = time.time()
        model.train()
        loss_sum = 0.0
        n_steps = 0
        for batch in iter_length_sorted_batches(tr_slices, batch_size=batch_size_tr, shuffle=True, rng=rng):
            bn, bc, bx, mask, bt = collate_batch(batch, x_num, x_cat, next_ctx, targets)
            opt.zero_grad(set_to_none=True)
            out_l, nxt_l = model(bn, bc, bx)
            loss = compute_multitask_loss(out_l, nxt_l, mask, bt)
            loss.backward()
            nn.utils.clip_grad_norm_(model.parameters(), 1.0)
            opt.step()
            loss_sum += float(loss.item())
            n_steps += 1
        sched.step()

        va_m = evaluate_split(model, va_slices, x_num, x_cat, next_ctx, targets)
        comp = va_m["val_composite"]
        print(
            f"Epoch {ep}/{epochs} [{time.time() - t_ep:.1f}s] | train_loss={loss_sum/max(n_steps,1):.4f} | "
            f"val_comp={comp:.4f} | whiff_LL={va_m['whiff_given_swing']['logloss']:.4f} | "
            f"inplay_LL={va_m['in_play_given_swing']['logloss']:.4f} | "
            f"xwoba_RMSE={va_m['xwoba_given_in_play']['rmse']:.4f} | "
            f"hr_AUC={va_m['hr_given_in_play']['auc']:.4f} | "
            f"next_LL={va_m['next_pitch_10class']['logloss']:.4f} (Top1={va_m['next_pitch_10class']['top1_acc']*100:.1f}%)",
            flush=True,
        )
        curve_rows.append({
            "epoch": ep,
            "train_loss": loss_sum / max(n_steps, 1),
            "val_composite": comp,
            "val_whiff_ll": va_m["whiff_given_swing"]["logloss"],
            "val_in_play_ll": va_m["in_play_given_swing"]["logloss"],
            "val_xwoba_rmse": va_m["xwoba_given_in_play"]["rmse"],
            "val_hr_auc": va_m["hr_given_in_play"]["auc"],
            "val_next_ll": va_m["next_pitch_10class"]["logloss"],
            "val_next_top1": va_m["next_pitch_10class"]["top1_acc"],
        })
        if comp < best_val:
            best_val = comp
            best_state = {k: v.detach().cpu().clone() for k, v in model.state_dict().items()}

    model.load_state_dict(best_state)
    te_m = evaluate_split(model, te_slices, x_num, x_cat, next_ctx, targets)
    print("\n=== LOCKED 2026 OOS EVALUATION (PitchNet v2) ===", flush=True)
    for head, vals in te_m.items():
        if isinstance(vals, dict):
            print(f"  {head:22s}: {vals}", flush=True)

    # Export PyTorch checkpoint & ONNX graph + runtime parity verification
    suffix = "_smoke" if smoke else ""
    pt_path = repo_root / "models" / f"pitchnet_v2{suffix}.pt"
    onnx_path = repo_root / "models" / f"pitchnet_v2{suffix}.onnx"
    torch.save(
        {
            "state_dict": best_state,
            "d_model": args.d_model,
            "num_features": NUM_FEATURES_V2,
            "canon_classes": CANON_PITCH_CLASSES,
            "scaler_mean": mu,
            "scaler_sd": sd,
            "test_2026_metrics": te_m,
        },
        pt_path,
    )
    export_pitchnet_v2_onnx(model, onnx_path)

    import onnxruntime as ort
    sess = ort.InferenceSession(str(onnx_path), providers=["CPUExecutionProvider"])
    b0 = te_slices[:8]
    bn0, bc0, bx0, _, _ = collate_batch(b0, x_num, x_cat, next_ctx, targets)
    with torch.no_grad():
        pt_o, pt_n = model.eval()(bn0, bc0, bx0)
    ort_o, ort_n = sess.run(None, {"x_num": bn0.numpy(), "x_cat": bc0.numpy(), "next_ctx": bx0.numpy()})
    max_diff = max(float(np.max(np.abs(pt_o.numpy() - ort_o))), float(np.max(np.abs(pt_n.numpy() - ort_n))))
    print(f"ONNX Export verified ({onnx_path.name}, {onnx_path.stat().st_size / 1024:.1f} KB): max |PyTorch - ORT| = {max_diff:.2e}", flush=True)
    assert max_diff < 1e-4, f"ONNX parity exceeded threshold: {max_diff}"

    # Write Gold Parquet benchmark & training curve
    gold_dir = Path(lake_root) / "data" / "gold"
    gold_dir.mkdir(parents=True, exist_ok=True)
    bench_rows = []
    for head, vals in te_m.items():
        if isinstance(vals, dict):
            bench_rows.append({
                "head": head,
                "n": int(vals["n"]),
                "logloss": float(vals.get("logloss", float("nan"))),
                "brier": float(vals.get("brier", float("nan"))),
                "auc": float(vals.get("auc", float("nan"))),
                "rmse": float(vals.get("rmse", float("nan"))),
                "mae": float(vals.get("mae", float("nan"))),
                "r2": float(vals.get("r2", float("nan"))),
                "top1_acc": float(vals.get("top1_acc", float("nan"))),
                "top2_acc": float(vals.get("top2_acc", float("nan"))),
                "onnx_max_diff": max_diff,
            })
    write_rows_parquet(bench_rows, gold_dir / f"pitchnet_v2_2026_benchmark{suffix}.parquet")
    write_rows_parquet(curve_rows, gold_dir / f"pitchnet_v2_training_curve{suffix}.parquet")
    print(f"=== EXP-067 [{'SMOKE' if smoke else 'FULL'}] COMPLETE ===", flush=True)


if __name__ == "__main__":
    main()
