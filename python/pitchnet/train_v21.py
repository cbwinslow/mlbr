#!/usr/bin/env python3
"""EXP-068: Train PitchNet v2.1 (Discrete 4-Class BIP Softmax + Causal Batter
EV/HardHit Priors + Generative Next-Pitch Head + ONNX Export).

Usage:
  MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr python3 python/pitchnet/train_v21.py --smoke
  MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr python3 python/pitchnet/train_v21.py --full
"""
from __future__ import annotations

import argparse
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
from pitchnet.model import CAT_CARDINALITIES, PT_MAP, TRAIN_MAX_YEAR, VAL_YEAR
from pitchnet.model_v2 import CANON_PITCH_CLASSES, N_CANON_CLASSES
from pitchnet.model_v21 import (
    BIP_CLASSES,
    BIP_WOBA_WEIGHTS,
    N_BIP_CLASSES,
    NUM_FEATURES_V21,
    PitchNetV21,
    export_pitchnet_v21_onnx,
)
from pitchnet.train_and_export import build_outing_slices, iter_length_sorted_batches


def load_statcast_v21(lake_root: str, smoke: bool = False) -> dict[str, np.ndarray]:
    """Load 2020-2026 regular-season Hawk-Eye Statcast + causal prior-season batter kinematics & EV."""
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
      SELECT
        CAST(batter AS BIGINT) AS batter_id,
        CAST(game_year AS INTEGER) + 1 AS target_year,
        CAST((SUM(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN TRY_CAST(bat_speed AS DOUBLE) END) + 30.0 * 71.5) /
             (COUNT(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN 1 END) + 30.0) AS FLOAT) AS bat_speed_prior,
        CAST((SUM(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN TRY_CAST(swing_length AS DOUBLE) END) + 30.0 * 7.3) /
             (COUNT(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN 1 END) + 30.0) AS FLOAT) AS swing_length_prior,
        CAST((SUM(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) IS NOT NULL THEN TRY_CAST(launch_speed AS DOUBLE) END) + 30.0 * 88.5) /
             (COUNT(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) IS NOT NULL THEN 1 END) + 30.0) AS FLOAT) AS ev_prior,
        CAST((SUM(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) >= 95.0 THEN 1.0 ELSE 0.0 END) + 30.0 * 0.38) /
             (COUNT(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) IS NOT NULL THEN 1 END) + 30.0) AS FLOAT) AS hardhit_prior
      FROM read_parquet('{lake_root}/data/raw/statcast/statcast-202*.parquet', union_by_name=true)
      WHERE game_year BETWEEN 2020 AND 2025
        AND game_type = 'R'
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
        COALESCE(b.ev_prior, 88.5) AS ev_prior,
        COALESCE(b.hardhit_prior, 0.38) AS hardhit_prior,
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
        -- 4-class BIP target: 0=OUT, 1=1B, 2=XBH(2B/3B), 3=HR (-1 if not in_play)
        CASE
          WHEN s.description <> 'hit_into_play' THEN -1
          WHEN s.events = 'home_run' THEN 3
          WHEN s.events IN ('double', 'triple') THEN 2
          WHEN s.events = 'single' THEN 1
          ELSE 0
        END AS y_bip_cls,
        COALESCE(CAST(s.estimated_woba_using_speedangle AS FLOAT), 0.0) AS y_xwoba,
        CASE WHEN s.description = 'hit_into_play' AND s.estimated_woba_using_speedangle IS NOT NULL
             THEN 1 ELSE 0 END AS y_xwoba_valid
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
    print(f"Loaded {len(cols['game_pk']):,} Hawk-Eye pitches (v2.1) in {time.time() - t0:.1f}s", flush=True)
    return cols


def prepare_tensors_v21(cols: dict[str, np.ndarray], train_mask: np.ndarray):
    x_num = np.column_stack([cols[f].astype(np.float32) for f in NUM_FEATURES_V21])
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
        "bip_cls": cols["y_bip_cls"].astype(np.int64),
        "xwoba": cols["y_xwoba"].astype(np.float32),
        "xwoba_valid": cols["y_xwoba_valid"].astype(np.float32),
        "next_pt": cols["y_next_pt"].astype(np.int64),
    }
    return x_num, x_cat, next_ctx, targets, mu, sd


def collate_batch_v21(batch_slices, x_num, x_cat, next_ctx, targets):
    bsz = len(batch_slices)
    max_l = max(e - s for s, e in batch_slices)
    bn = np.zeros((bsz, max_l, x_num.shape[1]), dtype=np.float32)
    bc = np.zeros((bsz, max_l, x_cat.shape[1]), dtype=np.int64)
    bx = np.zeros((bsz, max_l, 3), dtype=np.float32)
    mask = np.zeros((bsz, max_l), dtype=np.float32)

    bt = {}
    for k in targets:
        if k in ("bip_cls", "next_pt"):
            arr = np.full((bsz, max_l), -1, dtype=np.int64)
        else:
            arr = np.zeros((bsz, max_l), dtype=np.float32)
        bt[k] = arr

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


def compute_loss_v21(bin_l, bip_l, nxt_l, mask, bt):
    eps = 1e-6
    m_all = mask
    m_sw = mask * bt["swing"]
    m_tk = mask * (1.0 - bt["swing"])

    l_sw = (F.binary_cross_entropy_with_logits(bin_l[..., 0], bt["swing"], reduction="none") * m_all).sum() / (m_all.sum() + eps)
    l_wh = (F.binary_cross_entropy_with_logits(bin_l[..., 1], bt["whiff"], reduction="none") * m_sw).sum() / (m_sw.sum() + eps)
    l_cs = (F.binary_cross_entropy_with_logits(bin_l[..., 2], bt["cs"], reduction="none") * m_tk).sum() / (m_tk.sum() + eps)
    l_k = (F.binary_cross_entropy_with_logits(bin_l[..., 3], bt["k"], reduction="none") * m_all).sum() / (m_all.sum() + eps)
    l_ip = (F.binary_cross_entropy_with_logits(bin_l[..., 4], bt["in_play"], reduction="none") * m_sw).sum() / (m_sw.sum() + eps)

    # 4-class discrete BIP softmax cross-entropy
    l_bip = F.cross_entropy(bip_l.reshape(-1, N_BIP_CLASSES), bt["bip_cls"].reshape(-1), ignore_index=-1)
    # 10-class next-pitch cross-entropy
    l_nxt = F.cross_entropy(nxt_l.reshape(-1, N_CANON_CLASSES), bt["next_pt"].reshape(-1), ignore_index=-1)

    return l_sw + l_wh + l_cs + l_k + l_ip + 1.5 * l_bip + 0.5 * l_nxt


@torch.no_grad()
def evaluate_v21(model, slices, x_num, x_cat, next_ctx, targets, batch_size: int = 256):
    model.eval()
    n_total = sum(e - s for s, e in slices)
    p_bin = np.empty((n_total, 5), dtype=np.float32)
    p_bip = np.empty((n_total, N_BIP_CLASSES), dtype=np.float32)
    p_nxt = np.empty((n_total, N_CANON_CLASSES), dtype=np.float32)
    y_all = {
        k: np.empty(n_total, dtype=np.int64 if k in ("bip_cls", "next_pt") else np.float32)
        for k in targets
    }

    pos = 0
    for batch in iter_length_sorted_batches(slices, batch_size=batch_size, shuffle=False, rng=np.random.default_rng(0)):
        bn, bc, bx, mask, bt = collate_batch_v21(batch, x_num, x_cat, next_ctx, targets)
        bl, bipl, nxtl = model(bn, bc, bx)
        pb = torch.sigmoid(bl).numpy()
        pbip = F.softmax(bipl, dim=-1).numpy()
        pnxt = F.softmax(nxtl, dim=-1).numpy()
        for i, (s, e) in enumerate(batch):
            L = e - s
            p_bin[pos:pos + L] = pb[i, :L]
            p_bip[pos:pos + L] = pbip[i, :L]
            p_nxt[pos:pos + L] = pnxt[i, :L]
            for k, arr in targets.items():
                y_all[k][pos:pos + L] = arr[s:e]
            pos += L

    def bin_m(y, p, m=None):
        if m is not None:
            y, p = y[m], p[m]
        pc = np.clip(p, 1e-7, 1.0 - 1e-7)
        return {
            "n": int(len(y)),
            "logloss": float(log_loss(y, pc, labels=[0, 1])),
            "brier": float(np.mean((pc - y) ** 2)),
            "auc": float(roc_auc_score(y, pc)) if len(np.unique(y)) == 2 else float("nan"),
        }

    sw_m = y_all["swing"] == 1.0
    tk_m = y_all["swing"] == 0.0
    bip_m = y_all["bip_cls"] >= 0
    xw_m = y_all["xwoba_valid"] == 1.0
    nx_m = y_all["next_pt"] >= 0

    res = {
        "swing": bin_m(y_all["swing"], p_bin[:, 0]),
        "whiff_given_swing": bin_m(y_all["whiff"], p_bin[:, 1], sw_m),
        "cs_given_take": bin_m(y_all["cs"], p_bin[:, 2], tk_m),
        "k_pitch": bin_m(y_all["k"], p_bin[:, 3]),
        "in_play_given_swing": bin_m(y_all["in_play"], p_bin[:, 4], sw_m),
    }

    # Discrete 4-class BIP metrics + derived HR | BIP and E[wOBA | BIP]
    yb = y_all["bip_cls"][bip_m]
    pb = np.clip(p_bip[bip_m], 1e-9, 1.0)
    pb = pb / pb.sum(axis=1, keepdims=True)
    p_true_b = pb[np.arange(len(yb)), yb]
    res["bip_4class"] = {
        "n": int(len(yb)),
        "logloss": float(-np.mean(np.log(p_true_b))),
        "brier": float(np.mean(np.sum(pb ** 2, axis=1) - 2.0 * p_true_b + 1.0)),
        "top1_acc": float(np.mean(np.argmax(pb, axis=1) == yb)),
    }
    res["hr_given_in_play"] = bin_m((yb == 3).astype(np.float32), pb[:, 3])

    # Analytical conditional mean E[wOBA | BIP] from 4-class probabilities
    w_vec = np.array(BIP_WOBA_WEIGHTS, dtype=np.float32)
    ewoba = p_bip[xw_m] @ w_vec
    yx = y_all["xwoba"][xw_m]
    res["ewoba_from_bip_softmax"] = {
        "n": int(len(yx)),
        "rmse": float(np.sqrt(np.mean((ewoba - yx) ** 2))),
        "mae": float(np.mean(np.abs(ewoba - yx))),
        "r2": float(1.0 - np.sum((ewoba - yx) ** 2) / max(np.sum((yx - yx.mean()) ** 2), 1e-12)),
    }

    # Next-pitch 10-class metrics
    yn = y_all["next_pt"][nx_m]
    pn = np.clip(p_nxt[nx_m], 1e-9, 1.0)
    pn = pn / pn.sum(axis=1, keepdims=True)
    p_true_n = pn[np.arange(len(yn)), yn]
    top2_idx = np.argpartition(-pn, 2, axis=1)[:, :2]
    res["next_pitch_10class"] = {
        "n": int(len(yn)),
        "logloss": float(-np.mean(np.log(p_true_n))),
        "brier": float(np.mean(np.sum(pn ** 2, axis=1) - 2.0 * p_true_n + 1.0)),
        "top1_acc": float(np.mean(np.argmax(pn, axis=1) == yn)),
        "top2_acc": float(np.mean((top2_idx[:, 0] == yn) | (top2_idx[:, 1] == yn))),
    }

    res["val_composite"] = (
        res["swing"]["logloss"]
        + res["whiff_given_swing"]["logloss"]
        + res["cs_given_take"]["logloss"]
        + res["k_pitch"]["logloss"]
        + res["in_play_given_swing"]["logloss"]
        + 1.5 * res["bip_4class"]["logloss"]
        + 0.5 * res["next_pitch_10class"]["logloss"]
    )
    return res


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--smoke", action="store_true")
    parser.add_argument("--full", action="store_true")
    parser.add_argument("--epochs", type=int, default=None)
    args = parser.parse_args()

    smoke = not args.full
    epochs = args.epochs if args.epochs is not None else (2 if smoke else 5)
    batch_size_tr = 128 if smoke else 256
    torch.set_num_threads(min(os.cpu_count() or 8, 20))
    torch.manual_seed(2026068)
    rng = np.random.default_rng(2026068)

    lake_root = os.environ.get("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
    repo_root = Path(__file__).resolve().parents[2]
    print(f"=== EXP-068: PitchNet v2.1 Training [{'SMOKE' if smoke else 'FULL'} | epochs={epochs}] ===", flush=True)

    cols = load_statcast_v21(lake_root, smoke=smoke)
    yrs = cols["game_year"]
    tr_mask = yrs <= TRAIN_MAX_YEAR
    x_num, x_cat, next_ctx, targets, mu, sd = prepare_tensors_v21(cols, tr_mask)
    all_slices = build_outing_slices(cols["game_pk"], cols["pitcher_id"], max_len=128)
    tr_slices = [s for s in all_slices if yrs[s[0]] <= TRAIN_MAX_YEAR]
    va_slices = [s for s in all_slices if yrs[s[0]] == VAL_YEAR]
    te_slices = [s for s in all_slices if yrs[s[0]] > VAL_YEAR]

    model = PitchNetV21(n_num=len(NUM_FEATURES_V21), d_model=128, num_layers=2, dropout=0.10)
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
            bn, bc, bx, mask, bt = collate_batch_v21(batch, x_num, x_cat, next_ctx, targets)
            opt.zero_grad(set_to_none=True)
            bl, bipl, nxtl = model(bn, bc, bx)
            loss = compute_loss_v21(bl, bipl, nxtl, mask, bt)
            loss.backward()
            nn.utils.clip_grad_norm_(model.parameters(), 1.0)
            opt.step()
            loss_sum += float(loss.item())
            n_steps += 1
        sched.step()

        va_m = evaluate_v21(model, va_slices, x_num, x_cat, next_ctx, targets)
        comp = va_m["val_composite"]
        print(
            f"Epoch {ep}/{epochs} [{time.time() - t_ep:.1f}s] | val_comp={comp:.4f} | "
            f"whiff_LL={va_m['whiff_given_swing']['logloss']:.4f} | "
            f"bip4_LL={va_m['bip_4class']['logloss']:.4f} | "
            f"hr_AUC={va_m['hr_given_in_play']['auc']:.4f} | "
            f"ewoba_R2={va_m['ewoba_from_bip_softmax']['r2']:+.4f} (RMSE={va_m['ewoba_from_bip_softmax']['rmse']:.4f}) | "
            f"next_LL={va_m['next_pitch_10class']['logloss']:.4f}",
            flush=True,
        )
        curve_rows.append({
            "epoch": ep,
            "train_loss": loss_sum / max(n_steps, 1),
            "val_composite": comp,
            "val_bip4_ll": va_m["bip_4class"]["logloss"],
            "val_hr_auc": va_m["hr_given_in_play"]["auc"],
            "val_ewoba_r2": va_m["ewoba_from_bip_softmax"]["r2"],
            "val_ewoba_rmse": va_m["ewoba_from_bip_softmax"]["rmse"],
            "val_next_ll": va_m["next_pitch_10class"]["logloss"],
        })
        if comp < best_val:
            best_val = comp
            best_state = {k: v.detach().cpu().clone() for k, v in model.state_dict().items()}

    model.load_state_dict(best_state)
    te_m = evaluate_v21(model, te_slices, x_num, x_cat, next_ctx, targets)
    print("\n=== LOCKED 2026 OOS EVALUATION (PitchNet v2.1) ===", flush=True)
    for head, vals in te_m.items():
        if isinstance(vals, dict):
            print(f"  {head:24s}: {vals}", flush=True)

    suffix = "_smoke" if smoke else ""
    pt_path = repo_root / "models" / f"pitchnet_v21{suffix}.pt"
    onnx_path = repo_root / "models" / f"pitchnet_v21{suffix}.onnx"
    torch.save(
        {
            "state_dict": best_state,
            "d_model": 128,
            "num_features": NUM_FEATURES_V21,
            "bip_classes": BIP_CLASSES,
            "canon_classes": CANON_PITCH_CLASSES,
            "scaler_mean": mu,
            "scaler_sd": sd,
            "test_2026_metrics": te_m,
        },
        pt_path,
    )
    export_pitchnet_v21_onnx(model, onnx_path)

    import onnxruntime as ort
    sess = ort.InferenceSession(str(onnx_path), providers=["CPUExecutionProvider"])
    b0 = te_slices[:8]
    bn0, bc0, bx0, _, _ = collate_batch_v21(b0, x_num, x_cat, next_ctx, targets)
    with torch.no_grad():
        pt_b, pt_bip, pt_n = model.eval()(bn0, bc0, bx0)
    ort_b, ort_bip, ort_n = sess.run(None, {"x_num": bn0.numpy(), "x_cat": bc0.numpy(), "next_ctx": bx0.numpy()})
    max_diff = max(
        float(np.max(np.abs(pt_b.numpy() - ort_b))),
        float(np.max(np.abs(pt_bip.numpy() - ort_bip))),
        float(np.max(np.abs(pt_n.numpy() - ort_n))),
    )
    print(f"ONNX v2.1 verified ({onnx_path.name}, {onnx_path.stat().st_size / 1024:.1f} KB): max_diff={max_diff:.2e}", flush=True)
    assert max_diff < 1e-4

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
    write_rows_parquet(bench_rows, gold_dir / f"pitchnet_v21_2026_benchmark{suffix}.parquet")
    write_rows_parquet(curve_rows, gold_dir / f"pitchnet_v21_training_curve{suffix}.parquet")
    print(f"=== EXP-068 PitchNet v2.1 [{'SMOKE' if smoke else 'FULL'}] COMPLETE ===", flush=True)


if __name__ == "__main__":
    main()
