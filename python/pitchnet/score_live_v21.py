"""Pure-ONNX real-time / single-game causal PitchNet v2.1 scorer (zero PyTorch).

Scores MLB Stats API live-feed or Statcast pitch rows using `models/pitchnet_v21.onnx`
and `models/pitchnet_v21_meta.json` via `onnxruntime` + `numpy`, emitting strictly
causal end-of-inning cumulative checkpoints matching Silver `v_statcast_pitchnet_v21`
and `EXP-071` / `ADR-070`:
  - game_pk, pitcher_id, half_inning, inning
  - pn21_n_cum, pn21_csw_cum, pn21_whiff_cum, pn21_k_cum
  - pn21_ewoba_cum, pn21_ent_cum, pn21_csw_delta_inn

Usage:
  python3 -m python.pitchnet.score_live_v21 \
    --input live_pitches.csv \
    --output pitchnet_v21_checkpoints.csv \
    --onnx models/pitchnet_v21.onnx \
    --meta models/pitchnet_v21_meta.json
"""
from __future__ import annotations

import argparse
import csv
import json
import math
import sys
from pathlib import Path
from typing import Any

import numpy as np
import onnxruntime as ort

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from pitchnet.io_utils import write_rows_csv, write_rows_parquet

PITCH_TYPES = [
    "FF", "SI", "FC", "SL", "ST", "CU", "KC", "CH", "FS", "SV", "KN", "EP", "SC", "FO", "CS",
]
PT_MAP = {pt: i + 1 for i, pt in enumerate(PITCH_TYPES)}  # 0 = unknown/other
BIP_WOBA_WEIGHTS = np.array([0.0, 0.89, 1.29, 2.08], dtype=np.float32)

DEFAULT_BAT_SPEED_PRIOR = 71.5
DEFAULT_SWING_LEN_PRIOR = 7.3
DEFAULT_EV_PRIOR = 88.5
DEFAULT_HARDHIT_PRIOR = 0.38

CHECKPOINT_FIELDS_V21 = [
    "game_pk",
    "pitcher_id",
    "half_inning",
    "inning",
    "pn21_n_cum",
    "pn21_csw_cum",
    "pn21_csw_marginal_cum",
    "pn21_whiff_cum",
    "pn21_k_cum",
    "pn21_ewoba_cum",
    "pn21_ent_cum",
    "pn21_csw_delta_inn",
]

_ONNX_CACHE: dict[tuple[str, str], tuple[ort.InferenceSession, np.ndarray, np.ndarray, list[str]]] = {}


def _sigmoid_np(x: np.ndarray) -> np.ndarray:
    return 1.0 / (1.0 + np.exp(-np.clip(x, -30.0, 30.0)))


def _softmax_np(x: np.ndarray) -> np.ndarray:
    x_shift = x - np.max(x, axis=-1, keepdims=True)
    ex = np.exp(np.clip(x_shift, -30.0, 0.0))
    return ex / np.sum(ex, axis=-1, keepdims=True)


def _as_float(row: dict[str, Any], keys: tuple[str, ...], default: float) -> float:
    for k in keys:
        v = row.get(k)
        if v is not None and v != "" and v != "NA":
            try:
                f = float(v)
                if math.isfinite(f):
                    return f
            except (TypeError, ValueError):
                pass
    return default


def _as_int(row: dict[str, Any], keys: tuple[str, ...], default: int) -> int:
    for k in keys:
        v = row.get(k)
        if v is not None and v != "" and v != "NA":
            try:
                return int(float(v))
            except (TypeError, ValueError):
                pass
    return default


def _as_str(row: dict[str, Any], keys: tuple[str, ...], default: str = "") -> str:
    for k in keys:
        v = row.get(k)
        if v is not None and v != "" and v != "NA":
            return str(v).strip()
    return default


def load_pitchnet_v21_onnx(
    onnx_path: str | Path,
    meta_path: str | Path,
) -> tuple[ort.InferenceSession, np.ndarray, np.ndarray, list[str]]:
    """Load and cache ONNXRuntime session + (mu, sd, num_features) from meta JSON."""
    onnx_abs = str(Path(onnx_path).resolve())
    meta_abs = str(Path(meta_path).resolve())
    cache_key = (onnx_abs, meta_abs)
    if cache_key in _ONNX_CACHE:
        return _ONNX_CACHE[cache_key]

    if not Path(onnx_abs).exists():
        raise FileNotFoundError(f"PitchNet v2.1 ONNX model not found: {onnx_abs}")
    if not Path(meta_abs).exists():
        raise FileNotFoundError(f"PitchNet v2.1 metadata JSON not found: {meta_abs}")

    with open(meta_abs, "r", encoding="utf-8") as fh:
        meta = json.load(fh)
    mu = np.asarray(meta["scaler_mean"], dtype=np.float32)
    sd = np.asarray(meta["scaler_sd"], dtype=np.float32)
    num_features = list(meta["num_features"])
    if len(mu) != len(num_features) or len(sd) != len(num_features):
        raise ValueError(
            f"Metadata scaler mismatch: len(mu)={len(mu)}, len(sd)={len(sd)}, len(num_features)={len(num_features)}"
        )

    opts = ort.SessionOptions()
    opts.intra_op_num_threads = 1
    opts.inter_op_num_threads = 1
    sess = ort.InferenceSession(onnx_abs, sess_options=opts, providers=["CPUExecutionProvider"])
    _ONNX_CACHE[cache_key] = (sess, mu, sd, num_features)
    return sess, mu, sd, num_features


def normalize_live_feed_rows(rows: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Convert MLB live-feed rows to Statcast conventions (pre-pitch count + pfx in feet).

    Rows from ``mlbr::parse_mlb_live_feed_pitches()`` (identified by ``call_code``)
    carry the count *after* each pitch and pfx in 40-ft units. Rows without
    ``call_code`` (e.g. raw Statcast) are returned unchanged.
    """
    out = [dict(r) for r in rows]
    live = [r for r in out if "call_code" in r]
    live.sort(
        key=lambda r: (
            _as_int(r, ("game_pk",), -1),
            _as_int(r, ("at_bat_index",), -1),
            _as_int(r, ("pitch_number",), 1),
        )
    )
    prev_pa: tuple[int, int] | None = None
    balls, strikes = 0, 0
    for r in live:
        pa = (_as_int(r, ("game_pk",), -1), _as_int(r, ("at_bat_index",), -1))
        if pa != prev_pa:
            prev_pa, balls, strikes = pa, 0, 0
        after = (_as_int(r, ("balls",), balls), _as_int(r, ("strikes",), strikes))
        r["balls"], r["strikes"] = balls, strikes
        balls, strikes = after
        for key, slope, intercept in (("pfx_x", 0.1405, 0.025), ("pfx_z", 0.1444, -0.019)):
            raw = _as_float(r, (key,), math.nan)
            if math.isfinite(raw):
                r[key] = slope * raw + intercept
    return out


def build_v21_outing_tensors(
    rows: list[dict[str, Any]],
    mu: np.ndarray,
    sd: np.ndarray,
    batter_priors: dict[int, tuple[float, float, float, float]] | None = None,
) -> tuple[list[dict[str, Any]], list[tuple[int, int]], np.ndarray, np.ndarray, np.ndarray]:
    """Build strictly causal 32-feature numeric, 8-cat, and 3-next_ctx tensors for PitchNet v2.1."""
    if not rows:
        raise ValueError("build_v21_outing_tensors(): input rows must be non-empty.")

    parsed: list[dict[str, Any]] = []
    for idx, r in enumerate(normalize_live_feed_rows(rows)):
        gpk = _as_int(r, ("game_pk",), -1)
        pid = _as_int(r, ("pitcher_id", "pitcher"), -1)
        inn = _as_int(r, ("inning",), -1)
        if gpk < 0 or pid < 0 or inn < 1:
            raise ValueError(
                f"Row {idx} missing required key(s): game_pk={gpk}, pitcher_id={pid}, inning={inn}"
            )
        ab_num = _as_int(r, ("at_bat_number", "at_bat_index"), idx + 1)
        p_num = _as_int(r, ("pitch_number",), 1)
        half_raw = _as_str(r, ("half_inning", "inning_topbot"), "top").lower()
        half = "top" if half_raw.startswith("t") else "bottom"

        velo = _as_float(r, ("release_speed", "start_speed"), 93.0)
        spin = _as_float(r, ("release_spin_rate", "spin_rate"), 2250.0)
        spin_axis = _as_float(r, ("spin_axis", "spin_direction"), 180.0)
        rad = math.radians(spin_axis)
        pfx_x = _as_float(r, ("pfx_x",), 0.0)
        pfx_z = _as_float(r, ("pfx_z",), 0.8)
        if abs(pfx_x) > 3.5 or abs(pfx_z) > 3.5:
            pfx_x /= 12.0
            pfx_z /= 12.0
        rel_x = _as_float(r, ("release_pos_x", "rel_x", "x0"), 0.0)
        rel_z = _as_float(r, ("release_pos_z", "rel_z", "z0"), 5.8)
        rel_ext = _as_float(r, ("release_extension", "extension"), 6.3)
        plate_x = _as_float(r, ("plate_x", "px"), 0.0)
        plate_z = _as_float(r, ("plate_z", "pz"), 2.5)
        sz_top = _as_float(r, ("sz_top", "strike_zone_top"), 3.40)
        sz_bot = _as_float(r, ("sz_bot", "strike_zone_bottom"), 1.55)
        plate_z_rel = (plate_z - sz_bot) / max(sz_top - sz_bot, 0.8)

        vx0 = _as_float(r, ("vx0",), 0.0)
        vy0 = _as_float(r, ("vy0",), -130.0)
        vz0 = _as_float(r, ("vz0",), -5.0)
        ax = _as_float(r, ("ax",), 0.0)
        ay = _as_float(r, ("ay",), 28.0)
        az = _as_float(r, ("az",), -20.0)

        bat_id = _as_int(r, ("batter_id", "batter"), -1)
        bp = batter_priors.get(bat_id) if batter_priors is not None and bat_id > 0 else None
        bat_speed_prior = _as_float(r, ("bat_speed_prior",), bp[0] if bp else DEFAULT_BAT_SPEED_PRIOR)
        swing_len_prior = _as_float(r, ("swing_length_prior",), bp[1] if bp else DEFAULT_SWING_LEN_PRIOR)
        ev_prior = _as_float(r, ("ev_prior",), bp[2] if bp else DEFAULT_EV_PRIOR)
        hardhit_prior = _as_float(r, ("hardhit_prior",), bp[3] if bp else DEFAULT_HARDHIT_PRIOR)

        pt_str = _as_str(r, ("pitch_type", "pitch_type_code"), "").upper()
        pt_idx = PT_MAP.get(pt_str, 0)
        pth = _as_str(r, ("p_throws", "pitch_hand"), "").upper()
        p_throws_idx = 1 if pth == "R" else (2 if pth == "L" else 0)
        st = _as_str(r, ("stand", "bat_side"), "").upper()
        stand_idx = 1 if st == "R" else (2 if st == "L" else 0)
        balls_idx = max(0, min(4, _as_int(r, ("balls",), 0)))
        strikes_idx = max(0, min(3, _as_int(r, ("strikes",), 0)))
        outs_idx = max(0, min(3, _as_int(r, ("outs_when_up", "outs_before", "outs"), 0)))
        b1 = 1 if _as_str(r, ("on_1b",), "") != "" else 0
        b2 = 2 if _as_str(r, ("on_2b",), "") != "" else 0
        b3 = 4 if _as_str(r, ("on_3b",), "") != "" else 0
        base_state_idx = max(0, min(8, _as_int(r, ("base_state_idx",), b1 + b2 + b3)))
        inning_idx = max(1, min(10, inn))

        parsed.append({
            "game_pk": gpk,
            "pitcher_id": pid,
            "half_inning": half,
            "inning": inn,
            "at_bat_number": ab_num,
            "pitch_number": p_num,
            "velo": velo,
            "spin": spin,
            "spin_sin": math.sin(rad),
            "spin_cos": math.cos(rad),
            "pfx_x": pfx_x,
            "pfx_z": pfx_z,
            "rel_x": rel_x,
            "rel_z": rel_z,
            "rel_ext": rel_ext,
            "plate_x": plate_x,
            "plate_z": plate_z,
            "plate_z_rel": plate_z_rel,
            "vx0": vx0,
            "vy0": vy0,
            "vz0": vz0,
            "ax": ax,
            "ay": ay,
            "az": az,
            "bat_speed_prior": bat_speed_prior,
            "swing_length_prior": swing_len_prior,
            "ev_prior": ev_prior,
            "hardhit_prior": hardhit_prior,
            "pt_idx": pt_idx,
            "balls_idx": balls_idx,
            "strikes_idx": strikes_idx,
            "cat": [
                pt_idx,
                p_throws_idx,
                stand_idx,
                balls_idx,
                strikes_idx,
                outs_idx,
                base_state_idx,
                inning_idx,
            ],
        })

    parsed.sort(key=lambda x: (x["game_pk"], x["pitcher_id"], x["at_bat_number"], x["pitch_number"]))

    n = len(parsed)
    x_num = np.zeros((n, 32), dtype=np.float32)
    x_cat = np.zeros((n, 8), dtype=np.int64)
    next_ctx = np.zeros((n, 3), dtype=np.float32)
    slices: list[tuple[int, int]] = []

    start = 0
    while start < n:
        gpk = parsed[start]["game_pk"]
        pid = parsed[start]["pitcher_id"]
        end = start + 1
        while end < n and parsed[end]["game_pk"] == gpk and parsed[end]["pitcher_id"] == pid:
            end += 1
        slices.append((start, end))

        for local_i, pos in enumerate(range(start, end)):
            cur = parsed[pos]
            if local_i == 0:
                d_velo = d_px = d_pz = d_plx = d_plz = d_rx = d_rz = 0.0
                same_pt = 0.0
            else:
                prev = parsed[pos - 1]
                d_velo = cur["velo"] - prev["velo"]
                d_px = cur["pfx_x"] - prev["pfx_x"]
                d_pz = cur["pfx_z"] - prev["pfx_z"]
                d_plx = cur["plate_x"] - prev["plate_x"]
                d_plz = cur["plate_z"] - prev["plate_z"]
                d_rx = cur["rel_x"] - prev["rel_x"]
                d_rz = cur["rel_z"] - prev["rel_z"]
                same_pt = 1.0 if cur["pt_idx"] == prev["pt_idx"] else 0.0

            x_num[pos] = [
                cur["velo"],
                cur["spin"],
                cur["spin_sin"],
                cur["spin_cos"],
                cur["pfx_x"],
                cur["pfx_z"],
                cur["rel_x"],
                cur["rel_z"],
                cur["rel_ext"],
                cur["plate_x"],
                cur["plate_z"],
                cur["plate_z_rel"],
                cur["vx0"],
                cur["vy0"],
                cur["vz0"],
                cur["ax"],
                cur["ay"],
                cur["az"],
                d_velo,
                d_px,
                d_pz,
                d_plx,
                d_plz,
                d_rx,
                d_rz,
                same_pt,
                (local_i + 1) / 100.0,
                min(cur["pitch_number"], 12) / 12.0,
                cur["bat_speed_prior"],
                cur["swing_length_prior"],
                cur["ev_prior"],
                cur["hardhit_prior"],
            ]
            x_cat[pos] = cur["cat"]

            if pos + 1 < end:
                nxt = parsed[pos + 1]
                next_ctx[pos, 0] = nxt["balls_idx"] / 3.0
                next_ctx[pos, 1] = nxt["strikes_idx"] / 2.0
                next_ctx[pos, 2] = 1.0 if nxt["at_bat_number"] == cur["at_bat_number"] else 0.0
            else:
                next_ctx[pos] = [0.0, 0.0, 0.0]

        start = end

    x_num = np.clip((np.nan_to_num(x_num, nan=0.0, posinf=0.0, neginf=0.0) - mu) / sd, -8.0, 8.0).astype(np.float32)
    return parsed, slices, x_num, x_cat, next_ctx


def score_live_v21_rows(
    rows: list[dict[str, Any]],
    onnx_path: str | Path,
    meta_path: str | Path,
    max_inning: int = 5,
    max_len: int = 128,
    batter_priors: dict[int, tuple[float, float, float, float]] | None = None,
) -> list[dict[str, Any]]:
    """Score pitch rows with PitchNet v2.1 ONNX and aggregate end-of-inning checkpoints."""
    sess, mu, sd, _ = load_pitchnet_v21_onnx(onnx_path, meta_path)
    parsed, slices, x_num, x_cat, next_ctx = build_v21_outing_tensors(
        rows, mu, sd, batter_priors=batter_priors
    )

    n = len(parsed)
    p_swing = np.empty(n, dtype=np.float32)
    p_whiff = np.empty(n, dtype=np.float32)
    p_cs = np.empty(n, dtype=np.float32)
    p_k = np.empty(n, dtype=np.float32)
    ewoba = np.empty(n, dtype=np.float32)
    ent = np.empty(n, dtype=np.float32)

    for s, e in slices:
        pos = s
        while pos < e:
            nxt = min(pos + max_len, e)
            bn = x_num[pos:nxt][np.newaxis, :, :]
            bc = x_cat[pos:nxt][np.newaxis, :, :]
            bx = next_ctx[pos:nxt][np.newaxis, :, :]
            bl, bipl, nxtl = sess.run(None, {"x_num": bn, "x_cat": bc, "next_ctx": bx})
            pb = _sigmoid_np(bl[0])
            pbip = _softmax_np(bipl[0])
            pnxt = _softmax_np(nxtl[0])

            p_swing[pos:nxt] = pb[:, 0]
            p_whiff[pos:nxt] = pb[:, 1]
            p_cs[pos:nxt] = pb[:, 2]
            p_k[pos:nxt] = pb[:, 3]
            ewoba[pos:nxt] = pbip @ BIP_WOBA_WEIGHTS
            ent[pos:nxt] = -np.sum(pnxt * np.log(np.clip(pnxt, 1e-9, 1.0)), axis=-1)
            pos = nxt

    # Note: pn21_csw_cum preserves EXP-071/EXP-072 sum of conditional heads (p_cs + p_whiff),
    # while pn21_csw_marginal_cum is the exact marginal CSW probability in [0, 1].
    p_csw = p_cs + p_whiff
    p_csw_marg = p_swing * p_whiff + (1.0 - p_swing) * p_cs

    # Aggregate strictly causal cumulative checkpoints per (game_pk, pitcher_id, half_inning, inning)
    out_rows: list[dict[str, Any]] = []
    for s, e in slices:
        gpk = parsed[s]["game_pk"]
        pid = parsed[s]["pitcher_id"]
        half = parsed[s]["half_inning"]
        inns = sorted({parsed[i]["inning"] for i in range(s, e) if 1 <= parsed[i]["inning"] <= max_inning})
        cum_n = 0
        cum_csw = 0.0
        cum_csw_m = 0.0
        cum_wh = 0.0
        cum_k = 0.0
        cum_ew = 0.0
        cum_ent = 0.0
        prev_inn_csw: float | None = None

        for inn in inns:
            idxs = [i for i in range(s, e) if parsed[i]["inning"] == inn]
            if not idxs:
                continue
            inn_n = len(idxs)
            inn_csw = float(np.sum(p_csw[idxs]))
            inn_csw_m = float(np.sum(p_csw_marg[idxs]))
            inn_wh = float(np.sum(p_whiff[idxs]))
            inn_k = float(np.sum(p_k[idxs]))
            inn_ew = float(np.sum(ewoba[idxs]))
            inn_ent = float(np.sum(ent[idxs]))

            inn_csw_mean = inn_csw / inn_n
            csw_delta = 0.0 if prev_inn_csw is None else (inn_csw_mean - prev_inn_csw)
            prev_inn_csw = inn_csw_mean

            cum_n += inn_n
            cum_csw += inn_csw
            cum_csw_m += inn_csw_m
            cum_wh += inn_wh
            cum_k += inn_k
            cum_ew += inn_ew
            cum_ent += inn_ent

            out_rows.append({
                "game_pk": gpk,
                "pitcher_id": pid,
                "half_inning": half,
                "inning": inn,
                "pn21_n_cum": cum_n,
                "pn21_csw_cum": round(cum_csw / cum_n, 6),
                "pn21_csw_marginal_cum": round(cum_csw_m / cum_n, 6),
                "pn21_whiff_cum": round(cum_wh / cum_n, 6),
                "pn21_k_cum": round(cum_k / cum_n, 6),
                "pn21_ewoba_cum": round(cum_ew / cum_n, 6),
                "pn21_ent_cum": round(cum_ent / cum_n, 6),
                "pn21_csw_delta_inn": round(csw_delta, 6),
            })

    return out_rows


def _read_csv_rows(path: str | Path) -> list[dict[str, Any]]:
    with open(path, "r", encoding="utf-8", newline="") as fh:
        return list(csv.DictReader(fh))


def _load_batter_priors_csv(path: str | Path | None) -> dict[int, tuple[float, float, float, float]] | None:
    if path is None:
        return None
    p = Path(path)
    if not p.exists():
        raise FileNotFoundError(f"Batter priors CSV not found: {p}")
    priors: dict[int, tuple[float, float, float, float]] = {}
    for r in _read_csv_rows(p):
        bid = _as_int(r, ("batter_id", "batter"), -1)
        if bid > 0:
            priors[bid] = (
                _as_float(r, ("bat_speed_prior",), DEFAULT_BAT_SPEED_PRIOR),
                _as_float(r, ("swing_length_prior",), DEFAULT_SWING_LEN_PRIOR),
                _as_float(r, ("ev_prior",), DEFAULT_EV_PRIOR),
                _as_float(r, ("hardhit_prior",), DEFAULT_HARDHIT_PRIOR),
            )
    return priors


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description="Pure-ONNX real-time PitchNet v2.1 live scorer.")
    parser.add_argument("--input", required=True, help="Input live pitches CSV path.")
    parser.add_argument("--output", required=True, help="Output checkpoints CSV or Parquet path.")
    parser.add_argument("--onnx", default="models/pitchnet_v21.onnx", help="PitchNet v2.1 ONNX model path.")
    parser.add_argument("--meta", default="models/pitchnet_v21_meta.json", help="PitchNet v2.1 metadata JSON path.")
    parser.add_argument("--max-inning", type=int, default=5, help="Maximum inning checkpoint to emit.")
    parser.add_argument("--batter-priors", default=None, help="Optional batter priors CSV path.")
    args = parser.parse_args(argv)

    rows = _read_csv_rows(args.input)
    if not rows:
        raise ValueError(f"Input CSV has 0 rows: {args.input}")
    priors = _load_batter_priors_csv(args.batter_priors)
    ckpts = score_live_v21_rows(
        rows,
        onnx_path=args.onnx,
        meta_path=args.meta,
        max_inning=args.max_inning,
        batter_priors=priors,
    )
    out_path = Path(args.output)
    if not ckpts:
        if out_path.suffix.lower() == ".parquet":
            raise ValueError(f"No checkpoints produced (max_inning={args.max_inning}); cannot write empty Parquet to {out_path}.")
        with open(out_path, "w", encoding="utf-8", newline="") as fh:
            writer = csv.DictWriter(fh, fieldnames=CHECKPOINT_FIELDS_V21)
            writer.writeheader()
        return 0

    if out_path.suffix.lower() == ".parquet":
        write_rows_parquet(ckpts, out_path)
    else:
        write_rows_csv(ckpts, out_path)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
