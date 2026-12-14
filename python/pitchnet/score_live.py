"""Real-time / single-game causal PitchNet scorer (Python -> R Feature Bus bridge).

Usage:
  DNNL_MAX_CPU_ISA=AVX ATEN_CPU_CAPABILITY=default \
    python3 -m python.pitchnet.score_live \
      --input live_pitches.csv \
      --output pitchnet_checkpoints.csv \
      --checkpoint models/pitchnet_v1.pt
"""
from __future__ import annotations

import argparse
import csv
import math
import sys
from pathlib import Path
from typing import Any

import duckdb
import numpy as np
import torch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from pitchnet.io_utils import write_rows_csv, write_rows_parquet
from pitchnet.model import CAT_CARDINALITIES, NUM_FEATURES, PITCH_TYPES, PT_MAP, PitchNet

# Ivy Bridge AVX1 safety on cbwdellr720 (prevents oneDNN SIGILL)
torch.backends.mkldnn.enabled = False

CHECKPOINT_FIELDS = [
    "game_pk",
    "pitcher_id",
    "half_inning",
    "inning",
    "pn_n_pitches_cum",
    "pn_csw_p_cum",
    "pn_whiff_p_cum",
    "pn_k_p_cum",
    "pn_csw_delta_inn",
]

_MODEL_CACHE: dict[str, tuple[PitchNet, np.ndarray, np.ndarray]] = {}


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


def load_pitchnet_checkpoint(checkpoint_path: str | Path) -> tuple[PitchNet, np.ndarray, np.ndarray]:
    """Load and cache PitchNet weights + (mu, sd) feature scalers."""
    key = str(Path(checkpoint_path).resolve())
    if key in _MODEL_CACHE:
        return _MODEL_CACHE[key]
    ckpt = torch.load(key, map_location="cpu", weights_only=False)
    model = PitchNet(
        d_model=int(ckpt.get("d_model", 96)),
        num_layers=int(ckpt.get("num_layers", 2)),
        dropout=0.0,
    )
    state = ckpt.get("state_dict") if "state_dict" in ckpt else ckpt["model_state"]
    model.load_state_dict(state)
    model.eval()
    mu = np.asarray(ckpt["mu"], dtype=np.float32)
    sd = np.asarray(ckpt["sd"], dtype=np.float32)
    _MODEL_CACHE[key] = (model, mu, sd)
    return model, mu, sd


def normalize_live_feed_rows(rows: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Convert MLB live-feed rows to the Statcast conventions PitchNet was trained on.

    Rows from ``mlbr::parse_mlb_live_feed_pitches()`` (identified by ``call_code``)
    carry the count *after* each pitch, which leaks its outcome, and pfx in 40-ft
    units. The break coefficients are least-squares fits of Statcast feet on
    live-feed values for matched 2026 pitches (R^2 ~0.99, stable H1 vs H2).
    Rows without ``call_code`` are returned unchanged.
    """
    out = [dict(r) for r in rows]
    live = [r for r in out if "call_code" in r]
    live.sort(key=lambda r: (
        _as_int(r, ("game_pk",), -1),
        _as_int(r, ("at_bat_index",), -1),
        _as_int(r, ("pitch_number",), 1),
    ))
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


def build_causal_outing_tensors(
    rows: list[dict[str, Any]],
    mu: np.ndarray,
    sd: np.ndarray,
) -> tuple[list[dict[str, Any]], list[tuple[int, int]], np.ndarray, np.ndarray]:
    """Build strictly causal pitch-sequence feature tensors from raw pitch dicts.

    Supports both Statcast and MLB Stats API live-feed column schemas.
    """
    if not rows:
        raise ValueError("build_causal_outing_tensors(): input rows must be non-empty.")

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
        # Fallback for non-live-feed input given in inches (live-feed rows are converted above)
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
            "pt_idx": pt_idx,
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

    # Sort strictly causally within each (game_pk, pitcher_id) outing
    parsed.sort(key=lambda x: (x["game_pk"], x["pitcher_id"], x["at_bat_number"], x["pitch_number"]))

    n = len(parsed)
    x_num = np.zeros((n, len(NUM_FEATURES)), dtype=np.float32)
    x_cat = np.zeros((n, len(CAT_CARDINALITIES)), dtype=np.int64)
    slices: list[tuple[int, int]] = []

    start = 0
    while start < n:
        gpk = parsed[start]["game_pk"]
        pid = parsed[start]["pitcher_id"]
        end = start + 1
        while end < n and parsed[end]["game_pk"] == gpk and parsed[end]["pitcher_id"] == pid:
            end += 1
        slices.append((start, end))

        for k, pos in enumerate(range(start, end)):
            cur = parsed[pos]
            if k == 0:
                d_velo = d_px = d_pz = d_plx = d_plz = d_rx = d_rz = 0.0
                same_pt = 0.0
            else:
                prv = parsed[pos - 1]
                d_velo = cur["velo"] - prv["velo"]
                d_px = cur["pfx_x"] - prv["pfx_x"]
                d_pz = cur["pfx_z"] - prv["pfx_z"]
                d_plx = cur["plate_x"] - prv["plate_x"]
                d_plz = cur["plate_z"] - prv["plate_z"]
                d_rx = cur["rel_x"] - prv["rel_x"]
                d_rz = cur["rel_z"] - prv["rel_z"]
                same_pt = 1.0 if cur["pt_idx"] == prv["pt_idx"] else 0.0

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
                (k + 1) / 100.0,
                min(cur["pitch_number"], 12) / 12.0,
            ]
            x_cat[pos] = cur["cat"]
        start = end

    x_num = np.clip((x_num - mu) / sd, -8.0, 8.0)
    return parsed, slices, x_num, x_cat


@torch.no_grad()
def score_live_pitches_rows(
    rows: list[dict[str, Any]],
    checkpoint_path: str | Path,
    max_inning: int = 5,
    max_len: int = 128,
) -> list[dict[str, Any]]:
    """Score live pitch dicts with PitchNet and return causal inning checkpoints."""
    model, mu, sd = load_pitchnet_checkpoint(checkpoint_path)
    parsed, slices, x_num, x_cat = build_causal_outing_tensors(rows, mu, sd)

    n = len(parsed)
    probs = np.zeros((n, 4), dtype=np.float32)

    for s, e in slices:
        pos = s
        while pos < e:
            nxt = min(pos + max_len, e)
            xn = torch.from_numpy(x_num[pos:nxt]).unsqueeze(0)
            xc = torch.from_numpy(x_cat[pos:nxt]).unsqueeze(0)
            logits = model(xn, xc)[0]
            probs[pos:nxt] = torch.sigmoid(logits).numpy()
            pos = nxt

    p_sw = probs[:, 0]
    p_wh_given_sw = probs[:, 1]
    p_cs_given_tk = probs[:, 2]
    p_k = probs[:, 3]
    p_whiff = p_sw * p_wh_given_sw
    p_csw = p_whiff + (1.0 - p_sw) * p_cs_given_tk

    # Aggregate strictly causally by (game_pk, pitcher_id, half_inning, inning)
    checkpoints: list[dict[str, Any]] = []
    for s, e in slices:
        gpk = parsed[s]["game_pk"]
        pid = parsed[s]["pitcher_id"]
        half = parsed[s]["half_inning"]

        inn_buckets: dict[int, list[int]] = {}
        for pos in range(s, e):
            inn = parsed[pos]["inning"]
            inn_buckets.setdefault(inn, []).append(pos)

        cum_n = 0
        cum_csw = 0.0
        cum_whiff = 0.0
        cum_k = 0.0
        inn1_csw_mean: float | None = None

        for inn in sorted(inn_buckets.keys()):
            idxs = inn_buckets[inn]
            inn_csw_mean = float(np.mean(p_csw[idxs]))
            if inn1_csw_mean is None:
                inn1_csw_mean = inn_csw_mean
            cum_n += len(idxs)
            cum_csw += float(np.sum(p_csw[idxs]))
            cum_whiff += float(np.sum(p_whiff[idxs]))
            cum_k += float(np.sum(p_k[idxs]))

            if inn <= max_inning:
                checkpoints.append({
                    "game_pk": gpk,
                    "pitcher_id": pid,
                    "half_inning": half,
                    "inning": inn,
                    "pn_n_pitches_cum": cum_n,
                    "pn_csw_p_cum": round(cum_csw / cum_n, 6),
                    "pn_whiff_p_cum": round(cum_whiff / cum_n, 6),
                    "pn_k_p_cum": round(cum_k / cum_n, 6),
                    "pn_csw_delta_inn": round(inn_csw_mean - inn1_csw_mean, 6),
                })
    return checkpoints


def read_input_rows(path: str | Path) -> list[dict[str, Any]]:
    p = Path(path)
    if p.suffix.lower() == ".parquet":
        con = duckdb.connect()
        esc = str(p).replace("'", "''")
        rel = con.execute(f"SELECT * FROM read_parquet('{esc}')")
        cols = [d[0] for d in rel.description]
        data = [dict(zip(cols, rec)) for rec in rel.fetchall()]
        con.close()
        return data
    with p.open("r", newline="", encoding="utf-8") as fh:
        return list(csv.DictReader(fh))


def main() -> None:
    parser = argparse.ArgumentParser(description="Score live pitches with PitchNet Causal GRU.")
    parser.add_argument("--input", required=True, help="Input CSV or Parquet of live pitches")
    parser.add_argument("--output", required=True, help="Output CSV or Parquet of inning checkpoints")
    parser.add_argument("--checkpoint", default="models/pitchnet_v1.pt", help="PitchNet checkpoint path")
    parser.add_argument("--max-inning", type=int, default=5, help="Max inning checkpoint to emit")
    args = parser.parse_args()

    rows = read_input_rows(args.input)
    out_rows = score_live_pitches_rows(rows, args.checkpoint, max_inning=args.max_inning)
    if not out_rows:
        out_p = Path(args.output)
        out_p.parent.mkdir(parents=True, exist_ok=True)
        if str(out_p).lower().endswith(".parquet"):
            con = duckdb.connect()
            cols_sql = ", ".join([
                "CAST(NULL AS BIGINT) AS game_pk",
                "CAST(NULL AS BIGINT) AS pitcher_id",
                "CAST(NULL AS VARCHAR) AS half_inning",
                "CAST(NULL AS INTEGER) AS inning",
                "CAST(NULL AS INTEGER) AS pn_n_pitches_cum",
                "CAST(NULL AS DOUBLE) AS pn_csw_p_cum",
                "CAST(NULL AS DOUBLE) AS pn_whiff_p_cum",
                "CAST(NULL AS DOUBLE) AS pn_k_p_cum",
                "CAST(NULL AS DOUBLE) AS pn_csw_delta_inn",
            ])
            esc_out = str(out_p).replace("'", "''")
            con.execute(f"COPY (SELECT {cols_sql} WHERE FALSE) TO '{esc_out}' (FORMAT PARQUET)")
            con.close()
        else:
            with out_p.open("w", newline="", encoding="utf-8") as fh:
                csv.DictWriter(fh, fieldnames=CHECKPOINT_FIELDS).writeheader()
    elif str(args.output).lower().endswith(".parquet"):
        write_rows_parquet(out_rows, args.output)
    else:
        write_rows_csv(out_rows, args.output)


if __name__ == "__main__":
    main()
