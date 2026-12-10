"""Unit & integration tests for PitchNet Causal GRU, io_utils, and live scorer."""
from __future__ import annotations

import os
import subprocess
import sys
import time
from pathlib import Path

import duckdb
import numpy as np
import pytest
import torch

os.environ.setdefault("DNNL_MAX_CPU_ISA", "AVX")
os.environ.setdefault("ATEN_CPU_CAPABILITY", "default")
torch.backends.mkldnn.enabled = False

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))

from pitchnet.io_utils import write_rows_csv, write_rows_parquet
from pitchnet.model import CAT_CARDINALITIES, NUM_FEATURES, PitchNet
from pitchnet.score_live import build_causal_outing_tensors, score_live_pitches_rows


def _make_dummy_checkpoint(tmp_path: Path) -> Path:
    torch.manual_seed(42)
    model = PitchNet(d_model=32, num_layers=1, dropout=0.0)
    ckpt_path = tmp_path / "dummy_pitchnet.pt"
    torch.save(
        {
            "state_dict": model.state_dict(),
            "mu": np.zeros(len(NUM_FEATURES), dtype=np.float32),
            "sd": np.ones(len(NUM_FEATURES), dtype=np.float32),
            "d_model": 32,
            "num_layers": 1,
        },
        ckpt_path,
    )
    return ckpt_path


def _sample_live_feed_pitches() -> list[dict]:
    rows = []
    p_idx = 0
    for inn in (1, 2, 3):
        for ab in range(1, 4):
            for pn in range(1, 5):
                p_idx += 1
                rows.append({
                    "game_pk": 999001,
                    "pitcher_id": 543037,
                    "half_inning": "top",
                    "inning": inn,
                    "at_bat_index": (inn - 1) * 3 + ab,
                    "pitch_number": pn,
                    "start_speed": 95.5 - 0.1 * inn,
                    "spin_rate": 2400.0,
                    "pfx_x": -0.5,
                    "pfx_z": 1.3,
                    "px": 0.15 * ((-1) ** pn),
                    "pz": 2.4 + 0.1 * pn,
                    "pitch_type": "FF" if pn % 2 == 1 else "SL",
                    "p_throws": "R",
                    "stand": "L" if ab % 2 == 0 else "R",
                    "balls": min(pn - 1, 3),
                    "strikes": min(pn - 1, 2),
                    "outs": ab - 1,
                })
    return rows


def test_pitchnet_strict_causality():
    torch.manual_seed(7)
    model = PitchNet(d_model=48, num_layers=2, dropout=0.0)
    model.eval()
    B, T = 2, 20
    x_num = torch.randn(B, T, len(NUM_FEATURES))
    x_cat = torch.zeros(B, T, len(CAT_CARDINALITIES), dtype=torch.long)
    lengths = torch.tensor([T, T])

    with torch.no_grad():
        out_base = model(x_num, x_cat)
        x_num_pert = x_num.clone()
        x_num_pert[:, 10:, :] += 5.0
        out_pert = model(x_num_pert, x_cat)

    max_diff_past = (out_base[:, :10, :] - out_pert[:, :10, :]).abs().max().item()
    max_diff_future = (out_base[:, 10:, :] - out_pert[:, 10:, :]).abs().max().item()
    assert max_diff_past < 1e-6, f"Causality violated: {max_diff_past}"
    assert max_diff_future > 1e-3, "Future perturbation had no effect"


def test_pitchnet_packed_padding_invariance():
    torch.manual_seed(11)
    model = PitchNet(d_model=32, num_layers=1, dropout=0.0)
    model.eval()
    x_num = torch.randn(1, 15, len(NUM_FEATURES))
    x_cat = torch.zeros(1, 15, len(CAT_CARDINALITIES), dtype=torch.long)
    with torch.no_grad():
        out_short = model(x_num[:, :8, :], x_cat[:, :8, :])
        out_padded = model(x_num, x_cat)[:, :8, :]
    assert (out_short - out_padded).abs().max().item() < 1e-6


def test_pitchnet_feature_bus_schema_if_present():
    bus_path = ROOT / "data/silver/feature_bus/pitchnet_live_2026.parquet"
    if not bus_path.exists():
        pytest.skip("Local Feature Bus parquet not present")
    con = duckdb.connect()
    row = con.execute(
        f"""
        SELECT COUNT(*) AS n,
               COUNT(DISTINCT (game_pk, pitcher_id, half_inning, inning)) AS n_u,
               SUM(CASE WHEN pn_csw_p_cum IS NULL OR pn_whiff_p_cum IS NULL THEN 1 ELSE 0 END) AS n_null
        FROM read_parquet('{bus_path}')
        """
    ).fetchone()
    con.close()
    assert row[0] > 20000
    assert row[0] == row[1], "Duplicate checkpoints in Feature Bus"
    assert row[2] == 0, "NULL predictions in Feature Bus"


def test_io_utils_parquet_roundtrip(tmp_path: Path):
    rows = [{"a": 1, "b": 2.5, "c": "FF"}, {"a": 2, "b": 3.5, "c": "SL"}]
    out_pq = tmp_path / "roundtrip.parquet"
    write_rows_parquet(rows, out_pq)
    con = duckdb.connect()
    res = con.execute(f"SELECT a, b, c FROM read_parquet('{out_pq}') ORDER BY a").fetchall()
    con.close()
    assert res == [(1, 2.5, "FF"), (2, 3.5, "SL")]


def test_io_utils_empty_raises(tmp_path: Path):
    with pytest.raises(ValueError):
        write_rows_parquet([], tmp_path / "empty.parquet")
    with pytest.raises(ValueError):
        write_rows_csv([], tmp_path / "empty.csv")


def test_score_live_strict_inning_prefix_causality(tmp_path: Path):
    ckpt = _make_dummy_checkpoint(tmp_path)
    all_rows = _sample_live_feed_pitches()
    inn12_rows = [r for r in all_rows if r["inning"] <= 2]

    cp_prefix = score_live_pitches_rows(inn12_rows, ckpt)
    cp_full = score_live_pitches_rows(all_rows, ckpt)

    assert len(cp_prefix) == 2
    assert len(cp_full) == 3
    for a, b in zip(cp_prefix, cp_full[:2]):
        assert a == b, f"Future inning altered earlier checkpoint: {a} vs {b}"
    for r in cp_full:
        assert 0.0 <= r["pn_csw_p_cum"] <= 1.0
        assert 0.0 <= r["pn_whiff_p_cum"] <= 1.0
        assert 0.0 <= r["pn_k_p_cum"] <= 1.0


def test_score_live_missing_keys_raises():
    with pytest.raises(ValueError, match="missing required key"):
        build_causal_outing_tensors(
            [{"game_pk": 1, "inning": 1}],
            np.zeros(len(NUM_FEATURES), dtype=np.float32),
            np.ones(len(NUM_FEATURES), dtype=np.float32),
        )


def test_score_live_cli_against_trained_checkpoint(tmp_path: Path):
    ckpt = ROOT / "models/pitchnet_v1.pt"
    if not ckpt.exists():
        pytest.skip("Local trained PitchNet checkpoint not present")
    in_csv = tmp_path / "live_in.csv"
    out_csv = tmp_path / "live_out.csv"
    write_rows_csv(_sample_live_feed_pitches(), in_csv)

    t0 = time.time()
    proc = subprocess.run(
        [
            sys.executable,
            "-m",
            "python.pitchnet.score_live",
            "--input",
            str(in_csv),
            "--output",
            str(out_csv),
            "--checkpoint",
            str(ckpt),
        ],
        cwd=str(ROOT),
        env={**os.environ, "DNNL_MAX_CPU_ISA": "AVX", "ATEN_CPU_CAPABILITY": "default"},
        capture_output=True,
        text=True,
        check=True,
    )
    elapsed = time.time() - t0
    assert proc.returncode == 0
    assert out_csv.exists()
    lines = out_csv.read_text(encoding="utf-8").strip().splitlines()
    assert len(lines) == 4  # header + 3 innings
    assert "pn_csw_p_cum" in lines[0]
    assert elapsed < 10.0


def test_score_live_handles_inches_and_live_feed_aliases(tmp_path: Path):
    """Audit #14 Fix #2: MLB Stats API pfxX/pfxZ in inches & rel_x/rel_z/outs_before aliases."""
    mu = np.zeros(len(NUM_FEATURES), dtype=np.float32)
    sd = np.ones(len(NUM_FEATURES), dtype=np.float32)
    row_feet = {
        "game_pk": 1, "pitcher_id": 10, "half_inning": "top", "inning": 1,
        "at_bat_index": 1, "pitch_number": 1, "start_speed": 95.0,
        "pfx_x": -0.5, "pfx_z": 1.25, "release_pos_x": -1.8, "release_pos_z": 6.1,
        "px": 0.1, "pz": 2.5, "outs_when_up": 2,
    }
    row_inches = {
        "game_pk": 1, "pitcher_id": 10, "half_inning": "top", "inning": 1,
        "at_bat_index": 1, "pitch_number": 1, "start_speed": 95.0,
        "pfx_x": -6.0, "pfx_z": 15.0, "rel_x": -1.8, "rel_z": 6.1,
        "px": 0.1, "pz": 2.5, "outs_before": 2,
    }
    _, _, xn_f, xc_f = build_causal_outing_tensors([row_feet], mu, sd)
    _, _, xn_i, xc_i = build_causal_outing_tensors([row_inches], mu, sd)
    assert np.allclose(xn_f, xn_i, atol=1e-6)
    assert np.array_equal(xc_f, xc_i)


def test_score_live_cli_empty_above_max_inning_writes_header_only(tmp_path: Path):
    """Audit #14 Fix #5: Inning > max_inning returns header-only CSV without crashing."""
    ckpt = _make_dummy_checkpoint(tmp_path)
    in_csv = tmp_path / "inn6.csv"
    out_csv = tmp_path / "inn6_out.csv"
    rows = [dict(r, inning=6) for r in _sample_live_feed_pitches()[:4]]
    write_rows_csv(rows, in_csv)
    proc = subprocess.run(
        [
            sys.executable, "-m", "python.pitchnet.score_live",
            "--input", str(in_csv), "--output", str(out_csv),
            "--checkpoint", str(ckpt), "--max-inning", "5",
        ],
        cwd=str(ROOT),
        env={**os.environ, "DNNL_MAX_CPU_ISA": "AVX", "ATEN_CPU_CAPABILITY": "default"},
        capture_output=True, text=True, check=True,
    )
    assert proc.returncode == 0
    lines = out_csv.read_text(encoding="utf-8").strip().splitlines()
    assert len(lines) == 1
    assert "pn_csw_p_cum" in lines[0]


def test_live_feed_rows_use_pre_pitch_counts_and_statcast_break_units():
    """MLB live-feed rows carry the count AFTER each pitch and 40-ft break units."""
    mu = np.zeros(len(NUM_FEATURES), dtype=np.float32)
    sd = np.ones(len(NUM_FEATURES), dtype=np.float32)
    base = {"game_pk": 1, "pitcher_id": 10, "half_inning": "top", "inning": 1,
            "at_bat_index": 0, "start_speed": 95.0, "pfx_x": -6.0, "pfx_z": 9.0}
    live = [dict(base, pitch_number=1, call_code="C", balls=0, strikes=1),
            dict(base, pitch_number=2, call_code="B", balls=1, strikes=1)]
    parsed, _, _, xc = build_causal_outing_tensors(live, mu, sd)
    assert xc[:, 3:5].tolist() == [[0, 0], [0, 1]]  # (balls, strikes) before each pitch
    assert parsed[0]["pfx_x"] == pytest.approx(0.1405 * -6.0 + 0.025)
    assert parsed[0]["pfx_z"] == pytest.approx(0.1444 * 9.0 - 0.019)


def test_materialize_silver_smoke_cli():
    """ADR-006 / ADR-055: PitchNet Silver materializer --smoke passes and 2020-2026 partitions exist."""
    ckpt = ROOT / "models" / "pitchnet_v1.pt"
    if not ckpt.exists():
        pytest.skip("models/pitchnet_v1.pt not present")
    proc = subprocess.run(
        [sys.executable, "-m", "python.pitchnet.materialize_silver", "--smoke"],
        cwd=str(ROOT),
        env={**os.environ, "DNNL_MAX_CPU_ISA": "AVX", "ATEN_CPU_CAPABILITY": "default"},
        capture_output=True, text=True, check=True,
    )
    assert proc.returncode == 0
    assert "SMOKE PASS" in proc.stdout

    silver_root = ROOT / "data" / "features" / "statcast_pitchnet"
    ckpt_root = ROOT / "data" / "silver" / "feature_bus" / "pitchnet_checkpoints"
    if silver_root.exists():
        for yr in range(2020, 2027):
            assert (silver_root / f"game_year={yr}" / "part-0.parquet").exists()
            assert (ckpt_root / f"game_year={yr}" / "part-0.parquet").exists()


def test_pitchnet_split_roles_match_training_years():
    from pitchnet.model import TRAIN_MAX_YEAR, VAL_YEAR, pitchnet_split
    assert [pitchnet_split(y) for y in (2020, TRAIN_MAX_YEAR, VAL_YEAR, VAL_YEAR + 1, 2027)] == [
        "train", "train", "val", "test", "test"]


def test_file_sha256_matches_hashlib(tmp_path: Path):
    import hashlib
    from pitchnet.io_utils import file_sha256
    f = tmp_path / "x.bin"
    f.write_bytes(b"pitchnet" * 300000)
    assert file_sha256(f) == hashlib.sha256(f.read_bytes()).hexdigest()
