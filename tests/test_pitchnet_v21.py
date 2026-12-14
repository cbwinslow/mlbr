"""Unit tests for PitchNet v2.1: causality, 4-class BIP softmax, and ONNX parity."""
from __future__ import annotations

import sys
from pathlib import Path

import numpy as np
import pytest
import torch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "python"))

from pitchnet.model import CAT_CARDINALITIES
from pitchnet.model_v21 import (
    BIP_CLASSES,
    NUM_FEATURES_V21,
    PitchNetV21,
    export_pitchnet_v21_onnx,
)


def test_pitchnet_v21_causality_and_shapes():
    torch.manual_seed(11)
    m = PitchNetV21(d_model=64, num_layers=2, dropout=0.0).eval()
    B, L = 2, 10
    xn = torch.randn(B, L, len(NUM_FEATURES_V21))
    xc = torch.zeros(B, L, len(CAT_CARDINALITIES), dtype=torch.long)
    nx = torch.rand(B, L, 3)

    b1, bip1, n1 = m(xn, xc, nx)
    assert b1.shape == (B, L, 5)
    assert bip1.shape == (B, L, len(BIP_CLASSES))
    assert n1.shape == (B, L, 10)

    xn2 = xn.clone()
    xn2[:, 5:, :] += 8.0
    b2, bip2, n2 = m(xn2, xc, nx)
    assert torch.allclose(b1[:, :5, :], b2[:, :5, :], atol=1e-6)
    assert torch.allclose(bip1[:, :5, :], bip2[:, :5, :], atol=1e-6)
    assert torch.allclose(n1[:, :5, :], n2[:, :5, :], atol=1e-6)


def test_pitchnet_v21_onnx_parity(tmp_path: Path):
    ort = pytest.importorskip("onnxruntime")
    pytest.importorskip("onnx")
    torch.manual_seed(19)
    m = PitchNetV21(d_model=64, num_layers=2, dropout=0.0).eval()
    fp = export_pitchnet_v21_onnx(m, tmp_path / "pitchnet_v21.onnx")

    xn = torch.randn(4, 15, len(NUM_FEATURES_V21), dtype=torch.float32)
    xc = torch.randint(0, 3, (4, 15, len(CAT_CARDINALITIES)), dtype=torch.long)
    nx = torch.rand(4, 15, 3, dtype=torch.float32)
    with torch.no_grad():
        pb, pbip, pn = m(xn, xc, nx)

    sess = ort.InferenceSession(str(fp), providers=["CPUExecutionProvider"])
    ob, obip, on = sess.run(None, {"x_num": xn.numpy(), "x_cat": xc.numpy(), "next_ctx": nx.numpy()})
    assert float(np.max(np.abs(pb.numpy() - ob))) < 1e-5
    assert float(np.max(np.abs(pbip.numpy() - obip))) < 1e-5
    assert float(np.max(np.abs(pn.numpy() - on))) < 1e-5


def test_materialize_v21_atomic_write_and_key_uniqueness(tmp_path: Path):
    import duckdb
    from pitchnet.materialize_v21 import write_sorted_adr001_parquet

    con = duckdb.connect()
    base = {
        "game_pk": np.array([1001, 1001], dtype=np.int64),
        "at_bat_number": np.array([1, 1], dtype=np.int32),
        "pitch_number": np.array([1, 2], dtype=np.int32),
        "pitcher": np.array([500, 500], dtype=np.int64),
        "game_date": np.array(["2026-07-01", "2026-07-01"], dtype=object),
        "game_type": np.array(["R", "R"], dtype=object),
        "pn21_p_swing": np.array([0.45, 0.50], dtype=np.float32),
        "pn21_p_whiff": np.array([0.35, 0.40], dtype=np.float32),
        "pn21_p_cs": np.array([0.28, 0.25], dtype=np.float32),
        "pn21_p_k": np.array([0.08, 0.12], dtype=np.float32),
        "pn21_p_in_play": np.array([0.18, 0.20], dtype=np.float32),
        "pn21_p_bip_out": np.array([0.68, 0.65], dtype=np.float32),
        "pn21_p_bip_1b": np.array([0.20, 0.22], dtype=np.float32),
        "pn21_p_bip_xbh": np.array([0.09, 0.09], dtype=np.float32),
        "pn21_p_bip_hr": np.array([0.03, 0.04], dtype=np.float32),
        "pn21_ewoba_bip": np.array([0.32, 0.35], dtype=np.float32),
        "pn21_next_entropy": np.array([1.20, 1.15], dtype=np.float32),
        "pn21_next_top1_p": np.array([0.42, 0.44], dtype=np.float32),
    }
    out_fp = tmp_path / "game_year=2026" / "part-0.parquet"
    write_sorted_adr001_parquet(con, base, out_fp, "test", "v2.1", "abc123")
    assert out_fp.exists()
    assert not out_fp.with_suffix(".parquet.tmp").exists()

    # Duplicate composite key must raise and leave no .tmp artifact behind
    dup = dict(base)
    dup["pitch_number"] = np.array([1, 1], dtype=np.int32)
    dup_fp = tmp_path / "game_year=2026" / "dup.parquet"
    with pytest.raises(RuntimeError, match="key uniqueness"):
        write_sorted_adr001_parquet(con, dup, dup_fp, "test", "v2.1", "abc123")
    assert not dup_fp.exists()
    assert not dup_fp.with_suffix(".parquet.tmp").exists()
    con.close()
