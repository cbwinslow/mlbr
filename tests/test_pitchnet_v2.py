"""Unit tests for PitchNet v2: causality, 8-head contract, and ONNX parity."""
from __future__ import annotations

import sys
from pathlib import Path

import numpy as np
import pytest
import torch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "python"))

from pitchnet.model import CAT_CARDINALITIES
from pitchnet.model_v2 import (
    CANON_PITCH_CLASSES,
    NUM_FEATURES_V2,
    PitchNetV2,
    canonical_pitch_idx,
    export_pitchnet_v2_onnx,
)


def test_canonical_pitch_idx_matches_exp065():
    assert len(CANON_PITCH_CLASSES) == 10
    assert canonical_pitch_idx("FF") == 0
    assert canonical_pitch_idx("FA") == 0
    assert canonical_pitch_idx("SL") == 3
    assert canonical_pitch_idx("SV") == 3
    assert canonical_pitch_idx("KN") == 9
    assert canonical_pitch_idx(None) == 9


def test_pitchnet_v2_strict_causality_and_shapes():
    torch.manual_seed(42)
    model = PitchNetV2(d_model=64, num_layers=2, dropout=0.0).eval()
    B, L = 3, 12
    x_num = torch.randn(B, L, len(NUM_FEATURES_V2))
    x_cat = torch.zeros(B, L, len(CAT_CARDINALITIES), dtype=torch.long)
    next_ctx = torch.rand(B, L, 3)

    out1, nxt1 = model(x_num, x_cat, next_ctx)
    assert out1.shape == (B, L, 7)
    assert nxt1.shape == (B, L, 10)
    assert torch.isfinite(out1).all() and torch.isfinite(nxt1).all()

    # Mutate future pitches t >= 6 and verify pitches 0..5 are bit-for-bit identical
    x_num_mut = x_num.clone()
    x_num_mut[:, 6:, :] += 10.0
    next_ctx_mut = next_ctx.clone()
    next_ctx_mut[:, 6:, :] = 1.0
    out2, nxt2 = model(x_num_mut, x_cat, next_ctx_mut)

    assert torch.allclose(out1[:, :6, :], out2[:, :6, :], atol=1e-6)
    assert torch.allclose(nxt1[:, :6, :], nxt2[:, :6, :], atol=1e-6)
    # Future steps must change
    assert not torch.allclose(out1[:, 6:, :], out2[:, 6:, :], atol=1e-4)


def test_pitchnet_v2_onnx_export_and_parity(tmp_path: Path):
    ort = pytest.importorskip("onnxruntime")
    pytest.importorskip("onnx")

    torch.manual_seed(7)
    model = PitchNetV2(d_model=64, num_layers=2, dropout=0.0).eval()
    onnx_file = export_pitchnet_v2_onnx(model, tmp_path / "pitchnet_v2.onnx")
    assert onnx_file.exists() and onnx_file.stat().st_size > 0

    # Test with a different dynamic shape (B=5, L=17) than dummy export (2, 8)
    x_num = torch.randn(5, 17, len(NUM_FEATURES_V2), dtype=torch.float32)
    x_cat = torch.randint(0, 3, (5, 17, len(CAT_CARDINALITIES)), dtype=torch.long)
    next_ctx = torch.rand(5, 17, 3, dtype=torch.float32)

    with torch.no_grad():
        pt_out, pt_nxt = model(x_num, x_cat, next_ctx)

    sess = ort.InferenceSession(str(onnx_file), providers=["CPUExecutionProvider"])
    ort_out, ort_nxt = sess.run(
        None,
        {
            "x_num": x_num.numpy(),
            "x_cat": x_cat.numpy(),
            "next_ctx": next_ctx.numpy(),
        },
    )

    max_diff_out = float(np.max(np.abs(pt_out.numpy() - ort_out)))
    max_diff_nxt = float(np.max(np.abs(pt_nxt.numpy() - ort_nxt)))
    assert max_diff_out < 1e-5, f"Outcome head ONNX drift: {max_diff_out}"
    assert max_diff_nxt < 1e-5, f"Next-pitch head ONNX drift: {max_diff_nxt}"
