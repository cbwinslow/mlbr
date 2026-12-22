"""PitchNet v2: Multi-Task Causal Pitch-Sequence Neural Network with
Contact-Quality / Run-Value Heads, Generative Next-Pitch Head & ONNX Export.

Strictly causal over pitcher-game outings (pitch t depends ONLY on pitches 1..t):
  Heads 1-4 (v1 parity):
    0: logit P(swing)
    1: logit P(whiff | swing)
    2: logit P(called_strike | take)
    3: logit P(strikeout_pitch)
  Heads 5-7 (contact quality & run value):
    4: logit P(in_play | swing)
    5: raw xwOBA | in_play (scaled via 2.0 * sigmoid -> [0, 2.0])
    6: logit P(HR | in_play)
  Head 8 (generative next-pitch predictor):
    10-class logits P(pitch_class_{t+1} | h_t, next_balls, next_strikes, next_same_pa)
    over CANON_PITCH_CLASSES = ["FF","SI","FC","SL","ST","CU","KC","CH","FS","OTHER"]
"""
from __future__ import annotations

from pathlib import Path

import torch
import torch.nn as nn

from pitchnet.model import (
    CAT_CARDINALITIES,
    CAT_EMBED_DIMS,
    NUM_FEATURES as V1_NUM_FEATURES,
)

# Canonical 10-class vocabulary matching EXP-065 mlbr_canonical_pitch_class()
CANON_PITCH_CLASSES = [
    "FF", "SI", "FC", "SL", "ST", "CU", "KC", "CH", "FS", "OTHER"
]
CANON_PT_MAP = {pt: i for i, pt in enumerate(CANON_PITCH_CLASSES)}
N_CANON_CLASSES = len(CANON_PITCH_CLASSES)

# PitchNet v2 numeric features: 28 v1 physics/tunneling + 2 causal prior-season batter biomechanics
NUM_FEATURES_V2 = list(V1_NUM_FEATURES) + [
    "bat_speed_prior",
    "swing_length_prior",
]


def canonical_pitch_idx(pitch_type: str | None) -> int:
    """Map raw Statcast pitch_type to 0..9 canonical class matching EXP-065."""
    if not pitch_type:
        return CANON_PT_MAP["OTHER"]
    pt = str(pitch_type).strip().upper()
    if pt == "FA":
        pt = "FF"
    elif pt == "SV":
        pt = "SL"
    return CANON_PT_MAP.get(pt, CANON_PT_MAP["OTHER"])


class PitchNetV2(nn.Module):
    """Multi-task Causal GRU predicting pitch outcomes, contact quality, and next pitch."""

    def __init__(
        self,
        n_num: int = len(NUM_FEATURES_V2),
        d_model: int = 128,
        num_layers: int = 2,
        dropout: float = 0.10,
        n_next_classes: int = N_CANON_CLASSES,
    ) -> None:
        super().__init__()
        self.n_num = n_num
        self.d_model = d_model
        self.n_next_classes = n_next_classes
        self.cat_names = list(CAT_CARDINALITIES.keys())

        self.embeddings = nn.ModuleDict(
            {
                name: nn.Embedding(CAT_CARDINALITIES[name], CAT_EMBED_DIMS[name])
                for name in self.cat_names
            }
        )
        in_dim = n_num + sum(CAT_EMBED_DIMS.values())
        self.input_proj = nn.Sequential(
            nn.Linear(in_dim, d_model),
            nn.LayerNorm(d_model),
            nn.GELU(),
            nn.Dropout(dropout),
            nn.Linear(d_model, d_model),
            nn.LayerNorm(d_model),
            nn.GELU(),
        )
        self.gru = nn.GRU(
            input_size=d_model,
            hidden_size=d_model,
            num_layers=num_layers,
            batch_first=True,
            dropout=dropout if num_layers > 1 else 0.0,
            bidirectional=False,
        )
        self.post_norm = nn.LayerNorm(d_model)

        # Heads 1-7: [swing, whiff|swing, cs|take, k_pitch, in_play|swing, xwoba|bip, hr|bip]
        self.outcome_head = nn.Sequential(
            nn.Linear(d_model, d_model // 2),
            nn.GELU(),
            nn.Linear(d_model // 2, 7),
        )

        # Head 8: Generative next-pitch predictor conditioned on h_t + next count context (3 floats)
        # next_ctx = [next_balls / 3.0, next_strikes / 2.0, next_same_pa]
        self.next_pitch_head = nn.Sequential(
            nn.Linear(d_model + 3, d_model // 2),
            nn.GELU(),
            nn.Linear(d_model // 2, n_next_classes),
        )

    def encode(
        self,
        x_num: torch.Tensor,
        x_cat: torch.Tensor,
    ) -> torch.Tensor:
        """Return strictly causal sequence hidden states (B, L, d_model)."""
        embs = [
            self.embeddings[name](x_cat[..., idx].clamp(0, CAT_CARDINALITIES[name] - 1))
            for idx, name in enumerate(self.cat_names)
        ]
        x = torch.cat([x_num] + embs, dim=-1)
        x_enc = self.input_proj(x)
        gru_out, _ = self.gru(x_enc)
        # Residual connection around GRU for gradient flow and single-pitch physics fidelity
        return self.post_norm(gru_out + x_enc)

    def forward(
        self,
        x_num: torch.Tensor,
        x_cat: torch.Tensor,
        next_ctx: torch.Tensor,
    ) -> tuple[torch.Tensor, torch.Tensor]:
        """Forward pass returning:
          - outcome_logits: (B, L, 7)
          - next_pitch_logits: (B, L, 10)
        """
        h = self.encode(x_num, x_cat)
        outcome_logits = self.outcome_head(h)
        next_pitch_logits = self.next_pitch_head(torch.cat([h, next_ctx], dim=-1))
        return outcome_logits, next_pitch_logits


def export_pitchnet_v2_onnx(
    model: PitchNetV2,
    onnx_path: str | Path,
    opset_version: int = 17,
) -> Path:
    """Export PitchNetV2 to ONNX with dynamic (batch, seq_len) axes."""
    onnx_path = Path(onnx_path)
    onnx_path.parent.mkdir(parents=True, exist_ok=True)
    model_eval = model.eval().cpu()

    dummy_num = torch.zeros(2, 8, model_eval.n_num, dtype=torch.float32)
    dummy_cat = torch.zeros(2, 8, len(model_eval.cat_names), dtype=torch.long)
    dummy_ctx = torch.zeros(2, 8, 3, dtype=torch.float32)

    import importlib.util
    import warnings

    if importlib.util.find_spec("onnxscript") is not None:
        batch_dim = torch.export.Dim("batch", min=1)
        seq_dim = torch.export.Dim("seq_len", min=1)
        torch.onnx.export(
            model_eval,
            (dummy_num, dummy_cat, dummy_ctx),
            str(onnx_path),
            input_names=["x_num", "x_cat", "next_ctx"],
            output_names=["outcome_logits", "next_pitch_logits"],
            dynamic_shapes=(
                {0: batch_dim, 1: seq_dim},
                {0: batch_dim, 1: seq_dim},
                {0: batch_dim, 1: seq_dim},
            ),
            opset_version=max(opset_version, 18),
            dynamo=True,
        )
    else:
        with warnings.catch_warnings():
            warnings.filterwarnings("ignore", category=DeprecationWarning)
            torch.onnx.export(
                model_eval,
                (dummy_num, dummy_cat, dummy_ctx),
                str(onnx_path),
                input_names=["x_num", "x_cat", "next_ctx"],
                output_names=["outcome_logits", "next_pitch_logits"],
                dynamic_axes={
                    "x_num": {0: "batch", 1: "seq_len"},
                    "x_cat": {0: "batch", 1: "seq_len"},
                    "next_ctx": {0: "batch", 1: "seq_len"},
                    "outcome_logits": {0: "batch", 1: "seq_len"},
                    "next_pitch_logits": {0: "batch", 1: "seq_len"},
                },
                opset_version=opset_version,
                dynamo=False,
            )
    return onnx_path
