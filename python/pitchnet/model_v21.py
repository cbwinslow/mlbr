"""PitchNet v2.1: Multi-Task Causal Pitch-Sequence GRU with Discrete 4-Class
Ball-in-Play Softmax ({OUT, 1B, XBH, HR}), Causal Batter EV/HardHit Priors,
Generative 10-Class Next-Pitch Head, and Dynamic-Axis ONNX Export.

Outputs:
  - bin_logits: (B, L, 5) -> [swing, whiff|swing, cs|take, k_pitch, in_play|swing]
  - bip_logits: (B, L, 4) -> 4-class softmax over {OUT, 1B, XBH(2B/3B), HR} | in_play
  - next_pitch_logits: (B, L, 10) -> 10 canonical pitch classes
"""
from __future__ import annotations

from pathlib import Path

import torch
import torch.nn as nn

from pitchnet.model import CAT_CARDINALITIES, CAT_EMBED_DIMS
from pitchnet.model_v2 import N_CANON_CLASSES, NUM_FEATURES_V2

BIP_CLASSES = ["OUT", "1B", "XBH", "HR"]
BIP_WOBA_WEIGHTS = [0.0, 0.89, 1.29, 2.08]
N_BIP_CLASSES = len(BIP_CLASSES)

# 32 numeric features: 30 from v2 + 2 strictly lagged batter contact-quality priors
NUM_FEATURES_V21 = list(NUM_FEATURES_V2) + [
    "ev_prior",
    "hardhit_prior",
]


class PitchNetV21(nn.Module):
    """Multi-task Causal GRU with discrete 4-class BIP softmax and next-pitch head."""

    def __init__(
        self,
        n_num: int = len(NUM_FEATURES_V21),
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

        # 5 binary heads: [swing, whiff|swing, cs|take, k_pitch, in_play|swing]
        self.bin_head = nn.Sequential(
            nn.Linear(d_model, d_model // 2),
            nn.GELU(),
            nn.Linear(d_model // 2, 5),
        )
        # 4-class discrete BIP head: {OUT, 1B, XBH, HR}
        self.bip_head = nn.Sequential(
            nn.Linear(d_model, d_model // 2),
            nn.GELU(),
            nn.Linear(d_model // 2, N_BIP_CLASSES),
        )
        # 10-class generative next-pitch head conditioned on h_t + next_ctx (3 floats)
        self.next_pitch_head = nn.Sequential(
            nn.Linear(d_model + 3, d_model // 2),
            nn.GELU(),
            nn.Linear(d_model // 2, n_next_classes),
        )

    def encode(self, x_num: torch.Tensor, x_cat: torch.Tensor) -> torch.Tensor:
        embs = [
            self.embeddings[name](x_cat[..., idx].clamp(0, CAT_CARDINALITIES[name] - 1))
            for idx, name in enumerate(self.cat_names)
        ]
        x = torch.cat([x_num] + embs, dim=-1)
        x_enc = self.input_proj(x)
        gru_out, _ = self.gru(x_enc)
        return self.post_norm(gru_out + x_enc)

    def forward(
        self,
        x_num: torch.Tensor,
        x_cat: torch.Tensor,
        next_ctx: torch.Tensor,
    ) -> tuple[torch.Tensor, torch.Tensor, torch.Tensor]:
        h = self.encode(x_num, x_cat)
        bin_logits = self.bin_head(h)
        bip_logits = self.bip_head(h)
        next_pitch_logits = self.next_pitch_head(torch.cat([h, next_ctx], dim=-1))
        return bin_logits, bip_logits, next_pitch_logits


def export_pitchnet_v21_onnx(
    model: PitchNetV21,
    onnx_path: str | Path,
    opset_version: int = 17,
) -> Path:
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
            output_names=["bin_logits", "bip_logits", "next_pitch_logits"],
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
                output_names=["bin_logits", "bip_logits", "next_pitch_logits"],
                dynamic_axes={
                    "x_num": {0: "batch", 1: "seq_len"},
                    "x_cat": {0: "batch", 1: "seq_len"},
                    "next_ctx": {0: "batch", 1: "seq_len"},
                    "bin_logits": {0: "batch", 1: "seq_len"},
                    "bip_logits": {0: "batch", 1: "seq_len"},
                    "next_pitch_logits": {0: "batch", 1: "seq_len"},
                },
                opset_version=opset_version,
                dynamo=False,
            )
    return onnx_path
