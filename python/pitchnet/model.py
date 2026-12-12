"""Causal Pitch-Sequence Neural Network (PitchNet) in PyTorch.

Processes full pitcher-game outings strictly causally (pitch t depends ONLY on
pitches 1..t of that outing) using a Residual Physics/Context Encoder followed
by a 2-layer Causal GRU and 4 multi-task probability heads:
  1. P(swing)
  2. P(whiff | swing)
  3. P(called_strike | take)
  4. P(strikeout_pitch)
"""
from __future__ import annotations

import torch
import torch.nn as nn

PITCH_TYPES = [
    "FF", "SI", "FC", "SL", "ST", "CU", "KC", "CH", "FS", "SV", "KN", "EP", "SC", "FO", "CS"
]
PT_MAP = {pt: i + 1 for i, pt in enumerate(PITCH_TYPES)}  # 0 = unknown/other

# Season split used by `train_and_export.py` for pitchnet_v1: fit on <= TRAIN_MAX_YEAR,
# epoch selected on VAL_YEAR, later seasons untouched. Scores for train/val seasons are
# in-sample; only "test" rows are out-of-sample.
TRAIN_MAX_YEAR = 2024
VAL_YEAR = 2025


def pitchnet_split(year: int) -> str:
    """Return the pitchnet_v1 training role of a season: 'train', 'val' or 'test'."""
    year = int(year)
    if year <= TRAIN_MAX_YEAR:
        return "train"
    if year == VAL_YEAR:
        return "val"
    return "test"

NUM_FEATURES = [
    "release_speed",
    "release_spin_rate",
    "spin_sin",
    "spin_cos",
    "pfx_x",
    "pfx_z",
    "release_pos_x",
    "release_pos_z",
    "release_extension",
    "plate_x",
    "plate_z",
    "plate_z_rel",
    "vx0",
    "vy0",
    "vz0",
    "ax",
    "ay",
    "az",
    "delta_velo",
    "delta_pfx_x",
    "delta_pfx_z",
    "delta_plate_x",
    "delta_plate_z",
    "delta_rel_x",
    "delta_rel_z",
    "same_pitch_type_prev",
    "pitch_num_game_norm",
    "pitch_num_pa_norm",
]

# Fixed categorical cardinalities (index 0 reserved for unknown/other)
CAT_CARDINALITIES = {
    "pitch_type_idx": 16,
    "p_throws_idx": 3,
    "stand_idx": 3,
    "balls_idx": 5,
    "strikes_idx": 4,
    "outs_idx": 4,
    "base_state_idx": 9,
    "inning_idx": 11,
}

CAT_EMBED_DIMS = {
    "pitch_type_idx": 8,
    "p_throws_idx": 2,
    "stand_idx": 2,
    "balls_idx": 3,
    "strikes_idx": 3,
    "outs_idx": 2,
    "base_state_idx": 4,
    "inning_idx": 4,
}


class PitchNet(nn.Module):
    """Multi-task Causal Pitch-Sequence GRU for pitch quality & live outing dynamics."""

    def __init__(
        self,
        n_num: int = len(NUM_FEATURES),
        d_model: int = 96,
        num_layers: int = 2,
        dropout: float = 0.10,
    ) -> None:
        super().__init__()
        self.n_num = n_num
        self.d_model = d_model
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
        # Unidirectional (strictly causal) GRU over pitcher outing sequence
        self.gru = nn.GRU(
            input_size=d_model,
            hidden_size=d_model,
            num_layers=num_layers,
            batch_first=True,
            dropout=dropout if num_layers > 1 else 0.0,
            bidirectional=False,
        )
        self.post_norm = nn.LayerNorm(d_model)
        self.head = nn.Sequential(
            nn.Linear(d_model, d_model // 2),
            nn.GELU(),
            nn.Linear(d_model // 2, 4),  # [swing, whiff|swing, cs|take, k_pitch]
        )

    def encode(
        self,
        x_num: torch.Tensor,
        x_cat: torch.Tensor,
        h0: torch.Tensor | None = None,
    ) -> tuple[torch.Tensor, torch.Tensor]:
        """Return causal sequence representations (B, L, d_model) and final hidden state."""
        embs = [
            self.embeddings[name](x_cat[..., idx].clamp(0, CAT_CARDINALITIES[name] - 1))
            for idx, name in enumerate(self.cat_names)
        ]
        x = torch.cat([x_num] + embs, dim=-1)
        x_enc = self.input_proj(x)
        seq_out, hn = self.gru(x_enc, h0)
        h = self.post_norm(seq_out + x_enc)
        return h, hn

    def forward(
        self,
        x_num: torch.Tensor,
        x_cat: torch.Tensor,
        h0: torch.Tensor | None = None,
    ) -> torch.Tensor:
        """Return raw logits of shape (B, L, 4): [swing, whiff|swing, cs|take, k_pitch]."""
        h, _ = self.encode(x_num, x_cat, h0=h0)
        return self.head(h)
