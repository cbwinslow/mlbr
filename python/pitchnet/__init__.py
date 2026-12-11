"""PitchNet: Causal Pitch-Sequence Neural Network & Interoperable Feature Bus."""
from __future__ import annotations

__all__ = ["PitchNet", "NUM_FEATURES", "CAT_CARDINALITIES"]


def __getattr__(name: str):
    if name in __all__:
        from . import model
        return getattr(model, name)
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
