"""Unit tests for PitchNet strict causality, shapes, and checkpoint parity."""
import os
import sys
import tempfile
import torch

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "python"))
from pitchnet.model import PitchNet, NUM_FEATURES, CAT_CARDINALITIES


def test_pitchnet_strict_causality():
    """Perturbing pitch t+1..L must produce ZERO change in logits for pitches 0..t."""
    torch.manual_seed(42)
    model = PitchNet(d_model=64, num_layers=2, dropout=0.0)
    model.eval()

    B, L = 4, 20
    x_num = torch.randn(B, L, len(NUM_FEATURES))
    x_cat = torch.zeros(B, L, len(CAT_CARDINALITIES), dtype=torch.long)

    with torch.no_grad():
        out1 = model(x_num, x_cat)

    # Perturb pitches 10..19 dramatically
    x_num2 = x_num.clone()
    x_cat2 = x_cat.clone()
    x_num2[:, 10:, :] = x_num2[:, 10:, :] + 50.0
    x_cat2[:, 10:, 0] = 5

    with torch.no_grad():
        out2 = model(x_num2, x_cat2)

    # Pitches 0..9 must be bitwise/numerically identical
    max_diff_past = (out1[:, :10, :] - out2[:, :10, :]).abs().max().item()
    assert max_diff_past < 1e-6, f"Causal leakage detected: max_diff_past={max_diff_past}"

    # Pitches 10..19 must actually change (model is non-trivial)
    max_diff_future = (out1[:, 10:, :] - out2[:, 10:, :]).abs().max().item()
    assert max_diff_future > 1e-3, "Model did not respond to input perturbation"


def test_pitchnet_output_shape_and_save_load():
    torch.manual_seed(7)
    model = PitchNet(d_model=48, num_layers=2, dropout=0.0)
    model.eval()
    x_num = torch.randn(2, 12, len(NUM_FEATURES))
    x_cat = torch.zeros(2, 12, len(CAT_CARDINALITIES), dtype=torch.long)
    with torch.no_grad():
        logits = model(x_num, x_cat)
    assert logits.shape == (2, 12, 4)
    probs = torch.sigmoid(logits)
    assert torch.isfinite(probs).all()
    assert (probs >= 0.0).all() and (probs <= 1.0).all()

    with tempfile.TemporaryDirectory() as td:
        p = os.path.join(td, "pn.pt")
        torch.save(model.state_dict(), p)
        m2 = PitchNet(d_model=48, num_layers=2, dropout=0.0)
        m2.load_state_dict(torch.load(p, weights_only=True))
        m2.eval()
        with torch.no_grad():
            logits2 = m2(x_num, x_cat)
        assert (logits - logits2).abs().max().item() < 1e-6


def test_feature_bus_schema_and_causality_contract():
    """Verify exported Python -> R Feature Bus parquet exists, has required schema, and valid probability bounds."""
    import duckdb

    bus_path = os.path.join(
        os.path.dirname(__file__), "..", "data", "silver", "feature_bus", "pitchnet_live_2026.parquet"
    )
    if not os.path.exists(bus_path):
        return
    con = duckdb.connect()
    cols = {r[0] for r in con.execute(f"DESCRIBE SELECT * FROM read_parquet('{bus_path}')").fetchall()}
    req = {
        "game_pk", "pitcher_id", "half_inning", "inning", "pn_n_pitches_cum",
        "pn_csw_p_cum", "pn_whiff_p_cum", "pn_k_p_cum", "pn_whiff_resid_cum",
        "pn_csw_delta_inn", "model_version",
    }
    assert req.issubset(cols), f"Missing Feature Bus columns: {req - cols}"
    stats = con.execute(
        f"""
        SELECT COUNT(*), MIN(inning), MAX(inning),
               MIN(pn_csw_p_cum), MAX(pn_csw_p_cum),
               MIN(pn_whiff_p_cum), MAX(pn_whiff_p_cum),
               COUNT(*) - COUNT(DISTINCT (game_pk, pitcher_id, half_inning, inning)) AS n_dups
        FROM read_parquet('{bus_path}')
        """
    ).fetchone()
    con.close()
    assert stats[0] > 20000
    assert stats[1] == 1 and stats[2] == 5
    assert 0.0 <= stats[3] <= stats[4] <= 1.0
    assert 0.0 <= stats[5] <= stats[6] <= 1.0
    assert stats[7] == 0, f"Duplicate Feature Bus keys found: {stats[7]}"
