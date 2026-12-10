# SPEC-67: `PitchNet v2` Multi-Task Run-Value + Next-Pitch Generative Neural Network & ONNX Interop (`EXP-067`)

- **Spec ID:** `SPEC-67`
- **Experiment ID:** `EXP-067`
- **Status:** ACTIVE (Phase 4 of `SPEC-ROADMAP-WORLD-CLASS-ENGINE`)
- **Date:** 2026-12-10
- **Author:** Antigravity (`agy/world-class-engine`)
- **Predecessors:** `EXP-055` (`PitchNet v1` 4-head Causal GRU), `EXP-059` (Hawk-Eye bat-tracking biomechanics), `EXP-065` (Hierarchical Next-Pitch Markov Chain `1.6579` locked `2026` LogLoss benchmark).

---

## 1. Objective & Research Questions

1. **Upgrade `PitchNet` from 4 K/CSW Heads to 8 Multi-Task Run-Value + Generative Heads:**
   - Preserve all 4 `v1` heads (`swing`, `whiff|swing`, `called_strike|take`, `k_pitch`).
   - Add **3 Contact-Quality / Run-Value Heads:**
     - Head 5: `P(in_play | swing)` (masked BCE on swings)
     - Head 6: `E[xwOBA | in_play]` (masked Huber loss on balls in play with valid `estimated_woba_using_speedangle`)
     - Head 7: `P(HR | in_play)` (masked BCE on balls in play)
   - Add **Head 8 — Generative Next-Pitch Type Predictor:**
     - `P(pitch_class_{t+1} | h_t, next_balls, next_strikes, next_same_pa)` over the exact 10 canonical pitch classes (`FF, SI, FC, SL, ST, CU, KC, CH, FS, OTHER`) from `EXP-065`.
     - Benchmark directly against `EXP-065`'s Hierarchical Dirichlet-Multinomial Markov Chain (`1.6579` locked `2026` Multi-Class LogLoss, `40.4%` Top-1, `65.9%` Top-2) — AND test whether a convex ensemble of `PitchNet v2` + `EXP-065` Markov beats both!
2. **Causal Batter Biomechanics Conditioning:** Add strictly lagged (`season - 1` EB-shrunk) batter `bat_speed_prior` and `swing_length_prior` from `v_statcast_biomechanics` (`30` numeric features total) so `PitchNet v2` conditions swing/whiff/contact-quality predictions on batter kinematics without any in-pitch leakage.
3. **Production ONNX Interoperability:** Export `models/pitchnet_v2.onnx` with dynamic `(batch, seq_len)` axes and verify `max |PyTorch - ONNXRuntime| < 1e-5` across all 8 heads in `pytest`.

---

## 2. Strict Zero-Leakage Chronological Split

- **Train:** `2020–2024` regular-season Hawk-Eye Statcast (`~3.11M` pitches).
- **Validation (Epoch Selection & Scaler Lock):** `2025` (`~710k` pitches). Scaler mean/SD fit **strictly on `2020–2024`**.
- **Locked Out-of-Sample Test:** `2026` (`~714k` pitches).
- **Strict Causality Invariant:** Verified by unit test — modifying pitch $t+1$ inputs produces `0.0` (`< 1e-6`) change in all 8 head outputs at pitch $t$.

---

## 3. Deliverables
1. `python/pitchnet/model_v2.py` (`PitchNetV2`, `export_pitchnet_v2_onnx()`) + `tests/test_pitchnet_v2.py` (`pytest` 100% pass).
2. `python/pitchnet/train_v2.py` (`--smoke` & `--full`), producing `models/pitchnet_v2.pt`, `models/pitchnet_v2.onnx`, `data/gold/pitchnet_v2_2026_benchmark.parquet`, and `data/gold/pitchnet_v2_training_curve.parquet`.
3. 4-asset Dark Cyber figures (`fig_67_pitchnet_v2_multitask_eval`, `fig_67_pitchnet_v2_vs_markov_nextpitch`).
4. Study 67 (`site/analyses/67_pitchnet_v2_multitask_runvalue_nextpitch_onnx.qmd`), Lab 67 (`workbooks/lab67_*.R` + `site/workbooks/lab67_*.qmd`), `ADR-066`, and `EXP-067` registry entry.
