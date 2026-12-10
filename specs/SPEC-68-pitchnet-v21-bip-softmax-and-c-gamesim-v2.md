# SPEC-68: `PitchNet v2.1` Discrete 4-Class BIP Softmax + C-Accelerated `GameSimulator v2` (TTO Fatigue & Team Defense) (`EXP-068`)

- **Spec ID:** `SPEC-68`
- **Experiment ID:** `EXP-068`
- **Status:** ACTIVE
- **Date:** 2026-12-10
- **Author:** Antigravity (`agy/world-class-engine`)
- **Predecessors:** `EXP-066` (Unified Monte Carlo Validation), `EXP-067` (`PitchNet v2.0` 8-Head + ONNX).

---

## 1. Objective & Hypotheses

1. **Fix `PitchNet v2.0`'s Neutral `xwOBA | in_play` Head (`H1`):** Replacing Huber regression (`R² = -0.0034` in `EXP-067`) with a **4-Class Discrete Ball-in-Play Softmax (`{OUT, 1B, XBH (2B/3B), HR}`)** plus strictly lagged prior-season batter exit velocity (`ev_prior`) and hard-hit rate (`hardhit_prior`) yields strictly positive locked-`2026` `E[wOBA | BIP]` $R^2 > 0$, lower `RMSE`, and higher `P(HR | BIP)` AUC while preserving ONNX parity `< 1e-5`.
2. **100× Native C `GameSimulator` + TTO Fatigue & Team Defense (`H2`):** Moving the `GameSimulator` inner loop to standard C99 (`pkg/mlbr/src/game_sim.c`) unlocks `n_sims = 4,000` (`9.72M` simulated games across all `2,429` locked `2026` games in `< 30s`), eliminating `n_sims = 300` MC noise (`~15 bps`) while quantifying the locked `2026` OOS lift of `tto_fatigue = TRUE` and strictly causal team defensive BABIP (`home_def_factor`, `away_def_factor`).

---

## 2. Deliverables
1. `pkg/mlbr/src/game_sim.c` + updated `SimConfig` (`tto_fatigue`, `home_def_factor`, `away_def_factor`) + `31/31` `test-game-simulator.R` tests (`10k` games `< 0.5s`).
2. `python/pitchnet/model_v21.py`, `python/pitchnet/train_v21.py`, `tests/test_pitchnet_v21.py`, `models/pitchnet_v21.onnx`.
3. `models/68_c_gamesim_v2_and_pitchnet_v21_eval.R` (`--full`), Gold Parquet tables, 4-asset Dark Cyber figures, Study 68 + Lab 68, `ADR-067`, and `EXP-068` registry entry.
