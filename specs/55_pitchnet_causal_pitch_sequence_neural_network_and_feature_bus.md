# SPEC-55: `PitchNet` — Large-Scale Causal Pitch-Sequence Neural Network & Cross-Language Feature Bus (`EXP-055`)

- **Experiment ID:** `EXP-055`
- **Status:** Pre-Registered (Q-CRISP)
- **Corpus:** Hawk-Eye Statcast (`2020–2026`, `4.96M` valid-physics pitches across `18,057` MLB games)
  - **Train:** `2020–2024` (`3,350,935` pitches, `12,445` games)
  - **Validation:** `2025` (`791,301` pitches, `2,825` games)
  - **Locked OOS Test:** `2026` (`818,879` pitches, `2,787` games) + Locked H2 `KXMLBKS` (`N = 50,710` live quotes, `1,158` games)
- **Interoperability Architecture:** PyTorch `PitchNet` (`python/pitchnet/`) -> Versioned Parquet Feature Bus (`data/silver/feature_bus/pitchnet_live_2026.parquet`) -> R `mlbr` Live Survival Engine (`M4`).

## Research Questions
1. **Tier-1 Pitch-Level Neural Lift (`AC1`):** Does a multi-task **Causal Pitch-Sequence GRU (`PitchNet`)** operating over full pitcher-game outings outperform a matched-feature `xgboost hist` tabular baseline on locked `2026` OOS pitch-level `Whiff | Swing` LogLoss, `Called Strike | Take` LogLoss, `CSW` LogLoss, and `Strikeout Pitch` LogLoss?
2. **Cross-Tier Interoperability Transfer (`AC2`):** Unlike stale prior-season `2025` `Stuff+` (`EXP-054`, which degraded locked H2 `KXMLBKS` by `+17.9 bps`), do **real-time 2026 `PitchNet` live outing features** (`pn_csw_p_cum`, `pn_whiff_p_cum`, `pn_k_p_cum`, `pn_csw_delta_inn`) exported via the Python -> R Feature Bus improve `M4` on locked H2 `KXMLBKS` (`N = 50,710` quotes, exact 5-fold OOF Stage-1 parity)?

## Pre-Registered Acceptance Criteria
- **AC1 (Pitch-Level OOS Gate):** On locked `2026` Statcast pitches (`N = 818,879`), `PitchNet` beats matched-feature `xgboost hist` on BOTH `Whiff | Swing` LogLoss AND `CSW` LogLoss (`Delta LL < 0`).
- **AC2 (Live Market Transfer Gate):** Adding `PitchNet` live outing features to `M4` on locked H2 `KXMLBKS` (`N = 50,710` quotes) improves LogLoss by `>= 5 bps` (`Delta LL <= -0.00050`, 2,000-rep game-cluster bootstrap 95% CI strictly `< 0`) without degrading `T5_NO_Only (+1c)` ROI.

## Governance & Privacy (`ADR-021`)
- All published Gold Parquets (`data/gold/pitchnet_2026_*.parquet`) and figures (`site/figures/fig55_*`) contain strictly aggregate metrics (zero raw Kalshi prices or `KXMLB*` tickers). Model weights (`models/pitchnet_v1.pt`) and silver feature bus (`data/silver/feature_bus/`) remain local to the homelab data lake.
