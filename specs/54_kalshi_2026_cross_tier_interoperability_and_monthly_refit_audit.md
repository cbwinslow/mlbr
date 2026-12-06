# SPEC-54: Cross-Tier Feature Interoperability (`Stuff+` / `Location+` / `Seq+` / `Stamina`) & Monthly Expanding-Window Refit Audit (`EXP-054`)

- **Experiment ID:** `EXP-054`
- **Status:** Pre-Registered (Q-CRISP)
- **Target Vertical:** `KXMLBKS` (2026 H2 Locked Test, `2026-07-01..2026-10-31`, `N = 50,710` live quotes, `1,158` games)
- **Production Baseline:** `M4` (`whiff_post` + `next3_k_prior`, `pkg/mlbr` Release #8/#9, static H1 fit `d <= 2026-06-30`)

## Research Questions
1. **Cross-Tier Feature Interoperability (Tier 1 + Tier 2 -> Tier 5):** Do strictly causal prior-season (`2025`) Tier-1 pitch quality (`Stuff+`, `Location+` from Study 03), Tier-1 multi-pitch sequencing (`Seq+`, Count-Conditioned Entropy from Study 21), and Tier-2 starter stamina (`velo_retention_mph` from Study 13) add statistically significant out-of-sample LogLoss or execution ROI lift on top of `M4`'s in-game `whiff_post` + `next3_k_prior`?
2. **Monthly Expanding-Window Refit & Concept-Drift Audit:** Does refitting `M4` at monthly boundaries (`H1 -> Jul`, `H1+Jul -> Aug`, `H1+Jul-Aug -> Sep-Oct`) reduce within-season calibration drift and improve locked `Aug–Oct` LogLoss and `T5_NO_Only` / `T6_NO_Only` (`+1c` and `+2c` slippage) execution performance over a static H1-only fit?

## Pre-Registered Acceptance Criteria
- **AC1 (Cross-Tier Interoperability Promotion Gate):** A cross-tier candidate (`M4_StuffLoc`, `M4_StuffSeq`, or `M4_AllTiers`) is promoted into `pkg/mlbr` ONLY IF it improves locked H2 LogLoss vs `M4_Base` by at least `-0.00050` with a 2,000-rep game-cluster bootstrap 95% CI strictly `< 0`, AND does not degrade `T5_NO_Only (+1c)` ROI.
- **AC2 (Monthly Expanding-Window Refit Gate):** `M4_Expanding_Monthly` is promoted as the operational refit cadence ONLY IF on the locked post-refit window (`Aug–Oct 2026`), its game-cluster bootstrap 95% CI for `Delta LogLoss vs M4_Static_H1` is strictly `< 0` OR it achieves `Delta LogLoss <= 0` while improving `T5_NO_Only (+1c)` ROI and Calmar ratio.

## Governance & Privacy (`ADR-021`)
- All published Gold Parquets (`data/gold/kalshi_2026_live_kprop_*.parquet`) and figures (`site/figures/fig54_*`) contain **strictly aggregate metrics** (zero raw Kalshi prices or `KXMLB*` contract tickers).
