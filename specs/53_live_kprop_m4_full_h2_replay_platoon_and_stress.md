# SPEC-53: Full-H2 Production Paper-Trader Replay of `M4` (`whiff_post + next3_k_prior`), Platoon-Split Ablation & 10,000-Path Drawdown Stress Audit

- **Experiment ID:** `EXP-053`
- **Tier:** `5` (Production Live Pricing, Bankroll Sizing & Stress Testing)
- **Status:** Pre-registered
- **Governing ADRs:** `ADR-021`, `ADR-045`, `ADR-048`, `ADR-050`.

## 1. Research Questions
1. **Platoon-Split Lineup Pocket (`AC1`):** Does conditioning `next3_k_prior` on pitcher/batter handedness (`next3_platoon_k_prior`, same-hand vs. opposite-hand strictly causal `d < t` 2025-seeded batter K-rates) improve H2 Locked Test calibration (`LogLoss`) and `T5_NO_Only +1c` ROI over unsplit `M4` (`next3_k_prior`)?
2. **Full-H2 107-Day Production Paper-Trader Replay (`AC2`):** Running the upgraded `R/live_kprop_paper_trader.R` (`M4` via `pkg/mlbr` Release #8, `0.02x` Kelly, `0.50%` cap, `25%` causal intraday daily risk, exact order-level `kalshi_taker_fee()`) across the entire H2 Locked Test (`2026-07-01..2026-10-28`), does `M4` improve on `M2` across `T5_NO_Only` and `T6_NO_Only` at both `+1c` and `+2c` adverse slippage with 2,000-rep game-cluster 95% CI `> 0%`?
3. **10,000-Path Block-Bootstrap Drawdown Stress Test (`AC3`):** Using 3-day contiguous block bootstrap (10,000 simulated 107-day H2 seasons) on realized daily returns of `M4 T5_NO_Only (+1c)` and `M4 T6_NO_Only (+1c)`, quantify P50/P95/P99 MaxDD, P95 worst-5d DD, and `P(MaxDD <= -25%)` to calibrate hard production circuit-breaker thresholds for `R/report_paper_trading.R`.

## 2. Outputs (ADR-021 Compliant, Aggregate-Only)
- Gold Parquets:
  - `data/gold/kalshi_2026_live_kprop_m4_platoon_ablation.parquet`
  - `data/gold/kalshi_2026_live_kprop_m4_full_h2_replay.parquet`
  - `data/gold/kalshi_2026_live_kprop_m4_drawdown_stress.parquet`
- Dark Cyber 4-Asset Figures (`site/figures/`):
  - `fig53_m4_full_h2_equity_vs_m2.{png,rds,parquet,html}`
  - `fig53_m4_montecarlo_drawdown_stress.{png,rds,parquet,html}`