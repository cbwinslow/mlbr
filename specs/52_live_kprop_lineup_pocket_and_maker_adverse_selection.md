# SPEC-52: Live KXMLBKS Upcoming-Lineup Pocket (`next3_k_prior`) & Passive Maker Adverse-Selection Audit (`KXMLBKS` & `KXMLBTEAMTOTAL`)

- **Experiment ID:** `EXP-052`
- **Tier:** `5` (Production Live Pricing & Execution Microstructure)
- **Status:** Pre-registered
- **Governing ADRs:** `ADR-021` (aggregate-only Gold Parquets & figures), `ADR-045` (live `KXMLBKS` taker execution), `ADR-048` (`whiff_post` causal upgrade), `ADR-049` (`KXMLBTEAMTOTAL` taker rejection).

## 1. Research Questions
1. **Lineup Pocket Feature Alpha (`AC1`):** Does adding the opposing team's strictly causal (`d < t`, 2025 Statcast seeded + 2026 cumulative `m = 100` PA EB) upcoming 3-batter strikeout propensity (`next3_k_prior`, identified strictly from observed PAs `<= checkpoint`) and opposing lineup average K-rate (`lineup_k_prior`) improve Stage-2 remaining-strikeout prediction beyond `M2_whiff_post` (`mlbr::fit_live_hook_survival()`) on H2 Locked Test (`2026-07-01..2026-10-28`)?
2. **Passive Maker Execution & Adverse Selection (`AC2`):** Across live `KXMLBKS` and late-inning `KXMLBTEAMTOTAL` (`Innings 4–6`, where `yes_bias` reaches `+2.9` to `+5.0 pp`), can passive **maker** limit orders (0% maker fee, resting at the touch for 3 minutes `[ts_chk + 60, ts_chk + 240]`) survive real adverse selection (only filling when subsequent candlesticks trade/quote through our limit) and beat taker execution?

## 2. Pre-Registered Acceptance Criteria
- **AC1 (Lineup Pocket Upgrade):** `PASS` iff `next3_k_prior` or `lineup_k_prior` achieves `|z| >= 2.0` in Stage-2 NegBin on H1 Dev, reduces H2 Locked Test LogLoss by at least `-0.00010` vs. `M2_whiff_post`, and maintains or improves `T5 +1c` taker ROI (`2,000`-rep game-cluster CI `> 0%`).
- **AC2 (Passive Maker Viability):** `PASS` iff a passive maker tier achieves `fill_rate >= 15%` AND game-cluster bootstrap (2,000 reps) 95% CI lower bound `> 0%` on realized maker ROI after accounting for fill selection (adverse selection).

## 3. Outputs (ADR-021 Compliant, Aggregate-Only)
- Gold Parquets:
  - `data/gold/kalshi_2026_live_kprop_lineup_pocket_audit.parquet`
  - `data/gold/kalshi_2026_live_maker_adverse_selection_audit.parquet`
- Dark Cyber 4-Asset Figures (`site/figures/`):
  - `fig52_live_kprop_lineup_pocket_ablation.{png,rds,parquet,html}`
  - `fig52_live_maker_vs_taker_adverse_selection.{png,rds,parquet,html}`