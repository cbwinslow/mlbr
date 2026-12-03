# Spec 26: Dynamic In-Season Team Strength & Leash-Aware Starter Strikeout Engine v2 (`EXP-026`)

- **Status:** Active
- **Experiment:** `EXP-026-DYNAMIC-INSEASON-TEAM-KPROP-V2`
- **Architecture Tier:** Level 4 / Level 5 v2
- **Upstream:** `EXP-014` (`p_m6_ml`), `EXP-015` (daily 9-man lineups), `EXP-020` (`M6_DynWorkload_H180_BFInf`), `EXP-022` (uncensored post-IL pitch-count leashes), `EXP-025` (real-price Kalshi error attribution)

## 1. Objective & Theoretical Grounding

`EXP-025` (`ADR-023`) identified two structural blind spots in the frozen `mlbr` v1 engines when benchmarked against live 2026 Kalshi prices:
1. **Second-Half Team-Strength Drift (`KXMLBGAME`):** Static pre-season team BaseRuns (`EXP-009` / `EXP-014`) trailed Kalshi by only `0.0011` LL in Apr–Jun, but drifted to `0.0091` LL behind in Jul–Oct as trade-deadline roster moves, injuries, and breakout seasons accumulated.
2. **Post-IL & Opener Leash Blind Spots (`KXMLBKS`):** `EXP-020`'s `M6_DynWorkload_H180_BFInf` ignores the uncensored `-8.75`-pitch / `-2.27`-BF Post-IL Return #1 leash validated in `EXP-022` (`ADR-018`) and treats openers/reliever-turned-starters identically to established rotation arms.

**Goal:** Test strictly chronologically (`2024` train $\to$ locked `2025` OOS, zero 2025 peeking) whether adding:
- **Part A (Game ML v2):** Causal exponentially-decayed in-season team run-differential (`rd_h`, shrunk toward `0.0` with $M = 20$ games) and daily 9-man lineup `wOBA` differential (`EXP-015`) strictly improves locked `2025` OOS Game ML Log-Loss and Brier — especially in the second half (`Jul 1+`).
- **Part B (K-Prop v2):** Causal Post-IL return flags (`is_il_1`, `is_il_2`, `is_il_3` from `gap_days >= 15`), short/extended rest (`short_rest`, `long_rest`), and opener/bulk-day indicator (`is_opener_prior`) strictly improves locked `2025` OOS Count NLL, SO RMSE, and `Over 5.5 K` Brier/AUC over `M6_DynWorkload_H180_BFInf`.

## 2. Inputs & Data Lake Queries

- **Part A (Game ML):** `data/processed/unified_pro_game_f5_totals_2024_2025.parquet` + `data/processed/daily_lineups_platoon_2024_2025.parquet` + strictly causal (`g2.game_date < g1.game_date`, same season) team runs scored/allowed from `v_retrosheet_games`:
  $$\text{RD}_{H}(c, t) = \frac{\sum_{d < t} 2^{-(t - d)/H} (RS_{c,d} - RA_{c,d})}{\sum_{d < t} 2^{-(t - d)/H} + M_G}, \qquad M_G = 20,\; H \in \{30, 60, 90, \infty\}$$
- **Part B (Starter K-Props):** `data/processed/dynamic_statespace_negbin_kprops_2024_2025.parquet` + `v_statcast_features` (causal `H=180d` `CSW%`/`K%`) + causal `gap_days` between consecutive starts within-season (`gap_days >= 15` defines an IL return sequence `is_il_1`, `is_il_2`, `is_il_3`, zero future peeking!) + `is_opener_prior` (`eb_bf_gs <= 17` or prior-season `GS/G < 0.50` with `<= 1` prior start).

## 3. Targets & Loss Functions

- **Part A:** `home_win` $\in \{0, 1\}$. Metrics: Log-Loss, Brier Score, ROC AUC overall and split by `1st Half (< Jul 1)` vs. `2nd Half (>= Jul 1)`.
- **Part B:** `sp_actual_so` $\in \{0, 1, \dots\}$. Metrics: Negative Binomial Count NLL, SO RMSE, `Over 5.5 K` Brier & ROC AUC, `Over 7.5 K` Brier, plus subgroup RMSE on Post-IL Return #1 starts.

## 4. Validation Strategy

- **Train / Hyperparameter Selection:** Strictly `2024` regular season (`n = 2,429` games; `4,858` starts). Half-life $H^*$ selected strictly on `2024` training Log-Loss.
- **Locked OOS Test:** Strictly `2025` regular season (`n = 2,430` games; `4,859` starts).

## 5. Baselines & Acceptance Criteria

- **Part A Baseline:** `EXP-014` `M6_Pro_Unified` (`2025` Brier `0.24435`). Accepted if `M7_Dynamic_InSeason_ML` lowers locked `2025` OOS Log-Loss and Brier, with positive second-half (`Jul 1+`) improvement.
- **Part B Baseline:** `EXP-020` `M6_DynWorkload_H180_BFInf` (`2025` Count NLL `2.22522`, RMSE `2.2879`, `Over 5.5 K` AUC `0.68545`). Accepted if `M7_LeashAware_KProp_v2` strictly lowers locked `2025` OOS Count NLL and SO RMSE.

## 6. Implementation Blueprint

- `models/26_dynamic_inseason_team_kprop_v2.R` (`--smoke` / `--full`)
- Gold outputs: `data/processed/dynamic_inseason_ml_ablation_2025.parquet`, `data/processed/dynamic_inseason_kprop_v2_ablation_2025.parquet`
- Dark Cyber 4-Asset figures: `models/dyn26_01_ml_second_half_ablation.*`, `models/dyn26_02_kprop_leash_ablation.*`
- Study 26 + Lab 26 (1:1 parity): `site/analyses/26_dynamic_inseason_team_kprop_v2.qmd`, `workbooks/lab26_dynamic_inseason_team_kprop_v2_workbook.R`, `site/workbooks/lab26_dynamic_inseason_team_kprop_v2_workbook.qmd`
