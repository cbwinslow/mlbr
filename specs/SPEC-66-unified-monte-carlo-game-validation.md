# SPEC-66: Unified Level 2 -> Level 4 Batting-Order & Bullpen Monte Carlo Game Validation (`EXP-066`)

- **Spec ID:** `SPEC-66`
- **Experiment ID:** `EXP-066`
- **Status:** ACTIVE (Phase 3 of `SPEC-ROADMAP-WORLD-CLASS-ENGINE`)
- **Date:** 2026-12-10
- **Author:** Antigravity (`agy/world-class-engine`)
- **Predecessors:** `EXP-009` (legacy static 24-base-out Markov `M4`), `EXP-039` (2026 Kalshi ML audit), `EXP-060` (multimodal Level 2 projections), `EXP-065` (empirical-Bayes `post_se` uncertainty).

---

## 1. Objective & Research Questions

1. **Coherent Multi-Market Simulation:** Can `mlbr::GameSimulator` + `mlbr::mlbr_simulate_slate()` jointly price **Full-Game Moneyline**, **First-5-Innings (F5) Moneyline**, **Full-Game Totals**, and **Starting Pitcher Strikeouts (`SO` & `Over 5.5 K`)** across the entire locked **`2026` MLB regular season (`n = 2,429` games, `4,858` starts)** from a single unified batting-order & bullpen-handoff Monte Carlo engine?
2. **5-Step Ablation Ladder:** What is the exact marginal out-of-sample LogLoss / Brier / AUC / RMSE contribution of each modeling layer:
   - `A0_TeamAvg_Static`: Identical 9-slot team averages, fixed 24-BF starter hook, league bullpen, neutral park, no epistemic uncertainty (replicates legacy static simulator assumptions).
   - `A1_Plus_LineupOrder`: Actual 9-man daily starting batting order (`BatterProfile` slots 1–9 with handedness platoons) + actual starting pitchers (`PitcherProfile`) from strictly prior-season (`2023–2025`) Empirical-Bayes PA rates.
   - `A2_Plus_Hook_Bullpen_Park`: Adds causal starter leash (`mean_bf` + `hook_sd`), team-specific causal bullpen `PitcherProfile`, and `EXP-006` ballpark factors (`pf_hr`, `pf_so`, `pf_runs` from `ballpark_factors_2002_2025.parquet`).
   - `A3_Plus_InSeasonEB_PitchNet`: Adds strictly causal (`d < game_date`) in-season `2026` EB updates for starters, batters, and bullpens + `2025` `PitchNet+` prior shrinkage (`pitchnet_plus_*_leaderboards_2020_2026.parquet`, strictly `season == 2025`).
   - `A4_Full_EpistemicMC`: Full unified engine enabling `propagate_uncertainty = TRUE` with **`EXP-065` `season == 2025` empirical-Bayes posterior SEs** (`exp065_lme4_posterior_se.parquet`, never `2026`).
3. **Honest Benchmark vs. Incumbents:** Compare `A4_Full_EpistemicMC` (and Platt/intercept-calibrated `A4_Cal` using strictly `2026` H1-only or out-of-fold calibration, plus raw uncalibrated `A4`) against `M3_Log5` (`G0_v1` `0.68087` LL), `G2_v2` (`0.67674` LL), and Kalshi `2026` closing aggregate benchmark (`0.67174` LL from `ml_v2_kalshi_2026_info_audit.parquet`, honoring `ADR-021` privacy).

---

## 2. Strict Zero-Leakage Data Contract

- **Prior-Season PA Rates:** Computed strictly from `v_statcast_features` (`2023–2025`, `game_type = 'R'`, weighted `3/2/1` for `2025/2024/2023`, shrunk toward league PA rates with Empirical-Bayes pseudocounts $M = 150$ PA/BF).
- **Neural Prior:** `data/gold/pitchnet_plus_pitcher_leaderboards_2020_2026.parquet` and `pitchnet_plus_batter_leaderboards_2020_2026.parquet` filtered strictly to **`season == 2025`**!
- **Epistemic Uncertainty:** `data/processed/exp065_lme4_posterior_se.parquet` filtered strictly to **`season == 2025`**!
- **In-Season `2026` Updates:** Strictly `game_date < current_game_date` cumulative PA/BF outcomes shrunk toward each player's pre-season prior.
- **Lineups & Starters:** Exact pre-game starting 9-man batting order (`slot 1..9` by first appearance order per team) and starting pitchers (`inning == 1, FIRST_VALUE(pitcher)`) from `2026` regular-season Statcast, joined to official final scores (`v_mlbmeta_schedule`).
- **Determinism:** Explicit `ORDER BY game_date, game_pk` with deterministic per-game seed `202606600L + game_idx` across `16` parallel cores (`mlbr_simulate_slate()`).

---

## 3. Deliverables
1. `pkg/mlbr/R/game_simulator.R` (`mlbr_simulate_slate()`) + unit test in `test-game-simulator.R`.
2. `models/66_unified_monte_carlo_game_validation.R` (`--smoke` & `--full`, `N = 1,000` sims/game × `5` ablations × `2,429` games = `12.1M` full simulated MLB games on 16 cores!).
3. Gold Parquet outputs: `exp066_mc_ablation_summary.parquet`, `exp066_mc_game_predictions_2026.parquet`, `exp066_mc_kprop_summary.parquet`.
4. 4-asset Dark Cyber figures (`fig_66_mc_ablation_ladder`, `fig_66_mc_calibration_reliability`, `fig_66_mc_kprop_accuracy`).
5. Study 66 (`site/analyses/66_unified_monte_carlo_game_validation.qmd`), Lab 66 (`workbooks/lab66_*.R` + `site/workbooks/lab66_*.qmd`), `ADR-065`, and `EXP-066` registry entry.
