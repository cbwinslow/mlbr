# Master Architecture Roadmap & Execution Specification: `mlbr` World-Class Quantitative Engine

- **Spec ID:** `SPEC-ROADMAP-WORLD-CLASS-ENGINE`
- **Status:** COMPLETE (Phases 0–5 Executed, Audited & Verified on `agy/world-class-engine`)
- **Date:** 2026-12-10
- **Branch / Worktree:** `agy/world-class-engine` at `/mnt/storage/Rprojects/mlbr-engine` (branched cleanly from `main` at `567cf2d`, isolated from parallel Claude Code work in `/mnt/storage/Rprojects/mlbr` and `/mnt/storage/Rprojects/mlbr-claude`).
- **Canonical Data Lake Root:** `/mnt/storage/Rprojects/mlbr` (resolved dynamically via `MLBR_LAKE_ROOT` / `mlbr::default_lake()`, zero data duplication).
- **Mission:** Close every identified mathematical, architectural, and operational gap across the 5-tier `mlbr` hierarchy—keeping **math and sabermetric fundamentals first** while elevating the codebase to world-class portability, reusability, polymorphism, interoperability, and testability.

---

## 0. Baseline Audit Summary (Why This Roadmap Exists)

As of commit `567cf2d`:
- **Strengths (Production-Grade):** Medallion data lake (`14.64M` Statcast pitches, `205k` Retrosheet games, `19` zero-copy DuckDB views), `30/30` lake proofs, `708+` unit tests, `60+` Q-CRISP studies with 1:1 companion labs, locked chronological splits, date-clustered bootstrap promotion gates, `PitchNet v1` Causal GRU (`4.96M` pitches materialized), `EXP-059` biomechanics/ABS audit (`-168.8 bps` LL; `-37.5%` 2026 ABS framing collapse), and `EXP-060` 4-layer multimodal Level 2 ensemble (`-8.05%` Pitcher K% RMSE, `-3.57%` Batter K% RMSE).
- **Critical Gaps to Close:**
  1. **Tier 1 (`PitchNet v1`):** Only models `swing`, `whiff|swing`, `cs|take`, `k_pitch`. Missing **contact-quality / batted-ball run-value heads** (`P(BIP)`, `E[xwOBA|contact]`, `P(HR|contact)`), **next-pitch generative head**, **batter biomechanics conditioning**, and **ONNX export** for R/Python interop.
  2. **Tier 4 (Monte Carlo Game Simulator):** `models/09_game_monte_carlo_simulator.R` is a static 24-base-out analytical Markov solver using prior-year team averages (scored worse than simple Log5 `M3`: `0.68225` vs `0.68065` LL; trails Kalshi by `~50–100 bps`). Missing a **true batting-order-aware, starter-hook-coupled, bullpen-handoff, uncertainty-propagating Monte Carlo simulator** inside `pkg/mlbr`.
  3. **Tier 1/2 (Pitch-Predicting Markov Chains & Causal/Hierarchical Inference):** `models/21_pitch_sequencing_entropy_markov.R` is descriptive only. Missing a **Hierarchical Dirichlet-Multinomial Next-Pitch Markov Chain** `P(pitch_type_{t+1}, zone_{t+1} | pitcher, stand, count, prev_pitch)` and **formal mixed-effects (`lme4`) variance decomposition / causal counterfactual inference**.
  4. **Codebase Architecture & Portability:** Core modeling math is duplicated across `63` standalone scripts (`bin_ll`, `fast_auc`, `brier`, DuckDB/plot boilerplate). Missing polymorphic model interfaces (`S3`/`S7`/`R6`) in `pkg/mlbr`, missing `pyproject.toml` for Python portability, missing `.rds` closure-bloat prevention inside `save_plot_assets()`, and missing formal multi-agent `git worktree` + ToS-safe OpenCode/OpenRouter workflow documentation.

---

## 1. Six-Phase Master Execution Plan

### Phase 0 — Portability, Deduplication & Safe Multi-Agent Hygiene *(Executing Now)*
**Deliverables:**
1. `pyproject.toml` at repo root pinning `python/pitchnet` dependencies (`torch`, `duckdb`, `numpy`, `scikit-learn`, `xgboost`, `pytest`, optional `onnx`/`onnxruntime`) and pytest configuration.
2. `pkg/mlbr/R/metrics.R` — canonical, vectorized, numerically stable, exported scoring & calibration library:
   - `mlbr_logloss(y, p, eps = 1e-9)`
   - `mlbr_brier(y, p)`
   - `mlbr_auc(y, p)` (exact $O(N \log N)$ Mann-Whitney AUC for `1M+` rows)
   - `mlbr_ece(y, p, n_bins = 10L)` (Expected Calibration Error + per-bin calibration table)
   - `mlbr_rmse(y, yhat)` / `mlbr_mae(y, yhat)` / `mlbr_r2(y, yhat)`
   - `mlbr_strip_plot_env(p)` (recursively strips heavy local closures from `ggplot` objects before `saveRDS()` so `.rds` files stay `< 1 MB` instead of `500 MB`) + upgrade `save_plot_assets()` to call it automatically.
3. `docs/MULTI_AGENT_WORKFLOW.md` — strict ToS-safe multi-agent operating manual:
   - `git worktree` isolation protocol (`mlbr`, `mlbr-claude`, `mlbr-engine`).
   - OpenCode v2 (`opencode run` / `opencode serve` / ACP) with **OpenRouter or commercial API keys ONLY** (explicit prohibition against extracting/proxying Claude Pro/Max consumer subscription OAuth tokens).
   - Shared contract handoffs via `specs/`, `DECISIONS.md`, and `experiments/registry.json`.
4. Unit tests in `pkg/mlbr/tests/testthat/test-metrics.R`.

---

### Phase 1 — Polymorphic R Modeling Core (`S3` + `S7` + `R6`) in `pkg/mlbr` *(Executing Now)*
**Design Principle:** Math and fundamentals first. Use the lightest idiomatic R OOP system for each role—never over-engineer.

**Deliverables:**
1. **S3 Polymorphic Model Interface (`pkg/mlbr/R/model_interface.R`):**
   - Base class `"mlbr_model"` with generic methods:
     - `mlbr_predict(object, newdata, ...)`
     - `mlbr_evaluate(object, newdata, y, ...)` (returns standardized `tibble` with `logloss`, `brier`, `auc`, `ece`, `rmse`, `n`)
     - `mlbr_calibrate(object, newdata, y, method = c("platt", "intercept"), ...)`
     - `print.mlbr_model()`, `summary.mlbr_model()`
   - Concrete reference S3 constructors:
     - `new_mlbr_model(fit, model_type, target, features, metadata, class = character())`
     - `mlbr_log5_model(...)` (multi-category Log5 matchup pricer over `c("SO", "BB", "HR", "1B", "2B", "3B", "OUT")`)
     - `mlbr_linear_model(...)` (wraps `glm`/`lm`/ridge predictions into the unified polymorphic contract)
2. **S7 Typed Domain Objects (`pkg/mlbr/R/domain_s7.R`, with `S7` in `Imports`):**
   - `PitcherProfile`: validated rates (`k_rate`, `bb_rate`, `hr_rate`, `babip`, `gb_rate`, `stuff_plus`, `pitchnet_csw_plus`, `mean_ip`, `sd_k_rate`, `hand`) with strict bounds checks (`[0, 1]`, finite, non-NA).
   - `BatterProfile`: validated rates (`k_rate`, `bb_rate`, `hr_rate`, `singles_rate`, `doubles_rate`, `triples_rate`, `woba`, `bat_speed`, `swing_length`, `sd_k_rate`, `hand`).
   - `LineupSpec`: validated 9-batter ordered list of `BatterProfile` objects + team code.
   - `SimConfig`: validated simulation parameters (`n_sims`, `seed`, `park_hr_factor`, `park_k_factor`, `park_run_factor`, `extra_innings_ghost = TRUE`, `propagate_uncertainty = TRUE`, `starter_max_bf`, `starter_hook_sd`).
   - S7 polymorphic generic `matchup_event_probs(pitcher, batter, config)` returning an exact 7-outcome probability vector (`SO, BB, HR, 1B, 2B, 3B, OUT`) summing strictly to `1.0` with platoon & park adjustments.
3. **R6 Vectorized Batting-Order & Bullpen Monte Carlo Engine (`pkg/mlbr/R/game_simulator.R`):**
   - `GameSimulator <- R6::R6Class("GameSimulator", ...)`:
     - Simulates `N` full 9-inning (+ ghost-runner extra-inning) MLB games tracking:
       - Exact **9-slot batting order rotation** for both Away and Home teams.
       - **Starter → Bullpen handoff** via stochastic starter batters-faced / hook-hazard draw (`BF_hook ~ Normal(mean_bf, hook_sd)` clamped to `[9, 36]`, or survival-curve draw).
       - **Posterior parameter uncertainty propagation** (`propagate_uncertainty = TRUE` draws pitcher/batter talent perturbations per simulation replicate so win/total/K distributions reflect true epistemic + aleatoric variance!).
       - **Coherent joint pricing from a single simulation run:** Full-Game Moneyline (`p_home_win`), F5 Moneyline (`p_home_f5`, `p_tie_f5`), Full-Game & F5 Totals (`mean_total`, `sd_total`, `P(total > line)`), Team Totals, and **Starter Strikeout distributions (`away_sp_k`, `home_sp_k` PMF & `P(K >= k)` ladder)**.
4. Comprehensive unit tests (`test-model-interface.R`, `test-game-simulator.R`) + `roxygen2::roxygenise()` + `devtools::test("pkg/mlbr")` + tarball `R CMD check --no-manual --no-vignettes` (`0/0/0`).

---

### Phase 2 — `EXP-064` (Next Available ID): Hierarchical Pitch-Predicting Markov Chain & Causal/Mixed-Effects Inference
**Goal:** Build a genuine generative **Next-Pitch Markov Predictor** and formal **Hierarchical Variance Decomposition** over 100% of Statcast (`2020–2026`).
- **Math:**
  1. **Hierarchical Dirichlet-Multinomial Markov Chain:**
     $$P(T_{t+1} = j \mid p, \text{hand}, c_t, T_t = i) = \frac{n_{p,h,c,i,j} + \alpha_1 \hat{\pi}_{\text{arch}(p),h,c,i,j} + \alpha_0 \hat{\pi}_{\text{league},h,c,i,j}}{N_{p,h,c,i} + \alpha_1 + \alpha_0}$$
     Evaluated strictly OOS on locked `2026` (`~710k` pitches) using multi-class LogLoss, Top-1/Top-2 accuracy, and Brier score vs. static pitcher arsenal prior and league count prior.
  2. **Joint Zone × Pitch-Type Transition Kernel** (3×3 in-zone + 4 shadow/chase zones × pitch family).
  3. **Formal `lme4` Mixed-Effects Variance Decomposition** (`whiff | swing` and `called_strike | take`) decomposing `pitcher + batter + catcher + umpire + park` random effects + empirical posterior SEs for Tier 4 uncertainty propagation.
  4. **Counterfactual Pitch-Mix Policy Evaluation (Doubly-Robust IPW):** Quantify expected `ΔWhiff%` / `ΔRV/100` from increasing 2-strike secondary usage.
- **Outputs:** Exported `pkg/mlbr/R/pitch_markov.R`, Gold Parquet transition priors, Study/Lab 64, ADR, `mlbr::lake_log_experiment()`.

---

### Phase 3 — `EXP-065`: Unified Level 2 → Level 4 Batting-Order & Bullpen Monte Carlo Validation (Locked `2026` OOS)
**Goal:** Wire `EXP-060` multimodal player projections + `PitchNet+` + `EXP-063` daily lineups/platoons + `EXP-046/056` starter hook-hazard survival + park/weather into `mlbr::GameSimulator` and benchmark **strictly out-of-sample on locked `2026`** against:
1. `M3` (Log5 baseline) and `M4` (legacy `EXP-009` static Markov).
2. Real **Kalshi `2026` Moneyline (`KXMLBGAME`)** and **Starter K-prop** closing/mid prices (preserving `ADR-021` privacy—no raw market prices in `data/gold/` or `site/`).
3. Ablation proving the marginal LogLoss/Brier/AUC lift of (a) batting-order rotation, (b) starter-to-bullpen hook coupling, (c) `EXP-060` multimodal projections, and (d) posterior uncertainty propagation.
- **Outputs:** Gold benchmark Parquet, Study/Lab 65, ADR, `mlbr::lake_log_experiment()`.

---

### Phase 4 — `EXP-066`: `PitchNet v2` Multi-Task Run-Value + Next-Pitch Generative Neural Network & ONNX Interop
**Goal:** Upgrade [python/pitchnet/model.py](file:///mnt/storage/Rprojects/mlbr/python/pitchnet/model.py) from `v1` (4 K/CSW heads) to `v2` (8 multi-task heads + biomechanics conditioning + ONNX export):
- **New Heads:**
  - Head 5: `P(in_play | swing)`
  - Head 6: `E[xwOBA | in_play]` (Huber loss)
  - Head 7: `P(HR | in_play)`
  - Head 8: **Next-Pitch Type Logits** `P(pitch_type_{t+1} | h_t, count_{t+1})` (cross-entropy over 15 pitch classes, directly comparable to Phase 2's Hierarchical Markov Chain!)
- **Architecture:** Causal GRU vs. Causal Transformer Encoder ablation on `2020–2024` train / `2025` val / locked `2026` test (`4.96M` pitches).
- **Interoperability:** Export `models/pitchnet_v2.onnx` + parity test (`max |PyTorch - ONNX| < 1e-5`) + materialize Silver `v_statcast_pitchnet_v2`.
- **Outputs:** `python/pitchnet/model_v2.py`, `models/pitchnet_v2.{pt,onnx}`, Silver Parquet, Study/Lab 66, ADR, `mlbr::lake_log_experiment()`.

---

### Phase 5 — `pkg/mlbr v0.2.0` Release & Production Ops Hardening
**Goal:** Production-ready release with zero tech debt.
1. Add `projections_2027_pitchers_unified.parquet` and `projections_2027_batters_unified.parquet` (`exact = TRUE`) to `proof_completeness()` (`32/32` lake proofs) + unit test verifying `exact = TRUE` fails explicitly on missing Gold files.
2. End-to-end dry-run replay of `R/live_kprop_paper_trader.R --pitchnet-shadow` → `R/settle_live_paper_ledger.R` → `R/report_paper_trading.R` on archived `2026` snapshots.
3. Bump `pkg/mlbr` to `0.2.0`, pass `make verify` + tarball `R CMD check --no-manual --no-vignettes` (`0/0/0`), render `quarto render site/`, merge cleanly into `main`.

---

## 2. Verification & Governance Invariants (Every Phase)
- **Full-Population Mandate:** `--smoke` for fast contract check, `--full` across 100% of data for final artifacts.
- **Zero Temporal Leakage:** Strict `d < t` / chronological splits (`<= 2024` train, `2025` val, `2026` locked OOS).
- **Deterministic Reproducibility:** Explicit `ORDER BY` before every `set.seed()` bootstrap or Monte Carlo draw.
- **Separate Builders from Auditors:** Independent read-only audit subagent + deterministic test/check gate before every commit.
