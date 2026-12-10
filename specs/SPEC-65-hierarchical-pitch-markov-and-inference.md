# SPEC-65: Hierarchical Pitch-Predicting Markov Chain, Mixed-Effects Variance Decomposition & Counterfactual Pitch-Mix Inference (`EXP-065`)

- **Spec ID:** `SPEC-65`
- **Experiment ID:** `EXP-065`
- **Status:** ACTIVE (Phase 2 of `SPEC-ROADMAP-WORLD-CLASS-ENGINE`)
- **Date:** 2026-12-10
- **Author:** Antigravity (`agy/world-class-engine`)
- **Predecessors:** `EXP-021` (descriptive pitch sequencing entropy), `EXP-059` (2026 ABS framing & biomechanics audit), `SPEC-ROADMAP-WORLD-CLASS-ENGINE` (Phase 1 S3/S7/R6 core).

---

## 1. Objective & Research Questions

1. **Generative Next-Pitch Markov Prediction:** Can a 3-level Empirical-Bayes **Hierarchical Dirichlet-Multinomial Markov Chain** with arsenal-modulated transition lifts outperform static pitcher arsenal priors (`M2`) and memoryless count-conditional priors (`M3`) on **strictly out-of-sample locked `2026` pitches** (`~717k` regular-season pitches)?
2. **Joint Pitch-Family × Attack-Zone Sequencing:** Does a 16-state joint `(pitch_family × attack_zone)` Markov transition model beat marginal and count-only baselines on locked `2026`, and does a pitcher's **OOS Sequencing Predictability (Mutual Information / Conditional Entropy reduction)** correlate with run prevention and whiff rate?
3. **Formal `lme4` Crossed Mixed-Effects Variance Decomposition:** How much variance in `whiff | swing` and `called_strike | take` belongs to **Pitcher, Batter, Catcher, and Park** across `2024`, `2025`, and `2026` (providing an independent mixed-effects cross-check of `EXP-059`'s 2026 ABS catcher-framing collapse), and what are the empirical-Bayes posterior standard errors (`postVar`) needed for Tier 4 Monte Carlo epistemic uncertainty propagation?
4. **Counterfactual Pitch-Mix Policy Evaluation (AIPW / Doubly-Robust IPW):** Using the out-of-sample Markov propensity score $\hat{e}(X) = P(\text{Secondary} \mid \text{pitcher}, \text{platoon}, \text{count}, \text{prev\_pitch})$, what is the causal Average Treatment Effect (ATE) and count-stratified CATE of throwing a secondary pitch vs. a fastball on 2-strike counts (`0-2`, `1-2`, `2-2`, `3-2`) for both `is_whiff` and `pitcher_run_exp` (RV/100)?

---

## 2. Data Scope & Chronological Split (Zero Leakage)

- **Source:** `v_statcast_features` joined to `v_statcast` (for `fielder_2` catcher ID) via `mlbr::lake_duckdb()`, regular-season (`game_type = 'R'`) Hawk-Eye era `2020–2026` (`~4.55M` pitches).
- **Canonical 10-Class Pitch Vocabulary:** `c("FF", "SI", "FC", "SL", "ST", "CU", "KC", "CH", "FS", "OTHER")` (`SV -> SL`, `FA -> FF`, rare `<0.1%` types `-> OTHER`).
- **Strict Chronological Splits:**
  - **Train:** `2020–2024` (`~3.12M` pitches)
  - **Validation / Hyperparameter Tuning:** `2025` (`~712k` pitches)
  - **Locked Out-of-Sample Test:** `2026` (`~717k` pitches; evaluated both with `2020–2024` fit and with strictly causal `2020–2025` refit using hyperparameters locked on `2025`).
- **Determinism:** Explicit `ORDER BY game_date, game_pk, at_bat_number, pitch_number` before all sequence shifts and date-clustered bootstraps (`B = 1000`, `set.seed(2026065)`).

---

## 3. Mathematical Contracts

### 3.1 Arsenal-Modulated Hierarchical Dirichlet-Multinomial Markov Chain
For state $(p, h, c, i)$ where $p$ = pitcher, $h = (\text{p\_throws}, \text{stand})$, $c = (\text{balls}, \text{strikes})$, and $i = T_{t-1} \in \{\text{START}, 1, \dots, K\}$:
1. Empirical-Bayes pitcher arsenal:
   $$\hat{a}_{p,j} = \frac{n_{p,j} + \alpha_{\text{new}} \bar{\pi}_j}{N_p + \alpha_{\text{new}}}$$
2. League transition lift (with small Laplace smoothing $\epsilon = 1.0$):
   $$\text{lift}_{h,c,i,j} = \frac{\hat{\pi}^{(0)}_{h,c,i,j}}{\bar{\pi}_j}, \qquad \tilde{\pi}^{\text{lift}}_{p,h,c,i,j} = \frac{\hat{a}_{p,j} \cdot \text{lift}_{h,c,i,j}}{\sum_{k=1}^K \hat{a}_{p,k} \cdot \text{lift}_{h,c,i,k}}$$
3. Pitcher count-level posterior (shrunk toward count-modulated arsenal):
   $$\hat{\pi}^{(1)}_{p,h,c,j} = \frac{n_{p,h,c,j} + \alpha_{\text{arsenal}} \tilde{\pi}^{\text{cnt}}_{p,h,c,j}}{N_{p,h,c} + \alpha_{\text{arsenal}}}$$
4. Full hierarchical transition posterior:
   $$P(T_t = j \mid p, h, c, i) = \frac{n_{p,h,c,i,j} + \alpha_{\text{cnt}} \hat{\pi}^{(1)}_{p,h,c,j} + \alpha_{\text{seq}} \tilde{\pi}^{\text{lift}}_{p,h,c,i,j}}{N_{p,h,c,i} + \alpha_{\text{cnt}} + \alpha_{\text{seq}}}$$

### 3.2 Evaluation & Promotion Gate
- Primary metric: **Multi-class LogLoss** (`mlbr_multiclass_logloss`), secondary: **Multi-class Brier**, **Top-1 Accuracy**, **Top-2 Accuracy**.
- Promotion gate: `M4` (Hierarchical Markov Chain) must beat `M3` (memoryless count-conditional Dirichlet-Multinomial) and `M2` (static pitcher arsenal) on locked `2026` with **date-clustered 95% bootstrap CI strictly `< 0`** on `ΔLogLoss`.

### 3.3 Mixed-Effects Variance Decomposition (`lme4`)
Crossed random-intercept linear probability models fit separately per season (`2024`, `2025`, `2026`):
- `is_whiff ~ balls + strikes + I(p_throws == stand) + (1 | pitcher) + (1 | batter) + (1 | catcher) + (1 | home_team)` on swings (`is_swing == 1`).
- `is_called_strike ~ balls + strikes + I(p_throws == stand) + (1 | pitcher) + (1 | batter) + (1 | catcher) + (1 | home_team)` on takes (`is_swing == 0`).
Extract exact variance components ($\sigma^2_g$), Intraclass Correlation Coefficients ($\text{ICC}_g$), and empirical-Bayes posterior SEs (`postVar`) for Gold export.

### 3.4 Doubly-Robust AIPW Counterfactual Pitch-Mix Estimator
On 2-strike pitches (`strikes == 2`), let $A = \mathbb{I}(T_t \notin \{\text{FF}, \text{SI}, \text{FC}\})$, propensity $\hat{e}(X) = \text{clip}\big(\sum_{j \notin \text{FB}} \hat{P}_{\text{Markov}}(T_t = j \mid X), 0.05, 0.95\big)$, and cross-fitted outcome regressions $\hat{\mu}_1(X), \hat{\mu}_0(X)$:
$$\hat{\tau}_{\text{AIPW}} = \frac{1}{N} \sum_{i=1}^N \left[ \hat{\mu}_1(X_i) - \hat{\mu}_0(X_i) + \frac{A_i (Y_i - \hat{\mu}_1(X_i))}{\hat{e}(X_i)} - \frac{(1 - A_i)(Y_i - \hat{\mu}_0(X_i))}{1 - \hat{e}(X_i)} \right]$$

---

## 4. Deliverables
1. `pkg/mlbr/R/metrics.R` (`mlbr_multiclass_logloss`, `mlbr_multiclass_brier`) & `pkg/mlbr/R/pitch_markov.R` (`mlbr_canonical_pitch_class`, `mlbr_pitch_markov_fit`, `mlbr_predict.mlbr_pitch_markov`).
2. `pkg/mlbr/tests/testthat/test-pitch-markov.R` + `0/0/0` tarball `R CMD check`.
3. `models/65_hierarchical_pitch_markov_and_inference.R` (`--smoke` & `--full`).
4. Gold Parquet artifacts in `data/processed/exp065_*` (benchmark summary, pitcher predictability, lme4 variance components & posterior SEs, AIPW counterfactuals).
5. 4-asset Dark Cyber figures (`models/fig_65_*.{png,rds,parquet,html}` + `site/assets/`).
6. Q-CRISP Study `site/analyses/65_hierarchical_pitch_markov_and_inference.qmd` + 1:1 Lab `workbooks/lab65_hierarchical_pitch_markov_and_inference.R` + `site/workbooks/lab65_hierarchical_pitch_markov_and_inference.qmd`, `ADR-064`, and `EXP-065` registry entry.
