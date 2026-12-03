# Spec 29: Multi-Threshold Strikeout Ladder (`4+` to `9+ K`) & Starter-Conditioned Dispersion Calibration (`EXP-029`)

**Status:** ACTIVE  
**Owner:** `mlbr` Quantitative Engineering  
**Depends On:** `EXP-026` (`ADR-024`), `EXP-027` (`ADR-025`), `EXP-028` (`ADR-026`), `ADR-001`, `ADR-006`  
**Target Scripts:** `pkg/mlbr/R/market_benchmark.R`, `models/29_kprop_ladder_hetero_dispersion.R`  

---

## 1. Problem Statement & Motivation

`EXP-028` (`ADR-026`) established `KXMLBKS` (Starter Strikeouts) Maker-first execution as `mlbr`'s highest-margin 2027 prospective paper-trading testbed. On Kalshi, `KXMLBKS` lists a **multi-threshold ladder** (`4+`, `5+`, `6+`, `7+`, `8+`, `9+ K`) for every scheduled starter—`29,154` ladder contracts per MLB season.

`EXP-026` (`M7_LeashAware_KProp_v2`) upgraded the mean equation $\mu_i$ and lifted global NegBin dispersion $\theta$ from `89.25` to `136.67`, but still applies a **single constant $\theta$** across all starter archetypes and leash regimes. This study tests whether **starter-conditioned heteroscedastic dispersion** ($\theta_i$) improves locked `2025` OOS tail calibration, Count NLL, Ranked Probability Score (RPS), and 6-rung ladder Brier/Log-Loss across all `29,154` ladder contracts.

---

## 2. Candidate Dispersion Families (Strictly `2024` Train $\to$ Locked `2025` OOS)

Holding the validated `EXP-026` `M7_LeashAware_KProp_v2` mean $\mu_i$ fixed:
1. **`M0_Poisson`:** $\theta_i = \infty$ (equidispersed baseline).
2. **`M1_Global_NegBin` (`EXP-026` baseline):** Constant MLE $\theta$ across all starts (`2024` train).
3. **`M2_Regime_NegBin`:** Separate `2024` MLE $\theta_g$ for `Normal`, `Post-IL #1`, and `Opener/Reliever` starts.
4. **`M3_Hetero_Disp_NegBin`:** Continuous log-dispersion MLE fit via BFGS on `2024` train:
   $$\log(\theta_i) = \gamma_0 + \gamma_1 \log(\mu_i) + \gamma_2 \mathbb{I}_{\text{IL1}, i} + \gamma_3 \mathbb{I}_{\text{Opener}, i}$$

---

## 3. Evaluation Metrics & Mathematical Invariants

Evaluated strictly on locked `2025` OOS (`n = 4,859` starts, `29,154` ladder rungs `k ∈ {4, 5, 6, 7, 8, 9}`):
- **Full-PMF Count NLL:** $-\frac{1}{N}\sum \log P(\text{SO}_i = y_i \mid \mu_i, \theta_i)$
- **Ranked Probability Score (RPS, $K = 15$):** $\frac{1}{N}\sum_{i=1}^N \sum_{k=0}^{15} \left(F_i(k) - \mathbb{I}(y_i \le k)\right)^2$
- **6-Rung Mean Ladder Brier & Log-Loss** across `4+` to `9+ K`
- **Monotonicity Invariant:** $P(\text{SO} \ge 4) \ge P(\text{SO} \ge 5) \ge \dots \ge P(\text{SO} \ge 9)$ (`100.00%` of starts)

---

## 4. Required Artifacts & Verification
- `pkg/mlbr/R/market_benchmark.R`: `kalshi_k_ladder_probs()` + `testthat` tests + `R CMD check` `Status: OK`.
- `models/29_kprop_ladder_hetero_dispersion.R` (`--smoke` / `--full`) + 2 Dark Cyber 4-asset figures:
  1. `models/kld29_01_ladder_threshold_calibration.{png,rds,parquet,html}` (`.rds < 5 MB`).
  2. `models/kld29_02_dispersion_regime_tail_lift.{png,rds,parquet}` (`.rds < 5 MB`).
- Study 29 (`site/analyses/29_kprop_ladder_hetero_dispersion.qmd`), Lab 29 (`workbooks/lab29_kprop_ladder_hetero_dispersion_workbook.R` + `site/workbooks/lab29_kprop_ladder_hetero_dispersion_workbook.qmd`), `ADR-027`, and `experiments/registry.json`.
