# Spec 30: Multi-Rung Correlated K-Ladder Portfolio Sizing, Online Drift Calibration & Daily Slate CLI v3 (`EXP-030`)

## 1. Objective & Research Questions
`EXP-029` (`ADR-027`) established that starter-conditioned heteroscedastic dispersion (`M3_Hetero_Disp_NegBin`) improves full-PMF Count NLL (`2.21585 -> 2.21421`), 6-rung Log-Loss (`0.48935 -> 0.48870`), and upper-tail calibration (`5+` through `9+ K`) across all `29,154` locked `2025` OOS ladder contracts. Two production gaps remained:
1. **Year-Over-Year League K/Start Drift:** A frozen `2024` NegBin intercept leaves a residual `+1.3` to `+2.1 pp` realized-minus-predicted bias on `4+`–`6+ K` in `2025`.
2. **Intra-Starter Ladder Correlation Risk:** Kalshi `KXMLBKS` rungs (`4+`, `5+`, `6+`, `7+`, `8+`, `9+ K`) for the same starter are nested binary indicators. Naive independent Kelly sizing across active rungs double-counts bankroll risk.

`EXP-030` tests two pre-specified hypotheses on the locked `2025` regular-season OOS window (`4,859` starts × `6` rungs = `29,154` contracts across `182` game dates):
- **H1 (Online Causal Drift Calibration):** A strictly causal, empirical-Bayes in-season log-rate intercept update (using only prior dates $d_i < t$ with locked prior weight $N_0 = 500$ starts) reduces `4+`–`9+ K` max absolute calibration bias and improves 6-rung Log-Loss & Count NLL relative to static `M3_Hetero_Disp_NegBin`.
- **H2 (Exact Nested-Event Covariance Sizing):** Sizing multi-rung `KXMLBKS` portfolios with exact closed-form nested binary covariance (`mlbr::kalshi_k_ladder_kelly(mode = "joint_mv")`) achieves strictly lower peak-to-trough drawdown and higher risk-adjusted Sharpe / geometric bankroll growth than naive independent multi-rung Kelly (`"indep_naive"`), while preserving or improving positive ROI relative to `"best_single"`.

## 2. Mathematical Formulation

### 2.1 Strictly Causal Online In-Season League Drift Tracker
For any game date $t$ in the evaluation season, using strictly prior starts $\{i : d_i < t\}$:
$$\hat{\delta}_t = \log\left(\frac{\sum_{i: d_i < t} y_i + N_0 \bar{\mu}_{2024}}{\sum_{i: d_i < t} \hat{\mu}_i + N_0 \bar{\mu}_{2024}}\right), \qquad \tilde{\mu}_i = \hat{\mu}_i \cdot \exp(\hat{\delta}_{d_i})$$
- **Pre-Specified Prior Strength:** $N_0 = 500$ starts (locked a priori; zero 2025 hyperparameter tuning).
- **Zero-Leakage Invariant:** On Opening Day ($|\{i: d_i < t\}| = 0$), $\hat{\delta}_t \equiv 0$ exactly. Same-day starts never enter $\hat{\delta}_t$.

### 2.2 Exact Nested-Event Return Covariance Matrix
For a starter with monotonic survival probabilities $p_k = P(\text{SO} \ge k)$ ($k \in \{4, \dots, 9\}$) and active rungs $a, b$ with trade directions $s_a, s_b \in \{+1\text{ (YES)}, -1\text{ (NO)}\}$ and fee-adjusted unit execution costs $c_a, c_b$:
$$\text{Cov}\bigl(\mathbb{I}(\text{SO}\ge k_a), \mathbb{I}(\text{SO}\ge k_b)\bigr) = p_{\max(k_a, k_b)}\bigl(1 - p_{\min(k_a, k_b)}\bigr)$$
$$\Sigma_{ab} = \frac{s_a s_b \cdot p_{\max(k_a, k_b)}\bigl(1 - p_{\min(k_a, k_b)}\bigr)}{c_a c_b}, \qquad \mu_a = \frac{e_a}{c_a}$$
Exact non-negative multivariate fractional Kelly solves:
$$w^* = \kappa \cdot \arg\max_{w \ge 0} \left(\mu^\top w - \frac{1}{2} w^\top \Sigma w\right), \qquad \sum_j w_j \le w_{\max}$$
with locked parameters $\kappa = 0.25$ (quarter-Kelly), $w_{\max} = 0.02$ (`2.0%` max bankroll per starter), `min_edge = 0.025`, Kalshi `KXMLBKS` `Maker @ Mid` (`multiplier = 0.5`, `maker_ratio = 0.0`, `as_haircut_cents = 0.5`).

## 3. Portfolio Sizing Ablation Ladder (Locked 2025 OOS)
Against the v1 baseline market (`M1_Global_NegBin` / `EXP-020` `mu_m4` baseline probabilities):
1. `P0_Indep_Naive_Kelly`: Quarter-Kelly per active rung ignoring correlation (individual rung cap `2%`).
2. `P1_Indep_Capped_Kelly`: Quarter-Kelly per active rung, proportionally capped at `2%` total per starter.
3. `P2_Best_Single_Rung`: Single highest-Sharpe rung per starter, quarter-Kelly capped at `2%`.
4. `P3_Joint_MV_Ladder_Kelly`: Exact nested-covariance multivariate quarter-Kelly, capped at `2%` total per starter.

## 4. Verification & Acceptance Gates
- **Two-Stage Execution (`ADR-006`):** `models/30_kprop_ladder_portfolio_drift.R` supports `--smoke` (<15s) and `--full` (100% locked 2025 OOS).
- **Monotonicity & Zero-Leakage Invariants:** `100.00%` of starter ladders satisfy $P(4+) \ge \dots \ge P(9+)$; Opening Day $\hat{\delta} = 0$.
- **Gold Artifacts:**
  - `data/processed/slate_v3_kprop_ladder_2025.parquet` (full row-level 2025 ladder predictions wired into `R/price_daily_slate.R` v3)
  - `data/processed/kprop_ladder_drift_ablation_2025.parquet`
  - `data/processed/kprop_ladder_portfolio_backtest_2025.parquet`
- **4-Asset Dark Cyber Figures (`.rds < 5 MB`):** `klp30_01_online_drift_calibration` & `klp30_02_correlated_ladder_equity`.
- **1:1 Parity:** Study 30 + Lab 30 (`workbooks/lab30_*.R` & `site/workbooks/lab30_*.qmd`) + `ADR-028` + `experiments/registry.json`.
