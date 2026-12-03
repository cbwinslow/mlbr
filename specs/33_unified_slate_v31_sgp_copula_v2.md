# SPEC-33: Unified Daily Slate CLI v3.1 (Batter Props v2) & Full-Stack v2/v3 Marginal SGP Copula Refresh

- **Experiment ID:** `EXP-033`
- **Decision Record:** `ADR-031`
- **Tier:** Tier 5 (Prediction Market Valuation, Joint Pricing & Unified Execution)
- **Status:** Active Specification
- **Upstream Dependencies:**
  - `EXP-018` (`data/processed/sgp_copula_ablation_metrics_2025.parquet` — frozen 2024 MLE Gaussian Copula $\hat{\rho}_{2024}$)
  - `EXP-026` (`data/processed/slate_v2_ml_preds_2025.parquet` — Dynamic In-Season Team RD + Daily Lineup Game ML v2)
  - `EXP-030` (`data/processed/slate_v3_kprop_ladder_2025.parquet` — Online-Drift + Hetero-Dispersion Pitcher K-Ladders v3)
  - `EXP-032` (`data/processed/slate_v2_batter_props_2025.parquet` — Causal Bat-Tracking, Pull-Air% & Opposing SP Vulnerability Batter Props v2)

## 1. Research Hypothesis & Sklar's Theorem Separation

Under **Sklar's Theorem**, any continuous or latent-threshold bivariate joint distribution $H(x_1, x_2)$ decomposes cleanly into its univariate marginals $(F_1, F_2)$ and its dependence copula $C_\rho$:
$$
P(Y_1 = 1, Y_2 = 1) = C_{\rho}\bigl(p_1, p_2\bigr) = \Phi_2\bigl(\Phi^{-1}(p_1), \Phi^{-1}(p_2); \rho\bigr)
$$
where $\Phi_2(\cdot, \cdot; \rho)$ is evaluated via exact 16-point Gauss-Legendre Plackett quadrature.

In `EXP-018`, we estimated the 2-leg Gaussian Copula dependence parameters $\hat{\rho}_{2024}$ strictly on the `2024` season (`43,722` batter-games / `2,429` games) using v1 marginals (`EXP-014` ML, `EXP-019` TB, `EXP-020` K-prop). Between `EXP-026` and `EXP-032`, we upgraded all three Tier-5 marginal engines independently.

**Central Hypothesis (`H1`):** Holding $\hat{\rho}_{2024}$ **strictly frozen** (zero 2025 re-fitting, zero temporal leakage) and substituting the upgraded v2/v3 marginals into all six core 2-leg Same-Game Parlays (`SGP1`–`SGP6`, `138,115` locked `2025` OOS parlay instances):
1. **Joint 4-Cell NLL** and **Binary Parlay Log-Loss** will improve across the board (`M3_v23_Copula` strictly beats `M1_v1_Copula`).
2. **Calibration Bias (`pp`)** on strikeout-linked SGPs (`SGP2_HomeSP_O55K_Over85` and `SGP3_HomeML_HomeSP_O55K`) will collapse dramatically because `EXP-030` v3 online-drift K-props eliminate the `-2.7 pp` to `-4.3 pp` 2025 under-prediction bias inherited from v1 K-props.
3. **Dependence Invariance (`H2`):** The frozen 2024 MLE $\hat{\rho}_{2024}$ remains structurally stable on 2025 OOS when paired with v2/v3 marginals, confirming that copula dependence does not need to be re-tuned after every marginal upgrade.

## 2. Evaluated 2-Leg Same-Game Parlays (`2025` Locked OOS)

| SGP ID | Leg 1 (v1 $\to$ v2/v3) | Leg 2 (v1 $\to$ v2/v3) | Frozen $\hat{\rho}_{2024}$ | Locked 2025 OOS $N$ |
| :--- | :--- | :--- | :---: | :---: |
| `SGP1_HomeML_F5Home` | Home ML (`p_m6_ml` $\to$ `p_m7b_v2`) | F5 Home Win (`p_m6_f5`, unchanged) | `+0.839` | `2,044` (excl. F5 ties) |
| `SGP2_HomeSP_O55K_Over85` | Home SP O5.5 K (`p_m4_o55` $\to$ `p_ge_6`) | Over 8.5 Runs (`p_over85`, 2024 GLM) | `-0.191` | `2,430` |
| `SGP3_HomeML_HomeSP_O55K` | Home ML (`p_m6_ml` $\to$ `p_m7b_v2`) | Home SP O5.5 K (`p_m4_o55` $\to$ `p_ge_6`) | `+0.195` | `2,430` |
| `SGP4_BatterHR_TeamML` | Batter 1+ HR (`p_hr_v1` $\to$ `p_hr_v2`) | Batter's Team ML (`p_m6` $\to$ `p_m7b_v2`) | `+0.228` | `43,740` |
| `SGP5_BatterTB2_Over85` | Batter 2+ TB (`p_tb2_v1` $\to$ `p_tb2_v2`) | Over 8.5 Runs (`p_over85`, 2024 GLM) | `+0.245` | `43,740` |
| `SGP6_BatterTB2_OppSP_O55K` | Batter 2+ TB (`p_tb2_v1` $\to$ `p_tb2_v2`) | Opp SP O5.5 K (`p_m4_o55` $\to$ `p_ge_6`) | `-0.118` | `43,731` |

## 3. Model Ablation Ladder

1. **`M0_v1_Indep`:** v1 marginals, naive independence ($\rho = 0$).
2. **`M1_v1_Copula`:** v1 marginals, frozen 2024 MLE Gaussian Copula ($\hat{\rho}_{2024}$) — `EXP-018` baseline.
3. **`M2_v23_Indep`:** v2/v3 upgraded marginals, naive independence ($\rho = 0$).
4. **`M3_v23_Copula`:** v2/v3 upgraded marginals, frozen 2024 MLE Gaussian Copula ($\hat{\rho}_{2024}$) — **Proposed Production v3.1**.

## 4. Loss Functions & Acceptance Criteria

- **Primary Metrics:**
  - Exact 4-Cell Joint Negative Log-Likelihood:
    $$
    \text{NLL}_{4} = -\frac{1}{N}\sum_{i=1}^N \sum_{a,b \in \{0,1\}} \mathbb{I}(Y_{1i}=a, Y_{2i}=b)\log P_{ab,i}
    $$
    where $P_{11} = C_\rho(p_1, p_2)$, $P_{10} = p_1 - P_{11}$, $P_{01} = p_2 - P_{11}$, $P_{00} = 1 - p_1 - p_2 + P_{11}$ (clipped to $[10^{-7}, 1-10^{-7}]$).
  - Binary Parlay Log-Loss on $Y_{12} = Y_1 Y_2$ and Brier Score.
  - Calibration Bias in percentage points: $100 \times (\overline{P}_{11} - \overline{Y}_{12})$.
- **Acceptance Criteria:**
  1. `M3_v23_Copula` improves Joint 4-Cell NLL over `M1_v1_Copula` on $\ge 5/6$ SGPs (and strictly improves pooled NLL across all 138k instances).
  2. `M3_v23_Copula` reduces `|CalBias|` on strikeout-linked SGPs (`SGP2`, `SGP3`) by $\ge 40\%$.
  3. Zero temporal leakage: $\hat{\rho}_{2024}$ and `fit_o85` are strictly frozen from `2024`.
  4. `R/price_daily_slate.R` upgraded to **v3.1 (`v3.1_EXP026_EXP030_EXP032`)** printing all 3 Tier-5 markets (Game ML v2, Pitcher K-Ladders v3, Batter HR/TB Props v2 + Copula SGPs) with `--smoke` and `--date 2025-07-04` passing cleanly.

## 5. Artifacts & Outputs

- **Gold Table:** `data/processed/sgp_copula_v2_ablation_2025.parquet` (ZSTD)
- **Dark Cyber 4-Asset Figures:**
  - `models/sgp33_01_marginal_upgrade_waterfall.{png,rds,parquet,html}`
  - `models/sgp33_02_calibration_bias_comparison.{png,rds,parquet,html}`
- **Production CLI:** `R/price_daily_slate.R` (v3.1)
- **Study & Lab (`33/33` Parity):**
  - `site/analyses/33_unified_slate_v31_sgp_copula_v2.qmd`
  - `workbooks/lab33_unified_slate_v31_sgp_copula_v2.R`
  - `site/workbooks/lab33_unified_slate_v31_sgp_copula_v2.qmd`
