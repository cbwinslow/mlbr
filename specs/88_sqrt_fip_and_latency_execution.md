# Spec 88: Variance-Stabilized `Sqrt`/`Log` Tier-2 Projections & Live `KXMLBKS` Latency/Slippage Frontier (`EXP-088`)

- **Experiment ID:** `EXP-088-VST-PROJECTIONS-LATENCY-FRONTIER`
- **Tier:** Tier 2 (Player Projections) + Tier 5 (Live Execution Operations)
- **Status:** In Progress (Q-CRISP Wave 3, Objective 11)
- **Package Promotion:** `pkg/mlbr v0.4.9` (`mlbr_vst_fit()` / `mlbr_vst_predict()`)
- **Hard Guardrails:**
  - **Part A (Tier 2):** Strictly chronological expanding-window OOS (`2017–2025` FanGraphs + locked `2026` Statcast-FIP), evaluated on original-scale RMSE/MAE with exact Jensen bias verification (`abs(mean_bias) < 0.01` FIP) and `4,000`-rep player-clustered bootstrap.
  - **Part B (Tier 5):** Strictly `ADR-075` (`H1`-only `M4`, read-only `2026 H2` audit) and `ADR-021` (zero raw tickers/prices exported), using `mlbr v0.4.8`'s `mlbr_clustered_evalue_test()`.
- **KB Citations:**
  - `[Unknown n.d., 898573870744b071]` & Duan (1983): Anscombe square-root variance stabilization & nonparametric smearing estimator.
  - `[Briola 2025, f41f741c04196d8a]`: Limit-order book latency & adverse-selection decay.

---

## 1. Hypotheses & Pre-Registered Promotion Gate

- **H1 (Tier-2 Variance Stabilization):** Fitting zero-bounded, right-skewed pitcher projections (`FIP`, `ERA`, `WHIP`, `HR/9`) on the variance-stabilized square-root scale (`sqrt(y)` with exact variance correction $\hat{y} = \hat{\mu}^2 + \hat{\sigma}_e^2$, plus `sqrt` on zero-bounded inputs `prev_metric`, `BF`, `Age - 18`) reduces pooled `2017–2025` OOS RMSE vs raw linear regression with **player-clustered 95% CI `< 0 bps`** and **`|mean_bias| < 0.01` FIP**, while maintaining improvement on locked `2026` Statcast-FIP.
- **H2 (Tier-5 Live `KXMLBKS` Latency × Slippage Frontier):** Mapping the full 25-cell `0s / 15s / 30s / 60s / 120s` × `0¢ / 1¢ / 2¢ / 3¢ / 5¢` execution surface on locked `2026 H2` `M4` `T5_NO_Only` (fee-included, start-clustered Shafer $E_T^{\text{clus}}$) identifies the exact break-even slippage threshold (`~2–3¢`) and codifies a hard `<= 2¢` IOC execution guardrail for `2027` live trading.
- **Pre-Registered Promotion Gate:**
  - Pooled `2017–2025` Pitcher `FIP` `Sqrt_VarCorr` $\Delta\text{RMSE} < 0\text{ bps}$ with **4,000-rep player-clustered 95% CI upper bound $< 0\text{ bps}$** AND **`abs(mean_bias) < 0.01` FIP**.

---

## 2. Verification & Artifact Contract

- **Gold Parquets (ZSTD, `ADR-021` safe):**
  - `data/processed/exp088_vst_tier2_benchmark.parquet`
  - `data/processed/exp088_vst_fip_by_season.parquet`
  - `data/processed/exp088_kxmlbks_latency_slippage_frontier.parquet`
- **Visualizations (Dark Cyber, 4 assets each):**
  1. `models/fig_88_vst_tier2_rmse_delta.{png,rds,parquet,html}`
  2. `models/fig_88_vst_fip_season_bias.{png,rds,parquet,html}`
  3. `models/fig_88_kxmlbks_latency_slippage_heatmap.{png,rds,parquet,html}`
- **1:1 Parity:** `site/analyses/84_sqrt_fip_and_latency_execution.qmd` + `workbooks/lab84_sqrt_fip_and_latency_execution.R` + `site/workbooks/lab84_sqrt_fip_and_latency_execution.qmd`.
