# Spec 87: Unified 5-Tier Slate Pricer & Correlated Multi-Market Portfolio Backtest (`EXP-087`)

- **Experiment ID:** `EXP-087-UNIFIED-5TIER-PORTFOLIO`
- **Tier:** Tier 1 → Tier 5 End-to-End Platform Unification
- **Status:** In Progress (Q-CRISP Wave 3 Finale, Objective 10)
- **Unified Stack (`mlbr v0.4.9`):** `Sim-v4 (c99-v4.0)` + `ADR-069` Temperature + `mlbr_cvap_fit/predict()` (weighted PAVA, `v0.4.7`) + `mlbr_correlated_kelly()` (`v0.4.4`) + Epistemic Quadrature Shrinkage + `mlbr_clustered_evalue_test()` (`v0.4.8`).
- **Hard Guardrails:**
  - **Strict Chronological Split:** All correlation matrices ($\hat{C}_{H1}$), distributional dispersion parameters, and 5-fold date-clustered `CVAP` calibrators are fitted **strictly on `2026 H1` (`game_date < 2026-07-01`, `n = 1,281` games)**. Locked **`2026 H2` (`game_date >= 2026-07-01`, `n = 1,148` games)** is evaluated once out-of-sample.
  - **Transparent Benchmark Disclosure (`ADR-009` & `ADR-021`):** Because real archived orderbooks exist only for `ML` (`KXMLBGAME`) and live `K-Props` (`KXMLBKS`), the 5-market joint portfolio (`ML`, `Totals O8.5`, `F5 O4.5`, `Home SP K >= 5`, `Home SP Outs >= 16`) uses a **clearly labeled synthetic `-105` (`2.38%` vig) market benchmark** to isolate portfolio sizing, correlation deflation, and CVAP risk control—paired with an explicit real-price `KXMLBGAME` ML audit row (`ADR-021` aggregated).
- **KB Citations:**
  - `[Beuoy 2026, 6aa6b28e0f2e8e13]`: Kelly betting as Bayesian model evaluation across correlated outcomes.
  - `[Fask 2023, 654eea8e8b10182d]`: Sports betting portfolio construction & downside-constrained Kelly.
  - Xing et al. (2025, `W4408875977`): Correlation-adjusted fractional Kelly (`mlbr_correlated_kelly()`).

---

## 1. Hypotheses & Pre-Registered Promotion Gate

- **H1 (Within-Game Correlation Structure):** Outcomes across `Home ML`, `Total O8.5`, `F5 O4.5`, `Home SP K >= 5`, and `Home SP Outs >= 16` exhibit strong non-zero empirical correlations (e.g., `Total O8.5 ↔ F5 O4.5 > +0.60`, `Home SP Outs ↔ Home SP K > +0.35`, `Home SP Outs ↔ Total O8.5 < -0.20`), causing independent Kelly (`S0`) to severely over-allocate same-game risk.
- **H2 (Correlated + Epistemic + CVAP Drawdown Reduction):** Stacking `mlbr_correlated_kelly()` (`S1`), epistemic quadrature shrinkage (`S2`), and `mlbr_cvap_predict()` tail-risk abstention (`S3`) cuts locked `2026 H2` max drawdown by **`>= 20%`** vs `S0_Indep_Kelly` without degrading risk-adjusted Sharpe/Calmar ratio.
- **Pre-Registered Promotion Gate:**
  - `S3_Corr_Epistemic_CVAP` achieves **`>= 20%` relative max-drawdown reduction** vs `S0_Indep_Kelly` AND **Calmar ratio (`Return / |MaxDD|`) >= `S0_Indep_Kelly`** on locked `2026 H2` (`n = 1,148` games, `4,000`-rep date-clustered bootstrap).

---

## 2. Verification & Artifact Contract

- **Gold Parquets (ZSTD, `ADR-021` safe):**
  - `data/processed/exp087_5tier_corr_matrix_h1.parquet`
  - `data/processed/exp087_5tier_portfolio_summary_h2.parquet`
  - `data/processed/exp087_5tier_daily_equity_h2.parquet`
- **Visualizations (Dark Cyber, 4 assets each):**
  1. `models/fig_87_5tier_correlation_heatmap.{png,rds,parquet,html}`
  2. `models/fig_87_portfolio_equity_drawdown.{png,rds,parquet,html}`
  3. `models/fig_87_risk_return_calmar_shafer.{png,rds,parquet,html}`
- **1:1 Parity:** `site/analyses/85_unified_5tier_portfolio.qmd` + `workbooks/lab85_unified_5tier_portfolio.R` + `site/workbooks/lab85_unified_5tier_portfolio.qmd`.
