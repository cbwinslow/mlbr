# Spec 86: Live In-Game `KXMLBKS` CVAP Abstention & `0–1 K` Sticky-Quote Execution Engine (`EXP-086`)

- **Experiment ID:** `EXP-086-LIVE-KXMLBKS-CVAP-EXECUTION`
- **Tier:** Tier 5 (Live Prediction Market Execution & Risk Control)
- **Status:** In Progress (Q-CRISP Wave 3, Objective 9)
- **Hard Guardrails:**
  - **`ADR-075` (2026 H2 Freeze):** Zero hyperparameter tuning, threshold search, or model fitting on `game_date >= 2026-07-01`. Both `M4` (`fit_live_hook_survival`) and 5-fold date-clustered `mlbr_cvap_fit()` are fitted **strictly chronologically on `2026 H1` (`game_date < 2026-07-01`)** using out-of-fold H1 predictions. Locked `2026 H2` is evaluated once as a read-only audit.
  - **`ADR-021` (Market Privacy):** Zero raw Kalshi tickers, prices, timestamps, or orderbook rows exported to `data/processed/exp086_*.parquet` or `site/`. Only aggregated policy-level metrics, calibration bins, and anonymized daily equity/E-value curves are written.
- **KB Citations:**
  - `[Unknown n.d., 5ffe733ca2447a2e]` (`confseq` / Shafer 2021): Anytime-valid betting martingales ($E_T > 1/\alpha \iff p_{\text{anytime}} < \alpha$).
  - `[Angelopoulos & Bates 2023, c69aa191d8363c25]` / Vovk & Petej (2014): Cross-Venn-Abers (`CVAP`) distribution-free probability intervals `[p0, p1]`.
  - `[Briola 2025, f41f741c04196d8a]` & `[Cardozo 2026, c7c51e2e0f05d925]`: Limit-order book microstructure & prediction-market favorite-longshot bias.

---

## 1. Hypothesis & Pre-Registered Promotion Gate

- **H1 (CVAP Calibration on High-Volume Live Props):** Unlike small-sample pre-game moneylines (`EXP-084`, `n_cal ~ 1,200`), live in-game `KXMLBKS` checkpoints provide `n_cal > 15,000` H1 contract-checkpoints, enabling 5-fold date-clustered `mlbr_cvap_fit()` (`mlbr v0.4.6`) to calibrate `M4` live strikeout probabilities and expose cross-fold epistemic uncertainty (`fold_sd`).
- **H2 (CVAP Abstention + `0–1 K` Sticky-Quote Microstructure Filter):** Combining `mlbr_cvap_predict()` abstention (`bound = "mean"` or `"envelope"`, `margin = 0.02`) with `EXP-081`'s `0–1 K` hook-zone (`pitches_so_far >= 65`) sticky-quote filter improves locked `2026 H2` `NO_Only` Maker/Taker ROI, reduces max drawdown vs `P0_M4_PointEdge` (`T5_NO_Only`), and achieves statistically significant anytime-valid Shafer martingale evidence ($E_T > 20$, $p_{\text{anytime}} < 0.05$).
- **Pre-Registered Promotion Gate:**
  - On locked `2026 H2` (`game_date >= 2026-07-01`), at least one CVAP/combined policy (`P2`, `P3`, or `P4`) achieves:
    1. Date-clustered 4,000-rep bootstrap 95% CI on Maker ROI strictly `> 0%` (`ci_lo_pct > 0`),
    2. Anytime-valid Shafer $E_T > 20$ (`anytime_p < 0.05`), AND
    3. Strictly lower paper-trader max drawdown (`T5_NO_Only`, `1c` slippage) than `P0_M4_PointEdge`.

---

## 2. Strictly Causal H1 Calibration & 5 Pre-Registered H2 Policies

1. **Out-of-Fold H1 `M4` Scoring (Zero Overfit):** Partition `2026 H1` dates into 5 contiguous chronological blocks; for each block $b$, fit `mlbr::fit_live_hook_survival()` on `H1 \ block_b` and predict `p_model_oof` on `block_b`. Join with H1 `KXMLBKS` first quotes (`k_need > 0L`) and fit `mlbr_cvap_fit(scores = p_model_oof, labels = y_out, fold_id = date_fold, engine_version = "kprop-live-m4")`.
2. **Locked H2 Execution Policies (`NO_Only`, `spread <= 0.06`):**
   - `P0_M4_PointEdge`: Baseline `M4` `T5_NO_Only` (`p_model < mid - 0.05` / `replay_paper_strategy`)
   - `P1_HookZone_01K`: `P0` filtered to `k_in_inning <= 1` and `pitches_so_far >= 65` (`EXP-081`)
   - `P2_CVAP_Mean`: `P0` gated by `mlbr_cvap_predict(..., bound = "mean", margin = 0.02)$action == "NO"`
   - `P3_CVAP_Envelope`: `P0` gated by `mlbr_cvap_predict(..., bound = "envelope", margin = 0.02)$action == "NO"`
   - `P4_CVAP_HookZone`: `P2_CVAP_Mean` combined with `k_in_inning <= 1` and `pitches_so_far >= 65`

---

## 3. Verification & Artifact Contract

- **Gold Parquets (ZSTD, `ADR-021` aggregated only):**
  - `data/processed/exp086_kxmlbks_cvap_policies.parquet`
  - `data/processed/exp086_kxmlbks_cvap_calibration.parquet`
  - `data/processed/exp086_kxmlbks_cvap_equity_evalue.parquet`
- **Visualizations (Dark Cyber, 4 assets each):**
  1. `models/fig_86_cvap_policy_roi_drawdown.{png,rds,parquet,html}`
  2. `models/fig_86_cvap_reliability_width.{png,rds,parquet,html}`
  3. `models/fig_86_shafer_evalue_equity_trajectories.{png,rds,parquet,html}`
- **1:1 Parity:** `site/analyses/83_live_kxmlbks_cvap_execution.qmd` + `workbooks/lab83_live_kxmlbks_cvap_execution.R` + `site/workbooks/lab83_live_kxmlbks_cvap_execution.qmd`.
