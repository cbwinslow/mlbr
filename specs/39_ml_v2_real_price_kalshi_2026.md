# SPEC-39: Dynamic ML v2 (Causal In-Season Team Run Differential & Rolling 2024–2025 Refit) vs. Real 2026 Kalshi `KXMLBGAME` Prices (`EXP-039`)

- **Experiment ID:** `EXP-039-ML-V2-REAL-PRICE-KALSHI-2026`
- **Tier:** Level 5 (Real-Price Prediction Market Valuation & Execution)
- **Status:** `PRE-REGISTERED` (written before scoring any v2 ML model on 2026 Kalshi `KXMLBGAME` prices)
- **Predecessors:** `SPEC-25` (`ADR-023`), `SPEC-26` (`ADR-024`), `SPEC-38` (`ADR-036`)
- **Data Privacy Invariant (`ADR-021`):** Bronze market history is `local_research` only. Never publish raw or row-level Kalshi prices; publish aggregate metrics, sweeps, and figures only.

---

## 1. Problem Statement & Motivation

`EXP-025` (`ADR-023`) evaluated the static v1 Moneyline model (`p_m6_ml`, fit on `2024`) against real 2026 Kalshi `KXMLBGAME` quotes (`t0 - 30 min`, `>12h` postponements excluded). On the `Jul 1+` Test Window (`n = 2,342` `yes/no` contracts, `105` dates), `p_m6_ml` trailed Kalshi midpoint `q` by `+91 bps` (`0.68087` vs `0.67174`), added zero incremental information (`dLL = +0.00058`), and lost `-3.63%` flat Taker ROI.

`EXP-026` (`ADR-024`) upgraded Game ML to **v2** by adding strictly causal in-season Team Run Differential (`rd_diff_inf`, $d < t$, EB $N_0 = 20$ games), which fixed second-half drift on locked `2025` OOS. `EXP-039` completes the v2/v3 real-price Kalshi benchmark (pairing with `EXP-038` on `KXMLBKS`) by auditing both the `2024`-frozen v2 model (`G1_v2_DynRD_Frozen2024`) and a rolling `2024–2025` refit (`G2_v2_DynRD_Refit2425`) against real 2026 Kalshi `KXMLBGAME` prices.

---

## 2. Pre-Registered Hypotheses & Acceptance Criteria

All evaluations use the exact `SPEC-25` `KXMLBGAME` gate (`data/processed/market_benchmark_gate_2026.parquet` + `>12h` postponement filter), split strictly into Development (`2026-03-25` to `2026-06-30`) and Test (`2026-07-01+`). Calibration regressions (`Model A` / `Model B`) are fit strictly on Development and evaluated out-of-sample on Test.

- **`AC1` (v2 Raw LL Beats `EXP-025` v1 on Locked 2026 Test Window):**
  `G2_v2_DynRD_Refit2425` (or `G1_v2_DynRD_Frozen2024`) strictly beats `G0_v1_EXP025` (`p_m6_ml`) on 2026 Test Log-Loss with 95% game-date block-bootstrap CI upper bound `< 0`.
- **`AC2` (Incremental Information Over Real Kalshi Midpoint `q` on Test Window):**
  `Model (B): logit(y) ~ logit(q) + logit(p_G2)` beats `Model (A): logit(y) ~ logit(q)` on Test Log-Loss (`delta_ll_B_minus_A < 0` with 95% date-bootstrap CI upper bound `< 0`).
- **`AC3` (Maker @ Mid Execution Viability on Test Window):**
  Under `Maker @ Mid` (`0.5c` markout, `edge > 4c`, 1 side per game), net ROI on the 2026 Test Window has a 95% date-bootstrap lower bound `> 0%`.

Live 2027 `KXMLBGAME` capital deployment requires `AC1 AND AC2 AND AC3`.

---

## 3. Planned Artifacts (Aggregate Only — Zero Row-Level Prices)

- **Script:** `models/39_ml_v2_real_price_kalshi_2026.R` (`--smoke` / `--full`)
- **Gold Parquets (Aggregate Only):**
  - `data/processed/ml_v2_kalshi_2026_info_audit.parquet`
  - `data/processed/ml_v2_kalshi_2026_execution_surface.parquet`
- **4-Asset Dark Cyber Figures (`models/` + `site/assets/`):**
  - `ml39_01_v1_vs_v2_vs_kalshi_2026` (`.png`, `.rds`, `.parquet`, `.html`)
  - `ml39_02_maker_taker_markout_surface_2026` (`.png`, `.rds`, `.parquet`, `.html`)
- **Study & Lab (1:1 Parity):**
  - `site/analyses/39_ml_v2_real_price_kalshi_2026.qmd`
  - `workbooks/lab39_ml_v2_real_price_kalshi_2026_workbook.R`
  - `site/workbooks/lab39_ml_v2_real_price_kalshi_2026_workbook.qmd`
- **Decision Record:** `ADR-037` in `DECISIONS.md` + `experiments/registry.json`.

---

## 4. Execution Record (2026-12-03, Post-Run)

- **Status:** `REJECTED` for live capital deployment (`AC1 = FALSE`, `AC2 = FALSE`, `AC3 = FALSE`).
- **Locked 2026 Test Window (`Jul 1+`, `n = 2,342` `yes/no` contracts, `90–91` active dates):**
  - `G0_v1_EXP025`: raw LL `0.681`, `dLL(B - A) = +5.81 bps [-8.17, +18.50]`.
  - `G1_v2_DynRD_Frozen2024`: raw LL `0.678` (`-31.70 bps` vs `G0`), `dLL(B - A) = +1.42 bps [-3.38, +6.14]`.
  - `G2_v2_DynRD_Refit2425`: raw LL `0.677` (`-41.29 bps [-82.90, +1.64]` vs `G0`), `dLL(B - A) = +2.53 bps [-7.52, +11.48]` vs Kalshi `q` (`0.672`).
- **Execution Surface (`Jul 1+`, 1 Side/Game, `edge > 4c`):**
  - `Maker @ Mid (0.5c)`: `G2` `-1.68% [-12.87%, +9.11%]` (`346` trades) vs `G0` `-4.35% [-15.60%, +6.12%]` (`498` trades).
