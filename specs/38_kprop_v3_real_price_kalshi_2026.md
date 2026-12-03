# SPEC-38: Frozen v3 K-Prop Stack (Heteroscedastic Dispersion + Causal Online K-Drift + Maker-First Execution) vs. Real 2026 Kalshi `KXMLBKS` Prices (`EXP-038`)

- **Experiment ID:** `EXP-038-KPROP-V3-REAL-PRICE-KALSHI-2026`
- **Tier:** Level 5 (Real-Price Prediction Market Valuation & Execution)
- **Status:** `PRE-REGISTERED` (written before scoring any v3 model on 2026 Kalshi prices)
- **Predecessors:** `SPEC-25` (`ADR-023`), `SPEC-27` (`ADR-025`), `SPEC-29` (`ADR-027`), `SPEC-30` (`ADR-028`)
- **Data Privacy Invariant (`ADR-021`):** Bronze market history is `local_research` only. Never publish raw or row-level Kalshi prices; publish aggregate metrics, sweeps, and figures only.

---

## 1. Problem Statement & Motivation

`EXP-025` (`ADR-023`) evaluated the **v1 K-Prop model** (`M6_DynWorkload_H180_BFInf`, global $\theta_{2024} = 89.252$, no online K-drift, Taker @ Ask) against real 2026 Kalshi `KXMLBKS` pre-game quotes (`t0 - 30 min`, `>12h` postponements excluded). On the `Jul 1+` Test Window (`n = 15,326` contracts, `107` dates), v1 trailed the Kalshi midpoint by `+258 bps` (`0.50876` vs `0.48296`), added zero incremental information (`dLL = +0.00034`), and lost `-0.95%` flat Taker ROI.

Since `EXP-025`, the K-Prop stack received three `2024`-frozen, `2025`-validated upgrades:
1. **Heteroscedastic NegBin Dispersion (`EXP-029`, `ADR-027`):** Starter-conditioned $\log\theta_i = 4.709 + 2.775(\log\mu_i - \bar{\ell}_{2024}) - 1.565\,\mathbb{I}_{\text{Opener}}$ via `mlbr::kalshi_k_ladder_probs()`.
2. **Strictly Causal Online K/Start Drift (`EXP-030`, `ADR-028`):** Daily empirical-Bayes log-rate update $\hat{\delta}_t = \log((\sum_{d_j < t} y_j + N_0 \bar{\mu}_{2024}) / (\sum_{d_j < t} \hat{\mu}_j + N_0 \bar{\mu}_{2024}))$ with pre-specified $N_0 = 500$ starts (zero same-day leakage; $\hat{\delta}_{t_0} \equiv 0$).
3. **Maker-First & Single-Rung Execution (`EXP-027` + `EXP-030`):** `Maker @ Mid` (with exact `mlbr::kalshi_maker_fee()` and adverse-selection markout sensitivity `0.0c`–`2.0c`) + `P2_Best_Single_Rung` per starter to eliminate nested ladder correlation risk.

`EXP-038` tests whether these frozen v3 upgrades close the gap against **real 2026 Kalshi `KXMLBKS` prices** without refitting a single parameter on 2026 outcomes.

---

## 2. Pre-Registered Hypotheses & Acceptance Criteria

All evaluations use the exact `SPEC-25` `KXMLBKS` gate (`data/processed/market_benchmark_gate_2026.parquet` + `>12h` postponement filter), split strictly into Development (`2026-03-25` to `2026-06-30`) and Test (`2026-07-01+`). Calibration regressions (`Model A` / `Model B`) are fit strictly on Development and evaluated out-of-sample on Test.

- **`AC1` (Raw Model Improvement Over `EXP-025` v1 on Test Window):**
  `K2_v3_Hetero_OnlineDrift` strictly improves raw `KXMLBKS` Test Log-Loss over `K0_v1_EXP025` (`0.50876`) with a game-date block-bootstrap 95% CI upper bound `< 0`.
- **`AC2` (Incremental Information Over Real Kalshi Midpoint `q` on Test Window):**
  `Model (B): logit(y) ~ logit(q) + logit(p_K2)` beats `Model (A): logit(y) ~ logit(q)` on Test Log-Loss (`delta_ll_B_minus_A < 0` with 95% date-bootstrap CI upper bound `< 0`).
- **`AC3` (Real-Price Maker @ Mid Execution Viability on Test Window):**
  Under `P2_Best_Single_Rung` `Maker @ Mid` (`0.5c` markout, pre-specified `edge > 4c`), net ROI on the Test Window has a 95% date-bootstrap lower bound `> 0%`.

Deployment to live 2027 `KXMLBKS` trading requires `AC1 AND AC2 AND AC3`; otherwise `EXP-038` records the exact honest diagnostic gap between v3 and real Kalshi market efficiency.

---

## 3. Planned Artifacts (Aggregate Only — Zero Row-Level Prices)

- **Script:** `models/38_kprop_v3_real_price_kalshi_2026.R` (`--smoke` / `--full`)
- **Gold Parquets (Aggregate Only):**
  - `data/processed/kprop_v3_kalshi_2026_info_audit.parquet`
  - `data/processed/kprop_v3_kalshi_2026_execution_surface.parquet`
- **4-Asset Dark Cyber Figures (`models/` + `site/assets/`):**
  - `kp38_01_v1_vs_v3_vs_kalshi_2026` (`.png`, `.rds`, `.parquet`, `.html`)
  - `kp38_02_maker_taker_markout_surface_2026` (`.png`, `.rds`, `.parquet`, `.html`)
- **Study & Lab (1:1 Parity):**
  - `site/analyses/38_kprop_v3_real_price_kalshi_2026.qmd`
  - `workbooks/lab38_kprop_v3_real_price_kalshi_2026_workbook.R`
  - `site/workbooks/lab38_kprop_v3_real_price_kalshi_2026_workbook.qmd`
- **Decision Record:** `ADR-036` in `DECISIONS.md` + `experiments/registry.json`.

---

## 4. Execution Record (2026-12-03, Post-Run)

- **Status:** `REJECTED` for live capital deployment (`AC1 = TRUE`, `AC2 = FALSE`, `AC3 = FALSE`).
- **Locked 2026 Test Window (`Jul 1+`, `n = 15,226` matched contracts across `104–105` dates):**
  - `K0_v1_EXP025`: raw LL `0.509`, bias `-2.69 pp`, `dLL(B - A) = +3.89 bps [-0.80, +8.53]`.
  - `K1_v3_HeteroDisp`: raw LL `0.509` (`-0.80 bps` vs `K0`), bias `-2.69 pp`.
  - `K2_v3_Hetero_OnlineDrift`: raw LL `0.508` (**`-16.97 bps [-27.99, -6.16]`** vs `K0`, **`AC1 = TRUE`**), bias `-1.39 pp`, `dLL(B - A) = +3.97 bps [-0.49, +8.37]` (`AC2 = FALSE` vs Kalshi `q` LL `0.483`).
- **Real-Price Execution Surface (`Jul 1+` Test Window):**
  - `Maker @ Mid (P2 Single-Rung, 0.5c, edge > 4c)`: **`+1.11% [-5.10%, +6.66%]`** (`1,578` trades, `AC3 = FALSE`; break-even near `0.9c`).
  - `Maker @ Mid (All Rungs, 0.5c, edge > 4c)`: **`-4.14% [-8.26%, -0.09%]`** (`6,909` trades — confirms `P2_Best_Single_Rung` saves `+5.25 pp` ROI on real orderbooks).
