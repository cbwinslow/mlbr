# SPEC-40: `v4` K-Prop Stack (Rolling `2024–2025` Refit + Live Pitch-Count Leash, Post-IL Rest & 30d CSW%) vs. Real 2026 Kalshi `KXMLBKS` Prices (`EXP-040`)

- **Experiment ID:** `EXP-040-KPROP-V4-LIVE-LEASH-ROLLING-REFIT-2026`
- **Tier:** Level 5 (Real-Price Prediction Market Valuation & Execution)
- **Status:** `PRE-REGISTERED` (written before fitting or evaluating any `v4` model on 2026 Kalshi prices)
- **Predecessors:** `SPEC-25` (`ADR-023`), `SPEC-29` (`ADR-027`), `SPEC-30` (`ADR-028`), `SPEC-38` (`ADR-036`)
- **Data Privacy Invariant (`ADR-021`):** Bronze market history is `local_research` only. Never publish raw or row-level Kalshi prices; publish aggregate metrics, sweeps, and figures only.

---

## 1. Problem Statement & Motivation

`EXP-038` (`ADR-036`) proved that our `2024`-frozen `v3` K-Prop stack (`K2_v3_Hetero_OnlineDrift`) beat `v1` by `-16.97 bps [-27.99, -6.16]` on `15,226` real 2026 Kalshi `KXMLBKS` Test contracts, yet still trailed real Kalshi midpoint `q` (`0.483`) by `~250 bps` (`0.508`) and landed at `+1.11% [-5.10%, +6.66%]` Maker @ Mid (`0.5c` markout).

Two concrete structural limitations remained in `v3`:
1. **Stale 2-Year Freeze:** The Negative Binomial mean equation was still fit strictly on `2024` (`n = 4,855` starts), ignoring the entire `2025` season (`4,859` starts).
2. **Missing Live Pitch-Count Leash & Post-IL Signals:** Live market makers heavily discount starters returning from the Injured List (`days_rest >= 15`), openers/bullpen-day starters with low recent pitch counts (`prev_pitches_ema`), and pitchers on short rest (`days_rest <= 4`), while reacting quickly to 30-day stuff/CSW% surges (`roll_csw_30d`).

`EXP-040` tests whether rolling the NegBin refit to **`2024–2025`** (`n = 9,714` starts, zero 2026 training labels) and adding strictly causal ($d < t$) **Live Pitch-Count Leash, Post-IL Rest, and 30-day CSW%** closes the gap against real 2026 Kalshi `KXMLBKS` prices.

---

## 2. Model Ladder (Strictly Causal, Zero 2026 Training Labels)

All models share the exact `SPEC-25` / `SPEC-38` `2026` `KXMLBKS` matched-starter gate (`Dev`: `Mar 25 – Jun 30`, `Test`: `Jul 1+`, `>12h` postponements removed):

1. **`K0_v1_EXP025`:** Frozen `2024` `M6_DynWorkload_H180_BFInf`, global $\theta_{2024} = 89.252$.
2. **`K2_v3_EXP038`:** Frozen `2024` `M6` + heteroscedastic dispersion + causal 2026 online K-drift ($N_0 = 500$, $d < t$).
3. **`K3_v4_Refit2425_Base`:** Same `M6` covariates refit on **`2024–2025`** (`n = 9,714` starts) + heteroscedastic dispersion + causal 2026 online K-drift (isolates the rolling-refit effect).
4. **`K4_v4_LiveLeash_Rest_Refit2425`:** `K3` + strictly causal ($d < t$) pitch-count/rest/stuff features computed identically from `v_statcast_features` across `2024`, `2025`, and `2026`:
   - `log(prev_pitches_ema)`: EWMA of starter's prior-start pitch count (half-life `3` starts, EB prior `88` pitches $\times 2$ starts).
   - `is_post_il`: $\mathbb{I}(\text{days\_rest} \ge 15)$ (returning from IL / long layoff; `0` on season debut so Opening Day is not misflagged as IL).
   - `is_short_rest`: $\mathbb{I}(\text{days\_rest} \le 4)$ (short rest / quick turnaround).
   - `roll_csw_30d`: 30-day rolling CSW% ($d < t$, EB shrunk toward `0.290` with `150` pitches).
   - Combined with heteroscedastic dispersion (`is_opener` + `is_post_il` penalty `-0.959` from `ADR-027`) + causal 2026 online K-drift ($N_0 = 500$, $d < t$).

---

## 3. Pre-Registered Acceptance Criteria (`AC1 AND AC2 AND AC3`)

- **`AC1` (v4 Beats v3 `EXP-038` on Locked 2026 Test Window, `Jul 1+`):**
  `K4_v4_LiveLeash_Rest_Refit2425` strictly improves raw `KXMLBKS` Test Log-Loss over `K2_v3_EXP038` with 95% game-date block-bootstrap CI upper bound `< 0`.
- **`AC2` (Incremental Information Over Real Kalshi Midpoint `q` on Test Window):**
  `Model (B): logit(y) ~ logit(q) + logit(p_K4)` beats `Model (A): logit(y) ~ logit(q)` on Test Log-Loss (`delta_BA_bps < 0` with 95% date-bootstrap CI upper bound `< 0`, fit strictly on Dev).
- **`AC3` (Maker @ Mid `0.5c` `P2_Best_Single_Rung` ROI > 0% on Test Window):**
  Under `P2_Best_Single_Rung` `Maker @ Mid` (`0.5c` markout, `edge > 4c`), net ROI on 2026 Test has 95% date-bootstrap lower bound `> 0%`.

---

## 4. Planned Artifacts (Aggregate Only — Zero Row-Level Prices)

- **Script:** `models/40_kprop_v4_live_leash_rolling_refit_2026.R` (`--smoke` / `--full`)
- **Gold Parquets (Aggregate Only):**
  - `data/processed/kprop_v4_kalshi_2026_info_audit.parquet`
  - `data/processed/kprop_v4_kalshi_2026_execution_surface.parquet`
- **4-Asset Dark Cyber Figures (`models/` + `site/assets/`):**
  - `kp40_01_v1_v3_v4_vs_kalshi_2026` (`.png`, `.rds`, `.parquet`, `.html`)
  - `kp40_02_v4_execution_and_leash_lift_2026` (`.png`, `.rds`, `.parquet`, `.html`)
- **Study & Lab (1:1 Parity):**
  - `site/analyses/40_kprop_v4_live_leash_rolling_refit_2026.qmd`
  - `workbooks/lab40_kprop_v4_live_leash_rolling_refit_2026_workbook.R`
  - `site/workbooks/lab40_kprop_v4_live_leash_rolling_refit_2026_workbook.qmd`
- **Decision Record:** `ADR-038` in `DECISIONS.md` + `experiments/registry.json`.

---

## 5. Execution Record (2026-12-03, Post-Run)

- **Status:** `AC1 = TRUE` (major statistical upgrade), `AC2 = FALSE`, `AC3 = FALSE` -> `REJECTED` for closing-line live capital.
- **`2024–2025` Training (`n = 9,714` starts):** `K4` slashed NegBin AIC by **`-534.9`** (`43,117.6 -> 42,582.7`); coefs: `log(prev_pitches_ema) = +0.4417`, `is_post_il = -0.1771`, `is_short_rest = -0.3012`, `roll_csw_30d = +0.3210`.
- **Locked `2026` Test Window (`Jul 1+`, `n = 15,226` contracts):**
  - `K0_v1` (`0.509`, bias `-2.69 pp`) -> `K2_v3` (`0.508`, `-1.39 pp`) -> `K3_v4_Base` (`0.506`, `-1.30 pp`, `-17.6 bps` vs `v3`) -> **`K4_v4_LiveLeash`** (**`0.501`**, **`-0.645 pp`**, **`-62.91 bps [-106.07, -19.49]`** vs `v3`, **`AC1 = TRUE`**).
  - `AC2 = FALSE` (`dLL(B - A) = +11.76 bps [+4.02, +19.87]` vs Kalshi `q = 0.483`).
  - `AC3 = FALSE` (`Maker @ Mid 0.5c P2 Single-Rung`: `-1.33% [-6.57%, +4.07%]`, `1,404` trades).
