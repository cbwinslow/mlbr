# SPEC-47: Live In-Game `KXMLBKS` Innings 1–5 Hook-Hazard Survival, Cross-Fitted Stacking, Bullpen Workload & Taker Slippage Stress Audit (2026 Real Tape)

- **Experiment ID:** `EXP-047`
- **Status:** `REJECTED` (AC1=TRUE, AC2=TRUE, AC3=FALSE on 0.25x Kelly drawdown; signal `PRE-REGISTERED` (locked before Innings 4–5 and slippage stress evaluation) +1c slippage alpha confirmed — see ADR-045)
- **Date:** `2026-12-04`
- **Predecessor:** `EXP-046` (`SPEC-46`, `ADR-044` — Innings 1–3 Hook-Hazard Survival & Taker Filters)
- **Primary Data (Local Research Only per `ADR-021`):**
  - `data/raw/mlbmeta/live_pitch_timestamps/season=2026/` (`2,451` games, `720,834` pitches, exact UTC pitch/PA clocks + biomechanics)
  - `data/raw/mlbmeta/schedule-2026.parquet` (team IDs for strict PIT `d < t` 3-day / 7-day bullpen workload)
  - `data/raw/markets_history/kalshi/kalshi_candle/` + `kalshi_market/` (`KXMLBKS` 2026 real tape, strictly post-event `ts_entry` in `[ts_chk + 60s, ts_chk + 180s]`)
- **Governance & Privacy (`ADR-021`):** Never publish raw Kalshi prices or `KXMLB*` tickers; Gold Parquets and figures contain aggregate metrics, sweeps, and anonymized bankroll curves only.

---

## 1. Objective & Audit Closures

`EXP-046` (`ADR-044`) uncovered the first statistically significant positive real-tape Kalshi alpha in the `mlbr` platform: `T5_TightSpread_6c` (`|edge| >= 6c`, `spread <= 6c`) achieved `+3.98% [+0.89%, +7.07%]` Locked Test Net ROI across `8,465` active quotes (`+5.33% [+1.63%, +8.64%]` when deduplicated to 1 best-edge strike per checkpoint).

`EXP-047` executes four structural upgrades and closes all remaining `surgeon-reviewer` audit items from `EXP-046`:
1. **Innings `1:5` Expansion:** Extend end-of-inning checkpoints from `I = 1:3` (where average hook hazard is only `2.06%`) to **`I = 1:5`**, where manager pull hazards jump sharply (`15%–45%`) and survival modeling delivers maximum economic value.
2. **Strict PIT `d < t` Bullpen Workload (`mlbr::bullpen_workload_features()`):** Compute rolling 3-day and 7-day team reliever pitch counts (`bp_pitches_3d`, `bp_pitches_7d`, `bp_appearances_3d`) strictly from prior calendar dates (`d < t`, excluding starting pitchers) as a direct causal covariate for manager hook hazard (`p_hook_next`) and remaining batters faced (`rem_bf`).
3. **Cross-Fitted Stage 1 Stacking (`cross_fit = TRUE`):** Upgrade `mlbr::fit_live_hook_survival()` to compute Stage 1a (`p_hook_next`) and Stage 1b (`e_rem_bf`) training features via date-blocked K-fold out-of-fold predictions before fitting Stage 2 (`k_rem`), eliminating nested in-sample stacking bias (`EXP-046` `surgeon-reviewer` Finding #3).
4. **Strict OOF Dev Scoring + Capacity & Slippage Stress Audit:**
   - Score Development split (`< 2026-07-01`) strictly via **5-fold date-blocked OOF CV** (`EXP-046` `surgeon-reviewer` Finding #1).
   - Score Locked Test (`>= 2026-07-01`) strictly out-of-sample using the full-Dev cross-fitted model.
   - Stress-test **deduplicated 1 best-edge strike per `(game_pk, sp_mlbam, inning)`** vs. all active strikes across:
     - Adverse taker slippage: **`+0c`**, **`+1c`**, and **`+2c`** on top of exact Kalshi 7% taker fees (`ceiling(0.5 * 0.07 * P * (1-P) * 100) / 100`),
     - Liquidity confirmation: All active quotes vs. `vol_20m > 0` vs. `vol_entry > 0`,
     - Side decomposition (`NO` vs. `YES`) and Inning buckets (`I = 1:3` vs. `I = 4:5` vs. `I = 1:5`),
     - `0.25x` and `0.50x` Fractional Kelly bankroll growth and max-drawdown simulation.

---

## 2. Pre-Registered Acceptance Criteria (Locked Before Execution)

All confidence intervals use **1,500-rep date-clustered block bootstrap** over unique `game_date`.

- **AC1 (Innings 1–5 Survival & OOS Calibration Skill):**
  On Locked Test (`>= 2026-07-01`, Innings `1:5`), `Live_Hook_Survival_v2` (cross-fitted + bullpen workload) achieves:
  1. Hook-Hazard Brier Skill Score **`BSS > 0.05`** against the inning-level base rate, AND
  2. Statistically significant LogLoss improvement over `Live_Base` (95% CI upper bound `< 0` bps).
- **AC2 (Deduplicated 1-Strike Alpha Under `+0c` & `+1c` Slippage + Volume Confirmation):**
  On Locked Test (`>= 2026-07-01`), deduplicated to **1 best-edge strike per `(game_pk, sp_mlbam, inning)`**, primary taker strategy `T5_TightSpread_6c` (`|edge| >= 6c`, `spread <= 6c`):
  1. Achieves statistically significant positive Net ROI at **`+0c` slippage** (95% CI lower bound `> 0%`), AND
  2. Maintains **positive point-estimate Net ROI (`> 0%`)** under **`+1c` adverse taker slippage** AND on **volume-confirmed quotes (`vol_20m > 0`)**.
- **AC3 (OOF Dev ↔ Locked Test Consistency & Bankroll Risk):**
  1. Strict 5-fold date-blocked OOF Dev Net ROI for deduplicated `T5_TightSpread_6c` (`+0c` slippage) is positive (`> 0%`), AND
  2. `0.25x` Fractional Kelly bankroll simulation on Locked Test (`+0c` slippage, deduped 1 strike/checkpoint) achieves positive cumulative return with max drawdown `< 25%`.

---

## 3. Deliverables & Promotion Gate

- **Package Upgrade:** `pkg/mlbr/R/live_survival_features.R` (`bullpen_workload_features()`, `fit_live_hook_survival(..., cross_fit = TRUE)`) + unit tests + `R CMD check` `0/0/0`.
- **Model Script:** `models/47_kalshi_live_taker_capacity_slippage_and_inn1to5_2026.R` (`--smoke` and `--full`).
- **Gold Parquets (Aggregate-Only):**
  - `data/gold/kalshi_2026_live_inn1to5_slippage_audit.parquet`
  - `data/gold/kalshi_2026_live_inn1to5_model_skill.parquet`
  - `data/gold/kalshi_2026_live_inn1to5_kelly_curve.parquet`
- **4-Asset Figures (Dark Cyber):**
  - `fig47_01_inn1to5_hook_hazard_and_skill.{png,rds,parquet,html}`
  - `fig47_02_deduped_taker_slippage_and_kelly.{png,rds,parquet,html}`
- **Documentation & Parity:** `site/analyses/47_*.qmd`, `workbooks/lab47_*.R`, `site/workbooks/lab47_*.qmd`, `site/_quarto.yml`, `docs/adr/ADR-045-*.md`.
- **Promotion Gate:** Passing `AC1 + AC2 + AC3` promotes the live end-of-inning taker strategy to `EXP-048` live paper-trading runner construction (`R/live_kprop_paper_trader.R`).
