# SPEC-50: EXP-050 — Live KXMLBKS ABS + Causal Stuff/Command Upgrade & Full-H2 Paper-Trader Replay

- **Experiment ID:** `EXP-050`
- **Tier:** `5` (Live Prediction-Market Operationalization & Signal Ablation)
- **Status:** Pre-Registered (2026-12-05)
- **Builds On:** `EXP-047` (`ADR-045`), `EXP-049` (`ADR-047`), `R/live_kprop_paper_trader.R`
- **Target ADR:** `ADR-048`

## 1. Scientific & Engineering Motivation
`EXP-047` (`ADR-045`) established that live end-of-inning `KXMLBKS` pitcher strikeout props sit in a liquid "Goldilocks Zone" (~6c median spread) where a cross-fitted two-stage hook-survival + Negative-Binomial remaining-K model (`mlbr::fit_live_hook_survival()`) delivers positive Locked Test taker alpha (`+4.17% [+0.30%, +7.84%]` ROI at `+1c` adverse slippage). Meanwhile, `EXP-049` (`ADR-047`) confirmed the 2026 ABS challenge regime (`p = 1.56e-6`) and shipped `mlbr::abs_zone_boundary_features()` for strictly causal (`d < t`) umpire and catcher CSOE (`ump_csoe_eb`, `catcher_csoe_eb`).

Two critical questions remain before live production deployment:
1. **Leakage Audit & Feature Upgrade:** Inspection of `data/raw/mlbmeta/stuff_plus.parquet` and `command_plus.parquet` revealed they contain **only full-season 2026 aggregates** (`season == 2026`), making them strictly inadmissible for 2026 point-in-time prediction. Instead, we test whether strictly causal (`d < t`) **ABS boundary CSOE** (`ump_csoe_eb`, `catcher_csoe_eb`) and strictly causal **Statcast pitch-quality proxies** (expanding `d < t` pitcher `prior_whiff_rate`, `prior_zone_rate` seeded from 2025 Statcast + live in-game Empirical-Bayes `whiff_post`, `zone_post`) improve Stage-2 remaining-K Brier/LogLoss and Locked Test taker ROI over the `EXP-047` baseline.
2. **Full-H2 Production Paper-Trader Audit:** `R/live_kprop_paper_trader.R` was smoke-tested on 5 days (`2026-07-01..2026-07-05`). We now run the **entire Locked Test H2 season (`2026-07-01` to `2026-10-29`)** through exact order-level `mlbr::kalshi_taker_fee(..., contracts = n_c, round_up = TRUE)`, chronological intraday `max-daily-risk = 0.25`, `0.02x` Fractional Kelly, and `0.50%` per-checkpoint cap across `T5`, `T5_NO_only`, `T6`, and `T6_NO_only` at `+0c`, `+1c`, and `+2c` adverse slippage.

## 2. Temporal Split & Strict Causality
- **Training Window (H1):** `2026-03-26` to `2026-06-30` (strictly starter-only `sp_keys_df`, `I = 1:5`).
- **Locked Test Window (H2):** `2026-07-01` to `2026-10-29` (zero refitting on H2).
- **Strict PIT Invariants:**
  - `stuff_plus.parquet` and `command_plus.parquet` are **explicitly excluded** due to full-season 2026 lookahead.
  - `ump_csoe_eb` and `catcher_csoe_eb` use `mlbr::abs_zone_boundary_features()` strict `d < t` as-of carry-forward.
  - `prior_whiff_rate` and `prior_zone_rate` use 2025 full-season Statcast as prior + 2026 `d < t` cumulative counts (never including date `t`).
  - `in_game_whiff` and `in_game_zone` are computed strictly from pitches thrown in innings `<= I` prior to checkpoint timestamp `ts_chk`.
  - Paper-trader replay enforces chronological `ts_chk` ordering, intraday `max-daily-risk = 0.25` without `y_out` lookahead, and strictly EOD settlement.

## 3. Model Ablation Ladder
1. `M0_Base_EXP047`: Exact `mlbr::fit_live_hook_survival(..., cross_fit = TRUE)` baseline.
2. `M1_Plus_ABS`: `M0` + `ump_csoe_eb` + `catcher_csoe_eb` in Stage-2 `k_rem` NegBin model.
3. `M2_Plus_CausalStuffCmd`: `M0` + `whiff_post` + `zone_post` (Empirical-Bayes posterior combining causal `d < t` prior + in-game `<= I` pitches) in Stage-2 `k_rem`.
4. `M3_Full_ABS_StuffCmd`: `M0` + `ump_csoe_eb` + `catcher_csoe_eb` + `whiff_post` + `zone_post`.

## 4. Pre-Registered Acceptance Criteria
- **AC1 (Feature Upgrade Gate):** Any upgraded model (`M1`, `M2`, or `M3`) is promoted over `M0_Base_EXP047` **only if** on the Locked Test (`2026-07-01..2026-10-29`) it improves **both** probability skill (`Delta LogLoss < -0.0005` or `Delta Brier < -0.0002`) **and** `T5` `+1c` taker ROI (`Delta ROI > +0.25 pp`). Otherwise, retain parsimonious `M0_Base_EXP047` as production default.
- **AC2 (Full-H2 Paper-Trader Robustness):** Under production `R/live_kprop_paper_trader.R` execution rules (`0.02x` Kelly, `0.50%` cap, `0.25` daily risk cap, exact order-level fees, `+1.0c` slippage) over the full H2 Locked Test (`2026-07-01..2026-10-29`), at least one pre-registered tier (`T5`, `T5_NO_only`, `T6`, `T6_NO_only`) achieves:
  - Positive net ROI with 2,000-rep game-cluster bootstrap 95% CI lower bound `> 0%`, AND
  - Maximum drawdown `< 25%`, AND
  - Ending bankroll `> $12,000` (from `$10,000` initial).
- **AC3 (Privacy & Governance — ADR-021):** Zero raw Kalshi prices or `KXMLB*` contract tickers written to `data/gold/` or `site/`. Publish aggregate metrics, ablation tables, anonymized daily bankroll curves, and 2 Dark Cyber 4-asset figures only.

## 5. Deliverables
- `models/50_kalshi_2026_live_kprop_abs_stuff_upgrade_and_full_h2_replay.R`
- `data/gold/kalshi_2026_live_kprop_ablation_audit.parquet`
- `data/gold/kalshi_2026_live_kprop_full_h2_replay_summary.parquet`
- `data/gold/kalshi_2026_live_kprop_full_h2_daily_equity.parquet`
- `site/assets/fig50_live_kprop_ablation.{png,rds,parquet,html}`
- `site/assets/fig50_full_h2_paper_trader_equity.{png,rds,parquet,html}`
- `site/analyses/50_kalshi_2026_live_kprop_abs_stuff_upgrade_and_full_h2_replay.qmd`
- `workbooks/lab50_live_kprop_abs_stuff_and_full_h2_replay.R` + `site/workbooks/lab50_live_kprop_abs_stuff_and_full_h2_replay.qmd`
- `docs/decisions/ADR-048-live-kprop-abs-stuff-ablation-and-full-h2-replay.md`