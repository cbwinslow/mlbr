# SPEC-51: Live Inning-Level & Team-Total Markets Microstructure & Transfer Audit (KXMLBINNINGTOTAL, KXMLBINNINGWIN, KXMLBTEAMTOTAL)

- **Experiment ID:** `EXP-051`
- **Tier:** `5` (Production Market Microstructure & Live Pricing)
- **Status:** Pre-registered
- **Governing ADRs:** `ADR-021` (Bronze market privacy: aggregate-only Gold Parquets & figures, zero raw Kalshi prices or `KXMLB*` contract tickers in `data/gold/` or `site/`), `ADR-043` (live pitch-timestamp alignment), `ADR-045` (order-level fee & slippage discipline), `ADR-048` (strictly causal `d < t` feature governance).

## 1. Research Question
Following the validated live `KXMLBKS` taker alpha (`EXP-046`–`EXP-050`), which untapped 2026 Kalshi live run-scoring markets (`KXMLBINNINGTOTAL`, `KXMLBINNINGWIN`, `KXMLBTEAMTOTAL`) sit in the taker-viable Goldilocks liquidity band (`median spread <= 6c`, `>= 50%` tight quotes `<= 6c`), and does our live end-of-inning count-survival architecture transfer to `KXMLBTEAMTOTAL` on a locked H2 out-of-sample split?

## 2. Pre-Registered Hypotheses & Acceptance Criteria
- **AC1 (Microstructure Liquidity Band Gate):** Compare `KXMLBINNINGTOTAL`, `KXMLBINNINGWIN`, `KXMLBTEAMTOTAL`, and `KXMLBKS` (reference benchmark) across all valid two-sided 2026 candlesticks (`0 < yes_bid <= yes_ask < 1`, settled `result IN ('yes','no')`). A series passes the taker-eligible liquidity gate iff `median_spread <= 6.0c`, `share_spread_le_6c >= 0.50`, and `median_market_volume >= 500`.
- **AC2 (Pre-Game vs. Live In-Game Calibration & Spread Decay):** Align `KXMLBTEAMTOTAL` candlesticks to MLB `live_pitch_timestamps/season=2026` game start (`first_pitch_ts`) and completed half-inning checkpoints (`I = 1..6`), quantifying median spread, YES-side vs. NO-side bias (`mean(mid - y)`), Brier score, and LogLoss by game phase (`Pre-Game` vs. `Innings 1–6`).
- **AC3 (Live `KXMLBTEAMTOTAL` OOS Transfer Test — Strict H1 Dev `<= 2026-06-30` → H2 Locked Test `>= 2026-07-01`):**
  - Fit a strictly causal Negative Binomial remaining-runs model (`runs_rem ~ inning + is_home + runs_so_far + sp_pitches + sp_bf + team_rpg_prior + opp_ra_prior + opp_bp_3d + opp_sp_hooked`, where `team_rpg_prior` and `opp_ra_prior` are strictly causal `d < t` EB-shrunk season-to-date averages) on H1 Dev only.
  - Evaluate on H2 Locked Test (`2026-07-01..2026-10-28`) at completed end-of-inning checkpoints (`I = 1..6`) against the live Kalshi midpoint (`mid`) and executable taker quotes (`spread <= 6c`, `edge >= 5c`, `+1c` adverse slippage, exact `mlbr::kalshi_taker_fee()`, deduplicated 1 best-edge strike per `(game_pk, team_side, inning)`).
  - **PASS** iff H2 model beats live Kalshi midpoint on LogLoss (`Delta LogLoss < 0`) AND achieves game-cluster bootstrap (2,000 reps) 95% CI lower bound `> 0%` on `+1c` slippage taker ROI. Otherwise **FAIL (Semi-Strong Live Efficiency)** and document the exact failure mode in `ADR-049`.

## 3. Data & Privacy Invariants
- Bronze inputs (local-only): `data/raw/markets_history/kalshi/kalshi_{market,candle}/series={KXMLBINNINGTOTAL,KXMLBINNINGWIN,KXMLBTEAMTOTAL,KXMLBKS}/*.parquet`, `data/raw/mlbmeta/live_pitch_timestamps/season=2026`, `data/raw/mlbmeta/schedule-2026.parquet`.
- Gold outputs (aggregate-only, `ADR-021` compliant):
  - `data/gold/kalshi_2026_live_inning_team_microstructure.parquet`
  - `data/gold/kalshi_2026_live_teamtotal_inning_profile.parquet`
  - `data/gold/kalshi_2026_live_teamtotal_transfer_audit.parquet`
- Figures (Dark Cyber 4-asset preservation in `site/figures/`):
  - `fig51_live_run_markets_microstructure.{png,rds,parquet,html}`
  - `fig51_live_teamtotal_transfer_audit.{png,rds,parquet,html}`