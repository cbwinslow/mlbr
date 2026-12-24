# Spec 96: Live In-Game `KXMLBGAME` (Moneyline) Win-Expectancy, Leverage & Starter-Hook Microstructure Audit (`EXP-096`)

## 1. Purpose & Architectural Scope
With pre-game `KXMLBGAME` (`ADR-091`), pre-game Totals/F5 (`ADR-093`), live Batter Props (`ADR-094`), and live Totals/F5 (`ADR-095`) all formally audited, live in-game **`KXMLBGAME` (Moneyline)** (`9,087,651` candles, `99.1%` two-sided, `1¢` median spread, `71.3%` `<= 2¢` spread) is the final major Kalshi MLB market left to test. `EXP-096` evaluates whether end-of-half-inning Win-Expectancy state modeling, scoring-swing reversion/momentum, or starter-hook transitions yield executable `20s`-delay alpha under `mlbr v0.5.0` and `ADR-090`/`ADR-094`/`ADR-095` guardrails.

## 2. Data Universe & Causal State Construction
- **Games:** Completed `2026` regular-season MLB games matched 1-to-1 to `Sim-v4 V4_Full` (`exp079_sim_v4_games_2026.parquet`) and Kalshi `KXMLBGAME` Home contracts (`side == "home"`, `outcome == y_home_win`, `0` settlement mismatches) via `mlbr_kalshi_load_pregame_markets()`.
- **Split:** Strictly chronological `H1` (`official_date < 2026-07-01`) for 5-fold date-clustered OOF training/gating; locked `H2` (`official_date >= 2026-07-01`) for evaluation.
- **Checkpoints (`live_pitch_timestamps/season=2026`):** Completed half-innings (`outs_after == 3`, `half_idx 1..16`, End of Top 1 through End of Bottom 8), timestamped at `t_chk = coalesce(pa_end_ts, pitch_end_ts)`.
- **Strictly Causal Live Features at `t = 0` (`t_chk <= ts_c <= t_chk + 180`):**
  - `score_diff = home_score - away_score`, `rem_half = 18 - half_idx`, `diff_scaled = score_diff / sqrt(pmax(rem_half, 1))`, `is_bottom = as.integer(half_idx %% 2 == 0)`
  - `pre_logit_p`: strictly causal `0.5 * logit(p_home_cal) + 0.5 * logit(close_mid_home)` (pre-game `Sim-v4` + `T-1m` Kalshi close)
  - `lead_change_delta`: exact signed runs scored in the just-completed half-inning (`+runs` if Bottom half, `-runs` if Top half), computed from per-half max score prior to filtering `outs_after == 3`
  - `sp_hook_diff = away_sp_hooked - home_sp_hooked` (`+1` Away SP hooked only, `-1` Home SP hooked only, `0` equal)
  - `is_high_lev = as.integer(half_idx >= 11L & abs(score_diff) <= 2L)` (Innings 6–8 within 2 runs).

## 3. Models (Strictly Causal 5-Fold Date-Clustered OOF on `H1` + Full `H1` → Locked `H2`)
1. **`WE_State_Model`:** Logistic regression `y_out ~ diff_scaled + score_diff + pre_logit_p + frac_done + diff_scaled:frac_done + is_bottom + sp_hook_diff + lead_change_delta` (`frac_done = half_idx / 16`).
2. **`WE_Market_Blend`:** Logistic regression `y_out ~ logit(mid0) + logit(p_we) + lead_change_delta + sp_hook_diff + is_high_lev` testing incremental alpha over live `mid0`.
3. **`Kalshi_Live_Mid` (Benchmark):** Same-information-set `mid0 = (bid0 + ask0) / 2` from the first valid two-sided candle closing at `t_chk <= ts_c <= t_chk + 180` (`ts_q0`).

## 4. Execution Contract & Guardrails (`ADR-021`, `ADR-023`, `ADR-085`, `ADR-090`, `ADR-094`, `ADR-095`)
- **Quotes & Delay:** `q0` (`t_chk <= ts_c <= t_chk + 180`), `q20` (`ts_q0 + 20 <= ts_c <= t_chk + 300`).
- **Liquid Filter & Executable Trigger:** `spread0 <= 0.05` (`5¢`) and `mid0 in [0.05, 0.95]` in both Gate 1 scoring and Gate 2 execution; model probabilities undergo 5-point Gauss-Hermite epistemic shrinkage (`se = 0.020` for live ML, `se = 0.025` for `KXMLBKS` per `ADR-087`); executable net edges strictly at `t = 0` via `mlbr::mlbr_venue_fee("kalshi", ..., fee_mult = 0.5)`: `edge_yes0 = p_hat - (ask0 + fee_yes0)` and `edge_no0 = (1 - p_hat) - (no_ask0 + fee_no0)`.
- **IOC Fill, Deduplication & Sizing:** First entry per `game_pk`; filled iff `ask_t20 <= ask_t0 + slip` (`slip = 0.01` primary, `0.02` sensitivity), settled via `mlbr::mlbr_venue_settle("kalshi", ...)`; canonical `lambda_bet = 0.02` cost-weighted game-clustered Shafer $E_T^{\text{clus}}$; strict `t = 0` intraday ordering (`ts_sig = ts_q0`) and Kelly sizing (`edge_t0`, `cost_t0`, `Q_max = 25`, `5%` game cap) in Gate 3 `S2` portfolio.
- **Public-Export Redaction:** All Gold Parquets pass through `mlbr::mlbr_strip_public_market_cols()`.

## 5. Deliverables
`models/96_live_moneyline_we_microstructure.R`, `models/exp096_summary.json`, 3 Dark Cyber 4-asset figures (`models/fig_96_{swing_bias,live_ml_roi,s2_ml_equity}.*`), `data/processed/exp096_*.parquet`, Study 92, Lab 92 (`92/92` parity), `ADR-096`, and `EXP-096` registry entry.
