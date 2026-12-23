# Spec 95: Live In-Game `KXMLBTOTAL` & `KXMLBF5TOTAL` Remaining-Runs Survival, Overreaction & Microstructure Audit (`EXP-095`)

## 1. Purpose & Architectural Scope
`EXP-093` (`ADR-093`) proved that pre-game `KXMLBTOTAL` (`-1.73%` ROI) and `KXMLBF5TOTAL` (`-0.63%` ROI) are semi-strong efficient (`w_pre = 0`), while `EXP-094` (`ADR-094`) proved that live batter props (`KXMLBHIT`, `KXMLBHR`) are directionally positive (`+4.07%` / `+1.29%`) but severely liquidity-constrained (`~400` fills/half-season) due to ghost resting asks.

By contrast, live **in-game `KXMLBTOTAL`** (`14,250,815` candles, `1¢` median spread, `87.2%` `<= 5¢` spread) and **`KXMLBF5TOTAL`** (`5,947,057` candles, `4¢` median spread) are by far the deepest, tightest live total markets in our `2026` Bronze lake. `EXP-095` tests whether end-of-half-inning remaining-runs survival modeling and `[Simon 2024, 7f7ca4540c1f819a]` scoring-event overreaction capture executable `20s`-delay alpha under our production `mlbr v0.5.0` adapter and `ADR-090`/`ADR-094` execution rules.

## 2. Data Universe & Causal State Construction
- **Games:** Regular-season completed `2026` MLB games matched 1-to-1 to `Sim-v4 V4_Full` (`exp079_sim_v4_games_2026.parquet`) and Kalshi events via `mlbr_kalshi_load_pregame_markets()` (`n_mlb == n_ev` doubleheader exclusion, `<= 60 min` start-time matching, zero settlement mismatches on primary lines).
- **Split:** Strictly chronological `H1` (`official_date < 2026-07-01`) for training & 5-fold date-clustered OOF gating; locked `H2` (`official_date >= 2026-07-01`) for all out-of-sample evaluation.
- **Checkpoints (`live_pitch_timestamps/season=2026`):**
  - End of every completed half-inning (`is_last_pitch_of_pa == TRUE`, `outs_after == 3`), timestamped at `t_chk = coalesce(pa_end_ts, pitch_end_ts)`.
  - **`KXMLBTOTAL`:** `half_idx` in `1..16` (End of Top 1 through End of Bottom 8; `rem_half_reg = 18 - half_idx`).
  - **`KXMLBF5TOTAL`:** `half_idx` in `1..9` (End of Top 1 through End of Top 5; `rem_half_f5 = 10 - half_idx`).
- **Strictly Causal Live Features at `t = 0` (`t_chk <= ts_c <= t_chk + 180`):**
  - `runs_scored = home_score + away_score`
  - `score_diff = home_score - away_score`, `abs_diff = abs(score_diff)`, `home_leads = as.integer(score_diff > 0)`, `is_tied = as.integer(score_diff == 0)`
  - `runs_last_half`: exact runs scored during the half-inning that just ended, computed from max half-inning score prior to filtering `outs_after == 3` (tests `[Simon 2024]` overreaction vs. quote-lag under-reaction)
  - `sp_hooked_sum`: count (`0, 1, 2`) of starting pitchers already replaced prior to or during the completed half-inning
  - `pre_rate`: strictly causal 50/50 blend of pre-game `Sim-v4` expected total and pre-game `T-1m` Kalshi implied total (`pred_total / 18` per half-inning for `KXMLBTOTAL`; `pred_f5 / 10` per half-inning for `KXMLBF5TOTAL`)
  - `rem_runs_needed = floor(line) + 1 - runs_scored`; restricted strictly to unresolved contracts (`rem_runs_needed >= 1`).

## 3. Models (Strictly Causal `H1` Fit + 5-Fold Date-Clustered OOF)
1. **`NB_State_Survival`:** Negative Binomial GLM (`MASS::glm.nb`) predicting `rem_runs` from `offset(log(rem_half)) + log(pre_rate) + half_idx + abs_diff + home_leads + is_tied + runs_last_half + sp_hooked_sum`. Remaining-runs survival probability for strike $L$ is $P(\text{RemRuns} \ge k \mid \hat{\mu}, \hat{\theta}) = 1 - F_{\text{NB}}(k - 1; \hat{\mu}, \hat{\theta})$, calibrated via 5-fold date-clustered OOF Platt scaling on `H1`.
2. **`NB_Market_Blend`:** Logistic regression `y_out ~ logit(mid0) + logit(p_nb) + runs_last_half + sp_hooked_sum + I(half_idx >= 11)` fit on `H1` (5-fold date-clustered OOF on `H1`, full `H1` on `H2`) to test incremental alpha over live `mid0`.
3. **`Kalshi_Live_Mid` (Benchmark):** `mid0 = (yes_bid0 + yes_ask0) / 2` from the first valid two-sided candle closing at or after `t_chk` (`t_chk <= ts_c <= t_chk + 180`), guaranteeing the same information set as the post-half-inning game state (`ADR-090`/`ADR-094`).

## 4. Execution Contract & Guardrails
- **Quotes & Delay (`ADR-090`):**
  - `t = 0`: first valid two-sided candle (`0 < y_bid <= y_ask < 1`) with `t_chk <= ts_c <= t_chk + 180` (`ts_q0`).
  - `t + 20s`: first valid two-sided candle with `ts_q0 + 20 <= ts_c <= t_chk + 300` (`ts_q20`).
- **Executable Trigger (`ADR-094`):** Never trigger on `mid0`. Compute executable net edges strictly at `t = 0` using `mlbr::mlbr_venue_fee("kalshi", ..., fee_mult = 0.5)`:
  - `edge_yes0 = p_hat - (yes_ask0 + fee(yes_ask0))`
  - `edge_no0  = (1 - p_hat) - (no_ask0 + fee(no_ask0))` where `no_ask0 = 1 - yes_bid0`.
- **Liquidity Filter:** Primary liquid filter `spread0 <= 0.05` (`5¢`) for `KXMLBTOTAL` and `spread0 <= 0.08` (`8¢`) for `KXMLBF5TOTAL`, edge threshold `>= 0.02` (`2¢`, plus `>= 0.03` sensitivity).
- **IOC Fill & Settlement (`ADR-023`, `ADR-086`):** Filled iff `ask_20s <= ask_0 + slip` (`slip = 0.01` primary, `0.02` sensitivity), settled at `ask_20s` via `mlbr::mlbr_venue_settle("kalshi", ask_20s, y_side, fee_mult = 0.5)` (plus `fee_mult = 1.0` sensitivity).
- **Deduplication:** At each checkpoint, select at most 1 strike (highest executable edge at `t = 0`), then deduplicate to **first entry per `(game_pk, series)`** so correlated strikes/innings within a game are never double-counted.
- **Public-Export Redaction (`ADR-021`):** All Gold Parquets and figure data Parquets pass through `mlbr::mlbr_strip_public_market_cols()`.

## 5. Evaluation Gates & Deliverables
- **Gate 1:** Paired game-clustered bootstrap (`N_BOOT = 4,000`) of Log-Loss, Brier, ECE; Mid Bias vs. Executable Bid/Ask Bias by `runs_last_half` and game phase.
- **Gate 2:** `20s`-delay `1¢`/`2¢` IOC ROI (`YES_Only`, `NO_Only`, `Both`), game-clustered 95% CIs, and cost-weighted game-clustered Shafer martingales $E_T^{\text{clus}}$.
- **Gate 3:** `$10,000` H2 `S2` portfolio (`P1_KProp_Only` vs. `P2_Combined_Naive` vs. `P3_Combined_S2_Gated`) with strict `h1_oof_roi_ci_lo > 0` gate, `Q_max = 25`, `5%` game cap, and cross-market PnL correlation against `KXMLBKS`.
- **Deliverables:** `models/95_live_totals_f5_microstructure.R`, `models/exp095_summary.json`, 3 Dark Cyber 4-asset figures (`models/fig_95_{overreaction_bias,live_totals_roi,s2_totals_equity}.*`), `data/processed/exp095_*.parquet`, Study 91, Lab 91 (`91/91` parity), `ADR-095`, and `EXP-095` registry entry.
