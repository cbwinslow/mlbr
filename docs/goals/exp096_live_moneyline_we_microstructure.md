# Goal Prompt — EXP-096: Live In-Game `KXMLBGAME` (Moneyline) Win-Expectancy, Leverage & Starter-Hook Microstructure Audit

## Objective
Conduct a full-population `2026` live in-game microstructure and execution audit of Kalshi's flagship baseball moneyline market — **`KXMLBGAME`** (`9.09M` candles, `99.1%` two-sided, `1¢` median spread, `71.3%` `<= 2¢` spread) — to close out our Tier-5 market-efficiency map across all major MLB contracts. Test whether a strictly causal `H1`-fitted Win-Expectancy model (`WE_State_Model`) or live market-prior blend (`WE_Market_Blend`) beats same-information-set `Kalshi_Live_Mid` quotes after scoring swings, high-leverage late innings, or starter hooks under `ADR-090`/`ADR-094`/`ADR-095` execution rules (`20s` delay, `1¢`/`2¢` IOC, strict `t = 0` executable ask + `0.5×` fee triggers and Kelly sizing, canonical `lambda_bet = 0.02` Shafer martingales, 5-fold OOF `H1` `ci_lo > 0` gate).

## Grounding & Literature (KB Citations)
- `[Yang 2021, 7deee7bafc6f6899]` (*A Two-Stage Bayesian Model for Predicting Winners in Major League Baseball*): Bayesian pre-game & in-game win-probability calibration.
- `[Simon 2024, 7f7ca4540c1f819a]` (*Inefficient Forecasts at the Sportsbook: An Analysis of Real-Time Betting Line Movement*): Tests real-time moneyline overreaction vs. quote-lag under-reaction after scoring events.
- `[Hegarty 2024, 28d165a26112fee7]` & `[Woodland 1994, fdb4c9bc2e25a5bc]`: Formal baseball betting market efficiency & favorite-longshot bias tests.
- `EXP-091` (`ADR-091`): Pre-game `KXMLBGAME` is semi-strong efficient (`-8.96%` ROI, `w_pre = 0`), with venue-signed coupling to live `KXMLBKS` (`r = -0.0694`).
- `EXP-095` (`ADR-095`): Live `KXMLBTOTAL` & `KXMLBF5TOTAL` are semi-strong efficient (`0/24` sleeves pass OOF H1 gate, `w_live_totals = 0`), refuting `[Simon 2024]` overreaction in favor of short-lived quote-lag under-reaction.

## Success Criteria (Hard Gates)
1. **Gate 1 (Calibration & Scoring-Swing / Leverage Diagnostics on Locked `2026 H2`):**
   - Full-population `2026` half-inning checkpoints (`half_idx 1..16`) with `0` settlement mismatches.
   - Paired game-clustered bootstrap (`N_BOOT = 4,000`) of Log-Loss, Brier, and ECE for `WE_State_Model` and `WE_Market_Blend` vs. `Kalshi_Live_Mid`.
   - `t = 0` vs. `t + 20s` Mid Bias and Executable Home/Away Net Edge stratified by `scoring_swing` (`Away_2+`, `Away_1`, `0_Runs`, `Home_1`, `Home_2+`) and leverage regime (`Low_Lev`, `Mid_Lev_Early`, `High_Lev_Late`).
2. **Gate 2 (Realistic `20s`-Delay `1¢`/`2¢` IOC Taker Execution):**
   - Strict `t = 0` signal freeze using executable `ask0 + mlbr::mlbr_venue_fee("kalshi", ask0, fee_mult = 0.5)`.
   - Deduplicated to first entry per `game_pk`, evaluating `Both`, `Home_YES`, `Away_NO` across `1¢`/`2¢` IOC, `0.5×`/`1.0×` fee, and `2¢`/`3¢` edge thresholds with canonical `lambda_bet = 0.02` cost-weighted game-clustered Shafer $E_T^{\text{clus}}$.
3. **Gate 3 (`$10,000` H2 `S2` Portfolio Integration with `KXMLBKS`):**
   - Strict `t = 0` Kelly sizing (`edge_t0`, `cost_t0`, `Q_max = 25`, `5%` game cap) and 5-fold date-clustered OOF `H1` gate (`h1_oof_roi_ci_lo > 0`).
   - Compare `P1_KProp_Only` vs. `P2_Combined_Naive` vs. `P3_Combined_S2_Gated` + empirical cross-market PnL correlation with `KXMLBKS`.
4. **Independent Adversarial Audit & Publication:**
   - Pass read-only `research` subagent adversarial audit (`0` unresolved `BLOCKING`/`MAJOR` findings).
   - Publish 3 Dark Cyber 4-asset figures, `ADR-021`-clean Gold Parquets, Study 92, Lab 92 (`92/92` parity), `ADR-096`, and `EXP-096` registry entry.
