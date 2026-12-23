# Goal Prompt — EXP-095: Live In-Game `KXMLBTOTAL` & `KXMLBF5TOTAL` Remaining-Runs Survival, Overreaction & Microstructure Audit

## Objective
Conduct a full-population `2026` live in-game microstructure and execution audit of Kalshi's highest-liquidity baseball totals markets — **`KXMLBTOTAL`** (`14.25M` candles, `1¢` median spread, `87.2%` `<= 5¢` spread) and **`KXMLBF5TOTAL`** (`5.95M` candles, `4¢` median spread) — to test whether a strictly causal end-of-half-inning Negative Binomial remaining-runs survival model and a live market-prior overreaction/reversion model beat live in-game quotes under our `ADR-090`/`ADR-094` execution contract (`20s` delay, `1¢`/`2¢` IOC, executable `t = 0` ask + `0.5×` fee triggers, `mlbr v0.5.0` adapter, 5-fold date-clustered OOF `H1` `ci_lo > 0` gate).

## Grounding & Literature (KB Citations)
- `[Simon 2024, 7f7ca4540c1f819a]` (*Inefficient Forecasts at the Sportsbook: An Analysis of Real-Time Betting Line Movement*): Real-time sports betting lines exhibit statistically significant overreaction and negative autocorrelation following scoring events.
- `[Hegarty 2024, 28d165a26112fee7]` (*Comparing two methods for testing the efficiency of sports betting markets*): Formal regression vs. betting-strategy efficiency tests under realistic vigorish/fees.
- `[Woodland 1994, fdb4c9bc2e25a5bc]` (*Market Efficiency and the Favorite-Longshot Bias: The Baseball Betting Market*): Baseline MLB betting market efficiency and favorite-longshot asymmetry.
- `[Robbins 2023, cbb78fec754e0584]` (*Weak Form Efficiency in Sports Betting Markets*): Weak-form efficiency testing in modern US sports markets.
- `EXP-093` (`ADR-093`): Pre-game `KXMLBTOTAL` (`-1.73%`) and `KXMLBF5TOTAL` (`-0.63%`) are semi-strong efficient (`w_pre = 0`), with positive physical coupling to live `KXMLBKS` (`r = +0.129` / `+0.134`).
- `EXP-094` (`ADR-094`): Live batter props (`KXMLBHIT`/`KXMLBHR`) are directionally positive (`+4.07%`/`+1.29%`) but liquidity-constrained (`~400` fills/half-season) due to ghost resting asks.

## Success Criteria (Hard Gates)
1. **Gate 1 (Scoring & Overreaction Diagnostics on Locked `2026 H2`):**
   - Full-population 2026 half-inning checkpoints (`half_idx 1..16` for `KXMLBTOTAL`, `1..9` for `KXMLBF5TOTAL`) with `0` primary-line settlement mismatches.
   - Paired game-clustered bootstrap (`N_BOOT = 4,000`) of Log-Loss, Brier, and ECE for `NB_State_Survival` and `NB_Market_Blend` vs. `Kalshi_Live_Mid`.
   - Side-by-side decomposition of **Mid Bias vs. Executable Bid/Ask Bias** stratified by `runs_last_half` (`0`, `1`, `2+`) and game phase (`Early`, `Mid`, `Late`) to test `[Simon 2024]` overreaction directly.
2. **Gate 2 (Realistic `20s`-Delay `1¢`/`2¢` IOC Taker Execution):**
   - Strict `t = 0` signal freeze using executable `ask0 + mlbr::mlbr_venue_fee("kalshi", ask0, fee_mult = 0.5)` (never `mid0`).
   - Deduplicated to first entry per `(game_pk, series)` with single highest-edge strike chosen strictly at `t = 0`.
   - Report `YES_Only` (Over), `NO_Only` (Under), and `Both` sides at `1¢` and `2¢` IOC under `0.5×` canonical fee and `1.0×` fee sensitivity, with game-clustered bootstrap 95% CIs and cost-weighted game-clustered Shafer martingales $E_T^{\text{clus}}$.
3. **Gate 3 (`$10,000` H2 `S2` Portfolio Integration with `KXMLBKS`):**
   - 5-fold date-clustered OOF `H1` gate requiring `h1_oof_roi_ci_lo > 0` before allocating live cash.
   - Compare `P1_KProp_Only` vs. `P2_Combined_Naive` vs. `P3_Combined_S2_Gated` (`Q_max = 25`, `20s` delay, `1¢` IOC, `5%` game cap).
4. **Independent Adversarial Audit & Publication:**
   - Pass read-only `research` subagent adversarial audit (`0` unresolved `BLOCKING` or `MAJOR` findings).
   - Publish 3 Dark Cyber 4-asset figures (`.png`, `.rds`, `.parquet`, `.html`), `ADR-021`-clean Gold Parquets, Study 91, Lab 91 (`91/91` parity), `ADR-095`, and `EXP-095` in `experiments/registry.json`.
