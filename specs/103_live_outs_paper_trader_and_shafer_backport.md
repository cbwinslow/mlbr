# Spec 103: KXMLBOUTS Live Paper-Trading Daemon & Payout-Normalized Shafer Backport (`EXP-103`)

## 1. Purpose & Motivation
`EXP-102` (`ADR-102`) proved that a hook-coupled natural-spline discrete survival model (`M3_Hook_Spline_GAM`) beats live `2026` H2 Kalshi `KXMLBOUTS` quotes by `-197 bps` Log-Loss and generates `+10.3%` ROI (`+$233` on `210` orders, `MaxDD -1.08%`, `-0.057` game PnL correlation vs `KXMLBKS`). Under `ADR-102`, `KXMLBOUTS` carries `PAPER_TRACK_2027` status (`w_kxmlbouts_live_cash = 0` until `n >= 400` live paper orders accumulate in `2027`).

In addition, the `EXP-102` adversarial audit revealed a mathematical bug in stake-normalized Shafer martingales (`R/report_paper_trading.R`): for binary `$1` contracts purchased at low prices (`< 20c`), a single winning day can exceed `+400%` ROI (`day_roi >= 5.0`), driving `1 - 0.20 * day_roi <= 0` and forcing clamping that breaks Ville's inequality ($\mathbb{E}_{H_0}[M_t] \le 1$).

This spec defines:
1. Backporting the **payout-normalized Shafer martingale** ($Z_d \in [-1, 1]$) into `R/report_paper_trading.R`, `R/settle_live_paper_ledger.R`, and `R/daily_ops_digest.R`.
2. Operationalizing the **`KXMLBOUTS` read-only live paper-trading daemon** (`R/live_outs_paper_trader.R`) with EOD MLB boxscore settlement, daily ops digest monitoring, unit tests, and tracked `ops/` systemd templates.

## 2. Mathematical Contracts & Invariants

### 2.1 Payout-Normalized Shafer E-Values (`ADR-085` + `ADR-102`)
For each settled trading day $d$ with binary `$1` contracts:
- Let $P_d = \text{settled\_pnl\_usd}_d$, $S_d = \text{settled\_stake}_d$, and $C_d = \text{settled\_contracts}_d$.
- Because each contract pays at most `$1` on a win and loses at most its stake on a loss, normalizing by maximum payout $D_d = \max(C_d, S_d, 10^{-9})$ yields:
  $$Z_d = \frac{P_d}{D_d} \in [-1, 1]$$
  with **zero clamping** required.
- Positive-edge wealth process ($\lambda_+ = 0.02$):
  $$E_{\text{pos}} = \prod_{d=1}^{T} (1 + 0.02\, Z_d)$$
- Negative-edge kill-switch ($\lambda_{\text{kill}} = 0.20$, Ville's inequality $\alpha = 0.05$ at $E_{\text{kill}} \ge 20$):
  $$E_{\text{kill}} = \prod_{d=1}^{T} (1 - 0.20\, Z_d)$$
- Because $Z_d \in [-1, 1]$, both factors lie strictly inside $[0.80, 1.20] \subset (0, \infty)$ for every day $d$.
- **Legacy Fallback:** When a historical summary table lacks `settled_contracts` (and `total_contracts`), fall back to bounded stake return $Z_d = \mathrm{clip}(P_d / \max(S_d, 10^{-9}), -1, 1)$ and tag `shafer_norm = "stake_bounded"`; when contract counts are present, tag `shafer_norm = "payout"`.

### 2.2 `KXMLBOUTS` Live Paper-Trading Model (`M3_Hook_Spline_GAM`)
- **Checkpoints:** End of innings $I \in \{1, 2, 3, 4, 5\}$ for starting pitchers only (`pitcher_id == sp_mlbam`, `max(outs_after) >= 3` on starter pitches).
- **Strict Causality:** Model training uses strictly `game_date < d_today` (pooling prior season telemetry on Opening Day via `resolve_trader_seasons(..., pool_prior = TRUE)`). Starter prior `dyn_outs_mu` is computed strictly from prior starts (`d < t`) including `< 1.0 IP` blowups (zero survivorship bias, Empirical Bayes shrinkage $m = 6$ toward `15.5` outs).
- **Stage 1 (Hook Hazard):** Logistic GLM predicting `hooked_before_next` from pitch count, inning, pace (`pitches_per_out`), current-inning stress, biomech fatigue deltas (`dv_ff`, `dv_ff_in_game`, `dext_ff`, `drel_drift`), bullpen workload (`bp_pitches_3d`, `bp_pitches_7d`), and `dyn_outs_mu`, with 5-fold date-grouped OOF predictions for Stage 2 training.
- **Stage 2 (Conditional Discrete Survival):** Expanded across $r \in \{1, \dots, 18\}$ on returning checkpoints (`hooked_before_next == 0`), using natural splines with explicitly saved knots/boundary knots for `r`, `pitches_so_far`, and `proj_p_at_r`.
- **Combined Probability:** For strike $K = \lceil \text{floor\_strike} \rceil$ and $r = K - \text{outs\_so\_far}$:
  - $r \le 0 \implies \hat{p} = 0.999$
  - $r > 18 \implies \hat{p} = 0.001$
  - $1 \le r \le 18 \implies \hat{p} = \mathrm{clip}((1 - \hat{p}_{\text{hook}}) \cdot \hat{p}_{\text{cond}}(r), 10^{-4}, 1 - 10^{-4})$

### 2.3 Execution & Risk Guardrails (Paper-Only)
- **Strictly Read-Only:** Never calls authenticated Kalshi order endpoints. Logs only to gitignored `data/paper_trading/live_outs_paper_ledger_YYYY-MM-DD.parquet` (atomic tmp+rename, `ADR-021` symlink-aware path guard).
- **Pre-Registered Strategy (`T5_all`):** `spread <= 6c`, `edge >= 5c`, `side = "all"` (with optional `"no_only"` / `"yes_only"` filtered **before** `slice_max(edge)` deduplication), `slippage_c = 1` (live hard cap `<= 2c`, `ADR-086`), `max_contracts = 25` (live hard cap `[1, 50]`, `ADR-090`), `kelly = 0.02`, `cap_per_trade = 0.005`, `max_daily_risk = 0.25`, `fee_multiplier = 0.5` (`ADR-023`).
- **Event Matching:** Matches `KXMLBOUTS-` tickers by `event_date == d_today`, normalized pitcher key, and away/home MLB team IDs.
- **Circuit Breaker:** Halts polling if `live_outs_daily_settlement.parquet` reports `HALT` (`cur_dd <= -25%`, `max_dd <= -25%`, or `n_days >= 10` & `shafer_kill_e >= 20.0`).

## 3. Verification Plan
1. Unit tests:
   - `tests/test_report_paper_trading.R`: payout-normalized Shafer $Z_d \in [-1, 1]$, extreme underdog win (`+500%` ROI) never collapses `E_kill`, legacy fallback.
   - `tests/test_settle_live_paper_ledger.R`: `actual_outs` extraction (both `stats$pitching$outs` and `inningsPitched` fallback), `KXMLBOUTS` settlement, `settled_contracts` column.
   - `tests/test_live_outs_paper_trader.R`: config/guardrail validation, `M3_Hook_Spline_GAM` fit/predict monotonicity & boundary cases (`r <= 0`, `r > 18`), side-filter-before-dedup, mock-HTTP live poll cycle, atomic ledger persistence, `.seen.rds` deduplication, circuit-breaker halt.
   - `tests/test_daily_ops_digest.R`: dual-bot (`KXMLBKS` + `KXMLBOUTS`) monitoring and `HALT`/`WARN` escalation.
2. Live off-season smoke rehearsal (`Rscript R/live_outs_paper_trader.R --mode live --dry-run --once --max-contracts 25`).
3. Independent read-only adversarial audit (`research` subagent).
4. Full `make verify && make check`.
