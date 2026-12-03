# Spec 31: Automated Drawdown Circuit-Breakers, Live Drift Monitoring & Unified v3 Paper Settlement (`EXP-031`)

## 1. Objective & Research Questions
`EXP-028`–`EXP-030` built the v3 pre-game Kalshi `KXMLBKS` engine (`M4_Hetero_OnlineDrift` + `M3_Hetero_Disp_NegBin` + `P2_Best_Single_Rung` sizing) and a basic `KXMLBGAME` post-game settlement script (`R/settle_paper_ledger.R`). Before running automated prospective paper trading across the `2027` MLB season, two operational risk gaps must be solved:

1. **Zero-Lookahead Drawdown Circuit-Breakers:** If Kalshi's `KXMLBKS` order book sharpens or an unmodeled rule/ball change flips live EV negative, how well does a two-stage hysteresis circuit-breaker (`mlbr::paper_drawdown_guardrail()`: `NORMAL -> THROTTLED (0.5x) -> HALTED (0.0x)`) cap tail capital loss without choking upside on a healthy season?
2. **Unified v3 Settlement & Live Drift Diagnostics:** `R/settle_paper_ledger.R` must settle BOTH `KXMLBGAME` and `KXMLBKS` v3 ladder predictions against actual box scores, compute the live causal league K/start drift $\hat{\delta}_t$, and print the active circuit-breaker state (`NORMAL` / `THROTTLED` / `HALTED`).

## 2. State-Machine Risk Overlay (`mlbr::paper_drawdown_guardrail()`)
At the start of game date $t$, using strictly day $t - 1$'s realized peak-to-trough drawdown $dd_{t-1}$:
- **`NORMAL` (`scale = 1.00`)**: Default state.
- **`THROTTLED` (`scale = 0.50`)**: Triggered if $dd_{t-1} \le d_{\text{soft}}$; exits back to `NORMAL` only when $dd_{t-1} \ge d_{\text{rec}}$ (hysteresis band prevents daily whipsaw).
- **`HALTED` (`scale = 0.00`)**: Triggered if $dd_{t-1} \le d_{\text{hard}}$; halts new paper orders until manual post-mortem review.

### Pre-Specified Policy Grid
1. `G0_Unguarded`: No throttling, no halt.
2. `G1_Soft10_Hard20`: `soft = -10%`, `recovery = -5%`, `hard = -20%`.
3. `G2_Soft08_Hard15`: `soft = -8%`, `recovery = -4%`, `hard = -15%`.
4. `G3_Soft05_Hard12`: `soft = -5%`, `recovery = -2.5%`, `hard = -12%`.

## 3. Two-Regime Evaluation Protocol
1. **Benign Regime (Locked `2025` OOS `P2_Best_Single_Rung`, `182` Game Dates):** Measure Upside Preservation (% of unguarded Net PnL retained), Calmar ratio, and days throttled/halted.
2. **Adversarial Regime (`1,000` Game-Date Block-Bootstrapped Shifted-Edge Paths):** Inject a realistic `-2.5c` adverse-selection / market-sharpening shock (flipping live strategy EV negative) and measure 95th-percentile Tail Drawdown (`CVaR-DD`) and Capital Preserved (`%` of `$10,000` bankroll remaining at season end).

## 4. Verification & Acceptance Gates
- `models/31_drawdown_guardrails_live_settlement.R` supports `--smoke` (<10s) and `--full`.
- Zero-lookahead unit tests in `pkg/mlbr/tests/testthat/test-market-benchmark.R` pass (`R CMD check` `Status: OK`).
- `R/settle_paper_ledger.R` v2 settles both `KXMLBGAME` and `KXMLBKS` v3 cleanly and prints live $\hat{\delta}_t$ and circuit-breaker state.
- 4-Asset Dark Cyber figures (`klg31_01_guardrail_pareto_frontier`, `klg31_02_live_drift_monitor_2025`, `.rds < 5 MB`), Study 31, Lab 31 (`31/31` parity), `ADR-029`, and `experiments/registry.json`.
