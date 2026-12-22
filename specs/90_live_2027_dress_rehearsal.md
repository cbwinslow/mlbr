# Spec 90 — `EXP-090`: `2027` Live Feed-Lag, Orderbook Depth & `S2` Portfolio Dress Rehearsal

- **Status:** Active (`Wave 4 / 2027 Pre-Flight`)
- **Tier:** Tier 5 (Live Execution Microstructure & Multi-Market Portfolio Ops)
- **Framework:** Q-CRISP + [`docs/GOAL_SEEK_LOOPER.md`](../docs/GOAL_SEEK_LOOPER.md)
- **Precedents:** `EXP-086` (`ADR-085` `mlbr_clustered_evalue_test()`), `EXP-087` (`ADR-087` `S2_Corr_Epistemic`), `EXP-088` (`ADR-086` `<= 2¢` IOC / `<= 60s` latency guardrail), `docs/NOTES_FROM_MLBPY.md` (`4.6s` MLB feed lag).

---

## 1. Operational Motivation

`EXP-088` proved that `M4` `T5_NO_Only` remains profitable on the frozen `t = 0` `2026 H2` `KXMLBKS` cohort up to `60s` at `1¢–2¢` IOC slippage, and `a999e80` wired the hard `<= 2¢` live guardrail into `R/live_kprop_paper_trader.R`. Before March `2027` Opening Day, three real-world operational risks must be quantified jointly:
1. **Feed-Lag Floor (`4.6s`):** `docs/NOTES_FROM_MLBPY.md` observed that Kalshi game-winner books reprice halfway a median `4.6s` *before* the MLB StatsAPI play-end timestamp. Even a zero-latency bot therefore starts at an effective `>= 5s` lag.
2. **Finite Orderbook Depth & Bankroll Capacity:** Retail prediction-market books have thin top-of-book liquidity (`10–100` contracts). Scaling beyond top-of-book depth pushes effective slippage across the `ADR-086` `2¢` survival boundary.
3. **End-to-End Paper Trader & EOD Settlement Verification:** Confirming `R/live_kprop_paper_trader.R` executes replay fills, respects the `ADR-086` `<= 2¢` live guardrail, and reconciles 100% against actual Statcast starter outcomes.

---

## 2. Experimental Design (Zero Lookahead & `ADR-021` Compliant)

### 2.1 Frozen `t = 0` Signal Cohort + Latency/Slippage/Depth Grid
Using `R/live_kprop_research.R` (`EXP-088` frozen `t = 0` `M4` `T5_NO_Only` cohort, `n = 6,837` signals across `1,293` starter-games in `2026 H2`, fixed `ts_chk + 300s` lookup cap):
- **Total Execution Delay $\Delta t \in \{0, 5, 15, 30, 60, 120\}$ seconds** (where `5s` represents the `4.6s` MLB feed-lag floor).
- **IOC Slippage $s \in \{1, 2, 3\}$ cents** (`1¢–2¢` inside `ADR-086`, `3¢` breach reference). Fee computed via canonical `mlbr::kalshi_taker_fee(px_exec, multiplier = 0.5)` (`ADR-023`), excluding unexecutable quotes where `px_exec >= 0.99` or `c_eff >= 0.99`.
- **Depth-Tiered Position Sizing (`S2_Corr_Epistemic` + Contract Cap):**
  Deduplicated to 1 best-edge strike per `(game_pk, sp_mlbam, inning)`, starting bankroll $B_0 = \$10{,}000$, strictly causal chronological intraday caps (`max_game_exposure = 0.05` per `game_pk`, `max_daily_risk = 0.50` per `ADR-045`), `ADR-087` quadrature epistemic shrinkage `edge^2 / (edge^2 + epistemic_se^2)` (`0.25x` Kelly, `epistemic_se = 0.025`), and top-of-book contract caps $Q_{\max} \in \{10, 25, 50, 100\}$ with tiered book-walking impact (`+0.5¢` per `25` actual excess contracts above `25`, rounded order-level taker fees).
- **Statistical Inference (`ADR-085`):**
  - `4,000`-rep game-clustered bootstrap (`game_pk` clusters) for Net Taker ROI and 95% CI.
  - Game-clustered linear composite Shafer martingale $E_T^{\text{clus}}$ via `mlbr::mlbr_clustered_evalue_test(..., weights = c_eff)`.

### 2.2 Automated End-to-End `live_kprop_paper_trader.R` Dry-Run
Invoke `R/live_kprop_paper_trader.R` in `--mode replay --slippage-c 2` on a multi-date `2026 H2` slice and assert:
1. `validate_trader_config()` blocks `--mode live --slippage-c 3` (`ADR-086`).
2. Replay orders reconcile 100% (`0` unmatched or NaN settlements).

---

## 3. Pre-Registered Acceptance Gate

1. **Operational Survival at Feed-Lag Floor (`5s–30s`, `1¢–2¢` IOC):** Strictly positive Net Taker ROI (`ci_lo > 0`, `4,000`-rep start-clustered bootstrap) at `5s` (`4.6s` feed-lag floor) and `30s` at `1¢` IOC, and positive expected ROI at `2¢` IOC.
2. **Depth-Capacity Frontier Identified:** Quantify exact dollar P&L, Max DD, and Calmar ratio across $Q_{\max} \in \{10, 25, 50, 100\}$ contracts under `S2_Corr_Epistemic` bankroll management.
3. **100% EOD Reconciliation:** Zero settlement discrepancies in the automated `live_kprop_paper_trader.R` dress rehearsal.

---

## 4. Outputs & `ADR-021` Compliance

- **Zero raw tickers, raw contract prices, or raw market quotes** in any Gold Parquet, figure parquet, or `site/` page (aggregate portfolio/frontier metrics only).
- **Script:** `models/90_live_2027_dress_rehearsal.R` (`--smoke` and `--full`)
- **Gold Parquets:** `data/processed/exp090_latency_depth_frontier.parquet`, `data/processed/exp090_depth_capacity_summary.parquet`, `data/processed/exp090_s2_bankroll_paths.parquet`
- **Dark Cyber 4-Asset Figures:** `fig_90_feedlag_slippage_roi`, `fig_90_depth_capacity_frontier`, `fig_90_s2_dress_rehearsal_equity`
- **Publication:** Study 87 (`site/analyses/87_live_2027_dress_rehearsal.qmd`) + Lab 87 (`workbooks/lab87_live_2027_dress_rehearsal.R` + `site/workbooks/lab87_live_2027_dress_rehearsal.qmd`) + `ADR-090`.
