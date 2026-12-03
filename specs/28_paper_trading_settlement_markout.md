# Spec 28: Paper-Trading Settlement, Markout Audit & Bankroll Drawdown Verification (`EXP-028`)

**Status:** ACTIVE  
**Owner:** `mlbr` Quantitative Engineering  
**Depends On:** `EXP-026` (`ADR-024`), `EXP-027` (`ADR-025`), `ADR-001`, `ADR-006`, `ADR-021`  
**Target Scripts:** `pkg/mlbr/R/market_benchmark.R`, `R/settle_paper_ledger.R`, `models/28_paper_trading_settlement_markout.R`  

---

## 1. Problem Statement & Motivation

`EXP-027` (`ADR-025`) upgraded `R/price_daily_slate.R` to emit `EXP-026` v2 predictions (`M7b_DynRD_Plus_Lineup`, `M7_LeashAware_KProp_v2`), Kalshi Taker/Maker breakeven quotes, and append-only UTC-timestamped pre-game rows (`data/processed/paper_ledger/paper_ledger_YYYY.parquet`).

To close the **2027 prospective paper-trading loop**, we need:
1. A deterministic, unit-tested **Settlement & Scoring Engine** (`mlbr::score_paper_ledger()` + `R/settle_paper_ledger.R`) that joins completed MLB game outcomes post-hoc without lookahead and enforces binary outcome and probability invariants.
2. A **Full-Season 2025 Dry-Run Replay** (`2,430` games, `4,859` starts across `182` game dates) verifying cumulative bankroll equity trajectories, peak-to-trough maximum drawdown (`max_dd_pct`), and **markout / adverse-selection break-even ceilings** with `1,000`-rep game-date block-bootstrap 95% confidence intervals.

---

## 2. Mathematical & Risk Invariants

1. **Proper Scoring Rules:**
   $$\text{Brier} = \frac{1}{N}\sum_{i=1}^N (y_i - p_i)^2, \qquad \text{LL} = -\frac{1}{N}\sum_{i=1}^N \left[y_i \log(\tilde{p}_i) + (1 - y_i)\log(1 - \tilde{p}_i)\right]$$
2. **Peak-to-Trough Bankroll Drawdown:**
   For daily equity $E_t = E_0 + \sum_{s \le t} \text{PnL}_s$ and running peak $M_t = \max(E_0, \max_{s \le t} E_s)$:
   $$\text{DD}_t = 100 \times \frac{E_t - M_t}{M_t} \le 0, \qquad \text{MaxDD} = \min_t \text{DD}_t$$
3. **Adverse-Selection Markout Break-Even ($\alpha^*_{\text{AS}}$):**
   Sweep post-fill markout cost $\alpha_{\text{AS}} \in \{0.0, 0.25, 0.50, 0.75, 1.00, 1.25, 1.50, 2.00, 2.50\}$ cents/contract and compute `1,000`-rep **game-date block-bootstrap 95% CIs** (preserving same-day multi-game correlation) on net ROI for both `KXMLBKS` (`Over 5.5 K`) and `KXMLBGAME` (2nd-Half ML).

---

## 3. Required Artifacts & Verification
- `pkg/mlbr/R/market_benchmark.R`: `score_paper_ledger()` + `testthat` tests + `R CMD check` `Status: OK`.
- `R/settle_paper_ledger.R`: Standalone CLI (`--season YYYY`, `--smoke`) settling `paper_ledger_YYYY.parquet` against `v_retrosheet_games` and `v_statcast_features`.
- `models/28_paper_trading_settlement_markout.R` (`--smoke` / `--full`) + 2 Dark Cyber 4-asset figures:
  1. `models/stl28_01_equity_drawdown_curve.{png,rds,parquet,html}` (`.rds < 5 MB`).
  2. `models/stl28_02_markout_breakeven_ci.{png,rds,parquet}` (`.rds < 5 MB`).
- Study 28 (`site/analyses/28_paper_trading_settlement_markout.qmd`), Lab 28 (`workbooks/lab28_paper_trading_settlement_markout_workbook.R` + `site/workbooks/lab28_paper_trading_settlement_markout_workbook.qmd`), `ADR-026`, and `experiments/registry.json`.
