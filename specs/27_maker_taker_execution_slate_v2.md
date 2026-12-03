# Spec 27: Kalshi Maker vs. Taker Execution Surface, Unified Daily Slate v2 & 2027 Paper-Trading Ledger (`EXP-027`)

**Status:** ACTIVE  
**Owner:** `mlbr` Quantitative Engineering  
**Depends On:** `EXP-025` (`ADR-023`), `EXP-026` (`ADR-024`), `ADR-001`, `ADR-006`, `ADR-021`  
**Target Script:** `models/27_maker_taker_execution_slate_v2.R`, `R/price_daily_slate.R`  

---

## 1. Problem Statement & Motivation

`EXP-025` (`ADR-023`) established that crossing the bid-ask spread as a **taker** on 2026 Kalshi MLB markets (`KXMLBGAME` and `KXMLBKS`) with frozen v1 models (`M6`) yielded negative fee-adjusted ROI (`-3.63%` on `KXMLBGAME`, `-0.95%` on `KXMLBKS`). `EXP-026` (`ADR-024`) then fixed both model root causes strictly out-of-sample on `2025`:
1. `M7b_DynRD_Plus_Lineup` cut 2nd-half (`Jul 1+`) ML log-loss by `-0.00178` (`0.68826 -> 0.68648`) and raised AUC by `+0.0070`.
2. `M7_LeashAware_KProp_v2` cut K-Prop count NLL by `-0.00937` (`2.22522 -> 2.21585`), raised NegBin dispersion `theta` from `89.25` to `136.67`, and cut Post-IL #1 RMSE by `-8.2%` and Opener RMSE by `-7.1%`.

However, two execution and engineering gaps remain before **Opening Day 2027 prospective paper-trading**:
1. **Execution Friction Gap (Taker vs. Maker):** Taker execution pays **both** the half-spread $s$ and Kalshi's full `0.5x` quadratic taker fee (`0.88c` per contract at `50c`). On Kalshi, resting a limit order as a **maker** pays only `0.25x` taker fee on `KXMLBGAME` (`0.22c` at `50c`) and **`0.00c`** on `KXMLBKS`, while capturing rather than paying the half-spread—subject to adverse-selection fill haircuts $\pi_{\text{fill}} \in (0, 1]$.
2. **Production Slate Gap:** `R/price_daily_slate.R` still prices daily slates with v1 (`M6` ML, `M4` K-Prop with ad-hoc `0.906` IL multiplier and `theta = 89.3`), emits no Kalshi taker/maker breakeven fair quotes, and has no append-only pre-first-pitch paper-trading ledger.

---

## 2. Mathematical Specification

### 2.1 Kalshi Taker & Maker Fee Schedules
For a binary contract executed at dollar price $P \in (0, 1)$ for $C$ contracts with series multiplier $M = 0.5$:
$$\text{fee}_{\text{taker}}(P, C) = \frac{\lceil 100 \cdot 0.5 \cdot 0.07 \cdot C \cdot P(1 - P) \rceil}{100}$$
$$\text{fee}_{\text{maker}}(P, C) = \frac{\lceil 100 \cdot r \cdot 0.5 \cdot 0.07 \cdot C \cdot P(1 - P) \rceil}{100}$$
where $r = 0.25$ for `KXMLBGAME` (`quadratic_with_maker_fees`) and $r = 0.00$ for `KXMLBKS` (`quadratic`).

### 2.2 Exact Breakeven Fair Probability & Minimum Edge Hurdle
For a fair mid-price $q \in (0, 1)$ and full bid-ask spread $S = 2s \in \{0.01, 0.02, 0.04, 0.06\}$:
- **Taker Buy-YES** executes at the ask $P_{\text{ask}} = \min(q + s, 0.99)$ and requires:
  $$p_{\text{be,taker}}(q, s) = P_{\text{ask}} + \frac{\text{fee}_{\text{taker}}(P_{\text{ask}}, C)}{C}$$
  giving total minimum edge hurdle above mid-price $\Delta p^*_{\text{taker}}(q, s) = p_{\text{be,taker}}(q, s) - q$.
- **Maker Buy-YES** rests at the bid $P_{\text{bid}} = \max(q - s, 0.01)$ (or mid-improvement $P_{\text{mid}} = q$) and requires:
  $$p_{\text{be,maker}}(P_{\text{limit}}) = P_{\text{limit}} + \frac{\text{fee}_{\text{maker}}(P_{\text{limit}}, C)}{C}$$
- **Adverse Selection Haircut ($\alpha_{\text{AS}}$):** Resting limit orders are disproportionately filled when informed flow moves against the resting quote. We model net realized edge under maker execution as:
  $$\text{EV}_{\text{maker}} = \pi_{\text{fill}} \cdot \left( p_{\text{true}} - p_{\text{be,maker}}(P_{\text{limit}}) - \alpha_{\text{AS}} \right)$$
  sweeping $\alpha_{\text{AS}} \in \{0.000, 0.005, 0.010, 0.015, 0.020\}$ (0c to 2c adverse selection cost).

---

## 3. Experimental Design & Strict Temporal Hygiene

1. **Analytical Surface (`kalshi_maker_taker_breakeven_surface.parquet`):**
   - Exact grid over $q \in [0.05, 0.95]$ (1c steps), spread $S \in \{1\text{c}, 2\text{c}, 4\text{c}, 6\text{c}\}$, series $\in \{\text{KXMLBGAME}, \text{KXMLBKS}\}$, and role $\in \{\text{Taker @ Ask}, \text{Maker @ Mid}, \text{Maker @ Bid}\}$.
2. **2025 OOS v1 vs. v2 Execution Simulation (`slate_v2_execution_ablation_2025.parquet`):**
   - Strictly uses **2025 OOS** predictions from `data/processed/dynamic_inseason_ml_ablation_2025.parquet` (`n = 2,430` games) and `data/processed/dynamic_inseason_kprop_v2_ablation_2025.parquet` (`n = 4,859` starts).
   - Evaluates how often v2 vs. v1 outperforms an efficient baseline under realistic spread (`2c`, `4c`) and fee schedules across full-season, 2nd-half (`Jul 1+`), Post-IL Return #1, and Opener regimes.
   - **Zero 2026 Market-Price Peeking:** Does not re-tune on 2026 Kalshi prices and publishes zero raw market prices (`ADR-021` compliant).
3. **Production Upgrade (`R/price_daily_slate.R` v2):**
   - Integrates `EXP-026` v2 (`M7b_DynRD_Plus_Lineup` + `M7_LeashAware_KProp_v2`, `theta = 136.67`) directly into the daily slate card.
   - Emits exact Kalshi Taker and Maker breakeven prices (`mlbr::kalshi_breakeven_prob()`) for every game and starter prop.
   - Adds `--log-paper-ledger` to append immutable pre-first-pitch rows to `data/processed/paper_ledger/paper_ledger_YYYY.parquet` for 2027 prospective evaluation.

---

## 4. Required Artifacts & Verification
- `pkg/mlbr/R/market_benchmark.R`: `kalshi_maker_fee()`, `kalshi_breakeven_prob()` + `testthat` tests + `R CMD check` `0/0/0`.
- `models/27_maker_taker_execution_slate_v2.R` (`--smoke` / `--full`).
- 4-Asset Dark Cyber figures:
  1. `models/exe27_01_maker_taker_breakeven_surface.{png,rds,parquet,html}` (`.rds < 5 MB`).
  2. `models/exe27_02_v1_vs_v2_slate_execution_lift.{png,rds,parquet}` (`.rds < 5 MB`).
- Upgraded `R/price_daily_slate.R` (verified with `--smoke` and `--date 2025-07-04 --log-paper-ledger`).
- Study 27 (`site/analyses/27_maker_taker_execution_slate_v2.qmd`), Lab 27 (`workbooks/lab27_maker_taker_execution_slate_v2_workbook.R` + `site/workbooks/lab27_maker_taker_execution_slate_v2_workbook.qmd`), `ADR-025`, and `experiments/registry.json`.
