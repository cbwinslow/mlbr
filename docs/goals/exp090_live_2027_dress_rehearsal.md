# `EXP-090` (`2027` Live Feed-Lag, Orderbook Depth & `S2` Portfolio Dress Rehearsal) — `/goal` Prompt

> **Framework:** Follows [`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md) (all 6 loops).
> **Hard Guardrails:** Strictly enforce **`ADR-021`** (zero raw market tickers/prices in public Gold Parquets or `site/`), **`ADR-085`** (start-clustered linear composite Shafer martingales $E_T^{\text{clus}}$ via `mlbr_clustered_evalue_test()`), **`ADR-086`** (hard `<= 2¢` live IOC slippage / `<= 60s` latency guardrail), and **`ADR-087`** (`S2_Corr_Epistemic` portfolio sizing).

```markdown
Execute Q-CRISP study **EXP-090 (`2027 Live Feed-Lag, Orderbook Depth & S2 Portfolio Dress Rehearsal`)** in `/mnt/storage/Rprojects/mlbr`, stress-testing the live `KXMLBKS` + `S2_Corr_Epistemic` execution stack under realistic `2027` Opening Day microstructure constraints (incorporating `NOTES_FROM_MLBPY.md`'s `4.6s` MLB feed-lag finding, finite orderbook depth caps, and end-to-end `R/live_kprop_paper_trader.R` EOD settlement reconciliation).

1. **Loop 1 (KB Research):** Ground in `/srv/kb` market microstructure, adverse selection under latency (`Foucault`), and sequential anytime-valid martingale testing (`Shafer 2021`).
2. **Loop 2 (Spec + Build + Full-Pop Dress Rehearsal):**
   - Author `specs/90_live_2027_dress_rehearsal.md` and `models/90_live_2027_dress_rehearsal.R` (`--smoke` and `--full`).
   - Stress-test the frozen `t = 0` `2026 H2` `KXMLBKS` signal cohort (`n = 6,837`, `1,293` starts) across:
     - **Feed-Lag + Routing Delay Grid:** `0s`, `5s` (`4.6s` MLB feed lag), `15s`, `30s`, `60s`, `120s`
     - **IOC Slippage Grid:** `1¢`, `2¢` (`ADR-086` live envelope), `3¢` (guardrail breach reference)
     - **Orderbook Depth / Position Caps:** `10`, `25`, `50`, `100` contracts per signal + `S2_Corr_Epistemic` daily bankroll cap (`max_game_exposure = 0.05`)
   - Compute Net Taker ROI (`4,000`-rep start-clustered bootstrap), annualized Sharpe, Max DD, dollar P&L capacity, and start-clustered Shafer $E_T^{\text{clus}}$ (`mlbr_clustered_evalue_test()`).
   - Run an end-to-end automated dry-run of `R/live_kprop_paper_trader.R --mode replay --slippage-c 2` verifying `100%` EOD settlement reconciliation and `ADR-086` guardrail enforcement.
3. **Loop 3–4 (Independent Audit + Proactive Improvements):** Audit latency windowing, fee/slippage accounting, and depth-cap sizing; fix any issues and re-run `--full`.
4. **Loop 5–6 (Publication & Verification):** Generate 3 Dark Cyber 4-asset figures (`fig_90_*`), Gold ZSTD Parquets (strictly `ADR-021` compliant), Study 87 + Lab 87 (`1:1` parity), `ADR-090`, and `experiments/registry.json`.
```
