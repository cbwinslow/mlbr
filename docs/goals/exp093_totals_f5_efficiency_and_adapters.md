# Goal-Seek Prompt: `EXP-093` — Multi-Venue Decoupled Market Adapters & Real `2026` `KXMLBTOTAL` / `KXMLBF5TOTAL` / `KXMLBF5` Efficiency & Cross-Market `S2` Audit

## Objective
1. **Build a Decoupled Multi-Venue Market Adapter (`R/market_adapter.R` + `tests/test_market_adapter.R`):**
   - Decouple venue-specific ticker parsing, timezone handling, price normalization, and fee formulas (`kalshi`, `polymarket`, `betfair`/`exchange_net`, `decimal_book`/`pinnacle`) from downstream efficiency, CLV, and `S2_Corr_Epistemic` portfolio analytics via a canonical venue-agnostic contract schema.
2. **Audit Real `2026` `KXMLBTOTAL` (`30,695` markets), `KXMLBF5TOTAL` (`17,360` markets), and `KXMLBF5` (`7,443` markets) under the `ADR-091` Causal Framework:**
   - Strictly causal `pmin(sched_fp, actual_fp)` pre-game cutoffs (`Open_T60m`, `Close_T1m`), `n_mlb == n_ev` doubleheader exclusion, `<= 60m` `America/New_York` 1-to-1 matching, and `stopifnot(n_res_mismatch == 0L)` against Statcast actuals (`y_total`, `y_f5`, and 5-inning score winner/tie).
   - Strictly chronological `2026 H1` fit (`< 2026-07-01`) → locked `2026 H2` OOS (`>= 2026-07-01`) with `4,000`-rep `game_pk`-clustered bootstrap (`ADR-085`).
3. **Evaluate 3 Pre-Registered Gates:**
   - **Gate 1 (Market Efficiency & CLV):** Do `Sim-v4` Negative Binomial (`KXMLBTOTAL`, `KXMLBF5TOTAL`) or 3-way F5 (`KXMLBF5`) models beat `Kalshi_Close_1m` on locked `H2` Log-Loss (`CI upper < 0 bps`) or deliver positive net taker ROI (`CI lower > 0%`) and CLV (`CI lower > 0 bps`) at `Open_T60m` (`1¢` IOC, `ADR-023` `0.5x` fee)?
   - **Gate 2 (Cross-Market Coupling with Live `KXMLBKS`):** Quantify signed `game_pk`-level residual correlation between Full-Game Totals, F5 Totals, F5 Winners, and live `KXMLBKS` starter strikeouts.
   - **Gate 3 (`$10,000` Causal `S2` Multi-Market Portfolio):** Compare `P1_KProp_Only` (`ADR-090`) vs. `P2_Combined_Naive` vs. `P3_Combined_S2_Gated` (`ADR-091` causal H1 Efficiency Gate) on locked `2026 H2`.

## Execution Standard (`docs/GOAL_SEEK_LOOPER.md`)
- Follow all 6 loops: `/srv/kb` research → Spec + `--smoke` + `--full` → Independent read-only adversarial audit → Proactive fixes & re-run → Macro 5-tier impact analysis → 4-Asset Dark Cyber figures + `ADR-021`-clean Gold Parquets + Study 89 + Lab 89 (`89/89` parity) + `ADR-093` + `experiments/registry.json` + full `make verify`.
