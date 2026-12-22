# `EXP-091` (Cross-Market `S2` Portfolio — Real Kalshi `KXMLBGAME` Efficiency, CLV & Live `KXMLBKS` Diversification Audit) — `/goal` Prompt

> **Framework:** Follows [`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md) (all 6 loops).
> **Hard Guardrails:** Strictly enforce **`ADR-021`** (zero raw market tickers or raw contract prices in public Gold Parquets or `site/`), **`ADR-023`** (canonical `0.5x` Kalshi taker fee, plus `1.0x` sensitivity), **`ADR-085`** (`game_pk`-clustered Shafer martingales), **`ADR-086`** (`<= 2¢` live IOC), **`ADR-087`** (`S2_Corr_Epistemic` quadrature shrinkage), and **`ADR-090`** (`Q_max = 25`, hard cap `<= 50`).

```markdown
Execute Q-CRISP study **EXP-091 (`Cross-Market S2 Portfolio: Real Kalshi KXMLBGAME Efficiency, CLV & Live KXMLBKS Diversification Audit`)**:

1. **Loop 1 (Data & KB):** Join all 2,429 regular-season 2026 games (`exp079_sim_v4_games_2026.parquet` `V4_Full`) to real 2026 Kalshi `KXMLBGAME` pre-game candles (Early Open `<= T-60m`, Close `<= T-1m` before `v_mlbmeta_schedule` first-pitch UTC) and real 2026 `KXMLBKS` live `M4 T5_NO_Only` signals (`R/live_kprop_research.R`).
2. **Loop 2 (Spec + Build):** Author `specs/91_cross_market_s2_portfolio.md` and `models/91_cross_market_s2_portfolio.R` (`--smoke` & `--full`). Strictly fit H1 (`2026-03-25..2026-06-30`) 5-fold date-clustered CVAP calibrators, market-prior blend weights, and H1 cross-market correlation matrix; evaluate on locked H2 (`2026-07-01..2026-09-27`) across 3 pre-registered gates (Gate 1: `KXMLBGAME` Log-Loss/Brier/CLV & executable net ROI; Gate 2: empirical same-game & same-day `KXMLBGAME` vs. `KXMLBKS` PnL correlation; Gate 3: unified `$10,000` causal `S2` portfolio comparison of `P0_ML_Only`, `P1_KProp_Only`, `P2_Combined_Naive`, and `P3_Combined_S2_Gated`).
3. **Loop 3–4 (Audit + Infra):** Run an independent read-only adversarial audit (`invoke_subagent(..., TypeName="research")`) inspecting join accuracy, quote timestamps, fee accounting, `ADR-021` compliance, and causal exposure caps; fix all findings and re-run `--full`.
4. **Loop 5–6 (Publication):** Produce 3 Dark Cyber 4-asset figures (`models/fig_91_*.*`), `ADR-021`-safe Gold Parquets (`data/processed/exp091_*.parquet`), Study 88 (`site/analyses/88_cross_market_s2_portfolio.qmd`), Lab 88 (`workbooks/lab88_cross_market_s2_portfolio.R` + `site/workbooks/lab88_cross_market_s2_portfolio.qmd`), `ADR-091` in `DECISIONS.md`, log `EXP-091` in `experiments/registry.json`, and pass `make verify`.
```
