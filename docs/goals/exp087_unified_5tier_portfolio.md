# `EXP-087` (`Unified 5-Tier Slate Pricer & Correlated Multi-Market Portfolio Backtest`) — `/goal` Prompt

> **Framework:** Follows [`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md) (all 6 loops).
> **Hard Guardrails:** Strictly enforce **`ADR-021`** (zero raw market tickers/prices in public Gold Parquets or `site/`), **`ADR-069`** (retain temperature scaling for Tier-4 point probabilities), and **`ADR-083`** (use `mlbr_venn_abers_predict()` / `mlbr_cvap_predict()` strictly as abstention vetoes, never to overwrite Tier-4 point probabilities).

```markdown
Execute Q-CRISP study **EXP-087 (`Unified 5-Tier Slate Pricer & Correlated Multi-Market Portfolio Backtest`)** in `/mnt/storage/Rprojects/mlbr`, unifying every validated Wave-1 and Wave-2 upgrade (`PECOTA-Bio v2` `S1/S2` & `ISO`, `SSW` `ssw_resid_in`, `Sequencing Entropy+`, `Sim-v4 c99-v4.0`, `ADR-069`, `CVAP` abstention, `mlbr_correlated_kelly()`, and `mlbr_evalue_betting_test()`) into a single end-to-end Tier 1→5 portfolio benchmark.

1. **Loop 1 (KB Research):** Query `/srv/kb` for multivariate Kelly covariance shrinkage, joint multi-market portfolio drawdown control, and cross-market correlation (ML / F5 / Totals / K-Props / Outs).
2. **Loop 2 (Spec + Build + Full-Pop Benchmark):**
   - Author `specs/87_unified_5tier_portfolio.md` and `models/87_unified_5tier_portfolio.R` (`--smoke` and `--full`).
   - Run full-season `2026` (`2,429` games, `184` dates) joint slate pricing via `mlbr::mlbr_price_game_slate()` across all 5 correlated markets (`ML`, `F5`, `Totals`, `SP K-Props`, `SP Outs`), comparing:
     - `S0_Indep_Kelly`: Independent fractional Kelly (`correlate_markets = FALSE`, `epistemic_se = 0`)
     - `S1_Corr_Kelly`: Correlated Kelly (`correlate_markets = TRUE`, `max_game_exposure = 0.05`)
     - `S2_Corr_Epistemic`: Correlated Kelly + epistemic quadrature shrinkage (`epistemic_se > 0`)
     - `S3_Corr_Epistemic_CVAP`: Full unified stack with `mlbr_cvap_predict()` tail-risk abstention veto
   - Measure realized multi-market LogLoss/CRPS, portfolio Sharpe, 95% CVaR / max drawdown, daily exposure utilization, and Shafer martingale $E_T$ (`4,000`-rep date-clustered bootstrap).
   - Pre-Registered Gate: `S3_Corr_Epistemic_CVAP` reduces max drawdown by `>= 20%` vs `S0_Indep_Kelly` without degrading risk-adjusted log-growth (date-clustered 95% CI).
3. **Loop 3–4 (Free-Tier Audit + Proactive Improvements):** Run `python3 python/tools/free_model_router.py --task review`, resolve any covariance/Kelly/exposure edge cases, and wire any missing unified-pricer ergonomics into `pkg/mlbr` (`0/0/0` `R CMD check`).
4. **Loop 5–6 (Publication, Macro 5-Tier Impact & Full Verification Gate):** Generate 3 Dark Cyber 4-asset figures (5-tier correlation heatmap, portfolio equity & drawdown curves, Shafer E-value trajectories), Study 84 + Lab 84 (`1:1` parity), `ADR-086`, `experiments/registry.json`, `ROADMAP.md`, merge to `main`, and pass `proof_lake.R`, `proof_crosswalks()`, `generate_agent_manifest.R`, and `quarto render site/`.
```
