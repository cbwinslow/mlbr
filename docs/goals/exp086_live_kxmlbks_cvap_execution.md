# `EXP-086` (`Live In-Game KXMLBKS CVAP Abstention & 0–1 K Sticky-Quote Execution Engine`) — `/goal` Prompt

> **Framework:** Follows [`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md) (all 6 loops).
> **Hard Guardrails:** Strictly enforce **`ADR-075`** (`2026 H2` `KXMLBKS` freeze — zero hyperparameter tuning on `2026 H2`; all CVAP fitting/tuning strictly chronological on pre-H2 / `2026 H1` dates only) and **`ADR-021`** (zero raw Kalshi tickers, prices, or orderbook snapshots in `data/processed/exp086_*.parquet` or `site/`).

```markdown
Execute Q-CRISP study **EXP-086 (`Live In-Game KXMLBKS CVAP Abstention & 0–1 K Sticky-Quote Execution Engine`)** in `/mnt/storage/Rprojects/mlbr`, combining our two highest-value validated Tier-5 primitives: `EXP-081`'s `0–1 K` hook-zone sticky-quote underreaction (`+10.41%` ROI in `>=65 P` hook zones) and `mlbr v0.4.6`'s date-clustered Cross-Venn-Abers (`mlbr_cvap_fit()` / `mlbr_cvap_predict()`) + Shafer martingale (`mlbr_evalue_betting_test()`).

1. **Loop 1 (KB Research):** Query `/srv/kb` for conformal abstention in sequential betting, Shafer game-theoretic testing, and limit-order adverse selection (`Foucault`).
2. **Loop 2 (Spec + Build + Full-Pop Benchmark):**
   - Author `specs/86_live_kxmlbks_cvap_execution.md` and `models/86_live_kxmlbks_cvap_execution.R` (`--smoke` and `--full`), reusing `R/live_kprop_research.R` for checkpoints, quotes, and replays (never duplicating logic).
   - Fit 5-fold date-clustered `mlbr_cvap_fit(..., engine_version = "kprop-live-m4")` strictly chronologically on `2026 H1` live `KXMLBKS` checkpoints (`n_cal` strictly `< H2` cutoff; zero H2 peeking).
   - Evaluate nested execution policies on `2026 H1` (rolling OOS) and locked `2026 H2` (single untouched read-only audit per `ADR-075`):
     - `P0_M4_PointEdge`: Baseline `M4` point-edge `NO_Only` (`>= 5%` edge)
     - `P1_HookZone_01K`: `0–1 K` inning + `>= 65 P` hook-zone filter (`EXP-081`)
     - `P2_CVAP_Mean`: `mlbr_cvap_predict(..., bound = "mean", margin = 0.02)`
     - `P3_CVAP_Envelope`: `mlbr_cvap_predict(..., bound = "envelope", margin = 0.02)`
     - `P4_CVAP_HookZone`: Combined `CVAP` abstention + `0–1 K` hook-zone microstructure filter
   - Compute Maker & Taker ROI, fill-adjusted PnL, max drawdown, date-clustered 4,000-rep bootstrap 95% CIs, and **Shafer anytime-valid E-value** (`mlbr_evalue_betting_test()`) with strict `ADR-021` aggregated outputs (`data/processed/exp086_*.parquet`).
   - Pre-Registered Gate: `P4_CVAP_HookZone` or `P2/P3` achieves positive date-clustered 95% CI Maker ROI (`CI lo > 0%`) AND Shafer $E_T > 20$ (`anytime_p < 0.05`) on locked `2026 H2` with lower max drawdown than `P0_M4_PointEdge`.
3. **Loop 3–4 (Free-Tier Audit + Proactive Improvements):** Run `python3 python/tools/free_model_router.py --task review` (or `--task audit`), fix every leakage/slippage/edge-case flaw, and promote any reusable execution-gate helper into `pkg/mlbr` (`0/0/0` `R CMD check`).
4. **Loop 5–6 (Publication, Macro 5-Tier Impact & Full Verification Gate):** Generate 3 Dark Cyber 4-asset figures, Study 83 + Lab 83 (`1:1` parity), `ADR-085`, `experiments/registry.json`, `ROADMAP.md`, merge to `main`, and pass `proof_lake.R`, `proof_crosswalks()`, `generate_agent_manifest.R`, and `quarto render site/`.
```
