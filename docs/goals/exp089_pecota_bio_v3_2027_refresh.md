# `EXP-089` (`PECOTA-Bio v3: Unified Wave 1–3 2027 Player Projections & 12-Team Playoff Bracket Refresh`) — `/goal` Prompt

> **Framework:** Follows [`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md) (all 6 loops).
> **Hard Guardrails:** Strictly enforce **`ADR-021`** (zero raw market tickers/prices in public Gold Parquets or `site/`), **`ADR-068`** (Orthogonal Statcast OAA defense), **`ADR-069`** (temperature scaling for Tier-4 point probabilities), and **`ADR-086`** (`mlbr_vst_fit(..., method = "sqrt")` for right-skewed zero-bounded pitcher rates, never transforming narrow-CV or symmetric differentials).

```markdown
Execute Q-CRISP study **EXP-089 (`PECOTA-Bio v3: Unified Wave 1–3 2027 Player Projections & 12-Team Playoff Bracket Refresh`)** in `/mnt/storage/Rprojects/mlbr`, unifying all validated Wave 1–3 Tier 1–2 upgrades (`EXP-088` `Sqrt_VarCorr` VST, `EXP-083` `SSW` non-Magnus residual, `EXP-080` `Sequencing Entropy+`, `EXP-078` `PECOTA-Bio v2` competing-risk `S1` workload collapse & Hawk-Eye `ISO` power bridge) into Tier 3–4 (`C99 GameSimulator v4.0` + `ADR-069` TempCal) for a refreshed, auditable `2027` MLB projection and 12-team playoff bracket.

1. **Loop 1 (KB Research):** Ground in `/srv/kb` probabilistic forecasting standards (`Walsh 2024` calibration & proper scoring rules, `Gneiting & Raftery 2007` CRPS, PECOTA/ZiPS/Steamer variance-stabilized projection methodology).
2. **Loop 2 (Spec + Build + Full-Pop Benchmark):**
   - Author `specs/89_pecota_bio_v3_2027_refresh.md` and `models/89_pecota_bio_v3_2027_refresh.R` (`--smoke` and `--full`).
   - **Part A (Strict Causal OOS Player Validation, `2022–2026`):** Benchmark `M0 (Marcel + PitchNet v2.1)` vs. `M1 (PECOTA-Bio v3)` on expanding-window Pitcher `FIP` (`mlbr_vst_fit(..., method = "sqrt")` + `SSW` + `Sequencing Entropy+` + `PN21`) and Batter `ISO` (Hawk-Eye bat-tracking bridge), using `4,000`-rep player-clustered bootstrap.
   - **Part B (Locked `2026` 30-Team Pre-Season Win-Total Backtest):** Build strictly causal `2026` rosters (using `<= 2025` data only) and evaluate `M0` vs. `M1` on 30-team Win-Total RMSE, MAE, Spearman $\rho$, 80% PI coverage, and proper **CRPS**.
   - **Part C (`2027` Unified Projections & 10,000-Season 12-Team Playoff Bracket):** Build `2027` 30-team rosters (`2024–2026` data), simulate the `30×30` `C99 GameSimulator v4.0` matchup matrix (regular-season SP1–5 & postseason ace SP1–3), run `10,000` full 162-game seasons + exact MLB 12-team bracket, and compute exact team-by-team deltas vs. `EXP-073`.
   - **Pre-Registered Gate:** `M1 (PECOTA-Bio v3)` improves locked OOS Pitcher `FIP` RMSE over `M0` (95% player-clustered bootstrap CI `< 0`, `|mean_bias| < 0.05` runs) without degrading Batter `ISO` RMSE or `2026` 30-team Win-Total CRPS.
3. **Loop 3–4 (Free-Tier Audit + Proactive Improvements):** Run `python3 python/tools/free_model_router.py --task audit` (and/or independent read-only subagent), fix any leakage, calibration, or weight-alignment issues, and re-run `--full`.
4. **Loop 5–6 (Publication, Macro 5-Tier Impact & Full Verification Gate):** Generate 3 Dark Cyber 4-asset figures (`fig_89_*`), Gold ZSTD Parquets, Study 86 + Lab 86 (`1:1` parity), `ADR-089`, `experiments/registry.json`, and verify via `proof_lake.R`, `proof_crosswalks()`, `generate_agent_manifest.R`, and `quarto render site/`.
```
