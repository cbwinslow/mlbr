# SPEC-61: Multi-Season Historical Moneyline Spine & Rolling-Origin Backtest (`EXP-061`)

- **Experiment ID:** `EXP-061-HIST-MONEYLINE-MULTISEASON`
- **Tier:** Level 4 (Game Simulation Engine)
- **Status:** `VALIDATED` (pre-registered before the full 2016–2025 scoring run; results in §9)
- **Predecessors:** `EXP-014` (unified game model), `EXP-035` (multi-season totals spine), `EXP-039` (v2 real-price Kalshi)
- **Owner surface:** `R/materialize_game_spine_history.R`, `models/61_historical_moneyline_multiseason.R`

---

## 1. Problem Statement

The production full-game moneyline (`models/14` `p_m6_ml`, `models/39` `G2_Refit2425`) trains on **two seasons** (2024–2025, `n = 4,859`) and carries **4–6 features**. On the locked 2025 OOS it scores `Log-Loss = 0.67860` / `AUC = 0.5787` (M3 Log5), and on the 2026 real-price Kalshi test `G2` trails the midpoint by `~50 bps` with `AC2` incremental information failing (`+2.53 bps`, `p = 0.386`, `REJECTED`).

Two structural deficits dominate:
1. **Training window:** Retrosheet exposes `205,264` games (1900–2025); `84,430` from 1990–2025; `37,975` from 2010–2025. Only `4,859` are used.
2. **Statistical power:** A single season has an MDE of `~12.5–13.4 bps`, so most `2–5 bps` claims are unverifiable.

This spec tests whether a **causal, multi-season spine with a richer (but still transparent) feature set** materially improves calibration and discrimination on a well-powered rolling-origin backtest, and whether the gain survives against the incumbent M3 on locked 2025.

### 1.1 Theoretical grounding

- **Home-field advantage / log-5:** Tango, Lichtman & Dolphin, *The Book: Playing the Percentages in Baseball* (2007) — home teams win ~53–54% of games; team strength combines as odds ratios (log-5), motivating a logit link on multiplicative strength.
- **Pythagorean expectation:** Bill James (1980s), `W% ≈ R^k/(R^k+RA^k)` with `k ≈ 1.83` (Pythagenpat refinement by Smyth/Davenport) — used as a prior-season talent estimate that is less noisy than raw W%.
- **Elo:** Elo (1978) as adapted to team sports; `K = 4`, `HFA = 24` are deliberately conservative so a single game cannot dominate a season-long rating.
- **Shrinkage / empirical Bayes:** Efron & Morris (1975); Tango's "reliability" framing — small samples shrink toward league mean (`N0 = 20` team games, `K = 55` IP for FIP).
- **Pitcher evaluation:** FIP (Tango), the fielding-independent baseline; prior-season IP-weighted FIP is a stable predictor of future run prevention (Szymborski/ZiPS and PECOTA both use multi-year pitcher baselines).
- **Calibration-first evaluation:** Gneiting & Raftery (2007) on proper scoring rules — Log-Loss and Brier are strictly proper; a model that is discriminative but miscalibrated is unusable for pricing.

---

## 2. Data Contract

### 2.1 Source tables
| Source | View / artifact | Use |
|---|---|---|
| Retrosheet games | `v_retrosheet_games` | scores, SP retro IDs, park, temp/wind, ump, day/night |
| MLB StatsAPI schedule | `v_mlbmeta_schedule` | regular-season (`game_type='R'`) date bounds per season |
| Chadwick register | `v_chadwick_register` | `key_retro` → `key_mlbam` |
| FanGraphs pitching | `v_fangraphs_pitch` | prior-season FIP, IP, league FIP |
| Park factors | `data/processed/ballpark_factors_2002_2025.parquet` | `pf_runs` |

### 2.2 Regular-season filter (leak-free)
`v_mlbmeta_schedule` gives `min(game_date)`/`max(game_date)` where `game_type='R'` for each season. Postseason always occurs after the last regular-season date, so Retrosheet games are retained iff `game_date ∈ [min_d, max_d]`; All-Star squads (`ALS`, `NLS`) are dropped. This avoids fragile team-code joins and works for all seasons with an mlbmeta schedule (2008+).

### 2.3 Output
`data/features/game_spine_history/season=YYYY/part-0.parquet` (ZSTD), one row per completed regular-season game with `home_win ∈ {0,1}` (ties dropped; 1 tie in 2008–2025).

### 2.4 Explicit DuckDB extraction query

All extraction runs against zero-copy views via `mlbr::lake_duckdb()`. The regular-season bounds and game pull (the two authoritative queries in `R/materialize_game_spine_history.R`):

```sql
-- (a) leak-free regular-season date bounds per season
SELECT CAST(season AS INTEGER) AS season,
       MIN(TRY_CAST(game_date AS DATE)) AS min_d,
       MAX(TRY_CAST(game_date AS DATE)) AS max_d
FROM v_mlbmeta_schedule
WHERE game_type = 'R'
  AND TRY_CAST(season AS INTEGER) BETWEEN 2008 AND 2025
GROUP BY 1 ORDER BY 1;

-- (b) Retrosheet games retained iff inside [min_d, max_d] (excludes postseason)
WITH g AS (
  SELECT GAME_ID                                            AS game_id,
         CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER)             AS season,
         CAST(strptime(SUBSTR(GAME_ID, 4, 8), '%Y%m%d') AS DATE) AS game_date,
         HOME_TEAM_ID AS home_retro, AWAY_TEAM_ID AS away_retro,
         CAST(HOME_SCORE_CT AS INTEGER) AS home_runs,
         CAST(AWAY_SCORE_CT AS INTEGER) AS away_runs,
         PARK_ID AS park_id, BASE4_UMP_ID AS hp_ump,
         HOME_START_PIT_ID AS home_sp, AWAY_START_PIT_ID AS away_sp,
         CAST(TEMP_PARK_CT AS DOUBLE) AS temp_f,
         TRY_CAST(WIND_SPEED_PARK_CT AS DOUBLE) AS wind_speed,
         DAYNIGHT_PARK_CD AS daynight
  FROM v_retrosheet_games
  WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) BETWEEN 2008 AND 2025
    AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
)
SELECT g.*
FROM g
JOIN bounds_df b USING (season)          -- bounds_df written from query (a)
WHERE g.game_date BETWEEN b.min_d AND b.max_d
  AND g.home_retro NOT IN ('ALS', 'NLS')
  AND g.away_retro NOT IN ('ALS', 'NLS')
ORDER BY g.game_date, g.game_id;
```

Crosswalk and pitcher-rating joins use `v_chadwick_register` (`key_retro → key_mlbam`) and `v_fangraphs_pitch` (`Season`, `xMLBAMID`, `IP`, `FIP`), keyed on the *prior* season.

---

## 3. Feature Contract (strictly causal, `d < t`)

| Feature | Definition | Leakage guard |
|---|---|---|
| `home/away_prior_wpct` | prior-season win% | prior season only |
| `home/away_prior_pyth` | prior-season Pythagorean (`R^1.83/(R^1.83+RA^1.83)`) | prior season only |
| `home/away_prior_rs`, `_ra` | prior-season runs scored/allowed per game | prior season only |
| `home/away_wpct_eb` | in-season win%, EB shrunk `(W+10)/(G+20)` | games strictly before |
| `home/away_rd_eb` | in-season run diff/game, EB `(RS-RA)/(G+20)` | games strictly before |
| `home/away_rs_eb`, `_ra_eb` | in-season runs/game, EB toward 4.5 | games strictly before |
| `home/away_sp_fip` | prior-season FIP shrunk `(FIP·IP + lgFIP·55)/(IP+55)` | prior season only |
| `park_pf` | home park run factor (`pf_runs`) | season-level, pre-game |
| `temp_f`, `wind_speed`, `is_day` | game-time environment | pre-game |
| `elo_diff`, `elo_p_home` | pre-game Elo (K=4, HFA=24); updated **after** the game | pre-game state |
| `*_diff` | home − away for the above | derived |

Numeric fallbacks: missing SP → season league FIP; missing prior ratings → 0.5 / 4.5 / 0.0; missing Elo → 1500 (diff 24). Starter FIP resolves for `99.97%` of team-games (13 league-mean fallbacks in 2018); all other coverage is `100%`. `2008` is a burn-in season with league-mean priors.

---

## 4. Hypotheses (pre-registered)

| ID | Hypothesis | Pass criterion |
|---|---|---|
| **H1** | Multi-season causal training beats the constant home-rate baseline | OOS Log-Loss delta < 0 with 95% bootstrap CI excluding 0 |
| **H2** | The spine supports market-adjacent discrimination and calibration | pooled 2016–2025 OOS `AUC ≥ 0.59` **and** calibration slope ∈ [0.90, 1.10] |
| **H3** | The historical GLM beats the incumbent M3 Log5 on locked 2025 | 2025 `LL_glm < LL_M3 = 0.67860` with CI excluding 0 |
| **H4** | XGBoost beats the regularized GLM on identical features | `LL_xgb < LL_glm` |

**Status interpretation:** H1/H2 are the primary claims; H3/H4 are secondary and expected to fail or be inconclusive (single-season MDE ≈ 92 bps vs a ~16 bps gap).

---

## 5. Validation Protocol

### 5.1 Target, loss, and metrics

- **Target:** `y = 1{home_runs > away_runs}` for completed regular-season games (ties dropped).
- **Primary loss:** mean binary Log-Loss, `-(1/n) Σ [y log p + (1-y) log(1-p)]` with `p` clipped to `[1e-7, 1-1e-7]`.
- **Secondary:** Brier `(1/n) Σ (y-p)^2`, ROC AUC (rank-based), accuracy at `p > 0.5`, and calibration via `logit(y) ~ logit(p)` (slope 1 = calibrated, intercept 0 = unbiased).
- **Uncertainty:** 2,000-replicate game-level bootstrap of the per-game Log-Loss delta (bps); `mlbr::gate_mde(n, sd_delta_bps)` for minimum detectable effect; `mlbr::gate_bootstrap()` for paired model comparisons.

### 5.2 Baseline comparisons

| Baseline | Definition | Role |
|---|---|---|
| Constant home rate | `p = mean(y_train)` | floor; a model must beat it |
| Incumbent M3 (Log5) | `models/14` `p_m6_ml` on locked 2025 | production benchmark |
| Market midpoint | 2026 Kalshi midpoint, `EXP-039` | aspirational ceiling |

### 5.3 Protocol

- **Rolling origin:** for `T ∈ {2016,…,2025}`, train on all seasons `< T`, predict season `T` game-by-game using each game's causal features.
- **Models:** `base` (training home-win rate), `glm` (binomial logit, unregularized MLE), `xgb` (300 rounds, depth 3, eta 0.03, subsample 0.8, λ=2).
- **No test-window peeking:** feature set and model families are fixed before the full run.

---

## 6. Acceptance / Decision Rule

- Promote the spine + GLM as the **new multi-season baseline** if H1 **and** H2 pass.
- Do **not** claim the model beats the market or M3 unless H3 passes.
- Treat H4 failure as evidence that the signal is approximately linear (report as a negative result; do not tune XGBoost to force a win).

---

## 7. Known Limitations

1. **Starter in-season form absent** — only prior-season FIP is used; no causal rolling FIP, days-rest, or pitch-count workload.
2. **Bullpen not modeled** — no bullpen fatigue/availability/quality feature (available Silver assets exist for 2018+).
3. **Lineup quality not modeled** — no wOBA/platoon/confirmed-lineup input.
4. **Neutral-site games** inherit the home team's park factor (e.g., 2025 Tokyo series); small effect.
5. **Franchise continuity** keyed by team code; relocations (e.g., MON→WSN) lose one prior-year lookup.
6. **Elo not regressed between seasons** in v1 (carried); season-boundary regression is a v2 candidate.
7. **Single game outcomes are ~40% luck**; single-season comparisons remain underpowered by construction.

---

## 8. Artifacts & Implementation Blueprint

| Purpose | Path |
|---|---|
| Materializer (Silver) | `R/materialize_game_spine_history.R` |
| Spine (Silver) | `data/features/game_spine_history/` |
| Backtest script | `models/61_historical_moneyline_multiseason.R` |
| Metrics | `data/processed/historical_moneyline_backtest_metrics.parquet` |
| Predictions | `data/processed/historical_moneyline_backtest_preds.parquet` |
| Calibration | `data/processed/historical_moneyline_calibration.parquet` |
| Calibration bins | `data/processed/historical_moneyline_calibration_bins.parquet` |
| Season ladder | `data/processed/historical_moneyline_season_ladder.parquet` |
| Figure (PNG/RDS) | `site/assets/exp061_moneyline_calibration.png`, `.rds` |
| Season figure (PNG/RDS/HTML) | `site/assets/exp061_moneyline_season_ladder.{png,rds,html}` |
| Study / Lab | `site/analyses/61_historical_moneyline_multiseason.qmd`, `site/workbooks/lab61_historical_moneyline_multiseason.qmd`, `workbooks/lab61_historical_moneyline_multiseason.R` |
| Registry | `experiments/registry.json` → `EXP-061-HIST-MONEYLINE-MULTISEASON` |

- **Package surface:** the spine is consumed read-only through `mlbr::lake_duckdb()`; no new `pkg/mlbr` exports are required for v1.
- **Promotion path (v2):** once the v2 feature set is validated, expose `mlbr::fit_moneyline_glm()` / `mlbr::predict_moneyline()` so `models/14` and `models/39` can call the multi-season fitter instead of refitting on two seasons.

---

## 9. Results (`--full`, 2016–2025, `n = 22,763`)

| Model | Log-Loss | Brier | AUC | Accuracy | Cal. slope |
|---|---|---|---|---|---|
| Constant home rate | 0.69110 | 0.24898 | 0.5000 | 0.5327 | −0.622 |
| **GLM (logit)** | **0.67724** | **0.24216** | **0.5941** | **0.5718** | **1.0000** |
| XGBoost | 0.6795 | 0.24325 | 0.5870 | 0.5679 | 0.93 |

GLM vs baseline: **−138.63 bps**, 95% bootstrap CI `[−160.33, −117.49]`, MDE `30.54 bps` (effect ≫ MDE).

- **H1: PASS.** −138.6 bps, CI excludes 0.
- **H2: PASS.** AUC `0.5941 ≥ 0.59`; pooled slope `1.0000 ∈ [0.90, 1.10]`.
- **H3: NOT SUPPORTED.** 2025 fold `LL 0.68020` / AUC `0.5738` vs M3 `0.67860` / `0.5787`; gap inside single-season MDE (~92 bps). The 2025 fold's own calibration slope is `0.847`, i.e. the model was under-confident that season — further evidence that single-season comparisons are not decisive.
- **H4: REJECTED.** XGBoost `0.6795 > 0.67724`; signal is approximately linear at this feature set.

---

## 10. Reproduction

```bash
Rscript R/materialize_game_spine_history.R          # rebuild Silver spine (42,197 games)
Rscript models/61_historical_moneyline_multiseason.R --full
```
