# Game-Winner (Moneyline) Model Assessment — `mlbr`

- **Assessment date:** 2026-12-09
- **Audience:** Another AI agent (or engineer) taking over the moneyline forecasting track.
- **Scope:** Full-game MLB moneyline (`home_win`) only. Player projections, K-props, totals, and F5 are referenced only as inputs or adjacent evidence.
- **Canonical host:** `cbwdellr720` at `/mnt/storage/Rprojects/mlbr`. All paths below are relative to that root.
- **Question being answered:** *Where does the project actually stand, how close is it to a model that accurately picks MLB game winners, and what is required to close the gap?*

---

## 0. TL;DR (Machine-Readable Summary)

```yaml
game_winner_status:
  headline: "A well-governed research platform with a thin, weakly-discriminating GLM. It is ~90% of the way to a solid BASELINE and ~40-50% of the way to a genuinely predictive model."
  best_full_game_model: "G2_v2_DynRD_Refit2425 (4-6 feature GLM meta-stack)"
  best_2026_market_benchmark:
    n_contracts: 2342          # locked Kalshi test window Jul 1+, 2026
    model_logloss: 0.67674
    kalshi_q_logloss: 0.67174
    gap_bps: 50
  best_2025_locked_oos:
    n_games: 2430
    M3_log5_logloss: 0.67860
    M3_log5_auc: 0.5787
    accuracy: 0.5642
    home_win_base_rate: 0.543
  key_finding: "Model is statistically indistinguishable from 'always pick home' and adds ~zero incremental information over the Kalshi midprice (AC2 = +2.53 bps, p = 0.386)."
  dominant_bottleneck: "Training window is 2 seasons (4,859 games). ~84,430 Retrosheet games exist 1990-2025 with SP/lineup/ump/weather."
  feature_count_in_production_model: "4 (base) to 6 (with causal RD + lineup wOBA)"
  validation_infrastructure: "STRONG (promotion/bootstrap/MDE gates, locked chronological splits, 243+ tests)"
  deploy_readiness: "PARTIAL (hardcoded 2026 paths, no daily refresh, stale schedule)"
  verdict: "Not yet profitable vs. market. Promising foundation; needs multi-season training + richer features + modern estimator before it can beat the closing line."
```

---

## 1. Executive Summary

The `mlbr` platform is **an exceptionally well-engineered research and validation harness wrapped around a model that is still, statistically, a slightly-better-than-coin-flip baseline.** That is the single most important thing to understand.

On the one hand, the supporting machinery is genuinely production-grade:
- Locked chronological train/OOS splits, so results are trustworthy.
- A pre-registered promotion gate (`mlbr::gate_promotion()`), bootstrap CIs (`gate_bootstrap()`), and a minimum-detectable-effect calculator (`gate_mde()`).
- 243+ `testthat` tests, a 30/30-passing `proof_lake.R` data-integrity suite (verified again during this assessment: `exit=0`, 30/30), and a curated 59-experiment registry.
- A medallion data lake (Bronze `data/raw`, Silver `data/features`, Gold `data/processed`) with 205k Retrosheet games, 14.6M Statcast pitches, and FanGraphs/Lahman history back to 1871/1901.

On the other hand, the actual **moneyline model** is a 4-to-6-feature generalized linear model (GLM) meta-stack trained on **two seasons** (2024–2025, `n = 4,859` games). It:
- Scores **2025 locked-OOS Log-Loss `0.67860`, AUC `0.5787`, accuracy `56.4%`** against a home-win base rate of `54.3%`.
- Trails the Kalshi closing midprice by **~50 bps of Log-Loss** (`0.67674` vs `0.67174` on the 2026 locked test window).
- Adds **no measurable incremental information** over the market: the `AC2` incremental-LL test is `+2.53 bps` with a 95% CI of `[-7.52, +11.48]` and `p = 0.386`; `EXP-039` is logged `REJECTED`.

**The gap is not the harness. The gap is (a) how little history the model trains on, (b) how few features it uses relative to the silver/gold tier assets already built, and (c) the absence of any modern estimator (GBM, hierarchical/Bayesian shrinkage, Elo, or neural net) at the game level.**

The project is roughly **90% of the way to an excellent baseline** and **~40–50% of the way to a genuinely predictive, market-competitive model.** Closing the remaining gap is mostly *data and modeling work*, not infrastructure work.

---

## 2. Where It Stands: Performance vs. Baselines and the Market

### 2.1 Full-game backtest, 2024 vs 2025 (locked chronological)

Source: `data/processed/game_simulation_backtest_2024_2025.parquet`.

| Season | n | Model | Log-Loss | Brier | AUC | Accuracy |
|---|---:|---|---:|---:|---:|---:|
| 2024 | 2,429 | B2 (baseline) | 0.68485 | 0.24590 | 0.5695 | — |
| 2024 | 2,429 | M3 (Log5) | 0.68270 | 0.24486 | 0.5789 | — |
| 2024 | 2,429 | M4 (Markov sim) | 0.68238 | 0.24467 | 0.5822 | — |
| 2025 | 2,430 | B2 (baseline) | 0.67992 | 0.24350 | 0.5740 | 0.5646 |
| 2025 | 2,430 | **M3 (Log5)** | **0.67860** | **0.24287** | **0.5787** | **0.5642** |
| 2025 | 2,430 | M4 (Markov sim) | 0.68211 | 0.24454 | 0.5702 | 0.5588 |
| Both | 4,859 | B2 | 0.68238 | 0.24470 | 0.5714 | — |
| Both | 4,859 | M3 | 0.68065 | 0.24387 | 0.5786 | — |
| Both | 4,859 | M4 | 0.68225 | 0.24460 | 0.5761 | — |

**Interpretation.** M3 (Log5, prior-year Pythagorean + SP FIP + team offense/bullpen + park) is the best single model, and it barely edges the naive baseline `B2`. The Markov simulator (M4) is *worse* than M3 despite being far more complex — a classic sign that the extra structure is not yet fed the right inputs and that the true signal ceiling in a single season is low.

### 2.2 2026 live-market benchmark (Kalshi `KXMLBGAME`)

The decisive test is the **2026 real-price benchmark** (`EXP-039`, `SPEC-39`, `ADR-037`), scored on the locked `Jul 1+` test window (`n = 2,342` contracts, 105 dates):

| Model | n | Log-Loss | Notes |
|---|---:|---:|---|
| Kalshi midpoint `q` | 2,342 | **0.67174** | The market benchmark to beat |
| `G0_v1` (frozen 2024) | 2,342 | 0.681 | Original |
| `G1_Frozen2024` | 2,342 | 0.678 | + causal in-season run diff |
| **`G2_Refit2425`** | 2,342 | **0.67674** | Rolling 2024–2025 refit — best model |

The v2 upgrade (causal Team Run Differential + rolling 2024–2025 refit) cut the gap to the market **from `+91 bps` to `+50 bps`** — real progress, but still a loss.

An independent recomputation during this assessment on the **961 games** where a Kalshi midpoint and a model prediction both exist (prices only, not contracts) confirms the same story:

| Predictor | Log-Loss | Brier | AUC | Accuracy |
|---|---:|---:|---:|---:|
| Market midpoint `q` | **0.67252** | **0.23992** | **0.6125** | **0.5879** |
| `M3` (Log5) | 0.67831 | 0.24273 | 0.5919 | 0.5578 |
| `M6_v1` (p_m6_ml) | 0.67989 | 0.24348 | 0.5868 | 0.5630 |
| `M4` (Markov) | 0.68260 | 0.24480 | 0.5773 | 0.5494 |

The market's **AUC `0.6125`** vs. the best model's **`0.5919`** is the cleanest single-number statement of the gap: the market ranks games meaningfully better.

### 2.3 Statistical significance of the gap (date-clustered bootstrap, 3,000 reps)

Model Log-Loss minus market Log-Loss, in basis points (positive = model worse):

| Model | ΔAUC (market − model) | 95% CI | ΔLL bps (model − market) | 95% CI |
|---|---:|---|---:|---|
| `M6_v1` | +0.0257 | [-0.0023, +0.0543] | +73.69 | [-7.03, +151.3] |
| `M3` | +0.0206 | [-0.0079, +0.0489] | +57.91 | [-20.33, +134.1] |
| `M4` | +0.0352 | [+0.0033, +0.0640] | +100.79 | [+15.85, +177.2] |

**Caution:** the CIs are wide and cross zero for M3/M6 on the 961-game subsample. The *honest* read is: **we cannot yet prove the model is worse than the market on this slice, but we also cannot prove it is better, and the point estimate is clearly on the wrong side.** The pre-registered `AC2` test on the full 2,342-contract window already resolved this as `REJECTED`.

### 2.4 Is the model better than "always pick home"?

No, essentially not. 2025 accuracy `56.4%` vs. home-win base rate `54.3%`. On 2025 predictions, the mean "Bayes accuracy" `mean(max(p, 1-p))` is **`0.5718`** while actual accuracy is only slightly higher. The model logit spread is small (std `0.365`), and the decile calibration is non-monotone in the middle:

| Predicted band | n | Mean pred | Actual home-win |
|---|---:|---:|---:|
| < 40% | 209 | 0.356 | 0.392 |
| 40–45% | 299 | 0.427 | 0.448 |
| 45–50% | 457 | 0.477 | 0.538 |
| 50–55% | 579 | 0.526 | 0.591 |
| 55–60% | 468 | 0.574 | 0.511 |
| 60%+ | 418 | 0.650 | 0.660 |

The 55–60% band actually predicts *worse* than the 50–55% band. That is the fingerprint of a model with almost no discriminating signal in the middle of the distribution.

---

## 3. What the Model Actually Is (Architecture)

The production moneyline is **not** a standalone trained classifier. It is a **stacked GLM** built from a family of "M" sub-models:

- **B2** — naive baseline (home-field constant / team prior).
- **M3 (Log5)** — the workhorse. Inputs: prior-year team Pythagorean win% (shrunk 50% toward .500), starting-pitcher FIP, team offense (runs/game), bullpen strength, park HR/BABIP factors. Produces a Log5-style home win probability.
- **M4** — a 24-base-out Markov game simulator. Structurally rich but currently *worse* than M3 (Brier `0.24460`, LL `0.68225`, AUC `0.5761`, calibration slope `0.971`).
- **M6 / M7a / M7b** — the "ML" meta-stack that combines M3/M4 with causal in-season team run differential (`rd_diff_inf`, empirical-Bayes `N0 = 20`), bullpen fatigue advantage (`bp_fatigue_adv_home`), SP IVB slot difference (`sp_ivb_slot_diff`), and lineup wOBA difference (`lineup_woba_diff`).

The actual fitted form (from `models/14_unified_pro_game_f5_totals_bracket.R`, ~lines 368–380):

```
home_win ~ lp_m3 + lp_m4 + sp_ivb_slot_diff + bp_fatigue_adv_home
           (+ rd_diff_inf + lineup_woba_diff)   # v2 additions
```

**That is 4–6 features.** In a domain where the market uses dozens. This is the core architectural limitation, and it caps how much the model can possibly learn.

### Key architectural facts
- **Calibration:** 2025 calibration slope is `0.79` (M7b) to `0.91` (M6) — the model is somewhat over-dispersed/overconfident and would improve modestly under shrinkage (`b → 1`).
- **Refit cadence:** rolling 2024–2025 refit (`G2`) beats frozen 2024 (`G1`) — temporal decay is real, but the refit window is tiny.
- **No modern estimator at game level:** There is **no** gradient-boosted tree, random forest, hierarchical/Bayesian multi-level model, Elo/Glicko rating, or neural game model trained on `home_win`. The only GBM/RF in the repo is in `R/model.R` and it is a *player next-season OPS* experiment, not a game model.

---

## 4. Feature Coverage Gap (The Biggest Lever)

The lake already contains far more signal than the model consumes. The following assets exist as Silver/Gold parquet but are **not wired into the moneyline GLM**:

| Domain | Artifact | Status in moneyline |
|---|---|---|
| True-talent pitcher projections | `data/processed/pitcher_projections_true_talent.parquet` (Stuff+, Loc+, Pitch+, tunnel, SIERA, aging) | Only FIP/IVB used |
| True-talent batter projections | `data/processed/batter_projections_true_talent.parquet` | Only lineup wOBA |
| Team BaseRuns / Pythagenpat | `data/processed/team_baseruns_pythagenpat_2002_2025.parquet` | Prior-year Pythagorean only |
| Park factors | `data/processed/ballpark_factors_2002_2025.parquet` | HR/BABIP subset |
| Weather + umpire | `data/processed/game_weather_umpire_environment_2015_2025.parquet` | **Unused** |
| Bullpen fatigue | `data/processed/team_bullpen_fatigue_daily_2018_2025.parquet` | Only `bp_fatigue_adv_home` |
| Catcher framing (CSAA) | `data/processed/catcher_framing_csaa_2021_2025.parquet` | **Unused** |
| Defense OAA/DRS/UZR | `data/processed/defense_baserunning_eda_2002_2025.parquet` | **Unused** |
| Platoon / TTO | `data/processed/starter_tto_platoon_2020_2026.parquet` | **Unused** |
| Rest / travel / IL | `data/processed/rest_travel_oos_ablation_2024_2025.parquet`, `team_travel_jetlag_2015_2025.parquet` | **Unused** |
| Daily lineups + platoon | `data/processed/daily_lineups_platoon_2024_2025.parquet` | Only wOBA diff |
| Pitch-level Stuff+/Seq+ | `data/processed/pitcher_stuff_plus.parquet`, PitchNet+ leaderboards | Not at game level |
| Bat tracking / pull-air xHR | EXP-011/024 assets | **Unused** |

**Why this matters.** The model bets on ~5 numbers. The market prices in weather, umpire tendencies, bullpen availability, framing, defensive quality, rest/travel, platoon matchups, and lineup news. Every unused row above is signal the model cannot see.

### Feature-count reality check
A credible modern MLB game model typically uses **30–150 engineered features** (team ratings, SP true talent, bullpen state, lineup quality, park, weather, umpire, rest, defense, framing, base-running, recent form). The `mlbr` production stack uses **4–6**. This is the single clearest explanation for the AUC gap (`0.59` vs `0.61`).

---

## 5. Training-Data Utilization Gap (The Second Biggest Lever)

The model trains on **2024–2025 only (`n = 4,859` games)**. The lake holds vastly more:

| Window | Retrosheet games available |
|---|---:|
| 1900–2025 (total) | 205,264 |
| 1990–2025 | **84,430** |
| 2000–2025 | 62,598 |
| 2010–2025 | 37,975 |
| 2015–2025 | 25,643 |
| 2024–2025 (currently used) | 4,951 |

Games-per-decade (from `data/raw/retrosheet/games-*.parquet`): 1900s `2,493`; 1910s `13,168`; 1920s `11,913`; 1930s `12,781`; 1940s `11,962`; 1950s `12,038`; 1960s `16,001`; 1970s `19,955`; 1980s `20,523`; 1990s `21,832`; 2000s `24,623`; 2010s `24,663`; 2020s `13,312`.

Crucially, Retrosheet `games-YYYY.parquet` already carries the fields a game model needs: starting pitchers (`HOME_START_PIT_ID`, `AWAY_START_PIT_ID`), full lineups (`AWAY_LINEUP1_BAT_ID` …), umpires (`BASE4_UMP_ID`), park, temperature, wind direction/speed, day/night, and attendance. Per the handoff, **lineups/SP/ump/weather are ~complete for 1908+**.

Statcast adds pitch-level truth for 2008–2026 (~2,429 regular-season games/year). FanGraphs covers 1901–2025; Lahman covers 1871–2025.

**Implication:** the model could train on **80k+ games instead of 5k** — roughly a **17× increase** in effective sample — without touching a single new data source. It only needs a historical game-spine builder that joins Retrosheet decisions to era-appropriate team/park/pitcher ratings. `models/35_totals_multiseason_stability.R` (which already queries `v_retrosheet_games`) is the template.

**Caveat (important):** Retrosheet seasons include postseason (e.g., 2024 has `2,473` games vs `2,430` regular). Always filter to regular season (`game_type = 'R'`) via `v_mlbmeta_schedule`, and be careful with era drift (DH, dead-ball, expansion, 2020 short season).

---

## 6. Validation & Statistical Power

### 6.1 What is strong
- **Locked chronological splits** — no temporal leakage in the headline benchmarks.
- **Pre-registered gates** — `mlbr::gate_promotion()` enforces an MDE pre-check, a training screen, and an OOS gate; `gate_bootstrap()` and `gate_mde()` supply honest CIs and power.
- **Rejection discipline** — `EXP-039` was rejected despite a favorable point estimate, because `AC1/AC2/AC3` failed. This is exactly right.
- **Data proofs** — `proof_lake.R` passes **30/30** (re-verified 2026-12-09, `exit=0`).

### 6.2 The power problem (the hidden trap)
`EXP-036` measured the **minimum detectable effect at `12.5–13.4 bps`** for a single season. Most "improvements" the project has chased are `2–5 bps` — **inside the noise floor**. Consequences:
- A one-season test (2,430 games) **cannot** distinguish a good model from a great one, or even reliably rank two similar models.
- Many `REJECTED` verdicts are really "underpowered," not "disproven."
- Any roadmap item claiming a `2–5 bps` gain must either aggregate multiple seasons OOS or be treated as unverifiable.

**Action implied:** the training-set expansion (§5) does double duty — more training data *and* more OOS seasons for power. A 5-season rolling-origin backtest (~12k OOS games) cuts the MDE roughly in half.

---

## 7. Data-Quality & Leakage Risks

These are active risks that must be fixed before scaling up:

1. **PitchNet Silver in-sample leakage** — `2020–2024` is in-sample and `2025` was used for epoch selection. Any game feature derived from PitchNet must be validated on a holdout beyond 2025, or regenerated causally.
2. **Pitcher/batter projection leakage** — the true-talent files include `actual_*` columns alongside `proj_*`. Only `proj_*` (and `b1/b2/b3/m4_*` priors) are causal; joining `actual_*` would leak the future.
3. **Retrosheet postseason contamination** — 2024 has 2,473 games vs 2,430 regular-season; must filter `game_type = 'R'`.
4. **FanGraphs team aggregation** — FanGraphs files are player-level; the clean team-total source is Lahman `Teams.parquet` (`BPF`, `PPF`). Mixing them silently double-counts or misses players.
5. **Lineup slot drift** — `live_survival_features.R:762` counts inning-ending caught-stealings/pickoffs as plate appearances; `live_telemetry_ingest.R:165` drops zero-pitch IBBs. Result: next-three-batters wrong in `6.2%` of training-path and `4.8%` of live-path checkpoints. **Confirmed, not fixed.**
6. **Hardcoded 2026 paths** in the live daemon and stale `schedule-2026.parquet`; `live_pitch_timestamps` is missing 18 games.
7. **Spring/postseason rows** slip into some feature tables — must be excluded from any game model.

None of these invalidate the headline backtest (which is clean), but each is a landmine for the next modeling round.

---

## 8. Operational / Deployment Readiness

| Capability | State | Evidence |
|---|---|---|
| Deterministic data proofs | ✅ 30/30 | `R/proof_lake.R`, `exit=0` |
| Unit test suite | ✅ 243+ tests | `pkg/mlbr/tests` |
| Promotion/bootstrap/MDE gates | ✅ exported | `pkg/mlbr/R/model_gates.R` |
| Locked chronological splits | ✅ | specs + backtest parquets |
| Daily projection refresh | ❌ none | no scheduler for game model |
| Live daemon path robustness | ⚠️ hardcoded | 2026 schedule/pitch paths |
| Schedule freshness | ⚠️ stale | static `schedule-2026.parquet` |
| Bench vs. real market | ✅ wired | `market_benchmark_*` parquets |
| Reproducible figures (4-asset) | ✅ standard | `.png`/`.rds`/`.parquet`/`.html` |

**Bottom line:** research readiness is excellent; *production* readiness for "predict today's slate and price it" is partial. The model can be benchmarked, but it is not yet a reliable daily engine (stale schedule, hardcoded paths, no refresh loop).

---

## 9. What "Accurate" Should Mean (Realistic Targets)

Single MLB game outcomes are ~40% luck. No model — including the sharpest sportsbooks — exceeds roughly these levels. Use these as the honest targets:

| Metric | Naive baseline | Current `mlbr` | Realistic "good" target | World-class / market |
|---|---|---|---|---|
| Log-Loss | ~0.683 | 0.6786 (2025) / 0.6767 (2026) | ≤ 0.675 | ~0.672 |
| Brier | ~0.245 | 0.2429 / — | ≤ 0.242 | ~0.240 |
| AUC | 0.50 | 0.579 / 0.59 | ≥ 0.60 | 0.61–0.62 |
| Accuracy | 54.3% (home) | 56.4% | ≥ 57.5% | 57–58% |
| Incremental info over market (AC2) | — | **fails** | positive & CI excludes 0 | positive |

**Key reframing.** "Accurate" should **not** mean "picks the winner >60% of the time." It should mean:
- **Calibrated**: predicted probabilities match observed frequencies (slope ≈ 1.0, intercept ≈ 0).
- **Discriminating**: AUC ≥ 0.60 (the practical ceiling for single games).
- **Incrementally informative**: beats or adds to the closing line (`AC2 > 0` with CI excluding 0), which is the only test that matters for betting.
- **Profitable after fees**: flat-stake ROI > 0 after Kalshi taker fees — the ultimate test, currently negative (`-3.63%` for v1).

An accuracy of ~57–58% is *good*. Anything claiming 65%+ on single games is almost certainly leaking or overfitting.

---

## 10. Distance-to-Working-Predictor Scorecard

| Dimension | Weight | Current | Gap | Reading |
|---|---:|---:|---:|---|
| Data availability | 15% | 95% | 5% | ✅ 205k games, 14.6M pitches on hand |
| Feature richness | 20% | 35% | 65% | ❌ 4–6 features vs 30–150 needed |
| Training-sample size | 20% | 15% | 85% | ❌ 2 seasons vs 30+ available |
| Model class | 15% | 20% | 80% | ❌ GLM only; no GBM/hierarchical/Elo |
| Validation rigor | 15% | 95% | 5% | ✅ gates, locked splits, MDE |
| Calibration | 5% | 60% | 40% | ⚠️ slope 0.79–0.91 |
| Market-competitiveness | 10% | 25% | 75% | ❌ trails by ~50 bps, AC2 fails |
| **Weighted total** | 100% | **~52%** | **~48%** | **Halfway to a genuinely predictive model** |

This matches the TL;DR: **~90% of the way to a great baseline, ~40–50% of the way to a model that beats the market.**

---

## 11. Prioritized Roadmap (P0 → P2)

Each item has an explicit acceptance gate. **All claims must route through `mlbr::gate_promotion()` on a locked chronological split, with `gate_mde()` power pre-check.**

### P0 — Do these first (highest leverage, lowest risk)

**P0-1. Build a historical game spine (1908/1990–2025).**
- Join `data/raw/retrosheet/games-*.parquet` (regular season only) → team/park/pitcher ratings by era → `home_win`.
- Template: `models/35_totals_multiseason_stability.R` (uses `v_retrosheet_games`).
- **Gate:** train on ≤2020, validate 2021–2024, locked-test 2025. Expect LL to drop from `0.6786` toward `≤0.675`; AUC toward `≥0.59`.
- **Why first:** it multiplies effective sample ~17× and increases OOS power simultaneously.
- **Status (2026-12-09): DONE as `EXP-061`/`ADR-060`.** 42,197-game 2008–2025 spine; pooled 2016–2025 OOS `LL 0.67724`, AUC `0.5941`, cal slope `1.000` (`-138.6` bps vs baseline, MDE `30.5` bps). See the appendix.

**P0-2. Wire the already-built Silver/Gold features into the game model.**
- Add weather (`temp_f`, `wind_speed_mph`, `wind_dir_cd`), umpire run environment, bullpen fatigue state, catcher CSAA, defense OAA/DRS, rest/travel, platoon splits.
- **Gate:** incremental AUC ≥ +0.005 and `AC2 > 0` vs. the current GLM, CI excluding 0.
- **Why first:** zero new data acquisition — the parquets exist.

**P0-3. Replace the thin GLM with a regularized modern estimator.**
- Fit LightGBM/XGBoost (binary logloss) and a hierarchical/Bayesian shrinkage model; compare against the GLM under identical features.
- **Gate:** OOS Log-Loss improvement > MDE (`~12.5 bps` single-season, lower with multi-season) and calibration slope in `[0.9, 1.1]`.
- **Why first:** modern estimators exploit interactions (e.g., park × pitcher handedness) the GLM cannot.
- **Status (2026-12-09): partially answered by `EXP-061`.** XGBoost on identical features **lost** to the GLM (`LL 0.6795` vs `0.67724`, AUC `0.5870` vs `0.5941`, cal slope `0.93` vs `1.000`). At the current feature set the signal is approximately linear, so P0-3 should now be read as "add regularization/splines and interaction terms to the linear model", not "swap in trees". Re-test trees only after P0-2 adds genuinely non-linear features (park × handedness, bullpen × lineup).

**P0-4. Fix the confirmed lineup-slot drift and leakage.**
- Exclude baserunning `pa_event_type`s before slot assignment; emit zero-pitch IBBs as PA-level rows; regenerate PitchNet features causally.
- **Gate:** next-three-batter accuracy ≥ 97% on 2026; no `actual_*` columns in any model join.

### P1 — Next wave

**P1-1. Rolling-origin multi-season backtest.** 5 seasons OOS (2021–2025) → cut MDE ~50%, enable credible 2–5 bps claims.
**P1-2. Elo/Glicko team rating** as a feature (and standalone benchmark) — cheap, strong, well-understood.
**P1-3. Bullpen availability model** — project which arms are actually available today (not just fatigue).
**P1-4. Lineup-news ingestion** — confirmed starters/late scratches at `t0−4h..2h` (EXP-043 showed this reprices).
**P1-5. Calibration layer** — isotonic or Platt on OOS, refit monthly; target slope `1.0`.

### P2 — Longer horizon

**P2-1. Neural / sequence game model** using Statcast pitch sequences (PitchNet+ already partially built).
**P2-2. Joint ML + totals + F5 copula** for correlated-slate pricing (already scaffolded in `models/18`).
**P2-3. Live in-game model** (frontier per handoff: `KXMLBKS` live pricing).
**P2-4. Automated daily projection refresh** + schedule freshness loop.

### Expected cumulative effect (honest, gated)
| Stage | Expected 2025 OOS LL | Expected AUC |
|---|---:|---:|
| Current | 0.6786 | 0.579 |
| + P0-1 (multi-season) | 0.674–0.676 | 0.59–0.60 |
| + P0-2 (rich features) | 0.672–0.674 | 0.60–0.61 |
| + P0-3 (modern estimator) | 0.671–0.673 | 0.60–0.62 |
| + P1 (calibration/Elo) | **0.670–0.672** | **0.61–0.62** |

That would put the model *at or near* the current Kalshi midprice — the realistic definition of "working."

---

## 12. Reference Artifacts & Reproduction Commands

### Headline artifacts
| Purpose | Path |
|---|---|
| 2024/2025 full-game backtest | `data/processed/game_simulation_backtest_2024_2025.parquet` |
| M3/M4/baseline metrics | `data/processed/game_simulator_benchmark_metrics.parquet` |
| 2024-train / 2025-OOS calibration | `data/processed/market_oos_model_calibration.parquet` |
| 2026 Kalshi model-vs-market | `data/processed/market_benchmark_game_preds_2026.parquet` |
| 2026 market gate (contracts) | `data/processed/market_benchmark_gate_2026.parquet` |
| 2025 per-game predictions | `data/processed/slate_v2_ml_preds_2025.parquet` |
| v2 incremental-information audit | `data/processed/ml_v2_kalshi_2026_info_audit.parquet` |
| Game feature spine (4,859 rows) | `data/processed/unified_pro_game_f5_totals_2024_2025.parquet` |
| Registry (59 experiments) | `experiments/registry.json`, `experiments/README.md` |
| Current-state handoff | `CLAUDE_HANDOFF.md` |
| Decision records | `DECISIONS.md` (ADR-001…058) |

### Key code
| Purpose | Path |
|---|---|
| ML/F5/totals GLM stack | `models/14_unified_pro_game_f5_totals_bracket.R` (~368–380) |
| Best ML v2 + market gate | `models/39_ml_v2_real_price_kalshi_2026.R` |
| Multi-season causal spine template | `models/35_totals_multiseason_stability.R` |
| Monte Carlo simulator (M3/M4) | `models/09_game_monte_carlo_simulator.R` |
| Promotion/bootstrap/MDE gates | `pkg/mlbr/R/model_gates.R` |
| Data proofs | `R/proof_lake.R` |
| Market spec | `specs/25_market_benchmark_2026.md`, `specs/39_ml_v2_real_price_kalshi_2026.md` |

### Reproduction snippets

**Recompute the 2024/2025 backtest table:**
```python
import duckdb
con = duckdb.connect()
print(con.sql("""
  select season, count(*) n,
    avg(-(home_win*ln(p_b2)+(1-home_win)*ln(1-p_b2))) ll_b2,
    avg(-(home_win*ln(p_m3)+(1-home_win)*ln(1-p_m3))) ll_m3,
    avg(-(home_win*ln(p_m4)+(1-home_win)*ln(1-p_m4))) ll_m4
  from 'data/processed/game_simulation_backtest_2024_2025.parquet'
  group by 1 order by 1
""").fetchall())
```

**Recompute the 2026 market benchmark (961 matched games):** see the `market_benchmark_gate_2026.parquet` + `market_benchmark_game_preds_2026.parquet` join pattern used in §2.2; join `data/raw/markets_history/kalshi/kalshi_market/series=KXMLBGAME/*.parquet` for `result`, take `(bid+ask)/2` as `q`, and compare to `p_m6_ml`/`p_m3`/`p_m4`.

**Verify the lake is sane before any modeling:**
```bash
Rscript R/proof_lake.R          # expect 30/30, exit 0
Rscript R/generate_agent_manifest.R
```

**Guarded experiment submission:**
```r
mlbr::gate_promotion(
  oos_incumbent = ll_current, oos_challenger = ll_new,
  mde_bps = 12.5, target_delta_bps = 20,
  challenger_aic = aic_new, incumbent_aic = aic_current
)
```

---

## 13. Concrete Recommendations

1. **Build the 1908/1990–2025 historical game spine first (P0-1).** This is the highest-leverage change: ~17× more training data with no new acquisition. It also fixes the statistical-power problem.
2. **Wire the existing Silver/Gold features (weather, umpire, bullpen, framing, defense, rest/travel) into the game model (P0-2).** The data already exists; the model just can't see it.
3. **Move from GLM to a regularized modern estimator — LightGBM/XGBoost plus hierarchical/Bayesian shrinkage (P0-3).** Compare apples-to-apples on identical features.
4. **Fix the confirmed lineup-slot drift and PitchNet leakage before trusting any next-gen feature (P0-4).**
5. **Run a 5-season rolling-origin backtest (P1-1).** Do not claim 2–5 bps gains on a single season; the MDE is ~12.5 bps.
6. **Reframe success as calibration + incremental information over the closing line, not raw accuracy.**
7. **Keep the pre-registered gate discipline.** It is the project's greatest asset — do not bypass it to show improvement.

## 14. Pros & Cons

### Pros of the current approach
- **Trustworthy validation.** Locked splits, promotion/bootstrap/MDE gates, 243+ tests, 30/30 data proofs. Most projects do not have this.
- **Rich, unused data.** 205k games and 14.6M pitches mean the raw material for a step-change already exists.
- **Disciplined rejection.** `EXP-039` was correctly rejected despite a favorable point estimate.
- **Reproducibility.** 4-asset figure standard and named parquet artifacts make every claim auditable.
- **Honest baselines.** M3 vs. B2 vs. M4 are all reported, so the true signal ceiling is visible.

### Cons of the current approach
- **The model is too thin.** 4–6 features cannot compete with a market pricing dozens of factors.
- **The training window is too small.** Two seasons is nowhere near the 30+ available.
- **No modern estimator at game level.** Pure GLM leaves interaction effects on the table.
- **Statistical power is undercut.** Single-season tests cannot resolve 2–5 bps differences, yet many experiments chase exactly that.
- **Calibration is off.** Slope 0.79–0.91 means the model is overconfident.
- **Not operationally ready.** Hardcoded paths, stale schedule, no daily refresh, missing games in live telemetry.
- **Leakage landmines.** PitchNet in-sample window, `actual_*` columns, postseason contamination, lineup-slot bugs.

## 15. Ways to Improve (and Next Steps)

**Next 30 days**
1. Ship the historical spine (P0-1) and rerun the 2025 locked test. Record the LL/AUC delta through `gate_promotion()`.
2. Join weather + umpire + bullpen features (P0-2); measure incremental AUC and `AC2`.
3. Fix lineup-slot drift and PitchNet causality (P0-4); add regression tests asserting ≥97% slot accuracy.

**Next 90 days**
4. Stand up the LightGBM/hierarchical challenger (P0-3) and a 5-season rolling-origin harness (P1-1).
5. Add Elo/Glicko as both a feature and a standalone benchmark (P1-2).
6. Build a monthly calibration refit targeting slope `1.0` (P1-5).

**Ongoing**
- **Guardrail:** every claimed gain ≥ MDE and CI excludes zero, else mark `UNDERPOWERED`, not `VALIDATED`.
- **Coverage discipline:** never join `actual_*`; always filter `game_type='R'`; validate any PitchNet feature on a post-2025 holdout.
- **Deployment:** replace hardcoded 2026 paths with `mlbr::default_lake()` + a schedule-freshness check; add a daily projection loop.
- **Benchmark:** report model-vs-market Log-Loss, AUC, and `AC2` on every release — market competitiveness is the only definition of "accurate" that pays.

**Definition of done.** The model is "working" when, on a multi-season locked backtest, it achieves **Log-Loss ≤ 0.672, AUC ≥ 0.61, calibration slope ∈ [0.95, 1.05], and `AC2 > 0` with a CI excluding zero** — i.e., it matches or beats the closing line and survives fees.

---

## Appendix: Post-Assessment Progress (same day, `EXP-061` / `ADR-060`)

Immediately after this assessment, P0-1 (historical game spine) was implemented and validated:

- **Silver materializer:** `R/materialize_game_spine_history.R` → `data/features/game_spine_history/`, **42,197 regular-season games (2008–2025)** with a strictly causal contract (prior-season team/Pythagorean/SP-FIP, in-season EB team rates `d<t`, park, weather, pre-game Elo).
- **Rolling-origin backtest:** `models/61_historical_moneyline_multiseason.R` (`2016–2025`, `n=22,763`). Pooled OOS **GLM `LL 0.67724` / `Brier 0.24216` / `AUC 0.5941` / accuracy `0.5718` / calibration slope `1.0000`**, versus baseline `0.69110` (`-138.63 bps`, CI `[-160.33, -117.49]`, MDE `30.54 bps`).
- **XGBoost lost** (`≈0.6793`) → the signal is approximately linear at this feature set.
- **Honest boundary:** on locked 2025 the GLM (`0.68020`, AUC `0.5738`) does **not** beat incumbent M3 (`0.67860`, AUC `0.5787`); the 16 bps gap is within the single-season MDE (~92 bps). No market-competitiveness claim; `H3` `NOT SUPPORTED`.
- **Net effect on the roadmap:** P0-1 is complete; P0-2 (wire weather/ump/bullpen/framing/defense/rest features) and P0-3 (modern estimator) remain. The multi-season spine now makes 2–5 bps claims testable, which was not true before.
- **Artifacts:** `pkg/mlbr::lake_register_game_spine()` → view `v_game_spine_history`, `specs/61_historical_moneyline_multiseason.md`, `data/processed/historical_moneyline_backtest_{metrics,preds,calibration}.parquet`, `site/assets/exp061_moneyline_{calibration,season_ladder}.{png,rds,html}`, Study/Lab 61, registry `EXP-061-HIST-MONEYLINE-MULTISEASON`.

---

## Appendix B: P0-2 Opens with Causal Starter Form (`EXP-062` / `ADR-061`)

Following `EXP-061`, the first P0-2 feature family — causal in-season starter form — was implemented and gated against the frozen baseline.

- **Silver features:** `R/materialize_game_spine_form.R` → `data/features/game_spine_form/`, 14 strictly causal columns for 42,197 games: prior-5-start EB runs allowed, season-to-date runs/start, rest days, prior-start count, plus negative-control bullpen-load and team-rest features. View: `v_game_spine_form`.
- **Result:** adding 8 starter-form features to the 33-feature baseline cuts pooled 2016–2025 OOS Log-Loss `0.67724 → 0.67626` (**−9.80 bps**, 95% CI `[−17.00, −2.77]`), AUC `0.5941 → 0.5972`, calibration slope `1.0000 → 0.9806`. MDE is `10.21` bps.
- **Negative results:** bullpen load (`+0.59` bps) and team rest (`+0.98` bps) are null, and adding them to starter form degrades the model. They are recorded, not promoted.
- **Boundary:** the locked 2025 fold (`0.68083`) does not beat `EXP-061` (`0.68020`) or M3 (`0.67860`); the gain is not uniform across seasons.
- **Roadmap effect:** the moneyline baseline is now 41 features. Remaining P0-2 families are lineup wOBA/platoon, catcher framing/defense, and travel/rest; real bullpen availability needs role data rather than a usage proxy. Deployment/market-competitiveness (`AC2 > 0` vs closing line) remains the definition of done.

---

## Appendix C: P0-2 Continues with Confirmed-Lineup wOBA (`EXP-063` / `ADR-062`)

After causal starter form (`EXP-062`), the second P0-2 feature family — pre-game offensive composition — was implemented and gated against the frozen 41-feature baseline.

- **Silver features:** `R/materialize_game_spine_lineup.R` → `data/features/game_spine_lineup/`, prior-season empirical-Bayes wOBA of the nine confirmed starters (`K=200`; pitchers batting `K=100` toward `0.160`) and the platoon edge vs the opposing starter, for 42,197 games. View: `v_game_spine_lineup`.
- **Result:** adding home/away lineup wOBA cuts pooled 2016–2025 OOS Log-Loss `0.67626 → 0.67574` (**−5.20 bps**, 95% CI `[−9.75, −0.51]`), AUC `0.5972 → 0.5988`, and calibration *improves* `0.9806 → 0.9908`. MDE is `6.66` bps.
- **Negative result:** platoon share is null (`+0.71` bps) and degrades the full model; recorded, not promoted. Platoon needs batter-vs-pitcher granularity.
- **Boundary:** the locked 2025 fold (`0.68127`) does not beat `EXP-062` (`0.68083`) or M3 (`0.67860`); the gain is not uniform (2019/2023/2025 regress).
- **Roadmap effect:** the moneyline baseline is now 43 features. Remaining P0-2 families are catcher framing/defense and travel/rest; real bullpen availability still needs role data. Deployment/market-competitiveness (`AC2 > 0` vs closing line) remains the definition of done.

---

## Appendix D: Split Platoon & Relative Lineup Rejected (`EXP-064` / `ADR-063`)

Following `AUD-064` (297 transforms/interactions of existing features: 0 pass), `EXP-064` tested genuinely new split-level information and a causal relative-lineup contrast against the frozen 43-feature baseline.

- **Silver features:** `R/materialize_game_spine_splits.R` → `data/features/game_spine_splits/` — prior-season split wOBA vs the opposing starter's hand from play-by-play (shrunk `K=100` toward overall), split-delta, and relative lineup strength (today's nine vs team's expanding prior-games mean). View: `v_game_spine_splits`.
- **Result:** split-delta `−0.05` bps, 95% CI `[−1.00, +0.92]` — a tightly estimated zero (MDE `1.42` bps). Relative lineup `+1.00` bps null. **Nothing promoted**; baseline remains 43 features (LL `0.67574`).
- **Equivalence:** split-level ≡ split-delta given overall lineup wOBA is already modeled (identical predictions).
- **Boundary:** locked 2025 does not improve (`0.68141` vs baseline `0.68127` vs M3 `0.67860`).
- **Roadmap effect:** handedness granularity is closed at game level (share, splits, and reshapes all null). Remaining new-information families: catcher framing/defense, real bullpen availability, travel/rest. Spine extension to 1990–2007 (`EXP-065` candidate) was feasibility-probed: only pre-2008 regular-season bounds are missing (`v_mlbmeta_schedule` starts 2008); plays/lineups/FanGraphs cover the 1990s.
- **Guardrails added:** per-player leakage recomputation tests for EXP-062 starter form and EXP-063 lineup wOBA.
