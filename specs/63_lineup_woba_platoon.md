# SPEC-63: Confirmed-Lineup wOBA & Platoon Advantage (`EXP-063`)

- **Experiment ID:** `EXP-063-LINEUP-WOBA-PLATOON`
- **Tier:** Level 4 (Game Simulation Engine)
- **Status:** `CONFIRMATORY` — feature families frozen before the confirmatory run
- **Predecessor:** `EXP-062` (causal starter form, `ADR-061`); baseline = 41-feature `base + starter form` GLM
- **Code:** `R/materialize_game_spine_lineup.R`, `models/63_lineup_woba_platoon.R`

---

## 1. Problem Statement

`EXP-061`/`EXP-062` model team offense as **results-based** rates (prior-season RS, in-season EB runs). Those aggregate every plate appearance, including bench and pitchers, and lag real roster changes. But the nine batters who actually start are known before first pitch.

Two pre-game signals are missing:

1. **Lineup quality:** the prior-season wOBA of the nine confirmed starters.
2. **Platoon advantage:** how many of those nine hold the handedness edge over the opposing starter.

This spec tests whether either family improves pooled out-of-sample Log-Loss over the frozen 41-feature `EXP-062` baseline.

---

## 2. Data Contract

### 2.1 Sources

| Source | View | Use |
|---|---|---|
| Game metadata | `v_retrosheet_games` | `*_LINEUP{1..9}_BAT_ID`, `*_LINEUP{1..9}_FLD_CD`, starters |
| Play-by-play | `v_retrosheet_plays` | `PIT_HAND_CD` for the opposing starter's throwing hand |
| ID crosswalk | `v_chadwick_register` | `key_retro → key_fangraphs` |
| Batting | `v_fangraphs_bat` | prior-season `wOBA`, `PA`, `Bats` |

### 2.2 Lineup extraction

```sql
SELECT g.GAME_ID AS game_id,
       CAST(SUBSTR(g.GAME_ID, 4, 4) AS INT) AS season,
       'home' AS side, g.HOME_TEAM_ID AS team, v.slot, v.bat, v.fld
FROM (SELECT * FROM v_retrosheet_games
      WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INT) BETWEEN 2008 AND 2025) g,
LATERAL (VALUES (1,g.HOME_LINEUP1_BAT_ID,g.HOME_LINEUP1_FLD_CD), ...
                (9,g.HOME_LINEUP9_BAT_ID,g.HOME_LINEUP9_FLD_CD)) v(slot,bat,fld)
-- repeated for AWAY_* with side = 'away'
```

The same pattern yields the away nine. Each regular-season game contributes 18 lineup slots.

### 2.3 Prior-season wOBA with empirical-Bayes shrinkage

For a batter in season `S`, use his season `S-1` totals only:

- `woba_shrunk = (wOBA·PA + K·μ) / (PA + K)`, `K = 200` PA, `μ` = PA-weighted league wOBA in season `S-1`.
- **Pitchers batting** (`fld_cd = 1`): shrink toward `μ_pitcher = 0.160` with `K = 100`, so a pitcher's tiny batting sample cannot masquerade as league-average offense.
- **No prior season / no FanGraphs row** (rookies): `woba_shrunk = μ`.
- Missing `Bats`: treated as unknown; platoon credit `0.5`.

### 2.4 Platoon

For each starter, the opposing starter's throwing hand comes from `PIT_HAND_CD` on his plays (`L`/`R`; `B` treated as neutral `0.5`):

```
platoon = 1   if Bats == 'B'
        = 1   if Bats == 'L' and SP throws 'R'
        = 1   if Bats == 'R' and SP throws 'L'
        = 0.5 if the hand is unknown or the pitcher is a switch thrower
        = 0   otherwise
```

`platoon_share` is the mean over the nine starters.

### 2.5 Output

`data/features/game_spine_lineup/season=YYYY/part-0.parquet` (ZSTD), one row per regular-season game, keyed by `game_id`:

| Column | Definition |
|---|---|
| `home_lineup_woba`, `away_lineup_woba` | mean shrunk prior-season wOBA of the nine starters |
| `lineup_woba_diff` | home − away |
| `home_platoon_share`, `away_platoon_share` | share of the nine with the platoon edge |
| `platoon_share_diff` | home − away |

---

## 3. Feature Contract

Primary (frozen) challenger = the 41 `EXP-062` features **plus** `home_lineup_woba`, `away_lineup_woba`.

Secondary challenger = the 41 features **plus** `home_platoon_share`, `away_platoon_share`.

Full challenger = 41 features plus all four.

The `*_diff` columns are written to the Silver table for auditability but **not** used as GLM features: `diff = home − away` is an exact linear combination of the two level columns and would make the design matrix singular. The two-level form is strictly more general (it can learn an asymmetric effect) and spans the difference anyway.

Leakage guard: lineups are the *starting* nine (announced before first pitch), and wOBA uses season `S-1` only. No in-game substitution, no current-season hitting data.

---

## 4. Hypotheses (pre-registered)

| ID | Hypothesis | Pass criterion |
|---|---|---|
| **H1** | Lineup wOBA improves pooled 2016–2025 OOS Log-Loss vs the 41-feature baseline | paired bootstrap 95% CI of ΔLL entirely below 0 |
| **H2** | Platoon share adds incremental signal | ΔLL < 0 with 95% CI excluding 0 |
| **H3** | Calibration preserved | pooled slope ∈ `[0.90, 1.10]` |
| **H4** | The promoted model beats incumbent M3 on locked 2025 | 2025 LL < 0.67860 |

Expected: H1 pass with a small effect (~3–10 bps), H2 weak/null (platoon effects are real but partly offset by the model's team rates), H3 pass, H4 not supported (single-season MDE).

---

## 5. Validation Protocol

- Train `< T`, test `T ∈ {2016…2025}` (identical folds to EXP-061/062).
- Baseline: 41-feature `EXP-062` GLM, refit on the same rows each fold.
- Metrics: Log-Loss (primary), Brier, AUC, accuracy, calibration slope.
- Uncertainty: 2,000-replicate game-level paired bootstrap; `mlbr::gate_mde()`.
- No feature tuning in the confirmatory run.

---

## 6. Decision Rule

- Promote lineup wOBA if H1 and H3 pass.
- Promote platoon only if H2 passes **and** the combined model is not worse than wOBA alone.
- Do not claim M3 or market superiority unless H4 passes.

---

## 7. Known Limitations

1. Lineups are the starting nine; pinch-hitters and platoon substitutions are invisible.
2. Prior-season wOBA ignores aging, trades, and role changes within the season.
3. The opposing starter can change after the lineup is posted (late scratch) — not modeled.
4. Platoon share treats switch hitters as always advantaged (approximately right).
5. Pitcher batting (pre-2022 NL) uses a fixed league pitcher mean, not the individual.
6. No park/platoon interaction or batter-vs-pitcher history.

---

## 8. Artifacts

| Purpose | Path |
|---|---|
| Materializer | `R/materialize_game_spine_lineup.R` |
| Feature table | `data/features/game_spine_lineup/` |
| Script | `models/63_lineup_woba_platoon.R` |
| Metrics / predictions | `data/processed/lineup_woba_backtest_{metrics,preds}.parquet` |
| Ablation | `data/processed/lineup_woba_ablation.parquet` |
| Figures | `site/assets/exp063_*.{png,rds,html}` |
| Registry | `experiments/registry.json` → `EXP-063-LINEUP-WOBA-PLATOON` |

---

## 9. Results (confirmatory run, `models/63_lineup_woba_platoon.R --full`)

Pooled `2016–2025` OOS, `n = 22,763`:

| Model | Features | Log-Loss | Brier | AUC | Accuracy | Cal. slope |
|---|---|---:|---:|---:|---:|---:|
| EXP-062 baseline | 41 | 0.67626 | 0.24169 | 0.5972 | 0.5720 | 0.9806 |
| **+ lineup wOBA** | 43 | **0.67574** | **0.24144** | **0.5988** | **0.5755** | **0.9908** |
| + platoon share | 43 | 0.67633 | 0.24172 | 0.5968 | 0.5722 | 0.9722 |
| full (all 4) | 45 | 0.67579 | 0.24146 | 0.5985 | 0.5743 | 0.9820 |

Ablation (paired bootstrap, 2,000 replicates; negative = better):

| Challenger | ΔLL (bps) | 95% CI | Verdict |
|---|---:|---|---|
| **Lineup wOBA** | **−5.20** | `[−9.75, −0.51]` | improves |
| Platoon share | +0.71 | `[−1.89, +3.15]` | null |
| Full (lineup + platoon) | −4.72 | `[−10.25, +0.85]` | not significant; worse than lineup alone |

MDE at 80% power: `6.66` bps.

| Hypothesis | Claim | Verdict |
|---|---|---|
| **H1** | Lineup wOBA improves pooled OOS Log-Loss | **VALIDATED** (`−5.20` bps, CI excludes 0) |
| **H2** | Platoon share adds signal beyond lineup wOBA | **REJECTED** (`+0.71` null; full model not significant) |
| **H3** | Calibration preserved (slope ∈ `[0.90, 1.10]`) | **VALIDATED** (`0.9908`, an *improvement* over `0.9806`) |
| **H4** | Beats M3 on locked 2025 | **NOT SUPPORTED** (`0.68127` vs `0.67860`; also `+4.5` bps vs the EXP-062 baseline) |

### 9.1 Honest caveats

1. The point estimate (`5.20` bps) is below the `6.66` bps MDE; the paired-bootstrap CI, not the point estimate, carries the claim.
2. The gain is not uniform: 7 of 10 seasons improve, but 2019 (`+6.3`), 2023 (`+4.1`) and 2025 (`+4.5`) regress.
3. The locked 2025 fold does not improve, so this is a multi-season edge, not a this-year edge.
4. Lineup wOBA and the team EB rates are correlated; the incremental signal is partly "who is actually playing today", not new talent information. That is exactly the intended effect, but it means the gain will shrink if team rates already capture roster health.

### 9.2 Decision

Promote `base + starter form + lineup wOBA` (43 features) as the moneyline baseline. Do **not** add platoon share. Do **not** claim a 2025 or M3 win.
