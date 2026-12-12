# SPEC-62: Causal In-Season Starter Form (`EXP-062`)

- **Experiment ID:** `EXP-062-CAUSAL-STARTER-FORM`
- **Tier:** Level 4 (Game Simulation Engine)
- **Status:** `CONFIRMATORY` — feature set frozen after exploratory screening; the confirmatory run uses exactly the features named here
- **Predecessor:** `EXP-061` (multi-season moneyline spine & rolling-origin GLM, `ADR-060`)
- **Owner surface:** `R/materialize_game_spine_form.R`, `models/62_causal_starter_form.R`

---

## 1. Problem Statement

`EXP-061` predicts the full-game moneyline from **prior-season** starter FIP only. A starter's current-season form — how many runs he has allowed lately, how deep he is into a start cadence, and how much rest he has — is observable before first pitch and is not in the model. The same is true for bullpen load, but its signal is unproven.

This spec tests two features families, each strictly causal (`game_date < t`):

1. **Starter form:** rolling runs allowed per start, season-to-date runs allowed, days of rest, prior-starts count.
2. **Bullpen load / team rest:** relief batters faced and relief arms used in the prior three days, plus team rest days.

The primary claim is that starter form improves pooled out-of-sample Log-Loss over the frozen `EXP-061` baseline. Bullpen/rest is secondary and expected to be null.

---

## 2. Data Contract

### 2.1 Sources

| Source | View | Use |
|---|---|---|
| Play-by-play | `v_retrosheet_plays` | `PIT_ID`, `EVENT_CD`, `EVENT_RUNS_CT` per play |
| Game spine | `v_game_spine_history` | regular-season games, dates, starters, teams, `EXP-061` features |

`EVENT_RUNS_CT` is `VARCHAR` in the lake and must be `TRY_CAST(... AS INT)`. `PIT_ID` is the pitcher on the play.

### 2.2 Explicit DuckDB extraction

```sql
-- pitcher-game line, 2006-2025 (extra seasons give prior-start history)
SELECT GAME_ID AS game_id,
       PIT_ID   AS pitcher,
       SUM(TRY_CAST(EVENT_RUNS_CT AS INT)) AS runs_allow,
       SUM(CASE WHEN EVENT_CD NOT IN (0,1,4,5,6,7,8,9,10,11,12,13)
                THEN 1 ELSE 0 END) AS bf
FROM v_retrosheet_plays
WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INT) BETWEEN 2006 AND 2025
GROUP BY 1, 2;

-- regular-season starters (already leak-free in the Silver spine)
SELECT game_id, season, game_date, home_retro, away_retro, home_sp, away_sp
FROM v_game_spine_history;
```

### 2.3 Output

`data/features/game_spine_form/season=YYYY/part-0.parquet` (ZSTD), one row per regular-season game (`2008–2025`), keyed by `game_id`:

| Column | Definition |
|---|---|
| `home_sp_form_ra5`, `away_sp_form_ra5` | EB runs allowed per start over the pitcher's prior 5 regular-season starts: `(ΣRA + 3·4.5)/(n + 3)` |
| `home_sp_form_ra_season`, `away_sp_form_ra_season` | season-to-date EB runs per start: `(ΣRA_season + 4·4.5)/(starts + 4)` |
| `home_sp_rest_days`, `away_sp_rest_days` | calendar days since prior start, clipped `[1, 15]`, default `5` |
| `home_sp_starts_prior`, `away_sp_starts_prior` | prior regular-season starts in the window |

Prior starts are **regular-season only** and ordered by `game_date`; starts from postseason games are excluded from the history (documented limitation). A start on the same date is ordered by `game_id`, so a doubleheader's second game may use the first game's start as history (still causal).

### 2.4 Negative-control features (secondary)

`home/away_bp_bf_3d`, `home/away_bp_arms_3d`, `home/away_team_rest` are materialized for the secondary test but are **not** in the promoted model unless H2 passes.

---

## 3. Feature Contract

Primary (frozen) model features = the 33 `EXP-061` features **plus**:

```
home_sp_form_ra5, away_sp_form_ra5,
home_sp_form_ra_season, away_sp_form_ra_season,
home_sp_rest_days, away_sp_rest_days,
home_sp_starts_prior, away_sp_starts_prior
```

Leakage guard: every value is computed from games strictly before the current `game_date`; the current game's own line is never included.

---

## 4. Hypotheses (pre-registered)

| ID | Hypothesis | Pass criterion |
|---|---|---|
| **H1** | Starter form improves pooled 2016–2025 OOS Log-Loss vs the frozen `EXP-061` GLM | paired bootstrap 95% CI of ΔLL (bps) entirely below 0 |
| **H2** | Bullpen load / team rest add incremental signal beyond starter form | ΔLL < 0 with 95% CI excluding 0, *and* better than the SP-only model |
| **H3** | Calibration is preserved | pooled calibration slope ∈ `[0.90, 1.10]` |
| **H4** | The form model beats incumbent M3 on locked 2025 | 2025 `LL_form < 0.67860` with CI excluding 0 |

Expected: H1 pass (~`-10` bps from screening), H2 fail (bullpen proxy is noisy), H3 pass, H4 not supported (single-season MDE).

---

## 5. Validation Protocol

- **Rolling origin:** train `< T`, test `T ∈ {2016…2025}` (identical folds to `EXP-061`).
- **Baseline:** frozen `EXP-061` GLM, refit on the same training rows.
- **Challenger:** baseline features + the 8 SP-form features.
- **Metrics:** Log-Loss (primary), Brier, AUC, accuracy, calibration slope.
- **Uncertainty:** 2,000-replicate game-level paired bootstrap of ΔLL; `mlbr::gate_mde()`.
- **No feature tuning in the confirmatory run.** The parsimonious SP-only set is frozen; the full set (with bullpen/rest) is reported as the secondary test.

---

## 6. Decision Rule

- Promote SP form into the moneyline baseline if H1 and H3 pass.
- Do **not** add bullpen/rest to the model unless H2 passes.
- Do **not** claim M3 or market superiority unless H4 passes.

---

## 7. Known Limitations

1. Runs allowed include inherited runners scored on the pitcher's watch; this is a form proxy, not an earned-run line.
2. Postseason starts are excluded from prior-start history.
3. No pitch counts / workload beyond starts and rest.
4. Bullpen fatigue is a three-day usage proxy; it cannot see who is actually available.
5. Single-season folds remain underpowered; only the pooled claim is decisive.

---

## 8. Artifacts

| Purpose | Path |
|---|---|
| Materializer | `R/materialize_game_spine_form.R` |
| Feature table | `data/features/game_spine_form/` |
| Script | `models/62_causal_starter_form.R` |
| Metrics / predictions | `data/processed/starter_form_backtest_{metrics,preds}.parquet` |
| Season ladder | `data/processed/starter_form_season_ladder.parquet` |
| Figures | `site/assets/exp062_*.{png,rds,html}` |
| Registry | `experiments/registry.json` → `EXP-062-CAUSAL-STARTER-FORM` |

---

## 9. Screening provenance

Exploratory prototyping (not the confirmatory run) produced: SP-only `−9.80` bps `[−16.92, −2.50]`; bullpen `+0.26` bps `[−0.73, +1.37]`; team rest `+0.39` bps `[−0.29, +1.08]`; full set `−9.03` bps `[−16.27, −1.68]`. Because the SP set was selected after seeing these numbers, the confirmatory claim is **"SP form replicates on a frozen rerun"**, not a blind first look.

The initial bullpen screen was invalid: the first materializer inferred the pitching team from `home_sp`/`away_sp`, which mislabels every non-home-starter as an away pitcher, and the Three-day bullpen columns came out effectively all-zero. After the fix (team = `FLD_TEAM_ID` from the plays table), the confirmatory numbers below were produced on the corrected table.

---

## 10. Results (confirmatory run, `models/62_causal_starter_form.R --full`)

Pooled `2016–2025` OOS, `n = 22,763`:

| Model | Features | Log-Loss | Brier | AUC | Cal. slope |
|---|---|---:|---:|---:|---:|
| EXP-061 base | 33 | 0.67724 | 0.24216 | 0.5941 | 1.0000 |
| **+ starter form** | 41 | **0.67626** | **0.24169** | **0.5972** | **0.9806** |
| + bullpen load | 37 | 0.67730 | 0.24219 | 0.5940 | 0.9999 |
| + team rest | 35 | 0.67734 | 0.24221 | 0.5937 | 0.9955 |
| form + bullpen | 45 | 0.67632 | 0.24172 | 0.5970 | 0.9801 |
| full (all 14) | 47 | 0.67641 | 0.24176 | 0.5969 | 0.9764 |

Ablation (paired bootstrap, 2,000 replicates):

| Challenger | ΔLL (bps) | 95% CI |
|---|---:|---|
| Starter form | −9.80 | `[−17.00, −2.77]` |
| Bullpen load | +0.59 | `[−0.33, +1.45]` |
| Team rest | +0.98 | `[−0.04, +1.99]` |
| Form + bullpen | −9.16 | `[−16.58, −1.91]` |
| Full | −8.29 | `[−15.78, −0.83]` |

Hypotheses: **H1 VALIDATED**; **H2 REJECTED**; **H3 VALIDATED** (`0.9806`); **H4 NOT SUPPORTED** (2025 `LL 0.68083` vs M3 `0.67860`).

### 10.1 Honest caveats

1. The point estimate (`9.80` bps) is marginally below the `10.21` bps MDE; the CI, not the point estimate, carries the claim.
2. The gain is not uniform: 7 of 10 seasons improve, but 2017 (`+7.8`), 2023 (`+4.8`) and 2025 (`+6.2`) regress.
3. Calibration slope drifts from `1.0000` to `0.9806` — inside the pre-registered band, but a real trade.

### 10.2 Decision

Promote `base + starter form` (41 features) as the moneyline baseline. Do **not** add bullpen or team-rest features. Do **not** claim a 2025 or M3 win.
