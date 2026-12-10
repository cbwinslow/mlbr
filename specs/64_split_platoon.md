# SPEC-64: Batter-vs-Pitcher Handedness Splits & Relative Lineup Strength (`EXP-064`)

- **Experiment ID:** `EXP-064-SPLIT-PLATOON`
- **Tier:** Level 4 (Game Simulation Engine)
- **Status:** `CONFIRMATORY` — feature families frozen before the confirmatory run
- **Predecessor:** `EXP-063` (confirmed-lineup wOBA, `ADR-062`); baseline = 43-feature `base + starter form + lineup wOBA` GLM
- **Code:** `R/materialize_game_spine_splits.R`, `models/64_split_platoon.R`
- **Coordination note:** `AUD-064` (Claude, `567cf2d`) screened 297 transforms/interactions/derived forms of the existing 41 features and rejected all of them ("gains must come from new information"). This experiment therefore adds **new split-level batting information** measured from play-by-play, not reshapes of existing columns. The relative-lineup family is the one deliberate exception (a derived contrast of the new EXP-063 column, which AUD-064 never screened) and is labeled secondary.

---

## 1. Problem Statement

`EXP-063` tested lineup-level platoon *share* and rejected it (+0.71 bps, null). A share counts how many starters hold the edge but ignores **how much** each hitter gains or loses against same-handed pitching, and it ignores that a .380 wOBA lefty vs LHP and a .280 wOBA lefty vs LHP are not the same matchup.

This spec tests split-level information: each confirmed starter's **prior-season wOBA against the opposing starter's throwing hand**, computed from Retrosheet play-by-play, shrunk toward the batter's own overall prior-season wOBA.

A secondary family tests **relative lineup strength**: today's lineup wOBA minus the team's expanding prior-games average lineup wOBA this season (roster-rotation signal).

---

## 2. Data Contract

### 2.1 Sources

| Source | View | Use |
|---|---|---|\n| Game spine | `v_game_spine_history` | game universe, dates, teams, starters |
| Lineups | `v_game_spine_lineup` universe via `v_retrosheet_games` | confirmed nine, `fld_cd` (pitcher batting = 1) |
| Play-by-play | `v_retrosheet_plays` | `BAT_ID`, `PIT_HAND_CD`, `EVENT_CD`, `BAT_EVENT_FL` |
| Batting | `v_fangraphs_bat` | prior-season overall wOBA/PA (EXP-063 shrinkage replicated) |
| ID crosswalk | `v_chadwick_register` | `key_retro → key_fangraphs` |

### 2.2 Split wOBA from play-by-play

Completed plate appearances are rows with `BAT_EVENT_FL = 'T'` (repo convention, cf. `models/08_team_baseruns_pythagenpat.R`). Event-code components:

| Component | EVENT_CD |
|---|---|
| Non-intentional walk | 14 |
| Intentional walk (PA counted, wOBA weight 0) | 15 |
| Hit by pitch | 16 |
| Single / double / triple / home run | 20 / 21 / 22 / 23 |

```
woba_split_raw = (0.69*NIBB + 0.72*HBP + 0.89*1B + 1.27*2B + 1.62*3B + 2.10*HR) / PA
```

Fixed modern linear weights (not year-specific); this is a *split-performance proxy*, documented as such. Aggregated per batter × season × pitcher hand (`PIT_HAND_CD` ∈ {L, R}; `B` switch pitchers map to neutral).

### 2.3 Split adjustment per starter

For a starter in season `S` facing hand `H`:

- `overall_shrunk` = EXP-063 value: `(wOBA_{S-1}·PA_{S-1} + 200·μ_{S-1})/(PA_{S-1}+200)`; pitchers batting shrink to `0.160` with `K=100`; no prior season ⇒ `μ`.
- `split_adj = (woba_split_raw·PA_split + 100·overall_shrunk) / (PA_split + 100)` using season `S-1` split PA vs hand `H`.
- Pitchers batting (`fld_cd = 1`) and unknown opposing hand: `split_adj = overall_shrunk` (delta 0).

### 2.4 Output

`data/features/game_spine_splits/season=YYYY/part-0.parquet` (ZSTD), one row per game:

| Column | Definition |
|---|---|
| `home_lineup_woba_split`, `away_lineup_woba_split` | mean split-adjusted wOBA of the nine starters |
| `home_split_delta`, `away_split_delta` | split mean − EXP-063 overall lineup wOBA (the split increment) |
| `home_rel_lineup`, `away_rel_lineup` | lineup wOBA − team's expanding mean lineup wOBA over prior games this season (0 for season's first game) |

Leakage guard: splits use season `S-1` only; relative strength uses games strictly before the current date; lineups are the starting nine.

---

## 3. Feature Contract

Baseline (frozen) = the 43 `EXP-063` features.

- **Split-delta challenger (primary):** baseline + `home_split_delta`, `away_split_delta`.
- **Split-level challenger:** baseline + `home_lineup_woba_split`, `away_lineup_woba_split`.
- **Relative challenger (secondary):** baseline + `home_rel_lineup`, `away_rel_lineup`.
- **Full:** baseline + all six.

Decision rule: promote the split-**delta** form if H1 passes; else promote split-**level** if it passes; promote relative only if it passes *and* is not worse than the promoted split model. Never promote a family whose addition degrades the incumbent.

---

## 4. Hypotheses (pre-registered)

| ID | Hypothesis | Pass criterion |
|---|---|---|
| **H1** | Split-delta improves pooled 2016–2025 OOS Log-Loss vs the 43-feature baseline | paired bootstrap 95% CI of ΔLL entirely below 0 |
| **H2** | Split-level improves pooled OOS Log-Loss | ΔLL < 0, 95% CI excluding 0 |
| **H3** | Relative lineup strength adds signal | ΔLL < 0, 95% CI excluding 0 |
| **H4** | Calibration preserved for the promoted model | pooled slope ∈ `[0.90, 1.10]` |
| **H5** | The promoted model beats incumbent M3 on locked 2025 | 2025 LL < 0.67860 |

Expected: H1 weak/null (split increments are small and partly collinear with platoon share, already rejected), H2 possibly small positive (split level carries overall talent twice — watch collinearity honesty), H3 small/null, H4 pass, H5 not supported (single-season MDE ~92 bps).

---

## 5. Validation Protocol

- Train `< T`, test `T ∈ {2016…2025}` (identical folds to EXP-061/062/063).
- Baseline refit each fold on the same rows (43 features).
- Metrics: Log-Loss (primary), Brier, AUC, accuracy, calibration slope.
- Uncertainty: 2,000-replicate game-level paired bootstrap vs baseline; `mlbr::gate_mde()`.
- Promotion requires the CI rule above **and** no degradation vs the simpler promoted model. No tuning in the confirmatory run.

---

## 6. Known Limitations

1. Split wOBA uses fixed linear weights and play-level outcomes only; no pitch-level quality (Statcast splits start 2016 and cannot seed early folds).
2. Prior-season-only splits ignore in-season split form.
3. `B` (switch) pitchers and unknown hands are neutral (delta 0).
4. Relative lineup strength uses the team's own earlier lineups this season; early-season values are noisy and default to 0.
5. Collinearity: split level overlaps overall lineup wOBA; the delta form is the clean incremental test.

---

## 7. Spine Extension Feasibility (1990–2007) — probed, deferred

Probed 2026-12-10: `v_retrosheet_plays` spans 1900–2025; Retrosheet game lineups/SPs are complete in 1995/2000/2005 (0 blank home-leadoff/SP in those seasons); `v_fangraphs_bat`/`v_fangraphs_pitch` span 1901–2025 with full 1990s coverage (e.g. 1995: 823 batters / 156,703 PA; 552 pitchers / 35,898 IP). The **sole blocker** is the regular-season bounds in `R/materialize_game_spine_history.R`: bounds come from `v_mlbmeta_schedule` (2008–2026) and the games query inner-joins them, silently dropping pre-2008 seasons.

Extension therefore requires a defensible pre-2008 regular-season bounds source (postseason exclusion) plus an Elo burn-in decision, then a full spine rebuild with an identity check on 2008–2025. That is a separate materializer experiment (candidate `EXP-065`), not a parameter change. It is **not** attempted here to avoid touching the frozen EXP-061 asset.

---

## 8. Artifacts

| Purpose | Path |
|---|---|
| Materializer | `R/materialize_game_spine_splits.R` |
| Feature table | `data/features/game_spine_splits/` |
| Script | `models/64_split_platoon.R` |
| Metrics / predictions | `data/processed/split_platoon_backtest_{metrics,preds}.parquet` |
| Ablation | `data/processed/split_platoon_ablation.parquet` |
| Figures | `site/assets/exp064_splits_*.{png,rds,html}` |
| Registry | `experiments/registry.json` → `EXP-064-SPLIT-PLATOON` |

---

## 9. Results (confirmatory run, `models/64_split_platoon.R --full`)

Pooled `2016–2025` OOS, `n = 22,763`:

| Model | Features | Log-Loss | Brier | AUC | Accuracy | Cal. slope |
|---|---|---:|---:|---:|---:|---:|
| EXP-063 baseline | 43 | 0.67574 | 0.24144 | 0.5988 | 0.5755 | 0.9908 |
| + split delta | 45 | 0.67573 | 0.24144 | 0.5988 | 0.5747 | 0.9880 |
| + split level | 45 | 0.67573 | 0.24144 | 0.5988 | 0.5747 | 0.9880 |
| + relative lineup | 45 | 0.67584 | 0.24149 | 0.5984 | 0.5760 | 0.9852 |
| full (delta + relative) | 47 | 0.67583 | 0.24149 | 0.5983 | 0.5748 | 0.9827 |

Ablation (paired bootstrap, 2,000 replicates; negative = better):

| Challenger | ΔLL (bps) | 95% CI | Verdict |
|---|---:|---|---|
| Split delta | −0.05 | `[−1.00, +0.92]` | null (tightly estimated zero) |
| Split level | −0.05 | `[−1.00, +0.92]` | identical fit (see note) |
| Relative lineup | +1.00 | `[−0.99, +3.06]` | null, point estimate worse |
| Full | +0.90 | `[−1.29, +3.16]` | null |

MDE at 80% power: `1.42` bps for split-delta (the features barely move predictions, so the paired SD is tiny).

**Equivalence note:** split-level and split-delta give *identical* predictions (max abs diff 3.4e-15) because the baseline already contains overall lineup wOBA and `delta = level − overall` — the two parameterizations span the same added subspace in an unregularized GLM. The delta form is the interpretable one; there is only one split test here, not two.

| Hypothesis | Claim | Verdict |
|---|---|---|
| **H1** | Split-delta improves pooled OOS Log-Loss | **REJECTED** (`−0.05` bps, CI comfortably includes 0 and is bounded within ±1 bp) |
| **H2** | Split-level improves pooled OOS Log-Loss | **REJECTED** (identical fit to H1) |
| **H3** | Relative lineup strength adds signal | **REJECTED** (`+1.00` bps, null) |
| **H4** | Calibration preserved | **VALIDATED** for split-delta (`0.9880`), moot — nothing promoted |
| **H5** | Beats M3 on locked 2025 | **NOT SUPPORTED** (split-delta 2025 `LL 0.68141` vs M3 `0.67860`; also worse than baseline `0.68127`) |

Per-season split-delta ΔLL (bps): 2016 −0.7, 2017 +0.2, 2018 −2.0, 2019 −1.4, 2020 +6.9 (short season, n=898), 2021 +0.3, 2022 +0.5, 2023 −2.6, 2024 +1.3, 2025 +1.4. No season moves materially in either direction.

### 9.1 Interpretation

1. This is an **informative null**: the CI is bounded within about ±1 bp, far tighter than prior experiments, because the split features shift predictions only slightly (split-delta SD across games is 0.0065 wOBA). Any true split effect at the game level is < ~1 bp — economically irrelevant even if real.
2. Combined with EXP-063 (platoon share null) and AUD-064 (transforms/interactions null), the pattern is consistent: **overall lineup wOBA already captures the actionable offensive-composition signal**; handedness granularity beyond it adds nothing at game level.
3. Relative lineup strength (today's nine vs the team's usual nine) is likewise null — rest/rotation quality is apparently already reflected in team EB rates and starter form.

### 9.2 Decision

Promote **nothing**. The moneyline baseline remains the 43-feature EXP-063 GLM. The splits table/view is retained as a documented negative result (same precedent as EXP-062 bullpen columns). Do not claim M3/market superiority.
