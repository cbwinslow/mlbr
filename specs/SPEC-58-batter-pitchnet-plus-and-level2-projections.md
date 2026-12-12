# SPEC-58: Full-Population Batter PitchNet+ Leaderboards (2020–2026) & Level 2 Marcel+PitchNet Projection Benchmark

- **Experiment ID:** `EXP-058`
- **Tier:** Level 2 — Player Projections & True Talent Baselines (fed by Level 1 `v_statcast_pitchnet`)
- **Related ADRs:** `ADR-001` (Parquet/DuckDB), `ADR-005` (Level 2 Projections), `ADR-053` (`PitchNet` GRU), `ADR-055` (`v_statcast_pitchnet` Silver), `ADR-056` (`PitchNet+` Pitcher Leaderboards & Causal Online Drift Recalibration)
- **Date:** 2026-12-09
- **Status:** PRE-REGISTERED

---

## 1. Problem Statement & Motivation

`EXP-057` (`ADR-056`) proved that aggregating `v_statcast_pitchnet` (`4,960,820` Hawk-Eye pitches, `2020–2026`) by pitcher yields highly stable neural talent ratings (`pn_csw_plus` YoY `r = 0.7816`, `pn_whiff_plus` YoY `r = 0.8750` on locked `2025 → 2026` OOS). However, two gaps remain before `PitchNet+` can power symmetric Level 2–5 matchup engines:

1. **Missing Batter-Side Neural Ratings:** Because `PitchNet` is strictly **batter-agnostic** (conditioned only on pitch physics, location, count, and prior sequence), the negated pitch-level residuals (`-pn_csw_surprise` and `-pn_whiff_surprise`) isolate a batter's true plate-discipline and bat-to-ball contact skill **after controlling for the exact pitch quality faced**, while `mean(pn_p_csw)` / `mean(pn_p_whiff_all)` quantifies **Pitch Quality Faced**.
2. **Unproven Level 1 → Level 2 Cross-Tier Projection Lift:** High YoY correlation alone does not prove out-of-sample forecasting value over a strong multi-year Empirical-Bayes baseline (`Marcel` 5/4/3 weighting + league-mean regression). We must test `Marcel + PitchNet+` against `Marcel` on strictly chronological splits (`2020–2024` train → `2025` validation → `2026` locked OOS) for **both pitchers and batters**.

---

## 2. Data Population & Temporal Contract (Zero Leakage)

- **Population (100% Full Lake, No Subsampling):** All `4,960,820` pitches across `2020–2026` in `v_statcast_pitchnet` inner-joined on `(game_pk, at_bat_number, pitch_number)` to `v_statcast` (`batter`, `events`, `stand`) and joined to `v_chadwick_register` (`key_mlbam`) for player names, plus pitcher-season aggregates from `data/gold/pitchnet_plus_pitcher_leaderboards_2020_2026.parquet` (`EXP-057`) augmented with exact Statcast PA/K/BB totals.
- **Plate Appearance & K% Definition:**
  - `is_pa = (events IS NOT NULL)`
  - `is_k_pa = (events IN ('strikeout', 'strikeout_double_play'))`
  - `is_bb_pa = (events IN ('walk', 'intent_walk'))`
  - `actual_k_rate = sum(is_k_pa) / sum(is_pa)`
- **Chronological Splits (Strict):**
  - **Training:** Forecast targets in `2021–2024` using strictly lagged `{t-1, t-2, t-3}` features.
  - **Validation:** Forecast target `2025` using strictly lagged `{2024, 2023, 2022}` features.
  - **Locked Out-of-Sample Test:** Forecast target `2026` using strictly lagged `{2025, 2024, 2023}` features.
- **Qualification Threshold for Evaluation:** `n_pitches >= 500` AND `n_pa >= 100` in both `t-1` and target season `t` (full population preserved in Gold Parquet with `qualified` boolean flag).

---

## 3. Feature & Model Equations

### Track A: Batter-Side `PitchNet+` (`100 + 10*z`, higher = better for batter)
For batter $b$ in season $s$, computed over all pitches faced:
- `bat_csw_avoid_raw` $= -\overline{\text{pn\_csw\_surprise}}_{b,s} = \overline{\text{pn\_p\_csw}}_{b,s} - \overline{\text{actual\_csw}}_{b,s}$
- `bat_whiff_avoid_raw` $= -\overline{\text{pn\_whiff\_surprise}}_{b,s} = \overline{\text{pn\_p\_whiff\_all}}_{b,s} - \overline{\text{actual\_whiff}}_{b,s}$
- `bat_pq_faced_csw` $= \overline{\text{pn\_p\_csw}}_{b,s}$ (pitch toughness faced)
- `bat_pq_faced_whiff` $= \overline{\text{pn\_p\_whiff\_all}}_{b,s}$
- Standardized within-season across qualified batters (`n_pitches >= 500`, mean `100`, SD `10`):
  - `bat_pn_csw_avoid_plus` $= 100 + 10 \cdot z(\text{bat\_csw\_avoid\_raw})$
  - `bat_pn_whiff_avoid_plus` $= 100 + 10 \cdot z(\text{bat\_whiff\_avoid\_raw})$
  - `bat_pq_faced_plus` $= 100 + 10 \cdot z(\text{bat\_pq\_faced\_csw})$

### Track B: Level 2 Marcel Baseline vs `Marcel + PitchNet+`
For any player $i$, target season $t$, and rate target $y \in \{\text{K\%}, \text{CSW\%}, \text{Whiff\%}\}$:
1. **`M0_Marcel` (3-Year 5/4/3 Empirical-Bayes Baseline):**
   $$\hat{y}^{\text{Marcel}}_{i,t} = \frac{\sum_{k=1}^{3} w_k \, \text{num}_{i,t-k} + N_0 \cdot \bar{y}_{\text{lg}, t-1}}{\sum_{k=1}^{3} w_k \, \text{den}_{i,t-k} + N_0}, \quad (w_1, w_2, w_3) = (5, 4, 3)$$
   where prior strength $N_0$ is tuned strictly on `2021–2024` train + `2025` val (separate $N_0$ per target/role, never touched on `2026`).
2. **`M1_Marcel_Plus_PitchNet` (Cross-Tier Linear Combination):**
   $$\hat{y}^{\text{M1}}_{i,t} = \beta_0 + \beta_1 \hat{y}^{\text{Marcel}}_{i,t} + \boldsymbol{\gamma}^\top \mathbf{z}^{\text{PitchNet+}}_{i,t-1}$$
   where $\mathbf{z}^{\text{PitchNet+}}_{i,t-1}$ uses strictly lagged `t-1` `PitchNet+` components (`pn_csw_plus`, `pn_whiff_plus`, `pn_exec_plus` for pitchers; `bat_pn_csw_avoid_plus`, `bat_pn_whiff_avoid_plus`, `bat_pq_faced_plus` for batters), with $(\beta_0, \beta_1, \boldsymbol{\gamma})$ fit strictly on `2021–2024` train (checked on `2025` val, frozen for `2026` locked OOS).

---

## 4. Pre-Registered Acceptance Criteria

1. **`AC1` (Track A — Batter `PitchNet+` Stability & Incremental OOS Lift):**
   - `bat_pn_whiff_avoid_plus` achieves YoY `r >= 0.70` on locked `2025 → 2026` OOS qualified batters (`n_pitches >= 500`).
   - Adding `bat_pn_whiff_avoid_plus` and `bat_pn_csw_avoid_plus` to raw `2025` `actual_whiff` / `actual_k_rate` yields statistically significant (`p < 0.01`) incremental predictive power for `2026` `actual_whiff` / `actual_k_rate`.
2. **`AC2` (Track B — Locked `2026` OOS Level 2 Forecast Improvement):**
   - On locked `2026` OOS, `M1_Marcel_Plus_PitchNet` reduces RMSE relative to `M0_Marcel` (`ΔRMSE < 0`, paired 2,000-bootstrap 95% CI upper bound `< 0`) on at least **4 of 6** `(role × target)` pairs (`{Pitcher, Batter} × {K%, CSW%, Whiff%}`), with **zero** statistically significant regressions (`CI_low > 0`) on any target.

---

## 5. Deliverables & Artifacts

- **Script:** `models/58_batter_pitchnet_plus_and_level2_projections.R` (`--smoke` and `--full` CLI contract per `ADR-006`)
- **Gold Parquet (`ADR-001` ZSTD):**
  - `data/gold/pitchnet_plus_batter_leaderboards_2020_2026.parquet`
  - `data/gold/pitchnet_plus_batter_yoy_stability_2020_2026.parquet`
  - `data/gold/exp058_level2_pitchnet_projection_benchmark_2025_2026.parquet`
- **4-Asset Dark Cyber Figures (`.png`, `.rds`, `.parquet`, `.html`):**
  - `models/fig58_1_batter_pitchnet_plus_landscape.*` (+ `site/assets/`)
  - `models/fig58_2_level2_marcel_vs_pitchnet_oos_2026.*` (+ `site/assets/`)
- **Q-CRISP Study + Lab (1:1 Parity):**
  - `site/analyses/58_batter_pitchnet_plus_and_level2_projections.qmd`
  - `workbooks/lab58_batter_pitchnet_plus_and_level2_projections.R`
  - `site/workbooks/lab58_batter_pitchnet_plus_and_level2_projections.qmd`
- **Governance:** `ADR-057` in `DECISIONS.md`, `EXP-058` via `mlbr::lake_log_experiment()`.
