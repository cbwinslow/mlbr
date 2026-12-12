# SPEC-59: PitchNet × Bat-Tracking Biomechanics & Catcher Framing Residual Decomposition (2023–2026)

- **Experiment ID:** `EXP-059`
- **Tier:** Level 1 / Level 2 Cross-Layer Physics (`v_statcast_pitchnet` × `v_statcast_biomechanics`)
- **Related ADRs:** `ADR-001` (Parquet/DuckDB), `ADR-049` (ABS Challenge Regime), `ADR-053` (`PitchNet` GRU), `ADR-055` (`v_statcast_pitchnet`), `ADR-056` (`PitchNet+` Pitcher), `ADR-057` (`PitchNet+` Batter & Level 2)
- **Date:** 2026-12-09
- **Status:** COMPLETED (`AC1 = STRONG PASS`, `AC2 = REJECTED` for pre-ABS weights / ABS attenuation confirmed)

---

## 1. Problem Statement & Scientific Hypothesis

`PitchNet` (`EXP-055`) is trained solely on pitch-flight physics, location, count, and prior sequence—deliberately excluding **batter swing mechanics** (`bat_speed_dbl`, `swing_length_dbl`, `attack_angle_dbl`) and **catcher framing** (`csaa_pitch`). In `EXP-058`, this yielded strong pitcher projection lift (`-3.55%` to `-5.32%` RMSE) and batter `Whiff%` lift (`-2.13%` RMSE), while batter `CSW%` remained neutral (`+1.10%`).

`EXP-059` tests the two omitted physical mechanisms directly across **100% of the matched Hawk-Eye population**:
1. **Track A — Swing Mechanics × Whiff-Given-Swing Residual (`1,123,823` tracked swings, `2023–2026`):** Does knowing a batter's swing length, bat speed, and attack angle explain `PitchNet`'s pitch-level `whiff_given_swing` residual (`y_whiff - pn_p_whiff_given_swing`) on locked `2026` OOS (`331,731` swings)?
2. **Track B — Strictly Causal Catcher Framing × Called-Strike Residual & 2026 ABS Attenuation (`2,258,841` taken pitches, `2020–2026`):** Because pitch-level `csaa_pitch` encodes the realized outcome of that pitch (`y_cs - p_zone`), we NEVER use same-pitch `csaa_pitch` as a predictor. Instead, we construct **strictly causal pre-game catcher framing talent** `catcher_csaa_prior` as the Empirical-Bayes shrunk cumulative mean of `csaa_pitch` for catcher $c$ over strictly prior dates (`d < t`, prior strength $N_0 = 1,000$ taken pitches). We test whether `catcher_csaa_prior` explains `PitchNet`'s `cs_given_take` residual on locked `2026` OOS (`356,496` taken pitches), and whether the `2026` ABS challenge regime (`EXP-049`) measurably attenuated catcher-framing's explanatory slope relative to `2020–2025`.
3. **Track C — Batter-Season Biomechanics × `PitchNet+` Gold Profiles (`2023–2026`):** Materialize `data/gold/pitchnet_biomechanics_batter_profiles_2023_2026.parquet` and test whether lagged `2025` swing length / bat speed / attack angle adds incremental OOS predictive lift for `2026` Batter `Whiff%` and `K%` above `bat_pn_whiff_avoid_plus` and `actual_whiff` / `actual_k_rate`.

---

## 2. Population & Chronological Splits (Zero Leakage)

- **Source Views:** `v_statcast_pitchnet` inner-joined on `(game_pk, at_bat_number, pitch_number)` to `v_statcast_biomechanics` and `v_statcast` (`description` for exact swing/take/whiff/called-strike indicator verification).
- **Track A Splits (Tracked Swings, `bat_speed_dbl IS NOT NULL AND swing_length_dbl IS NOT NULL AND attack_angle_dbl IS NOT NULL`):**
  - Train: `2023–2024` (`461,740` swings)
  - Validation: `2025` (`330,352` swings)
  - Locked OOS Test: `2026` (`331,731` swings)
- **Track B Splits (Taken Pitches with `csaa_pitch IS NOT NULL`):**
  - Train: `2020–2024` (`1,548,696` taken pitches)
  - Validation: `2025` (`353,649` taken pitches)
  - Locked OOS Test: `2026` (`356,496` taken pitches)
- **Bootstrap Inference:** Deterministic date-clustered paired bootstrap (`2,000` resamples over `game_date`, `ORDER BY game_date`) for `ΔLogLoss` (in bps) and `ΔBrier` (in bps).

---

## 3. Pre-Registered Acceptance Criteria

1. **`AC1` (Track A — Swing Mechanics Lift on Locked `2026` OOS Swings):**
   - Adding `swing_length_dbl + bat_speed_dbl + attack_angle_dbl` (plus quadratic/interaction terms `bat_speed_dbl * swing_length_dbl`) to `logit(pn_p_whiff_given_swing)` reduces locked `2026` OOS Whiff-given-Swing LogLoss by `>= 25 bps` (`ΔLogLoss <= -25 bps`) with 95% date-clustered bootstrap CI upper bound `< 0`.
2. **`AC2` (Track B — Strictly Causal Catcher Framing Lift on Locked `2026` OOS Taken Pitches):**
   - Adding strictly causal `catcher_csaa_prior` (`d < t`, $N_0 = 1,000$) to `logit(pn_p_cs_given_take)` reduces locked `2026` OOS Called-Strike LogLoss with 95% date-clustered bootstrap CI upper bound `< 0`, and we report exact pre-ABS (`2020–2025`) vs ABS (`2026`) framing slope attenuation.

---

## 4. Deliverables & Artifacts

- **Script:** `models/59_pitchnet_biomechanics_and_framing_residuals.R` (`--smoke` and `--full` per `ADR-006`)
- **Gold Parquet (`ADR-001` ZSTD):**
  - `data/gold/exp059_pitchnet_biomechanics_residual_eval_2025_2026.parquet`
  - `data/gold/exp059_framing_slope_by_season_2020_2026.parquet`
  - `data/gold/pitchnet_biomechanics_batter_profiles_2023_2026.parquet`
- **4-Asset Dark Cyber Figures (`.png`, `.rds`, `.parquet`, `.html` + `site/assets/`):**
  - `models/fig59_1_swing_mechanics_whiff_surprise_surface.*` (2D `bat_speed × swing_length` heatmap of `PitchNet` Whiff Surprise across `1.12M` swings)
  - `models/fig59_2_biomechanics_framing_oos_lift_and_abs.*` (Locked `2026` OOS ΔLogLoss + 2020–2026 framing slope attenuation under 2026 ABS)
- **Q-CRISP Study + Lab (1:1 Parity):**
  - `site/analyses/59_pitchnet_biomechanics_and_framing_residuals.qmd`
  - `workbooks/lab59_pitchnet_biomechanics_and_framing_residuals.R`
  - `site/workbooks/lab59_pitchnet_biomechanics_and_framing_residuals.qmd`
- **Governance:** `ADR-058` in `DECISIONS.md`, `EXP-059` via `mlbr::lake_log_experiment()`, `proof_lake.R` upgraded to `30/30` (including Gold `PitchNet+` schema checks).
