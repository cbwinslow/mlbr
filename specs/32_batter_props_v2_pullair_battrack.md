# Spec 32: Batter HR & Total-Bases Props v2 — Dynamic In-Season Bat-Tracking, Pull-Air% & Opposing Pitcher Vulnerability (`EXP-032`)

## 1. Objective & Research Question
`EXP-017` (`p_hr_m2`, `p_tb2_m2`) and `EXP-019` (`ordered_tb_ladder_backtest_2024_2025.parquet`) priced daily Batter `1+ HR` and `2+ TB` props using **static prior-season** player baselines (`eb_iso`, `eb_hr`, `eb_slg`, `prior_bs`, `prior_blast`). Meanwhile:
- `EXP-024` (`ADR-020`) proved that **Pull-Air%** and **Park-Wall Geometry** drive large OOS home-run probability lift.
- `EXP-011` materialized pitch-level **Statcast Bat-Tracking Biomechanics** (`bat_speed_dbl`, `is_blast`, `is_squared_up` in `v_statcast_biomechanics`).
- `EXP-026` (`ADR-024`) proved that **strictly causal in-season state-space tracking** (`d.gdate < s.gdate`) unlocks substantial 2nd-half OOS lift on pitcher props.

`EXP-032` tests whether upgrading Batter `1+ HR` (`y_hr`) and `2+ TB` (`y_tb2`) props with **strictly causal in-season dynamic bat-tracking, Pull-Air%, Barrel%, and opposing starter vulnerability** beats the frozen `EXP-017` v1 baseline across all **`43,740`** locked `2025` OOS batter-game starts (full season & `Jul 1+` 2nd-half).

## 2. Strictly Causal In-Season Feature Engineering (`d.gdate < s.gdate`)
Using zero-copy DuckDB aggregation over `v_statcast` and `v_statcast_biomechanics` (`game_year IN (2024, 2025)`, `game_type = 'R'`), with exponential decay half-life $H = 90$ days and empirical-Bayes shrinkage to 2024 league means:
1. **Dynamic Bat-Tracking (`v_statcast_biomechanics`):**
   - `dyn_bat_speed` (shrunk to `71.5 mph`, prior weight `30` swings)
   - `dyn_blast_rate` (shrunk to `0.135`, prior weight `40` swings)
   - `dyn_sq_rate` (shrunk to `0.245`, prior weight `40` swings)
2. **Dynamic Batted-Ball Physics (`v_statcast`):**
   - `dyn_pull_air_rate` (pulled `spray_angle` & `launch_angle >= 10°`, shrunk to `0.265`, prior weight `40` BBE)
   - `dyn_barrel_rate` (exact MLB EV/LA barrel zone, shrunk to `0.078`, prior weight `40` BBE)
   - `dyn_hard_hit_rate` (`EV >= 95 mph`, shrunk to `0.385`, prior weight `40` BBE)
3. **Opposing Starter Dynamic Vulnerability (`v_statcast`):**
   - `opp_dyn_barrel_rate` (opposing starter's causal in-season barrel rate allowed, shrunk to `0.078`, prior weight `60` BBE)
   - `opp_dyn_hr_pa` (opposing starter's causal in-season HR/PA allowed, shrunk to `0.031`, prior weight `100` PA)

## 3. Strict Chronological Ablation Ladder (`2024` Train `n = 43,722` $\to$ Locked `2025` OOS `n = 43,740`)
Evaluated separately for `1+ HR` (`y_hr`) and `2+ TB` (`y_tb2`) via Log-Loss, Brier Score, ROC-AUC, and `Jul 1+` 2nd-Half Log-Loss:
1. `M0_v1_Static_EXP017`: Frozen `EXP-017` predictions (`p_hr_m2`, `p_tb2_m2`).
2. `M1_v2_Dyn_BatTrack`: `M0` logit offset + causal `dyn_bat_speed`, `dyn_blast_rate`, `dyn_sq_rate`.
3. `M2_v2_Plus_PullAir_Barrel`: `M1` + causal `dyn_pull_air_rate`, `dyn_barrel_rate`, `dyn_hard_hit_rate`, and `pf_hr_hand * dyn_pull_air_rate`.
4. `M3_v2_Full_Matchup_OppPitch`: `M2` + opposing starter `opp_dyn_barrel_rate` and `opp_dyn_hr_pa`.

## 4. Verification & Acceptance Gates
- `models/32_batter_props_v2_pullair_battrack.R` supports `--smoke` (<15s) and `--full` (100% locked 2025 OOS, `43,740` batter-games).
- Zero-leakage assertion: every in-season window satisfies `d.gdate < s.gdate`.
- Gold Parquets: `data/processed/batter_props_v2_ablation_2025.parquet` & `data/processed/slate_v2_batter_props_2025.parquet`.
- 4-Asset Dark Cyber figures (`.rds < 5 MB`): `bpv32_01_oos_ablation_lift` & `bpv32_02_pullair_batspeed_hr_surface`.
- Full Q-CRISP parity: Study 32 + Lab 32 (`32/32` parity) + `ADR-030` + `experiments/registry.json`.
