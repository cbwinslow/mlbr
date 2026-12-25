# Spec 97: `PitchNet-Bat` — Batter-Centric Hawk-Eye Swing-Tracking, Pitch Recognition & Multi-Tier Projection Audit (`EXP-097`)

> **Status:** ACTIVE | **Experiment ID:** `EXP-097` | **Study / Lab:** Study 93 / Lab 93
> **Tiers Impacted:** Tier 1 (Silver Telemetry) → Tier 2 (`PECOTA-Bio v3`) → Tier 4 (`C99` Matchups) → Tier 5 (`KXMLBKS` / `KXMLBHIT` / `KXMLBHR`)

---

## 1. Literature Grounding (`/srv/kb`)
- **Swing-Decision Optimization:** `[Zhan 2025, f9271aca6dcfd741]` (*Strategic Swinging Model: Building a Model That Optimizes Swinging Decisions in Baseball*) formalizes pitch-level swing-vs-take decisions via expected run value conditional on count, strike-zone geometry, and pitch dynamics; `[Huang 2020, d4db0a3b6d4073d6]` and `[Olubayode 2025, 0685b88130babb9e]` model strike likelihood from pitch kinematics and batter handedness.
- **Swing Kinematics & Contact Physics:** `[Bannister 2024, 85aa08600ee79d2e]` (*Kinematic Sequencing Of A Baseball Swing: Does Segment Order Influence Exit Velocity?*) highlights that raw segment order alone does not govern exit velocity once bat-head speed and plane geometry are controlled.
- **Empirical Bayes Shrinkage & Selection Bias:** `[Efron 1975, bdad99f7328c6d07]`, `[Gu 2016, eb7f0f472f11ce30]`, and `[Pericchi 2026, 11ff9a5f9a7d4eb1]` establish optimal shrinkage for baseball rate traits; `[Cawley 2010, db01ac8fabef3064]` mandates strict outer chronological holdouts to prevent hyperparameter selection bias.

---

## 2. Population & Data Sources
Full-population regular-season Statcast (`game_type = 'R'`, `2023–2026`) joining four lake views on immutable composite key `(game_pk, at_bat_number, pitch_number)`:
- `v_statcast` inner-joined with `v_statcast_features` and `v_statcast_pitchnet_v21` (`2,850,590` pitches — `0.4%` dropped vs. raw `2,861,903` where PitchNet v2.1 features are absent; `1,119,037` Hawk-Eye tracked swings with `bat_speed`, `swing_length`, `attack_angle`, `attack_direction`, `swing_path_tilt`, `intercept_ball_minus_batter_pos_x_inches`, `intercept_ball_minus_batter_pos_y_inches`; cast via `TRY_CAST(... AS DOUBLE)`).
- `v_statcast_features` (`vaa`, `haa`, `is_swing`, `is_whiff`, `is_in_zone`, `is_chase`, `attack_zone`).
- `v_statcast_biomechanics` (`is_squared_up`, `is_blast`, `sq_ratio`).
- `v_statcast_pitchnet_v21` (pitcher-only `pn21_p_swing`, `pn21_p_whiff`, `pn21_p_cs`, `pn21_p_k`, `pn21_p_in_play`, `pn21_ewoba_bip`).

---

## 3. Mathematical Specification

### 3.1 Stage 1 — Pitch-Level Swing Decision Value Added (`SD+`)
On each pitch $i$ in target season $y \in \{2024, 2025, 2026\}$, fit two strictly **prior-season** (`< y`) OLS/Ridge expected run-value models on `delta_run_exp`:
- $\widehat{\text{RV}}_{\text{swing}}(i)$ fitted on prior-season swings ($S = 1$) using `(balls, strikes, is_in_zone, pn21_p_whiff, pn21_ewoba_bip, vaa, release_speed)`.
- $\widehat{\text{RV}}_{\text{take}}(i)$ fitted on prior-season takes ($S = 0$) using `(balls, strikes, is_in_zone, pn21_p_cs, vaa, release_speed)`.

Define pitch-level **Swing Decision Run Value Added** (in runs per pitch, scaled to runs/100 pitches at season level):
$$\text{SD\_RV}_i = (S_i - \text{pn21\_p\_swing}_i) \cdot \bigl(\widehat{\text{RV}}_{\text{swing}}(i) - \widehat{\text{RV}}_{\text{take}}(i)\bigr)$$
Along with PitchNet-residualized discipline components:
- `O_Chase_Resid`: $(S_i - \text{pn21\_p\_swing}_i)$ on out-of-zone pitches (`is_in_zone = 0`; lower = better discipline).
- `Z_Swing_Resid`: $(S_i - \text{pn21\_p\_swing}_i)$ on in-zone pitches (`is_in_zone = 1`; higher = more aggressive on strikes).

### 3.2 Stage 2 — Contact & Bat-Pitch Vertical Plane Alignment (`Bat2Ball+`)
On every Hawk-Eye tracked swing ($S_i = 1$, `bat_speed IS NOT NULL`):
- **Vertical Plane Mismatch:** $\Delta\theta_{\text{plane},i} = |\text{attack\_angle}_i + \text{vaa}_i|$ (since `vaa` is negative for downward pitch flight, mean `-6.40°`, and `attack_angle` is positive for upward bat travel, mean `+9.07°`, $\Delta\theta_{\text{plane},i} = 0^\circ$ is exact co-planar alignment).
- **PitchNet-Residualized Contact Skill:**
  $$\hat{p}_{\text{whiff}|S,i} = \text{clip}\!\left(\frac{\text{pn21\_p\_whiff}_i}{\max(\text{pn21\_p\_swing}_i, 0.05)},\; 0.01,\; 0.99\right), \quad C_i^{\text{resid}} = (1 - \text{is\_whiff}_i) - (1 - \hat{p}_{\text{whiff}|S,i})$$
- **Mechanistic Whiff Model (`M_whiff_HE`):** Chronological logistic regression (`2024` → `2025`, `2024–2025` → `2026` locked test) predicting `is_whiff` from `qlogis(p_whiff_cond_pn21)` + `(bat_speed, swing_length, attack_angle, swing_path_tilt, plane_mismatch, intercept_x, intercept_y, balls, strikes)` vs. `M_whiff_PN21` (`qlogis(p_whiff_cond_pn21)` + count).

### 3.3 Stage 3 — Hawk-Eye Contact Damage Model (`BatPower_HE+`)
On the complete-case intersection of Hawk-Eye tracked batted balls in play (`woba_denom > 0`, finite `xwoba_evla`, `is_squared_up`, `is_blast`, `sq_ratio`; `n = 114,907` in `2026`), fit chronological linear/quadratic models (`2024–2025` → `2026` locked test) predicting realized `woba_value`:
- `B0_PitchNet`: `pn21_ewoba_bip`
- `B1_HawkEye_Kinematics`: `pn21_ewoba_bip` + `bat_speed` + `I(bat_speed^2)` + `swing_length` + `attack_angle` + `I(attack_angle^2)` + `I(attack_angle >= 5 & attack_angle <= 20)` + `plane_mismatch` + `attack_direction` + `swing_path_tilt` + `intercept_x` + `intercept_y` (pure pre-impact/impact kinematics, **zero** `EV/LA`!)
- `B2_HawkEye_Impact`: `B1` + `is_squared_up` + `is_blast` + `sq_ratio`
- `B3_EV_LA_Ref`: `estimated_woba_using_speedangle` (post-impact benchmark)

### 3.4 Empirical Bayes Batter-Season Trait Panel (`2024–2026`)
For every batter-season, compute variance-component Empirical Bayes shrunk traits using year-specific prior `k_eb` (`y - 1` harmonic-mean odd/even split-half $N_{50}$ clamped to `[10, 1500]` for `2025` and `2026`; fixed conservative `k = 50` for `2024`):
- `sd_rv_eb` (runs/100 pitches), `o_chase_resid_eb`, `z_swing_resid_eb`, `b2b_resid_eb`, `plane_mismatch_eb`, `bat_power_he_eb`, `bat_speed_90p_eb` (90th-percentile bat speed), `fast_swing_rate_eb` ($\ge 75$ mph), `ideal_aa_rate_eb` ($\text{attack\_angle} \in [5^\circ, 20^\circ]$), `intercept_y_eb`.

---

## 4. Pre-Registered Evaluation Gates (`N_BOOT = 4,000`)

1. **Gate 1 (Tier 1 Pitch-Level Mechanistic Lift, Locked `2026`, Game-Clustered Bootstrap):**
   - `M_whiff_HE` beats `M_whiff_PN21` on `2026` swing-whiff Log-Loss (`delta_ll_bps < 0`, `ci_hi < 0`).
   - `B1_HawkEye_Kinematics` beats `B0_PitchNet` on `2026` BIP `woba_value` RMSE (`delta_rmse_bps < 0`, `ci_hi < 0`).
2. **Gate 2 (Split-Half Reliability & Stabilization):**
   - Report odd/even-game Spearman-Brown $r_{SB}$ and stabilization $N_{50}$ for all `PitchNet-Bat` traits vs. traditional `wOBA`, `K%`, `BB%`, `ISO`, `xwOBA`, `Barrel%` (`PA >= 250`).
3. **Gate 3 (Tier 2 `PECOTA-Bio v3` Next-Season Lift, Locked `2025 → 2026`, Denominator-Weighted Player-Clustered Bootstrap):**
   - Train strictly on `2024 → 2025` (`PA_t >= 150`, `PA_{t+1} >= 150`, weighted by target denominator `PA`/`AB`/`woba_denom`), evaluate on locked `2025 → 2026` for 5 targets (`k_rate`, `bb_rate`, `iso`, `woba`, `hit_rate`) using **symmetric Ridge (`cv.glmnet`, `alpha = 0`, 5-fold inner CV on `2024 → 2025`, `penalty.factor = 0` ONLY on Marcel prior)** across all 3 models:
     - `M0_PECOTA_Base`: Marcel target + Age (`age_c`, `age_over30`) + `PitchNet v2.1` batter leaderboards (`pn_ew_z`, `pn_hr_z`, `pn_k_z`).
     - `M1_PECOTA_Bio_v3`: `M0` + `EXP-089` simple Hawk-Eye averages (`bs_z`, `sl_z`, `bl_z`).
     - `M2_PitchNet_Bat`: `M1` + `PitchNet-Bat` 3-stage EB traits (`sd_rv_eb`, `o_chase_resid_eb`, `z_swing_resid_eb`, `b2b_resid_eb`, `plane_mismatch_eb`, `bat_power_he_eb`, `bat_speed_90p_eb`, `fast_swing_eb`, `ideal_aa_eb`, `intercept_y_eb`).
   - **Promotion Criterion:** `M2_PitchNet_Bat` beats `M1_PECOTA_Bio_v3` (`delta_rmse_bps < 0`, `ci_hi < 0`) on at least one core target without degrading any target (`ci_lo <= 0`).
4. **Gate 4 (Tier 5 `2026` Strictly Pre-Game 9-Man Starting Lineup K-Resistance Bridge):**
   - For **all** `2026` regular-season starting pitcher appearances (`bf >= 1`, zero post-outcome `bf >= 9` censoring), extract the strictly pre-game first 9 distinct starting batters in batting order and compute unweighted 9-man lineup average K-rate from:
     - `L0_Marcel_K`: Prior-season (`2025`) Marcel `K%`.
     - `L1_PitchNet_Bat_K`: Locked `M2_PitchNet_Bat` projected `2026` `K%` (trained strictly on `2024 → 2025`, zero `2026` leakage).
   - Controlling for strictly causal `d < game_date` starter prior `K%` (all `2025` + prior `2026` dates, starts + relief), evaluate `BF`-weighted `2026` H2 starter `K / BF` RMSE and Negative Binomial (`MASS::glm.nb`, `ADR-012`/`ADR-027` overdispersion) strike-rung (`4–7 K`) Log-Loss (game-clustered bootstrap `N_BOOT = 4,000`).

---

## 5. Deliverables
- Script: `models/97_pitchnet_bat_hawkeye.R` (`--smoke` & `--full`)
- Gold Parquets (`data/processed/exp097_*.parquet`, ZSTD, `ADR-021`-clean):
  - `exp097_pitch_level_eval.parquet`
  - `exp097_reliability_stabilization.parquet`
  - `exp097_batter_traits_2024_2026.parquet`
  - `exp097_tier2_projection_oos.parquet`
  - `exp097_tier5_lineup_k_bridge.parquet`
- Summary JSON: `models/exp097_summary.json`
- 3 Dark Cyber 4-Asset Figures (`.png`, `.rds`, `.parquet`, `.html` via native `plotly::plot_ly()`):
  - `models/fig_97_reliability_stabilization.*`
  - `models/fig_97_tier2_oos_lift.*`
  - `models/fig_97_bat_plane_and_lineup_k.*`
- Q-CRISP Study 93 (`site/analyses/93_pitchnet_bat_hawkeye.qmd`), Lab 93 (`workbooks/lab93_pitchnet_bat_hawkeye.R` + `site/workbooks/lab93_pitchnet_bat_hawkeye.qmd`), `ADR-097` in `DECISIONS.md`, `experiments/registry.json`.
