# SPEC-78: `PECOTA-Bio v2` — Competing-Risks Injury vs. Skill Collapse, Start-by-Start Velocity Slope & Hawk-Eye `ISO` Bridge (`EXP-078`)

- **Experiment ID:** `EXP-078-PECOTA-BIO-V2-COMPETING-RISKS`
- **Tier:** Tier 2 (Player Projections & Aging Curves) consuming Tier 1 Hawk-Eye Biomechanics (`v_statcast_biomechanics`) & Pitch Telemetry (`v_statcast_features`)
- **Status:** Pre-Registered Spec (`2026-12-15`)
- **Branch / Worktree:** `exp/078-pecota-bio-v2` (`../mlbr-exp078-pecota-bio-v2`)
- **Predecessor:** `EXP-077` / `ADR-076` (`specs/77_pecota_bio_aging_cliffs.md`)
- **Companion Deliverables:** `models/78_pecota_bio_v2_competing_risks.R`, `site/analyses/75_pecota_bio_v2_competing_risks.qmd`, `workbooks/lab75_pecota_bio_v2_competing_risks.R`, `site/workbooks/lab75_pecota_bio_v2_competing_risks.qmd`, `ADR-077`

---

## 1. Scientific Motivation & `/srv/kb` Literature Grounding

`EXP-077` (`ADR-076`) demonstrated consistent directional gains across all primary tasks on locked `2026` OOS (`REJECTED` under 1-season clustered MDE) and surfaced a validated secondary discovery on Hitter `ISO (t+1)` (`-22.8 bps`, `p = 0.988`). Two structural limitations in `EXP-077` directly motivate `EXP-078`:

1. **Competing Risks Conflation:** `EXP-077` collapsed **workload/IL collapse** (`BF/PA <= 50%`) and **healthy skill decline** (`BF/PA > 50%` with `>= 1 SD` rate drop) into a single binary target. In sports injury epidemiology (`[PMC Time-to-Event Part 2, 823db7a027dd9429]`, citing Andersen & Keiding 2012 *Stat Med*), acute injury/attrition and gradual performance decline are **competing risks** with distinct covariate hazards.
2. **Coarse Intra-Season Trajectory Features:** `EXP-077` used only H2-minus-H1 velocity differences. True physiological wear manifests as a **start-by-start OLS velocity slope**, **late-season velocity trough** (last 5 appearances minus season mean), **arm-angle drift slope**, **pitch-mix Jensen-Shannon divergence (JSD)** (repertoire compensation between H1 and H2), and workload intensity (`[BP PAP Part 2, 2f63d0944e730b97]`; `[Oeding 2024, 5a00fa9a6d992f30]`; `[Sutter 2017, b9545435cb6c9c78]`; `[Richards 2026, df231002feab49d8]`; `[Langford 2026, 13a9c73e2157fdc7]`).
3. **Clean Hawk-Eye `ISO` Power Bridge:** `EXP-077` showed pitcher-trained `PitchNet v2.1` (`M2`) *degraded* hitter `wOBA` and Cliff LogLoss (`ADR-076`). `EXP-078` tests a pure **Hawk-Eye Bat-Tracking `ISO` Bridge** (`bat_speed`, `bat_speed_p90`, `fast_swing_rate >= 75 mph`, `blast_rate`, `swing_length`, month-by-month `bat_speed_slope_mo`; `[Powers 2025, 1b792d9d4a6d5459]`) with zero pitcher-trained neural features.

---

## 2. Competing-Risks State Space & Strictly Causal Cohorts

Both cohorts use uniform `v_statcast_features` (`game_type = 'R'`) + `v_statcast_biomechanics` + `v_chadwick_register` with strict `LEFT JOIN` survivorship control (`0`-BF / `0`-PA lost seasons always retained).

### Mutually Exclusive 3-State Outcome in Season $t+1$
- **`S0` (Healthy Stable):** $\text{Workload}_{t+1} > 0.50 \cdot \text{Workload}_t$ AND $\Delta \text{Rate}_{t+1} > -\sigma_{\text{train}}$.
- **`S1` (Workload / IL Collapse):** $\text{Workload}_{t+1} \le 0.50 \cdot \text{Workload}_t$ (includes `0` BF / `0` PA lost seasons).
- **`S2` (Healthy Skill Cliff):** $\text{Workload}_{t+1} > 0.50 \cdot \text{Workload}_t$ AND $\Delta \text{Rate}_{t+1} \le -\sigma_{\text{train}}$.

where $\sigma_{\text{train}}$ is frozen strictly on `train` (`K-BB%` for Cohort A Pitchers `2020–2023 -> 2021–2024`; `wOBA` for Cohort B Hitters `2023 -> 2024`).

### Strictly Causal Temporal Splits
- **Cohort A — Pitchers (`BF_t >= 100`, `n_ff >= 30`, `>= 4` games with fastballs):**
  - Train: `2020–2023 -> 2021–2024` | Val: `2024 -> 2025` | **Locked OOS: `2025 -> 2026`**
- **Cohort B — Hitters (`PA_t >= 150`, `>= 50` tracked swings):**
  - Train: `2023 -> 2024` | Val: `2024 -> 2025` | **Locked OOS: `2025 -> 2026`**

---

## 3. Fine-Grained Trajectory Features (Strictly `game_year <= t`)

### Pitcher Intra-Season Trajectory & Arsenal Compensation (`M1_BioTraj`)
1. `v_ff_slope_30d`: OLS slope of game-level mean fastball velocity (`FF/SI/FC`) vs. `days_since_season_start / 30` (mph per 30 days).
2. `v_ff_last5_diff`: Mean fastball velocity in the pitcher's last 5 regular-season appearances minus full-season mean fastball velocity.
3. `arm_angle_slope_30d`: OLS slope of game-level mean Hawk-Eye `arm_angle` vs. `days / 30` (deg per 30 days).
4. `pitch_mix_jsd`: Jensen-Shannon Divergence between H1 (months `<= 6`) and H2 (months `>= 7`) pitch-type usage distributions (`FF`, `SI`, `FC`, `SL/ST`, `CU/KC`, `CH/FS`, `OTHER`), measuring mid-season mechanical/arsenal compensation.
5. `pitches_per_game_max` & `max_pitches_share_95`: Workload intensity / stress proxies (`[BP PAP Part 2]`).
6. Plus core season-$t$ levels & YoY deltas from `EXP-077` (`v_ff`, `dv_ff_yoy`, `ext_ff`, `dext_yoy`, `spin_ff`, `arm_angle`, `arm_angle_sd`, `ivb_above_slot`, `age_c * dv_ff_yoy`).

### Hitter Intra-Season Bat-Tracking Trajectory & Power Bridge (`M1_BioTraj` & `M1_Bio_ISO`)
1. `bat_speed_p90`: 90th-percentile competitive swing bat speed (`QUANTILE_CONT(bat_speed_dbl, 0.90)`).
2. `fast_swing_rate`: Fraction of tracked swings with `bat_speed_dbl >= 75.0 mph`.
3. `bat_speed_slope_30d`: OLS slope of monthly/game bat speed vs. `days / 30` (mph per 30 days).
4. `blast_rate_h2_minus_h1`: Within-season blast-rate trajectory.
5. Plus core levels & YoY deltas (`bat_speed`, `swing_length`, `sq_rate`, `blast_rate`, `dbat_speed_yoy`, `dswing_len_yoy`, `has_yoy_bio`).

---

## 4. Nested Model Ladder & Pre-Registered Promotion Gate

All models fit via L2 Ridge (`glmnet`, $\alpha = 0$; `family = "multinomial"` for 3-state competing risks, `family = "gaussian"` for `ISO` bridge), with $\lambda$ tuned strictly on Validation (`2024 -> 2025`), refit on `train + val`, and evaluated once on locked `2025 -> 2026` OOS using **4,000-replicate player-clustered bootstrap** (`seed = 2026078`).

- **Competing-Risks Ladder (Pitchers & Hitters):**
  - `M0`: Marcel + Chronological Age + Workload baseline
  - `M1_BioTraj`: `M0` + Fine-Grained Biomechanics & Intra-Season Trajectory features
  - `M3_Full`: `M1_BioTraj` + `PitchNet v2.1` (Pitchers only; omitted for Hitters per `ADR-076`!)
  - **Metrics:** Multiclass 3-state LogLoss, cause-specific `S1` (Workload Collapse) LogLoss & AUC, and cause-specific `S2` (Healthy Skill Cliff) LogLoss & AUC.
- **Dedicated Hitter `ISO` Power Bridge (Surviving `PA_{t+1} >= 150`):**
  - `M0_ISO`: Marcel `ISO` (`5/4/3` regressed) + Age + `log_pa` + `k_pct` + `marcel_woba`
  - `M1_Bio_ISO`: `M0_ISO` + Pure Hawk-Eye Bat-Tracking (`bat_speed`, `bat_speed_p90`, `fast_swing_rate`, `blast_rate`, `sq_rate`, `swing_length`, `bat_speed_slope_30d`, `dbat_speed_yoy`)
- **Pre-Registered Gate:**
  - **`VALIDATED`:** At least one competing-risks LogLoss (`Multiclass`, `S1`, or `S2`) clears `95% clustered CI hi < 0` vs. `M0` AND `M1_Bio_ISO` clears `95% CI hi < 0` on locked `2026` OOS.
  - **`PARTIAL`:** Exactly one of the two gates clears `95% CI hi < 0` (e.g., `M1_Bio_ISO` passes while competing-risks spans zero).
  - **`REJECTED`:** Neither gate clears `95% CI hi < 0`.
