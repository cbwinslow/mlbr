# SPEC-60: Unified Multi-Modal Level 2 Projection Ensemble (Marcel + Age + PitchNet+ + Biomechanics + Tunneling) & 2027 Pre-Season Projections

- **Experiment ID:** `EXP-060`
- **Tier:** Level 2 — Unified Player Projections (synthesizing Level 1 `v_statcast_pitchnet`, `v_statcast_biomechanics`, `v_statcast_tunneling`, and `v_chadwick_register`)
- **Related ADRs:** `ADR-001`, `ADR-005`, `ADR-055`, `ADR-056`, `ADR-057`, `ADR-058`
- **Date:** 2026-12-09
- **Status:** COMPLETED (`AC1 = PASS`, `AC2 = PASS` — `5/6` locked 2026 OOS targets `CI < 0`, `0` regressions)

---

## 1. Objective & Cross-Model Synthesis

Across `EXP-057`, `EXP-058`, and `EXP-059`, we independently validated four distinct signal families in the `mlbr` lake:
1. **Multi-Year Empirical Bayes (`Marcel` 5/4/3)** + **Age Curves (`v_chadwick_register` `birth_year`)**
2. **Neural Pitch Physics (`v_statcast_pitchnet`, `4.96M` pitches, `2020–2026`)**: `pn_csw_plus`, `pn_whiff_plus`, `pn_exec_plus` (pitchers) and `bat_pn_whiff_avoid_plus`, `bat_pn_csw_avoid_plus`, `bat_pq_faced_plus` (batters)
3. **Hawk-Eye Biomechanics (`v_statcast_biomechanics`)**: `avg_bat_speed`, `avg_swing_length`, `avg_attack_angle`, `squared_up_rate`, `blast_rate` (`2023–2026` batters) and `avg_ivb_above_slot`, `avg_arm_angle` (`2020–2026` pitchers)
4. **Pitch Tunneling & Deception (`v_statcast_tunneling`, `2020–2026`)**: `avg_break_to_tunnel`, `avg_tunnel_dist_in`, `avg_delta_velo_mph`, `chase_rate`

`EXP-060` combines all four layers inside a strictly chronological, L2-regularized Ridge + Convex Ensemble architecture (`M0_Marcel_Expanded` vs `M1_Marcel_PitchNet` vs `M2_Unified_Ridge` vs `M3_Convex_Ensemble`) and materializes the production **`2027` Pre-Season Pitcher and Batter Projection Tables** in `data/gold/`.

---

## 2. Models & Strict Chronological Splits (Zero Leakage)

- **Expanded `M0_Marcel_Expanded` Grid (Fixing `EXP-058` Upper-Bound Saturation):**
  - `K%` prior strength $N_0 \in \{100, 200, 400, 800, 1200, 1600, 2400\}$ PA
  - `CSW%` / `Whiff%` prior strength $N_0 \in \{500, 1000, 2000, 4000, 6000, 8000\}$ pitches
  - Tuned strictly on `2025` validation; frozen for locked `2026` OOS.
- **`M1_Marcel_PitchNet`:** OLS on `marcel_pred` + strictly lagged (`t-1`) `PitchNet+` components (`EXP-058` champion).
- **`M2_Unified_Ridge`:** Closed-form standardized L2 Ridge regression ($\hat{\boldsymbol{\beta}} = (\mathbf{Z}^\top \mathbf{Z} + \lambda \mathbf{I})^{-1} \mathbf{Z}^\top (\mathbf{y} - \bar{y})$, intercept unpenalized) with $\lambda \in \{0.1, 1, 5, 15, 50, 150, 500\}$ selected strictly on `2025` validation:
  - **Pitchers (`2021–2024` train → `2025` val → `2026` locked OOS):** `marcel_pred`, `age_c`, `age_over_29`, `lag1_pn_csw_plus`, `lag1_pn_whiff_plus`, `lag1_pn_exec_plus`, `lag1_ivb_above_slot`, `lag1_arm_angle`, `lag1_break_to_tunnel`, `lag1_tunnel_dist_in`, `lag1_delta_velo_mph`, `lag1_chase_rate`.
  - **Batters (`2024` train → `2025` val → `2026` locked OOS, because bat tracking starts in `2023`):** `marcel_pred`, `age_c`, `age_over_29`, `lag1_bat_pn_whiff_avoid_plus`, `lag1_bat_pn_csw_avoid_plus`, `lag1_bat_pq_faced_plus`, `lag1_avg_bat_speed`, `lag1_avg_swing_length`, `lag1_avg_attack_angle`, `lag1_squared_up_rate`, `lag1_blast_rate`.
- **`M3_Convex_Ensemble`:** Validation-selected convex stack $w \cdot \hat{y}_{M1} + (1 - w) \cdot \hat{y}_{M2}$ with $w \in \{0, 0.25, 0.50, 0.75, 1.00\}$ tuned strictly on `2025` validation, frozen for locked `2026` OOS.
- **Inference:** Deterministic `ORDER BY` + 2,000-resample paired bootstrap 95% CIs on `ΔRMSE` (`M3 - M0` and `M2 - M0`).

---

## 3. Pre-Registered Acceptance Criteria

1. **`AC1` (Pitcher Multimodal OOS Lift):** `M3_Convex_Ensemble` beats `M0_Marcel_Expanded` on locked `2026` OOS across all 3 Pitcher targets (`K%`, `CSW%`, `Whiff%`) with 95% paired bootstrap `CI_high < 0`.
2. **`AC2` (Batter Multimodal Breakthrough):** `M3_Convex_Ensemble` (combining `Marcel + Age + PitchNet+ + Bat-Tracking Biomechanics`) beats `M0_Marcel_Expanded` on locked `2026` OOS for **both Batter `K%` AND Batter `Whiff%`** (`CI_high < 0`), upgrading Batter `K%` from neutral in `EXP-058` to statistically significant, with zero significant regressions on any target.

---

## 4. Deliverables

- **Script:** `models/60_unified_level2_multimodal_ensemble.R` (`--smoke` and `--full`)
- **Gold Parquet (`ADR-001` ZSTD):**
  - `data/gold/exp060_unified_level2_ensemble_benchmark_2025_2026.parquet`
  - `data/gold/projections_2027_pitchers_unified.parquet`
  - `data/gold/projections_2027_batters_unified.parquet`
- **4-Asset Dark Cyber Figures (clean `globalenv()` helpers, `.png`/`.rds`/`.parquet`/`.html` + `site/assets/`):**
  - `models/fig60_1_multimodal_level2_oos_ladder.*`
  - `models/fig60_2_2027_preseason_projections_frontier.*`
- **Study 60 + Lab 60 (`60/60` Parity):** `site/analyses/60_*.qmd`, `workbooks/lab60_*.R`, `site/workbooks/lab60_*.qmd`, `ADR-059`, `EXP-060`.
