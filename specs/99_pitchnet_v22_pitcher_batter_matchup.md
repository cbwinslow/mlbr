# Spec 99: `PitchNet v2.2` — Joint Pitcher × Batter Matchup Model & Live `KXMLBKS` Bridge (`EXP-099`)

> **Status:** ACTIVE | **Experiment ID:** `EXP-099` | **Study / Lab:** Study 95 / Lab 95 | **Linear:** `CLO-361`
> **Tiers Impacted:** Tier 1 (Atomic Pitch Telemetry) → Tier 4 (`C99` Matchup Engine) → Tier 5 (`KXMLBKS` Live Strikeout Props)

---

## 1. Literature & Extracted Formula Grounding (`/srv/kb`)
- **Paired-Competition Bilinear Interaction Model (`[Király 2017, 62954ab098c2997e]`):**
  $$L_{ij} = \langle \lambda^{(ij)}, X_{ij}\rangle + \langle \beta^{(i)}, X_i\rangle + \langle \gamma^{(j)}, X_j\rangle + \alpha, \qquad \ell(\theta_i, \theta_j \mid Y_{ij}) = Y_{ij}\log(p_{ij}) + (1 - Y_{ij})\log(1 - p_{ij})$$
  Decomposes every pitcher-batter pitch outcome into pitcher/pitch physics ($\beta^{(i)}$ via `PitchNet v2.1`), batter skill ($\gamma^{(j)}$ via strictly prior-season `PitchNet-Bat`), and explicit pitch × batter matchup interactions ($\lambda^{(ij)}$).
- **Supporting Literature:** `[Zhan 2025, f9271aca6dcfd741]` (pitch-level swing optimization), `[Brill 2024, 32cf2a883fccbe21]` (empirical Bayes variance-component shrinkage for starting pitchers), `[Holý 2026, 4fa288e9e3040efe]` (score-driven logistic rating updates), `[Soto-Valero 2016, 0105ef23b0d35a3c]`, and `[Sievert 2014, d2e71ad7f595bcd8]`.

---

## 2. Population & Strictly Causal Feature Construction
Full-population regular-season Statcast (`game_type = 'R'`, `2025–2026`) inner-joined with `v_statcast_features` and `v_statcast_pitchnet_v21` on `(game_pk, at_bat_number, pitch_number)`:
- **Training Fold (`2025`):** `~709,700` pitches joined strictly to **`2024`** batter traits from `data/processed/exp097_batter_traits_2024_2026.parquet` (missing/rookie batters receive explicit `has_prior_bt = 0` indicator + `2024` league-mean trait values).
- **Locked Holdout Fold (`2026`):** `~714,000` pitches joined strictly to **`2025`** batter traits (zero `2026` batter trait leakage).
- **Three Nested Model Specifications (fit strictly on `2025`, evaluated on locked `2026`):**
  1. **`M0_PitchNet_v21` (Pitcher-Only Baseline):** `qlogis(pn21_p_*)` + count (`factor(balls) + factor(strikes)`) + `is_in_zone` + `vaa` + `same_hand` (platoon).
  2. **`M1_Additive_Bat` (+ Prior-Season Batter Main Effects):** `M0` + `has_prior_bt` + `k_rate_prev`, `bb_rate_prev`, `sd_rv_eb`, `o_chase_resid_eb`, `z_swing_resid_eb`, `b2b_resid_eb`, `plane_mismatch_eb`, `bat_power_he_eb`, `bat_speed_90p_eb`, `swing_length_eb`, `fast_swing_eb`, `ideal_aa_eb`, `intercept_y_eb`, `blast_rate_eb`.
  3. **`M2_PitchNet_v22` (+ Strict Hierarchical Pitch × Batter Interactions):** `M1` + common interactions (`is_in_zone:o_chase_resid_eb`, `is_in_zone:z_swing_resid_eb`, `vaa:ideal_aa_eb`, `vaa:plane_mismatch_eb`, `same_hand:o_chase_resid_eb`, `same_hand:b2b_resid_eb`) + task-specific `base_logit` interaction (`logit_sw_pn21:o_chase`, `logit_wh_pn21:b2b`, `logit_cs_pn21:o_chase`, `logit_k_pn21:b2b`, `pn21_ewoba_bip:bat_speed_90p`), preserving strict hierarchical marginality ($M_0 \subset M_1 \subset M_2$). Note: `pn21_p_whiff` and `pn21_p_cs` in `v_statcast_pitchnet_v21` are used directly as already-conditional probabilities.

---

## 3. Pre-Registered Evaluation Gates (`N_BOOT = 4,000`, `game_pk`-Clustered via `mlbr::mlbr_boot_metric_delta()`)

1. **Gate 1 (Tier 1 Locked `2026` Multi-Task Pitch Lift across 5 Targets):**
   - `T1_Swing`: `is_swing` Log-Loss on all `2026` pitches (`~714k`).
   - `T2_Whiff_Given_Swing`: `is_whiff` Log-Loss on all `2026` swings (`~335k`).
   - `T3_CS_Given_Take`: `is_called_strike` Log-Loss on all `2026` takes (`~379k`).
   - `T4_K_Given_2Strikes`: `is_k_pitch` Log-Loss on all `2026` 2-strike pitches (`~212k`).
   - `T5_BIP_wOBA`: `woba_value` RMSE on all true `2026` balls in play (`type == 'X' & woba_denom > 0`, `~123k`).
   - **Promotion Gate:** Report exact task-level promotion (`ci_hi_bps < 0` vs both `M0` and `M1`) honestly per target (routing `PitchNet v2.2` only to tasks that clear the strict OOS gate).
2. **Gate 2 (Mechanistic Interaction Surface Validation):**
   - Quantify `Zone × Chase` swing-rate divergence and `Pitch Whiff × Batter Contact` 2-strike `P(K)` divergence on locked `2026` pitches.
3. **Gate 3 (Tier 5 Live `2026 H2` `KXMLBKS` Bridge — Real `2026` Kalshi Quotes):**
   - Using `R/live_kprop_research.R` (`build_live_kprop_checkpoints()`, `kxmlbks_first_quotes()`), construct strictly causal `H1` (`< 2026-07-01`) → locked `H2` (`>= 2026-07-01`) end-of-inning starter checkpoints (`I = 1:5`).
   - Attach strictly causal cumulative starter `PitchNet v2.2` expected K & whiff features (`pn22_k_cum`, `pn22_wh_cum`, carried forward across 0-swing innings) to `mlbr::fit_live_hook_survival(..., stage2_extra_terms = ...)` and report both `S2 vs S0` and direct `S2 vs S1` ablations.
   - Evaluate locked `2026 H2` strike-level Log-Loss (`game_pk`-clustered `N_BOOT = 4,000`) and executable `M4 T5_NO_Only` with **strict two-stage `q0` (`t = 0` signal & Kelly sizing) → `q20` (`ts_q0 + 20s` fill, `1c` IOC, `ADR-023` `0.5x` fee, `Q_max = 25`)** ROI, Calmar, and `ADR-085` game-clustered Shafer $E_T^{\text{clus}}$.

---

## 4. Deliverables
- Script: `models/99_pitchnet_v22_pitcher_batter_matchup.R` (`--smoke` & `--full`)
- Gold ZSTD Parquets (`ADR-021`-clean via `mlbr::mlbr_strip_public_market_cols()`):
  - `data/processed/exp099_pitch_level_multitask.parquet`
  - `data/processed/exp099_interaction_surfaces.parquet`
  - `data/processed/exp099_live_kxmlbks_bridge.parquet`
- Summary JSON: `models/exp099_summary.json`
- 3 Dark Cyber 4-Asset Figures (`models/fig_99_*.{png,rds,parquet,html}`):
  - `fig_99_multitask_pitch_lift`
  - `fig_99_interaction_surfaces`
  - `fig_99_kxmlbks_v22_bridge`
- Q-CRISP Study 95 (`site/analyses/95_pitchnet_v22_pitcher_batter_matchup.qmd`), Lab 95 (`workbooks/lab95_pitchnet_v22_pitcher_batter_matchup.R` + `site/workbooks/lab95_pitchnet_v22_pitcher_batter_matchup.qmd`), `ADR-099` in `DECISIONS.md`, `experiments/registry.json`.
