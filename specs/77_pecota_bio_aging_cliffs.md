# SPEC-77: `PECOTA-Bio` — Biomechanics-Conditioned Aging & Performance-Cliff Prediction (`EXP-077`)

- **Experiment ID:** `EXP-077-PECOTA-BIO-AGING-CLIFFS`
- **Tier:** Tier 2 (Player Projections & Aging Curves) consuming Tier 1 Hawk-Eye Biomechanics (`v_statcast_biomechanics`) & Neural Priors (`v_statcast_pitchnet_v21`)
- **Status:** Pre-Registered Spec (`2026-12-15`)
- **Branch / Worktree:** `exp/077-pecota-bio` (`../mlbr-exp077-pecota-bio`)
- **Companion Deliverables:** `models/77_pecota_bio_aging_cliffs.R`, `site/analyses/74_pecota_bio_aging_cliffs.qmd`, `workbooks/lab74_pecota_bio_aging_cliffs.R`, `site/workbooks/lab74_pecota_bio_aging_cliffs.qmd`, `ADR-076`

---

## 1. Scientific Question & Literature Grounding (`/srv/kb`)

Public player projection systems (Marcel, ZiPS, PECOTA) project year $t+1$ talent by applying chronological age adjustments to multi-year regressed box-score rates. However, chronological age is a noisy proxy for physical wear, mechanical compensation, and bat-speed decay.

**Core Hypothesis:** Strictly causal Hawk-Eye biomechanical levels and drift signals (fastball velocity/extension/spin/arm-angle drift for pitchers `2020–2026`; bat speed, swing length, and squared-up/blast rates for hitters `2023–2026`), combined with `PitchNet v2.1` latent pitch-quality priors, improve out-of-sample next-season talent forecasting and predict **performance cliffs and workload/IL collapse 12 months before box-score rates fall**.

### Verified Knowledge Base Citations (`/srv/kb`)
1. **`[Oeding 2024, 5a00fa9a6d992f30]`** — Oeding, Boos, Kalk et al. (2024), *"Pitch-Tracking Metrics as a Predictor of Future Shoulder and Elbow Injuries in Major League Baseball Pitchers: A Machine-Learning and Game-Theory Based Analysis"*, *Orthopaedic Journal of Sports Medicine*, DOI `10.1177/23259671241264260` (23 cites). Shows strong game-theoretic interaction effects between fastball velocity/spin/movement and pitcher age in predicting future shoulder/elbow injury.
2. **`[Sutter 2017, b9545435cb6c9c78]`** — Sutter, Orenduff, Fox et al. (2017), *"Predicting Injury in Professional Baseball Pitchers From Delivery Mechanics: A Statistical Model Using Quantitative Video Analysis"*, *Orthopedics*, DOI `10.3928/01477447-20171127-05` (9 cites). Demonstrates survival-analysis predictive power of quantitative delivery mechanics for pitcher injury.
3. **`[Bartle 2026 SABR, e47403149c3a7bc6]`** — 2026 SABR Analytics Conference Research Presentations (`https://sabr.org/analytics/2026-photos-2`). Highlights causal biomechanical and geometric deviations for distinguishing mechanical/injury disruption from natural decline.
4. **`[Powers 2025, 1b792d9d4a6d5459]`** — Powers & Yurko (2025), *"Swinging, Fast and Slow: Interpreting variation in baseball swing tracking metrics"*, arXiv:2507.01238 / DOI `10.25611/7qxv-8612`. Establishes statistical decomposition of Hawk-Eye bat speed and swing length variation across counts, pitch locations, and hitter skill.
5. **`[Richards 2026, df231002feab49d8]`** — Richards, La Salle, Vila-Dieguez & Ward (2026), *"Slider Horizontal Movement and Arm Angle are Associated with Elbow and Forearm Injury Incidence in MLB Pitchers"*, medRxiv. Directly links Hawk-Eye `arm_angle` and horizontal break to elbow/forearm injury incidence.
6. **`[Langford 2026, 13a9c73e2157fdc7]`** — Langford et al. (2026), *"Comparing Injury Rate and Injury Type in MLB Pitchers Before and After Pitch Clock Implementation: A 10-Year Analysis"*. Documents post-2023 pitch-clock elbow injury regime shift, motivating strict temporal validation across 2024–2026.
7. **`[Fair 2008, 1441986d4cdcc998]`** — Fair (2008), *"Estimated Age Effects in Baseball"*, *JQAS*, DOI `10.2202/1559-0410.1074` (51 cites). Canonical treatment of survivorship/selection bias in MLB aging curves.
8. **`[Bradlow 2008, db76465aa244fcdd]`** — Bradlow et al. (2008), *"A Statistical Look at Roger Clemens' Pitching Career"* (4 cites). Uses census comparison cohorts to mitigate longevity selection bias.
9. **`[Schulz 1994, 7495502be9351309]`** — Schulz, Musa, Staszewski & Siegler (1994), *"The relationship between age and major league baseball performance: Implications for development"* (69 cites). Classic developmental and decline trajectory benchmarks.
10. **`[Krohn 1983, 0dde202d2b6f47fc]`** — Krohn (1983), *"Measuring the Experience-Productivity Relationship: The Case of Major League Baseball"* (21 cites). Early econometric peak-age and experience-curve modeling.
11. **`[Calzada 2018, 58aa2946f5193695]`** — Calzada et al. (2018), *"Deepball: Modeling Expectation and Uncertainty in Baseball With Recurrent Neural Networks"* (1 cite). Precedent for neural sequence representations augmenting traditional projection systems.
12. **`[Sun 2022, 5c16d4812dc9b268]`** — Sun (2022), arXiv:2206.09654v1. Reviews PECOTA/Marcel projection baselines and multi-year regression weighting.

---

## 2. Data Sources, Cohorts & Survivorship-Bias Control

Because `v_fangraphs_pitch` and `v_fangraphs_bat` currently run through `2025` while `v_statcast_features`, `v_statcast_biomechanics`, and `v_statcast_pitchnet_v21` span the complete `2020–2026` regular seasons (`716,792` regular-season pitches in `2026`), all season-level targets, workloads, and Marcel baselines are computed **uniformly from `v_statcast_features` (`game_type = 'R'`) across `2018–2026`** and joined to `v_chadwick_register` (`key_mlbam`) for exact baseball age on July 1 of season $t$. Cross-checks against `v_fangraphs_pitch` / `v_fangraphs_bat` over `2020–2025` verify target fidelity ($r > 0.99$ for `K-BB%` and `wOBA`).

### Cohort A — Pitchers (`2020–2026`, Full-Population)
- **Qualifying Population in Season $t$:** All MLB pitchers with $\text{BF}_t \ge 100$ regular-season batters faced ($\approx 25\text{ IP}$), valid birth date in `v_chadwick_register`, and $\ge 30$ fastballs (`FF`, `SI`, `FC`) with non-null velocity/extension/arm-angle.
- **Explicit Survivorship-Bias Control:** Every qualifying pitcher in season $t$ is retained in the `t -> t+1` panel via `LEFT JOIN` to season $t+1$. Pitchers who record $\text{BF}_{t+1} = 0$ (Tommy John / shoulder surgery, DFA, retirement) are **never dropped**; they are explicitly coded as $\text{BF}_{t+1} = 0$ and `cliff_event = 1`.
- **Targets in Season $t+1$:**
  1. **Primary Continuous Target (Surviving Cohort $\text{BF}_{t+1} \ge 100$):**
     $$\text{K-BB\%}_{i, t+1} = \frac{K_{i, t+1} - BB_{i, t+1}}{\text{BF}_{i, t+1}}$$
  2. **Secondary Continuous Target (Surviving Cohort $\text{BF}_{t+1} \ge 100$):**
     $$\text{FIP\_proxy}_{i, t+1} = \frac{13 \cdot \text{HR}_{i,t+1} + 3 \cdot (\text{BB}_{i,t+1} + \text{HBP}_{i,t+1}) - 2 \cdot K_{i,t+1}}{\text{IP}_{i,t+1}} + 3.15$$
  3. **Primary Binary Cliff Event (Full Survivorship-Controlled Cohort, all $\text{BF}_t \ge 100$):**
     $$Y^{\text{cliff}}_{i, t+1} = \mathbb{I}\!\left[\text{BF}_{i, t+1} \le 0.50 \cdot \text{BF}_{i, t} \;\;\lor\;\; \left(\text{BF}_{i, t+1} > 0.50 \cdot \text{BF}_{i, t} \;\land\; \text{K-BB\%}_{i, t+1} - \text{K-BB\%}_{i, t} \le -\sigma_{\text{train}}(\Delta \text{K-BB\%})\right)\right]$$
     where $\sigma_{\text{train}}(\Delta \text{K-BB\%})$ is frozen strictly on the training split (`2020–2023 -> 2021–2024`).
- **Strict Chronological Splits:**
  - **Train:** $t \in \{2020, 2021, 2022, 2023\} \to t+1 \in \{2021, 2022, 2023, 2024\}$
  - **Validation:** $t = 2024 \to t+1 = 2025$ (tuning L2 penalty $\lambda$ only)
  - **Locked OOS Test:** $t = 2025 \to t+1 = 2026$

### Cohort B — Hitters (`2023–2026`, Hawk-Eye Bat-Tracking Era)
- **Qualifying Population in Season $t$:** All MLB hitters with $\text{PA}_t \ge 150$ regular-season plate appearances, valid birth date in `v_chadwick_register`, and $\ge 50$ Hawk-Eye tracked swings (`bat_speed_dbl IS NOT NULL` in `v_statcast_biomechanics`; accommodates mid-season 2023 Hawk-Eye rollout).
- **Explicit Survivorship-Bias Control:** All qualifying season-$t$ hitters are retained via `LEFT JOIN` to season $t+1$ (including $\text{PA}_{t+1} = 0$).
- **Targets in Season $t+1$:**
  1. **Primary Continuous Target (Surviving Cohort $\text{PA}_{t+1} \ge 150$):**
     $$\text{wOBA}_{i, t+1} = \operatorname{mean}\!\left(\text{woba\_value}_{i,t+1} \mid \text{woba\_value IS NOT NULL}\right)$$
  2. **Secondary Continuous Targets (Surviving Cohort $\text{PA}_{t+1} \ge 150$):** $\text{ISO}_{i, t+1}$ and $\text{K\%}_{i, t+1}$.
  3. **Primary Binary Cliff Event (Full Survivorship-Controlled Cohort, all $\text{PA}_t \ge 150$):**
     $$Y^{\text{cliff}}_{i, t+1} = \mathbb{I}\!\left[\text{PA}_{i, t+1} \le 0.50 \cdot \text{PA}_{i, t} \;\;\lor\;\; \left(\text{PA}_{i, t+1} > 0.50 \cdot \text{PA}_{i, t} \;\land\; \text{wOBA}_{i, t+1} - \text{wOBA}_{i, t} \le -\sigma_{\text{train}}(\Delta \text{wOBA})\right)\right]$$
     where $\sigma_{\text{train}}(\Delta \text{wOBA})$ is frozen strictly on the training split (`2023 -> 2024`).
- **Strict Chronological Splits:**
  - **Train:** $t = 2023 \to t+1 = 2024$
  - **Validation:** $t = 2024 \to t+1 = 2025$
  - **Locked OOS Test:** $t = 2025 \to t+1 = 2026$

### Temporal Leakage Disclosure (`PitchNet v2.1`)
`v_statcast_pitchnet_v21` weights were trained on `2020–2024`, validated on `2025` (`pn_split = 'val'`), and locked OOS on `2026` (`pn_split = 'test'`). Therefore, for the locked OOS evaluation ($t=2025 \to t+1=2026$), `M2` and `M3` consume **strictly unseen 2025 `val`-split PitchNet predictions** to forecast unseen 2026 outcomes — **100% zero leakage into 2026**. Within the `2020–2023` training folds, PitchNet predictions come from its `train` split; any overfitting from in-sample PitchNet features is penalized directly on the `2024 -> 2025` validation split and locked `2025 -> 2026` OOS test.

---

## 3. Pre-Registered Nested Model Ladder

All models are fit with standardized features and L2 (Ridge) regularization ($\lambda$ selected strictly on Validation `2024 -> 2025` via `glmnet`, $\alpha = 0$, never touching `2026`). Training-fold imputation medians and feature scaling parameters are frozen on `train` (and `train + val` for the final refit predicting locked `2026`, with $\lambda$ fixed from `val`).

1. **`M0` — Marcel + Chronological Age Curve Baseline:**
   - Tango Marcel weighted 3-year rate (`5/4/3` weights on $t, t-1, t-2$ regressed toward season-$t$ league mean with scaled prior weight $5 \times 200 = 1000$ BF/PA; plus season-$t$ `k_pct` and `iso` for hitters so `M0` is a strong, conservative baseline).
   - Chronological age polynomial: $\text{age}_t - 29$, $(\text{age}_t - 29)^2$, $\max(0, \text{age}_t - 30)$.
   - Season-$t$ workload (`log1p(BF_t)` or `log1p(PA_t)`), lagged workload ratio `BF_t / BF_{t-1}` (or `PA_t / PA_{t-1}`), and pitcher starter indicator `is_sp` (average BF per game $\ge 15$).
2. **`M1` — `M0` + Strictly Causal Biomechanics Levels & Drift:**
   - **Pitchers:** Fastball velocity `v_ff_t`, within-season H2-minus-H1 velocity drift `dv_ff_inseason`, YoY velocity drift `dv_ff_yoy`, fastball extension `ext_t` & `dext_yoy`, fastball spin `spin_t` & `dspin_yoy`, `arm_angle_t`, `arm_angle_sd_t`, `darm_angle_yoy`, `ivb_above_slot_t`, missingness indicator `has_yoy_bio`, plus interaction `age_c * dv_ff_yoy` (`[Oeding 2024]`).
   - **Hitters:** `bat_speed_t`, `swing_length_t`, `sq_rate_t` (squared-up per tracked swing), `blast_rate_t` (blast per tracked swing), within-season H2-minus-H1 `dbat_speed_inseason`, `dswing_len_inseason`, and YoY `dbat_speed_yoy`, `dswing_len_yoy` (plus missingness indicator `has_yoy_bio` so `t=2023` is handled cleanly without leakage).
3. **`M2` — `M0` + `PitchNet v2.1` Latent Skill Priors (`game_year <= t`):**
   - **Pitchers:** True swing-weighted marginal CSW (`ADR-074`: $\mathbb{E}[p_{\text{swing}} p_{\text{whiff}} + (1 - p_{\text{swing}}) p_{\text{cs}}]$), `pn21_p_k_t`, `pn21_ewoba_bip_t`, `pn21_next_entropy_t`, and YoY `dpn21_csw_yoy`.
   - **Hitters:** Batter-side `pn21_p_swing_t`, `pn21_p_whiff_t`, `pn21_p_k_t`, `pn21_ewoba_bip_t`, and YoY `dpn21_ewoba_yoy`.
4. **`M3` — Full `PECOTA-Bio` (`M0 + Biomechanics + PitchNet v2.1`):** Union of `M0`, `M1`, and `M2`.

---

## 4. Pre-Registered Statistical Gate & Promotion Rules

- **Primary Inference Engine:** **Player-clustered 4,000-replicate bootstrap** (resampling players with replacement on locked `2026` OOS; seed `2026077`) computing paired deltas $\Delta = \text{Metric}(M_k) - \text{Metric}(M_0)$ with 95% percentile CIs `[lo, hi]`, one-sided $p_{\text{improve}}$, and Minimum Detectable Effect ($\text{MDE} \approx 2.8 \times \text{SE}_{\text{boot}}$).
- **Calibration Audit:** Report OLS calibration intercept/slope for continuous targets and logistic recalibration intercept/slope + Brier score for binary Cliff Events.
- **Promotion Gate (Strict):**
  - **`VALIDATED`:** `M3` (or `M1`/`M2`) beats `M0` with `95% CI hi < 0` on **both** a primary continuous RMSE target AND a binary Cliff-Event LogLoss target on locked `2026` OOS.
  - **`PARTIAL`:** `M3` (or `M1`/`M2`) beats `M0` with `95% CI hi < 0` on at least one primary locked `2026` OOS metric (continuous RMSE or Cliff LogLoss), while other primary metrics span zero.
  - **`REJECTED`:** No `M1`/`M2`/`M3` model clears `95% CI hi < 0` on any primary locked `2026` OOS metric.

---

## 5. Deliverables & Verification Checklist

- [ ] `models/77_pecota_bio_aging_cliffs.R` (`--smoke` `< 25s` writing to `tempdir()`, `--full` 100% full-population)
- [ ] Gold ZSTD Parquet: `data/processed/exp077_pecota_bio_{pitcher_oos_2026,hitter_oos_2026,summary}.parquet`
- [ ] 3 Dark Cyber 4-Asset Figures (`.png` 300 DPI, `.rds < 5 MB`, `.parquet`, `.html`): `fig_77_bio_aging_curves`, `fig_77_cliff_risk_calibration`, `fig_77_model_ladder_delta`
- [ ] Registry entry `EXP-077-PECOTA-BIO-AGING-CLIFFS` + `ADR-076` + `ROADMAP.md` + `CLAUDE_HANDOFF.md`
- [ ] Q-CRISP Study 74 (`site/analyses/74_pecota_bio_aging_cliffs.qmd`) + Lab 74 (`workbooks/lab74_pecota_bio_aging_cliffs.R`, `site/workbooks/lab74_pecota_bio_aging_cliffs.qmd`) + `site/_quarto.yml` + `site/gallery.qmd` + `site/AGENTS.md`
- [ ] Independent read-only audit (`sabermetrics-method-auditor`) + full verification gate (`proof_lake`, `proof_crosswalks`, `generate_agent_manifest`, `make guardrails`, `pytest tests/`, `quarto render site/`).
