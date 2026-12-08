# SPEC-57: Full-Population `PitchNet+` Neural Leaderboards (`2020–2026`) & Strictly Causal Online CSW/Whiff Drift Recalibration (`EXP-057`)

- **Experiment ID:** `EXP-057`
- **Target ADR:** `ADR-056`
- **Tier:** Tier 1 / Tier 2 / Tier 5 Bridge (Neural Pitch Quality Leaderboards & Online Calibration)
- **Status:** Pre-Registered (2026-12-08)

---

## 1. Domain Problem & Motivation
Full-population Silver materialization of `PitchNet` (`ADR-055`, `v_statcast_pitchnet`, `4,960,820` Hawk-Eye pitches across `2020–2026`) revealed two immediate, high-leverage opportunities:
1. **Multi-Season Neural Pitch Quality (`PitchNet+`):** `PitchNet` (`models/pitchnet_v1.pt`) captures both single-pitch aerodynamics and within-outing pitch sequencing (`EXP-055`). Aggregating `v_statcast_pitchnet` across all `2020–2026` seasons enables standardized `PitchNet+` leaderboards (`pn_csw_plus`, `pn_whiff_plus`, `pn_k_plus`, `pn_exec_plus`) whose Year-over-Year (YoY) reliability and strictly out-of-sample (`2025 -> 2026`) predictive power can be benchmarked directly against raw outcomes.
2. **Secular Zone-Tightening CSW Drift:** Across `4.96M` pitches, `PitchNet`'s mean CSW residual (`actual_csw - pn_p_csw`) drifted monotonically from `+1.25 pp` (`2020`) to `-0.98 pp` (`2025`) and `-0.70 pp` (`2026`), mirroring the secular umpire strike-zone tightening (`EXP-012`) and 2026 ABS Challenge boundary compression (`EXP-049`). This uncalibrated secular intercept drift is a primary driver of `PitchNet`'s locked-H2 LogLoss gap observed in `EXP-055`/`EXP-056`.

---

## 2. Mathematical Formulation

### Track A: Season-Standardized `PitchNet+` Indices
For pitcher $i$ in season $s \in \{2020, \dots, 2026\}$ with $n_{i,s}$ tracked pitches in `v_statcast_pitchnet`:
$$\text{PitchNet\_CSW+}_{i,s} = 100 + 10 \cdot \frac{\overline{\hat{p}}^{\text{CSW}}_{i,s} - \mu^{\text{CSW}}_{\text{qual}, s}}{\sigma^{\text{CSW}}_{\text{qual}, s}}$$
with analogous definitions for `pn_whiff_plus` (from `pn_p_whiff_all`) and `pn_k_plus` (from `pn_p_k`), where $(\mu_{\text{qual}, s}, \sigma_{\text{qual}, s})$ are computed over qualified pitchers ($n_{i,s} \ge 500$). Execution above expectation is shrunk via Empirical Bayes ($M = 500$ pitches):
$$\text{CSW\_Exec}_{i,s} = \frac{\sum_{j=1}^{n_{i,s}} (y^{\text{CSW}}_{i,s,j} - \hat{p}^{\text{CSW}}_{i,s,j})}{n_{i,s} + 500}, \qquad \text{PitchNet\_Exec+}_{i,s} = 100 + 10 \cdot z_{\text{qual}, s}(\text{CSW\_Exec}_{i,s})$$

### Track B: Strictly Causal Daily Online Logit-Intercept Recalibration
On game date $t$ of season $s \in \{2025, 2026\}$, using strictly prior-date pitches (`game_date < t`, zero same-day leakage) and frozen `2020–2024` training base rate $\bar{p}_0$ with prior pseudo-count $N_0 \in \{5000, 20000, 50000\}$:
$$\hat{\delta}_{s,t}(N_0) = \operatorname{logit}\!\left(\frac{\sum_{d < t} Y_{s,d} + N_0 \bar{p}_0}{\sum_{d < t} n_{s,d} + N_0}\right) - \operatorname{logit}\!\left(\frac{\sum_{d < t} \hat{P}_{s,d} + N_0 \bar{p}_0}{\sum_{d < t} n_{s,d} + N_0}\right)$$
$$\tilde{p}_{i} = \operatorname{expit}\!\left(\operatorname{logit}(\text{clip}(\hat{p}_i, 10^{-6}, 1-10^{-6})) + \hat{\delta}_{s,t(i)}(N_0)\right)$$
On Opening Day ($\sum_{d<t} n_{s,d} = 0$), $\hat{\delta}_{s,t} \equiv 0$. Optimal $N_0^*$ is selected strictly on **`2025` Validation** (`791,245` pitches) and evaluated one-shot on **locked `2026` OOS** (`818,836` pitches).

---

## 3. Acceptance Criteria (Pre-Registered)
- **AC1 (YoY Stability & OOS Predictive Lift):** On strictly out-of-sample `2025 -> 2026` qualified pitchers ($n \ge 500$ in both seasons), `PitchNet_CSW+` and `PitchNet_Whiff+` achieve YoY reliability $r \ge 0.70$ AND `2025 PitchNet_CSW+` predicts `2026` actual `CSW%` with higher correlation than raw `2025` `CSW%` (or strictly adds incremental $R^2$ with $p < 0.01$).
- **AC2 (Causal Online CSW Drift Recalibration):** Using `2025`-selected $N_0^*$, strictly causal daily online logit-intercept recalibration reduces locked `2026` OOS (`818,836` pitches) CSW absolute calibration bias by $\ge 50\%$ AND improves locked `2026` OOS CSW LogLoss with 95% game-date block-bootstrap CI strictly `< 0` (`2,000` replicates).

---

## 4. Outputs & Artifacts
- `models/57_pitchnet_plus_leaderboards_and_drift_recalibration.R` (`--smoke` / `--full`)
- `data/gold/pitchnet_plus_pitcher_leaderboards_2020_2026.parquet`
- `data/gold/pitchnet_plus_yoy_stability_2020_2026.parquet`
- `data/gold/exp057_pitchnet_causal_drift_recalibration_2025_2026.parquet`
- 2 Dark Cyber 4-Asset figures (`fig57_1_*`, `fig57_2_*`) in `models/` and `site/assets/`
- Study 57 (`site/analyses/57_*.qmd`) + Lab 57 (`workbooks/lab57_*.R`, `site/workbooks/lab57_*.qmd`)
