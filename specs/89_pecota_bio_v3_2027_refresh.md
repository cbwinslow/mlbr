# Spec 89 — `EXP-089`: `PECOTA-Bio v3` Unified Wave 1–3 `2027` Player Projections & 12-Team Playoff Bracket Refresh

- **Status:** Active (`Wave 4 / 2027 Pre-Flight`)
- **Tier:** Tier 2 (Player Projections) $\rightarrow$ Tier 3 (Team Rosters) $\rightarrow$ Tier 4 (`C99 GameSimulator pa_v3`)
- **Framework:** Q-CRISP + [`docs/GOAL_SEEK_LOOPER.md`](../docs/GOAL_SEEK_LOOPER.md)
- **Precedents:** `EXP-073` (initial `2027` bracket), `EXP-078` (`PECOTA-Bio v2` `S1/S2` & Hawk-Eye `ISO`), `EXP-079` (`Sim-v4 c99-v4.0`), `EXP-080` (`Sequencing Entropy+`), `EXP-083` (`SSW` non-Magnus residual), `EXP-088` (`ADR-086` `Sqrt_VarCorr` VST in `mlbr v0.4.9`).

---

## 1. Scientific Motivation & Industry Standards

Industry-standard projection systems (PECOTA, ZiPS, Steamer) and modern probabilistic forecasting research (`Walsh 2024 [b46fb72415837aac]`, `Gneiting & Raftery 2007`) establish two core principles:
1. **Proper Scoring & Calibration Over Point Accuracy:** Probabilistic forecasts must be evaluated on proper scoring rules (RMSE/MAE with bias control for rates; **CRPS** and empirical PI coverage for team win distributions).
2. **Additive OOS Verification Before Production Promotion:** Combining individually validated signals (`Sqrt_VarCorr` VST, `SSW`, `Sequencing Entropy+`, `PECOTA-Bio v2` competing-risk workload collapse, Hawk-Eye `ISO`) into a single projection engine can suffer from collinearity or double-counted variance shrinkage unless tested jointly out-of-sample.

`EXP-089` tests whether the unified **`PECOTA-Bio v3`** stack improves out-of-sample player projections and team win-total calibration over the `EXP-073` baseline (`Marcel + PitchNet v2.1`), and publishes the refreshed `2027` 30-team Win-Total & 12-Team Playoff Bracket.

---

## 2. Mathematical Formulation (Zero Temporal Leakage)

### 2.1 Pitcher Talent Projection (`PECOTA-Bio v3`)
For pitcher $i$ targeting season $t$ using strictly lagged seasons $\{t-1, t-2, t-3\}$:
1. **Marcel 5/4/3 Empirical Bayes Baseline (`M0`):**
   $$\hat{r}_{i,t}^{\text{Mar}} = \frac{\sum_{k=1}^{3} w_k C_{i,t-k} + \alpha_r \bar{r}_{t-1}}{\sum_{k=1}^{3} w_k N_{i,t-k} + \alpha_r}, \quad (w_1, w_2, w_3) = (5, 4, 3)$$
   where $r \in \{\text{K/BF}, \text{BB/BF}, \text{HR/BF}, \text{BABIP}\}$, plus `PitchNet v2.1` lagged $z$-score bridge (`EXP-070`/`EXP-073`).
2. **Variance-Stabilized `Sqrt_VarCorr` FIP & HR Projection (`EXP-088` / `ADR-086`):**
   Fit strictly on training seasons $\tau \le t - 1$ using `mlbr::mlbr_vst_fit(..., method = "sqrt")`:
   $$\sqrt{y_{i,\tau}} = \beta_0 + \beta_1 \sqrt{\hat{y}_{i,\tau}^{\text{Mar}}} + \beta_2 \text{age}_{c,i,\tau-1} + \beta_3 \text{pn21\_z}_{i,\tau-1} + \beta_4 \text{seq\_ent\_z}_{i,\tau-1} + \beta_5 \text{ssw\_z}_{i,\tau-1} + \varepsilon_{i,\tau}$$
   with unbiased retransformation $\hat{y}_{i,t}^{\text{VST}} = \max(\hat{\eta}_{i,t}, 0)^2 + \hat{\sigma}_{\text{res}}^2$ where $\hat{\sigma}_{\text{res}}^2 = \text{RSS} / \text{df}_{\text{res}}$.
3. **Chronologically Trained Pitcher Component Rates (`ADR-068/069/079/082` Compliant):**
   Rather than ad-hoc multipliers or unvalidated `S1` acute leash heuristics (`ADR-077`), all pitcher simulation inputs (`k_rate`, `bb_rate`, `hr_rate`, `babip`) are predicted via chronologically trained models (`mlbr_vst_fit(..., method = "sqrt")` for `FIP` and `HR/BF`; OLS for bounded `K/BF`, `BB/BF`, `BABIP`) using within-season residualized `ssw_resid_in` (`pitch_type:p_throws`) and `seq_entropy_plus` so the data learns exact signs and weights without lookahead.

### 2.2 Batter Talent Projection (`PECOTA-Bio v3`)
For batter $j$ targeting season $t$:
- Retain Marcel 5/4/3 + `PitchNet v2.1` bridge for `K%`, `BB%`, `1B`, `2B`, `3B`, `HR`.
- Isolate the pure Hawk-Eye Bat-Tracking `ISO` lift (`bat_speed`, `swing_length`, `blast_rate` strictly lagged $t-1$, fit causally on $\tau \le t-1$) as $\Delta\widehat{\text{ISO}}_{j,t}^{\text{BT}} = \widehat{\text{ISO}}_{j,t}^{M1} - \widehat{\text{ISO}}_{j,t}^{M0}$ (zero `PitchNet v2.1` double-counting), allocating 65% to `HR/PA` and 35% to `2B/PA`.

### 2.3 Team Simulation & Proper Scoring (`C99 GameSimulator pa_v3`)
- Each $30 \times 30$ matchup is simulated via `mlbr::GameSimulator$new(...)` (`N_PAIR_SIM = 1,000` per pair, `sim_mode = "pa_v3"` for exact `ADR-069` calibration parity with `EXP-073`), calibrated via `mlbr::mlbr_calibrate_sim_probs(..., hfa_logit = 0.138, beta_temp = beta_temp_25)`, with `ADR-068` Orthogonal Statcast OAA defense, 3-year park factors, and Common Random Numbers (CRN) across `M0` vs `M1`.
- Team seasonal win distributions ($N = 10,000$ seasons, $\sigma_{\text{team}} = 0.032$ logit shock; exact MLB seed-based LCS HFA and record-based WS HFA) are scored on locked `2026` outcomes using **RMSE**, **MAE**, **Spearman $\rho$**, **80% PI Coverage**, and exact empirical **CRPS**:
  $$\text{CRPS}(F_m, y_m) = \frac{1}{S}\sum_{s=1}^{S} |W_{m,s} - y_m| - \frac{1}{S^2}\sum_{i=1}^{S}(2i - S - 1)W_{m,(i)}$$

---

## 3. Chronological Splits & Pre-Registered Acceptance Gate

- **Player OOS Validation (Part A):** Expanding-window walk-forward on Statcast pitcher-seasons (`2023–2026`, minimum 2 training seasons per fold, `BF >= 150` target, `BF >= 100` prior) and locked `2026` batter-seasons (trained on `2025` Hawk-Eye era, `PA >= 150` target). All regressions fit strictly unweighted on `< target_year` with zero future leakage.
- **Team OOS Validation (Part B):** Strictly causal `2026` pre-season rosters (`2023–2025` data only) vs. actual `2026` 30-team win totals (`2,429` regular-season games).
- **Pre-Registered Gate:**
  1. `M1 (PECOTA-Bio v3)` reduces expanding OOS Pitcher Statcast-FIP RMSE vs. `M0 (Marcel + PN21)` with `4,000`-rep player-clustered bootstrap 95% CI strictly `< 0` bps AND `|mean_bias| < 0.05` runs.
  2. Batter `ISO` bridge (`M1`) achieves `delta_rmse_bps <= 0` on OOS `2025–2026` Hawk-Eye batter-seasons.
  3. On locked `2026` 30-team Win-Total backtest, `M1` preserves or improves empirical **CRPS** and maintains 80% PI coverage within `[66.7%, 93.3%]` (`20–28` of `30` teams).

---

## 4. Outputs & Verification

- **Script:** `models/89_pecota_bio_v3_2027_refresh.R` (`--smoke` and `--full`)
- **Gold Parquets (ZSTD, `ADR-021` compliant):**
  - `data/processed/exp089_pecota_bio_v3_oos_benchmark.parquet`
  - `data/processed/exp089_pecota_bio_v3_2027_players.parquet`
  - `data/processed/exp089_pecota_bio_v3_2027_teams_bracket.parquet`
- **Dark Cyber 4-Asset Figures (`.png`, `.rds`, `.parquet`, `.html`):**
  - `fig_89_v3_oos_skill_waterfall`
  - `fig_89_2027_win_totals_delta_vs_exp073`
  - `fig_89_2027_playoff_ws_odds_v3`
- **Publication:** `site/analyses/86_pecota_bio_v3_2027_refresh.qmd`, `workbooks/lab86_pecota_bio_v3_2027_refresh.R`, `site/workbooks/lab86_pecota_bio_v3_2027_refresh.qmd`, `ADR-089`, `experiments/registry.json`.
