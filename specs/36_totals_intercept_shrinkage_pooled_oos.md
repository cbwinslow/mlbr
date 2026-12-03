# SPEC-36: Totals v2 Intercept Confounder Resolution & Pooled Multi-Season Walk-Forward Power Audit (`EXP-036`)

- **Experiment ID:** `EXP-036-TOTALS-INTERCEPT-POOLED-OOS`
- **Tier:** Level 4 (Game Simulation Engine) -> Level 5 (Totals Market Valuation)
- **Status:** `PRE-REGISTERED` (written before executing any `EXP-036` model or opening locked `2025` / pooled OOS outcomes)
- **Predecessors:** `SPEC-34` (`ADR-032`), `SPEC-35` (`ADR-033`)
- **Production Baseline:** `T0_v1_Static_EXP014` (`R/price_daily_slate.R` `v3.2`)

---

## 1. Problem Statement & Motivation

`EXP-035` (`ADR-033`) refuted the hypothesis that simply expanding Totals v2 training from `2024` (`n = 2,429`) to `2021–2024` (`n = 9,716`) improves locked `2025` OOS Over 8.5 Log-Loss. Instead, `ms_T2` worsened full-season Log-Loss by `+19.24 bps` relative to `2024_T2` (`0.690513` vs `0.688589`) and injected `+1.85 pp` over-prediction bias.

Two structural defects were uncovered by `EXP-035`:
1. **Unidentifiable Season-Level Intercept Shifter:** `lg_rpg_prior` takes only four distinct values across `2021–2024`. Its estimated coefficient flipped sign across leave-one-season-out folds (`-0.9413`, `-0.5159`, `+2.1964`, `-0.5071`), confounding the multi-season intercept.
2. **Single-Season Statistical Power Floor:** At `n = 2,430` games, the 95% paired bootstrap resolution floor is `~40 bps`, leaving all candidates statistically indistinguishable from production `T0_v1`.

`EXP-036` tests both issues directly in a pre-registered experiment using the full `2021–2025` causal spine (`12,146` regular-season games, `data/processed/totals_v2_multiseason_games_2021_2025.parquet`) and the newly institutionalized `mlbr::gate_mde()`, `mlbr::gate_bootstrap()`, and `mlbr::gate_promotion()` primitives.

---

## 2. Pre-Registered Hypotheses

- **`H1` (Confounder Diagnosis — Locked `2025` OOS, `n = 2,430`):**
  Removing the unidentifiable `lg_rpg_prior` free predictor (`ms_T2_NoPrior`) and/or replacing it with a strictly causal in-season empirical-Bayes logit-intercept drift tracker (`ms_T2_OnlineDrift`, $N_0 = 500$ prior games, strictly $d < t$, resetting to `0` on Opening Day) reduces multi-season `2025` OOS Log-Loss relative to `EXP-035`'s `ms_T2` (`0.690513`) and cuts `|bias|` below `1.00 pp`.
- **`H2` (Pooled Walk-Forward Power Resolution — `2022–2025`, `n = 9,718` games):**
  Evaluating strictly causal expanding-window walk-forward folds (`2021 -> 2022`, `2021–2022 -> 2023`, `2021–2023 -> 2024`, `2021–2024 -> 2025`) halves the `mlbr::gate_mde()` resolution floor compared to single-season evaluation (`sqrt(4) = 2x`) and tests whether `W2_CausalRPG_NoPrior` or `W3_CausalRPG_OnlineDrift` separates from the static environmental baseline `W0_Static_NoPrior` at 95% confidence.
- **`H3` (Production Promotion Gate):**
  Production `T0_v1_Static_EXP014` is replaced **only if** a challenger clears all three acceptance criteria (`AC1 AND AC2 AND AC3`).

---

## 3. Model Specifications (Strictly Causal, Zero Leakage)

All models predict $y_i = \mathbb{I}(\text{actual\_total\_runs}_i \ge 9)$ via binomial logistic regression on strictly pre-game causal features (`pf_runs_c`, `weather_runs_adj`, `ump_rpg_eb`, `lineup_woba_sum`, `lineup_k_sum`, `rpg_sum_inf`):

1. **`W0_Static_NoPrior` (Static Environment Baseline):**
   $$\text{logit}(p_i) = \beta_0 + \beta_1 \text{pf\_runs\_c}_i + \beta_2 \text{weather\_runs\_adj}_i + \beta_3 \text{ump\_rpg\_eb}_i$$
2. **`W1_Lineup_NoPrior` (+ Daily Lineup Strength):**
   $$W_0 + \beta_4 \text{lineup\_woba\_sum}_i + \beta_5 \text{lineup\_k\_sum}_i$$
3. **`W2_CausalRPG_NoPrior` (+ Causal In-Season Team Scoring Environment, No `lg_rpg_prior`):**
   $$W_1 + \beta_6 \text{rpg\_sum\_inf}_i$$
4. **`W3_CausalRPG_OnlineDrift` (`W2` + Strictly Causal In-Season EB Logit-Intercept Drift):**
   For each game date $t$ within season $s$, using strictly prior games $d_j < t$ in season $s$:
   $$\hat{p}_{\text{obs}, t} = \frac{\sum_{d_j < t} y_j + N_0 \bar{p}_{\text{train}}}{n_{<t} + N_0}, \quad \hat{p}_{\text{exp}, t} = \frac{\sum_{d_j < t} \hat{p}_j^{(W2)} + N_0 \bar{p}_{\text{train}}}{n_{<t} + N_0}$$
   $$\hat{\delta}_t = \text{logit}(\hat{p}_{\text{obs}, t}) - \text{logit}(\hat{p}_{\text{exp}, t}), \quad p_i^{(W3)} = \text{logit}^{-1}\!\left(\text{logit}(\hat{p}_i^{(W2)}) + \hat{\delta}_t\right)$$
   with pre-specified prior strength $N_0 = 500$ games (so $\hat{\delta}_t = 0$ on Opening Day; zero same-day leakage).
5. **`W_Conf_WithPrior` (Negative Control — `EXP-035` Spec with Free `lg_rpg_prior`):**
   $$W_2 + \beta_7 \text{lg\_rpg\_prior}_i$$
   (Evaluated on `2023–2025` where training has $\ge 2$ seasons so `lg_rpg_prior` has non-zero variance, and on locked `2025` for exact continuity with `EXP-035`.)

---

## 4. Pre-Registered Acceptance Criteria (`AC1 AND AC2 AND AC3`)

- **`AC1` (Confounder Resolution on Locked `2025` OOS, `n = 2,430`):**
  Best no-prior / online-drift multi-season challenger (`W2` or `W3`) achieves strictly lower `2025` OOS Log-Loss than `EXP-035`'s `ms_T2` (`0.690513`) **and** `|bias_pp| < 1.00`.
- **`AC2` (Pooled Walk-Forward Separation, `2022–2025`, `n = 9,718`):**
  Challenger beats `W0_Static_NoPrior` on pooled `2022–2025` walk-forward OOS via `mlbr::gate_promotion()` (`decision == "PROMOTE"`, non-degrading 2nd-half Log-Loss, non-decreasing AUC) **and** `mlbr::gate_bootstrap(conf = 0.95)$significant == TRUE`.
- **`AC3` (Production Gate on Locked `2025` OOS vs `T0_v1_Static_EXP014`):**
  Challenger clears `mlbr::gate_promotion()` against production `T0_v1` (`0.691091`, 2H `0.693035`, AUC `0.5437`) **and** achieves `mlbr::gate_bootstrap(conf = 0.95)$significant == TRUE`. If `mlbr::gate_mde()` flags single-season `2025` as underpowered for the observed delta, the experiment must explicitly record that underpowered verdict in `gate_audit$mde` rather than promoting on point estimates.

---

## 5. Planned Artifacts

- **Script:** `models/36_totals_intercept_shrinkage_pooled_oos.R` (`--smoke` / `--full`)
- **Gold Parquets:**
  - `data/processed/totals_v3_pooled_walkforward_2022_2025.parquet`
  - `data/processed/totals_v3_ablation_summary.parquet`
  - `data/processed/totals_v3_mde_bootstrap_audit.parquet`
- **4-Asset Dark Cyber Figures (`models/` + `site/assets/`):**
  - `tot36_01_confounder_bias_and_drift` (`.png`, `.rds`, `.parquet`, `.html`)
  - `tot36_02_pooled_walkforward_mde_power` (`.png`, `.rds`, `.parquet`, `.html`)
- **Study & Lab (1:1 Parity):**
  - `site/analyses/36_totals_intercept_shrinkage_pooled_oos.qmd`
  - `workbooks/lab36_totals_intercept_shrinkage_pooled_oos_workbook.R`
  - `site/workbooks/lab36_totals_intercept_shrinkage_pooled_oos_workbook.qmd`
- **Decision Record:** `ADR-034` in `DECISIONS.md` + `experiments/registry.json` via `mlbr::lake_log_experiment(..., gate = ..., bootstrap = ..., mde = ...)`.

---

## 6. Execution Record (2026-12-03, Post-Run)

- **Status:** `REJECTED` (`AC1 = FALSE`, `AC2 = FALSE`, `AC3 = FALSE`; strictly pre-2025 challenger = `W3_CausalRPG_OnlineDrift` [`-17.84 bps` vs `W2` on `2022–2024`, `n = 7,288`]; production unchanged on `T0_v1_Static_EXP014`, CLI `v3.2`).
- **Locked `2025` OOS (`n = 2,430`):**
  - `T0_v1_Static_EXP014` (Prod): LL `0.691091`, 2H `0.693035`, AUC `0.5437`, bias `-2.944 pp`.
  - `W_Conf_WithPrior` (`EXP-035`): LL `0.691425`, 2H `0.690357`, AUC `0.5453`, bias `+2.215 pp`.
  - `W2_CausalRPG_NoPrior`: LL `0.691055`, 2H `0.689804`, AUC `0.5433`, bias `+1.151 pp` (`-3.70 bps [-12.83, +5.32]` vs `W_Conf`; `-0.37 bps [-44.82, +43.44]` vs Prod, `MDE = 65.01 bps`).
  - `W3_CausalRPG_OnlineDrift`: LL `0.691192`, 2H `0.689848`, AUC `0.5413`, bias `+0.763 pp`.
- **Pooled `2022–2025` Walk-Forward (`n = 9,718`):**
  - `W0_Static_NoPrior`: LL `0.688306`, 2H `0.687284`, AUC `0.5607`.
  - `W1_Lineup_NoPrior` vs `W0`: `+6.46 bps [-2.30, +15.26]` (`MDE = 12.46 bps`).
  - `W2_CausalRPG_NoPrior` vs `W0`: `+1.49 bps [-7.98, +10.98]` (`MDE = 13.39 bps`).
  - `W3_CausalRPG_OnlineDrift` vs `W2`: **`-13.04 bps [-20.93, -4.81]`** (`MDE = 11.50 bps`, **`significant = TRUE`**); vs `W0`: `-11.54 bps [-24.93, +1.54]` (AUC `0.5659`).
