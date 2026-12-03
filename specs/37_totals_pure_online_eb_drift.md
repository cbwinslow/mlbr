# SPEC-37: Pure Causal Online Empirical-Bayes Run-Environment Drift on Static Totals (`EXP-037`)

- **Experiment ID:** `EXP-037-TOTALS-PURE-ONLINE-EB-DRIFT`
- **Tier:** Level 4 (Game Simulation Engine) -> Level 5 (Totals Market Valuation)
- **Status:** `PRE-REGISTERED` (written before executing any `EXP-037` model or evaluating locked `2025` / pooled OOS outcomes)
- **Predecessors:** `SPEC-35` (`ADR-033`), `SPEC-36` (`ADR-034`)
- **Production Baseline:** `T0_v1_Static_EXP014` (`R/price_daily_slate.R` `v3.2`)

---

## 1. Problem Statement & Motivation

`EXP-036` (`ADR-034`) established two clean facts on the `12,146`-game (`2021–2025`) causal spine:
1. Adding daily lineup strength (`lineup_woba_sum`, `lineup_k_sum`) and causal in-season team RPG (`rpg_sum_inf`) to static park/weather/umpire (`W0_Static_NoPrior`) added **zero pooled OOS edge** (`W1`: `+6.46 bps`, `W2`: `+1.49 bps [-7.98, +10.98]`, `n = 9,718`).
2. Adding strictly causal in-season **Empirical-Bayes logit-intercept drift** ($N_0 = 500$, $d < t$, resetting to `0` on Opening Day) delivered a **statistically significant `-13.04 bps [-20.93, -4.81]`** improvement over `W2` (`MDE = 11.50 bps`).

This raises the cleanest possible follow-up question: **does stripping out the noisy lineup/RPG covariates and applying pure causal Online EB Drift directly on top of static `W0_Static_NoPrior` (and directly on production `T0_v1_Static_EXP014`) deliver a statistically significant pooled Totals improvement?**

---

## 2. Pre-Registered Hypotheses

- **`H1` (Pure Online EB Drift on Static `W0` — Pooled `2022–2025` Walk-Forward, `n = 9,718`):**
  Applying strictly causal in-season EB logit-intercept drift ($N_0 = 500$, $d < t$) directly on `W0_Static_NoPrior` (`W0_OnlineDrift`) beats `W0_Static_NoPrior` on pooled `2022–2025` OOS Log-Loss with `mlbr::gate_bootstrap(conf = 0.95)$significant == TRUE`, passes `mlbr::gate_promotion()` (overall LL, 2nd-half stability, AUC), **and** beats `EXP-036`'s `W3_CausalRPG_OnlineDrift` (`0.687152`) by eliminating the lineup/RPG drag.
- **`H2` (Direct Drift Overlay on Production `T0_v1` — Locked `2025` OOS, `n = 2,430`):**
  Applying the identical zero-parameter causal EB logit-intercept drift ($N_0 = 500$, $d < t$, anchored to `T0_v1`'s 2024 training base rate) directly onto production `T0_v1_Static_EXP014` (`T0_v1_OnlineDrift`) reduces locked-`2025` `|bias_pp|` (from `-2.944 pp`) and improves locked-`2025` OOS Log-Loss and 2nd-Half Log-Loss.
- **`H3` (Prior Strength Robustness — Pre-2025 Only, `2022–2024`, `n = 7,288`):**
  Sweeping $N_0 \in \{250, 500, 1000\}$ strictly on pre-2025 walk-forward (`2022–2024`, zero peeking at `2025`) confirms that $N_0 = 500$ sits on a flat, non-fragile optimum (all three beat `W0_Static_NoPrior`).

---

## 3. Mathematical Formulation (Strictly Causal, Zero Same-Day Leakage)

Given any base Over 8.5 probability model $p_i^{\text{base}}$ and training base rate $\bar{p}_{\text{train}}$, for each game date $t$ within season $s$ using strictly prior games $d_j < t$:

$$\hat{p}_{\text{obs}, t} = \frac{\sum_{d_j < t} y_j + N_0 \bar{p}_{\text{train}}}{n_{<t} + N_0}, \qquad \hat{p}_{\text{exp}, t} = \frac{\sum_{d_j < t} p_j^{\text{base}} + N_0 \bar{p}_{\text{train}}}{n_{<t} + N_0}$$

$$\hat{\delta}_t = \text{logit}(\hat{p}_{\text{obs}, t}) - \text{logit}(\hat{p}_{\text{exp}, t}), \qquad p_i^{\text{drift}} = \text{logit}^{-1}\!\left(\text{logit}(p_i^{\text{base}}) + \hat{\delta}_t\right)$$

On Opening Day ($n_{<t} = 0$), $\hat{\delta}_t \equiv 0.000000$.

---

## 4. Pre-Registered Acceptance Criteria

- **`AC1` (Pooled Walk-Forward Separation vs `W0`, `2022–2025`, `n = 9,718`):**
  `W0_OnlineDrift` ($N_0 = 500$) clears `mlbr::gate_promotion()` against `W0_Static_NoPrior` **and** achieves `mlbr::gate_bootstrap(conf = 0.95)$significant == TRUE` (two-sided 95% CI upper bound `< 0` bps).
- **`AC2` (Parsimony vs `EXP-036` `W3_CausalRPG_OnlineDrift`, `2022–2025`, `n = 9,718`):**
  `W0_OnlineDrift` achieves strictly lower pooled `2022–2025` OOS Log-Loss than `W3_CausalRPG_OnlineDrift` (`0.687152`) with fewer parameters (`4` vs `7`).
- **`AC3` (Production Overlay Gate on Locked `2025` OOS, `n = 2,430`):**
  `T0_v1_OnlineDrift` clears `mlbr::gate_promotion()` (including `power_mde_precheck` from `mlbr::gate_mde()`) **and** `mlbr::gate_bootstrap(conf = 0.95)$significant == TRUE` against production `T0_v1_Static_EXP014`. Production `R/price_daily_slate.R` is updated **only if `AC1 AND AC2 AND AC3` all pass**; otherwise `T0_v1` stays unchanged and `EXP-037` records the pooled validation result honestly.

---

## 5. Planned Artifacts

- **Script:** `models/37_totals_pure_online_eb_drift.R` (`--smoke` / `--full`)
- **Gold Parquets:**
  - `data/processed/totals_v4_pure_drift_walkforward_2022_2025.parquet`
  - `data/processed/totals_v4_pure_drift_ablation.parquet`
  - `data/processed/totals_v4_pure_drift_bootstrap_mde.parquet`
- **4-Asset Dark Cyber Figures (`models/` + `site/assets/`):**
  - `tot37_01_pure_drift_pooled_and_2025` (`.png`, `.rds`, `.parquet`, `.html`)
  - `tot37_02_prior_n0_sensitivity_and_trajectory` (`.png`, `.rds`, `.parquet`, `.html`)
- **Study & Lab (1:1 Parity):**
  - `site/analyses/37_totals_pure_online_eb_drift.qmd`
  - `workbooks/lab37_totals_pure_online_eb_drift_workbook.R`
  - `site/workbooks/lab37_totals_pure_online_eb_drift_workbook.qmd`
- **Decision Record:** `ADR-035` in `DECISIONS.md` + `experiments/registry.json` via `mlbr::lake_log_experiment(..., gate = ..., bootstrap = ..., mde = ...)`.

---

## 6. Execution Record (2026-12-03, Post-Run)

- **Status:** `VALIDATED` on pooled walk-forward (`AC1 = TRUE`, `AC2 = TRUE`, `H3 = TRUE`); production `T0_v1_Static_EXP014` unchanged (`AC3 = FALSE` on single-season `2025`, CLI stays `v3.2`).
- **Pooled `2022–2025` Walk-Forward (`n = 9,718`):**
  - `W0_Static_NoPrior`: LL `0.688306`, 2H `0.687284`, AUC `0.5607`, bias `+0.332 pp`.
  - `W3_CausalRPG_Drift` (`EXP-036`): LL `0.687152`, 2H `0.685667`, AUC `0.5659`, bias `+1.074 pp`.
  - **`W0_OnlineDrift_N500 (Pure)`**: LL **`0.686738`**, 2H **`0.684997`**, AUC **`0.5663`**, bias `+0.820 pp` (`-15.68 bps [-24.59, -6.60]` vs `W0`, `MDE = 12.89 bps`, `significant = TRUE`, `gate_promotion() = PROMOTE`; `-4.13 bps` vs `W3`).
- **Pre-2025 Prior Robustness (`2022–2024`, `n = 7,288`):**
  - `N0 = 250`: `-22.8 bps [-37.1, -8.48]` (`sig = TRUE`)
  - `N0 = 500`: `-21.8 bps [-33.7, -9.90]` (`sig = TRUE`)
  - `N0 = 1000`: `-19.2 bps [-28.4, -9.96]` (`sig = TRUE`)
- **Locked `2025` OOS (`n = 2,430`):**
  - `T0_v1_Static_EXP014` (Prod): LL `0.691091`, 2H `0.693035`, AUC `0.5437`, bias `-2.944 pp`.
  - `T0_v1_OnlineDrift_N500`: LL `0.690011`, 2H `0.691166`, AUC `0.5417`, bias `-0.852 pp` (`-10.80 bps [-27.97, +6.54]`, `MDE = 25.12 bps`, `AC3 = FALSE`).
