# SPEC-35: Multi-Season Totals v2 Retraining & Second-Half Stability Audit

- **Experiment ID:** `EXP-035-TOTALS-MULTISEASON-STABILITY`
- **Decision Record:** `ADR-033`
- **Tier:** Tier 4 (Game Totals) & Tier 5 (Production Promotion)
- **Status:** Executed — pre-registered **before** any locked-`2025` evaluation; results appended in §9
- **Upstream Dependencies:**
  - `EXP-014` (`data/processed/unified_pro_game_f5_totals_2024_2025.parquet` — production `T0_v1_Static_EXP014`)
  - `EXP-015` (lineup construction methodology: EB wOBA/k, platoon, park-HR)
  - `EXP-034` (`ADR-032` — deferred `T2_v2_Plus_CausalRPG` to a multi-season retrain after a `+4.66 bps` 2nd-half degradation)

## 1. Motivation

`EXP-034` (`ADR-032`) declined to promote `T2_v2_Plus_CausalRPG` even though it beat the incumbent `T0_v1` on full-season locked-`2025` Log-Loss (`0.691091 -> 0.690473`, `-6.18 bps`), because its **2nd-Half Log-Loss degraded** (`0.693035 -> 0.693501`, `+4.66 bps`). The stated follow-up was a multi-season retrain: with `~2,430` training games the coefficient on the in-season scoring feature (`rpg_sum_inf`) is estimated from roughly half a season of within-season signal per team.

`EXP-035` tests whether quadrupling the training sample removes that instability, and routes the deployment decision through `mlbr::gate_promotion()` rather than prose.

## 2. Hypotheses

- **`H1` (Sample Size):** Fitting the `T2` specification on `2021-2024` (`~9,700` regular-season games) rather than `2024` alone reduces locked-`2025` OOS Log-Loss **and** eliminates the 2nd-half degradation (`Delta 2H <= 0` bps), relative to the `2024`-only fit.
- **`H2` (Coefficient Stability):** The `rpg_sum_inf` coefficient is **positive in all four** leave-one-season-out fits (`2021-2024` minus each season). A sign flip in any fold falsifies `H2` and is treated as evidence the feature is noise.
- **`H3` (Deployment):** If `H1` holds, the multi-season model passes `mlbr::gate_promotion()` against the **production** `EXP-014` `T0_v1` prediction on locked `2025` (Log-Loss win, no 2nd-half degradation, AUC not worse). Otherwise production remains `T0_v1` and the negative result is recorded.

## 3. Strict Chronological Validation & Known Deviation

- **Training Window:** `2021-2024` regular season (`~9,716` games).
- **Locked Out-of-Sample Test Window:** `2025` regular season (`2,430` games; `y_over85 = 1[actual_total_runs >= 9]`).
- **Season exclusions:** `2020` is excluded from training (60-game season, universal DH, temporary extra-innings rule); `2019` and earlier are out of scope.
- **`2H` definition:** identical to `EXP-034` — `game_date >= July 1` of the season.
- **Causal in-season features:** `rpg_sum_inf` and `rd_diff_inf` are computed strictly from prior same-season dates (`b.gdate < a.gdate`) with empirical-Bayes shrinkage (`N_0 = 20` prior games).
- **Lineups:** identical construction to `EXP-015` (prior-season FanGraphs EB wOBA/k, `+/-0.012` platoon adjustment, prior-season park HR factors), rebuilt for `2021-2025`.
- **KNOWN DEVIATION (must be preserved in results):** `EXP-034`'s baseline `exp_total_m6` is an `EXP-014` fitted prediction whose upstream Markov inputs (`p_m3`, `p_m4`) are only materialized for `2024-2025`. `EXP-035` therefore fits a **self-contained causal baseline** `exp_total_base` (`park_pf_runs`, `weather_runs_adj`, `ump_rpg_eb`, prior-season league RPG). Consequences:
  1. `EXP-035`'s internal `T0_base` is **not** numerically the same model as `EXP-034`'s `T0_v1`; internal deltas are not continuations of `EXP-034` numbers.
  2. The **deployment** comparison remains apples-to-apples: both candidate and incumbent are scored on the same locked `2025` games, and the incumbent is the *actual* saved `EXP-014` prediction (`p_over85_v1`).

## 4. Model Family (fitted only on training seasons)

| ID | Specification |
|---|---|
| `T0_base` | `y_over85 ~ exp_total_base` |
| `T1_plus_lineup` | `T0_base + lineup_woba_sum + lineup_k_sum` |
| `T2_plus_causalRPG` | `T1_plus_lineup + rpg_sum_inf` |

- Candidate selection is by **training AIC only** (`2021-2024`), never by test performance.
- Expected-total regressions (`lm(actual_total_runs ~ ...)`) are fitted with the same three feature sets for RMSE reporting.
- Sample-size ablation: the identical three specifications are **also** fitted on `2024` only, and both fits are scored on the same locked `2025` window (`H1`).

## 5. Acceptance Criteria (machine-checked)

1. **`AC1`** — `T2_ms` beats `T0_ms` on locked-`2025` Log-Loss **and** `Delta 2H <= 0` bps vs the `2024`-only `T2`.
2. **`AC2`** — `beta(rpg_sum_inf) > 0` in all four leave-one-season-out fits.
3. **`AC3`** — `mlbr::gate_promotion()` comparing the selected multi-season challenger against production `p_over85_v1` returns `promote = TRUE`. A `FALSE` return retains `T0_v1` and is a valid, publishable outcome.
4. **`AC4`** — the `gate_promotion()` `checks` table is written verbatim into `experiments/registry.json`.

Promotion is **only** wired into `R/price_daily_slate.R` (`v3.3`) when `AC1 AND AC2 AND AC3` all hold.

## 6. Artifacts

- **Gold Tables:** `data/processed/totals_v2_multiseason_ablation_2025.parquet`, `data/processed/totals_v2_loso_coefficients.parquet`, `data/processed/totals_v2_multiseason_games_2021_2025.parquet`
- **4-Asset Dark Cyber Figures:** `models/ms35_01_sample_size_stability.*`, `models/ms35_02_causal_rpg_coefficient_audit.*`
- **Study & Lab (`35/35` Parity):** `site/analyses/35_totals_multiseason_stability.qmd`, `workbooks/lab35_totals_multiseason_stability_workbook.R`, `site/workbooks/lab35_totals_multiseason_stability_workbook.qmd`

## 7. Execution Notes (deviations disclosed)

1. **`lg_rpg_prior` is not identified in a single-season fit.** When the family is fitted on `2024` alone the term is a constant (one prior-season value), so `lm()` would silently drop all `2,429` rows. The fitter now detects zero-variance baseline terms, drops them explicitly, and prints which were removed. The `2024`-only `T0`/`T1`/`T2` results below are therefore intercept-plus-covariates fits with **no** prior-season league-RPG shifter.
2. **A silent row-loss defect was found and fixed before evaluation.** `lg_rpg_prior` was `NA` for `2021` (its prior season, `2020`, sat outside the query window), so `lm()` silently dropped all `2,428` `2021` games. Adding the `2020` reference value and `stopifnot(nobs() == nrow())` guards restored the full `9,716`-game training sample. Every number in §9 is from the guarded run.
3. **`H2` is evaluated in the expected-total (`lm`) stage, not the logistic stage.** The logistic stage consumes only the fitted total, identically to `EXP-034`, so its coefficients are not the in-season scoring effects.
4. **`gate_bootstrap()` was added post-hoc** as a diagnostic, not as a pre-registered criterion. It does not alter any decision in §9.

## 8. Results (`--full`, locked `2025`, `n = 2,430`)

### 8.1 Sample-size ablation (Log-Loss / 2nd-half / AUC / RMSE / bias)

| spec | LL | LL 2H | AUC | RMSE | bias (pp) |
|---|---|---|---|---|---|
| `2024_T0` | `0.689502` | `0.689169` | `0.544951` | `4.56880` | `-0.17` |
| `2024_T1` | `0.689122` | `0.688809` | `0.547521` | `4.56850` | `-0.33` |
| `2024_T2` | `0.688589` | `0.689339` | `0.553192` | `4.55038` | `-0.21` |
| `ms_T0` | `0.691858` | `0.690278` | `0.542385` | `4.57791` | `+2.02` |
| `ms_T1` | `0.691258` | `0.689650` | `0.544542` | `4.57607` | `+1.85` |
| `ms_T2` | `0.690513` | `0.689562` | `0.547286` | `4.56679` | `+1.85` |
| production `T0_v1` | `0.691091` | `0.693035` | `0.5437` | — | `-2.94` |

**`H1` is falsified on both clauses.** Multi-season `ms_T2` is **worse** than `2024`-only `T2` on full-season Log-Loss (`+19.24 bps`, `95% CI [-12.0, +50.6]`) and still **worse on the 2nd half** (`0.689562` vs `0.689339`, `+2.23 bps`), so `Delta 2H > 0`.

### 8.2 `H2` — leave-one-season-out coefficient stability

`beta(rpg_sum_inf)` (expected-total stage): `+0.2530` (hold out `2021`), `+0.4188` (`2022`), `+0.2556` (`2023`), `+0.0705` (`2024`). All four are positive: **`H2` passes**. The magnitude decays monotonically toward the most recent fold, which is a warning the effect is small, not that it is absent.

`lg_rpg_prior` is the opposite: `-0.9413`, `-0.5159`, `+2.1964`, `-0.5071`. **A four-season window cannot identify a season-level intercept shifter**; the multi-season fit pays for it with `+1.85 pp` over-prediction of Over 8.5 on `2025`.

### 8.3 Pre-registered gates

| Gate | Outcome |
|---|---|
| `AC1` — `ms_T2` beats `ms_T0` **and** `Delta 2H <= 0` vs `2024_T2` | **FAIL** (`ms_T2` 2H `0.689562` > `2024_T2` 2H `0.689339`, `+2.23 bps`) |
| `AC2` — `beta(rpg_sum_inf) > 0` in all four LOSO folds | **PASS** |
| `AC3` — `mlbr::gate_promotion()` vs production `p_over85_v1` | **PROMOTE** on point estimates (`-5.79 bps` overall, `-34.73 bps` 2H, AUC `+0.0035`) |
| **Combined (`AC1 AND AC2 AND AC3`)** | **`FALSE` → retain `T0_v1_Static_EXP014`** |

### 8.4 Post-hoc paired bootstrap (diagnostic, not a criterion)

| Comparison | delta (bps) | 95% CI | significant |
|---|---|---|---|
| `ms_T2` vs `2024_T2` | `+19.24` | `[-12.0, +50.6]` | no |
| `ms_T2` vs production | `-5.79` | `[-54.6, +42.7]` | no |
| `2024_T2` vs production | `-25.03` | `[-60.8, +10.9]` | no |
| `2024_T0` vs production | `-15.89` | `[-44.2, +13.6]` | no |

The `AC3` point-estimate pass is **not statistically separable from noise**. This is the most important operational result: on one `2,430`-game season, `~6-25 bps` Log-Loss differences are inside the sampling band.

## 9. Verdict

`EXP-035` is a **negative result**, published as such. Expanding training data to `2021-2024` did **not** rescue Totals v2: it made full-season Log-Loss worse, did not remove the 2nd-half gap versus the `2024`-only fit, and introduced `~1.85 pp` calibration bias via an unidentifiable season-level term. `T0_v1_Static_EXP014` remains in production unchanged (`R/price_daily_slate.R` stays at `v3.2`).

The durable artefacts are methodological: `mlbr::gate_promotion()` (deterministic promotion rule) and `mlbr::gate_bootstrap()` (paired significance check), both now under test, so future experiments cannot promote a sub-noise point estimate on prose alone.
