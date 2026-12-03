# SPEC-34: F5 Home Win v2, Full-Game Totals v2 & SGP1 Mixed-Generation Resolution

- **Experiment ID:** `EXP-034-F5-TOTALS-V2-SGP1-RESOLUTION`
- **Decision Record:** `ADR-032`
- **Tier:** Tier 4 & Tier 5 (First-5-Innings, Totals & Matched-Generation Copula Pricing)
- **Status:** Active Specification
- **Upstream Dependencies:**
  - `EXP-014` (`data/processed/unified_pro_game_f5_totals_2024_2025.parquet`)
  - `EXP-015` (`data/processed/daily_lineups_platoon_2024_2025.parquet`)
  - `EXP-018` (`data/processed/sgp_copula_ablation_metrics_2025.parquet`)
  - `EXP-026` (`data/processed/slate_v2_ml_preds_2025.parquet`)
  - `EXP-033` (`data/processed/sgp_copula_v2_ablation_2025.parquet` — exposed the `SGP1_HomeML_F5Home` `+17.6 bps` 4-cell NLL mixed-generation pinch)

## 1. Motivation & Research Hypotheses

In `EXP-033` (`ADR-031`), upgrading Game ML, Pitcher K-Ladders, and Batter Props to v2/v3 improved 4-cell Joint NLL on `5/6` SGPs (`-35.98 bps` pooled) and Binary Parlay Log-Loss on `6/6` SGPs (`-10.35 bps` pooled). However, `SGP1_HomeML_F5Home` exhibited a `+17.6 bps` 4-cell Joint NLL regression because it paired **v2 Full-Game ML** (`p_m7b_v2`) with **v1 F5 Home** (`p_m6_f5`) at $\hat{\rho}_{2024} = +0.839$.

**Hypotheses:**
- **`H1` (F5 Home Win v2):** Adding strictly causal in-season Team Run Differential (`rd_diff_inf`, $d < t$) and daily starting lineup wOBA differential (`lineup_woba_diff`) as a logistic offset over `p_m6_f5` improves locked `2025` OOS F5 Home Log-Loss, Brier Score, and ROC-AUC (`n = 2,044` non-tie F5 games).
- **`H2` (Full-Game Totals v2):** Adding daily starting lineup combined wOBA (`lineup_woba_sum`), combined strikeout rate (`lineup_k_sum`), and strictly causal in-season team scoring environment (`rpg_sum_inf`, $d < t$) improves locked `2025` OOS `Over 8.5` Log-Loss and total-runs RMSE (`n = 2,430` games).
- **`H3` (Mixed-Generation Pinch Resolution):** Pairing `p_m7b_v2` (ML v2) with `p_f5_v2` (F5 v2) under frozen $\hat{\rho}_{2024} = +0.839$ **eliminates** the `+17.6 bps` 4-cell Joint NLL regression on `SGP1_HomeML_F5Home`, strictly beating both `v1_v1` and `v2_v1_Mixed`.

## 2. Strict Chronological Validation & Zero Leakage

- **Training Window:** `2024` regular season (`2,429` games; `2,068` non-tie F5 games).
- **Locked Out-of-Sample Test Window:** `2025` regular season (`2,430` games; `2,044` non-tie F5 games).
- **Causal In-Season Aggregations:** All team run differentials (`rd_diff_inf`) and scoring rates (`rpg_sum_inf`) are computed strictly from prior same-season dates (`b.gdate < a.gdate`) with empirical-Bayes shrinkage ($N_0 = 20$ prior games).
- **Frozen Copula Dependence:** $\hat{\rho}_{2024}$ remains strictly frozen from `EXP-018` (`+0.839` for `SGP1`, `-0.191` for `SGP2`, `+0.245` for `SGP5`).

## 3. Acceptance Criteria

1. `M2_v2_F5_Full` beats `M0_v1_F5` on locked `2025` OOS Log-Loss and ROC-AUC.
2. `SGP1_HomeML_F5Home` with matched `v2_v2` marginals (`p_m7b_v2`, `p_f5_v2`) strictly improves 4-Cell Joint NLL over `v2_v1_Mixed` (resolving the `+17.6 bps` pinch) AND beats `v1_v1`.
3. Evaluate Totals v2 honestly on locked `2025` OOS — promote `p_over85_v2` ONLY if it strictly beats `T0_v1_Over85` on locked `2025` OOS Log-Loss (otherwise retain `T0_v1_Over85` and document the honest result).
   - **Outcome (reconciled 2026-12-03): `T0_v1_Over85` RETAINED; `p_over85_v2` NOT promoted.** The strongest v2 candidate, `T2_v2_Plus_CausalRPG`, did clear the raw OOS Log-Loss gate (`0.691091 -> 0.690473`, `-6.18 bps`; AUC `0.5437 -> 0.5512`; RMSE `4.5745 -> 4.5576`). Promotion was nevertheless declined because `T2` **degraded 2nd-Half Log-Loss (`0.693035 -> 0.693501`, `+4.66 bps`)**: its entire gain is concentrated in the early season of a single `2,430`-game test window, which is the signature of a noisy, non-stable edge rather than a persistent one.
   - **Gate restated for future experiments:** the promotion candidate must (a) survive the `2024` training-AIC screen, and (b) beat the incumbent on locked OOS Log-Loss **without 2nd-Half degradation**. The original single-metric gate in this specification would have promoted a model whose edge decays within the season; it is superseded by the two-part gate above, and that supersession is recorded here rather than left implicit in `ADR-032`.
   - **Deferred, not discarded:** `T2` is carried into `EXP-035` for multi-season (`2021-2024`) training, where the `~9,700`-game sample can test whether the early-season signal is real.
4. Wire validated v2 upgrades into `R/price_daily_slate.R` (**v3.2**).

## 4. Artifacts

- **Gold Tables:** `data/processed/slate_v2_f5_totals_2025.parquet`, `data/processed/f5_totals_v2_ablation_2025.parquet`, `data/processed/sgp1_matched_gen_resolution_2025.parquet`
- **4-Asset Dark Cyber Figures:** `models/f5t34_01_f5_totals_oos_ablation.*`, `models/f5t34_02_sgp1_matched_gen_resolution.*`
- **Study & Lab (`34/34` Parity):** `site/analyses/34_f5_totals_v2_sgp1_resolution.qmd`, `workbooks/lab34_f5_totals_v2_sgp1_resolution_workbook.R`, `site/workbooks/lab34_f5_totals_v2_sgp1_resolution_workbook.qmd`
