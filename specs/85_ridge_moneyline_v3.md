# Spec 85: Ridge-Regularized Orthogonal Contextual Moneyline Spine v3 (`EXP-085`)

- **Experiment ID:** `EXP-085-RIDGE-MONEYLINE-V3`
- **Tier:** Tier 3 (Team & Game-Context Moneyline Spine)
- **Status:** In Progress (Q-CRISP Wave 2, Objective 8)
- **Predecessor:** `EXP-082` (`ADR-081` — unpenalized 7-feature contextual GLM rejected at `+1.74 bps` due to collinear variance inflation)
- **KB Citations:**
  - `[Song 2017, 10781826db9b0ea5]` — Song, Severini & Allada (2017), *SLEEP*: eastward circadian jetlag in >40,000 MLB games disproportionately degrades performance via increased home runs allowed.
  - `[Marko 2018, a2463d6437dc26d2]` — L2 Ridge regularization resolves ill-conditioned collinear design matrices.
  - `[Unknown n.d., ccb0e37d66f49131]` — Purged/blocked chronological cross-validation prevents temporal leakage in hyperparameter selection.

---

## 1. Hypothesis & Pre-Registered Promotion Gate

- **H1 (Orthogonalization + Selective Ridge Shrinkage):** Replacing the 7 collinear contextual diffs from `EXP-082` with 3 strictly causal orthogonal composites—fitted inside chronological expanding-window nested-CV Ridge logistic regression (`glmnet`, $\alpha = 0$, inner season/date-blocked CV for $\lambda$)—improves pooled OOS (`2016–2025`, `22,763` games) LogLoss over `M0_Base` (`EXP-063`).
- **H2 (2026 ABS Overlay):** Applying the `2015–2025`-trained selective-Ridge contextual overlay (with `0.73x` ABS catcher-framing attenuation from `ADR-081`) on top of locked `2026` `Sim-v4 ADR-069` (`n = 2,429` games) improves LogLoss over standalone `Sim-v4 ADR-069`.
- **Pre-Registered Promotion Gate:**
  - Pooled `2016–2025` OOS $\Delta\text{LogLoss} < 0\text{ bps}$ vs `M0_Base` with **date-clustered 4,000-rep bootstrap 95% CI upper bound $< 0\text{ bps}$** (and non-degrading locked `2026` overlay).

---

## 2. Three Strictly Causal Orthogonal Composites (`d < game_date`)

1. **2-Season Exponentially Decaying EB Catcher Framing (`framing_eb_v3_diff`):**
   $$\text{CSAA}^{\text{EB}}_{c,d} = \frac{\sum_{d' < d} w(d - d')\,\text{CSAA}_{c,d'}}{\sum_{d' < d} w(d - d')\,n_{c,d'} + 300}, \qquad w(\Delta d) = \exp\!\left(-\frac{\ln 2}{180}\,\Delta d\right)$$
   Scaled by `0.73` in `2026+` (`ADR-081` ABS challenge regime); `framing_eb_v3_diff = home_csaa_eb - away_csaa_eb`.
2. **Leverage-Weighted 3-Day Recency-Decayed Bullpen Load (`bp_lev_load_v3_diff`):**
   $$\text{BPLoad}_{t,d} = \frac{1}{100}\sum_{k=1}^{3} r_k\bigl(P_{\text{low},t,d-k} + 1.5\,P_{\text{hi},t,d-k}\bigr), \quad r = (1.0, 0.60, 0.35)$$
   `bp_lev_load_v3_diff = away_bp_load - home_bp_load` (positive favors home team).
3. **Signed Eastward Circadian Jetlag (`circadian_east_v3_diff`, `[Song 2017, 10781826db9b0ea5]`):**
   $$\text{EastJetLag}_{t,d} = \sum_{k=0}^{2} 0.55^{k}\,\max(\Delta\text{TZ}_{t,d-k}, 0)$$
   where $\Delta\text{TZ} = \text{TZ}_{\text{curr}} - \text{TZ}_{\text{prev}}$ (computed strictly from prior schedule gap $\le 4$ days); `circadian_east_v3_diff = away_east_lag - home_east_lag` (positive favors home team).

---

## 3. Model Ablation Ladder (Strictly Expanding Window `season < y`)

| Model | Features | Regularization | Purpose |
|---|---|---|---|
| `M0_Base` | 6 base spine (`EXP-063`) | Unpenalized GLM | Canonical Tier-3 baseline |
| `M1_V2_GLM7` | Base + 7 raw `EXP-082` diffs | Unpenalized GLM | Reproduces `EXP-082` collinearity benchmark |
| `M2_V3_GLM3` | Base + 3 orthogonal composites | Unpenalized GLM | Isolates orthogonalization gain |
| `M3_V3_RidgeAll` | Base + 3 orthogonal composites | `glmnet(alpha=0)` all penalized | Standard Ridge logistic |
| `M4_V3_RidgeCtx` | Base (unpenalized) + 3 composites (Ridge) | `penalty.factor = c(0..0, 1,1,1)` | **Primary candidate:** zero bias on `M0`, optimal L2 shrinkage on weak contextual signal |

---

## 4. Verification & Artifact Contract

- **Gold Parquets (ZSTD):** `data/processed/exp085_ridge_ml_v3_ablation.parquet`, `data/processed/exp085_ridge_ml_v3_coefs.parquet`, `data/processed/exp085_ridge_ml_v3_2026_overlay.parquet`.
- **Visualizations (Dark Cyber, 4 assets each):**
  1. `models/fig_85_ridge_ablation_delta.{png,rds,parquet,html}`
  2. `models/fig_85_composite_collinearity_and_shrinkage.{png,rds,parquet,html}`
  3. `models/fig_85_season_stability_and_2026_abs.{png,rds,parquet,html}`
- **1:1 Parity:** `site/analyses/82_ridge_moneyline_v3.qmd` + `workbooks/lab82_ridge_moneyline_v3.R` + `site/workbooks/lab82_ridge_moneyline_v3.qmd`.
