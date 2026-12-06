# SPEC-56: Regularized PitchNet + M4 Ensemble Blending & Multi-Season (2024-2025) Causal September Hook-Hazard Calibration (EXP-056)

**Status:** Pre-Registered | **Experiment:** `EXP-056` | **Target Decision:** `ADR-054`
**Supersedes / Extends:** `SPEC-54` (`ADR-052`), `SPEC-55` (`ADR-053`)

---

## 1. Problem Statement & Motivation

Two quantitative findings from `EXP-054` and `EXP-055` define the highest-leverage remaining alpha and calibration opportunities in the Tier-5 live `KXMLBKS` stack:

1. **Collinearity in Unregularized Stage-2 `PitchNet` Transfer (`EXP-055`):** Adding `PitchNet` causal pitch-sequence posteriors (`pn_whiff_post`, `pn_csw_post`) directly into Stage-2 NB lifted `T5_NO_Only (+1c)` ROI from **`+12.50%` (`$34,884`) to `+14.15%` (`$38,232`, `+$3,348`)**, but degraded locked-H2 LogLoss by `+18.54 bps` due to unregularized collinearity with `M4`'s `whiff_post`/`csw_post`.
2. **September Roster-Expansion Hook-Hazard Regime Shift (`EXP-054`):** In `2026-09+`, locked LogLoss jumped from `0.415-0.420` (Jul-Aug) to **`0.464`**, and `M4` calibration bias flipped from **`-1.72 pp` to `+1.34 pp`** (over-predicting remaining starter strikeouts when expanded 28-man rosters accelerate early starter hooks).

---

## 2. Pre-Registered Experimental Design

All evaluations are locked on 2026 H2 `KXMLBKS` quotes (`2026-07-01` to `2026-10-01`, `N = 50,710` quotes across `1,158` games), using exact 5-fold OOF Stage-1 parity (`base_fit$fit_k_rem$model`), 2,000-replicate game-clustered (`game_pk`) bootstrap CIs, and the canonical `T5_NO_Only (+1c)` / `T6_NO_Only (+1c)` paper-trader replay harness (`kelly=0.02`, `cap=0.005`, `max_daily_risk=0.25`, `ADR-049` depth cap).

### Track A: Regularized & Orthogonal `PitchNet` + `M4` Interoperability (Strictly H1-OOF Tuned)
- **Strict Causality:** All blending weights `w in {0.00, 0.05, ..., 1.00}` are selected **exclusively** via 5-fold `game_pk`-grouped OOF CV on 2026 H1 (`game_date <= 2026-06-30`) minimizing NB tail LogLoss across `th in 1..6`, then frozen before touching locked H2.
- **Models Evaluated:**
  1. `M4_Base`: Production `mlbr::fit_live_hook_survival(tr_df, cross_fit = TRUE)`
  2. `M4_PN_Orth`: Stage-2 NB adding orthogonalized `PitchNet` residuals (`pn_whiff_resid = pn_whiff_post - whiff_post`, `pn_csw_resid = pn_csw_post - csw_post`, `pn_k_p_cum`, `pn_csw_delta_inn`)
  3. `M4_PN_Blend_Prob`: Convex probability blend `(1 - w_p) * p_m4 + w_p * p_pn_full`
  4. `M4_PN_Blend_Logit`: Log-odds blend `plogis((1 - w_l) * qlogis(p_m4) + w_l * qlogis(p_pn_full))`
  5. `M4_PN_GeoMean`: Geometric-mean NB rate blend `mu_m4^(1 - w_g) * mu_pn_full^w_g`

### Track B: Multi-Season (`2024-2025`) Causal September Hook-Hazard Calibration
- **Strict Causality:** Using `2024-2025` regular-season Statcast (`game_type = 'R'`, `~1.4M` pitches, 100% pre-2026), fit inning-end starter (`inning 1..5`) models for `hooked_next`, `rem_bf`, and `rem_k` with `is_sep = (month(game_date) >= 9)` controlling for `(inning, pitches_so_far, bf_so_far, runs_so_far, csw_rate)`.
- Apply the pre-2026 `is_sep` multiplicative log-rate shift **only** to `2026-09-01+` checkpoints (`2026-07` and `2026-08` untouched):
  6. `M4_SepCal_Global`: `M4_Base` + global `2024-2025` September `rem_k` shift
  7. `M4_SepCal_Inning`: `M4_Base` + inning-specific (`1..5`) `2024-2025` September `rem_k` shift
  8. `M4_PN_SepCal`: Best Track A model + Best Track B September shift

---

## 3. Pre-Registered Acceptance Criteria

- **AC1 (Track A — Regularized `PitchNet` + `M4`):** At least one H1-OOF-tuned `PitchNet` + `M4` variant achieves negative locked-H2 Delta LogLoss vs `M4_Base` (`95%` game-clustered CI upper bound `< 0` OR point `<= -2 bps` while beating `M4_Base` on `T5_NO_Only +1c` bankroll).
- **AC2 (Track B — Causal September Hook-Hazard):** Pre-2026 September calibration reduces locked `Sep-Oct` LogLoss by `>= 5 bps` (`95%` game-clustered CI `< 0`) and reduces `Sep-Oct` absolute calibration bias (`|mean(p - y)|`) by `>= 30%`.
- **AC3 (Combined Promotion Gate):** `M4_PN_SepCal` beats `M4_Base` on both locked-H2 LogLoss (`95% CI < 0`) AND `T5_NO_Only (+1c)` bankroll/Calmar, justifying promotion into `pkg/mlbr` Release #10.
- **AC4 (Governance & Parity):** Aggregate-only Gold Parquets (`ADR-021`), 2 Dark Cyber 4-asset figures (`fig56_*`), Study 56, Lab 56 (`56/56` parity), `ADR-054`, `experiments/registry.json`, `proof_lake.R 28/28`, and independent `surgeon-reviewer` Audit #13.
