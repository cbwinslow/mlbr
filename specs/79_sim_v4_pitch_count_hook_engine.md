# SPEC-79: `Sim-v4` — Pitch-Count & Hook-Hazard Coupled C99 Monte Carlo Game Simulator (`EXP-079` / `mlbr v0.4.0`)

- **Experiment ID:** `EXP-079-SIM-V4-PITCH-HOOK-ENGINE`
- **Tier:** Tier 1 → Tier 4 (Game Monte Carlo Simulator Engine, `pkg/mlbr v0.4.0`)
- **Status:** Pre-Registered Spec (`2026-12-16`)
- **Branch / Worktree:** `exp/079-sim-v4` (`../mlbr-exp079-sim-v4`)
- **Predecessors:** `ADR-065` (`c99-v1.0`), `ADR-069` (Temperature Calibration), `ADR-073` (`c99-v3.0`, `mlbr v0.3.0`), `ADR-075` (`EXP-076` quadratic pitch-count hook hazard)
- **Companion Deliverables:** `pkg/mlbr/src/game_sim.c` (`c99-v4.0`), `pkg/mlbr/R/domain_s7.R`, `pkg/mlbr/R/game_simulator.R`, `pkg/mlbr/tests/testthat/test-game-simulator.R`, `models/79_sim_v4_benchmark.R`, `site/analyses/76_sim_v4_pitch_count_hook_engine.qmd`, `workbooks/lab76_sim_v4_pitch_count_hook_engine.R`, `site/workbooks/lab76_sim_v4_pitch_count_hook_engine.qmd`, `ADR-078`

---

## 1. Scientific Motivation & `/srv/kb` Grounding

Classical Markov chain baseball simulators (`[Bukiet 1997, 7e0ed86d6fd3707f]`, `[Pallmann 2015, ac8ccef479f09b71]`, `[Ban 2016, f82f6819a0ae3d10]`, `[Soto-Valero 2016, 0105ef23b0d35a3c]`) — including `mlbr`'s own `c99-v3.0` (`ADR-073`) — model starter longevity via a static batters-faced draw (`hook_bf ~ Normal(mean_bf, hook_sd)`) that is **statistically independent** of what actually happens in the game. In real MLB games:

1. **Event-Conditional Pitch-Count Accumulation:** Strikeouts (`4.85` pitches/PA) and walks (`5.42` pitches/PA) consume far more pitches than balls in play (`3.35–3.37` pitches/PA). A starter who walks 4 and strikes out 8 in 4 innings reaches 90 pitches far earlier than a pitch-to-contact starter.
2. **State-Dependent Managerial Hook Hazard:** Managers pull starters sharply past ~85–100 pitches (quadratic pitch-count bend `+0.001446 * (P - 60)^2`, `EXP-076`), after multi-run damage (`+0.419` log-odds/run EOI), and mid-inning when batters reach base (`+1.494` log-odds).
3. **Leverage-Tiered Bullpen Deployment:** In close late innings (`inning >= 7, |score_diff| <= 3`), managers deploy high-leverage relievers (`24.79%` K%, `2.64%` HR%) rather than low-leverage mop-up arms (`22.67%` K%, `2.90%` HR%).

**Core Question:** Does coupling `GameSimulator` (`c99-v4.0`) to dynamic event-conditional pitch-count accumulation, TTO fatigue, empirical quadratic EOI + mid-inning hook hazards, and leverage-tiered bullpen handoffs beat `c99-v3.0` on **locked `2026` MLB regular-season games (`n = 2,429`)** across Full-Game Win Probability LogLoss, Full-Game & F5 Totals CRPS, and Starter Outs (`IP`) / Strikeout (`K`) CRPS?

---

## 2. Strictly Causal Empirical Calibration (`2021–2024` Train / `2025` Val; Zero `2026` Touch)

All `c99-v4.0` engine parameters are frozen strictly from `2021–2024` regular-season Statcast (`v_statcast` / `v_statcast_features`) and validated on `2025` before touching locked `2026`:

1. **Event-Conditional Pitches-per-PA (`2021–2024`, `731,541` PAs):**
   - `SO`: $\mu = 4.852, \sigma = 1.411, \min = 3$ (shifted Poisson: $3 + \text{Pois}(1.852)$)
   - `BB`: $\mu = 5.425, \sigma = 1.648, \min = 4$ (shifted Poisson: $4 + \text{Pois}(1.425)$)
   - `HR`: $\mu = 3.350, \min = 1$ ($1 + \text{Pois}(2.350)$)
   - `1B`: $\mu = 3.363, \min = 1$ ($1 + \text{Pois}(2.363)$)
   - `2B`: $\mu = 3.352, \min = 1$ ($1 + \text{Pois}(2.352)$)
   - `3B`: $\mu = 3.445, \min = 1$ ($1 + \text{Pois}(2.445)$)
   - `OUT`: $\mu = 3.374, \min = 1$ ($1 + \text{Pois}(2.374)$)
2. **Non-Overlapping End-of-Inning (EOI) Hook Hazard Logit (`2021–2024` train on finished innings `finished_inn = 1` so zero double-counting with mid-inning pulls; `2025` Val `n = 24,350` LogLoss `0.1788`, MeanPred `0.1133` vs. Actual `0.1160`):**
   $$\operatorname{logit}\!\left(P_{\text{EOI}}\right) = -8.7076 + 0.06167\,P_{\text{eff}} + 0.001527\,(P_{\text{eff}} - 60)^2 + 0.2722\,\text{inn} + 0.2720\,R_{\text{sp}} + 0.01825\,|\Delta\text{score}|$$
   where starter-personalized effective pitch count is $P_{\text{eff}} = P_{\text{cum}} + 3.90\,(22.5 - \text{mean\_bf}_{\text{sp}})$ (so a league-average `22.5`-BF starter has zero shift, short-leash starters/openers pull earlier, and workhorses pitch deeper).
3. **Mid-Inning Hook Hazard Logit (`2021–2024`, `328,742` mid-inning PAs with `outs < 3`, base rate `2.43%`):**
   $$\operatorname{logit}\!\left(P_{\text{mid}}\right) = -10.3066 + 0.08260\,P_{\text{eff}} - 0.07936\,\text{inn} + 0.2372\,R_{\text{sp}} + 1.4941\,\mathbb{I}(\text{batter reached})$$
   Evaluated after each PA with `outs < 3` when starter is still pitching. Hard safety cap at `130` pitches.
4. **Leverage-Tiered Bullpen Multipliers (`2021–2024`, `307,099` reliever PAs):**
   - High-Leverage (`inning >= 7` AND `|score_diff| <= 3`): `k_mult = 1.048`, `bb_mult = 1.051`, `hr_mult = 0.950`, `babip_mult = 0.991`.
   - Low-Leverage (otherwise): `k_mult = 0.959`, `bb_mult = 0.957`, `hr_mult = 1.043`, `babip_mult = 1.007`.

---

## 3. Backward-Compatible C99 Architecture & `1e-12` Parity Contract (`mlbr v0.4.0`)

- `SimConfig` adds two strictly backward-compatible properties:
  - `sim_mode = "pa_v3"` (default `"pa_v3"` for 100% bit-for-bit compatibility with `c99-v3.0`; `"pitch_hook_v4"` activates `c99-v4.0` dynamic pitch-count & hook-hazard coupling).
  - `leverage_bullpen = FALSE` (default `FALSE` in `"pa_v3"`, optionally `TRUE` in `"pitch_hook_v4"` to split `home_bp`/`away_bp` into high-leverage vs. low-leverage CDF matrices).
- `C_sim_mlb_games` returns all 7 legacy integer vectors PLUS 4 new starter telemetry vectors (`away_sp_outs`, `home_sp_outs`, `away_sp_pitches`, `home_sp_pitches`) and sets `sim_engine_version` to `"c99-v3.0"` when `sim_mode == "pa_v3"` and `"c99-v4.0"` when `sim_mode == "pitch_hook_v4"`.
- **Exact Parity Contract:** Export/test `C_eval_hook_hazard` against pure-R reference formula to `1e-12` tolerance, alongside existing `1e-12` `C_build_lineup_cdf` parity and `0/0/0` `R CMD check`.

---

## 4. Locked `2026` Full-Season Benchmark & Pre-Registered Promotion Gate

- **Population:** All regular-season `2026` MLB games (`n = 2,429`, `4,858` starter outings) with strictly causal pre-game inputs (prior-season `2025` EB-shrunk pitcher/lineup/bullpen rates and `2023–2025` park factors; symmetric across all engine variants).
- **Nested Engine Ablation:**
  - `V3_Base`: `c99-v3.0` (`sim_mode = "pa_v3"`, `tto_fatigue = TRUE`)
  - `V4_PitchHook`: `c99-v4.0` (`sim_mode = "pitch_hook_v4"`, `tto_fatigue = TRUE`, `leverage_bullpen = FALSE`)
  - `V4_Full`: `c99-v4.0` (`sim_mode = "pitch_hook_v4"`, `tto_fatigue = TRUE`, `leverage_bullpen = TRUE`)
- **Primary Evaluation Metrics (4,000-Rep Date-Clustered Bootstrap, `seed = 2026079`):**
  1. Full-Game Home Win Probability LogLoss (after causal `2025`-fit temperature calibration) & Brier Score
  2. Full-Game & F5 Run Totals Empirical CRPS & RMSE
  3. Starter Strikeouts (`K`) Empirical CRPS & Starter Outs Recorded (`IP * 3`) Empirical CRPS & RMSE
- **Promotion Gate:**
  - **`VALIDATED`:** `V4_PitchHook` or `V4_Full` beats `V3_Base` with `95% date-clustered CI hi < 0` on at least one primary CRPS/LogLoss metric AND does not degrade Full-Game Win LogLoss by `> 2.0 bps` (`ci_lo <= +2.0 bps`).
  - **`REJECTED`:** Otherwise.
