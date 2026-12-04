# SPEC-46: Live In-Game Two-Stage Starter Hook-Hazard Survival, Conjugate Bayesian Rate Updating & High-Conviction Taker Audit (`EXP-046`)

- **Status:** Pre-Registered (Locked prior to viewing Test taker filters)
- **Date:** 2026-12-04
- **Experiment ID:** `EXP-046`
- **Target ADR:** `ADR-044`
- **Data Governance:** `ADR-021` (publish aggregate metrics, sweeps, and figures only — zero raw Kalshi prices or `KXMLB*` tickers).

## 1. Motivation & Literature Grounding (`/mnt/storage/kb` + Web Synthesis)

In `EXP-045` (`ADR-043`), `Live_KB_Telemetry` cut locked 2026 Test LogLoss by `-17.41 bps [-34.80, -1.08]` and predicted a monotonic >12 SE Jordà repricing impulse (`+0.1181` at `+10m`). While passive resting orders lost `-11.9%` to `-14.3%` (`-10c` to `-15c` adverse selection), unfiltered immediate taker execution (`L4_Taker_Ask`, `>= 3c` edge) already achieved `+0.99% [-0.99%, +2.75%]` Test / `+1.11%` Dev Net ROI after exact 7% Kalshi taker fees.

`EXP-046` upgrades the live model using `mlbr::pitch_biomech_fatigue_features()` and `mlbr::fit_live_hook_survival()`, incorporating four literature-grounded mechanisms:
1. **Discrete-Time Managerial Hook-Hazard Survival** (Phillips 2017 via `retrosheet_pavitt_d_z`; Cox/discrete-time survival literature): Models $h_I = P(\text{pulled before inning } I + 1 \mid \mathbf{x}_I)$ and expected remaining BF $\hat{E}[\text{rem\_bf} \mid \mathbf{x}_I]$ using pitch count, inning, immediate-inning stress (`pitches_in_cur_inn`, `runs_in_cur_inn`, `bb_in_cur_inn`), score-differential leverage (`score_diff`, `abs_score_diff`), and velocity decay (`dv_ff`, `dv_ff_in_game`).
2. **Conjugate Pitcher-Specific Bayesian Updating** (`arxiv_2505_05120`, `2210_06724`): Shrinks observed in-game CSW and K-rate toward each pitcher's own causal pre-game prior (`dyn_csw`, `dyn_k`) rather than league average.
3. **Biomechanical Fatigue Deltas** (`openalex_kang2025_w4409349184`): Adds within-game velocity decay (`dv_ff_in_game` vs. Inning 1) alongside seasonal `dv_ff`, `dspin_ff`, `dext_ff`, `drel_drift`.
4. **High-Conviction & Tight-Spread Taker Selection** (Kalshi wide-spread microstructure): Tests whether filtering `L4_Taker_Ask` to edges that exceed the live spread + 7% taker fee yields statistically significant positive Net ROI.

## 2. Pre-Registered Taker Policies (Strict Post-Event `ts_entry` in `[ts_chk + 60s, ts_chk + 180s]`)

- `T1_All_3c`: All `L4_Taker_Ask` with `|p_v2 - mid_ord| >= 3.0c` (apples-to-apples vs. `EXP-045`).
- `T2_HighConv_6c`: `|p_v2 - mid_ord| >= 6.0c`.
- `T3_HighConv_8c`: `|p_v2 - mid_ord| >= 8.0c`.
- `T4_HookShock_NO`: `side == "NO"` & `|p_v2 - mid_ord| >= 5.0c` & `(p_hook_next >= 0.20 | dv_ff_in_game <= -1.0)`.
- `T5_TightSpread_6c`: `|p_v2 - mid_ord| >= 6.0c` & `spread_ord <= 0.06`.

## 3. Pre-Registered Acceptance Criteria (Locked 2026 Test `game_date >= 2026-06-15`)

- **AC1 (Survival + Bayesian Skill):** `Live_Surv_KB_v2` beats `Live_KB_v1` on locked Test LogLoss by `<= -3.0 bps` (95% game-date block-bootstrap CI `< 0`) AND achieves Hook-Hazard Brier Skill Score `> 0.05`.
- **AC2 (Positive Taker Net ROI):** At least one pre-registered taker policy (`T1`–`T5`, `n >= 200` Test orders) achieves Net ROI `>= +2.0%` after exact 7% Kalshi taker fees with 95% game-date block-bootstrap CI strictly `> 0%` on Locked 2026 Test.
- **AC3 (Dev/Test Consistency):** That same policy also achieves `> 0%` Net ROI on the Dev split (`game_date < 2026-06-15`).
- **Promotion Rule:** `PROMOTED` iff `AC1 & AC2 & AC3`; otherwise `REJECTED`.
