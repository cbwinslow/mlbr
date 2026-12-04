# SPEC-49: 2026 MLB ABS Challenge Regime (KB `arxiv_2609_03786`) & Live In-Game Hook-Survival Transfer to `KXMLBHA`, `KXMLBERA`, and `KXMLBF5TOTAL`

- **Experiment ID:** `EXP-049`
- **Target ADR:** `ADR-047`
- **Tier:** Tier 5 (Market Pricing & Live Microstructure) + Tier 1/2 (ABS Strike-Zone Regime)
- **Status:** Pre-Registered (Written BEFORE viewing any 2026 `KXMLBHA`, `KXMLBERA`, or `KXMLBF5TOTAL` market outcomes or P&L)
- **Date:** 2026-12-04

## 1. Scientific & Economic Motivation
1. **2026 ABS Challenge Regime Shift (KB `arxiv_2609_03786`, `arxiv_2609_25525`, `arxiv_2605_16237`):**
   - MLB officially deployed the Automated Ball-Strike (ABS) Challenge System across all regular-season games in 2026 (17-inch-wide 2D rectangle at midpoint of home plate, 27%–53.5% of standing height, 2 unsuccessful challenges per team).
   - KB `arxiv_2609_03786` demonstrated on KBO data that human umpires exhibited massive count-pressure bias in the 0.25-ft (`3-inch`) strike-zone boundary band (`-17.17 pp` on `0-2` counts, `+6.61 pp` on `3-0` counts vs. `0-0`) plus significant catcher-framing heterogeneity — biases that compress sharply under ABS.
   - We test whether MLB 2026 vs. 2025 Statcast taken pitches replicate this compression in the 0.25-ft boundary band, and whether strictly causal (`d < t`) umpire/catcher Called-Strike Over Expected (CSOE) still carries incremental predictive skill in 2026.
2. **Live In-Game Hook-Survival Transfer Beyond `KXMLBKS`:**
   - `EXP-046` (`ADR-044`) and `EXP-047` (`ADR-045`) proved that live in-game `KXMLBKS` (Pitcher Strikeouts) is the ONLY confirmed real-tape taker alpha regime (`+6.16%` at `+0c`, `+4.17% [+0.30%, +7.84%]` at `+1c` adverse slippage, deduplicated 1 best-edge strike/checkpoint, `<= 0.02x` Kelly / `<= 0.50%` bankroll cap) because live market makers lag real-time pitch biomechanics + manager hook hazard + 3-day bullpen workload.
   - Does this exact live hook-survival alpha transfer to the three adjacent live pitcher/early-game series on Kalshi 2026?
     - **`KXMLBHA`** (Pitcher Hits Allowed, `5,419` markets, Aug 18 – Oct 29, 2026): starter hook directly censors remaining hits allowed!
     - **`KXMLBERA`** (Pitcher Earned Runs Allowed, `4,575` markets, Aug 18 – Oct 29, 2026): starter hook directly censors remaining runs allowed!
     - **`KXMLBF5TOTAL`** (First 5 Innings Total Runs, `17,360` markets, Mar 26 – Oct 29, 2026): live end-of-inning checkpoints `I in 1:4` combine starter hook survival + bullpen workload + Open-Meteo `air_density_kgm3` / `wind_out_mph`!

## 2. Strictly Causal Design & Zero-Leakage Guards
- **ABS Boundary Engine (`mlbr::abs_zone_boundary_features()`):**
  - Evaluates taken pitches (`called_strike` vs `ball`) in the 0.25-ft boundary band around the 17-inch + ball-radius (`0.833 ft`) strike zone.
  - Strictly causal (`d < t`) rolling umpire and catcher CSOE (Empirical Bayes shrunk toward 0) using only prior-date games.
- **Data Splits (Zero Overlap):**
  - **`KXMLBF5TOTAL`:** Full 2026 season — Dev (`game_date < 2026-07-01`, scored via 5-fold date-blocked OOF CV) vs. Locked Test (`game_date >= 2026-07-01`, strictly OOS).
  - **`KXMLBHA` & `KXMLBERA`:** Because Kalshi launched both series on `2026-08-18`, all live hook-survival (`mlbr::fit_live_hook_survival(..., cross_fit = TRUE)`) and per-BF Hit/Run rate models are trained strictly on **pre-launch 2026 Statcast games (`game_date < 2026-08-17`)** and evaluated **100% Out-of-Sample** on the entire `2026-08-18` to `2026-10-29` live tape!
- **Execution & Microstructure Discipline (Same as `EXP-047` / `ADR-045`):**
  - Strictly post-event active quotes `[ts_chk + 60s, ts_chk + 180s]` after each end-of-inning pitch timestamp (`data/raw/mlbmeta/live_pitch_timestamps/season=2026/`).
  - Deduplicated **1 best-edge strike per `(game_pk, entity, inning)` checkpoint**.
  - Exact Kalshi taker fee via `mlbr::kalshi_taker_fee(p_eff, multiplier = 0.5, contracts = 1L, round_up = TRUE)`.
  - Adverse slippage stress test at `+0c`, `+1c`, and `+2c`.
  - Strictly causal prior-20m volume filter (`[ts_chk - 1200, ts_chk]`).
  - Daily-settled bankroll simulation at `0.02x` Fractional Kelly (`0.50%` risk cap/checkpoint per `ADR-045`).
  - **Privacy (`ADR-021`):** Zero raw Kalshi prices or `KXMLB*` tickers published; aggregate metrics, sweeps, and anonymized daily bankroll curves only.

## 3. Pre-Registered Acceptance Criteria (All Must Hold to `ACCEPT`)
- **AC1 (ABS Regime Verification):** 2026 MLB Statcast 0.25-ft boundary pitches show statistically significant compression (`|delta| > 1.0 pp`, `p < 0.001`) in count-pressure bias (`0-2` and/or `3-0` vs `0-0`) compared to 2025 pre-ABS Statcast.
- **AC2 (Live Calibration Skill):** On Locked Test / Pre-Launch OOS, the live hook-survival model (`Live_Surv_KB`) beats the static baseline (`Live_Base`, remaining-innings/BF constant rate) by `>= 10 bps` LogLoss (`95%` date-clustered bootstrap CI strictly `< 0`) on at least two of the three series (`KXMLBHA`, `KXMLBERA`, `KXMLBF5TOTAL`).
- **AC3 (Real-Tape Taker Profitability After Fees & `+1c` Slippage):** On at least one of `{KXMLBHA, KXMLBERA, KXMLBF5TOTAL}`, the deduplicated `T5_TightSpread_6c` (or `T6_Tight4c_Edge8c`) live taker strategy achieves positive net ROI with `95%` game-date-clustered bootstrap lower bound `> 0%` at `+1c` adverse slippage (on top of exact `mlbr::kalshi_taker_fee()`), AND daily-settled `0.02x` Kelly (`0.50%` cap) achieves positive compounded return with `MaxDD > -25%`.

## 4. Planned Outputs
- Package Release #6: `pkg/mlbr/R/abs_and_live_props.R` + `pkg/mlbr/tests/testthat/test-abs-and-live-props.R` (`R CMD check 0/0/0`)
- Model script: `models/49_kalshi_2026_abs_and_live_ha_era_f5.R` (`--smoke` and `--full`)
- Gold Parquets (aggregate-only):
  - `data/gold/mlb_2025_2026_abs_regime_audit.parquet`
  - `data/gold/kalshi_2026_live_ha_era_f5_model_skill.parquet`
  - `data/gold/kalshi_2026_live_ha_era_f5_execution_audit.parquet`
- Figures (Dark Cyber 4-asset): `fig49_abs_regime_compression`, `fig49_live_ha_era_f5_audit`
- Study 49 + Lab 49 (`R` + `QMD`) + `_quarto.yml` (`49/49` parity) + `ADR-047`
