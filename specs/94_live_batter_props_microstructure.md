# Specification 94: Live In-Game Batter Props (`KXMLBHIT` `1+ Hit` & `KXMLBHR` `1+ HR`) Remaining-PA Survival & Sticky-Quote Microstructure Audit (`EXP-094`)

> **Status:** Pre-Registered (`2026-12-23`)
> **Tier:** Tier 5 (Live Prediction Markets & Multi-Market `S2` Portfolio)
> **Related ADRs:** `ADR-001`, `ADR-021`, `ADR-023`, `ADR-080`, `ADR-085`, `ADR-086`, `ADR-087`, `ADR-090`, `ADR-091`, `ADR-093`

---

## 1. Research Motivation
Across `EXP-091` (`ADR-091`) and `EXP-093` (`ADR-093`), we proved that **all four major pre-game Kalshi MLB markets** (`KXMLBGAME`, `KXMLBTOTAL`, `KXMLBF5TOTAL`, `KXMLBF5`) are semi-strong efficient vs. `Sim-v4`, whereas live in-game pitcher strikeouts (`KXMLBKS`) deliver `+8.20%` to `+9.48%` Net Taker ROI via `Foucault (2016)` sticky-quote underreaction after `0–1 K` innings amplified by pitch-count hook hazards (`EXP-081`).

The exact batter-side structural analogue is **Remaining Plate Appearance (`PA`) Survival** on live in-game batter props:
- **`KXMLBHIT` (`1+ Hit`, `floor_strike = 0.5`):** `139,160` finalized `2026` markets (`21.1M` 1-minute candles).
- **`KXMLBHR` (`1+ HR`, `floor_strike = 0.5`):** `81,760` finalized `2026` markets (`16.1M` 1-minute candles, median volume `1,101` contracts).

When a starting batter goes **`0-for-2` by the 5th inning** or **`0-for-3` by the 7th inning**, their remaining PA count shrinks sharply as a function of `inning`, `batting_order_slot` (`1–9`), `score_diff` (bottom-of-9th home-team censoring & blowout pinch-hit/defensive-sub risk), and `outs`. If live batter-prop market makers lag in repricing remaining-PA decay after failed PAs, `NO_Only` taker entries could unlock a **second uncorrelated positive-EV live Tier-5 leg** alongside `KXMLBKS`.

---

## 2. Strictly Causal Checkpoint & Feature Architecture
- **Population:** All regular-season `2026` MLB games with `live_pitch_timestamps` (`season=2026`) and `v_statcast` (`game_year = 2026, game_type = 'R'`).
- **Post-PA Live Checkpoints:** At the exact final-pitch timestamp (`ts_chk = max(pitch_end_ts)`) of each completed plate appearance (`pa_num = 1, 2, 3, 4`) for every starting batter (`inning <= 8`) where the contract is still live (`hits_so_far == 0` for `KXMLBHIT`; `hr_so_far == 0` for `KXMLBHR`).
- **Strictly Causal Features (`d < game_date`, Zero Future Leakage):**
  1. **Remaining-PA State (7 features):** `factor(inning_cap)` (`1..8`), `pa_num`, `lineup_slot` (`1..9` from batting order of first appearance), `is_home_bat`, `score_diff_bat` (batting team score minus opponent score), `blowout_abs = pmin(abs(score_diff_bat), 10)`, and `is_late_lead_home = (is_home_bat == 1 & inning >= 7 & score_diff_bat > 0)`.
  2. **Causal Batter Skill Priors (`d < game_date`):** Expanding same-season Empirical Bayes hit rate `eb_hit_pa = (cum_h + 150 * 0.228) / (cum_pa + 150)` and HR rate `eb_hr_pa = (cum_hr + 250 * 0.031) / (cum_pa + 250)` anchored to prior-season (`2025`) Statcast batter rates when available.
- **Two-Stage Chronological Model (`2026 H1 < 2026-07-01` Fit → Locked `2026 H2 >= 2026-07-01` Test):**
  - **Stage 1 (Remaining-PA Count):** Poisson GLM `glm(pa_rem ~ factor(inning) + pa_num + lineup_slot + is_home_bat + score_diff_bat + blowout_abs + is_late_lead_home, family = poisson)` predicting $\hat{\mu}_{\text{PA,rem}}$.
  - **Stage 2 (Remaining Event Probability):** Analytic compound probability feature $z_{\text{surv}} = \text{logit}(1 - (1 - \text{eb\_rate})^{\hat{\mu}_{\text{PA,rem}}})$ combined with state terms in a chronological logistic model predicting $P(\text{Hit}_{\text{rem}} \ge 1)$ and $P(\text{HR}_{\text{rem}} \ge 1)$.
  - **5-Fold Date-Clustered OOF `H1` Gate (`ADR-091` / `ADR-093`):** Evaluate `H1` Log-Loss delta and `H1` `20s`-delay taker ROI strictly out-of-fold on `H1`.

---

## 3. Exact `ADR-090` Execution & `ADR-021` Guardrails
- **Market Matching:** Match `(game_date, normalized_batter_name)` 1-to-1 to finalized `KXMLBHIT` (`floor_strike == 0.5`) and `KXMLBHR` (`floor_strike == 0.5`) markets (dropping any ambiguous same-date name collisions), asserting `< 0.5%` official-scorer Hit↔Error revision rate (logging exact `n_mismatches`) and grading all trades strictly on Kalshi's actual settlement `y_out`.
- **2-Stage `20s` Live Execution (`ADR-090`):**
  - Stage 1 (`q0`): First clean quote (`0 < yes_bid <= yes_ask < 1`, `>= 1` cent fallback) in `[ts_chk, ts_chk + 300]`; freeze signal cohort at `spread0 <= 0.15` and net executable `t = 0` edge `edge_no0 = p_no_shrunk - (no_ask0 + fee_no0) >= 0.03` (`NO_Only`, plus `YES_Only` diagnostic) — triggering on executable `no_ask0` rather than `mid0` to eliminate wide-mid ghost-ask illusions. Deduplicate to first entry per `(game_pk, batter_id)` across all gates.
  - Stage 2 (`q20`): Execute at first clean quote in `[ts_q0 + 20, ts_chk + 300]` with `1¢` and `2¢` IOC slippage and `mlbr::mlbr_venue_fee("kalshi", ..., fee_mult = 0.5)` / `mlbr::mlbr_venue_settle("kalshi", ...)`.
- **`ADR-021`:** Strip all raw tickers, contract IDs, and raw quote prices via `mlbr::mlbr_strip_public_market_cols()` before exporting Gold Parquets (`data/processed/exp094_*.parquet`) or `site/`.

---

## 4. Pre-Registered Gates & Deliverables
1. **Gate 1:** Locked `2026 H2` Log-Loss vs. `Kalshi_Live_Mid` (`4,000`-rep `game_pk`-clustered bootstrap, `95% CI upper < 0 bps`).
2. **Gate 2:** Locked `2026 H2` `20s`-delay `1¢` IOC Net Taker ROI (`95% CI lower > 0%`) and `game_pk`-clustered Shafer $E_T^{\text{clus}}$.
3. **Gate 3:** `$10,000` locked `2026 H2` sequential intraday portfolio comparing `P1_KProp_Only` (`ADR-090`) vs. `P2_Combined_Naive` vs. `P3_Combined_S2_Gated` (`0.20x` fractional Kelly, causal `5%` per-game / `50%` daily caps, symmetric `Q_max = 25`, strictly causal OOF `H1` Efficiency Gate requiring `H1` `95% CI lower > 0%` and `H1` Log-Loss `< 0`).
- **Deliverables:** `models/94_live_batter_props_microstructure.R`, `models/exp094_summary.json`, 3 Dark Cyber 4-Asset figures (`models/fig_94_*`), `data/processed/exp094_*.parquet`, Study 90 + Lab 90 (`90/90` parity), `ADR-094`, `experiments/registry.json`.
