# SPEC-42: Morning-Open (t0 - 12h) Passive Maker Fill-Rate & Adverse-Selection 1-Minute Tape Audit (2026 KXMLBKS)

- **Experiment ID:** `EXP-042`
- **Status:** Executed (Strict `t0 - 12h` Point-in-Time Causal Audit)
- **Date:** 2026-12-03
- **Governing ADRs:** `ADR-021` (Bronze Market History Privacy — Aggregate Outputs Only), `ADR-038` (`K4_v4_LiveLeash` Baseline), `ADR-039` (`EXP-041` Opening-vs-Closing CLV Audit)
- **Target ADR:** `ADR-040`

## 1. Objective & Hypothesis
`EXP-041` (`ADR-039`) found that scoring `K4_v4_LiveLeash` against `t0 - 12h` Kalshi `KXMLBKS` quotes produced `+2.54c` notional CLV and `+4.62%` notional Maker @ Mid ROI. However, two critical real-world microstructure constraints must be audited before any prospective paper-trading or live execution:
1. **Strict `t0 - 12h` Point-in-Time Feature Causality:** Confirmed 9-man starting lineups (`opp_lineup_k`), starting catchers (`cat_csaa_1k`), and home-plate umpires (`ump_k_eb`) are NOT announced at `t0 - 12h` (they drop ~`t0 - 3h` to `t0 - 4h`). Using `t0 - 30m` game-day features at `t0 - 12h` introduces severe lookahead leakage.
2. **Real 1-Minute Tape Fill-Rate & Adverse Selection (Winner's Curse):** Passive resting limits on sharp signals often go unfilled while stale limits get picked off.

**Hypothesis:** Under **strictly `t0 - 12h`-causal features** (prior-game `d < t` opponent team rolling K-rate, zero same-day lineup/catcher/umpire information) and **exact 1-minute bronze tape fills** in `(ts_entry, t0 - 30m]`, we test whether any passive limit tier (`L1_Maker_Bid`, `L2_Maker_Mid`, `L3_Maker_Improve1c`) retains statistically positive filled CLV and positive filled-only Net ROI on locked 2026 `KXMLBKS` Test data.

## 2. Strictly `t0 - 12h`-Causal Upstream Model & Universe
- **Model (`K4_v4_MorningOpen_Causal`):** Rolling `2024–2025` NegBin refit (`n = 9,714` starts) using strictly `t0 - 12h`-available features only: `log(prior_exp_so)`, `log(dyn_bf)`, strictly causal `d < t` opponent team rolling K-rate `opp_team_k_causal` (EB prior `0.224`, `n0 = 200 PA`), `sp_ivb_slot`, `pf_so`, `dyn_csw`, `dyn_k`, `log(prev_pitches_ema)`, `is_post_il`, `is_short_rest`, `roll_csw_30d`, plus causal Online EB Drift ($N_0 = 500$, $d < t$). **Excluded:** same-day `opp_lineup_k`, `cat_csaa_1k`, and `ump_k_eb`.
- **Universe:** Locked 2026 `KXMLBKS` contracts passing `market_benchmark_gate_2026.parquet` (`status == "included"`, non-postponed `lead_hours <= 12h`) with a valid opening snapshot in `[t0 - 45000, t0 - 43200]` (`t0 - 12h`).
- **Primary Evaluation Window:** Locked `window == "test"` (`P2_Best_Single_Rung` candidate orders with `edge_mid > 4c`). `window == "development"` is reported only as a secondary diagnostic check.

## 3. Execution Tiers & Causal 1-Minute Fill Rules
All passive orders are posted strictly *after* the opening snapshot timestamp `ts_entry` and remain open until `t0 - 1800` (`t0 - 30m`). Only candles with `ts > ts_entry` and `ts <= t0 - 1800` can trigger a fill.

### Execution Tiers (evaluated on the identical `P2_Best_Single_Rung` candidate order set)
1. **`L1_Maker_Bid`** (Passive Join-Bid): `YES` @ `bid_12h`, `NO` @ `1 - ask_12h`.
2. **`L2_Maker_Mid`** (Passive Midpoint, strictly non-crossing): `YES` @ `min(round_cent(q_12h), ask_12h - 0.01)` (floored at `bid_12h`), symmetric for `NO`.
3. **`L3_Maker_Improve1c`** (Aggressive Passive, 1c inside Mid, strictly non-crossing): `YES` @ `min(round_cent(q_12h + 0.01), ask_12h - 0.01)` (floored at `bid_12h`), symmetric for `NO`.
4. **`L4_Taker_Ask`** (Immediate Crossing Benchmark — 100% fill at `t0 - 12h`, pays `kalshi_taker_fee`).

### Fill-Detection Stringency Regimes (over `ts ∈ (ts_entry, t0 - 1800]`, exact integer-cent grid)
- **`STRICT` (Primary — Queue-Cleared / Trade-Through):**
  - `YES` limit at `L_yes`: filled iff `MIN(yes_ask_low) <= L_yes` **OR** `MIN(price_low) < L_yes`.
  - `NO` limit at `L_no` (`S_yes = 1 - L_no`): filled iff `MAX(yes_bid_high) >= S_yes` **OR** `MAX(price_high) > S_yes`.
- **`TOUCH` (Secondary Upper Bound — Top-of-Queue Touch):**
  - `YES` limit at `L_yes`: filled iff `MIN(yes_ask_low) <= L_yes` **OR** `MIN(price_low) <= L_yes`.
  - `NO` limit at `L_no` (`S_yes = 1 - L_no`): filled iff `MAX(yes_bid_high) >= S_yes` **OR** `MAX(price_high) >= S_yes`.

### Accounting & Uncertainty
- Passive fills pay exact `mlbr::kalshi_maker_fee(L, contracts = 1L, round_up = TRUE)` with **zero** synthetic markout haircut.
- All CLV and Net ROI 95% confidence intervals use **game-date cluster bootstrap** (`B = 1,500` in `--full`, `B = 300` in `--smoke`).
- Adverse selection is quantified directly as `AS_gap_mid_c = mean(CLV_mid | filled) - mean(CLV_mid | unfilled)`.

## 4. Pre-Registered Acceptance Criteria (Locked 2026 Test, `STRICT` Fills)
- **AC1 (Realized Filled CLV):** At least one passive tier (`L1`–`L3`) achieves `fill_rate_pct >= 25.0` AND strictly positive filled-only CLV (`clv_filled_lo_c > 0.00c`).
- **AC2 (Positive Filled Maker EV):** At least one passive tier (`L1`–`L3`) achieves `fill_rate_pct >= 25.0` AND positive point-estimate filled-only Net ROI (`roi_filled_pct > 0%`).
- **AC3 (Live-Execution / Paper-Trade Gate):** At least one passive tier (`L1`–`L3`) achieves `fill_rate_pct >= 25.0`, `roi_filled_lo_pct > 0%`, AND `clv_filled_lo_c > +1.00c`.

## 5. Privacy & Deliverables (`ADR-021`)
- **Zero row-level Kalshi prices** may be committed or written to public artifacts.
- Aggregate-only Gold Parquet: `data/processed/kalshi_2026_morning_open_fill_rate_audit.parquet`
- 2 Dark Cyber 4-asset figures (`.png`, `.rds`, `.parquet`, `.html`):
  1. `fig42_morning_open_fill_vs_adverse_selection` (Fill Rate vs. Filled/Unfilled CLV across `L1`–`L4` under both `STRICT` & `TOUCH`)
  2. `fig42_morning_open_filled_roi_vs_notional` (Notional 100%-Fill ROI vs. Real-Tape `STRICT` Filled-Only Net ROI & 95% Date-Bootstrap CIs across `L1`–`L4`)
- Study 42 (`site/analyses/42_kalshi_morning_open_fill_rate_tape_2026.qmd`), Lab 42 (`workbooks/lab42_kalshi_morning_open_fill_rate_tape_2026_workbook.R` + `site/workbooks/lab42_kalshi_morning_open_fill_rate_tape_2026_workbook.qmd`), `_quarto.yml` wiring, `DECISIONS.md` (`ADR-040`), and `experiments/registry.json` entry via `mlbr::lake_log_experiment()`.
