# SPEC-43: Lineup-Surprise Repricing Latency & Post-Lineup (t0 - 3h / t0 - 2h) 1-Minute Tape Execution Audit (2026 KXMLBKS)

- **Experiment ID:** `EXP-043`
- **Status:** Executed (AC1=TRUE, AC2=FALSE, AC3=FALSE — REJECTED)
- **Date:** 2026-12-03
- **Governing ADRs:** `ADR-021` (Bronze Market History Privacy — Aggregate Outputs Only), `ADR-038` (`K4_v4_LiveLeash`), `ADR-040` (`EXP-042` Strict `t0 - 12h` Rejection)
- **Target ADR:** `ADR-041`

## 1. Objective & Hypothesis
`EXP-042` (`ADR-040`) proved that blind morning-open (`t0 - 12h`, pre-lineup) passive quoting loses `-1.95%` to `-5.18%` (`STRICT`), while the contrast against the pre-audit lookahead run isolated `+5.7` to `+9.7 pp` of realized ROI inside confirmed game-day lineup/catcher/umpire announcements.

**Hypothesis:** MLB confirmed 9-man starting lineups (`opp_lineup_k`) and starting catchers (`cat_csaa_1k`) typically publish `3–4` hours before first pitch, whereas home-plate umpires (`ump_k_eb`) publish later (`<= 2h`). We test:
1. **Repricing Latency:** On contracts with a large lineup-surprise probability shock (`|Δp_lineup| = |p_postlineup - p_prelineup| >= 2.0c`), how much of the shock remains unpriced at `t0 - 4h`, `t0 - 3h`, and `t0 - 2h` before `t0 - 30m` closing convergence?
2. **Post-Lineup Real-Tape Execution (`t0 - 3h` & `t0 - 2h`):** Using a strictly post-lineup causal model (`K4_v4_PostLineup_Causal`, guarded by `mlbr::assert_pit_causal(..., horizon_hours = 3.0)` so `ump_k_eb` is **explicitly excluded**) and real 1-minute tape fills (`mlbr::kalshi_passive_limits()` + `mlbr::kalshi_clv_summary()`), does entering at `t0 - 3h` or `t0 - 2h` (all `P2` orders or high-shock `|Δp_lineup| >= 2.0c` orders) retain positive filled CLV and positive filled-only Net ROI?

## 2. Strictly Causal Models & Horizons
- **`K4_PreLineup` (`horizon_hours = 12.0`):** `opp_team_k_causal` (`d < t`), zero lineup/catcher/umpire features (`mlbr::assert_pit_causal(..., 12.0)`).
- **`K4_PostLineup` (`horizon_hours = 3.0`):** `opp_lineup_k` + `cat_csaa_1k`, zero `ump_k_eb` (`mlbr::assert_pit_causal(..., 3.0)`).
- **Lineup Shock:** `dp_lineup_c = 100 * (p_postlineup - p_prelineup)` (in cents).
- **Entry Horizons:** `H03 (t0 - 3h)` (`[t0 - 12600, t0 - 10800]`) and `H02 (t0 - 2h)` (`[t0 - 9000, t0 - 7200]`), plus `H04 (t0 - 4h)` (`[t0 - 16200, t0 - 14400]`) for the repricing-latency curve.
- **Fill Window:** Strictly causal `(ts_entry, t0 - 1800]` under both `STRICT` (queue-cleared) and `TOUCH` (top-of-queue) rules on Kalshi's integer-cent grid via `mlbr::kalshi_passive_limits()`.

## 3. Pre-Registered Acceptance Criteria (Locked 2026 Test, `STRICT` Fills)
- **AC1 (Measurable Repricing Latency):** On high lineup-shock contracts (`|dp_lineup_c| >= 2.0c`), signed midpoint move to close `sign(dp_lineup_c) * (q_close - q_h)` at `H03` or `H02` has a strictly positive 95% date-bootstrap lower bound (`> 0.00c`).
- **AC2 (Positive Post-Lineup Real-Tape EV):** At least one tier (`L1`–`L4`) at `H03` or `H02` (`All_P2` or `HighShock_P2`, `STRICT` fills, `fill_rate_pct >= 25.0`) achieves `clv_filled_lo_c > 0.00c` AND `roi_filled_pct > 0%`.
- **AC3 (Live/Paper-Trading Gate):** At least one tier at `H03` or `H02` (`STRICT` fills, `fill_rate_pct >= 25.0`) achieves `roi_filled_lo_pct > 0%` AND `clv_filled_lo_c > +1.00c`.

## 4. Privacy & Deliverables (`ADR-021`)
- Zero row-level Kalshi prices in any public artifact.
- Aggregate Gold Parquets: `data/processed/kalshi_2026_lineup_repricing_latency.parquet` & `data/processed/kalshi_2026_postlineup_execution_audit.parquet`.
- 2 Dark Cyber 4-asset figures (`fig43_lineup_shock_repricing_curve`, `fig43_postlineup_strict_filled_roi`), Study 43, Lab 43 (`R` + `QMD`), `_quarto.yml`, `DECISIONS.md` (`ADR-041`), and `experiments/registry.json`.
