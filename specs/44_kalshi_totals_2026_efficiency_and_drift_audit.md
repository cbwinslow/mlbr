# SPEC-44: Real 2026 Kalshi `KXMLBTOTAL` Market-Efficiency, Online EB Drift (`EXP-037`) & 1-Minute Tape Execution Audit

- **Experiment ID:** `EXP-044`
- **Status:** Executed (AC1=FALSE, AC2=FALSE, AC3=FALSE — REJECTED)
- **Date:** 2026-12-03
- **Governing ADRs:** `ADR-021` (Bronze Market History Privacy — Aggregate Outputs Only), `ADR-035` (`EXP-037` Online EB Drift Totals), `ADR-041` (`mlbr` Execution & PIT-Causality Tools)
- **Target ADR:** `ADR-042`

## 1. Objective & Hypothesis
`EXP-038`–`EXP-043` audited real 2026 Kalshi `KXMLBKS` and `KXMLBGAME` markets, leaving **Game Totals (`KXMLBTOTAL`, `~30,215` 2026 contracts across `2,481` games)** as the final unaudited pillar of the 3-market benchmark trilogy. Meanwhile, `EXP-037` (`ADR-035`) validated pure causal Online EB Drift ($N_0 = 500$, $d < t$) on `2022–2025` Totals (`-15.68 bps` pooled OOS).

**Hypothesis:** Auditing frozen `2021–2025` Negative Binomial Totals (`T0_Static`) and `EXP-037` Online EB Drift (`T1_OnlineEB_Drift`, $N_0 = 500$, $d < t$) against real 2026 Kalshi `KXMLBTOTAL` quotes (`H12 = t0 - 12h` and `H005 = t0 - 30m`) will test:
1. Whether `T1_OnlineEB_Drift` improves 2026 OOS log-loss over `T0_Static` on real `KXMLBTOTAL` ladders.
2. How closely `T1_OnlineEB_Drift` tracks real 2026 Kalshi `KXMLBTOTAL` midpoints `q_h` (`H12` and `H005`) and whether it adds incremental information (`dLL(B - A) < 0`).
3. Whether `P2_Best_Single_Rung` (`edge > 4c`) at `H12 (t0 - 12h)` retains positive real-tape `STRICT` filled CLV and Net ROI across `(ts_12h, t0 - 30m]`.

## 2. Strictly Point-in-Time Causal Design
- **Features (`mlbr::assert_pit_causal(..., horizon_hours = 12.0)`):** Prior-season (`season - 1`) EB park run factor `pf_runs`, prior-season EB starter FIP sum `sp_fip_sum` (shrunk to `4.15` with `n0 = 80 IP`), plus strictly causal ($d < t$) Online EB Drift ($N_0 = 500$) for `T1`. Zero same-day lineup, catcher, or umpire leakage.
- **Universe:** 2026 `KXMLBTOTAL` contracts deterministically matched by event suffix (`26APR011215ATHATL`) to gated non-postponed `KXMLBGAME` events (`market_benchmark_gate_2026.parquet`), using `mlbr::kalshi_candle_snapshot()` for `H12` and `H005`.
- **Execution Audit:** `mlbr::kalshi_passive_limits()` + `mlbr::kalshi_clv_summary()` over `(ts_12h, t0 - 30m]` (`STRICT` & `TOUCH`) on `P2_Best_Single_Rung` (`edge > 4c` per `game_pk`).

## 3. Pre-Registered Acceptance Criteria (Locked 2026 Test)
- **AC1 (2026 Drift Validation):** `T1_OnlineEB_Drift` improves Test Log-Loss over `T0_Static` across all locked 2026 Test `KXMLBTOTAL` contracts (95% date-bootstrap CI `< 0 bps`).
- **AC2 (Incremental Market Information):** `T1_OnlineEB_Drift` adds statistically significant information over Kalshi `KXMLBTOTAL` midpoint `q_h` (`dLL(B - A)` 95% CI `< 0 bps`) at `H12` or `H005`.
- **AC3 (Real-Tape Execution Gate):** At least one passive or taker tier (`L1`–`L4`, `STRICT` fills, `fill_rate_pct >= 25.0`) at `H12` achieves `roi_filled_lo_pct > 0%` AND `clv_filled_lo_c > +1.00c`.

## 4. Privacy & Deliverables (`ADR-021`)
- Zero row-level Kalshi prices in any public artifact.
- Aggregate Gold Parquets: `data/processed/kalshi_2026_totals_efficiency_audit.parquet` & `data/processed/kalshi_2026_totals_execution_audit.parquet`.
- 2 Dark Cyber 4-asset figures (`fig44_totals_efficiency_and_drift_2026`, `fig44_totals_h12_strict_filled_roi`), Study 44, Lab 44 (`R` + `QMD`), `_quarto.yml`, `DECISIONS.md` (`ADR-042`), and `experiments/registry.json`.
