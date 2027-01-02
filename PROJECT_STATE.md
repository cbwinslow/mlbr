# `mlbr` Project State & Session Resume Protocol

> **Last Updated:** 2027-01-02
> **Canonical Workspace:** `/mnt/storage/Rprojects/mlbr` (homelab `cbwdellr720` — never clone on Windows `cbwwin`)
> **Branch / Sync:** `main` synced with `origin/main` & `gh-pages` live | `pkg/mlbr v0.5.1` (`0/0/0` `R CMD check`) | **96/96** Q-CRISP Studies ↔ Work-Along Labs 1:1 parity | **Linear:** `P-CLO-6`

---

## 1. Cold-Start & Post-`/compact` Resume Checklist (Read First!)

When starting a new session or resuming after `/compact`, read these in order before making edits:
1. **Operating Contract & Invariants:** [`AGENTS.md`](AGENTS.md) (Medallion Bronze/Silver/Gold, Full-Population Mandate, 4-Asset Dark Cyber plots, 1:1 Study ↔ Lab parity, Mandatory 3-part response format).
2. **Goal-Seek Workflow:** [`docs/GOAL_SEEK_LOOPER.md`](docs/GOAL_SEEK_LOOPER.md) (6-loop Q-CRISP + KB Research + Independent Adversarial Audit + Macro 5-Tier Cross-Impact).
3. **Settled Architecture Decisions:** Tail of [`DECISIONS.md`](DECISIONS.md) (`ADR-083` through `ADR-100` — CVAP abstention, clustered Shafer martingales, `Sqrt_VarCorr` VST, `<= 2¢` live IOC, `S2_Corr_Epistemic`, `gh-pages` local deploy, `PECOTA-Bio v3`, `Q_max = 25` live depth cap, `KXMLBGAME`/`KXMLBTOTAL`/`KXMLBF5` efficiency gates, `mlbr v0.5.0` multi-venue adapter, `KXMLBHIT`/`KXMLBHR` ghost-ask microstructure, live `KXMLBTOTAL`/`KXMLBF5TOTAL`/`KXMLBGAME` efficiency gates, strict `t = 0` Kelly sizing, game-clustered sandwich SEs, 5-series `2027` live tick logger, `PitchNet-Bat` component routing, `PECOTA-Bio v4` Polymarket futures abstention, `PitchNet v2.2` selective 3-of-5 bilinear promotion, and live keyless `2027` 40-man roster & transactions refresh).
4. **Machine Manifest & Recent Git History:**
   - Read [`data/manifest/agent_context.json`](data/manifest/agent_context.json) (auto-synced by `R/generate_agent_manifest.R` and `mlbr::lake_log_experiment()`).
   - Run `git status -sb && git log -n 10 --oneline`.
5. **Deterministic Verification Gate:** Run `make verify` (runs `proof_lake.R`, `proof_crosswalks()`, `generate_agent_manifest.R`, `test-pkg`, `test-r`, `pytest -q tests/`, and `check_guardrails.py`).

---

## 2. Current 5-Tier Predictive Engine Status (Waves 1–4 Complete)

| Tier | Production Stack | Key Verified Artifacts & ADRs |
| :--- | :--- | :--- |
| **Tier 1 (Atomic Telemetry)** | `PitchNet v2.1` + **`PitchNet-Bat` (`EXP-097`)** + **`PitchNet v2.2` Bilinear Matchup Heads (`EXP-099`, `T1`/`T2`/`T4`)** + `ssw_resid_in` + `Sequencing Entropy+` | `v_statcast_features`, `v_statcast_biomechanics`, `data/processed/exp097_batter_traits_2024_2026.parquet`, `data/processed/exp099_pitch_level_multitask.parquet`, `ADR-079`, `ADR-082`, `ADR-097`, `ADR-099` |
| **Tier 2 (Player Projections)** | **`PECOTA-Bio v3 + PitchNet-Bat Component Routing`** (`mlbr_vst_fit(..., method="sqrt")` + `M2_PitchNet_Bat` for `Hit%`/`BB%`/`K%` + `M1_Bio_v3` for `ISO`/`wOBA`) | `EXP-088` (`ADR-086`), `EXP-089` (`ADR-089`), `EXP-097` (`ADR-097`), `data/processed/exp089_pecota_bio_v3_2027_players.parquet` |
| **Tier 3 (Team & Context)** | `ADR-068` Orthogonal Statcast OAA + 3-yr Park Factors + `(game_date, game_pk)` traded-player attribution | `EXP-089` (`ADR-089`), locked `2026` 30-team proper **CRPS** `5.45 → 5.28 W` |
| **Tier 4 (Game & Season Sim)** | `C99 GameSimulator v4.0` + TempCal (`ADR-069`) + 12-team MLB Playoff Bracket (`10,000` seasons, preseason true-talent SD `~8.5 W`, `ADR-098`) + **Live `2027` 40-Man Roster Refresh (`EXP-100`, `ADR-100`)** | `EXP-089`, `EXP-098`, `EXP-100` (`R/ingest/snapshot_rosters_daily.R`, `LAD 91.3 W`, `NYM 87.0 W`, `PHI 85.8 W`, `MIN 85.8 W`, `KC 85.6 W`) |
| **Tier 5 (Live Markets & Ops)** | `M4 T5_NO_Only` + `S2_Corr_Epistemic` quadrature Kelly (strict `t=0` ordering & sizing) + `ADR-086` `<= 2¢` IOC + `ADR-090` `Q_max = 25` (max `50`) + `ADR-091`/`093`/`095`/`096` OOF H1 Market-Efficiency Gate (`w_pre = 0`, `w_live_totals = 0`, `w_live_ml = 0`, `100%` live cash to `KXMLBKS`; `KXMLBHIT`/`KXMLBHR` `NO_Only` queued for `2027` paper-tracking per `ADR-094`) + `mlbr v0.5.1` (`mlbr_boot_metric_delta`, `mlbr_fit_sym_ridge`, multi-venue adapter) + live Polymarket Gamma/CLOB & Odds API/Pinnacle adapters (`R/ingest/venue_adapters.R`) + `--pitchnet-bat-seed` (`ADR-097`) + anytime-valid Shafer martingale kill-switch (`shafer_kill_e >= 20`, `ADR-085`) + 5-series `2027` live L1 tick logger (`ops/mlbr-live-l1-ticks.service`) + **Unified Daily Ops Health Digest & `2027` Live Ops Rehearsal (`EXP-101`, `R/daily_ops_digest.R`)** + Linear Project `P-CLO-6` | `EXP-087`, `EXP-090`, `EXP-091`, `EXP-093`, `EXP-094`, `EXP-095`, `EXP-096`, `EXP-097`, `EXP-101`, `pkg/mlbr/R/market_adapter.R`, `R/ingest/venue_adapters.R`, `R/live_kprop_paper_trader.R`, `R/report_paper_trading.R`, `R/daily_ops_digest.R`, `ops/mlbr-live-kprop-paper.service`, `ops/mlbr-live-l1-ticks.service`, `ops/mlbr-daily-ops-digest.service`, `ops/mlbr-roster-snapshot.service` |

---

## 3. Next-Up Backlog (`2027` Spring Training & Opening Day)

1. **`2027` Opening Day Roster Refresh:** Re-run `Rscript models/89_pecota_bio_v3_2027_refresh.R --full` once Opening Day 40-man rosters finalize and benchmark against `2027` season win-total futures.
2. **`EXP-092` Sub-Second Live Tick Logger:** Pre-season read-only logger (`R/ingest/log_live_l1_ticks.py`, `ops/mlbr-live-l1-ticks.service`, `tests/test_log_live_l1_ticks.py`) is **built & unit-tested**; enable on Day 1 of Spring Training `2027` and execute [`docs/goals/exp092_live_tick_microstructure.md`](docs/goals/exp092_live_tick_microstructure.md) once live ticks accumulate.
3. **Site Publishing (`ADR-088`):** Run `make deploy-site` after any new Q-CRISP study/lab edits to publish `site/docs/` to `gh-pages`.
4. **KB Maintenance (`P2`):** Completed (`150` candidates evaluated, `130` new docs / `187` dual-embedded chunks added to `/srv/kb` on `2026-12-22`).
