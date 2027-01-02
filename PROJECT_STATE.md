# `mlbr` Project State & Session Resume Protocol

> **Last Updated:** 2027-01-02 (Phase A Complete: `EXP-101` through `EXP-108`)
> **Canonical Workspace:** `/mnt/storage/Rprojects/mlbr` (homelab `cbwdellr720` — never clone on Windows `cbwwin`)
> **Platform Tier:** Linux / Windows WSL2 Tier-1 (tracked `ops/` systemd templates + `ops/install_user_timers.sh`); macOS best-effort analytics via `MLBR_LAKE_ROOT`.
> **Branch / Sync:** `main` synced with `origin/main` & `gh-pages` live | `pkg/mlbr v0.5.1` (`0/0/0` `R CMD check`) | **97/97** Q-CRISP Studies ↔ Work-Along Labs 1:1 parity | **Linear:** `P-CLO-6`

---

## 1. Cold-Start & Post-`/compact` Resume Checklist (Read First!)

When starting a new session or resuming after `/compact`, read these in order before making edits:
1. **Operating Contract & Invariants:** [`AGENTS.md`](AGENTS.md) (Medallion Bronze/Silver/Gold, Full-Population Mandate, 4-Asset Dark Cyber plots, 1:1 Study ↔ Lab parity, Mandatory 3-part response format).
2. **Goal-Seek Workflow:** [`docs/GOAL_SEEK_LOOPER.md`](docs/GOAL_SEEK_LOOPER.md) (6-loop Q-CRISP + KB Research + Independent Adversarial Audit + Macro 5-Tier Cross-Impact).
3. **Settled Architecture Decisions:** Tail of [`DECISIONS.md`](DECISIONS.md) (`ADR-083` through `ADR-102` — CVAP abstention, clustered payout-normalized Shafer martingales, `Sqrt_VarCorr` VST, `<= 2¢` live IOC, `S2_Corr_Epistemic`, `gh-pages` local deploy, `PECOTA-Bio v3`, `Q_max = 25` live depth cap, `KXMLBGAME`/`KXMLBTOTAL`/`KXMLBF5` efficiency gates, `mlbr v0.5.1` multi-venue adapter, `KXMLBHIT`/`KXMLBHR` ghost-ask microstructure, `PitchNet-Bat`, `PitchNet v2.2`, live `2027` 40-man roster refresh, and `KXMLBOUTS` `M3_Hook_Spline_GAM` `PAPER_TRACK_2027`).
4. **Machine Manifest & Recent Git History:**
   - Read [`data/manifest/agent_context.json`](data/manifest/agent_context.json) (auto-synced by `R/generate_agent_manifest.R` and `mlbr::lake_log_experiment()`).
   - Run `git status -sb && git log -n 10 --oneline`.
5. **Deterministic Verification Gate:** Run `make verify` (`proof_lake.R`, `proof_crosswalks()`, `generate_agent_manifest.R`, `test-pkg`, `test-r`, `pytest -q tests/`, and `check_guardrails.py`).

---

## 2. Current 5-Tier Predictive Engine & Live Ops Stack (Waves 1–6 / Phase A Complete)

| Tier | Production Stack | Key Verified Artifacts & ADRs |
| :--- | :--- | :--- |
| **Tier 1 (Atomic Telemetry)** | `PitchNet v2.1` + `PitchNet-Bat` (`EXP-097`) + `PitchNet v2.2` Bilinear Matchup Heads (`EXP-099`, `T1`/`T2`/`T4`) + `ssw_resid_in` + `Sequencing Entropy+` | `v_statcast_features`, `v_statcast_biomechanics`, `data/processed/exp097_batter_traits_2024_2026.parquet`, `data/processed/exp099_pitch_level_multitask.parquet`, `ADR-079`, `ADR-082`, `ADR-097`, `ADR-099` |
| **Tier 2 (Player Projections)** | `PECOTA-Bio v3 + PitchNet-Bat Component Routing` (`mlbr_vst_fit(..., method="sqrt")` + `M2_PitchNet_Bat` for `Hit%`/`BB%`/`K%` + `M1_Bio_v3` for `ISO`/`wOBA`) | `EXP-088`, `EXP-089`, `EXP-097`, `data/processed/exp089_pecota_bio_v3_2027_players.parquet` |
| **Tier 3 (Team & Context)** | `ADR-068` Orthogonal Statcast OAA + 3-yr Park Factors + `(game_date, game_pk)` traded-player attribution | `EXP-089` (`ADR-089`), locked `2026` 30-team proper **CRPS** `5.45 → 5.28 W` |
| **Tier 4 (Game & Season Sim)** | `C99 GameSimulator v4.0` + TempCal (`ADR-069`) + 12-team MLB Playoff Bracket + Live `2027` 40-Man Roster Refresh (`EXP-100`, `ADR-100`) | `EXP-089`, `EXP-098`, `EXP-100` (`R/ingest/snapshot_rosters_daily.R`) |
| **Tier 5 (Live Bots, Execution & Ops)** | **Bot #1 (`KXMLBKS`):** `R/live_kprop_paper_trader.R` (`M4 T5_NO_Only`, `Q_max=25`, `<=2¢` IOC, `--max-runtime-sec 45000`, opt-in `--exec-mode paper\|dry-run\|demo`). **Bot #2 (`KXMLBOUTS`):** `R/live_outs_paper_trader.R` (`M3_Hook_Spline_GAM`, `T5_all`, `ADR-102` `PAPER_TRACK_2027`, daily `.rds` cache). **Execution & Reconciliation (`EXP-104`/`107`):** decoupled `python/execution/{base,kalshi_adapter}.py` + `R/execution_bridge.R` (RSA-PSS, Demo Sandbox default, double live-money latch) + `R/reconcile_demo_fills.R` (EOD Demo fill-rate, slippage & anomaly reconciliation). **Ops, Alerting & Spring Training Gate (`EXP-101`/`103`/`105`/`106`/`108`):** payout-normalized Shafer $Z_d \in [-1, 1]$ (`R/report_paper_trading.R`), dual-bot EOD settlement (`R/settle_live_paper_ledger.R`), dual-bot `R/daily_ops_digest.R`, secret-safe webhook/`ntfy` alerting (`R/ops_alert.R`), 6-series `EXP-092` L1 tick logger + Go/No-Go Gate Analyzer (`R/analyze_live_l1_ticks.R`), and 100% git-tracked `ops/` systemd units + `OnFailure=mlbr-notify-failure@%n.service`. | `EXP-087`..`EXP-108`, `ADR-085`..`ADR-102`, Linear `CLO-370`, `CLO-371`, `CLO-385`–`CLO-390` |

---

## 3. Calendar-Gated `2027` Launch Sequence (Phases B–D)

1. **Optional Operator Setup (Anytime Before Spring Training):**
   - Push Alerts: Create `~/.config/mlbr/alerts.env` (`chmod 600`) with `MLBR_ALERT_WEBHOOK_URL=https://ntfy.sh/<topic>` (or Discord/Slack webhook), then verify via `Rscript R/ops_alert.R --severity INFO --title "Test" --message "OK"`.
   - Kalshi Demo Credentials: Export `${KALSHI_API_KEY_ID}` & `${KALSHI_PRIVATE_KEY_PATH}` (Demo Sandbox) and run `python3 -m python.execution --mode demo --action balance`.
2. **Phase B — Spring Training `2027` (`CLO-337`, Mid-Feb `2027`):**
   - Enable in-season timers: `bash ops/install_user_timers.sh --inseason`.
   - Run 6-series `EXP-092` live L1 tick logger (`ops/mlbr-live-l1-ticks.service`) to measure true live MLB feed lag vs Kalshi repricing.
   - Run `KXMLBKS` in `--exec-mode demo` against `demo-api.kalshi.co` for end-to-end fill/position reconciliation dress rehearsal.
3. **Phase C — Opening Day `2027` (`CLO-338`, Late March `2027`):**
   - Re-run `Rscript models/89_pecota_bio_v3_2027_refresh.R --full` on final 26-man Opening Day rosters.
4. **Phase D — Controlled Micro-Stakes Live Launch:**
   - Promote `KXMLBKS` to real money **only** if `EXP-092` confirms `< 20s` live feed lag and Spring Training Demo rehearsal has zero reconciliation bugs (`KXMLBOUTS` stays `PAPER_TRACK_2027` until `n >= 400` live paper orders).
