# `/goal` Prompt — `EXP-097`: `PitchNet-Bat` Batter-Centric Hawk-Eye Swing-Tracking, Pitch Recognition & Multi-Tier Projection Upgrade

> **Created:** 2026-12-25
> **Framework:** `mlbr` 6-Loop Goal-Seek Looper ([`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md))
> **Spec:** [`specs/97_pitchnet_bat_hawkeye.md`](../../specs/97_pitchnet_bat_hawkeye.md)

## Objective
Build, audit, and validate **`PitchNet-Bat`** — a full-population (`2023–2026`, `2.86M` regular-season pitches, `1.12M` Hawk-Eye tracked swings) batter-centric 3-stage swing-tracking and pitch-recognition decomposition (`SD+` Swing Decisions, `Bat2Ball+` Contact & Bat-Pitch Plane Alignment, `BatPower_HE+` Hawk-Eye Contact Damage), and rigorously evaluate its chronological out-of-sample lift across:
1. **Tier 1 (Atomic Pitch Telemetry):** Locked `2026` pitch-level whiff log-loss and BIP `woba_value` RMSE over pitcher-only `PitchNet v2.1`.
2. **Reliability & Stabilization:** Split-half reliability ($r_{SB}$) and stabilization $N_{50}$ of all `PitchNet-Bat` traits vs. traditional `wOBA`, `K%`, `BB%`, `ISO`, `xwOBA`, and `Barrel%`.
3. **Tier 2 (`PECOTA-Bio v3` Projections):** Locked `2025 → 2026` out-of-sample next-season RMSE lift over `M0_PECOTA_Base` and `M1_PECOTA_Bio_v3` (`EXP-089`) across 5 targets (`K%`, `BB%`, `ISO`, `wOBA`, `Hit%`), with player-clustered bootstrap (`N_BOOT = 4,000`).
4. **Tier 5 (`KXMLBKS` Opposing-Lineup Alpha Bridge):** Strictly causal `2026` pre-game opposing-lineup K-resistance test (`L1_PitchNet_Bat_K` vs. `L0_Raw_K`) on `~4,800` starter appearances and `KXMLBKS` starter strikeout contracts.

## Hard Invariants & Guardrails
- **Zero Temporal Leakage:** All pitch-level run-value tables, whiff/damage models, EB shrinkage priors, and `PECOTA-Bio` projection weights must be fit strictly on seasons `< target_year` (`2024 → 2025` train, `2025 → 2026` locked holdout).
- **Full-Population Materialization:** No arbitrary subsampling in `--full` mode; support `--smoke` for fast end-to-end validation.
- **Independent Read-Only Adversarial Audit:** Run an independent read-only subagent audit before publication; resolve every `BLOCKING` and `MAJOR` finding and re-run `--full`.
- **1:1 Study ↔ Lab Parity & 4-Asset Figures:** Publish Study 93 (`site/analyses/93_pitchnet_bat_hawkeye.qmd`), runnable Lab 93 (`workbooks/lab93_pitchnet_bat_hawkeye.R` + `site/workbooks/lab93_pitchnet_bat_hawkeye.qmd`), 3 Dark Cyber 4-asset figures (`.png`, `.rds`, `.parquet`, `.html` via native `plotly::plot_ly()`), Gold ZSTD Parquets, `ADR-097` in `DECISIONS.md`, and `experiments/registry.json` entry.
