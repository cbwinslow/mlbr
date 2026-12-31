# `/goal` Prompt — `EXP-098`: `PECOTA-Bio v4` Component-Routed `PitchNet-Bat` Team Refresh & Live Polymarket `2027` World Series Futures Value Audit

> **Created:** 2026-12-31
> **Linear Issue:** `CLO-341` (Project `P-CLO-6`)
> **Framework:** `mlbr` 6-Loop Goal-Seek Looper ([`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md))
> **Spec:** [`specs/98_pecota_bio_v4_polymarket_futures.md`](../../specs/98_pecota_bio_v4_polymarket_futures.md)

## Objective
Integrate `EXP-097` (`PitchNet-Bat`, `ADR-097`) component-routed batter projections into **`PECOTA-Bio v4`** and conduct the first live **international multi-venue futures efficiency & value audit** comparing our `10,000`-season `2027` `C99` playoff bracket against live keyless **Polymarket `2027 World Series Champion` & `Advance to 2027 World Series` CLOB orderbooks** (`R/ingest/venue_adapters.R`), grounded in `/srv/kb` Bregman profit decomposition (`[Gu 2026, 6b0c660ba853b306]`), multi-outcome Kelly allocation (`[Beuoy 2026, 6aa6b28e0f2e8e13]`), and favorite-longshot bias theory (`[Hegarty 2024, 28d165a26112fee7]`).

## Hard Invariants & Guardrails
- **Zero Temporal Leakage:** Locked `2026` 30-team win-total CRPS backtest (`v4` vs `v3`) uses strictly `2025`-and-prior data.
- **Live Read-Only Snapshot + `ADR-021` Compliance:** Pull live Polymarket CLOB orderbooks strictly read-only, save raw timestamped snapshot under gitignored `data/paper_trading/`, and strip all raw contract IDs & quote columns via `mlbr::mlbr_strip_public_market_cols()` before exporting Gold Parquets (`data/processed/exp098_*.parquet`).
- **Independent Adversarial Audit:** Run an independent read-only subagent audit before publication; resolve every `BLOCKING` and `MAJOR` finding and re-run `--full`.
- **1:1 Study ↔ Lab Parity & 4-Asset Figures:** Publish Study 94, Lab 94 (`.R` + `.qmd`), 3 Dark Cyber 4-asset figures (`.png`, `.rds`, `.parquet`, `.html`), `ADR-098` in `DECISIONS.md`, `experiments/registry.json` (`94/94` parity), and sync Linear `P-CLO-6` (`CLO-341`).
