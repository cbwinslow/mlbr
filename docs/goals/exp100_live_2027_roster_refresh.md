# Goal-Seek Prompt: `EXP-100` — Live `2026–2027` Offseason 40-Man Roster & Transactions Refresh + `PECOTA-Bio v4` Rescore (`CLO-369`)

## Objective
Execute the full 6-Loop Goal-Seek Looper ([GOAL_SEEK_LOOPER.md](../GOAL_SEEK_LOOPER.md)) for **`EXP-100`**:
1. Ingest live `2027` MLB 40-man rosters and winter transactions (`2026-11-01` through run date) via the keyless MLB Stats API snapshotter ([snapshot_rosters_daily.R](../../R/ingest/snapshot_rosters_daily.R)).
2. Reassign `PECOTA-Bio v3 + PitchNet-Bat` (`EXP-089` / `EXP-097`) player projections onto live `2027` 40-man rosters, explicitly quantifying **movers** (`MOVED`), **unsigned free agents / non-40 players** (`FREE_AGENT_OR_NON40`), and **retained core** (`RETAINED`).
3. Re-run the `10,000`-season `C99 GameSimulator v4.0` + 12-team MLB playoff bracket (`ADR-069`, `ADR-098`) on the live `2027` rosters (including an explicit sensitivity test for unsigned free agents vs. replacement-level backfill) and compare team projected wins and World Series probabilities against the `EXP-098` baseline.
4. Re-audit live Polymarket `2027` World Series CLOB books (`R/ingest/venue_adapters.R`) against the roster-refreshed win totals to verify whether any team moved across the `ADR-098` carry-adjusted EV gate.
5. Publish Study 96 + Lab 96 (`96/96` 1:1 parity), append `ADR-100`, log `EXP-100` in `experiments/registry.json`, close Linear `CLO-369`, push `main`, and deploy `gh-pages`.

## Hard Guardrails
- `ADR-021`: Strip/prevent inversion of raw market quotes from all public Parquets (`mlbr_strip_public_market_cols()`).
- `ADR-098`: Strict active CLOB books only (`bid_depth_usd > 0`, `ask_depth_usd > 0`, no Gamma placeholder fallback), present-value discounting for carry cost, exact preseason team win SD `~8.5 W`.
- Zero-drop Bronze Parquet invariant for roster & transaction snapshots.
- Independent read-only adversarial audit before final acceptance.

## Verification Gates
- `Rscript -e 'testthat::test_file("tests/test_snapshot_rosters_daily.R")'` (`0` failures)
- `Rscript models/100_live_2027_roster_refresh.R --smoke` and `--full`
- `Rscript workbooks/lab96_live_2027_roster_refresh.R`
- `make verify` (including `96/96` Study ↔ Lab parity)
- `quarto render` Study 96, Lab 96, `experiment_registry.qmd` + `SKIP_RENDER=1 make deploy-site`
