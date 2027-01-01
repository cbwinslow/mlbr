# Goal-Seek Prompt: `EXP-101` — `2027` Live Multi-Venue Paper-Trading Ops Rehearsal & Daily Health Digest (`CLO-370`)

## Objective
Run a full pre-Spring-Training operational rehearsal of the `2027` live trading, tick-logging, and cross-venue monitoring stack:
1. Build a unified daily health & PnL digest script (`R/daily_ops_digest.R` + unit tests `tests/test_daily_ops_digest.R`) that reads paper-trader logs, `ADR-085` Shafer martingale `E`-values (`shafer_kill_e >= 20` halt check), live L1 tick logger Parquet freshness/drop rates, and live multi-venue spreads (Kalshi vs. Polymarket CLOB vs. Odds API/Pinnacle via `R/ingest/venue_adapters.R`).
2. Execute an end-to-end dry-run of:
   - `ops/mlbr-live-kprop-paper.service` (`--pitchnet-bat-seed --max-contracts 25`)
   - `ops/mlbr-live-l1-ticks.service` (`--dry-run` across all 5 Kalshi series)
   - `R/ingest/snapshot_rosters_daily.R` + `R/ingest/snapshot_schedule_daily.R`
   - `R/report_paper_trading.R` + `R/daily_ops_digest.R`
3. Verify zero regressions via `make verify` and `make check`, update `ops/README.md` / `PROJECT_STATE.md`, close Linear `CLO-370`, and push `main`.
