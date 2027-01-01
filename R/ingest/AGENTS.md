# R/ingest — Data Acquisition Scripts (AGENTS.md)

## Purpose
`R/ingest` contains independent, standalone data acquisition scripts for downloading, converting, and writing raw MLB data sources into partitioned Apache Parquet format under `data/raw/<source>/`.

## Ownership
- Owned by `cbwinslow`.
- Maintained as idempotent, rate-limit safe ingestion processes for the `mlbr` data lake.

## Local Contracts
1. **Never run two ingest scripts concurrently against the same source** — MLB Savant, Retrosheet, and FanGraphs rate-limit; serialize multi-source ingestion.
2. **Idempotent by contract.** Existing files are never re-downloaded. To refresh one file, delete that exact file and re-run the script (never bulk-delete raw data).
3. **APIs are named-args.** `baseballr` 2.0 dev changed signatures: `fg_*` takes `startseason`/`endseason`; retrosheet takes `path_to_directory` + `c(from,to)` + `sequence_years=TRUE`; Savant caps at 25,000 rows/request (adaptive tier ladder `month -> week -> day` mandatory).
4. **Zero-drop column policy.** All original columns must be preserved in parquet files (0 `select()` calls during ingestion).
5. **Polite rate limiting:** Mandatory `Sys.sleep` between requests, exponential backoff retries, and high timeout options (`options(timeout=900)`).
6. Multi-hour ingest runs log to `/tmp/baseball-ingest.log` and must be checked via `ps aux | grep ingest` before starting.

## Work Guidance
- Source scripts:
  - `ingest_statcast.R`: MLB Statcast pitch-by-pitch data via Savant adaptive tier ladder.
  - `ingest_retrosheet_github.R`: Full play-by-play, games, substitutions, and rosters from `chadwickbureau/retrosheet` parsed via local Chadwick C tools.
  - `ingest_fangraphs.R`: Batting, pitching, fielding, team season tables, park factors, and guts constants.
  - `ingest_chadwick.R`: Chadwick Bureau player register (universal crosswalk).
  - `ingest_lahman.R`: Lahman historical baseball database (1871+).
  - `ingest_ncaa.R`: College baseball play-by-play and schedules.
  - `ingest_mlb_meta.R`: MLB draft, schedules, park dimensions, and advanced metric tables.
  - `ingest_espn.R`: ESPN schedules and boxscores.
  - `archive_market_snapshots.py`: Async read-only Python archiver for MLB Stats API probable pitchers/lineups (`data/raw/mlb_lineups/`) and Polymarket Gamma / Kalshi public v2 market snapshots (`data/raw/markets/`) in ZSTD Parquet (`pytest` suite in `tests/test_archive_market_snapshots.py`).
  - `fetch_first_pitch.py`: Actual first-pitch times per season from the public MLB Stats API into `data/raw/mlbmeta/first_pitch-<season>.parquet` (written once; used by the market benchmark gate). Tests: `tests/test_fetch_first_pitch.py`.
  - `ingest_live_timestamps_daily.R`: Daily append of finished regular/postseason games (last 3 days) to `data/raw/mlbmeta/live_pitch_timestamps/season=<season>/` via `mlbr::mlb_live_timestamps_ingest()`. Final games only (the ingest skips any game_pk already present, so a partial game would stay partial). Timer: `ops/mlbr-live-timestamps-ingest.timer` (09:30 UTC). Tests: `tests/test_ingest_live_timestamps_daily.R`.
  - `snapshot_schedule_daily.R`: Daily dated copy of the season schedule (`baseballr::mlb_schedule`, all columns) to `data/raw/mlbmeta/schedule_snapshots/season=<season>/snapshot_date=<YYYY-MM-DD>.parquet`. Never overwrites an existing snapshot; an unpublished season writes nothing. `latest_schedule_snapshot(lake, season, as_of = NULL)` returns the newest file; the live daemon (`load_trader_schedule(..., use_snapshots = TRUE)`) uses it, replay keeps `schedule-<season>.parquet`. Not matched by the `v_mlbmeta_schedule` glob. Runs as the second step of the same timer. Tests: `tests/test_snapshot_schedule_daily.R`.
  - `snapshot_rosters_daily.R`: Daily dated, append-only keyless MLB Stats API snapshots of all 30 MLB 40-man rosters (`data/raw/mlbmeta/roster_snapshots/season=<season>/snapshot_date=<YYYY-MM-DD>.parquet`) and winter/in-season transactions (`data/raw/mlbmeta/transactions_snapshots/season=<season>/snapshot_date=<YYYY-MM-DD>.parquet`), plus `latest_roster_snapshot()`, `latest_transactions_snapshot()`, and `apply_roster_snapshot_to_projections()` for automated offseason projection refreshes. Tests: `tests/test_snapshot_rosters_daily.R`.
  - `venue_adapters.R`: Decoupled multi-venue market adapters (keyless Polymarket Gamma + CLOB L1 books, The Odds API v4 Pinnacle via `${ODDS_API_KEY}`, and `compare_cross_venue_quotes()`). Tests: `tests/test_venue_adapters.R`.
  - `export_market_history.py`: Read-only copy of Kalshi and Polymarket history from the `mlb-baseball` Postgres database into `data/raw/markets_history/` (ADR-021). Run `--smoke` (temp dir) then `--full`. The two trade tables come last and fail the run until the collector has created them. Existing table directories are skipped; delete one to refresh it. Tests: `tests/test_export_market_history.py`. Data is local research only: never publish or commit it.

## Verification
- Inspect output counts: `Rscript -e 'mlbr::lake_status()'`
- Check integrity invariants: `Rscript R/proof_lake.R`
- Audit background process: `tail -n 25 /tmp/baseball-ingest.log`

## Child DOX Index
None.
