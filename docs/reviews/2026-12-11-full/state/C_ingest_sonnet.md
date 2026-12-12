# C - Ingest / Bronze tier review (Sonnet 5.5), 2026-12-11

Scope: R/ingest/*.R, R/ingest.R, R/ingest_all.R, R/validate_lake.R, R/proof_lake.R, python/tools/*.py, R/ingest/{archive_market_snapshots,export_market_history,fetch_first_pitch}.py, pkg/mlbr/R/{lake_ingest,statcast_ingest,retrosheet_github_ingest,small_ingests,fangraphs_ingest,espn_bbref_milb,lake_status,telemetry_coverage,weather_and_battrack,abs_and_live_props}.R (plus pkg/mlbr/R/helpers.R, which they depend on).
Read-only review. No secret values read; the only credential reference is env var name MLBR_MARKETS_PG_DSN (export_market_history.py:134).
Verified empirically: arrow 26.0.1 default compression, retry() arg binding, statcast parquet schemas/codec.

## P0 - package ingest path is broken (data fetched, then discarded)

### P0-1 pkg `retry()` argument order mismatch breaks every package ingest
- pkg/mlbr/R/helpers.R:16 defines `retry(expr, max_attempts = 3, delay = 2, backoff = 2)`.
- Every package caller uses the script-style order `retry(n, wait, expr)`: statcast_ingest.R:67, fangraphs_ingest.R:53,74, espn_bbref_milb.R:24,26,59,95, small_ingests.R:33,53,85.
- Positionally this binds expr=3, max_attempts=10, delay=<the real HTTP call>. helpers.R:18 (`cur_delay <- delay`) forces the HTTP call once OUTSIDE tryCatch (so no retry, errors escape), then line 24 returns `3`.
- Reproduced: `retry(3,10,f())` printed "FETCHED" then returned `3`.
- Effects: statcast_ingest `d <- 3` then `nrow(d)` is NULL -> `is.null(d) || nrow(d)==0` is NA/length-0 -> error or silent skip. ncaa/mlbmeta `grab()` (small_ingests.R:54,86) silently write nothing (is.data.frame(3) FALSE). chadwick_ingest passes 3 to write_df. fangraphs/espn/bbref/milb the same. `lake_ingest()` (and `Manager` at manager.R:73-75) therefore does network work and persists nothing, or errors, while still printing "lake_ingest: done".
- Fix: either call `retry(expr, max_attempts = 3, delay = 10)` everywhere, or make helpers.R `retry(n, wait, expr)`. Add a unit test that `retry(2, 0, 7)` returns 7 and that a failing expr is retried. Best: delete the package duplicates (see P2-9) and have scripts call the package, or the reverse.

## P1

### P1-1 Bronze not ZSTD (violates ADR-001) and schema drifts across month files
- R/ingest/00_common.R:15 uses `arrow::write_parquet(df, tmp)` with no compression. arrow 26.0.1 `default_parquet_compression()` returns "snappy". Verified: data/raw/statcast/statcast-2008-03.parquet column chunk codec is SNAPPY. Every script-written Bronze file (statcast, retrosheet, fangraphs, bbref, espn, milb, mlbmeta, ncaa, lahman, chadwick) is therefore Snappy. Only helpers.R:54, snapshot_schedule_daily.R:93 and the Python writers use zstd.
- Same file, schema drift: harmonize_types (ingest_statcast.R:23-34) coerces all-NA logical columns to character per chunk, so the type depends on whether that column happened to be all-NA in that month. Verified across the 158 statcast files: 27 of 119 columns have mixed physical types (e.g. spin_dir {string,bool}, umpire {string,bool}, estimated_ba_using_speedangle {double,string,bool}, woba_denom {double,int32,string,bool}, launch_speed_angle {int32,string,bool}). `read_parquet('*.parquet')` without union_by_name/casts will fail or mis-type; ingest_milb.R:12-16,30 has no harmonization at all (bind_rows type clash risk).
- Fix: `arrow::write_parquet(df, tmp, compression = "zstd", compression_level = 9)` in 00_common.R; write an explicit schema. Preferred: cast a fixed per-column schema (known numerics -> double, free text -> string, all-NA -> keep a declared type) and record it in data/manifest; never infer from one month. Rewrite existing files only via a versioned migration that does not touch row content (Zero-Drop).

### P1-2 Partial in-progress month is frozen forever (skip-if-exists, no completeness check)
- ingest_statcast.R:98-100 and pkg statcast_ingest.R:100-102: `end` is the last day of the month (not capped at today), the file is written with whatever Savant has, and `file.exists(p)` skips it on every later run. A run mid-season permanently truncates that month. Same pattern: ingest_milb.R:34-36, ingest_fangraphs.R:41 (current-year leaderboards), ingest_espn.R:13, ingest_mlb_meta.R:12 (schedule-/standings-<current year> frozen; ops README already notes schedule staleness), ingest_chadwick.R:6 (register never refreshed, so new call-ups lack key_mlbam), fetch_first_pitch.py (below).
- Fix: write an ingest manifest per partition (requested start/end, `max(game_date)`, rows, fetched_at, `complete = end < today - 2`). Skip only `complete` partitions; for incomplete ones write a NEW versioned file (`statcast-2026-10.v2.parquet` or `fetched_date=` directory) rather than overwrite, and let the view pick the latest. Never-complete reruns must not delete the earlier file.

### P1-3 `R/ingest_all.R` drops every argument; documented single-source usage crashes
- ingest_all.R:12-15 `run <- function(script, ...)` never forwards `...`; `source()` takes no args and the sub-scripts read `commandArgs(trailingOnly=TRUE)` of the OUTER process.
- Default mode: the "1871 2025", "1901 2025", "2008 2025" ranges are ignored; scripts fall back to their own defaults (fangraphs from 2015, not 1901; ingest_all.R:22 comment is false).
- `Rscript R/ingest_all.R statcast 2008 2025` (documented, line 4): script sees args[1]="statcast" -> `from <- as.integer("statcast")` = NA -> `NA:2025` errors. Line 30 `args[-1]` is also discarded.
- No per-step tryCatch: any `stop()` (e.g. ingest_retrosheet.R:19 preflight) aborts the whole pipeline; conversely sub-ingests swallow errors and line 32 prints INGEST_ALL_DONE with exit 0 regardless of failures.
- Fix: make each script expose `main(from,to)` and call it, or `system2("Rscript", c(script, args))` per step; collect per-step status; exit non-zero if any partition failed.

### P1-4 Legacy `R/ingest.R` writes truncated Statcast and is non-atomic
- ingest.R:84 calls `scrape_statcast_savant` for a whole month with no 25k-cap ladder, then writes it as the canonical `statcast-YYYY-MM.parquet` (line 85). A capped month is silently truncated and `ingest_statcast.R:100` then skips it forever. Also write_df (ingest.R:26-30) writes directly to the final path (no tmp+rename; a kill leaves a torn parquet that `file.exists` treats as done), its list branch saves .rds while logging "rows", and `end` for the future-month case uses a seq() hack. R/model.R:80 still advertises it.
- Fix: delete ingest.R (or reduce it to dispatching to R/ingest/*.R). Run validate_lake.R's EXACT-25K-CAP flag over existing files to prove none came from this path.

### P1-5 Existing-file skip uses a torn/partial-file-blind check and `write_df` rename result is unchecked
- 00_common.R:16 `file.rename(tmp, path)` return value ignored (a failed rename logs "wrote" anyway); no `tmp` cleanup on error (stale `.tmp` accumulates), `.tmp` suffix is not `.parquet` so it is not picked up (good), but no fsync before rename.
- pkg helpers.R:61 `if (file.exists(path)) unlink(path, recursive=TRUE)` then rename: the "atomic" writer first DELETES the existing Bronze file, leaving a window with no file, and overwrites raw partitions (violates "never overwrite raw partitions"). Callers currently guard with file.exists, but the helper itself permits it (weather overwrite=TRUE does likewise, see P2-6).
- Fix: `stopifnot(file.rename(tmp, path))`; use `if (file.exists(path)) stop("raw partition exists")` unless an explicit `version=` suffix is passed; on error `unlink(tmp)`.

## P2

### P2-1 Retry helper retries legitimate empty results; empty months re-fetched forever
- 00_common.R:30 `if (!is.null(out)) return(out)`. baseballr returns NULL for an empty window, so off-day/empty ranges burn 3 attempts x10 s then raise "all 3 attempts failed". In ingest_statcast.R:86 the day-level `fetch()` is not wrapped, so one empty day inside a capped week fails the whole month.
- Months with no data (Mar 2020, Nov most years, `m in 3:11`) write no file and carry no marker, so they are re-requested and re-fail every run. Fix: distinguish "empty" from "error" (return a typed empty sentinel), write a `_empty` marker row in the manifest.

### P2-2 Retrosheet GitHub ingest: whole-year skip keyed on one output, silent git failure
- ingest_retrosheet_github.R:62 (and pkg retrosheet_github_ingest.R:74): if plays-<yr>.parquet exists the year is skipped, so a year whose games/player-games/subs/rosters pieces failed (they are in per-piece tryCatch at :86-91) is never repaired. Fix: per-output existence check.
- :32 `git pull --ff-only` with stdout/stderr NULL and result ignored; with `--depth 1` clones ff-only can fail silently and the lake silently stops tracking Retrosheet updates. Pin and record the commit SHA in a manifest for reproducibility.
- :66-68,93 leftover TEAM<yr>.ROS (from a crash) is matched by the roster glob and cat'ed into itself; :41-42 leftover `DBG` messages; :49-50 `na.strings = c("", "NA", "NA?")` turns the literal string "NA" into NA, which contradicts the "read raw / every column verbatim" comment (verify no legitimate "NA" ids). `unlink(out)` is skipped on fread error; `errf` never removed.
- cwevent commands are built with sprintf paths and run by `system()` unquoted (:73-80), safe only because paths are repo-controlled.

### P2-3 FanGraphs
- ingest_fangraphs.R:39-48: 1901-2025 x 6 tables; years before the leaderboard exists return empty and are re-requested with retry sleeps every run (no negative cache). The all-pages `fg_all` loop (:17-28) has no guard against an infinite loop if the API ignores `pagenum` and returns 2000 rows repeatedly; add a max-pages bound and a duplicate-page check.

### P2-4 Market snapshot archiver (R/ingest/archive_market_snapshots.py)
- :306-320 "append" is read-whole-file, concat, rewrite monthly file. Two overlapping runs (timer + manual) lose rows (last-writer-wins on os replace); a corrupt/short existing file makes `pq.read_table` raise and every later snapshot for that month fails. It also rewrites a Bronze partition on every call (O(n^2) I/O, violates the never-overwrite invariant). Fix: write one immutable file per snapshot (`.../snapshot_ts=<ts>/part.parquet` or `polymarket-<ts>.parquet`) and compact offline; if keeping append, take an `fcntl.flock` as export_market_history.py does.
- :344-346 `asyncio.gather` without `return_exceptions=True`: one failing Polymarket call raises, discarding the MLB lineup fetch and never running Kalshi. Use return_exceptions and write whatever succeeded.
- :337,342 Polymarket `limit=max_events` (200) with no offset paging: truncation is silent. :77-86 does not honor `Retry-After`; the last 429 attempt falls through to raise_for_status.
- :383 default `--date` is the UTC date but MLB `schedule?date=` is ET, so runs after ~20:00 ET snapshot the wrong day. :64 silently falls back to `Path.cwd()` if the default lake is missing.
- Compression is correctly ZSTD; tmp+replace is atomic (:317-319); error is raised after write for Kalshi gaps (good).

### P2-5 fetch_first_pitch.py: no resume, stale-schedule dependency, write-once of partial season
- :124 depends on `schedule-<season>.parquet`, which ops/README.md says is never refreshed; games Scheduled/Postponed at ingest time are never fetched. :105-107 then forbids rewriting, so a mid-season run freezes a partial season; the only refresh path is "delete the file". :88-102 is all-or-nothing in memory: one persistent failure among ~2,500 games discards all work (no per-game checkpoint). :77 retries only OSError/ValueError; no Retry-After; `User-Agent: research-client` is generic.
- Fix: write per-game or per-day immutable shards (`season=/date=`), skip game_pks already present, and take the game list from the dated schedule snapshot (snapshot_schedule_daily.R) instead.

### P2-6 weather_and_battrack.R: fetch_ballpark_weather
- :202 `arrow::write_parquet(out, out_path)` is non-atomic, Snappy default, and with `overwrite = TRUE` (:98,107) overwrites the cache. Output lives under data/raw/mlbmeta although it is derived (Gold-like) data.
- :140-141,172-177: venues with non-finite lat/lon are dropped silently, and games whose hour is absent from the API response (Open-Meteo archive lags ~5 days, so recent hours come back NULL/NA) get NA weather with no warning; the cache is then returned forever (:107) with those NAs. Fix: warn/stop on NA join rate above a threshold, store a `fetched_at`, and do not cache incomplete trailing days.
- No throttle between per-venue requests (:153); `req_retry(backoff = ~2)` is fine but there is no Retry-After handling and no 429 log.

### P2-7 validate_lake.R / lake_status.R do not enforce invariants
- R/validate_lake.R and pkg `validate_lake()` always exit 0; flags are print-only. No check of Bronze zero-drop (column count/type vs a pinned schema), codec (would have caught the Snappy/ZSTD and 27 mixed-type columns), partial last month, tmp/partial leftovers, or non-parquet files named `.parquet` (see P3-2). validate_lake.R:67 hard-codes a single anchor (2024 plays); :9-13 and :17 assume cwd = project root (use the lake root). `flag` thresholds (:35-37) hard-code 2021-2025.
- R/proof_lake.R is fine (non-zero exit on FAIL), but line 4 injects `/mnt/storage/R/library` into .libPaths by absolute path.
- Fix: make validate_lake return a data frame and `quit(status = 1)` on any ERROR-level finding; add schema/codec/manifest checks.

### P2-8 Operational duplication / drift: package re-implements every script
- pkg/mlbr/R/{statcast,fangraphs,espn_bbref_milb,small_ingests,retrosheet_github}_ingest.R copy R/ingest/*.R line for line (harmonize_types, robust_bind, tier ladder, validate_lake). They have already diverged (retry signature = P0-1; write_df atomic/ZSTD vs snappy; throttle = fixed sleep vs rate limiter; milb without harmonize). Pick one implementation. lake_ingest.R:22-27,31 hard-codes year ceilings (2026L, retrosheet 1871-2026) and does not expose a retrosheet range.

### P2-9 Per-run error handling swallows failures
- Most `tryCatch(..., error = function(e) message("FAILED ..."))` (ingest_statcast.R:118, ingest_fangraphs.R:45,62, ingest_espn.R:18, ingest_bbref.R:20, ingest_milb.R:40, ingest_mlb_meta.R:18, ingest_ncaa.R:17) print and continue, so the process exits 0 and cron/systemd report success with missing partitions. Statcast day-gap check (:107-113) only warns and still writes the file, and `days` (:106) is unused; the `holes` expression (`which(...)[-1] - 1`) is incorrect for detecting interior gaps (it skips the first gap). Fix: count failures, print a summary, and `quit(status = 1)`; compute gaps as `setdiff(seq(min,max,by="day"), got)` and cross-check against the MLB schedule (days with games).
- ingest_live_timestamps_daily.R is the good example: "Exits non-zero if any game fails" and fail_on_error=TRUE.

## P3

- P3-1 ingest_lahman.R:7 / small_ingests.R:14: Lahman is frozen at the installed package version; record package version and a content hash in a manifest.
- P3-2 00_common.R:15-16: non-data.frame objects are `saveRDS`'d to a path named `.parquet` (an RDS in a parquet-named file would break `*.parquet` globs). No current caller passes a list; make it `stop()`.
- P3-3 ingest_live_timestamps_daily.R:61 uses `%||%` without importing rlang (works only on R >= 4.4; fine on 4.6.2 here, but note). Atomicity of the rest relies on mlbr::mlb_live_timestamps_ingest (outside scope). snapshot_schedule_daily.R:72-94 is a good Bronze pattern; `file.rename` onto an existing path silently overwrites on POSIX if two runs race (use `link()` or O_EXCL).
- P3-4 python/tools/generate_data_dictionary.py:603-616 writes data/manifest/data_dictionary.json and .csv non-atomically (partial file on crash) and `profile()` samples stats (documented). `lake_root()` accepts MLBR_LAKE_ROOT or MLBR_DATA_PATH consistently with helpers.R. No secrets read.
- P3-5 export_market_history.py: well-built (flock, SIGTERM cleanup, manifest + row-count reconciliation, ZSTD, staging then atomic rename, redacted DSN). Two nits: (a) :217,13-14 tables are write-once and "refresh = delete the directory", which contradicts the Bronze never-delete rule and gives no incremental path for the growing snapshot/price/trade tables; add `--append-since` with dated partitions. (b) :232-247 comment claims count and scan share a snapshot, but `postgres_query` (:317) may use a separate connection from the COPY scan; against a live collector a transient `RowCountMismatch` is possible (fails loud, not silent). Unverified.
- P3-6 abs_and_live_props.R / batter_swing_intent_features: logic reads correct (strict d<t, `findInterval(date - 1)`); `umpire_id` is not a raw Statcast column so umpire CSOE silently returns only catcher unless caller adds it; zero-fill (`is.na -> 0`) conflates "no history" with "average" (consider NA + count). Not an ingest concern.
- P3-7 telemetry_coverage.R:32 only counts "Final"/"Game Over" (not "Completed Early"), whereas fetch_first_pitch.py:30 counts "Completed Early"; align the finality set.

## Medallion invariant checklist

| Invariant | Status |
|---|---|
| Bronze zero-drop (all columns kept) | Scripts keep all columns; BUT type coercion in harmonize_types / robust_bind (bat_speed/swing_length to numeric with suppressWarnings; mixed-type cols) alters values, and na.strings in Retrosheet maps "NA" text to NA. |
| Never overwrite raw partitions | Scripts skip-if-exists (good, but freeze partial data, P1-2). pkg write_df and weather overwrite (P1-5, P2-6). market archiver rewrites monthly files (P2-4). export_market_history/fetch_first_pitch/snapshot_schedule_daily honor it. |
| ZSTD Parquet | Violated by 00_common.R (Snappy) = nearly all Bronze. OK in Python writers, helpers.R, snapshot_schedule_daily.R. |
| Idempotent/resume | Mostly per-file skip; month-level only; no manifest of completeness. |
| Atomic writes | tmp+rename in 00_common (unchecked rename), Python writers, snapshot_schedule_daily; not in ingest.R, weather, data dictionary. |
| Rate limits | throttle() present for Savant (0.5-1.5 s), bbref 12 s (good). pkg `throttle` is a plain sleep (OK). Open-Meteo/ESPN/Polymarket lack Retry-After handling. |
| Secrets | None embedded; DSN via env var name only. |

## Suggested order of fixes
1. P0-1 (retry signature) plus a test.
2. P1-1 (zstd + fixed schema) and P1-2 (manifest + versioned incomplete partitions).
3. P1-3/P1-4 (ingest_all arg forwarding, remove ingest.R).
4. P2-4 (immutable snapshot files in archiver) and P2-7 (validator that fails the build).
