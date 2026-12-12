#!/usr/bin/env Rscript
# snapshot_schedule_daily.R - dated, append-only snapshots of the MLB season schedule.
#
# `data/raw/mlbmeta/schedule-<season>.parquet` is written once by ingest_mlb_meta.R and never
# refreshed, so it goes stale: postponed games that were later played still read
# "Postponed", and rescheduled games keep their game_pk but move to a new date. The live
# trader's bullpen workload joins on the schedule, so this job stores one full copy per day:
#
#   data/raw/mlbmeta/schedule_snapshots/season=<season>/snapshot_date=<YYYY-MM-DD>.parquet
#
# Bronze rules: a snapshot that already exists is never overwritten, and every column
# baseballr::mlb_schedule() returns is kept. The directory does not match the
# `schedule-*.parquet` glob behind v_mlbmeta_schedule, so that view is unchanged.
# Read the newest snapshot with latest_schedule_snapshot().
#
# Usage: Rscript R/ingest/snapshot_schedule_daily.R [--date YYYY-MM-DD] [--seasons 2026,2027] [--dry-run]
#   --date     snapshot date label (default: today, America/New_York)
#   --seasons  seasons to fetch (default: the year of --date)

suppressPackageStartupMessages({
  library(dplyr)
})

parse_schedule_snapshot_args <- function(args) {
  cfg <- list(
    date = as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d")),
    seasons = NULL,
    dry_run = FALSE
  )
  i <- 1L
  while (i <= length(args)) {
    a <- args[i]
    val <- if (i < length(args)) args[i + 1L] else NA_character_
    if (a == "--date")         { cfg$date <- as.Date(val, format = "%Y-%m-%d"); i <- i + 2L }
    else if (a == "--seasons") { cfg$seasons <- as.integer(strsplit(val, ",", fixed = TRUE)[[1]]); i <- i + 2L }
    else if (a == "--dry-run") { cfg$dry_run <- TRUE; i <- i + 1L }
    else stop(sprintf("Unknown argument: %s", a), call. = FALSE)
  }
  if (is.na(cfg$date)) stop("--date must be YYYY-MM-DD.", call. = FALSE)
  if (is.null(cfg$seasons)) cfg$seasons <- as.integer(format(cfg$date, "%Y"))
  if (anyNA(cfg$seasons) || length(cfg$seasons) == 0L) {
    stop("--seasons must be comma-separated years.", call. = FALSE)
  }
  cfg
}

schedule_snapshot_path <- function(lake, season, date) {
  file.path(lake, "data/raw/mlbmeta/schedule_snapshots", paste0("season=", season),
            sprintf("snapshot_date=%s.parquet", format(as.Date(date))))
}

# Newest snapshot file for a season, or NULL if none exists. With `as_of`, only snapshots
# dated on or before it count (for reproducible replays).
latest_schedule_snapshot <- function(lake, season, as_of = NULL) {
  dir <- file.path(lake, "data/raw/mlbmeta/schedule_snapshots", paste0("season=", season))
  files <- list.files(dir, pattern = "^snapshot_date=\\d{4}-\\d{2}-\\d{2}\\.parquet$", full.names = TRUE)
  if (length(files) == 0L) return(NULL)
  dates <- as.Date(sub("^snapshot_date=(.*)\\.parquet$", "\\1", basename(files)))
  keep <- if (is.null(as_of)) rep(TRUE, length(files)) else dates <= as.Date(as_of)
  if (!any(keep)) return(NULL)
  files[keep][which.max(dates[keep])]
}

default_schedule_fetch <- function(season) {
  baseballr::mlb_schedule(season = season, level_ids = "1")
}

run_schedule_snapshot <- function(cfg, lake = mlbr::default_lake(),
                                  fetch_fn = default_schedule_fetch) {
  out <- lapply(cfg$seasons, function(season) {
    path <- schedule_snapshot_path(lake, season, cfg$date)
    if (file.exists(path)) {
      message(sprintf("[schedule_snapshot] season=%d %s exists, skipped", season, format(cfg$date)))
      return(list(season = season, path = path, status = "exists", n_rows = NA_integer_))
    }
    sched <- as.data.frame(fetch_fn(season))
    if (nrow(sched) == 0L) {
      message(sprintf("[schedule_snapshot] season=%d: schedule not published yet, nothing written", season))
      return(list(season = season, path = path, status = "empty", n_rows = 0L))
    }
    if (!all(c("game_pk", "official_date") %in% names(sched))) {
      stop(sprintf("Season %d schedule is missing game_pk/official_date columns.", season), call. = FALSE)
    }
    if (anyDuplicated(sched[, c("game_pk", "official_date")]) > 0L) {
      message(sprintf("[schedule_snapshot] season=%d: duplicate (game_pk, official_date) rows kept as fetched", season))
    }
    if (isTRUE(cfg$dry_run)) {
      message(sprintf("[schedule_snapshot] season=%d: %d rows (dry run, not written)", season, nrow(sched)))
      return(list(season = season, path = path, status = "dry_run", n_rows = nrow(sched)))
    }
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(path, ".tmp")
    arrow::write_parquet(sched, tmp, compression = "zstd")
    if (!file.rename(tmp, path)) stop(sprintf("Could not move %s into place.", tmp), call. = FALSE)
    message(sprintf("[schedule_snapshot] season=%d: wrote %d rows to %s", season, nrow(sched), path))
    list(season = season, path = path, status = "written", n_rows = nrow(sched))
  })
  invisible(out)
}

if (sys.nframe() == 0L) {
  run_schedule_snapshot(parse_schedule_snapshot_args(commandArgs(trailingOnly = TRUE)))
}
