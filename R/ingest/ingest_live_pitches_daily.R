#!/usr/bin/env Rscript
# ingest_live_pitches_daily.R - keep the live paper trader's inputs current.
# Refreshes this season's schedule file, then ingests pitch telemetry for completed
# regular-season and postseason games not yet in the lake.
# Usage (from the repo root): Rscript R/ingest/ingest_live_pitches_daily.R [<run_date>]
suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
})

select_completed_games <- function(sched, before_date) {
  done <- sched |>
    filter(game_type %in% c("R", "F", "D", "L", "W"),
           as.Date(official_date) < as.Date(before_date),
           grepl("^(Final|Completed Early)", status_detailed_state))
  sort(unique(as.integer(done$game_pk)))
}

# Replaces exactly one schedule file (R/ingest/AGENTS.md refresh rule), atomically.
refresh_schedule <- function(path, season,
                             fetch = function(season) baseballr::mlb_schedule(season = season, level_ids = "1")) {
  x <- fetch(season)
  if (!is.data.frame(x) || nrow(x) == 0L) {
    stop(sprintf("Schedule download for %d is empty; keeping the existing file.", season), call. = FALSE)
  }
  tmp <- paste0(path, ".tmp")
  arrow::write_parquet(as.data.frame(x), tmp)
  file.rename(tmp, path)
  invisible(x)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  run_date <- if (length(args) >= 1L) as.Date(args[1]) else Sys.Date()
  season <- as.integer(format(run_date, "%Y"))
  lake <- mlbr::default_lake()
  sched <- refresh_schedule(
    file.path(lake, "data/raw/mlbmeta", sprintf("schedule-%d.parquet", season)), season
  )
  gpks <- select_completed_games(sched, run_date)
  if (length(gpks) == 0L) {
    cat(sprintf("No completed %d games before %s.\n", season, run_date))
  } else {
    res <- mlbr::mlb_live_timestamps_ingest(lake, gpks, season = season)
    cat(sprintf("Season %d: %d completed games | %d fetched | %d already present | %d pitches written\n",
                season, res$n_requested, res$n_fetched, res$n_skipped, res$n_pitches_written))
  }
}
