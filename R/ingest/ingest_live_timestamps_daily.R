#!/usr/bin/env Rscript
# ingest_live_timestamps_daily.R - daily pitch-telemetry ingest for the live paper trader.
#
# Appends finished games from the last few days to
# data/raw/mlbmeta/live_pitch_timestamps/season=<season>/ via mlbr::mlb_live_timestamps_ingest().
# The trader (R/live_kprop_paper_trader.R) trains on this partition, so without this job
# a new season has no telemetry.
#
# Scope matches the 2026 backfill: regular season + postseason (R, F, D, L, W); no spring
# or exhibition games. Only Final games are requested, because the ingest skips any game_pk
# already present, so a game fetched mid-play would stay partial forever. Postponed,
# cancelled and suspended games (reported as abstractGameState "Final") are skipped; a
# suspended game is picked up once it is resumed and finished.
#
# Usage: Rscript R/ingest/ingest_live_timestamps_daily.R [--end-date YYYY-MM-DD] [--days N] [--dry-run]
#   --end-date  last game date to ingest (default: yesterday, America/New_York)
#   --days      look-back window ending at --end-date (default 3; already-ingested games are skipped)
# Exits non-zero if any game fails to download.

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
})

INGEST_GAME_TYPES <- c("R", "F", "D", "L", "W")

parse_daily_ingest_args <- function(args) {
  cfg <- list(
    end_date = as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d")) - 1L,
    days = 3L,
    dry_run = FALSE
  )
  i <- 1L
  while (i <= length(args)) {
    a <- args[i]
    val <- if (i < length(args)) args[i + 1L] else NA_character_
    if (a == "--end-date")    { cfg$end_date <- as.Date(val); i <- i + 2L }
    else if (a == "--days")   { cfg$days <- as.integer(val); i <- i + 2L }
    else if (a == "--dry-run") { cfg$dry_run <- TRUE; i <- i + 1L }
    else stop(sprintf("Unknown argument: %s", a), call. = FALSE)
  }
  if (is.na(cfg$end_date)) stop("--end-date must be YYYY-MM-DD.", call. = FALSE)
  if (is.na(cfg$days) || cfg$days < 1L) stop("--days must be a positive integer.", call. = FALSE)
  cfg
}

default_schedule_get <- function(url) {
  resp <- httr2::request(url) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3L) |>
    httr2::req_perform()
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

fetch_schedule_window <- function(start_date, end_date, http_get = default_schedule_get) {
  url <- sprintf(
    "https://statsapi.mlb.com/api/v1/schedule?sportId=1&startDate=%s&endDate=%s&gameType=%s",
    format(start_date), format(end_date), paste(INGEST_GAME_TYPES, collapse = ",")
  )
  js <- http_get(url)
  games <- unlist(lapply(js$dates %||% list(), function(d) d$games), recursive = FALSE)
  if (length(games) == 0L) {
    return(tibble(game_pk = integer(), game_type = character(), season = integer(),
                  official_date = as.Date(character()), abstract_state = character(),
                  detailed_state = character()))
  }
  bind_rows(lapply(games, function(g) tibble(
    game_pk = as.integer(g$gamePk),
    game_type = as.character(g$gameType %||% NA_character_),
    season = as.integer(g$season %||% NA_character_),
    official_date = as.Date(g$officialDate %||% NA_character_),
    abstract_state = as.character(g$status$abstractGameState %||% ""),
    detailed_state = as.character(g$status$detailedState %||% "")
  )))
}

# Same finality rule as R/settle_live_paper_ledger.R.
select_ingestable_games <- function(sched) {
  sched |>
    filter(game_type %in% INGEST_GAME_TYPES,
           abstract_state == "Final",
           !grepl("^(Postponed|Cancelled|Suspended)", detailed_state),
           !is.na(season)) |>
    distinct(game_pk, .keep_all = TRUE)
}

run_daily_ingest <- function(cfg, lake = mlbr::default_lake(),
                             http_get = default_schedule_get,
                             ingest_fn = mlbr::mlb_live_timestamps_ingest) {
  start_date <- cfg$end_date - (cfg$days - 1L)
  sched <- fetch_schedule_window(start_date, cfg$end_date, http_get = http_get)
  todo <- select_ingestable_games(sched)
  message(sprintf("[live_ts_daily] %s..%s: %d scheduled, %d final and in scope",
                  start_date, cfg$end_date, nrow(sched), nrow(todo)))
  if (nrow(todo) == 0L || isTRUE(cfg$dry_run)) {
    return(invisible(list(n_games = nrow(todo), results = list())))
  }
  by_season <- split(todo$game_pk, todo$season)
  results <- lapply(names(by_season), function(s) {
    ingest_fn(lake, game_pks = by_season[[s]], season = as.integer(s), fail_on_error = TRUE)
  })
  names(results) <- names(by_season)
  invisible(list(n_games = nrow(todo), results = results))
}

if (sys.nframe() == 0L) {
  cfg <- parse_daily_ingest_args(commandArgs(trailingOnly = TRUE))
  res <- run_daily_ingest(cfg)
  for (s in names(res$results)) {
    r <- res$results[[s]]
    message(sprintf("[live_ts_daily] season=%s requested=%d skipped=%d fetched=%d pitches=%d",
                    s, r$n_requested, r$n_skipped, r$n_fetched, r$n_pitches_written))
  }
}
