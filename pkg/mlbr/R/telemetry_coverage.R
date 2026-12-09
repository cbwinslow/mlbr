#' Check Live Pitch-Telemetry Coverage Against the Stored Schedule
#'
#' Lists finished games in `data/raw/mlbmeta/schedule-<season>.parquet` that have
#' no rows in `data/raw/mlbmeta/live_pitch_timestamps/season=<season>/`. The paper
#' trader and the live K-prop studies train on that telemetry, so a missing game
#' silently drops its checkpoints. Missing games can be fetched with
#' `Rscript R/ingest/ingest_live_timestamps_daily.R --end-date <date> --days <n>`.
#'
#' The stored schedule is written once, so a game that was postponed when it was
#' saved and played later is not reported here; the daily ingest checks the live
#' MLB schedule instead.
#'
#' @param lake Lake root (default [default_lake()]).
#' @param season Season to check.
#' @param game_types Game types in scope (default regular season and postseason,
#'   matching the telemetry backfill).
#' @return A list with `n_final` (finished games in scope), `n_ingested`,
#'   `missing` (tibble of `game_pk`, `game_type`, `game_date` with no telemetry)
#'   and `extra_game_pks` (telemetry games not listed as finished in the schedule).
#' @export
telemetry_coverage <- function(lake = default_lake(), season,
                               game_types = c("R", "F", "D", "L", "W")) {
  if (missing(season) || length(season) != 1L || is.na(suppressWarnings(as.integer(season)))) {
    stop("`season` must be a single year.", call. = FALSE)
  }
  season <- as.integer(season)
  sched_path <- file.path(lake, "data/raw/mlbmeta", sprintf("schedule-%d.parquet", season))
  ts_dir <- file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps", sprintf("season=%d", season))
  if (!file.exists(sched_path)) stop(sprintf("Schedule file not found: %s", sched_path), call. = FALSE)

  sched <- arrow::read_parquet(sched_path, col_select = c("game_pk", "game_type", "official_date", "status_detailed_state"))
  final <- sched[sched$game_type %in% game_types & sched$status_detailed_state %in% c("Final", "Game Over") &
                   !is.na(sched$game_pk), , drop = FALSE]
  final <- final[!duplicated(final$game_pk), , drop = FALSE]

  have <- if (dir.exists(ts_dir) && length(list.files(ts_dir, pattern = "\\.parquet$")) > 0L) {
    unique(as.integer(dplyr::collect(dplyr::distinct(arrow::open_dataset(ts_dir), .data$game_pk))$game_pk))
  } else {
    integer()
  }

  miss <- final[!as.integer(final$game_pk) %in% have, , drop = FALSE]
  list(
    n_final = nrow(final),
    n_ingested = sum(as.integer(final$game_pk) %in% have),
    missing = tibble::tibble(game_pk = as.integer(miss$game_pk), game_type = as.character(miss$game_type),
                             game_date = as.Date(miss$official_date)),
    extra_game_pks = setdiff(have, as.integer(final$game_pk))
  )
}
