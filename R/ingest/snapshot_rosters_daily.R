#!/usr/bin/env Rscript
# snapshot_rosters_daily.R - dated, append-only snapshots of MLB 40-man rosters
# and winter/in-season transactions from the keyless MLB Stats API.
#
# Bronze rules (R/ingest/AGENTS.md):
#   - Append-only: existing snapshots for a date are never overwritten.
#   - Zero-drop: every column returned by the MLB Stats API is preserved.
#   - ZSTD Parquet written atomically via `.tmp` + `file.rename()`.
#   - Stored under:
#       data/raw/mlbmeta/roster_snapshots/season=<season>/snapshot_date=<YYYY-MM-DD>.parquet
#       data/raw/mlbmeta/transactions_snapshots/season=<season>/snapshot_date=<YYYY-MM-DD>.parquet
#
# Usage:
#   Rscript R/ingest/snapshot_rosters_daily.R [--date YYYY-MM-DD] [--season 2027]
#                                             [--tx-start YYYY-MM-DD] [--dry-run]

suppressPackageStartupMessages({
  library(dplyr)
  library(jsonlite)
})

parse_roster_snapshot_args <- function(args) {
  cfg <- list(
    date = as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d")),
    season = NULL,
    tx_start = NULL,
    throttle_sec = 0.15,
    dry_run = FALSE
  )
  i <- 1L
  while (i <= length(args)) {
    a <- args[i]
    val <- if (i < length(args)) args[i + 1L] else NA_character_
    if (a == "--date")           { cfg$date <- as.Date(val, format = "%Y-%m-%d"); i <- i + 2L }
    else if (a == "--season")    { cfg$season <- as.integer(val); i <- i + 2L }
    else if (a == "--tx-start")  { cfg$tx_start <- as.Date(val, format = "%Y-%m-%d"); i <- i + 2L }
    else if (a == "--throttle")  { cfg$throttle_sec <- as.numeric(val); i <- i + 2L }
    else if (a == "--dry-run")   { cfg$dry_run <- TRUE; i <- i + 1L }
    else stop(sprintf("Unknown argument: %s", a), call. = FALSE)
  }
  if (is.na(cfg$date)) stop("--date must be YYYY-MM-DD.", call. = FALSE)
  if (is.null(cfg$season)) {
    m <- as.integer(format(cfg$date, "%m"))
    y <- as.integer(format(cfg$date, "%Y"))
    cfg$season <- if (m >= 11L) y + 1L else y
  }
  if (is.na(cfg$season) || cfg$season < 2000L) stop("--season must be a valid year.", call. = FALSE)
  if (is.null(cfg$tx_start)) cfg$tx_start <- as.Date(sprintf("%d-11-01", cfg$season - 1L))
  if (is.na(cfg$tx_start) || cfg$tx_start > cfg$date) {
    stop("--tx-start must be a valid YYYY-MM-DD on or before --date.", call. = FALSE)
  }
  if (is.na(cfg$throttle_sec) || cfg$throttle_sec < 0) stop("--throttle must be >= 0.", call. = FALSE)
  cfg
}

roster_snapshot_path <- function(lake, season, date) {
  file.path(lake, "data/raw/mlbmeta/roster_snapshots", paste0("season=", season),
            sprintf("snapshot_date=%s.parquet", format(as.Date(date))))
}

transactions_snapshot_path <- function(lake, season, date) {
  file.path(lake, "data/raw/mlbmeta/transactions_snapshots", paste0("season=", season),
            sprintf("snapshot_date=%s.parquet", format(as.Date(date))))
}

.latest_dated_parquet <- function(dir, as_of = NULL) {
  files <- list.files(dir, pattern = "^snapshot_date=\\d{4}-\\d{2}-\\d{2}\\.parquet$", full.names = TRUE)
  if (length(files) == 0L) return(NULL)
  dates <- as.Date(sub("^snapshot_date=(.*)\\.parquet$", "\\1", basename(files)))
  keep <- if (is.null(as_of)) rep(TRUE, length(files)) else dates <= as.Date(as_of)
  if (!any(keep)) return(NULL)
  files[keep][which.max(dates[keep])]
}

latest_roster_snapshot <- function(lake, season, as_of = NULL) {
  .latest_dated_parquet(
    file.path(lake, "data/raw/mlbmeta/roster_snapshots", paste0("season=", season)),
    as_of = as_of
  )
}

latest_transactions_snapshot <- function(lake, season, as_of = NULL) {
  .latest_dated_parquet(
    file.path(lake, "data/raw/mlbmeta/transactions_snapshots", paste0("season=", season)),
    as_of = as_of
  )
}

.fetch_json_retry <- function(url, attempts = 3L, backoff_sec = 2) {
  last_err <- NULL
  for (k in seq_len(attempts)) {
    res <- tryCatch(
      jsonlite::fromJSON(url, flatten = TRUE),
      error = function(e) { last_err <<- e; NULL }
    )
    if (!is.null(res)) return(res)
    if (k < attempts) Sys.sleep(backoff_sec * k)
  }
  stop(sprintf("MLB Stats API fetch failed for %s: %s", url, conditionMessage(last_err)), call. = FALSE)
}

default_fetch_mlb_teams <- function(season) {
  url <- sprintf("https://statsapi.mlb.com/api/v1/teams?sportId=1&season=%d", as.integer(season))
  res <- .fetch_json_retry(url)
  if (is.null(res$teams) || !is.data.frame(res$teams) || nrow(res$teams) == 0L) {
    stop(sprintf("MLB Stats API returned empty teams table for season %d.", season), call. = FALSE)
  }
  as.data.frame(res$teams)
}

default_fetch_team_40man <- function(team_id, season) {
  url <- sprintf(
    "https://statsapi.mlb.com/api/v1/teams/%d/roster?rosterType=40Man&season=%d",
    as.integer(team_id), as.integer(season)
  )
  res <- .fetch_json_retry(url)
  if (is.null(res$roster) || !is.data.frame(res$roster) || nrow(res$roster) == 0L) {
    stop(sprintf("MLB Stats API returned empty 40-man roster for team_id=%d season=%d.", team_id, season), call. = FALSE)
  }
  as.data.frame(res$roster)
}

default_fetch_mlb_transactions <- function(start_date, end_date) {
  url <- sprintf(
    "https://statsapi.mlb.com/api/v1/transactions?sportId=1&startDate=%s&endDate=%s",
    format(as.Date(start_date)), format(as.Date(end_date))
  )
  res <- .fetch_json_retry(url)
  if (!is.list(res) || !("transactions" %in% names(res))) {
    stop(sprintf("MLB Stats API transactions payload missing 'transactions' key for %s..%s.",
                 format(as.Date(start_date)), format(as.Date(end_date))), call. = FALSE)
  }
  if (length(res$transactions) == 0L) {
    return(data.frame())
  }
  if (!is.data.frame(res$transactions)) {
    stop("MLB Stats API 'transactions' field is neither empty nor tabular.", call. = FALSE)
  }
  as.data.frame(res$transactions)
}

.sanitize_list_cols <- function(df) {
  for (nm in names(df)) {
    if (is.list(df[[nm]])) {
      df[[nm]] <- vapply(df[[nm]], function(x) {
        if (is.null(x) || length(x) == 0L) NA_character_
        else as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
      }, character(1))
    }
  }
  df
}

.write_parquet_atomic <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- sprintf("%s.tmp.%d", path, Sys.getpid())
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  arrow::write_parquet(df, tmp, compression = "zstd")
  if (!file.rename(tmp, path)) stop(sprintf("Could not move %s into place.", tmp), call. = FALSE)
  invisible(path)
}

# Reassign a player-projection table (with `player_id` MLBAM ID and `team`) onto a live
# 40-man roster snapshot. Players not on any 40-man roster retain their previous `team`
# in `team_prev` and are tagged `roster_status = "FREE_AGENT_OR_NON40"`.
apply_roster_snapshot_to_projections <- function(proj_df, roster_df) {
  req_p <- c("player_id", "team")
  if (!all(req_p %in% names(proj_df))) {
    stop(sprintf("proj_df missing required columns: %s", paste(setdiff(req_p, names(proj_df)), collapse = ", ")), call. = FALSE)
  }
  req_r <- c("person.id", "team_abbreviation")
  if (!all(req_r %in% names(roster_df))) {
    stop(sprintf("roster_df missing required columns: %s", paste(setdiff(req_r, names(roster_df)), collapse = ", ")), call. = FALSE)
  }
  rmap <- roster_df %>%
    transmute(
      player_id = as.integer(.data[["person.id"]]),
      team_live = as.character(.data[["team_abbreviation"]]),
      position_live = if ("position.abbreviation" %in% names(roster_df)) as.character(.data[["position.abbreviation"]]) else NA_character_,
      status_code_live = if ("status.code" %in% names(roster_df)) as.character(.data[["status.code"]]) else NA_character_
    ) %>%
    filter(!is.na(player_id), !is.na(team_live), nzchar(team_live))
  if (anyDuplicated(rmap$player_id) > 0L) {
    warning(sprintf("Roster snapshot contains %d duplicate person.id entries; keeping first occurrence.",
                    sum(duplicated(rmap$player_id))), call. = FALSE)
    rmap <- distinct(rmap, player_id, .keep_all = TRUE)
  }

  out <- proj_df %>%
    mutate(
      player_id = as.integer(player_id),
      team_prev = as.character(team)
    ) %>%
    left_join(rmap, by = "player_id") %>%
    mutate(
      roster_status = case_when(
        is.na(team_live) ~ "FREE_AGENT_OR_NON40",
        team_live == team_prev ~ "RETAINED",
        TRUE ~ "MOVED"
      ),
      team = ifelse(!is.na(team_live), team_live, team_prev)
    )
  out
}

run_roster_snapshot <- function(cfg,
                                lake = mlbr::default_lake(),
                                fetch_teams_fn = default_fetch_mlb_teams,
                                fetch_roster_fn = default_fetch_team_40man,
                                fetch_tx_fn = default_fetch_mlb_transactions) {
  r_path <- roster_snapshot_path(lake, cfg$season, cfg$date)
  tx_path <- transactions_snapshot_path(lake, cfg$season, cfg$date)

  # 1. 40-Man Rosters
  r_res <- if (file.exists(r_path)) {
    message(sprintf("[roster_snapshot] season=%d %s exists, skipped", cfg$season, format(cfg$date)))
    list(path = r_path, status = "exists", n_rows = NA_integer_, n_teams = NA_integer_)
  } else {
    teams <- fetch_teams_fn(cfg$season)
    if (!all(c("id", "abbreviation", "name") %in% names(teams))) {
      stop("MLB teams payload missing required id/abbreviation/name columns.", call. = FALSE)
    }
    if (nrow(teams) != 30L) {
      stop(sprintf("Expected 30 MLB teams, got %d.", nrow(teams)), call. = FALSE)
    }
    rosters_list <- vector("list", nrow(teams))
    for (i in seq_len(nrow(teams))) {
      if (i > 1L && cfg$throttle_sec > 0) Sys.sleep(cfg$throttle_sec)
      tid <- as.integer(teams$id[i])
      df_i <- fetch_roster_fn(tid, cfg$season)
      df_i$season <- as.integer(cfg$season)
      df_i$snapshot_date <- format(as.Date(cfg$date))
      df_i$team_id <- tid
      df_i$team_abbreviation <- as.character(teams$abbreviation[i])
      df_i$team_name <- as.character(teams$name[i])
      df_i$league_id <- if ("league.id" %in% names(teams)) as.integer(teams$league.id[i]) else NA_integer_
      df_i$league_name <- if ("league.name" %in% names(teams)) as.character(teams$league.name[i]) else NA_character_
      df_i$division_id <- if ("division.id" %in% names(teams)) as.integer(teams$division.id[i]) else NA_integer_
      df_i$division_name <- if ("division.name" %in% names(teams)) as.character(teams$division.name[i]) else NA_character_
      rosters_list[[i]] <- .sanitize_list_cols(df_i)
    }
    rosters <- dplyr::bind_rows(rosters_list)
    if (!all(c("person.id", "team_abbreviation") %in% names(rosters))) {
      stop("Combined roster payload missing person.id/team_abbreviation.", call. = FALSE)
    }
    if (isTRUE(cfg$dry_run)) {
      message(sprintf("[roster_snapshot] season=%d: %d players across %d teams (dry run)",
                      cfg$season, nrow(rosters), length(unique(rosters$team_abbreviation))))
      list(path = r_path, status = "dry_run", n_rows = nrow(rosters),
           n_teams = length(unique(rosters$team_abbreviation)), data = rosters)
    } else {
      .write_parquet_atomic(rosters, r_path)
      message(sprintf("[roster_snapshot] season=%d: wrote %d players across %d teams to %s",
                      cfg$season, nrow(rosters), length(unique(rosters$team_abbreviation)), r_path))
      list(path = r_path, status = "written", n_rows = nrow(rosters),
           n_teams = length(unique(rosters$team_abbreviation)))
    }
  }

  # 2. Transactions
  tx_res <- if (file.exists(tx_path)) {
    message(sprintf("[tx_snapshot] season=%d %s exists, skipped", cfg$season, format(cfg$date)))
    list(path = tx_path, status = "exists", n_rows = NA_integer_)
  } else {
    tx <- fetch_tx_fn(cfg$tx_start, cfg$date)
    if (nrow(tx) == 0L) {
      message(sprintf("[tx_snapshot] season=%d: 0 transactions between %s and %s, nothing written",
                      cfg$season, format(cfg$tx_start), format(cfg$date)))
      list(path = tx_path, status = "empty", n_rows = 0L)
    } else {
      tx <- .sanitize_list_cols(tx)
      tx$season <- as.integer(cfg$season)
      tx$snapshot_date <- format(as.Date(cfg$date))
      if (isTRUE(cfg$dry_run)) {
        message(sprintf("[tx_snapshot] season=%d: %d transactions (dry run)", cfg$season, nrow(tx)))
        list(path = tx_path, status = "dry_run", n_rows = nrow(tx), data = tx)
      } else {
        .write_parquet_atomic(tx, tx_path)
        message(sprintf("[tx_snapshot] season=%d: wrote %d transactions to %s", cfg$season, nrow(tx), tx_path))
        list(path = tx_path, status = "written", n_rows = nrow(tx))
      }
    }
  }

  invisible(list(roster = r_res, transactions = tx_res))
}

if (sys.nframe() == 0L) {
  run_roster_snapshot(parse_roster_snapshot_args(commandArgs(trailingOnly = TRUE)))
}
