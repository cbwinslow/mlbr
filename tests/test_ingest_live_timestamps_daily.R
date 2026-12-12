library(testthat)
library(dplyr)
library(tibble)

# Load the code from this checkout (not the lake), whether run from the repo root or tests/.
source(file.path(if (dir.exists("R/ingest")) "." else "..", "R/ingest/ingest_live_timestamps_daily.R"))

mock_game <- function(pk, type = "R", season = "2027", date = "2027-04-01",
                      abstract = "Final", detailed = "Final") {
  list(gamePk = pk, gameType = type, season = season, officialDate = date,
       status = list(abstractGameState = abstract, detailedState = detailed))
}

mock_schedule <- function(games) function(url) list(dates = list(list(games = games)))

test_that("CLI defaults to yesterday with a 3-day window and validates input", {
  cfg <- parse_daily_ingest_args(character())
  expect_equal(cfg$days, 3L)
  expect_true(cfg$end_date < as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d")))
  cfg2 <- parse_daily_ingest_args(c("--end-date", "2027-04-02", "--days", "5", "--dry-run"))
  expect_equal(cfg2$end_date, as.Date("2027-04-02")); expect_equal(cfg2$days, 5L); expect_true(cfg2$dry_run)
  expect_error(parse_daily_ingest_args(c("--days", "0")), "positive integer")
  expect_error(parse_daily_ingest_args(c("--bogus")), "Unknown argument")
})

test_that("only finished regular/postseason games are ingested", {
  games <- list(
    mock_game(1L),                                                 # final regular season: keep
    mock_game(2L, type = "F", date = "2027-10-01"),                # wild card: keep
    mock_game(3L, type = "S"),                                     # spring training: drop
    mock_game(4L, abstract = "Live", detailed = "In Progress"),    # partial: drop
    mock_game(5L, detailed = "Postponed"),                         # reported as Final: drop
    mock_game(6L, detailed = "Suspended: Rain"),                   # drop until resumed
    mock_game(7L, detailed = "Cancelled"),
    mock_game(1L)                                                  # duplicate listing
  )
  sched <- fetch_schedule_window(as.Date("2027-04-01"), as.Date("2027-04-01"), http_get = mock_schedule(games))
  expect_equal(nrow(sched), 8L)
  expect_equal(sort(select_ingestable_games(sched)$game_pk), c(1L, 2L))
})

test_that("games are ingested per season and the request URL covers the window", {
  seen_url <- NULL
  calls <- list()
  http <- function(url) {
    seen_url <<- url
    mock_schedule(list(mock_game(10L, season = "2026", date = "2026-10-30", type = "W"),
                       mock_game(11L), mock_game(12L)))(url)
  }
  ingest <- function(lake, game_pks, season, fail_on_error) {
    calls[[as.character(season)]] <<- list(gpks = game_pks, strict = fail_on_error)
    list(n_requested = length(game_pks), n_skipped = 0L, n_fetched = length(game_pks), n_pitches_written = 0L)
  }
  cfg <- parse_daily_ingest_args(c("--end-date", "2027-04-02", "--days", "3"))
  res <- run_daily_ingest(cfg, lake = tempdir(), http_get = http, ingest_fn = ingest)
  expect_match(seen_url, "startDate=2027-03-31&endDate=2027-04-02")
  expect_match(seen_url, "gameType=R,F,D,L,W")
  expect_equal(res$n_games, 3L)
  expect_equal(calls[["2026"]]$gpks, 10L)
  expect_equal(sort(calls[["2027"]]$gpks), c(11L, 12L))
  expect_true(calls[["2027"]]$strict)

  calls <- list()
  dry <- run_daily_ingest(modifyList(cfg, list(dry_run = TRUE)), lake = tempdir(), http_get = http, ingest_fn = ingest)
  expect_equal(dry$n_games, 3L); expect_length(calls, 0L)
})

test_that("an empty schedule ingests nothing", {
  ingest <- function(...) stop("should not be called")
  cfg <- parse_daily_ingest_args(c("--end-date", "2027-01-15"))
  res <- run_daily_ingest(cfg, lake = tempdir(), http_get = function(url) list(dates = list()), ingest_fn = ingest)
  expect_equal(res$n_games, 0L)
})
