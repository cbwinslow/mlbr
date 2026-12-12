# Tests for R/ingest/snapshot_schedule_daily.R (no network: fetch_fn is mocked).
suppressPackageStartupMessages(library(testthat))
# Load the code from this checkout (not the lake), whether run from the repo root or tests/.
source(file.path(if (dir.exists("R/ingest")) "." else "..", "R/ingest/snapshot_schedule_daily.R"))

test_that("args default to today's season and parse --seasons", {
  cfg <- parse_schedule_snapshot_args(c("--date", "2027-02-10"))
  expect_equal(cfg$seasons, 2027L)
  expect_false(cfg$dry_run)
  cfg <- parse_schedule_snapshot_args(c("--date", "2026-12-10", "--seasons", "2026,2027", "--dry-run"))
  expect_equal(cfg$seasons, c(2026L, 2027L))
  expect_true(cfg$dry_run)
  expect_error(parse_schedule_snapshot_args(c("--date", "nope")), "YYYY-MM-DD")
  expect_error(parse_schedule_snapshot_args(c("--bogus")), "Unknown argument")
})

test_that("snapshots are append-only, keep every column, and the newest is found", {
  lake <- tempfile("lake_")
  calls <- 0L
  fetch <- function(season) {
    calls <<- calls + 1L
    data.frame(game_pk = c(1L, 2L), official_date = c("2027-04-01", "2027-04-02"),
               status_detailed_state = c("Scheduled", "Postponed"), extra_col = c("a", "b"))
  }
  res <- run_schedule_snapshot(list(date = as.Date("2027-03-01"), seasons = 2027L, dry_run = FALSE),
                               lake = lake, fetch_fn = fetch)
  expect_equal(res[[1]]$status, "written")
  got <- arrow::read_parquet(res[[1]]$path)
  expect_equal(names(got), c("game_pk", "official_date", "status_detailed_state", "extra_col"))
  expect_false(file.exists(paste0(res[[1]]$path, ".tmp")))

  # Same date again: not refetched, not overwritten.
  res2 <- run_schedule_snapshot(list(date = as.Date("2027-03-01"), seasons = 2027L, dry_run = FALSE),
                                lake = lake, fetch_fn = fetch)
  expect_equal(res2[[1]]$status, "exists")
  expect_equal(calls, 1L)

  run_schedule_snapshot(list(date = as.Date("2027-03-05"), seasons = 2027L, dry_run = FALSE),
                        lake = lake, fetch_fn = fetch)
  expect_match(latest_schedule_snapshot(lake, 2027L), "snapshot_date=2027-03-05\\.parquet$")
  expect_match(latest_schedule_snapshot(lake, 2027L, as_of = "2027-03-04"), "snapshot_date=2027-03-01\\.parquet$")
  expect_null(latest_schedule_snapshot(lake, 2027L, as_of = "2027-02-01"))
  expect_null(latest_schedule_snapshot(lake, 2028L))
})

test_that("unpublished schedules and dry runs write nothing; bad schemas fail", {
  lake <- tempfile("lake_")
  empty <- run_schedule_snapshot(list(date = as.Date("2026-12-10"), seasons = 2028L, dry_run = FALSE),
                                 lake = lake, fetch_fn = function(season) data.frame())
  expect_equal(empty[[1]]$status, "empty")
  dry <- run_schedule_snapshot(list(date = as.Date("2026-12-10"), seasons = 2027L, dry_run = TRUE),
                               lake = lake, fetch_fn = function(season) data.frame(game_pk = 1L, official_date = "2027-04-01"))
  expect_equal(dry[[1]]$status, "dry_run")
  expect_false(file.exists(dry[[1]]$path))
  expect_error(run_schedule_snapshot(list(date = as.Date("2026-12-10"), seasons = 2027L, dry_run = FALSE),
                                     lake = lake, fetch_fn = function(season) data.frame(x = 1)),
               "missing game_pk")
})
