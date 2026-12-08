library(testthat)
library(dplyr)

root <- if (file.exists("R/ingest/ingest_live_pitches_daily.R")) "." else ".."
source(file.path(root, "R/ingest/ingest_live_pitches_daily.R"), chdir = FALSE)

sched <- tibble::tibble(
  game_pk = 1:7,
  official_date = c("2027-04-01", "2027-04-01", "2027-04-01", "2027-03-10",
                    "2027-04-02", "2027-04-01", "2027-04-01"),
  game_type = c("R", "R", "R", "S", "R", "W", "R"),
  status_detailed_state = c("Final", "Postponed", "Completed Early: Rain", "Final",
                            "Final", "Final", "In Progress")
)

test_that("only completed competitive games before the run date are ingested", {
  expect_equal(select_completed_games(sched, "2027-04-02"), c(1L, 3L, 6L))
})

test_that("a schedule refresh replaces the file and refuses an empty download", {
  d <- tempfile("meta_"); dir.create(d)
  path <- file.path(d, "schedule-2027.parquet")
  arrow::write_parquet(sched[1, ], path)
  refresh_schedule(path, 2027L, fetch = function(season) sched)
  expect_equal(nrow(arrow::read_parquet(path)), 7L)
  expect_error(refresh_schedule(path, 2027L, fetch = function(season) sched[0, ]), "empty")
  expect_equal(nrow(arrow::read_parquet(path)), 7L)
})
