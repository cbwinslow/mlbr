test_that("telemetry_coverage lists finished in-scope games without telemetry", {
  lake <- tempfile("lake_")
  dir.create(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2027"), recursive = TRUE)
  arrow::write_parquet(data.frame(
    game_pk = 1:6,
    game_type = c("R", "R", "S", "R", "W", "R"),
    official_date = c("2027-04-01", "2027-04-01", "2027-03-01", "2027-04-02", "2027-10-30", "2027-04-03"),
    status_detailed_state = c("Final", "Final", "Final", "Postponed", "Final", "Game Over")
  ), file.path(lake, "data/raw/mlbmeta/schedule-2027.parquet"))
  arrow::write_parquet(data.frame(game_pk = c(1L, 1L, 9L)),
                       file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2027/part-0001.parquet"))

  cov <- telemetry_coverage(lake, 2027)
  expect_equal(cov$n_final, 4L)          # 1, 2, 5, 6 (spring and postponed are out)
  expect_equal(cov$n_ingested, 1L)
  expect_equal(cov$missing$game_pk, c(2L, 5L, 6L))
  expect_s3_class(cov$missing$game_date, "Date")
  expect_equal(cov$extra_game_pks, 9L)

  unlink(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps"), recursive = TRUE)
  expect_equal(telemetry_coverage(lake, 2027)$n_ingested, 0L)
  expect_error(telemetry_coverage(lake, 2030), "Schedule file not found")
  expect_error(telemetry_coverage(lake), "single year")
})
