test_that("lake_register_game_spine returns FALSE cleanly when the spine is absent", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  empty_lake <- tempfile("empty_lake_")
  dir.create(empty_lake, recursive = TRUE)
  on.exit(unlink(empty_lake, recursive = TRUE), add = TRUE)
  expect_false(mlbr::lake_register_game_spine(con, lake = empty_lake))
})

test_that("v_game_spine_history mounts with a strictly causal, tie-free contract", {
  lake <- mlbr::default_lake()
  spine_dir <- file.path(lake, "data", "features", "game_spine_history")
  skip_if_not(dir.exists(spine_dir), "Silver game_spine_history not yet materialized")

  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  views <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.views")$table_name
  expect_true("v_game_spine_history" %in% views)
  expect_true("game_spine_history" %in% views)

  st <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n,
           COUNT(DISTINCT season) AS n_seasons,
           MIN(season) AS min_season,
           MAX(season) AS max_season,
           SUM(CASE WHEN home_win NOT IN (0, 1) THEN 1 ELSE 0 END) AS bad_target,
           SUM(CASE WHEN home_runs = away_runs THEN 1 ELSE 0 END) AS ties
    FROM v_game_spine_history
  ")
  expect_gt(st$n, 40000)
  expect_equal(st$n_seasons, 18L)
  expect_equal(st$min_season, 2008L)
  expect_equal(st$max_season, 2025L)
  expect_equal(st$bad_target, 0)
  expect_equal(st$ties, 0)

  # Causal guard: the first game of a season must carry zero in-season history.
  first_games <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n
    FROM v_game_spine_history
    WHERE home_prior_g = 0 AND away_prior_g = 0 AND season >= 2009
  ")
  expect_gt(first_games$n, 0)
})
