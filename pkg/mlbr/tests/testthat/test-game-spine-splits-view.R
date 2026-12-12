test_that("lake_register_game_spine_splits returns FALSE cleanly when absent", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  empty_lake <- tempfile("empty_lake_")
  dir.create(empty_lake, recursive = TRUE)
  on.exit(unlink(empty_lake, recursive = TRUE), add = TRUE)
  expect_false(mlbr::lake_register_game_spine_splits(con, lake = empty_lake))
})

test_that("v_game_spine_splits mounts one split row per game with sane ranges", {
  lake <- mlbr::default_lake()
  splits_dir <- file.path(lake, "data", "features", "game_spine_splits")
  skip_if_not(dir.exists(splits_dir), "Silver game_spine_splits not yet materialized")
  spine_dir <- file.path(lake, "data", "features", "game_spine_history")
  skip_if_not(dir.exists(spine_dir), "Silver game_spine_history not yet materialized")

  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  views <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.views")$table_name
  expect_true("v_game_spine_splits" %in% views)

  st <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n,
           COUNT(DISTINCT game_id) AS n_games,
           COUNT(DISTINCT season) AS n_seasons,
           SUM(CASE WHEN home_lineup_woba_split IS NULL OR away_lineup_woba_split IS NULL
                     THEN 1 ELSE 0 END) AS null_split,
           SUM(CASE WHEN home_lineup_woba_split < 0.10 OR home_lineup_woba_split > 0.50
                     THEN 1 ELSE 0 END) AS bad_split,
           SUM(CASE WHEN ABS(home_split_delta) > 0.15 OR ABS(away_split_delta) > 0.15
                     THEN 1 ELSE 0 END) AS bad_delta,
           SUM(CASE WHEN ABS(home_rel_lineup) > 0.20 OR ABS(away_rel_lineup) > 0.20
                     THEN 1 ELSE 0 END) AS bad_rel
    FROM v_game_spine_splits
  ")
  expect_gt(st$n, 40000)
  expect_equal(st$n, st$n_games)
  expect_equal(st$n_seasons, 18L)
  expect_equal(st$null_split, 0)
  expect_equal(st$bad_split, 0)
  expect_equal(st$bad_delta, 0)
  expect_equal(st$bad_rel, 0)

  # One-to-one with the EXP-061 spine.
  joined <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n
    FROM v_game_spine_splits x
    LEFT JOIN v_game_spine_history s USING (game_id)
    WHERE s.game_id IS NULL
  ")
  expect_equal(joined$n, 0L)

  # Delta identity: split_delta == split level - EXP-063 overall lineup wOBA.
  bad <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n
    FROM v_game_spine_splits x
    JOIN v_game_spine_lineup l USING (game_id)
    WHERE ABS(x.home_split_delta - (x.home_lineup_woba_split - l.home_lineup_woba)) > 1e-8
       OR ABS(x.away_split_delta - (x.away_lineup_woba_split - l.away_lineup_woba)) > 1e-8
  ")
  expect_equal(bad$n, 0L)
})
