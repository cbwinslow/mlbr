test_that("lake_register_game_spine_lineup returns FALSE cleanly when absent", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  empty_lake <- tempfile("empty_lake_")
  dir.create(empty_lake, recursive = TRUE)
  on.exit(unlink(empty_lake, recursive = TRUE), add = TRUE)
  expect_false(mlbr::lake_register_game_spine_lineup(con, lake = empty_lake))
})

test_that("v_game_spine_lineup mounts one pre-game row per game with sane ranges", {
  lake <- mlbr::default_lake()
  lu_dir <- file.path(lake, "data", "features", "game_spine_lineup")
  skip_if_not(dir.exists(lu_dir), "Silver game_spine_lineup not yet materialized")
  spine_dir <- file.path(lake, "data", "features", "game_spine_history")
  skip_if_not(dir.exists(spine_dir), "Silver game_spine_history not yet materialized")

  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  views <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.views")$table_name
  expect_true("v_game_spine_lineup" %in% views)

  st <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n,
           COUNT(DISTINCT game_id) AS n_games,
           COUNT(DISTINCT season) AS n_seasons,
           SUM(CASE WHEN home_lineup_woba IS NULL OR away_lineup_woba IS NULL THEN 1 ELSE 0 END) AS null_woba,
           SUM(CASE WHEN home_lineup_woba < 0.10 OR home_lineup_woba > 0.50 THEN 1 ELSE 0 END) AS bad_woba,
           SUM(CASE WHEN home_platoon_share < 0 OR home_platoon_share > 1 THEN 1 ELSE 0 END) AS bad_platoon
    FROM v_game_spine_lineup
  ")
  expect_gt(st$n, 40000)
  expect_equal(st$n, st$n_games)
  expect_equal(st$n_seasons, 18L)
  expect_equal(st$null_woba, 0)
  expect_equal(st$bad_woba, 0)
  expect_equal(st$bad_platoon, 0)

  # One-to-one with the EXP-061 spine.
  joined <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n
    FROM v_game_spine_lineup l
    LEFT JOIN v_game_spine_history s USING (game_id)
    WHERE s.game_id IS NULL
  ")
  expect_equal(joined$n, 0L)

  # The diff column must be the exact difference of the two level columns.
  bad_diff <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n FROM v_game_spine_lineup
    WHERE ABS(lineup_woba_diff - (home_lineup_woba - away_lineup_woba)) > 1e-8
  ")
  expect_equal(bad_diff$n, 0L)
})

test_that("lineup wOBA is the prior-season value (per-player recomputation)", {
  lake <- mlbr::default_lake()
  skip_if_not(dir.exists(file.path(lake, "data", "features", "game_spine_lineup")),
              "Silver game_spine_lineup not yet materialized")
  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  # Recompute one game's home lineup wOBA from source tables using ONLY
  # season S-1 FanGraphs batting (EXP-063 contract, K=200; pitchers batting
  # toward 0.160 with K=100) and compare to the stored Silver value.
  gid <- DBI::dbGetQuery(con, "
    SELECT game_id FROM v_game_spine_lineup WHERE season = 2024 ORDER BY game_id LIMIT 1
  ")$game_id
  vals <- paste(vapply(1:9, function(k) sprintf(
    "(%d, g.HOME_LINEUP%d_BAT_ID, g.HOME_LINEUP%d_FLD_CD)", k, k, k), character(1)),
    collapse = ", ")
  recomputed <- DBI::dbGetQuery(con, sprintf("
    WITH slots AS (
      SELECT v.bat, v.fld
      FROM v_retrosheet_games g,
      LATERAL (VALUES %s) v(slot, bat, fld)
      WHERE g.GAME_ID = '%s'
    ),
    mapped AS (
      SELECT s.bat, s.fld, m.key_fangraphs AS playerid
      FROM slots s
      LEFT JOIN v_chadwick_register m
        ON m.key_retro = s.bat AND m.key_fangraphs IS NOT NULL AND m.key_fangraphs <> 0
    ),
    lg AS (
      SELECT SUM(wOBA * PA) / SUM(PA) AS mu
      FROM v_fangraphs_bat WHERE Season = 2023 AND wOBA IS NOT NULL AND PA > 0
    )
    SELECT AVG(CASE
      WHEN m.fld = '1' THEN
        (COALESCE(f.wOBA, 0) * COALESCE(f.PA, 0) + 100 * 0.160) / (COALESCE(f.PA, 0) + 100)
      ELSE
        (COALESCE(f.wOBA, 0) * COALESCE(f.PA, 0) + 200 * lg.mu) / (COALESCE(f.PA, 0) + 200)
    END) AS woba
    FROM mapped m
    LEFT JOIN v_fangraphs_bat f
      ON f.playerid = m.playerid AND f.Season = 2023
    CROSS JOIN lg
  ", vals, gid))
  stored <- DBI::dbGetQuery(con, sprintf(
    "SELECT home_lineup_woba FROM v_game_spine_lineup WHERE game_id = '%s'", gid))$home_lineup_woba
  expect_equal(stored, recomputed$woba[[1]], tolerance = 1e-6)
})
