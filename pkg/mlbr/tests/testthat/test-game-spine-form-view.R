test_that("lake_register_game_spine_form returns FALSE cleanly when absent", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  empty_lake <- tempfile("empty_lake_")
  dir.create(empty_lake, recursive = TRUE)
  on.exit(unlink(empty_lake, recursive = TRUE), add = TRUE)
  expect_false(mlbr::lake_register_game_spine_form(con, lake = empty_lake))
})

test_that("v_game_spine_form mounts one causal row per game with sane ranges", {
  lake <- mlbr::default_lake()
  form_dir <- file.path(lake, "data", "features", "game_spine_form")
  skip_if_not(dir.exists(form_dir), "Silver game_spine_form not yet materialized")
  spine_dir <- file.path(lake, "data", "features", "game_spine_history")
  skip_if_not(dir.exists(spine_dir), "Silver game_spine_history not yet materialized")

  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  views <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.views")$table_name
  expect_true("v_game_spine_form" %in% views)

  st <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n,
           COUNT(DISTINCT game_id) AS n_games,
           COUNT(DISTINCT season) AS n_seasons,
           SUM(CASE WHEN home_sp_form_ra5 < 0 OR away_sp_form_ra5 < 0 THEN 1 ELSE 0 END) AS neg_form,
           SUM(CASE WHEN home_sp_rest_days < 1 OR home_sp_rest_days > 15 THEN 1 ELSE 0 END) AS bad_rest,
           SUM(CASE WHEN home_bp_bf_3d < 0 OR away_bp_bf_3d < 0 THEN 1 ELSE 0 END) AS neg_bp
    FROM v_game_spine_form
  ")
  expect_gt(st$n, 40000)
  expect_equal(st$n, st$n_games)
  expect_equal(st$n_seasons, 18L)
  expect_equal(st$neg_form, 0)
  expect_equal(st$bad_rest, 0)
  expect_equal(st$neg_bp, 0)

  # The table must align 1:1 with the EXP-061 spine.
  joined <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n
    FROM v_game_spine_form f
    LEFT JOIN v_game_spine_history s USING (game_id)
    WHERE s.game_id IS NULL
  ")
  expect_equal(joined$n, 0L)

  # Causal guard: a pitcher's first career regular-season start has no prior form.
  first <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n FROM v_game_spine_form
    WHERE season = 2008 AND (home_sp_starts_prior = 0 OR away_sp_starts_prior = 0)
  ")
  expect_gt(first$n, 0)
})
