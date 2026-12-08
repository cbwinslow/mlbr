test_that("v_statcast_pitchnet mounts as 18th DuckDB view and satisfies full-population Silver invariants", {
  lake <- mlbr::default_lake()
  pn_dir <- file.path(lake, "data", "features", "statcast_pitchnet")
  skip_if_not(dir.exists(pn_dir), "Silver statcast_pitchnet not yet materialized")

  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  views <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.views")$table_name
  expect_true("v_statcast_pitchnet" %in% views)
  expect_true("statcast_pitchnet" %in% views)

  # Full-population coverage across all 7 Hawk-Eye seasons (2020-2026)
  yr_stats <- DBI::dbGetQuery(con, "
    SELECT
      CAST(game_year AS INTEGER) AS game_year,
      COUNT(*) AS n_rows,
      SUM(CASE WHEN pn_p_csw IS NULL OR pn_p_csw < 0 OR pn_p_csw > 1 THEN 1 ELSE 0 END) AS bad_csw,
      SUM(CASE WHEN pn_p_whiff_all IS NULL OR pn_p_whiff_all < 0 OR pn_p_whiff_all > 1 THEN 1 ELSE 0 END) AS bad_whiff,
      SUM(CASE WHEN pn_p_k IS NULL OR pn_p_k < 0 OR pn_p_k > 1 THEN 1 ELSE 0 END) AS bad_k
    FROM v_statcast_pitchnet
    GROUP BY 1
    ORDER BY 1
  ")
  expect_equal(sort(yr_stats$game_year), 2020L:2026L)
  expect_gt(sum(yr_stats$n_rows), 4500000)
  expect_equal(sum(yr_stats$bad_csw), 0)
  expect_equal(sum(yr_stats$bad_whiff), 0)
  expect_equal(sum(yr_stats$bad_k), 0)

  # 1:1 Bronze composite key join integrity on 2026 sample
  join_chk <- DBI::dbGetQuery(con, "
    SELECT
      COUNT(*) AS n_pn,
      COUNT(sc.pitch_type) AS n_matched
    FROM v_statcast_pitchnet pn
    LEFT JOIN v_statcast sc
      ON pn.game_pk = sc.game_pk
     AND pn.at_bat_number = sc.at_bat_number
     AND pn.pitch_number = sc.pitch_number
    WHERE pn.game_year = 2026
      AND pn.game_date = DATE '2026-07-04'
  ")
  expect_gt(join_chk$n_pn, 1000)
  expect_equal(join_chk$n_matched, join_chk$n_pn)
})

test_that("lake_register_pitchnet and lake_register_pitchnet_checkpoints return FALSE cleanly when absent", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  empty_lake <- tempfile("empty_lake_")
  dir.create(empty_lake, recursive = TRUE)
  on.exit(unlink(empty_lake, recursive = TRUE), add = TRUE)
  expect_false(mlbr::lake_register_pitchnet(con, lake = empty_lake))
  expect_false(mlbr::lake_register_pitchnet_checkpoints(con, lake = empty_lake))
})

test_that("v_pitchnet_checkpoints mounts as 19th DuckDB view across 2020-2026", {
  lake <- mlbr::default_lake()
  ckpt_dir <- file.path(lake, "data", "silver", "feature_bus", "pitchnet_checkpoints")
  skip_if_not(dir.exists(ckpt_dir), "Silver pitchnet_checkpoints not yet materialized")

  con <- mlbr::lake_duckdb(lake = lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  views <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.views")$table_name
  expect_true("v_pitchnet_checkpoints" %in% views)
  expect_true("pitchnet_checkpoints" %in% views)

  st <- DBI::dbGetQuery(con, "
    SELECT
      CAST(game_year AS INTEGER) AS game_year,
      COUNT(*) AS n_rows,
      SUM(CASE WHEN pn_csw_p_cum IS NULL OR pn_csw_p_cum < 0 OR pn_csw_p_cum > 1 THEN 1 ELSE 0 END) AS bad_csw
    FROM v_pitchnet_checkpoints
    GROUP BY 1
    ORDER BY 1
  ")
  expect_equal(sort(st$game_year), 2020L:2026L)
  expect_gt(sum(st$n_rows), 170000)
  expect_equal(sum(st$bad_csw), 0)
})
