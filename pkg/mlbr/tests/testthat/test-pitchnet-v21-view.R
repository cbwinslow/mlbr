test_that("v_statcast_pitchnet_v21 mounts cleanly and satisfies ADR-001 & split invariants", {
  lake <- default_lake()
  v21_dir <- file.path(lake, "data", "features", "statcast_pitchnet_v21")
  skip_if_not(dir.exists(v21_dir), "Silver statcast_pitchnet_v21 not materialized")

  con <- lake_duckdb(lake)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  views <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.views")$table_name
  expect_true("v_statcast_pitchnet_v21" %in% views)

  summary_yr <- DBI::dbGetQuery(con, "
    SELECT game_year, pn_split, COUNT(*) AS n,
           MIN(pn21_p_bip_out + pn21_p_bip_1b + pn21_p_bip_xbh + pn21_p_bip_hr) AS min_bip_sum,
           MAX(pn21_p_bip_out + pn21_p_bip_1b + pn21_p_bip_xbh + pn21_p_bip_hr) AS max_bip_sum,
           MIN(pn21_ewoba_bip) AS min_ewoba,
           MAX(pn21_ewoba_bip) AS max_ewoba,
           COUNT(DISTINCT model_sha256) AS n_sha
    FROM v_statcast_pitchnet_v21
    GROUP BY 1, 2
    ORDER BY 1
  ")
  expect_equal(sort(summary_yr$game_year), 2020:2026)
  expect_true(all(summary_yr$n > 200000L))
  expect_true(all(summary_yr$n_sha == 1L))
  expect_equal(summary_yr$pn_split[summary_yr$game_year == 2024L], "train")
  expect_equal(summary_yr$pn_split[summary_yr$game_year == 2025L], "val")
  expect_equal(summary_yr$pn_split[summary_yr$game_year == 2026L], "test")
  expect_true(all(abs(summary_yr$min_bip_sum - 1.0) < 1e-4))
  expect_true(all(abs(summary_yr$max_bip_sum - 1.0) < 1e-4))
  expect_true(all(summary_yr$min_ewoba >= 0 & summary_yr$max_ewoba <= 2.1))
})
