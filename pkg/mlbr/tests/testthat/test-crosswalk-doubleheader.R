test_that("crosswalk_game round-trips a real doubleheader (CHA 2023-04-18)", {
  lake <- tryCatch(default_lake(), error = function(e) NULL)
  skip_if(is.null(lake) || !dir.exists(file.path(lake, "data", "raw", "retrosheet")), "lake not available")
  skip_if_not_installed("duckdb")
  con <- suppressMessages(lake_duckdb(lake))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  g1 <- crosswalk_game("CHA202304181", con = con)
  g2 <- crosswalk_game("CHA202304182", con = con)
  expect_equal(c(g1$game_number, g2$game_number), c(1L, 2L))
  expect_lt(g1$game_pk, g2$game_pk)

  expect_equal(crosswalk_game(as.character(g1$game_pk), con = con)$retrosheet_game_id, "CHA202304181")
  expect_equal(crosswalk_game(as.character(g2$game_pk), con = con)$retrosheet_game_id, "CHA202304182")
})
