# One game: home pitcher 100 is relieved by 101; away pitcher 200 goes the whole way.
fixture_con <- function() {
  pitch <- function(ab, pitch_number, topbot, batter, pitcher, events = NA_character_,
                    catcher = if (topbot == "Top") 900L else 800L, stand = "R",
                    p_throws = "R", game_pk = 1, game_type = "R") {
    data.frame(
      game_pk = game_pk, game_year = 2025L, game_date = as.Date("2025-04-01"),
      game_type = game_type, home_team = "BAL", away_team = "CWS", inning_topbot = topbot,
      at_bat_number = ab, pitch_number = pitch_number, batter = batter, pitcher = pitcher,
      fielder_2 = catcher, stand = stand, p_throws = p_throws, events = events
    )
  }
  # Away batters 11-19 face the home staff; 11 bats twice.
  top <- do.call(rbind, lapply(1:9, function(i) {
    pitch(i, 1L, "Top", 10L + i, 100L, if (i %in% c(1, 2)) "strikeout" else "single",
          stand = if (i == 2) "L" else "R")
  }))
  top <- rbind(
    pitch(1L, 2L, "Top", 11L, 100L, catcher = 901L),
    top,
    pitch(19L, 1L, "Top", 11L, 100L, "truncated_pa"),   # runner thrown out: not a batter faced
    pitch(20L, 1L, "Top", 11L, 100L, "caught_stealing_2b"),
    pitch(21L, 1L, "Top", 12L, 101L, "strikeout"),       # reliever
    pitch(22L, 1L, "Top", 20L, 101L, "field_out")        # pinch hitter: a tenth batter
  )
  bot <- do.call(rbind, lapply(1:9, function(i) {
    pitch(9L + i, 1L, "Bot", 30L + i, 200L, "strikeout_double_play", p_throws = "L")
  }))
  spring <- pitch(1L, 1L, "Top", 99L, 999L, "strikeout", game_pk = 2, game_type = "S")

  con <- DBI::dbConnect(duckdb::duckdb())
  duckdb::duckdb_register(con, "v_statcast", rbind(top, bot, spring))
  con
}

test_that("starters, catchers and batters faced come from each side's first pitcher", {
  con <- fixture_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  s <- statcast_game_starts(con, 2025)
  expect_equal(nrow(s), 2L)
  home <- s[s$is_home_sp == 1L, ]
  expect_equal(home$sp_mlbam, 100L)
  expect_equal(home$cat_mlbam, 900L)
  expect_equal(home$sp_bf, 9L)
  expect_equal(home$sp_so, 2L)
  away <- s[s$is_home_sp == 0L, ]
  expect_equal(away$sp_mlbam, 200L)
  expect_equal(away$sp_throws, "L")
  expect_equal(away$sp_bf, 9L)
  expect_equal(away$sp_so, 9L)
  expect_equal(home$home_team, "BAL")
})

test_that("the starting lineup is the first nine batters in order of appearance", {
  con <- fixture_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  lu <- statcast_starting_lineups(con, 2025)
  expect_equal(nrow(lu), 18L)
  away <- lu[lu$bat_home == 0L, ]
  expect_equal(away$slot, 1:9)
  expect_equal(away$bat_mlbam, 11:19)
  expect_equal(away$bat_hand[2], "L")
  expect_equal(unique(lu$opp_pit_hand[lu$bat_home == 1L]), "L")
})

test_that("only the requested game types are returned", {
  con <- fixture_con()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  expect_equal(unique(statcast_game_starts(con, 2025, game_types = "S")$game_pk), 2)
  expect_error(statcast_game_starts(con, 2025, game_types = "R'; drop"), "game_types")
})
