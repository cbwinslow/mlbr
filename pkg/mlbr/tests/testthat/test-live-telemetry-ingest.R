test_that("parse_mlb_live_feed_pitches extracts UTC clocks, biomechanics, and causal cumulative state", {
  fixture <- list(
    gamePk = 824940L,
    gameData = list(datetime = list(officialDate = "2026-04-01")),
    liveData = list(
      plays = list(
        allPlays = list(
          list(
            about = list(
              atBatIndex = 0L, inning = 1L, halfInning = "top",
              startTime = "2026-04-01T16:16:31.125Z",
              endTime = "2026-04-01T16:17:10.500Z"
            ),
            count = list(outs = 1L),
            matchup = list(
              pitcher = list(id = 519242L, fullName = "Chris Sale"),
              pitchHand = list(code = "L"),
              batter = list(id = 805779L),
              batSide = list(code = "R")
            ),
            result = list(eventType = "strikeout", rbi = 0L, awayScore = 0L, homeScore = 0L),
            playEvents = list(
              list(isPitch = FALSE, type = "action"),
              list(
                isPitch = TRUE, pitchNumber = 1L,
                startTime = "2026-04-01T16:16:33.248Z",
                endTime = "2026-04-01T16:16:37.030Z",
                details = list(call = list(code = "C"), type = list(code = "FF"),
                               isStrike = TRUE, isInPlay = FALSE),
                count = list(balls = 0L, strikes = 1L),
                pitchData = list(
                  startSpeed = 95.4, extension = 6.62,
                  breaks = list(spinRate = 2350, spinDirection = 120),
                  coordinates = list(x0 = 2.7, z0 = 5.1, pfxX = 7.2, pfxZ = 9.5, pX = -0.4, pZ = 3.2)
                )
              ),
              list(
                isPitch = TRUE, pitchNumber = 2L,
                startTime = "2026-04-01T16:16:50.000Z",
                endTime = "2026-04-01T16:16:54.000Z",
                details = list(call = list(code = "S"), type = list(code = "SL"),
                               isStrike = TRUE, isInPlay = FALSE),
                count = list(balls = 0L, strikes = 2L),
                pitchData = list(
                  startSpeed = 81.2, extension = 6.50,
                  breaks = list(spinRate = 2580, spinDirection = 290),
                  coordinates = list(x0 = 2.6, z0 = 5.0, pfxX = -12.1, pfxZ = 1.2, pX = 0.2, pZ = 1.8)
                )
              )
            )
          ),
          list(
            about = list(
              atBatIndex = 1L, inning = 1L, halfInning = "top",
              startTime = "2026-04-01T16:17:20.000Z",
              endTime = "2026-04-01T16:17:45.000Z"
            ),
            count = list(outs = 1L),
            matchup = list(
              pitcher = list(id = 519242L, fullName = "Chris Sale"),
              pitchHand = list(code = "L"),
              batter = list(id = 805780L),
              batSide = list(code = "L")
            ),
            result = list(eventType = "walk", rbi = 0L, awayScore = 0L, homeScore = 0L),
            playEvents = list(
              list(
                isPitch = TRUE, pitchNumber = 1L,
                startTime = "2026-04-01T16:17:22.000Z",
                endTime = "2026-04-01T16:17:26.000Z",
                details = list(call = list(code = "B"), type = list(code = "FF"),
                               isStrike = FALSE, isInPlay = FALSE),
                count = list(balls = 4L, strikes = 0L),
                pitchData = list(
                  startSpeed = 94.1, extension = 6.55,
                  breaks = list(spinRate = 2310, spinDirection = 118),
                  coordinates = list(x0 = 2.72, z0 = 5.08, pfxX = 7.0, pfxZ = 9.1, pX = -1.2, pZ = 2.5)
                )
              )
            )
          )
        )
      )
    )
  )

  res <- parse_mlb_live_feed_pitches(fixture)
  expect_s3_class(res, "tbl_df")
  expect_equal(nrow(res), 3L)
  expect_equal(res$game_pk, c(824940L, 824940L, 824940L))
  expect_equal(res$game_date[1], as.Date("2026-04-01"))
  expect_s3_class(res$pitch_start_ts, "POSIXct")
  expect_equal(attr(res$pitch_start_ts, "tzone"), "UTC")
  expect_equal(as.numeric(res$pitch_end_ts[1] - res$pitch_start_ts[1]), 4)

  # Causal cumulative counts: K only increments on last pitch of strikeout PA
  expect_equal(res$sp_pitch_count, c(1L, 2L, 3L))
  expect_equal(res$sp_bf_index, c(1L, 1L, 2L))
  expect_equal(res$sp_tto, c(1L, 1L, 1L))
  expect_equal(res$sp_cum_k, c(0L, 1L, 1L))
  expect_equal(res$sp_cum_bb, c(0L, 0L, 1L))
  expect_equal(res$sp_cum_whiff, c(0L, 1L, 1L))
  expect_equal(res$sp_cum_csw, c(1L, 2L, 2L))
  expect_equal(res$outs_before, c(0L, 0L, 1L))
  expect_equal(res$start_speed, c(95.4, 81.2, 94.1))
  expect_equal(res$spin_rate, c(2350, 2580, 2310))
  expect_equal(res$extension, c(6.62, 6.50, 6.55))

  # JSON string input also works identically
  if (requireNamespace("jsonlite", quietly = TRUE)) {
    js <- jsonlite::toJSON(fixture, auto_unbox = TRUE)
    res_js <- parse_mlb_live_feed_pitches(js)
    expect_equal(nrow(res_js), 3L)
    expect_equal(res_js$sp_cum_k, c(0L, 1L, 1L))
  }
})

test_that("parse_mlb_live_feed_pitches handles empty plays and rejects malformed input", {
  empty_feed <- list(
    gamePk = 999L,
    gameData = list(datetime = list(officialDate = "2026-04-02")),
    liveData = list(plays = list(allPlays = list()))
  )
  out <- parse_mlb_live_feed_pitches(empty_feed)
  expect_equal(nrow(out), 0L)
  expect_true("pitch_start_ts" %in% names(out))

  expect_error(parse_mlb_live_feed_pitches(list(gamePk = 1L)), "Malformed live feed")
  expect_error(parse_mlb_live_feed_pitches(list(liveData = list(plays = list(allPlays = list())))), "game_pk")
  expect_error(parse_mlb_live_feed_pitches(123), "parsed list or JSON string")
})

test_that("mlb_live_timestamps_ingest validates inputs and skips already-ingested shards", {
  expect_error(mlb_live_timestamps_ingest(NULL, integer(0)), "non-empty integer vector")
  expect_error(mlb_live_timestamps_ingest(NULL, c(1L, NA_integer_)), "no NAs")
  expect_error(mlb_live_timestamps_ingest(NULL, 1L, season = NA_integer_), "single non-NA")

  tmp <- tempfile("live_ingest_test_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  # Pre-populate a shard with game_pk = 824940 so ingest skips network completely
  arrow::write_parquet(tibble::tibble(game_pk = 824940L), file.path(tmp, "part-0001.parquet"))
  res <- mlb_live_timestamps_ingest(
    lake = NULL,
    game_pks = 824940L,
    season = 2026L,
    out_dir = tmp,
    overwrite = FALSE,
    verbose = FALSE
  )
  expect_equal(res$n_requested, 1L)
  expect_equal(res$n_skipped, 1L)
  expect_equal(res$n_fetched, 0L)
  expect_equal(length(res$failed_game_pks), 0L)
})

test_that("parse_mlb_live_feed_pitches fails fast on NA pitcher_id and tracks 0-pitch outs", {
  na_pit_feed <- list(
    gamePk = 999001L,
    gameData = list(datetime = list(officialDate = "2026-04-03")),
    liveData = list(plays = list(allPlays = list(list(
      about = list(atBatIndex = 0L, inning = 1L, halfInning = "top",
                   startTime = "2026-04-03T16:00:00Z", endTime = "2026-04-03T16:01:00Z"),
      count = list(outs = 1L),
      matchup = list(pitcher = list(id = NULL, fullName = NULL),
                     pitchHand = list(code = "R"), batter = list(id = 1L), batSide = list(code = "R")),
      result = list(eventType = "field_out", rbi = 0L, awayScore = 0L, homeScore = 0L),
      playEvents = list(list(
        isPitch = TRUE, pitchNumber = 1L,
        startTime = "2026-04-03T16:00:10Z", endTime = "2026-04-03T16:00:12Z",
        details = list(call = list(code = "X"), type = list(code = "FF"), isStrike = FALSE, isInPlay = TRUE),
        count = list(balls = 0L, strikes = 0L), pitchData = list(startSpeed = 93.0)
      ))
    ))))
  )
  expect_error(parse_mlb_live_feed_pitches(na_pit_feed), "missing pitcher_id")

  # 0-pitch pickoff out in PA 0 must increment outs_before to 1 for PA 1
  pickoff_feed <- list(
    gamePk = 999002L,
    gameData = list(datetime = list(officialDate = "2026-04-03")),
    liveData = list(plays = list(allPlays = list(
      list(
        about = list(atBatIndex = 0L, inning = 1L, halfInning = "top",
                     startTime = "2026-04-03T16:00:00Z", endTime = "2026-04-03T16:00:30Z"),
        count = list(outs = 1L),
        matchup = list(pitcher = list(id = 519242L, fullName = "Chris Sale"),
                       pitchHand = list(code = "L"), batter = list(id = 1L), batSide = list(code = "R")),
        result = list(eventType = "pickoff_1b", rbi = 0L, awayScore = 0L, homeScore = 0L),
        playEvents = list(list(isPitch = FALSE, type = "pickoff"))
      ),
      list(
        about = list(atBatIndex = 1L, inning = 1L, halfInning = "top",
                     startTime = "2026-04-03T16:00:40Z", endTime = "2026-04-03T16:01:00Z"),
        count = list(outs = 2L),
        matchup = list(pitcher = list(id = 519242L, fullName = "Chris Sale"),
                       pitchHand = list(code = "L"), batter = list(id = 2L), batSide = list(code = "R")),
        result = list(eventType = "strikeout", rbi = 0L, awayScore = 0L, homeScore = 0L),
        playEvents = list(list(
          isPitch = TRUE, pitchNumber = 1L,
          startTime = "2026-04-03T16:00:45Z", endTime = "2026-04-03T16:00:48Z",
          details = list(call = list(code = "S"), type = list(code = "FF"), isStrike = TRUE, isInPlay = FALSE),
          count = list(balls = 0L, strikes = 3L), pitchData = list(startSpeed = 95.0)
        ))
      )
    )))
  )
  out_po <- parse_mlb_live_feed_pitches(pickoff_feed)
  expect_equal(nrow(out_po), 1L)
  expect_equal(out_po$outs_before, 1L)
  expect_equal(out_po$outs_after, 2L)
})


test_that("parse_mlb_live_feed_batting_order extracts 9-slot top/bottom orders cleanly", {
  feed <- list(
    gamePk = 777123L,
    liveData = list(
      boxscore = list(
        teams = list(
          away = list(battingOrder = as.list(101:109)),
          home = list(battingOrder = as.list(201:209))
        )
      )
    )
  )
  bo <- parse_mlb_live_feed_batting_order(feed)
  expect_equal(nrow(bo), 18L)
  expect_equal(bo$half_inning[1:9], rep("top", 9L))
  expect_equal(bo$slot[1:9], 1:9)
  expect_equal(bo$batter_id[1:9], 101:109)
  expect_equal(bo$half_inning[10:18], rep("bottom", 9L))
  expect_equal(bo$batter_id[10:18], 201:209)

  empty_bo <- parse_mlb_live_feed_batting_order(list(gamePk = 777123L, liveData = list()))
  expect_equal(nrow(empty_bo), 0L)
  expect_named(empty_bo, c("game_pk", "half_inning", "slot", "batter_id"))
})

test_that("parse_mlb_live_feed_pitches extracts 3D kinematics, strike zone, and strictly causal pre-PA base state", {
  feed <- list(
    gamePk = 777456L,
    liveData = list(
      plays = list(
        allPlays = list(
          list(
            about = list(atBatIndex = 0L, inning = 1L, halfInning = "top",
                         startTime = "2026-07-15T23:00:00Z", endTime = "2026-07-15T23:01:00Z"),
            matchup = list(
              pitcher = list(id = 543037L, fullName = "Gerrit Cole"),
              batter  = list(id = 600001L),
              pitchHand = list(code = "R"), batSide = list(code = "R"),
              postOnFirst = list(id = 600001L)
            ),
            result = list(eventType = "single", rbi = 0L, awayScore = 0L, homeScore = 0L),
            count = list(outs = 0L),
            playEvents = list(list(
              isPitch = TRUE, pitchNumber = 1L,
              startTime = "2026-07-15T23:00:10Z", endTime = "2026-07-15T23:00:12Z",
              details = list(call = list(code = "D"), type = list(code = "FF"), isStrike = TRUE, isInPlay = TRUE),
              pitchData = list(
                startSpeed = 96.5, extension = 6.5, strikeZoneTop = 3.45, strikeZoneBottom = 1.60,
                coordinates = list(x0 = -1.6, z0 = 5.9, pfxX = -5.0, pfxZ = 10.5, pX = 0.1, pZ = 2.5,
                                   vX0 = 4.2, vY0 = -140.1, vZ0 = -4.8, aX = -10.2, aY = 30.1, aZ = -14.5),
                breaks = list(spinRate = 2450, spinDirection = 205)
              ),
              count = list(balls = 0L, strikes = 0L)
            ))
          ),
          list(
            about = list(atBatIndex = 1L, inning = 1L, halfInning = "top",
                         startTime = "2026-07-15T23:01:10Z", endTime = "2026-07-15T23:01:40Z"),
            matchup = list(
              pitcher = list(id = 543037L, fullName = "Gerrit Cole"),
              batter  = list(id = 600002L),
              pitchHand = list(code = "R"), batSide = list(code = "L")
            ),
            result = list(eventType = "strikeout", rbi = 0L, awayScore = 0L, homeScore = 0L),
            count = list(outs = 1L),
            playEvents = list(list(
              isPitch = TRUE, pitchNumber = 1L,
              startTime = "2026-07-15T23:01:20Z", endTime = "2026-07-15T23:01:22Z",
              details = list(call = list(code = "S"), type = list(code = "SL"), isStrike = TRUE, isInPlay = FALSE),
              pitchData = list(
                startSpeed = 87.0, extension = 6.4, strikeZoneTop = 3.30, strikeZoneBottom = 1.50,
                coordinates = list(x0 = -1.7, z0 = 5.8, pfxX = 5.5, pfxZ = 1.2, pX = 0.4, pZ = 2.0,
                                   vX0 = -2.1, vY0 = -126.0, vZ0 = -3.0, aX = 9.0, aY = 25.0, aZ = -30.0),
                breaks = list(spinRate = 2600, spinDirection = 70)
              ),
              count = list(balls = 0L, strikes = 1L)
            ))
          )
        )
      )
    )
  )
  out <- parse_mlb_live_feed_pitches(feed, game_pk = 777456L)
  expect_equal(nrow(out), 2L)
  expect_equal(out$vx0, c(4.2, -2.1))
  expect_equal(out$vy0, c(-140.1, -126.0))
  expect_equal(out$sz_top, c(3.45, 3.30))
  expect_equal(out$sz_bot, c(1.60, 1.50))
  # Strictly causal pre-PA base state: PA 0 had empty bases; PA 1 inherits postOnFirst = 600001L
  expect_true(is.na(out$on_1b[1]))
  expect_equal(out$on_1b[2], 600001L)
  expect_true(all(is.na(out$on_2b)))
})
