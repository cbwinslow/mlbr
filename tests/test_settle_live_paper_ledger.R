library(testthat)
library(arrow)
library(dplyr)
library(tibble)

# Load the code from this checkout (not a fixed path), whether run from the repo root or tests/.
source(file.path(if (file.exists("R/settle_live_paper_ledger.R")) "." else "..", "R/settle_live_paper_ledger.R"))

test_that("assert_safe_paper_dir blocks data/gold and site paths (ADR-021)", {
  expect_error(assert_safe_paper_dir("data/gold"), "ADR-021 VIOLATION")
  expect_error(assert_safe_paper_dir(file.path(tempdir(), "mlbr/site/figures")), "ADR-021 VIOLATION")
  expect_true(assert_safe_paper_dir("data/paper_trading"))
})

test_that("settle_paper_ledger settles Final games, skips Live games, and is idempotent", {
  tmp_dir <- tempfile("paper_settle_")
  dir.create(tmp_dir, recursive = TRUE)
  ledger_path  <- file.path(tmp_dir, "live_kprop_paper_ledger_2026-07-15.parquet")
  summary_path <- file.path(tmp_dir, "live_kprop_daily_settlement.parquet")

  # 3 orders:
  # 1) game 1001 Final: SP 501 has 4 SO, strike=4.5 ("5+") NO side -> y_out=0 -> WON (pnl = 10 - 4.60 = +5.40)
  # 2) game 1001 Final: SP 502 has 7 SO, strike=5.5 ("6+") NO side -> y_out=1 -> LOST (pnl = -5.20)
  # 3) game 1002 Live : must stay NA (pending)
  init_df <- tibble(
    game_pk      = c(1001L, 1001L, 1002L),
    game_date    = rep(as.Date("2026-07-15"), 3L),
    sp_mlbam     = c(501L, 502L, 503L),
    inning       = c(3L, 4L, 2L),
    strike       = c(4.5, 5.5, 6.5),
    side         = c("NO", "NO", "YES"),
    contracts    = c(10L, 10L, 8L),
    stake_usd    = c(4.60, 5.20, 4.00),
    capped_depth = c(TRUE, FALSE, FALSE)
  )
  write_parquet(init_df, ledger_path)

  mock_http <- function(url) {
    if (grepl("/1001/", url)) {
      return(list(
        gameData = list(status = list(abstractGameState = "Final")),
        liveData = list(boxscore = list(teams = list(
          home = list(players = list(
            ID501 = list(person = list(id = 501L), stats = list(pitching = list(strikeOuts = 4L)))
          )),
          away = list(players = list(
            ID502 = list(person = list(id = 502L), stats = list(pitching = list(strikeOuts = 7L)))
          ))
        )))
      ))
    }
    list(
      gameData = list(status = list(abstractGameState = "Live")),
      liveData = list(boxscore = list(teams = list()))
    )
  }

  res1 <- settle_paper_ledger(ledger_path, summary_path = summary_path, http_get = mock_http)
  expect_equal(res1$status, "OK")
  expect_equal(res1$n_orders, 3L)
  expect_equal(res1$n_settled, 2L)
  expect_equal(res1$n_pending, 1L)

  o <- res1$orders
  expect_equal(o$actual_so[1], 4L)
  expect_equal(o$y_out[1], 0L)
  expect_true(o$won[1])
  expect_equal(o$pnl_usd[1], 5.40, tolerance = 1e-9)

  expect_equal(o$actual_so[2], 7L)
  expect_equal(o$y_out[2], 1L)
  expect_false(o$won[2])
  expect_equal(o$pnl_usd[2], -5.20, tolerance = 1e-9)

  expect_true(is.na(o$y_out[3]))
  expect_true(is.na(o$pnl_usd[3]))

  # Daily summary check
  d <- read_parquet(summary_path)
  expect_equal(nrow(d), 1L)
  expect_equal(d$settled_pnl_usd[1], 0.20, tolerance = 1e-9)
  expect_equal(d$settled_roi[1], 0.20 / 9.80, tolerance = 1e-9)
  expect_equal(d$depth_cap_rate[1], 1/3, tolerance = 1e-9)

  # Idempotent re-run must not alter settled rows or duplicate daily summary rows
  res2 <- settle_paper_ledger(ledger_path, summary_path = summary_path, http_get = mock_http)
  expect_equal(res2$orders$pnl_usd[1:2], o$pnl_usd[1:2], tolerance = 1e-12)
  expect_equal(nrow(read_parquet(summary_path)), 1L)
  expect_true(is.na(d$settled_logloss[1]))
  expect_true(is.na(d$settled_brier[1]))
  expect_true(is.na(d$pn_shadow_coverage[1]))
})

test_that("settle_paper_ledger computes calibration (LogLoss/Brier) and PitchNet shadow coverage", {
  tmp_dir <- tempfile("paper_settle_cal_")
  dir.create(tmp_dir, recursive = TRUE)
  ledger_path  <- file.path(tmp_dir, "live_kprop_paper_ledger_2026-07-16.parquet")
  summary_path <- file.path(tmp_dir, "live_kprop_daily_settlement.parquet")

  init_df <- tibble(
    game_pk        = c(2001L, 2001L),
    game_date      = rep(as.Date("2026-07-16"), 2L),
    sp_mlbam       = c(601L, 602L),
    inning         = c(3L, 4L),
    strike         = c(4.5, 5.5),
    side           = c("NO", "NO"),
    contracts      = c(10L, 10L),
    stake_usd      = c(4.60, 5.20),
    p_model        = c(0.20, 0.80),
    pn_whiff_p_cum = c(0.14, NA_real_)
  )
  write_parquet(init_df, ledger_path)

  mock_http <- function(url) {
    list(
      gameData = list(status = list(abstractGameState = "Final")),
      liveData = list(boxscore = list(teams = list(
        home = list(players = list(
          ID601 = list(person = list(id = 601L), stats = list(pitching = list(strikeOuts = 4L)))
        )),
        away = list(players = list(
          ID602 = list(person = list(id = 602L), stats = list(pitching = list(strikeOuts = 7L)))
        ))
      )))
    )
  }

  res <- settle_paper_ledger(ledger_path, summary_path = summary_path, http_get = mock_http)
  d <- read_parquet(summary_path)
  # y_out = (0, 1), p_model = (0.20, 0.80) -> LogLoss = -log(0.80), Brier = 0.04
  expect_equal(d$settled_logloss[1], -log(0.80), tolerance = 1e-9)
  expect_equal(d$settled_brier[1], 0.04, tolerance = 1e-9)
  expect_equal(d$pn_shadow_coverage[1], 0.50, tolerance = 1e-9)
})

test_that("postponed, cancelled and suspended games are never settled even though MLB marks them Final", {
  for (detail in c("Postponed", "Cancelled", "Suspended: Rain")) {
    mock <- function(url) list(
      gameData = list(status = list(abstractGameState = "Final", detailedState = detail)),
      liveData = list(boxscore = list(teams = list(home = list(players = list(
        ID601 = list(person = list(id = 601L), stats = list(pitching = list(strikeOuts = 2L)))
      )))))
    )
    expect_false(fetch_mlb_game_final_so(3001L, http_get = mock)$is_final, info = detail)
  }
})

test_that("orders on postponed/cancelled games settle at Kalshi's own final result", {
  d <- tempfile("paper_"); dir.create(d)
  ledger_path <- file.path(d, "live_kprop_paper_ledger_2026-07-01.parquet")
  summary_path <- file.path(d, "live_kprop_daily_settlement.parquet")
  write_parquet(tibble(
    game_pk = c(4001L, 4001L, 4002L, 4003L), game_date = as.Date("2026-07-01"),
    sp_mlbam = c(601L, 601L, 602L, 603L), strike = c(5, 6, 4, 5), side = c("NO", "YES", "NO", "NO"),
    contracts = c(10L, 4L, 5L, 8L), stake_usd = c(6.0, 2.0, 3.5, 5.0),
    ticker = c("KXMLBKS-A-5", "KXMLBKS-A-6", "KXMLBKS-B-4", "KXMLBKS-C-5")
  ), ledger_path)
  market <- list(`KXMLBKS-A-5` = list(status = "finalized", result = "scalar", settlement_value_dollars = "0.3500"),
                 `KXMLBKS-A-6` = list(status = "finalized", result = "scalar", settlement_value_dollars = "0.2000"),
                 `KXMLBKS-B-4` = list(status = "finalized", result = "no"),
                 `KXMLBKS-C-5` = list(status = "closed", result = ""))
  mock <- function(url) {
    if (grepl("kalshi", url)) return(list(market = market[[sub(".*/markets/", "", url)]]))
    list(gameData = list(status = list(abstractGameState = "Final",
                                       detailedState = if (grepl("/4003/", url)) "Cancelled" else "Postponed")))
  }
  res <- settle_paper_ledger(ledger_path, summary_path = summary_path, http_get = mock)
  o <- res$orders
  # Scalar 0.35: NO pays 0.65 x 10 - 6.00; YES pays 0.20 x 4 - 2.00. No binary outcome.
  expect_equal(o$pnl_usd[1:2], c(0.50, -1.20), tolerance = 1e-9)
  expect_true(all(is.na(o$y_out[1:2])))
  expect_equal(o$settle_source[1:3], c("kalshi_scalar", "kalshi_scalar", "kalshi_no"))
  # Plain "no" result: NO wins 1.00 x 5 - 3.50.
  expect_equal(o$pnl_usd[3], 1.50, tolerance = 1e-9); expect_equal(o$y_out[3], 0L); expect_true(o$won[3])
  # Market not finalized yet: still pending.
  expect_true(is.na(o$pnl_usd[4]))
  expect_equal(c(res$n_settled, res$n_pending), c(3L, 1L))
  s <- read_parquet(summary_path)
  expect_equal(s$settled_pnl_usd, 0.80, tolerance = 1e-9)
  expect_equal(c(s$n_settled, s$n_pending), c(3L, 1L))

  # Second run settles nothing twice.
  market$`KXMLBKS-C-5` <- list(status = "finalized", result = "yes")
  res2 <- settle_paper_ledger(ledger_path, summary_path = summary_path, http_get = mock)
  expect_equal(res2$orders$pnl_usd[1:3], o$pnl_usd[1:3])
  expect_equal(res2$orders$pnl_usd[4], -5.0, tolerance = 1e-9)
})

test_that("a ledger without tickers keeps unplayed-game orders pending with a warning", {
  d <- tempfile("paper_"); dir.create(d)
  lp <- file.path(d, "live_kprop_paper_ledger_2026-07-02.parquet")
  write_parquet(tibble(game_pk = 5001L, game_date = as.Date("2026-07-02"), sp_mlbam = 701L, strike = 5,
                       side = "NO", contracts = 3L, stake_usd = 2.0), lp)
  mock <- function(url) list(gameData = list(status = list(abstractGameState = "Final", detailedState = "Postponed")))
  expect_warning(res <- settle_paper_ledger(lp, http_get = mock), "no `ticker` column")
  expect_equal(res$n_pending, 1L)
})

test_that("settle_paper_ledger settles KXMLBOUTS ledgers via outs and inningsPitched fallback and records settled_contracts", {
  expect_equal(parse_ip_to_outs("5.2"), 17L)
  expect_equal(parse_ip_to_outs("6.0"), 18L)
  expect_true(is.na(parse_ip_to_outs("5.3")))

  d <- tempfile("outs_settle_"); dir.create(d, recursive = TRUE)
  lp <- file.path(d, "live_outs_paper_ledger_2027-04-10.parquet")
  sp <- file.path(d, "live_outs_daily_settlement.parquet")

  # SP 801 has explicit outs=17 (strike 16.5 -> YES wins)
  # SP 802 has only inningsPitched="4.1" -> 13 outs (strike 14.5 -> NO wins)
  write_parquet(tibble(
    game_pk   = c(6001L, 6001L),
    game_date = rep(as.Date("2027-04-10"), 2L),
    sp_mlbam  = c(801L, 802L),
    strike    = c(16.5, 14.5),
    side      = c("YES", "NO"),
    contracts = c(10L, 12L),
    stake_usd = c(5.0, 6.0),
    prop_type = c("outs", "outs")
  ), lp)

  mock <- function(url) {
    list(
      gameData = list(status = list(abstractGameState = "Final", detailedState = "Final")),
      liveData = list(boxscore = list(teams = list(
        home = list(players = list(
          ID801 = list(person = list(id = 801L), stats = list(pitching = list(strikeOuts = 6L, outs = 17L)))
        )),
        away = list(players = list(
          ID802 = list(person = list(id = 802L), stats = list(pitching = list(strikeOuts = 3L, inningsPitched = "4.1")))
        ))
      )))
    )
  }

  res <- settle_paper_ledger(lp, summary_path = sp, http_get = mock)
  expect_equal(res$n_settled, 2L)
  expect_equal(res$orders$actual_outs, c(17L, 13L))
  expect_equal(res$orders$y_out, c(1L, 0L))
  expect_equal(res$orders$won, c(TRUE, TRUE))
  expect_equal(res$orders$pnl_usd, c(5.0, 6.0), tolerance = 1e-9)

  sm <- read_parquet(sp)
  expect_equal(sm$settled_contracts[1], 22L)
  expect_equal(sm$settled_pnl_usd[1], 11.0, tolerance = 1e-9)
})
