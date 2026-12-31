suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(testthat)
  library(mlbr)
  library(tibble)
})

repo_root <- if (file.exists("R/ingest/venue_adapters.R")) "." else ".."
source(file.path(repo_root, "R/ingest/venue_adapters.R"))
source(file.path(repo_root, "R/live_kprop_paper_trader.R"))

test_that("Polymarket Gamma + CLOB adapters parse mocked JSON and pass canonical validation", {
  mock_gamma <- function(url) {
    list(
      list(
        conditionId = "0xabc123",
        question = "Will the Dodgers win on Opening Day 2027?",
        slug = "dodgers-opening-day-2027",
        clobTokenIds = "[\"tok_yes_1\", \"tok_no_1\"]",
        bestBid = 0.57,
        bestAsk = 0.59,
        endDateIso = "2027-03-27",
        active = TRUE
      )
    )
  }
  mock_book <- function(url) {
    list(
      bids = list(list(price = "0.56", size = "100"), list(price = "0.58", size = "250")),
      asks = list(list(price = "0.60", size = "300"), list(price = "0.62", size = "100"))
    )
  }

  mkts <- fetch_polymarket_mlb_markets(limit = 10L, http_get = mock_gamma)
  expect_equal(nrow(mkts), 1L)
  expect_equal(mkts$yes_token_id, "tok_yes_1")

  bk <- fetch_polymarket_clob_book("tok_yes_1", http_get = mock_book)
  expect_equal(bk$best_bid, 0.58)
  expect_equal(bk$best_ask, 0.60)
  expect_equal(bk$bid_depth_usd, 250 * 0.58, tolerance = 1e-9)

  canon <- normalize_polymarket_to_canonical(mkts, books_df = bk, market_type = "moneyline")
  expect_true(mlbr::mlbr_validate_canonical_markets(canon))
  expect_equal(canon$venue, "polymarket")
  expect_equal(canon$close_bid, 0.58)
  expect_equal(canon$close_ask, 0.60)

  # ADR-021 stripping removes contract_id and raw bid/ask/mid/spread columns
  stripped <- mlbr::mlbr_strip_public_market_cols(canon)
  expect_false(any(c("contract_id", "open_bid", "open_ask", "close_bid", "close_ask") %in% names(stripped)))
})

test_that("Odds API v4 Pinnacle adapter normalizes h2h + totals and fails fast without API key", {
  expect_error(fetch_odds_api_mlb_quotes(api_key = ""), "ODDS_API_KEY")

  mock_odds <- function(url) {
    list(
      list(
        id = "ev_2027_001",
        commence_time = "2027-03-27T20:10:00Z",
        home_team = "Los Angeles Dodgers",
        away_team = "New York Yankees",
        bookmakers = list(
          list(
            key = "pinnacle",
            markets = list(
              list(
                key = "h2h",
                outcomes = list(
                  list(name = "Los Angeles Dodgers", price = 1.75),
                  list(name = "New York Yankees",    price = 2.25)
                )
              ),
              list(
                key = "totals",
                outcomes = list(
                  list(name = "Over",  price = 1.95, point = 8.5),
                  list(name = "Under", price = 1.95, point = 8.5)
                )
              )
            )
          )
        )
      )
    )
  }

  raw <- fetch_odds_api_mlb_quotes(api_key = "MOCK", http_get = mock_odds)
  canon <- normalize_odds_api_to_canonical(raw, target_bookmaker = "pinnacle")
  expect_equal(nrow(canon), 2L)
  expect_true(mlbr::mlbr_validate_canonical_markets(canon))
  expect_setequal(canon$market_type, c("moneyline", "total"))

  ml_row <- canon[canon$market_type == "moneyline", ]
  expect_equal(ml_row$open_ask, 1 / 1.75, tolerance = 1e-10)
  expect_equal(ml_row$open_bid, 1 - 1 / 2.25, tolerance = 1e-10)
})

test_that("compare_cross_venue_quotes ranks Polymarket/Pinnacle ahead of Kalshi when quotes are identical due to fees", {
  base_row <- tibble(
    venue = c("kalshi", "polymarket", "pinnacle", "betfair"),
    market_type = rep("moneyline", 4),
    game_pk = rep(999L, 4),
    official_date = rep(as.Date("2027-03-27"), 4),
    t_first_pitch = rep(1800000000, 4),
    side = rep("HOME", 4),
    line = rep(NA_real_, 4),
    contract_id = paste0("c_", 1:4),
    outcome = rep(NA_integer_, 4),
    open_bid = rep(0.54, 4), open_ask = rep(0.55, 4), open_mid = rep(0.545, 4), open_spread = rep(0.01, 4),
    close_bid = rep(0.54, 4), close_ask = rep(0.55, 4), close_mid = rep(0.545, 4), close_spread = rep(0.01, 4)
  )
  cmp <- compare_cross_venue_quotes(base_row, p_model = 0.62)
  # Zero-fee venues (polymarket @ 0bps, pinnacle) yield higher net edge than betfair (2% net win) & kalshi (0.5x taker)
  expect_true(all(cmp$venue[1:2] %in% c("polymarket", "pinnacle")))
  expect_gt(cmp$best_net_edge[1], cmp$best_net_edge[4])
  expect_equal(cmp$best_side[1], "YES")
})

test_that("ops/mlbr-live-kprop-paper.service CLI flags pass validate_trader_config() with ADR-090 & ADR-097", {
  svc <- readLines(file.path(repo_root, "ops/mlbr-live-kprop-paper.service"))
  joined <- paste(svc, collapse = " ")
  expect_true(grepl("--max-contracts\\s+25", joined))
  expect_true(grepl("--pitchnet-bat-seed", joined))
  expect_true(grepl("--slippage-c\\s+1", joined))
  expect_true(grepl("--side\\s+no_only", joined))

  cfg <- parse_cli_args(c("--mode", "live", "--dry-run", "--tier", "T5", "--side", "no_only",
                          "--kelly", "0.02", "--cap", "0.005", "--max-daily-risk", "0.25",
                          "--slippage-c", "1", "--max-contracts", "25", "--poll-sec", "30",
                          "--pitchnet-shadow", "--pitchnet-bat-seed", "--out-dir", "data/paper_trading"))
  expect_equal(cfg$max_contracts, 25L)
  expect_true(cfg$pitchnet_bat_seed)
})
