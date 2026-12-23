#!/usr/bin/env Rscript
# Unit tests for decoupled multi-venue market adapter (R/market_adapter.R)

suppressPackageStartupMessages({
  library(testthat)
  library(tibble)
})

adapter_path <- if (file.exists("R/market_adapter.R")) "R/market_adapter.R" else "../R/market_adapter.R"
source(adapter_path)

test_that("Fee schedules work across Kalshi, Polymarket, Pinnacle, and Betfair", {
  expect_equal(mlbr_venue_fee("kalshi", 0.50, fee_mult = 0.5), 0.01, tolerance = 1e-9)
  expect_equal(mlbr_venue_fee("polymarket", 0.50), 0.0, tolerance = 1e-9)
  expect_equal(mlbr_venue_fee("pinnacle", 0.50), 0.0, tolerance = 1e-9)
  expect_equal(mlbr_venue_fee("betfair", 0.50, p_true = 0.60, commission_rate = 0.02), 0.006, tolerance = 1e-9)
})

test_that("Adapter fails fast on multi-venue vectors, invalid prices, outcomes, and qty", {
  expect_error(mlbr_venue_fee(c("kalshi", "betfair"), c(0.5, 0.5)))
  expect_error(mlbr_venue_fee("kalshi", c(0.0, 0.5)))
  expect_error(mlbr_venue_settle("kalshi", 1.05, 1L))
  expect_error(mlbr_venue_settle("kalshi", 0.50, 2L))
  expect_error(mlbr_venue_settle("kalshi", 0.50, 1L, qty = -1))
})

test_that("Settlement semantics distinguish Kalshi upfront fee vs Betfair win-only commission", {
  s_k <- mlbr_venue_settle("kalshi", c(0.50, 0.50), c(1L, 0L), qty = 10, fee_mult = 0.5)
  expect_equal(s_k$pnl, c(4.90, -5.10), tolerance = 1e-9)

  s_bf <- mlbr_venue_settle("betfair", c(0.50, 0.50), c(1L, 0L), qty = 10, commission_rate = 0.02)
  expect_equal(s_bf$pnl, c(4.90, -5.00), tolerance = 1e-9)
})

test_that("Decimal and American odds converters map cleanly into canonical [0, 1] quotes", {
  dc <- mlbr_decimal_to_canonical(1.95, 1.95)
  expect_equal(dc$yes_ask, 1 / 1.95, tolerance = 1e-9)
  expect_equal(dc$yes_mid, 0.50, tolerance = 1e-9)
  expect_true(dc$overround > 0.02 && dc$overround < 0.03)

  dc_arb <- mlbr_decimal_to_canonical(2.10, 2.10)
  expect_true(dc_arb$yes_bid <= dc_arb$yes_ask && dc_arb$overround < 0)

  expect_equal(mlbr_american_to_prob(-110), 110 / 210, tolerance = 1e-9)
  expect_equal(mlbr_american_to_prob(+150), 100 / 250, tolerance = 1e-9)
})

test_that("Canonical validation and ADR-021 public column stripping work", {
  sample_df <- tibble(
    venue = "pinnacle", market_type = "total", game_pk = 1L,
    official_date = as.Date("2026-07-15"), t_first_pitch = 1784156400,
    side = "over", line = 8.5, contract_id = "PIN-1-O8.5", outcome = 1L,
    open_bid = 0.48, open_ask = 0.51, open_mid = 0.495, open_spread = 0.03,
    close_bid = 0.49, close_ask = 0.51, close_mid = 0.50, close_spread = 0.02,
    entry_px = 0.52, med_close_spread = 0.01
  )
  expect_true(mlbr_validate_canonical_markets(sample_df))
  pub_df <- mlbr_strip_public_market_cols(sample_df)
  expect_false(any(c("contract_id", "open_bid", "open_ask", "close_mid", "open_spread", "entry_px") %in% names(pub_df)))
  expect_true(all(c("venue", "market_type", "game_pk", "line", "outcome", "med_close_spread") %in% names(pub_df)))
})
