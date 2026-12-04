suppressPackageStartupMessages({
  library(testthat)
  library(tibble)
})

source(file.path(Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr"), "R/live_kprop_paper_trader.R"))

test_that("ADR-045 and ADR-021 guardrails fail fast on invalid params", {
  expect_error(parse_cli_args(c("--kelly", "0.25")), "RISK GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--cap", "0.05")),   "RISK GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--max-daily-risk", "0.80")), "RISK GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--min-vol-20m", "-1")), "Invalid --min-vol-20m")
  expect_error(parse_cli_args(c("--out-dir", "data/gold")), "ADR-021 GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--out-dir", "site/figures")), "ADR-021 GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--out-dir", "/tmp/leak")), "ADR-021 GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--mode", "invalid")), "Invalid --mode")
  expect_error(parse_cli_args(c("--tier", "T9")),      "Invalid --tier")
  cfg <- parse_cli_args(c("--mode", "replay", "--tier", "T5", "--kelly", "0.02", "--cap", "0.005"))
  expect_equal(cfg$max_spread, 0.06)
  expect_equal(cfg$min_edge,   0.05)
})

test_that("score_and_select_orders deduplicates to 1 best-edge strike and uses unrounded unit screening fee", {
  cfg <- parse_cli_args(c("--tier", "T5", "--slippage-c", "1"))
  q <- tibble(
    game_pk   = c(100L, 100L, 100L),
    game_date = as.Date(rep("2026-07-02", 3)),
    sp_mlbam  = c(555L, 555L, 555L),
    inning    = c(3L, 3L, 3L),
    strike    = c(4.5, 5.5, 6.5),
    p_model   = c(0.75, 0.62, 0.20),
    yes_bid   = c(0.55, 0.45, 0.25),
    yes_ask   = c(0.60, 0.50, 0.30),
    vol_20m   = c(5, 5, 5),
    y_out     = c(1L, 1L, 0L)
  )
  sel <- score_and_select_orders(q, cfg)
  expect_equal(nrow(sel), 1L)
  expect_equal(sel$strike, 4.5)
  expect_equal(sel$side, "YES")
  expected_fee <- mlbr::kalshi_taker_fee(0.61, multiplier = 0.5, contracts = 1L, round_up = FALSE)
  expect_equal(sel$cost_unit_est, 0.61 + expected_fee, tolerance = 1e-10)
})

test_that("size_and_settle_paper_orders enforces causal max-daily-risk cap and exact order-level fee", {
  cfg <- parse_cli_args(c("--kelly", "0.02", "--cap", "0.005", "--max-daily-risk", "0.006", "--bankroll", "10000"))
  ord <- tibble(
    game_pk       = c(1L, 2L),
    game_date     = as.Date(c("2026-07-02", "2026-07-02")),
    ts_chk        = c(1000, 2000),
    sp_mlbam      = c(10L, 20L),
    inning        = c(3L, 3L),
    side          = c("YES", "YES"),
    p_side        = c(0.90, 0.90),
    p_eff_side    = c(0.50, 0.50),
    cost_unit_est = c(0.50875, 0.50875),
    y_out         = c(1L, 1L)
  )
  res <- size_and_settle_paper_orders(ord, cfg)
  # Trade 1 takes ~$50 (0.50% cap), leaving only $10 under 0.60% ($60) daily risk cap -> Trade 2 halted causally
  expect_lte(res$orders$stake_usd[1], 50.0 + 1e-6)
  expect_equal(
    res$orders$order_fee[1],
    mlbr::kalshi_taker_fee(0.50, multiplier = 0.5, contracts = res$orders$contracts[1], round_up = TRUE),
    tolerance = 1e-10
  )
  expect_true(res$orders$halted_cap[2])
  expect_equal(res$orders$contracts[2], 0L)
})

test_that("end-to-end historical replay is strictly causal and starter-only on Locked Test 2026-07-01..2026-07-05", {
  cfg <- parse_cli_args(c("--mode", "replay", "--start-date", "2026-07-01", "--end-date", "2026-07-05",
                          "--tier", "T5", "--kelly", "0.02", "--cap", "0.005", "--slippage-c", "1"))
  res <- run_historical_replay(cfg)
  expect_lt(res$train_max_date, as.Date("2026-07-01"))
  # Starter-only pre-July 1 checkpoints (~11,263, NOT ~12,726 with relievers)
  expect_lt(res$n_train_rows, 11600L)
  expect_gt(nrow(res$orders), 10L)
  expect_true(all(res$orders$stake_usd <= res$orders$sod_bankroll * 0.005 + 1e-6))
})
