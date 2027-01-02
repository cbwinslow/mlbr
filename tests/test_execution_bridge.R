library(testthat)

source(file.path(if (file.exists("R/execution_bridge.R")) "." else "..", "R/execution_bridge.R"))

test_that("R execution bridge runs health check and dry-run IOC order submission end-to-end", {
  lake <- tempfile("mlbr_exec_bridge_")
  dir.create(file.path(lake, "data/paper_trading"), recursive = TRUE)

  hlth <- check_kalshi_execution_health(mode = "dry-run", lake_root = lake)
  expect_equal(hlth$status, "OK")
  expect_equal(hlth$venue, "kalshi")
  expect_equal(hlth$mode, "dry-run")
  expect_equal(hlth$limits$max_contracts, 25L)

  intent <- build_kalshi_order_intent(
    client_order_id   = "r-bridge-001",
    series_ticker     = "KXMLBKS",
    ticker            = "KXMLBKS-27APR101305BOSNYY-COLE-6",
    side              = "NO",
    count             = 10L,
    limit_price_cents = 46L,
    best_quote_cents  = 45L,
    expected_fee_usd  = 0.09,
    sod_bankroll_usd  = 10000.0
  )
  res <- submit_kalshi_order_intent(intent, mode = "dry-run", lake_root = lake)
  expect_equal(res$status, "dry_run_simulated")
  expect_equal(res$client_order_id, "r-bridge-001")
  expect_equal(res$requested_count, 10L)

  # Audit log must be written inside data/paper_trading/
  audit_files <- list.files(file.path(lake, "data/paper_trading"), pattern = "^execution_audit_.*\\.jsonl$")
  expect_gte(length(audit_files), 1L)
})

test_that("R execution bridge fails fast on ADR-090 depth breach and unlatched live mode", {
  lake <- tempfile("mlbr_exec_bridge_err_")
  dir.create(file.path(lake, "data/paper_trading"), recursive = TRUE)

  bad_depth <- build_kalshi_order_intent(
    client_order_id   = "r-bridge-bad-depth",
    series_ticker     = "KXMLBKS",
    ticker            = "KXMLBKS-27APR101305BOSNYY-COLE-6",
    side              = "NO",
    count             = 30L, # > Q_max = 25
    limit_price_cents = 46L,
    best_quote_cents  = 45L,
    sod_bankroll_usd  = 10000.0
  )
  expect_error(
    submit_kalshi_order_intent(bad_depth, mode = "dry-run", lake_root = lake),
    "ADR-090"
  )

  expect_error(
    submit_kalshi_order_intent(bad_depth, mode = "invalid_mode", lake_root = lake),
    "Invalid mode"
  )

  # Strict scalar/integer validation rejects non-integer floats & booleans
  expect_error(
    build_kalshi_order_intent("cid", "KXMLBKS", "KXMLBKS-1", "NO", 10.9, 46L, 45L),
    "exact integer scalar"
  )
  expect_error(
    build_kalshi_order_intent("cid", "KXMLBKS", "KXMLBKS-1", "NO", TRUE, 46L, 45L),
    "exact integer scalar"
  )
})
