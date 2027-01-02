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

test_that("live_kprop_paper_trader CLI enforces --max-runtime-sec and --exec-mode and dispatches dry-run orders", {
  source(file.path(if (file.exists("R/live_kprop_paper_trader.R")) "." else "..", "R/live_kprop_paper_trader.R"))

  cfg <- parse_cli_args(c("--mode", "live", "--max-runtime-sec", "45000", "--exec-mode", "dry-run"))
  expect_equal(cfg$max_runtime_sec, 45000)
  expect_equal(cfg$exec_mode, "dry-run")

  expect_error(parse_cli_args(c("--mode", "live", "--exec-mode", "live")), "ADR-092")
  expect_error(parse_cli_args(c("--mode", "live", "--exec-mode", "demo", "--ignore-circuit-breaker")), "ADR-085")
  expect_error(parse_cli_args(c("--mode", "live", "--max-runtime-sec", "0")), "--max-runtime-sec")
  expect_error(parse_cli_args(c("--mode", "live", "--max-runtime-sec", "45000s")), "--max-runtime-sec")

  lake <- tempfile("mlbr_kprop_disp_")
  dir.create(file.path(lake, "data/paper_trading"), recursive = TRUE)
  ord_df <- tibble::tibble(
    game_pk    = c(800001L, 800002L),
    sp_mlbam   = c(543037L, 543038L),
    inning     = c(3L, 4L),
    ticker     = c("KXMLBKS-27APR101305BOSNYY-COLE-6", "KXMLBKS-27APR101305BOSNYY-SALE-5"),
    side       = c("NO", "NO"),
    yes_bid    = c(0.55, 0.996), # 2nd row tests 0c clamping -> best_q = 1c, lim_p <= 2c
    yes_ask    = c(0.58, 0.999),
    p_eff_side = c(0.46, 0.014),
    contracts  = c(10L, 10L),
    order_fee  = c(0.09, 0.01),
    stake_usd  = c(4.69, 0.15)
  )
  res_df <- dispatch_kprop_orders_to_adapter(ord_df, cfg, lake = lake)
  expect_equal(res_df$exec_mode, c("dry-run", "dry-run"))
  expect_equal(res_df$exec_status, c("dry_run_simulated", "dry_run_simulated"))
  expect_match(res_df$exec_order_id[1], "^dryrun-kxmlbks-800001-543037-i3-no$")
})
