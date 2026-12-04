test_that("kalshi_passive_limits enforces 1c grid, YES/NO symmetry & non-crossing", {
  # Wide spread: bid=0.40, ask=0.46 -> mid=0.43
  res <- kalshi_passive_limits(c(0.40, 0.40), c(0.46, 0.46), c("YES", "NO"))
  expect_equal(res$l1_c, c(40L, 54L))
  expect_equal(res$l2_c, c(43L, 57L))
  expect_equal(res$l3_c, c(44L, 58L))
  expect_equal(res$l4_c, c(46L, 60L))
  expect_equal(res$s1_yes_c, c(40L, 46L))
  expect_equal(res$s2_yes_c, c(43L, 43L))
  expect_equal(res$s3_yes_c, c(44L, 42L))

  # 1-cent tight spread: bid=0.44, ask=0.45 -> all passive tiers clamp strictly non-crossing
  tight <- kalshi_passive_limits(c(0.44, 0.44), c(0.45, 0.45), c("YES", "NO"))
  expect_equal(tight$l1_c, c(44L, 55L))
  expect_equal(tight$l2_c, c(44L, 55L))
  expect_equal(tight$l3_c, c(44L, 55L))
  expect_equal(tight$l4_c, c(45L, 56L))
})

test_that("kalshi_passive_limits fails fast on invalid quotes or sides", {
  expect_error(kalshi_passive_limits(0.50, 0.45, "YES"), "0.01 <= bid <= ask <= 0.99")
  expect_error(kalshi_passive_limits(0.40, 0.45, "MAYBE"), "YES.*NO")
  expect_error(kalshi_passive_limits(c(0.40, 0.41), 0.45, "YES"), "equal length")
})

test_that("kalshi_clv_summary computes exact fill rate, CLV, AS gap, and ROI", {
  dates <- as.Date("2026-07-01") + rep(0:9, each = 2)
  side  <- rep(c("YES", "NO"), 10)
  lim   <- rep(0.50, 20)
  q_in  <- rep(0.50, 20)
  # Filled orders move against us (-2c), unfilled orders move in our favor (+6c)
  filled <- rep(c(TRUE, FALSE), 10)
  q_cl  <- ifelse(filled,
                  ifelse(side == "YES", 0.48, 0.52),
                  ifelse(side == "YES", 0.56, 0.44))
  settle <- ifelse(side == "YES", 1.0, 0.0)

  s <- kalshi_clv_summary(side, lim, q_in, q_cl, settle, dates, filled, n_boot = 100L, seed = 42L)
  expect_equal(s$n_orders, 20L)
  expect_equal(s$n_filled, 10L)
  expect_equal(s$fill_rate_pct, 50.0)
  expect_equal(s$clv_filled_c, -2.0, tolerance = 1e-8)
  expect_equal(s$clv_unfilled_c, 6.0, tolerance = 1e-8)
  expect_equal(s$as_gap_mid_c, -8.0, tolerance = 1e-8)
  expect_true(is.finite(s$roi_filled_lo_pct) && is.finite(s$roi_filled_hi_pct))
})

test_that("assert_pit_causal blocks post-horizon leakage and passes clean frames", {
  # Morning open (t0 - 12h): forbids lineup, catcher, umpire, outcomes
  expect_true(assert_pit_causal(c("prior_exp_so", "opp_team_k_causal", "dyn_csw"), horizon_hours = 12))
  expect_error(assert_pit_causal(c("prior_exp_so", "opp_lineup_k"), horizon_hours = 12), "opp_lineup_k")
  expect_error(assert_pit_causal(c("prior_exp_so", "cat_csaa_1k"), horizon_hours = 12), "cat_csaa_1k")
  expect_error(assert_pit_causal(c("prior_exp_so", "ump_k_eb"), horizon_hours = 12), "ump_k_eb")

  # Post-lineup (t0 - 3h): allows lineup & catcher, still forbids umpire & outcomes
  expect_true(assert_pit_causal(c("prior_exp_so", "opp_lineup_k", "cat_csaa_1k"), horizon_hours = 3))
  expect_error(assert_pit_causal(c("opp_lineup_k", "ump_k_eb"), horizon_hours = 3), "ump_k_eb")

  # Closing line (t0 - 0.5h): allows lineup, catcher, umpire, forbids outcomes
  expect_true(assert_pit_causal(c("opp_lineup_k", "cat_csaa_1k", "ump_k_eb"), horizon_hours = 0.5))
  expect_error(assert_pit_causal(c("opp_lineup_k", "actual_so"), horizon_hours = 0.5), "actual_so")
})

test_that("kalshi_clv_summary handles factor game_date with zero-fill days and rejects NA", {
  dates_f <- factor(as.character(as.Date("2026-07-01") + rep(0:9, each = 2)))
  side    <- rep(c("YES", "NO"), 10)
  lim     <- rep(0.50, 20)
  q_in    <- rep(0.50, 20)
  # Day 1 has zero fills; Days 2..10 have fills
  filled  <- c(FALSE, FALSE, rep(TRUE, 18))
  q_cl    <- ifelse(side == "YES", 0.52, 0.48)
  settle  <- ifelse(side == "YES", 1.0, 0.0)

  s <- kalshi_clv_summary(side, lim, q_in, q_cl, settle, dates_f, filled, n_boot = 100L, seed = 42L)
  expect_true(is.finite(s$clv_filled_c) && is.finite(s$roi_filled_pct))
  expect_true(is.finite(s$clv_filled_lo_c) && is.finite(s$roi_filled_lo_pct))
  expect_equal(s$n_filled, 18L)

  dates_na <- as.Date("2026-07-01") + rep(0:9, each = 2)
  dates_na[1] <- NA
  expect_error(kalshi_clv_summary(side, lim, q_in, q_cl, settle, dates_na, filled), "must not contain NA")
})

test_that("kalshi_candle_snapshot extracts exact multi-horizon snapshots on synthetic parquet", {
  td <- tempfile("candles_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  t0 <- 1775050000
  df <- data.frame(
    ticker = rep("KXMLBTOTAL-TEST-8", 4),
    ts = as.character(c(t0 - 44000, t0 - 43500, t0 - 2500, t0 - 2000)),
    yes_bid_close_dollars = c("0.44", "0.45", "", ""),
    yes_ask_close_dollars = c("0.48", "0.49", "", ""),
    yes_bid_close         = c("", "", "0.50", "0.51"),
    yes_ask_close         = c("", "", "0.52", "0.53"),
    stringsAsFactors = FALSE
  )
  arrow::write_parquet(df, file.path(td, "part-0.parquet"))

  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  gate <- data.frame(ticker = "KXMLBTOTAL-TEST-8", t0_ep = t0)
  out <- kalshi_candle_snapshot(con, td, gate, horizons_hours = c("12h" = 12, "05h" = 0.5))
  expect_equal(nrow(out), 1L)
  expect_equal(out$ts_12h, t0 - 43500)
  expect_equal(out$bid_12h, 0.45)
  expect_equal(out$ask_12h, 0.49)
  expect_equal(out$ts_05h, t0 - 2000)
  expect_equal(out$bid_05h, 0.51)
  expect_equal(out$ask_05h, 0.53)
})

test_that("kalshi_candle_snapshot rejects unsafe SQL horizon names and duplicates", {
  td <- tempfile("candles_guard_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  gate <- data.frame(ticker = "T1", t0_ep = 1775050000)
  expect_error(kalshi_candle_snapshot(con, td, gate, c("0.5h" = 0.5)), "SQL-safe")
  expect_error(kalshi_candle_snapshot(con, td, gate, c("t0-12h" = 12)), "SQL-safe")
  expect_error(kalshi_candle_snapshot(con, td, gate, c("h12" = 12, "h12" = 6)), "unique SQL-safe")
  expect_error(pitcher_name_crosswalk(con, min_season = NA_integer_), "single non-NA integer")
})
