library(testthat)
library(tibble)
library(arrow)
library(jsonlite)

source(file.path(if (file.exists("R/analyze_live_l1_ticks.R")) "." else "..", "R/analyze_live_l1_ticks.R"))

test_that("resolve_l1_out_path enforces ADR-021 confinement including symlinked data/paper_trading", {
  lake <- tempfile("mlbr_l1_lake_")
  dir.create(file.path(lake, "data/paper_trading"), recursive = TRUE)
  dir.create(file.path(lake, "site"), recursive = TRUE)

  expect_error(resolve_l1_out_path("site/gate.json", lake), "ADR-021 VIOLATION")
  sym_b <- file.path(lake, "data/paper_trading/broken_l1")
  file.symlink(file.path(lake, "site/missing"), sym_b)
  expect_error(resolve_l1_out_path("data/paper_trading/broken_l1/gate.json", lake), "ADR-021 VIOLATION")

  # Symlinked data/paper_trading itself must be rejected
  lake2 <- tempfile("mlbr_l1_sym_")
  dir.create(file.path(lake2, "data"), recursive = TRUE)
  outside <- tempfile("mlbr_l1_out_")
  dir.create(outside, recursive = TRUE)
  file.symlink(outside, file.path(lake2, "data/paper_trading"))
  expect_error(resolve_l1_out_path("data/paper_trading/gate.json", lake2), "ADR-021 VIOLATION")

  ok <- resolve_l1_out_path("data/paper_trading/sub/exp092_gate_report_latest.json", lake)
  expect_true(endsWith(ok, "data/paper_trading/sub/exp092_gate_report_latest.json"))
})

test_that("analyze_live_l1_ticks handles full denominators, pitcher-scoped repricing, negative lags, and all gate verdicts", {
  lake <- tempfile("mlbr_l1_gate_")
  dir.create(file.path(lake, "data/paper_trading"), recursive = TRUE)

  # Empty ticks -> INSUFFICIENT_DATA (and 0-row pitch_tbl must not crash)
  r_empty <- analyze_live_l1_ticks(lake_root = lake, min_pitches = 10L, min_ticks = 10L)
  expect_equal(r_empty$verdict, "INSUFFICIENT_DATA")
  expect_equal(evaluate_spring_training_gate(tibble(), tibble(), min_pitches = 10L, min_ticks = 10L)$verdict, "INSUFFICIENT_DATA")

  kdir <- file.path(lake, "data/raw/markets_history/kalshi/live_l1_ticks/kalshi_l1/date=2027-02-20")
  pdir <- file.path(lake, "data/raw/markets_history/kalshi/live_l1_ticks/mlb_pitches/date=2027-02-20")
  dir.create(kdir, recursive = TRUE)
  dir.create(pdir, recursive = TRUE)

  t0_ms <- as.numeric(as.POSIXct("2027-02-20 18:00:00", tz = "UTC")) * 1000.0
  # Cole ticker has pre-t0 baseline at t0_ms (mid=0.50) and reprices at t0_ms+4000ms (mid=0.54).
  # Unrelated Sale ticker moves at t0_ms+1000ms — must NOT contaminate Cole's repricing lag!
  k_cole <- tibble(
    recv_ts_utc_ms     = t0_ms + seq(-2000, 17000, by = 1000),
    rtt_ms             = rep(45.0, 20L),
    http_clock_skew_ms = rep(12.0, 20L),
    ntp_synced         = rep(TRUE, 20L),
    series             = rep("KXMLBKS", 20L),
    ticker             = rep("KXMLBKS-27FEB201305BOSNYY-COLE-5", 20L),
    yes_bid            = c(rep(0.48, 6L), rep(0.52, 14L)), # index 7 is t0_ms + 4000ms
    yes_ask            = c(rep(0.52, 6L), rep(0.56, 14L)),
    yes_bid_size       = rep(40.0, 20L),
    yes_ask_size       = rep(35.0, 20L),
    spread             = rep(0.04, 20L)
  )
  k_sale <- k_cole |>
    mutate(
      ticker  = "KXMLBKS-27FEB201305BOSNYY-SALE-5",
      yes_bid = c(rep(0.48, 3L), rep(0.55, 17L)), # moves at +1s (unrelated pitcher!)
      yes_ask = c(rep(0.52, 3L), rep(0.59, 17L))
    )
  # Same pitcher (Cole) on a DIFFERENT game date (27FEB25) moving at +1s must NOT contaminate 27FEB20!
  k_cole_other_date <- k_cole |>
    mutate(
      ticker  = "KXMLBKS-27FEB251305BOSNYY-COLE-5",
      yes_bid = c(rep(0.48, 3L), rep(0.56, 17L)),
      yes_ask = c(rep(0.52, 3L), rep(0.60, 17L))
    )
  k_df <- bind_rows(k_cole, k_sale, k_cole_other_date)

  p_df <- tibble(
    first_seen_ts_utc_ms = t0_ms + seq(4000, 23000, by = 1000),
    game_pk              = rep(900001L, 20L),
    pitcher_name         = rep("Gerrit Cole", 20L),
    pitch_end_epoch_ms   = t0_ms + seq(0, 19000, by = 1000),
    feed_lag_sec         = rep(4.0, 20L),
    ntp_synced           = rep(TRUE, 20L),
    is_strikeout_event   = c(TRUE, rep(FALSE, 19L))
  )
  arrow::write_parquet(k_df, file.path(kdir, "k1.parquet"))
  arrow::write_parquet(p_df, file.path(pdir, "p1.parquet"))

  r_ok <- analyze_live_l1_ticks(
    lake_root = lake,
    out_json  = "data/paper_trading/sub/exp092_gate_report_latest.json",
    min_pitches = 10L, min_ticks = 10L
  )
  expect_equal(r_ok$verdict, "LIVE_READY")
  expect_equal(r_ok$repricing$p50_reprice_lag_sec, 4.0, tolerance = 1e-9) # Cole's 4s, NOT Sale's 1s!
  expect_true(file.exists(file.path(lake, "data/paper_trading/sub/exp092_gate_report_latest.json")))

  # One-sided NA book on 60% of ticks must count as 0 depth -> HOLD_DEPTH (no NA survivorship bias!)
  k_na_book <- k_df
  k_na_book$yes_ask_size[seq_len(ceiling(0.60 * nrow(k_na_book)))] <- NA_real_
  arrow::write_parquet(k_na_book, file.path(kdir, "k1.parquet"))
  expect_equal(analyze_live_l1_ticks(lake_root = lake, min_pitches = 10L, min_ticks = 10L)$verdict, "HOLD_DEPTH")

  # Unverified NA NTP on 20% of ticks must count as FALSE -> HOLD_CLOCK
  k_na_ntp <- k_df
  k_na_ntp$ntp_synced[seq_len(ceiling(0.20 * nrow(k_na_ntp)))] <- NA
  arrow::write_parquet(k_na_ntp, file.path(kdir, "k1.parquet"))
  expect_equal(analyze_live_l1_ticks(lake_root = lake, min_pitches = 10L, min_ticks = 10L)$verdict, "HOLD_CLOCK")

  # Physically impossible negative feed_lag_sec (-5s) must trigger HOLD_CLOCK
  arrow::write_parquet(k_df, file.path(kdir, "k1.parquet"))
  p_neg <- p_df; p_neg$feed_lag_sec[1] <- -5.0
  arrow::write_parquet(p_neg, file.path(pdir, "p1.parquet"))
  expect_equal(analyze_live_l1_ticks(lake_root = lake, min_pitches = 10L, min_ticks = 10L)$verdict, "HOLD_CLOCK")

  # High feed lag -> HOLD_LATENCY
  p_slow <- p_df; p_slow$feed_lag_sec <- rep(25.0, 20L)
  arrow::write_parquet(p_slow, file.path(pdir, "p1.parquet"))
  expect_equal(analyze_live_l1_ticks(lake_root = lake, min_pitches = 10L, min_ticks = 10L)$verdict, "HOLD_LATENCY")
})

test_that("format_kalshi_et_date_token and post-midnight West Coast game matching work across UTC/ET midnight", {
  # 2027-04-16 04:15:00 UTC is 2027-04-16 00:15:00 EDT (post-midnight ET for a 2027-04-15 22:10 EDT West Coast game)
  t_post_mid <- as.numeric(as.POSIXct("2027-04-16 04:15:00", tz = "UTC")) * 1000.0
  # 2027-04-16 02:30:00 UTC is 2027-04-15 22:30:00 EDT (UTC date rolled, ET still Apr 15)
  t_late_et  <- as.numeric(as.POSIXct("2027-04-16 02:30:00", tz = "UTC")) * 1000.0
  expect_equal(format_kalshi_et_date_token(c(t_late_et, t_post_mid, NA_real_, Inf, NaN)),
               c("27APR15", "27APR16", "", "", ""))
  expect_equal(format_kalshi_et_date_token(numeric(0)), character(0))

  k_west <- tibble(
    recv_ts_utc_ms = t_post_mid + c(-2000, 0, 3000, 5000),
    series         = rep("KXMLBKS", 4L),
    ticker         = rep("KXMLBKS-27APR152210SDPLAD-SNELL-6", 4L),
    yes_bid        = c(0.48, 0.48, 0.52, 0.52),
    yes_ask        = c(0.52, 0.52, 0.56, 0.56)
  )
  # Case A: game_date column present (2027-04-15) -> matches -27APR15 at +3.0s
  p_with_gd <- tibble(
    game_date          = "2027-04-15",
    pitcher_name       = "Blake Snell",
    pitch_end_epoch_ms = t_post_mid,
    is_strikeout_event = TRUE
  )
  rep_a <- compute_repricing_latency(p_with_gd, k_west, series_filter = "KXMLBKS")
  expect_equal(rep_a$n_matched_events, 1L)
  expect_equal(rep_a$p50_reprice_lag_sec, 3.0, tolerance = 1e-9)

  # Case B: game_date absent, post-midnight ET (00:15 EDT < 06:00) -> prior-day fallback still matches -27APR15!
  p_no_gd <- p_with_gd |> select(-game_date)
  rep_b <- compute_repricing_latency(p_no_gd, k_west, series_filter = "KXMLBKS")
  expect_equal(rep_b$n_matched_events, 1L)
  expect_equal(rep_b$p50_reprice_lag_sec, 3.0, tolerance = 1e-9)
})
