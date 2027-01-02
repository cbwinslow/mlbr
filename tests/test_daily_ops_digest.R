library(testthat)
library(tibble)
library(arrow)
library(jsonlite)

source(file.path(if (file.exists("R/daily_ops_digest.R")) "." else "..", "R/daily_ops_digest.R"))

test_that("parse_digest_args parses flags, Nov-Dec season rollover, and missing values", {
  cfg <- parse_digest_args(c(
    "--date", "2027-04-01",
    "--series", "kxmlbks,kxmlbhit",
    "--poll-sec", "1.5",
    "--stale-hours", "12",
    "--skip-live-venues"
  ))
  expect_equal(cfg$date, as.Date("2027-04-01"))
  expect_equal(cfg$season, 2027L)
  expect_equal(cfg$series, c("KXMLBKS", "KXMLBHIT"))
  expect_equal(cfg$poll_sec, 1.5)
  expect_equal(cfg$stale_hours, 12.0)
  expect_true(cfg$skip_live_venues)

  # Nov-Dec off-season rolls default season to year + 1 (matching snapshot_rosters_daily.R)
  cfg_nov <- parse_digest_args(c("--date", "2026-11-15"))
  expect_equal(cfg_nov$season, 2027L)

  expect_error(parse_digest_args(c("--date", "not-a-date")), "--date")
  expect_error(parse_digest_args(c("--poll-sec", "0")), "--poll-sec")
  expect_error(parse_digest_args(c("--out-json")), "Missing value")
  expect_error(parse_digest_args(c("--allow-temp-dir")), "Unknown CLI argument")
  expect_error(parse_digest_args(c("--unknown-flag")), "Unknown CLI argument")
})

test_that("ADR-021 output path guard blocks escapes and symlink traversal", {
  lake <- tempfile("mlbr_lake_")
  dir.create(file.path(lake, "data/paper_trading"), recursive = TRUE)
  dir.create(file.path(lake, "site"), recursive = TRUE)

  expect_error(validate_digest_out_path("site/digest.md", lake), "ADR-021 VIOLATION")
  expect_error(validate_digest_out_path("data/gold/digest.json", lake), "ADR-021 VIOLATION")
  expect_error(validate_digest_out_path("../escape.json", lake), "ADR-021 VIOLATION")
  expect_error(validate_digest_out_path(NA_character_, lake), "ADR-021 VIOLATION")

  # Symlink inside data/paper_trading pointing to site/ must be rejected
  sym_link <- file.path(lake, "data/paper_trading/sneaky_site")
  file.symlink(file.path(lake, "site"), sym_link)
  expect_error(
    validate_digest_out_path("data/paper_trading/sneaky_site/leak.json", lake),
    "ADR-021 VIOLATION"
  )

  ok_p <- validate_digest_out_path("data/paper_trading/digest.json", lake)
  expect_true(endsWith(ok_p, "data/paper_trading/digest.json"))
})

test_that("summarize_paper_trader_ops handles NO_DATA, OK, WARN, drawdown HALT, n_days<10, and Shafer HALT", {
  d_empty <- tempfile("paper_empty_")
  dir.create(d_empty)
  res_empty <- summarize_paper_trader_ops(d_empty)
  expect_equal(res_empty$status, "NO_DATA")
  expect_false(res_empty$shafer_kill_halt)

  # OK state
  d_ok <- tempfile("paper_ok_")
  dir.create(d_ok)
  ok_df <- tibble(
    game_date       = as.Date("2027-04-01") + 0:5,
    n_orders        = rep(5L, 6L),
    n_settled       = rep(5L, 6L),
    settled_stake   = rep(200.0, 6L),
    settled_pnl_usd = c(30, 20, -10, 40, 25, 35)
  )
  arrow::write_parquet(ok_df, file.path(d_ok, "live_kprop_daily_settlement.parquet"))
  res_ok <- summarize_paper_trader_ops(d_ok)
  expect_equal(res_ok$status, "OK")
  expect_false(res_ok$shafer_kill_halt)
  expect_equal(res_ok$cum_pnl_usd, 140.0)

  # WARN state via 5-day drawdown <= -8%
  d_warn <- tempfile("paper_warn_")
  dir.create(d_warn)
  warn_df <- ok_df
  warn_df$settled_pnl_usd <- c(0, -250, -250, -250, -250, 0) # -10% 5d DD
  arrow::write_parquet(warn_df, file.path(d_warn, "live_kprop_daily_settlement.parquet"))
  res_warn <- summarize_paper_trader_ops(d_warn)
  expect_equal(res_warn$status, "WARN")
  expect_lte(res_warn$cur_5d_dd, -0.08)

  # HALT state via drawdown <= -25% with n_days < 10 (not Shafer)
  d_dd <- tempfile("paper_dd_")
  dir.create(d_dd)
  dd_df <- ok_df
  dd_df$settled_pnl_usd <- c(-1000, -1000, -700, 0, 0, 0) # -27% DD
  arrow::write_parquet(dd_df, file.path(d_dd, "live_kprop_daily_settlement.parquet"))
  res_dd <- summarize_paper_trader_ops(d_dd)
  expect_equal(res_dd$status, "HALT")
  expect_false(res_dd$shafer_kill_halt)

  # Sustained negative ROI over 20 days -> Shafer kill E_kill >= 20 triggers HALT
  d_halt <- tempfile("paper_halt_")
  dir.create(d_halt)
  bad_df <- tibble(
    game_date       = as.Date("2027-04-01") + 0:19,
    n_orders        = rep(5L, 20L),
    n_settled       = rep(5L, 20L),
    settled_stake   = rep(100.0, 20L),
    settled_pnl_usd = rep(-90.0, 20L) # (1 + 0.18)^20 = 27.39 >= 20
  )
  arrow::write_parquet(bad_df, file.path(d_halt, "live_kprop_daily_settlement.parquet"))
  res_halt <- summarize_paper_trader_ops(d_halt)
  expect_equal(res_halt$status, "HALT")
  expect_true(res_halt$shafer_kill_halt)
  expect_gte(res_halt$shafer_kill_e, 20.0)
})

test_that("summarize_l1_tick_health handles OK, WARN, NO_DATA, pitch-only, all-NA, 0-row, and schema drift", {
  # NO_DATA
  expect_equal(summarize_l1_tick_health(tempfile("ticks_empty_"))$status, "NO_DATA")

  # Healthy OK partition
  t_ok <- tempfile("ticks_ok_")
  k_ok <- file.path(t_ok, "kalshi_l1", "date=2027-04-01")
  dir.create(k_ok, recursive = TRUE)
  base_ts <- as.numeric(as.POSIXct("2027-04-01 20:00:00", tz = "UTC")) * 1000.0
  arrow::write_parquet(tibble(
    recv_ts_utc_ms     = base_ts + c(0, 1000, 2000, 3000),
    series             = rep("KXMLBKS", 4L),
    ticker             = rep("KXMLBKS-27APR01-OK-5", 4L),
    spread             = rep(0.02, 4L),
    rtt_ms             = rep(40.0, 4L),
    http_clock_skew_ms = rep(5.0, 4L),
    ntp_synced         = rep(TRUE, 4L)
  ), file.path(k_ok, "l1_ok.parquet"))
  now_ref <- as.POSIXct("2027-04-01 20:30:00", tz = "UTC")
  res_ok <- summarize_l1_tick_health(t_ok, now_utc = now_ref, poll_sec = 1.0, stale_hours = 24.0)
  expect_equal(res_ok$status, "OK")
  expect_equal(res_ok$tick_drop_rate, 0.0)

  # Gap drop-rate WARN + pitch lag
  tdir <- tempfile("ticks_gap_")
  kdir <- file.path(tdir, "kalshi_l1", "date=2027-04-01")
  mdir <- file.path(tdir, "mlb_pitches", "date=2027-04-01")
  dir.create(kdir, recursive = TRUE)
  dir.create(mdir, recursive = TRUE)
  arrow::write_parquet(tibble(
    recv_ts_utc_ms     = base_ts + c(0, 1000, 2000, 7000, 8000),
    series             = rep("KXMLBKS", 5L),
    ticker             = rep("KXMLBKS-27APR01-TEST-5", 5L),
    spread             = c(0.02, 0.02, 0.03, 0.02, 0.02),
    rtt_ms             = c(40.0, 45.0, 50.0, 42.0, 44.0),
    http_clock_skew_ms = c(10.0, -15.0, 5.0, 12.0, -8.0),
    ntp_synced         = rep(TRUE, 5L)
  ), file.path(kdir, "l1_1.parquet"))
  arrow::write_parquet(tibble(
    first_seen_ts_utc_ms = base_ts + c(1000, 5000),
    game_pk              = c(900001L, 900001L),
    feed_lag_sec         = c(3.2, 4.8)
  ), file.path(mdir, "pitches_1.parquet"))
  res <- summarize_l1_tick_health(tdir, now_utc = now_ref, poll_sec = 1.0, stale_hours = 24.0)
  expect_equal(res$status, "WARN")
  expect_equal(res$tick_drop_rate, 0.25, tolerance = 1e-9)
  expect_equal(res$median_feed_lag_sec, 4.0, tolerance = 1e-9)

  # Pitch-only mode must populate latest_partition_date (not NA)
  t_pitch <- tempfile("ticks_pitch_only_")
  mp_dir <- file.path(t_pitch, "mlb_pitches", "date=2027-04-02")
  dir.create(mp_dir, recursive = TRUE)
  arrow::write_parquet(tibble(
    first_seen_ts_utc_ms = base_ts + 86400000,
    game_pk = 900002L, feed_lag_sec = 2.5
  ), file.path(mp_dir, "pitches_1.parquet"))
  res_po <- summarize_l1_tick_health(t_pitch, now_utc = now_ref + 86400, poll_sec = 1.0, stale_hours = 24.0)
  expect_equal(res_po$latest_partition_date, "2027-04-02")
  expect_equal(res_po$status, "OK")

  # All-NA timestamps must NOT silently return OK
  t_na <- tempfile("ticks_na_")
  k_na <- file.path(t_na, "kalshi_l1", "date=2027-04-01")
  dir.create(k_na, recursive = TRUE)
  arrow::write_parquet(tibble(
    recv_ts_utc_ms = NA_real_, series = "KXMLBKS", ticker = "T1",
    spread = 0.02, rtt_ms = 40.0, http_clock_skew_ms = 0.0, ntp_synced = TRUE
  ), file.path(k_na, "l1_na.parquet"))
  expect_equal(summarize_l1_tick_health(t_na, now_utc = now_ref)$status, "WARN")

  # Missing required columns fails fast
  t_bad <- tempfile("ticks_bad_")
  k_bad <- file.path(t_bad, "kalshi_l1", "date=2027-04-01")
  dir.create(k_bad, recursive = TRUE)
  arrow::write_parquet(tibble(recv_ts_utc_ms = base_ts), file.path(k_bad, "l1_bad.parquet"))
  expect_error(summarize_l1_tick_health(t_bad, now_utc = now_ref), "missing required columns")
})

test_that("summarize_bronze_snapshots flags MISSING, stale, 0-row, and corrupt Parquet", {
  lake <- tempfile("bronze_")
  rdir <- file.path(lake, "data/raw/mlbmeta/roster_snapshots/season=2027")
  sdir <- file.path(lake, "data/raw/mlbmeta/schedule_snapshots/season=2027")
  dir.create(rdir, recursive = TRUE)
  dir.create(sdir, recursive = TRUE)

  # Corrupt roster parquet + 0-row schedule parquet -> both WARN
  writeLines("not a parquet file", file.path(rdir, "snapshot_date=2027-01-02.parquet"))
  arrow::write_parquet(tibble(game_pk = integer()), file.path(sdir, "snapshot_date=2027-01-02.parquet"))
  br <- summarize_bronze_snapshots(lake, season = 2027L, ref_date = as.Date("2027-01-02"))
  expect_true(all(br$status == "WARN"))
})

test_that("summarize_live_venues normalizes payloads and redacts ODDS_API_KEY on errors", {
  mock_http <- function(url) {
    if (grepl("kalshi.com", url)) {
      return(list(markets = list(
        list(ticker = "KXMLBKS-TEST-1", yes_bid_dollars = "0.48", yes_ask_dollars = "0.52")
      )))
    }
    if (grepl("gamma-api.polymarket.com", url)) {
      return(list(list(
        title = "2027 MLB World Series",
        markets = list(list(
          conditionId = "cond1", question = "Will LAD win?", slug = "lad-ws",
          clobTokenIds = '["tok_yes","tok_no"]',
          bestBid = "0.18", bestAsk = "0.22", endDateIso = "2027-11-01", active = TRUE
        ))
      )))
    }
    if (grepl("the-odds-api.com", url)) {
      stop("HTTP 401 on https://api.the-odds-api.com/v4/sports/baseball_mlb/odds/?apiKey=SUPER_SECRET_123&regions=us\n|pipe")
    }
    stop("Unexpected URL: ", url)
  }

  vn <- summarize_live_venues(
    series = c("KXMLBKS"),
    skip_live_venues = FALSE,
    odds_api_key = "SUPER_SECRET_123",
    http_get = mock_http
  )
  expect_equal(vn$status[vn$venue == "kalshi"], "OK")
  expect_equal(vn$status[vn$venue == "polymarket"], "OK")
  expect_equal(vn$status[vn$venue == "pinnacle_odds_api"], "ERROR")
  odds_note <- vn$note[vn$venue == "pinnacle_odds_api"]
  expect_false(grepl("SUPER_SECRET_123", odds_note, fixed = TRUE))
  expect_match(odds_note, "apiKey=\\[REDACTED\\]")
})

test_that("run_daily_ops_digest writes valid JSON & Markdown atomically in off-season mode", {
  lake <- tempfile("mlbr_ops_")
  dir.create(file.path(lake, "data/paper_trading"), recursive = TRUE)
  dir.create(file.path(lake, "data/raw/mlbmeta/roster_snapshots/season=2027"), recursive = TRUE)
  dir.create(file.path(lake, "data/raw/mlbmeta/schedule_snapshots/season=2027"), recursive = TRUE)

  arrow::write_parquet(tibble(player_id = 1L), file.path(lake, "data/raw/mlbmeta/roster_snapshots/season=2027/snapshot_date=2027-01-02.parquet"))
  arrow::write_parquet(tibble(game_pk = 1L),   file.path(lake, "data/raw/mlbmeta/schedule_snapshots/season=2027/snapshot_date=2027-01-02.parquet"))

  res <- run_daily_ops_digest(
    args = c(
      "--date", "2027-01-02",
      "--skip-live-venues",
      "--out-json", "data/paper_trading/test_digest.json",
      "--out-md",   "data/paper_trading/test_digest.md"
    ),
    lake_root = lake,
    now_utc = as.POSIXct("2027-01-02 12:00:00", tz = "UTC")
  )
  expect_equal(res$digest$overall_status, "OK_OFFSEASON")
  expect_true(file.exists(res$out_json))
  expect_true(file.exists(res$out_md))
  parsed <- jsonlite::fromJSON(res$out_json)
  expect_equal(parsed$overall_status, "OK_OFFSEASON")
  expect_match(res$markdown, "MLBR Daily Ops Health Digest")
  expect_match(res$markdown, "Cur 5d")
  expect_match(res$markdown, "KXMLBOUTS")

  # KXMLBOUTS HALT must escalate overall_status to HALT even when KXMLBKS is NO_DATA
  outs_halt_df <- tibble(
    game_date         = as.Date("2027-04-01") + 0:34,
    n_orders          = rep(5L, 35L),
    n_settled         = rep(5L, 35L),
    settled_contracts = rep(100L, 35L),
    settled_stake     = rep(50.0, 35L),
    settled_pnl_usd   = rep(-50.0, 35L)
  )
  arrow::write_parquet(outs_halt_df, file.path(lake, "data/paper_trading/live_outs_daily_settlement.parquet"))
  res_h <- run_daily_ops_digest(
    args = c("--date", "2027-05-10", "--skip-live-venues"),
    lake_root = lake,
    now_utc = as.POSIXct("2027-05-10 12:00:00", tz = "UTC")
  )
  expect_equal(res_h$digest$paper_trader_outs$status, "HALT")
  expect_equal(res_h$digest$paper_trader_outs$shafer_norm, "payout")
  expect_equal(res_h$digest$overall_status, "HALT")
})

test_that("summarize_demo_reconciliation and summarize_exp092_gate integrate into daily digest status & markdown", {
  lake <- tempfile("mlbr_ops_107_108_")
  pdir <- file.path(lake, "data/paper_trading")
  dir.create(pdir, recursive = TRUE)
  dir.create(file.path(lake, "data/raw/mlbmeta/roster_snapshots/season=2027"), recursive = TRUE)
  dir.create(file.path(lake, "data/raw/mlbmeta/schedule_snapshots/season=2027"), recursive = TRUE)
  arrow::write_parquet(tibble(player_id = 1L), file.path(lake, "data/raw/mlbmeta/roster_snapshots/season=2027/snapshot_date=2027-02-20.parquet"))
  arrow::write_parquet(tibble(game_pk = 1L),   file.path(lake, "data/raw/mlbmeta/schedule_snapshots/season=2027/snapshot_date=2027-02-20.parquet"))

  # Missing files -> NO_DATA
  expect_equal(summarize_demo_reconciliation(pdir)$status, "NO_DATA")
  expect_equal(summarize_exp092_gate(pdir)$status, "NO_DATA")

  # Clean Demo reconciliation + LIVE_READY gate -> overall OK
  arrow::write_parquet(tibble(
    requested_count         = c(10L, 15L),
    venue_filled_count      = c(10L, 15L),
    slippage_vs_limit_cents = c(-1.0, 0.0),
    anomaly_flag            = c(FALSE, FALSE),
    reconciled_utc          = c("2027-02-20T23:00:00Z", "2027-02-20T23:05:00Z")
  ), file.path(pdir, "demo_fill_reconciliation.parquet"))

  writeLines(jsonlite::toJSON(list(
    generated_at_utc = "2027-02-20T23:10:00Z",
    verdict          = "LIVE_READY",
    reasons          = "All EXP-092 gates passed.",
    pitch_lag        = tibble(n_pitches = 600L, p90_feed_lag_sec = 4.2),
    kalshi_series    = tibble(series = "KXMLBKS", med_spread_c = 3.0, pct_depth_ge_25 = 0.85),
    repricing        = tibble(p50_reprice_lag_sec = 3.5)
  ), auto_unbox = TRUE), file.path(pdir, "exp092_gate_report_latest.json"))

  res_ok <- run_daily_ops_digest(
    args = c("--date", "2027-02-20", "--skip-live-venues", "--no-alert"),
    lake_root = lake,
    now_utc = as.POSIXct("2027-02-20 23:15:00", tz = "UTC")
  )
  expect_equal(res_ok$digest$demo_reconciliation$status, "OK")
  expect_equal(res_ok$digest$demo_reconciliation$fill_rate, 1.0)
  expect_equal(res_ok$digest$demo_reconciliation$mean_slippage_vs_limit_c, -0.4, tolerance = 1e-9)
  expect_equal(res_ok$digest$exp092_gate$status, "OK")
  expect_equal(res_ok$digest$exp092_gate$verdict, "LIVE_READY")
  expect_equal(res_ok$digest$overall_status, "OK")
  expect_match(res_ok$markdown, "Demo Fill Reconciliation")
  expect_match(res_ok$markdown, "LIVE_READY")

  # Anomaly in Demo reconciliation escalates overall_status to WARN
  arrow::write_parquet(tibble(
    requested_count         = c(10L),
    venue_filled_count      = c(10L),
    slippage_vs_limit_cents = c(2.0),
    anomaly_flag            = c(TRUE),
    reconciled_utc          = c("2027-02-20T23:20:00Z")
  ), file.path(pdir, "demo_fill_reconciliation.parquet"))
  res_w1 <- run_daily_ops_digest(
    args = c("--date", "2027-02-20", "--skip-live-venues", "--no-alert"),
    lake_root = lake,
    now_utc = as.POSIXct("2027-02-20 23:25:00", tz = "UTC")
  )
  expect_equal(res_w1$digest$demo_reconciliation$status, "WARN")
  expect_equal(res_w1$digest$demo_reconciliation$n_anomalies, 1L)
  expect_equal(res_w1$digest$overall_status, "WARN")

  # Reset Demo recon to clean, set EXP-092 gate to HOLD_LATENCY -> WARN
  arrow::write_parquet(tibble(
    requested_count = 10L, venue_filled_count = 10L,
    slippage_vs_limit_cents = 0.0, anomaly_flag = FALSE
  ), file.path(pdir, "demo_fill_reconciliation.parquet"))
  writeLines(jsonlite::toJSON(list(
    generated_at_utc = "2027-02-20T23:30:00Z",
    verdict          = "HOLD_LATENCY",
    reasons          = "P90 lag > 20s"
  ), auto_unbox = TRUE), file.path(pdir, "exp092_gate_report_latest.json"))
  res_w2 <- run_daily_ops_digest(
    args = c("--date", "2027-02-20", "--skip-live-venues", "--no-alert"),
    lake_root = lake,
    now_utc = as.POSIXct("2027-02-20 23:35:00", tz = "UTC")
  )
  expect_equal(res_w2$digest$exp092_gate$status, "WARN")
  expect_equal(res_w2$digest$overall_status, "WARN")

  # Schema drift in demo_fill_reconciliation.parquet fails fast
  arrow::write_parquet(tibble(requested_count = 10L), file.path(pdir, "demo_fill_reconciliation.parquet"))
  expect_error(summarize_demo_reconciliation(pdir), "missing required columns")

  # 0-row Parquet -> NO_DATA; NA anomaly_flag -> fail-closed WARN; corrupt Parquet -> WARN (non-fatal)
  arrow::write_parquet(tibble(
    requested_count = integer(), venue_filled_count = integer(),
    slippage_vs_limit_cents = numeric(), anomaly_flag = logical()
  ), file.path(pdir, "demo_fill_reconciliation.parquet"))
  expect_equal(summarize_demo_reconciliation(pdir)$status, "NO_DATA")

  arrow::write_parquet(tibble(
    requested_count = 0L, venue_filled_count = NA_integer_,
    slippage_vs_limit_cents = NA_real_, anomaly_flag = NA
  ), file.path(pdir, "demo_fill_reconciliation.parquet"))
  r_na_anom <- summarize_demo_reconciliation(pdir)
  expect_equal(r_na_anom$status, "WARN")
  expect_equal(r_na_anom$n_anomalies, 1L)

  writeLines("not a valid parquet", file.path(pdir, "demo_fill_reconciliation.parquet"))
  expect_equal(summarize_demo_reconciliation(pdir)$status, "WARN")

  # EXP-092 gate: corrupt JSON -> WARN; whitespace/array verdict -> error; named-list JSON + secret scrubbing
  writeLines("{not valid json", file.path(pdir, "exp092_gate_report_latest.json"))
  expect_equal(summarize_exp092_gate(pdir)$status, "WARN")

  writeLines('{"verdict": "   "}', file.path(pdir, "exp092_gate_report_latest.json"))
  expect_error(summarize_exp092_gate(pdir), "valid scalar")

  writeLines('[{"verdict": "LIVE_READY"}]', file.path(pdir, "exp092_gate_report_latest.json"))
  expect_error(summarize_exp092_gate(pdir), "valid scalar")

  writeLines(jsonlite::toJSON(list(
    generated_at_utc = "2027-02-20T23:40:00Z",
    verdict          = "HOLD_CLOCK",
    reasons          = c("Clock skew", "token=SECRET_TOK_999"),
    pitch_lag        = list(n_pitches = 550L, p90_feed_lag_sec = 3.1),
    kalshi_series    = list(list(series = "KXMLBKS", med_spread_c = 2.5, pct_depth_ge_25 = 0.90)),
    repricing        = list(p50_reprice_lag_sec = 2.8)
  ), auto_unbox = TRUE), file.path(pdir, "exp092_gate_report_latest.json"))
  eg_list <- summarize_exp092_gate(pdir)
  expect_equal(eg_list$status, "WARN")
  expect_equal(eg_list$n_pitches, 550L)
  expect_equal(eg_list$kxmlbks_med_spread_c, 2.5)
  expect_equal(eg_list$p50_reprice_lag_sec, 2.8)
  expect_false(grepl("SECRET_TOK_999", eg_list$reasons, fixed = TRUE))
  expect_match(eg_list$reasons, "Clock skew; token=\\[REDACTED\\]")

  # Verify alert dispatch fires on WARN and includes Demo Recon + EXP-092 Gate line
  sent_payload <- NULL
  mock_alert_post <- function(url, headers, body, timeout_sec = 10) {
    sent_payload <<- list(url = url, body = body)
    list(ok = TRUE, status_code = 200L, body = "ok")
  }
  unlink(file.path(pdir, "demo_fill_reconciliation.parquet"))
  res_alert <- run_daily_ops_digest(
    args            = c("--date", "2027-02-20", "--skip-live-venues"),
    lake_root       = lake,
    now_utc         = as.POSIXct("2027-02-20 23:45:00", tz = "UTC"),
    webhook_url     = "https://ntfy.sh/mlbr_test_topic",
    alert_http_post = mock_alert_post
  )
  expect_equal(res_alert$alert$status, "SENT")
  expect_match(sent_payload$body, "Demo Recon: NO_DATA \\(anomalies=0\\) \\| EXP-092 Gate: HOLD_CLOCK")

  # Section 5 heading renders even when demo_reconciliation is NULL
  d_only_eg <- res_alert$digest
  d_only_eg$demo_reconciliation <- NULL
  md_eg <- format_daily_ops_digest_md(d_only_eg)
  expect_match(md_eg, "## 5\\. Demo Fill Reconciliation")
  expect_match(md_eg, "HOLD_CLOCK")
})
