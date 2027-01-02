#!/usr/bin/env Rscript
# ==============================================================================
# MLBR Unified Daily Ops Health & Multi-Venue Digest (EXP-101 / CLO-370)
# ==============================================================================
# Strictly read-only operational health monitor for the 2027 live trading stack:
#   1. Paper-trader settlement PnL, drawdown & ADR-085 Shafer martingale E-value
#      (reuses compute_paper_health() from R/report_paper_trading.R; halt at E_kill >= 20).
#   2. Live L1 tick logger Parquet freshness, NTP/clock skew, and inter-poll drop rate
#      (reads data/raw/markets_history/kalshi/live_l1_ticks/ written by log_live_l1_ticks.py).
#   3. Bronze MLB 40-man roster & schedule snapshot freshness.
#   4. Live cross-venue spread snapshot (Kalshi public REST vs Polymarket Gamma/CLOB
#      vs Odds API/Pinnacle via R/ingest/venue_adapters.R).
#
# Invariants:
#   - Zero live order submission; strictly public read-only endpoints.
#   - ADR-021: Optional JSON/Markdown exports are path-guarded (with symlink
#     resolution) to gitignored data/paper_trading/ and contain strictly
#     aggregate metrics (no raw quotes, no API keys in error telemetry).
#   - Fail-fast on malformed schemas or invalid CLI flags.
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tibble)
  library(jsonlite)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

scrub_secrets <- function(msg) {
  s <- as.character(msg %||% "")
  s <- gsub("(apiKey|api_key|token|secret|password)=[^&[:space:]\"']+", "\\1=[REDACTED]", s, ignore.case = TRUE)
  s <- gsub("(Bearer|Authorization)[[:space:]]+[A-Za-z0-9._\\-]+", "\\1 [REDACTED]", s, ignore.case = TRUE)
  s
}

default_mlb_season <- function(d) {
  d <- as.Date(d)
  yr <- as.integer(format(d, "%Y"))
  mo <- as.integer(format(d, "%m"))
  if (mo >= 11L) yr + 1L else yr
}

resolve_repo_file <- function(rel_path) {
  if (file.exists(rel_path)) return(rel_path)
  up <- file.path("..", rel_path)
  if (file.exists(up)) return(up)
  lake <- Sys.getenv("MLBR_LAKE_ROOT", "")
  if (nzchar(lake) && file.exists(file.path(lake, rel_path))) {
    return(file.path(lake, rel_path))
  }
  stop(sprintf("Could not locate required repo file: %s", rel_path), call. = FALSE)
}

# Source shared health & venue adapter helpers without triggering their CLI blocks
if (!exists("compute_paper_health", mode = "function")) {
  source(resolve_repo_file("R/report_paper_trading.R"), local = FALSE)
}
if (!exists("fetch_polymarket_mlb_markets", mode = "function")) {
  source(resolve_repo_file("R/ingest/venue_adapters.R"), local = FALSE)
}
if (!exists("send_ops_alert", mode = "function")) {
  source(resolve_repo_file("R/ops_alert.R"), local = FALSE)
}

parse_digest_args <- function(args) {
  today_et <- as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d"))
  cfg <- list(
    date             = today_et,
    season           = default_mlb_season(today_et),
    paper_dir        = "data/paper_trading",
    ticks_dir        = "data/raw/markets_history/kalshi/live_l1_ticks",
    series           = c("KXMLBKS", "KXMLBOUTS", "KXMLBHIT", "KXMLBHR", "KXMLBF5TOTAL", "KXMLBGAME"),
    poll_sec         = 1.0,
    stale_hours      = 24.0,
    skip_live_venues = FALSE,
    alert_always     = FALSE,
    no_alert         = FALSE,
    out_json         = NULL,
    out_md           = NULL
  )
  require_val <- function(flag, idx) {
    if (idx >= length(args) || is.na(args[idx + 1L]) || !nzchar(args[idx + 1L])) {
      stop(sprintf("Missing value for CLI argument: %s", flag), call. = FALSE)
    }
    args[idx + 1L]
  }
  season_explicit <- FALSE
  i <- 1L
  while (i <= length(args)) {
    a <- args[i]
    if (a == "--date") {
      val <- require_val(a, i)
      cfg$date <- as.Date(val, format = "%Y-%m-%d")
      if (is.na(cfg$date)) stop("--date must be YYYY-MM-DD.", call. = FALSE)
      if (!season_explicit) cfg$season <- default_mlb_season(cfg$date)
      i <- i + 2L
    } else if (a == "--season") {
      cfg$season <- suppressWarnings(as.integer(require_val(a, i)))
      season_explicit <- TRUE
      i <- i + 2L
    } else if (a == "--paper-dir") {
      cfg$paper_dir <- require_val(a, i); i <- i + 2L
    } else if (a == "--ticks-dir") {
      cfg$ticks_dir <- require_val(a, i); i <- i + 2L
    } else if (a == "--series") {
      val <- require_val(a, i)
      cfg$series <- toupper(trimws(strsplit(val, ",", fixed = TRUE)[[1]]))
      cfg$series <- cfg$series[nzchar(cfg$series)]
      i <- i + 2L
    } else if (a == "--poll-sec") {
      cfg$poll_sec <- suppressWarnings(as.numeric(require_val(a, i))); i <- i + 2L
    } else if (a == "--stale-hours") {
      cfg$stale_hours <- suppressWarnings(as.numeric(require_val(a, i))); i <- i + 2L
    } else if (a == "--skip-live-venues") {
      cfg$skip_live_venues <- TRUE; i <- i + 1L
    } else if (a == "--alert-always") {
      cfg$alert_always <- TRUE; i <- i + 1L
    } else if (a == "--no-alert") {
      cfg$no_alert <- TRUE; i <- i + 1L
    } else if (a == "--out-json") {
      cfg$out_json <- require_val(a, i); i <- i + 2L
    } else if (a == "--out-md") {
      cfg$out_md <- require_val(a, i); i <- i + 2L
    } else {
      stop(sprintf("Unknown CLI argument: %s", a), call. = FALSE)
    }
  }
  validate_digest_config(cfg)
}

resolve_with_existing_ancestor <- function(path) {
  cur <- path
  tail_parts <- character(0L)
  while (!file.exists(cur) && dirname(cur) != cur) {
    lnk <- suppressWarnings(Sys.readlink(cur))
    if (!is.na(lnk) && nzchar(lnk)) {
      stop(sprintf("ADR-021 VIOLATION: broken symlink in output path (%s -> %s)", cur, lnk), call. = FALSE)
    }
    tail_parts <- c(basename(cur), tail_parts)
    cur <- dirname(cur)
  }
  base_real <- normalizePath(cur, winslash = "/", mustWork = TRUE)
  if (length(tail_parts) == 0L) return(base_real)
  do.call(file.path, as.list(c(base_real, tail_parts)))
}

validate_digest_out_path <- function(path, lake_root) {
  if (is.null(path)) return(NULL)
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("ADR-021 VIOLATION: output path must be a non-empty character scalar.", call. = FALSE)
  }
  norm_input <- gsub("\\\\", "/", path)
  if (grepl("(^|/)\\.\\.(/|$)", norm_input)) {
    stop(sprintf("ADR-021 VIOLATION: output path cannot traverse parent directories: %s", path), call. = FALSE)
  }
  allowed_raw <- file.path(lake_root, "data/paper_trading")
  if (!dir.exists(allowed_raw)) {
    dir.create(allowed_raw, recursive = TRUE, showWarnings = FALSE)
  }
  allowed <- normalizePath(allowed_raw, winslash = "/", mustWork = TRUE)

  cand <- if (grepl("^(/|[A-Za-z]:)", norm_input)) {
    norm_input
  } else {
    file.path(lake_root, norm_input)
  }
  full_out <- resolve_with_existing_ancestor(cand)
  if (!startsWith(full_out, paste0(allowed, "/"))) {
    stop(sprintf("ADR-021 VIOLATION: digest export must live inside %s (got %s)", allowed, full_out), call. = FALSE)
  }
  full_out
}

validate_digest_config <- function(cfg) {
  if (is.na(cfg$date)) stop("Invalid --date.", call. = FALSE)
  if (is.na(cfg$season) || cfg$season < 2020L || cfg$season > 2100L) {
    stop("Invalid --season.", call. = FALSE)
  }
  if (length(cfg$series) == 0L) stop("--series must specify at least one series.", call. = FALSE)
  if (!is.finite(cfg$poll_sec) || cfg$poll_sec <= 0) stop("--poll-sec must be > 0.", call. = FALSE)
  if (!is.finite(cfg$stale_hours) || cfg$stale_hours <= 0) stop("--stale-hours must be > 0.", call. = FALSE)
  cfg
}

# ------------------------------------------------------------------------------
# 1. Paper-Trader Health & ADR-085 Shafer Martingale Summary
# ------------------------------------------------------------------------------

summarize_paper_trader_ops <- function(paper_dir,
                                       bankroll_init = 10000.0,
                                       e_kill_halt = 20.0,
                                       settle_filename = "live_kprop_daily_settlement.parquet",
                                       ledger_prefix = "live_kprop_paper_ledger_") {
  settle_path <- file.path(paper_dir, settle_filename)
  led_pat <- paste0("^", ledger_prefix, "\\d{4}-\\d{2}-\\d{2}\\.parquet$")
  ledgers <- if (dir.exists(paper_dir)) {
    sort(list.files(paper_dir, pattern = led_pat, full.names = TRUE))
  } else {
    character(0L)
  }
  latest_ledger_date <- if (length(ledgers) > 0L) {
    sub(paste0("^", ledger_prefix, "(\\d{4}-\\d{2}-\\d{2})\\.parquet$"), "\\1", basename(tail(ledgers, 1L)))
  } else {
    NA_character_
  }

  if (!file.exists(settle_path)) {
    return(tibble(
      status                 = "NO_DATA",
      n_days                 = 0L,
      n_settled_orders       = 0L,
      n_ledger_files         = length(ledgers),
      latest_ledger_date     = latest_ledger_date,
      total_stake_usd        = 0.0,
      cum_pnl_usd            = 0.0,
      cum_roi                = NA_real_,
      end_bankroll           = bankroll_init,
      cur_dd                 = 0.0,
      max_dd                 = 0.0,
      cur_5d_dd              = 0.0,
      worst_5d_dd            = 0.0,
      ann_sharpe             = NA_real_,
      avg_depth_cap_rate     = NA_real_,
      avg_logloss            = NA_real_,
      avg_brier              = NA_real_,
      avg_pn_shadow_coverage = NA_real_,
      shafer_e_val           = 1.0,
      shafer_kill_e          = 1.0,
      shafer_norm            = "none",
      shafer_kill_halt       = FALSE
    ))
  }

  h <- compute_paper_health(
    arrow::read_parquet(settle_path),
    bankroll_init = bankroll_init,
    e_kill_halt   = e_kill_halt
  )

  tibble(
    status                 = h$circuit_status,
    n_days                 = as.integer(h$n_days),
    n_settled_orders       = as.integer(h$n_settled_orders),
    n_ledger_files         = length(ledgers),
    latest_ledger_date     = latest_ledger_date,
    total_stake_usd        = as.numeric(h$total_stake_usd),
    cum_pnl_usd            = as.numeric(h$cum_pnl_usd),
    cum_roi                = as.numeric(h$cum_roi),
    end_bankroll           = as.numeric(h$end_bankroll),
    cur_dd                 = as.numeric(h$cur_dd),
    max_dd                 = as.numeric(h$max_dd),
    cur_5d_dd              = as.numeric(h$cur_5d_dd),
    worst_5d_dd            = as.numeric(h$worst_5d_dd),
    ann_sharpe             = as.numeric(h$ann_sharpe),
    avg_depth_cap_rate     = as.numeric(h$avg_depth_cap_rate),
    avg_logloss            = as.numeric(h$avg_logloss),
    avg_brier              = as.numeric(h$avg_brier),
    avg_pn_shadow_coverage = as.numeric(h$avg_pn_shadow_coverage),
    shafer_e_val           = as.numeric(h$shafer_e_val),
    shafer_kill_e          = as.numeric(h$shafer_kill_e),
    shafer_norm            = as.character(h$shafer_norm %||% "unknown"),
    shafer_kill_halt       = isTRUE(h$n_days >= 10L && !is.na(h$shafer_kill_e) && h$shafer_kill_e >= e_kill_halt)
  )
}

# ------------------------------------------------------------------------------
# 2. Live L1 Tick Logger Parquet Freshness & Drop-Rate Summary (EXP-092)
# ------------------------------------------------------------------------------

summarize_l1_tick_health <- function(ticks_dir,
                                     now_utc = Sys.time(),
                                     poll_sec = 1.0,
                                     stale_hours = 24.0) {
  k_root <- file.path(ticks_dir, "kalshi_l1")
  m_root <- file.path(ticks_dir, "mlb_pitches")

  list_latest_part <- function(root_dir) {
    if (!dir.exists(root_dir)) return(list(date = NA_character_, files = character(0L)))
    parts <- list.dirs(root_dir, full.names = TRUE, recursive = FALSE)
    parts <- parts[grepl("^date=\\d{4}-\\d{2}-\\d{2}$", basename(parts))]
    if (length(parts) == 0L) return(list(date = NA_character_, files = character(0L)))
    dates <- sub("^date=", "", basename(parts))
    idx <- which.max(as.Date(dates))
    files <- sort(list.files(parts[idx], pattern = "\\.parquet$", full.names = TRUE))
    list(date = dates[idx], files = files)
  }

  k_part <- list_latest_part(k_root)
  m_part <- list_latest_part(m_root)

  if (length(k_part$files) == 0L && length(m_part$files) == 0L) {
    return(tibble(
      status                 = "NO_DATA",
      latest_partition_date  = NA_character_,
      n_kalshi_files         = 0L,
      n_kalshi_rows          = 0L,
      n_series               = 0L,
      n_tickers              = 0L,
      latest_tick_utc        = NA_character_,
      age_hours              = NA_real_,
      is_stale               = NA,
      tick_drop_rate         = NA_real_,
      n_tick_gaps            = 0L,
      n_tick_intervals       = 0L,
      median_spread          = NA_real_,
      median_rtt_ms          = NA_real_,
      max_abs_clock_skew_ms  = NA_real_,
      ntp_synced_rate        = NA_real_,
      n_pitch_files          = 0L,
      n_pitch_rows           = 0L,
      n_live_games           = 0L,
      median_feed_lag_sec    = NA_real_,
      p90_feed_lag_sec       = NA_real_
    ))
  }

  k_df <- if (length(k_part$files) > 0L) {
    bind_rows(lapply(k_part$files, arrow::read_parquet))
  } else {
    tibble()
  }
  m_df <- if (length(m_part$files) > 0L) {
    bind_rows(lapply(m_part$files, arrow::read_parquet))
  } else {
    tibble()
  }

  n_k <- nrow(k_df)
  n_m <- nrow(m_df)

  age_h <- NA_real_; drop_rate <- NA_real_; n_gaps <- 0L; n_intv <- 0L
  ntp_rate <- NA_real_; med_spr <- NA_real_; med_rtt <- NA_real_; max_skew <- NA_real_
  n_ser <- 0L; n_tik <- 0L; latest_utc_str <- NA_character_

  if (n_k > 0L) {
    req_k <- c("recv_ts_utc_ms", "series", "ticker", "spread", "rtt_ms", "http_clock_skew_ms", "ntp_synced")
    miss_k <- setdiff(req_k, names(k_df))
    if (length(miss_k) > 0L) {
      stop(sprintf("kalshi_l1 Parquet missing required columns: %s", paste(miss_k, collapse = ", ")), call. = FALSE)
    }
    ts_k <- as.numeric(k_df$recv_ts_utc_ms)
    ts_k_ok <- ts_k[is.finite(ts_k)]
    if (length(ts_k_ok) > 0L) {
      max_ms <- max(ts_k_ok)
      latest_ts <- as.POSIXct(max_ms / 1000.0, origin = "1970-01-01", tz = "UTC")
      age_h <- as.numeric(difftime(as.POSIXct(now_utc, tz = "UTC"), latest_ts, units = "hours"))
      latest_utc_str <- format(latest_ts, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    }

    # Per-series inter-poll gap / drop rate
    gap_thresh_sec <- max(2.5 * poll_sec, poll_sec + 1.5)
    ser_list <- split(ts_k, as.character(k_df$series))
    for (ts_vec in ser_list) {
      u_ts <- sort(unique(ts_vec[is.finite(ts_vec)]))
      if (length(u_ts) >= 2L) {
        dts <- diff(u_ts) / 1000.0
        n_intv <- n_intv + length(dts)
        n_gaps <- n_gaps + sum(dts > gap_thresh_sec)
      }
    }
    drop_rate <- if (n_intv > 0L) n_gaps / n_intv else 0.0
    ntp_vals <- k_df$ntp_synced[!is.na(k_df$ntp_synced)]
    ntp_rate <- if (length(ntp_vals) > 0L) mean(as.logical(ntp_vals)) else NA_real_
    spr_ok <- as.numeric(k_df$spread); spr_ok <- spr_ok[is.finite(spr_ok)]
    med_spr <- if (length(spr_ok) > 0L) stats::median(spr_ok) else NA_real_
    rtt_ok <- as.numeric(k_df$rtt_ms); rtt_ok <- rtt_ok[is.finite(rtt_ok)]
    med_rtt <- if (length(rtt_ok) > 0L) stats::median(rtt_ok) else NA_real_
    skew_ok <- abs(as.numeric(k_df$http_clock_skew_ms)); skew_ok <- skew_ok[is.finite(skew_ok)]
    max_skew <- if (length(skew_ok) > 0L) max(skew_ok) else NA_real_
    n_ser <- dplyr::n_distinct(k_df$series)
    n_tik <- dplyr::n_distinct(k_df$ticker)
  }

  n_games <- 0L; med_lag <- NA_real_; p90_lag <- NA_real_
  if (n_m > 0L) {
    req_m <- c("first_seen_ts_utc_ms", "game_pk", "feed_lag_sec")
    miss_m <- setdiff(req_m, names(m_df))
    if (length(miss_m) > 0L) {
      stop(sprintf("mlb_pitches Parquet missing required columns: %s", paste(miss_m, collapse = ", ")), call. = FALSE)
    }
    n_games <- dplyr::n_distinct(m_df$game_pk)
    lags <- as.numeric(m_df$feed_lag_sec)
    lags <- lags[is.finite(lags)]
    med_lag <- if (length(lags) > 0L) stats::median(lags) else NA_real_
    p90_lag <- if (length(lags) > 0L) as.numeric(stats::quantile(lags, 0.90, names = FALSE)) else NA_real_
    if (!is.finite(age_h)) {
      ts_m <- as.numeric(m_df$first_seen_ts_utc_ms)
      ts_m_ok <- ts_m[is.finite(ts_m)]
      if (length(ts_m_ok) > 0L) {
        max_ms <- max(ts_m_ok)
        latest_ts <- as.POSIXct(max_ms / 1000.0, origin = "1970-01-01", tz = "UTC")
        age_h <- as.numeric(difftime(as.POSIXct(now_utc, tz = "UTC"), latest_ts, units = "hours"))
        latest_utc_str <- format(latest_ts, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      }
    }
  }

  part_dates <- stats::na.omit(c(k_part$date, m_part$date))
  latest_part_date <- if (length(part_dates) > 0L) max(part_dates) else NA_character_

  # Non-finite age_h (all-NA timestamps or 0-row files) must surface as WARN, never silent OK
  empty_or_corrupt <- (n_k == 0L && n_m == 0L) || !is.finite(age_h)
  is_stale <- is.finite(age_h) && age_h > stale_hours
  status <- if (empty_or_corrupt || is_stale ||
                (is.finite(drop_rate) && drop_rate > 0.05) ||
                (is.finite(ntp_rate) && ntp_rate < 0.95)) {
    "WARN"
  } else {
    "OK"
  }

  tibble(
    status                 = status,
    latest_partition_date  = latest_part_date,
    n_kalshi_files         = length(k_part$files),
    n_kalshi_rows          = as.integer(n_k),
    n_series               = as.integer(n_ser),
    n_tickers              = as.integer(n_tik),
    latest_tick_utc        = latest_utc_str,
    age_hours              = age_h,
    is_stale               = is_stale,
    tick_drop_rate         = drop_rate,
    n_tick_gaps            = as.integer(n_gaps),
    n_tick_intervals       = as.integer(n_intv),
    median_spread          = med_spr,
    median_rtt_ms          = med_rtt,
    max_abs_clock_skew_ms  = max_skew,
    ntp_synced_rate        = ntp_rate,
    n_pitch_files          = length(m_part$files),
    n_pitch_rows           = as.integer(n_m),
    n_live_games           = as.integer(n_games),
    median_feed_lag_sec    = med_lag,
    p90_feed_lag_sec       = p90_lag
  )
}

# ------------------------------------------------------------------------------
# 3. Bronze Roster & Schedule Snapshot Freshness
# ------------------------------------------------------------------------------

summarize_bronze_snapshots <- function(lake_root, season, ref_date = Sys.Date()) {
  check_dir <- function(label, rel_dir, max_age_days) {
    full_dir <- file.path(lake_root, rel_dir, paste0("season=", as.integer(season)))
    files <- if (dir.exists(full_dir)) {
      list.files(full_dir, pattern = "^snapshot_date=\\d{4}-\\d{2}-\\d{2}\\.parquet$", full.names = TRUE)
    } else {
      character(0L)
    }
    if (length(files) == 0L) {
      return(tibble(
        dataset = label, status = "MISSING", n_snapshots = 0L,
        latest_date = NA_character_, age_days = NA_real_, latest_rows = NA_integer_
      ))
    }
    dates <- as.Date(sub("^snapshot_date=(.*)\\.parquet$", "\\1", basename(files)))
    idx <- which.max(dates)
    age_d <- as.numeric(as.Date(ref_date) - dates[idx])
    n_rows <- tryCatch(nrow(arrow::read_parquet(files[idx])), error = function(e) NA_integer_)
    st <- if (!is.finite(age_d) || age_d > max_age_days || is.na(n_rows) || n_rows <= 0L) {
      "WARN"
    } else {
      "OK"
    }
    tibble(
      dataset = label, status = st, n_snapshots = length(files),
      latest_date = format(dates[idx], "%Y-%m-%d"), age_days = age_d,
      latest_rows = as.integer(n_rows)
    )
  }

  bind_rows(
    check_dir("roster_snapshots",   "data/raw/mlbmeta/roster_snapshots",   max_age_days = 7),
    check_dir("schedule_snapshots", "data/raw/mlbmeta/schedule_snapshots", max_age_days = 3)
  )
}

# ------------------------------------------------------------------------------
# 4. Live Multi-Venue Spreads (Kalshi + Polymarket + Odds API / Pinnacle)
# ------------------------------------------------------------------------------

fetch_kalshi_public_series <- function(series_ticker,
                                       limit = 200L,
                                       http_get = default_venue_http_get) {
  url <- sprintf(
    "https://api.elections.kalshi.com/trade-api/v2/markets?series_ticker=%s&status=open&limit=%d",
    utils::URLencode(series_ticker, reserved = TRUE), as.integer(limit)
  )
  raw <- http_get(url)
  mkts <- raw$markets %||% list()
  if (length(mkts) == 0L) {
    return(tibble(ticker = character(), yes_bid = numeric(), yes_ask = numeric(),
                  mid = numeric(), spread = numeric()))
  }
  parse_px <- function(m, dollars_key, cents_key) {
    v <- suppressWarnings(as.numeric(m[[dollars_key]] %||% NA_real_))
    if (is.finite(v)) return(v)
    c_val <- suppressWarnings(as.numeric(m[[cents_key]] %||% NA_real_))
    if (is.finite(c_val)) return(c_val / 100.0)
    NA_real_
  }
  rows <- lapply(mkts, function(m) {
    yb <- parse_px(m, "yes_bid_dollars", "yes_bid")
    ya <- parse_px(m, "yes_ask_dollars", "yes_ask")
    mid <- if (is.finite(yb) && is.finite(ya)) 0.5 * (yb + ya) else NA_real_
    spr <- if (is.finite(yb) && is.finite(ya)) ya - yb else NA_real_
    tibble(
      ticker  = as.character(m$ticker %||% NA_character_),
      yes_bid = yb,
      yes_ask = ya,
      mid     = mid,
      spread  = spr
    )
  })
  bind_rows(rows)
}

summarize_live_venues <- function(series = c("KXMLBKS", "KXMLBOUTS", "KXMLBHIT", "KXMLBHR", "KXMLBF5TOTAL", "KXMLBGAME"),
                                  skip_live_venues = FALSE,
                                  odds_api_key = Sys.getenv("ODDS_API_KEY", ""),
                                  http_get = default_venue_http_get) {
  if (isTRUE(skip_live_venues)) {
    return(tibble(
      venue = c(rep("kalshi", length(series)), "polymarket", "pinnacle_odds_api"),
      series_or_market = c(series, "mlb_events", "baseball_mlb"),
      status = "SKIPPED_OFFLINE",
      n_contracts = 0L,
      median_spread = NA_real_,
      p90_spread = NA_real_,
      median_mid = NA_real_,
      note = "Skipped via --skip-live-venues"
    ))
  }

  out_rows <- list()

  # 4a. Kalshi public REST across configured series
  for (ser in series) {
    res <- tryCatch({
      df <- fetch_kalshi_public_series(ser, http_get = http_get)
      valid <- df |> filter(is.finite(spread), spread >= 0, yes_bid > 0, yes_ask < 1)
      if (nrow(df) == 0L) {
        tibble(venue = "kalshi", series_or_market = ser, status = "NO_OPEN_MARKETS",
               n_contracts = 0L, median_spread = NA_real_, p90_spread = NA_real_,
               median_mid = NA_real_, note = "0 open contracts")
      } else if (nrow(valid) == 0L) {
        tibble(venue = "kalshi", series_or_market = ser, status = "OK",
               n_contracts = nrow(df), median_spread = NA_real_, p90_spread = NA_real_,
               median_mid = NA_real_, note = "Open contracts have empty two-sided L1")
      } else {
        tibble(
          venue = "kalshi", series_or_market = ser, status = "OK",
          n_contracts = nrow(df),
          median_spread = stats::median(valid$spread),
          p90_spread = as.numeric(stats::quantile(valid$spread, 0.90, names = FALSE)),
          median_mid = stats::median(valid$mid),
          note = sprintf("%d/%d two-sided L1", nrow(valid), nrow(df))
        )
      }
    }, error = function(e) {
      tibble(venue = "kalshi", series_or_market = ser, status = "ERROR",
             n_contracts = 0L, median_spread = NA_real_, p90_spread = NA_real_,
             median_mid = NA_real_, note = scrub_secrets(conditionMessage(e)))
    })
    out_rows[[length(out_rows) + 1L]] <- res
  }

  # 4b. Polymarket public Gamma REST -> canonical schema
  pm_res <- tryCatch({
    mkts <- fetch_polymarket_mlb_markets(limit = 50L, active_only = TRUE, http_get = http_get)
    canon <- normalize_polymarket_to_canonical(mkts, market_type = "futures")
    if (nrow(canon) == 0L) {
      tibble(venue = "polymarket", series_or_market = "mlb_events", status = "NO_OPEN_MARKETS",
             n_contracts = 0L, median_spread = NA_real_, p90_spread = NA_real_,
             median_mid = NA_real_, note = sprintf("%d raw events, 0 two-sided", nrow(mkts)))
    } else {
      tibble(
        venue = "polymarket", series_or_market = "mlb_events", status = "OK",
        n_contracts = nrow(canon),
        median_spread = stats::median(canon$close_spread),
        p90_spread = as.numeric(stats::quantile(canon$close_spread, 0.90, names = FALSE)),
        median_mid = stats::median(canon$close_mid),
        note = sprintf("%d canonical contracts (keyless Gamma)", nrow(canon))
      )
    }
  }, error = function(e) {
    tibble(venue = "polymarket", series_or_market = "mlb_events", status = "ERROR",
           n_contracts = 0L, median_spread = NA_real_, p90_spread = NA_real_,
           median_mid = NA_real_, note = scrub_secrets(conditionMessage(e)))
  })
  out_rows[[length(out_rows) + 1L]] <- pm_res

  # 4c. Pinnacle / The Odds API v4 (requires ${ODDS_API_KEY})
  odds_res <- if (!nzchar(odds_api_key) && identical(http_get, default_venue_http_get)) {
    tibble(venue = "pinnacle_odds_api", series_or_market = "baseball_mlb",
           status = "SKIPPED_NO_API_KEY", n_contracts = 0L,
           median_spread = NA_real_, p90_spread = NA_real_, median_mid = NA_real_,
           note = "Set ${ODDS_API_KEY} to enable live Pinnacle/Odds API polling")
  } else {
    tryCatch({
      raw_ev <- fetch_odds_api_mlb_quotes(api_key = odds_api_key, http_get = http_get)
      canon <- normalize_odds_api_to_canonical(raw_ev, target_bookmaker = "pinnacle")
      if (nrow(canon) == 0L) {
        tibble(venue = "pinnacle_odds_api", series_or_market = "baseball_mlb",
               status = "NO_OPEN_MARKETS", n_contracts = 0L,
               median_spread = NA_real_, p90_spread = NA_real_, median_mid = NA_real_,
               note = "0 open Pinnacle MLB markets")
      } else {
        tibble(
          venue = "pinnacle_odds_api", series_or_market = "baseball_mlb", status = "OK",
          n_contracts = nrow(canon),
          median_spread = stats::median(canon$close_spread),
          p90_spread = as.numeric(stats::quantile(canon$close_spread, 0.90, names = FALSE)),
          median_mid = stats::median(canon$close_mid),
          note = sprintf("%d canonical Pinnacle markets", nrow(canon))
        )
      }
    }, error = function(e) {
      tibble(venue = "pinnacle_odds_api", series_or_market = "baseball_mlb", status = "ERROR",
             n_contracts = 0L, median_spread = NA_real_, p90_spread = NA_real_,
             median_mid = NA_real_, note = scrub_secrets(conditionMessage(e)))
    })
  }
  out_rows[[length(out_rows) + 1L]] <- odds_res

  bind_rows(out_rows)
}

# ------------------------------------------------------------------------------
# 4b. Demo Fill Reconciliation (EXP-107) & EXP-092 Spring Training Gate (EXP-108)
# ------------------------------------------------------------------------------

summarize_demo_reconciliation <- function(paper_dir,
                                          filename = "demo_fill_reconciliation.parquet") {
  p <- file.path(paper_dir, filename)
  if (!file.exists(p)) {
    return(tibble(
      status                   = "NO_DATA",
      n_orders                 = 0L,
      total_requested          = 0L,
      total_filled             = 0L,
      fill_rate                = NA_real_,
      mean_slippage_vs_limit_c = NA_real_,
      n_anomalies              = 0L,
      latest_reconciled_utc    = NA_character_
    ))
  }
  df <- tryCatch(arrow::read_parquet(p), error = function(e) e)
  if (inherits(df, "error")) {
    return(tibble(
      status                   = "WARN",
      n_orders                 = 0L,
      total_requested          = 0L,
      total_filled             = 0L,
      fill_rate                = NA_real_,
      mean_slippage_vs_limit_c = NA_real_,
      n_anomalies              = 0L,
      latest_reconciled_utc    = paste0("READ_ERROR: ", scrub_secrets(conditionMessage(df)))
    ))
  }
  req <- c("requested_count", "venue_filled_count", "slippage_vs_limit_cents", "anomaly_flag")
  miss <- setdiff(req, names(df))
  if (length(miss) > 0L) {
    stop(sprintf("demo_fill_reconciliation.parquet missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  if (nrow(df) == 0L) {
    return(tibble(
      status                   = "NO_DATA",
      n_orders                 = 0L,
      total_requested          = 0L,
      total_filled             = 0L,
      fill_rate                = NA_real_,
      mean_slippage_vs_limit_c = NA_real_,
      n_anomalies              = 0L,
      latest_reconciled_utc    = NA_character_
    ))
  }
  req_cnt <- suppressWarnings(as.numeric(df$requested_count))
  fil_cnt <- suppressWarnings(as.numeric(df$venue_filled_count))
  tot_req <- sum(req_cnt[is.finite(req_cnt)])
  tot_fil <- sum(fil_cnt[is.finite(fil_cnt)])
  slip <- suppressWarnings(as.numeric(df$slippage_vs_limit_cents))
  ok_slip <- is.finite(slip) & is.finite(fil_cnt) & fil_cnt > 0
  w_slip <- if (any(ok_slip)) {
    sum(slip[ok_slip] * fil_cnt[ok_slip]) / sum(fil_cnt[ok_slip])
  } else {
    NA_real_
  }
  # Fail-closed: NA anomaly_flag counts as an anomaly
  anom_flags <- suppressWarnings(as.logical(df$anomaly_flag))
  n_anom <- as.integer(sum(is.na(anom_flags) | anom_flags))
  latest_utc <- if ("reconciled_utc" %in% names(df)) {
    vals <- as.character(df$reconciled_utc)
    vals <- vals[!is.na(vals) & nzchar(vals)]
    if (length(vals) > 0L) max(vals) else NA_character_
  } else {
    NA_character_
  }
  tibble(
    status                   = if (n_anom > 0L) "WARN" else "OK",
    n_orders                 = as.integer(nrow(df)),
    total_requested          = as.integer(round(tot_req)),
    total_filled             = as.integer(round(tot_fil)),
    fill_rate                = if (tot_req > 0) tot_fil / tot_req else NA_real_,
    mean_slippage_vs_limit_c = w_slip,
    n_anomalies              = n_anom,
    latest_reconciled_utc    = latest_utc
  )
}

summarize_exp092_gate <- function(paper_dir,
                                  filename = "exp092_gate_report_latest.json") {
  p <- file.path(paper_dir, filename)
  if (!file.exists(p)) {
    return(tibble(
      status                  = "NO_DATA",
      verdict                 = "NO_DATA",
      generated_at_utc        = NA_character_,
      reasons                 = NA_character_,
      n_pitches               = 0L,
      p90_feed_lag_sec        = NA_real_,
      kxmlbks_med_spread_c    = NA_real_,
      kxmlbks_pct_depth_ge_25 = NA_real_,
      p50_reprice_lag_sec     = NA_real_
    ))
  }
  rep <- tryCatch(jsonlite::fromJSON(p, simplifyVector = TRUE), error = function(e) e)
  if (inherits(rep, "error")) {
    return(tibble(
      status                  = "WARN",
      verdict                 = "CORRUPT_JSON",
      generated_at_utc        = NA_character_,
      reasons                 = scrub_secrets(conditionMessage(rep)),
      n_pitches               = 0L,
      p90_feed_lag_sec        = NA_real_,
      kxmlbks_med_spread_c    = NA_real_,
      kxmlbks_pct_depth_ge_25 = NA_real_,
      p50_reprice_lag_sec     = NA_real_
    ))
  }
  if (!is.list(rep) || is.data.frame(rep) || is.null(rep$verdict) ||
      !is.character(rep$verdict) || length(rep$verdict) != 1L || is.na(rep$verdict)) {
    stop("exp092_gate_report_latest.json missing valid scalar 'verdict'.", call. = FALSE)
  }
  verdict <- toupper(trimws(rep$verdict))
  if (!nzchar(verdict)) {
    stop("exp092_gate_report_latest.json missing valid scalar 'verdict'.", call. = FALSE)
  }
  st <- if (identical(verdict, "LIVE_READY")) {
    "OK"
  } else if (identical(verdict, "INSUFFICIENT_DATA")) {
    "NO_DATA"
  } else {
    "WARN"
  }

  extract_scalar <- function(obj, key) {
    if (is.null(obj)) return(NULL)
    if (is.data.frame(obj)) {
      if (nrow(obj) > 0L && key %in% names(obj)) return(obj[[key]][1L])
      return(NULL)
    }
    if (is.list(obj) && !is.null(names(obj)) && key %in% names(obj)) {
      return(obj[[key]][[1L]])
    }
    NULL
  }

  pl <- rep$pitch_lag
  n_pitches_val <- suppressWarnings(as.integer(extract_scalar(pl, "n_pitches") %||% 0L))
  n_pitches <- if (is.na(n_pitches_val)) 0L else n_pitches_val
  p90_lag <- suppressWarnings(as.numeric(extract_scalar(pl, "p90_feed_lag_sec") %||% NA_real_))

  ks <- rep$kalshi_series
  med_spr <- NA_real_; d25 <- NA_real_
  if (is.data.frame(ks) && nrow(ks) > 0L && "series" %in% names(ks)) {
    kks <- ks[toupper(as.character(ks$series)) == "KXMLBKS", , drop = FALSE]
    if (nrow(kks) > 0L) {
      if ("med_spread_c" %in% names(kks)) med_spr <- suppressWarnings(as.numeric(kks$med_spread_c[1L]))
      if ("pct_depth_ge_25" %in% names(kks)) d25 <- suppressWarnings(as.numeric(kks$pct_depth_ge_25[1L]))
    }
  } else if (is.list(ks) && length(ks) > 0L) {
    items <- if (!is.null(names(ks)) && "series" %in% names(ks)) list(ks) else ks
    for (it in items) {
      if (is.list(it) && identical(toupper(as.character(it$series %||% "")), "KXMLBKS")) {
        med_spr <- suppressWarnings(as.numeric(it$med_spread_c %||% NA_real_))
        d25     <- suppressWarnings(as.numeric(it$pct_depth_ge_25 %||% NA_real_))
        break
      }
    }
  }

  rp <- rep$repricing
  p50_rep <- suppressWarnings(as.numeric(extract_scalar(rp, "p50_reprice_lag_sec") %||% NA_real_))

  reasons_str <- if (is.null(rep$reasons) || length(rep$reasons) == 0L || all(is.na(rep$reasons))) {
    NA_character_
  } else {
    scrub_secrets(paste(as.character(rep$reasons[!is.na(rep$reasons)]), collapse = "; "))
  }

  tibble(
    status                  = st,
    verdict                 = verdict,
    generated_at_utc        = as.character(rep$generated_at_utc %||% NA_character_)[1L],
    reasons                 = reasons_str,
    n_pitches               = n_pitches,
    p90_feed_lag_sec        = p90_lag,
    kxmlbks_med_spread_c    = med_spr,
    kxmlbks_pct_depth_ge_25 = d25,
    p50_reprice_lag_sec     = p50_rep
  )
}

# ------------------------------------------------------------------------------
# 5. Unified Digest Builder & Formatter
# ------------------------------------------------------------------------------

build_daily_ops_digest <- function(cfg,
                                   lake_root = NULL,
                                   now_utc = Sys.time(),
                                   odds_api_key = Sys.getenv("ODDS_API_KEY", ""),
                                   http_get = default_venue_http_get) {
  if (is.null(lake_root)) {
    lake_root <- if (nzchar(Sys.getenv("MLBR_LAKE_ROOT", ""))) {
      Sys.getenv("MLBR_LAKE_ROOT")
    } else {
      mlbr::default_lake()
    }
  }
  resolve_dir <- function(p) {
    if (grepl("^(/|[A-Za-z]:)", p)) p else file.path(lake_root, p)
  }

  paper_dir_abs  <- resolve_dir(cfg$paper_dir)
  paper_tbl      <- summarize_paper_trader_ops(paper_dir_abs)
  paper_outs_tbl <- summarize_paper_trader_ops(
    paper_dir_abs,
    settle_filename = "live_outs_daily_settlement.parquet",
    ledger_prefix   = "live_outs_paper_ledger_"
  )
  demo_recon_tbl <- summarize_demo_reconciliation(paper_dir_abs)
  exp092_tbl     <- summarize_exp092_gate(paper_dir_abs)
  ticks_tbl  <- summarize_l1_tick_health(resolve_dir(cfg$ticks_dir),
                                         now_utc = now_utc,
                                         poll_sec = cfg$poll_sec,
                                         stale_hours = cfg$stale_hours)
  bronze_tbl <- summarize_bronze_snapshots(lake_root, season = cfg$season, ref_date = cfg$date)
  venues_tbl <- summarize_live_venues(series = cfg$series,
                                      skip_live_venues = cfg$skip_live_venues,
                                      odds_api_key = odds_api_key,
                                      http_get = http_get)

  has_halt <- identical(paper_tbl$status[1L], "HALT") || isTRUE(paper_tbl$shafer_kill_halt[1L]) ||
              identical(paper_outs_tbl$status[1L], "HALT") || isTRUE(paper_outs_tbl$shafer_kill_halt[1L])
  has_warn <- identical(paper_tbl$status[1L], "WARN") ||
              identical(paper_outs_tbl$status[1L], "WARN") ||
              identical(demo_recon_tbl$status[1L], "WARN") ||
              identical(exp092_tbl$status[1L], "WARN") ||
              identical(ticks_tbl$status[1L], "WARN") ||
              any(bronze_tbl$status %in% c("WARN", "MISSING")) ||
              any(venues_tbl$status == "ERROR")

  overall <- if (has_halt) {
    "HALT"
  } else if (has_warn) {
    "WARN"
  } else if (identical(paper_tbl$status[1L], "NO_DATA") &&
             identical(paper_outs_tbl$status[1L], "NO_DATA") &&
             identical(demo_recon_tbl$status[1L], "NO_DATA") &&
             identical(exp092_tbl$status[1L], "NO_DATA") &&
             identical(ticks_tbl$status[1L], "NO_DATA")) {
    "OK_OFFSEASON"
  } else {
    "OK"
  }

  list(
    generated_at_utc    = format(as.POSIXct(now_utc, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    target_date         = format(cfg$date, "%Y-%m-%d"),
    season              = as.integer(cfg$season),
    overall_status      = overall,
    paper_trader        = paper_tbl,
    paper_trader_outs   = paper_outs_tbl,
    demo_reconciliation = demo_recon_tbl,
    exp092_gate         = exp092_tbl,
    l1_ticks            = ticks_tbl,
    bronze_snapshots    = bronze_tbl,
    live_venues         = venues_tbl
  )
}

format_daily_ops_digest_md <- function(digest) {
  pt  <- digest$paper_trader
  pto <- digest$paper_trader_outs
  tk  <- digest$l1_ticks
  br  <- digest$bronze_snapshots
  vn  <- digest$live_venues

  fmt_num <- function(x, digits = 2, suffix = "") {
    if (is.null(x) || length(x) == 0L || is.na(x) || !is.finite(x)) return("NA")
    paste0(formatC(x, format = "f", digits = digits), suffix)
  }
  fmt_str <- function(x, fallback = "NONE") {
    if (is.null(x) || length(x) == 0L || is.na(x) || !nzchar(as.character(x))) return(fallback)
    as.character(x)
  }
  md_cell <- function(x) {
    s <- fmt_str(x, "")
    s <- gsub("[\r\n]+", " ", s)
    gsub("\\|", "/", s)
  }

  lines <- c(
    sprintf("# MLBR Daily Ops Health Digest (%s)", digest$target_date),
    "",
    sprintf("- **Generated (UTC):** `%s`", digest$generated_at_utc),
    sprintf("- **Season:** `%d` | **Overall Status:** `%s`", digest$season, digest$overall_status),
    "",
    "## 1. Live KXMLBKS Paper Trader & ADR-085 Shafer Kill-Switch",
    sprintf("- **Circuit Status:** `%s` | **Shafer Kill Halt (`E_kill >= 20`):** `%s`",
            pt$status, ifelse(isTRUE(pt$shafer_kill_halt), "TRIGGERED", "CLEAR")),
    sprintf("- **Settled Days / Orders:** `%d` days / `%d` orders (`%d` ledger files, latest: `%s`)",
            pt$n_days, pt$n_settled_orders, pt$n_ledger_files, fmt_str(pt$latest_ledger_date)),
    sprintf("- **Cum PnL / ROI:** `$%s` (`%s`) | **End Bankroll:** `$%s`",
            fmt_num(pt$cum_pnl_usd, 2), fmt_num(pt$cum_roi * 100, 2, "%"), fmt_num(pt$end_bankroll, 2)),
    sprintf("- **Drawdowns:** Cur `%s` | Cur 5d `%s` | Max `%s` | Worst 5d `%s` | **Ann Sharpe:** `%s`",
            fmt_num(pt$cur_dd * 100, 2, "%"), fmt_num(pt$cur_5d_dd * 100, 2, "%"),
            fmt_num(pt$max_dd * 100, 2, "%"), fmt_num(pt$worst_5d_dd * 100, 2, "%"),
            fmt_num(pt$ann_sharpe, 2)),
    sprintf("- **ADR-085/102 Shafer E-Values (`%s`):** `E_pos = %s` | `E_kill = %s` (halt >= 20.0)",
            fmt_str(pt$shafer_norm, "none"), fmt_num(pt$shafer_e_val, 3), fmt_num(pt$shafer_kill_e, 3)),
    "",
    "### 1b. Live KXMLBOUTS Paper Trader (ADR-102 PAPER_TRACK_2027)",
    sprintf("- **Circuit Status:** `%s` | **Shafer Kill Halt (`E_kill >= 20`):** `%s`",
            pto$status, ifelse(isTRUE(pto$shafer_kill_halt), "TRIGGERED", "CLEAR")),
    sprintf("- **Settled Days / Orders:** `%d` days / `%d` orders (`%d` ledger files, latest: `%s`)",
            pto$n_days, pto$n_settled_orders, pto$n_ledger_files, fmt_str(pto$latest_ledger_date)),
    sprintf("- **Cum PnL / ROI:** `$%s` (`%s`) | **End Bankroll:** `$%s`",
            fmt_num(pto$cum_pnl_usd, 2), fmt_num(pto$cum_roi * 100, 2, "%"), fmt_num(pto$end_bankroll, 2)),
    sprintf("- **Drawdowns:** Cur `%s` | Cur 5d `%s` | Max `%s` | Worst 5d `%s` | **Ann Sharpe:** `%s`",
            fmt_num(pto$cur_dd * 100, 2, "%"), fmt_num(pto$cur_5d_dd * 100, 2, "%"),
            fmt_num(pto$max_dd * 100, 2, "%"), fmt_num(pto$worst_5d_dd * 100, 2, "%"),
            fmt_num(pto$ann_sharpe, 2)),
    sprintf("- **ADR-085/102 Shafer E-Values (`%s`):** `E_pos = %s` | `E_kill = %s` (halt >= 20.0)",
            fmt_str(pto$shafer_norm, "none"), fmt_num(pto$shafer_e_val, 3), fmt_num(pto$shafer_kill_e, 3)),
    "",
    "## 2. Sub-Second Live L1 Tick Logger (EXP-092)",
    sprintf("- **Status:** `%s` | **Latest Partition:** `%s` | **Latest Tick (UTC):** `%s` (`%s` hrs old)",
            tk$status, fmt_str(tk$latest_partition_date), fmt_str(tk$latest_tick_utc),
            fmt_num(tk$age_hours, 2)),
    sprintf("- **Kalshi L1:** `%d` files / `%d` rows (`%d` series, `%d` tickers) | **Drop Rate:** `%s` (`%d/%d` gaps)",
            tk$n_kalshi_files, tk$n_kalshi_rows, tk$n_series, tk$n_tickers,
            fmt_num(tk$tick_drop_rate * 100, 2, "%"), tk$n_tick_gaps, tk$n_tick_intervals),
    sprintf("- **Latency & Clock:** Med RTT `%s` ms | Max |Skew| `%s` ms | NTP Synced `%s`",
            fmt_num(tk$median_rtt_ms, 1), fmt_num(tk$max_abs_clock_skew_ms, 1),
            fmt_num(tk$ntp_synced_rate * 100, 1, "%")),
    sprintf("- **MLB Pitch Feed:** `%d` files / `%d` pitches (`%d` games) | Feed Lag Med `%s`s / P90 `%s`s",
            tk$n_pitch_files, tk$n_pitch_rows, tk$n_live_games,
            fmt_num(tk$median_feed_lag_sec, 2), fmt_num(tk$p90_feed_lag_sec, 2)),
    "",
    "## 3. Bronze Snapshot Freshness",
    "| Dataset | Status | Snapshots | Latest Date | Age (days) | Rows |",
    "| :--- | :--- | ---: | :--- | ---: | ---: |"
  )
  for (i in seq_len(nrow(br))) {
    lines <- c(lines, sprintf(
      "| `%s` | `%s` | %d | `%s` | %s | %s |",
      br$dataset[i], br$status[i], br$n_snapshots[i],
      fmt_str(br$latest_date[i]),
      fmt_num(br$age_days[i], 1),
      ifelse(is.na(br$latest_rows[i]), "NA", as.character(br$latest_rows[i]))
    ))
  }
  lines <- c(
    lines, "",
    "## 4. Live Multi-Venue Spreads (Aggregate Only — ADR-021 Safe)",
    "| Venue | Series / Market | Status | Contracts | Med Spread | P90 Spread | Med Mid | Note |",
    "| :--- | :--- | :--- | ---: | ---: | ---: | ---: | :--- |"
  )
  for (i in seq_len(nrow(vn))) {
    lines <- c(lines, sprintf(
      "| `%s` | `%s` | `%s` | %d | %s | %s | %s | %s |",
      vn$venue[i], vn$series_or_market[i], vn$status[i], vn$n_contracts[i],
      fmt_num(vn$median_spread[i] * 100, 2, "c"),
      fmt_num(vn$p90_spread[i] * 100, 2, "c"),
      fmt_num(vn$median_mid[i], 3),
      md_cell(vn$note[i])
    ))
  }
  md_code <- function(x, fallback = "NONE") {
    s <- fmt_str(x, fallback)
    s <- gsub("[\r\n`]+", " ", s)
    trimws(s)
  }
  dr <- digest$demo_reconciliation
  eg <- digest$exp092_gate
  has_dr <- !is.null(dr) && is.data.frame(dr) && nrow(dr) > 0L
  has_eg <- !is.null(eg) && is.data.frame(eg) && nrow(eg) > 0L
  if (has_dr || has_eg) {
    lines <- c(
      lines, "",
      "## 5. Demo Fill Reconciliation (EXP-107) & EXP-092 Spring Training Gate (EXP-108)"
    )
  }
  if (has_dr) {
    lines <- c(
      lines,
      sprintf("- **Demo Reconciliation:** `%s` | Orders `%d` | Filled `%d/%d` (`%s`) | Slippage vs Limit `%s` | Anomalies `%d` (last: `%s`)",
              md_code(dr$status), dr$n_orders, dr$total_filled, dr$total_requested,
              fmt_num(dr$fill_rate * 100, 1, "%"),
              fmt_num(dr$mean_slippage_vs_limit_c, 2, "c"),
              dr$n_anomalies, md_code(dr$latest_reconciled_utc))
    )
  }
  if (has_eg) {
    lines <- c(
      lines,
      sprintf("- **EXP-092 Go/No-Go Gate:** `%s` (status `%s`, generated `%s`) | Pitches `%d` | P90 Lag `%s`s | KXMLBKS Spread `%s` | Depth>=25 `%s` | P50 Reprice `%s`s",
              md_code(eg$verdict), md_code(eg$status), md_code(eg$generated_at_utc),
              eg$n_pitches, fmt_num(eg$p90_feed_lag_sec, 2),
              fmt_num(eg$kxmlbks_med_spread_c, 2, "c"),
              fmt_num(eg$kxmlbks_pct_depth_ge_25 * 100, 1, "%"),
              fmt_num(eg$p50_reprice_lag_sec, 2))
    )
    if (!is.na(eg$reasons) && nzchar(eg$reasons)) {
      lines <- c(lines, sprintf("  - Gate Detail: %s", md_cell(eg$reasons)))
    }
  }
  paste(lines, collapse = "\n")
}

atomic_write_text <- function(text, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- sprintf("%s.tmp.%d", path, Sys.getpid())
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  writeLines(text, tmp, useBytes = TRUE)
  if (!file.rename(tmp, path)) {
    stop(sprintf("Failed to atomically move %s -> %s", tmp, path), call. = FALSE)
  }
  invisible(path)
}

run_daily_ops_digest <- function(args = commandArgs(trailingOnly = TRUE),
                                 lake_root = NULL,
                                 now_utc = Sys.time(),
                                 http_get = default_venue_http_get,
                                 webhook_url = Sys.getenv("MLBR_ALERT_WEBHOOK_URL", ""),
                                 alert_http_post = default_alert_http_post) {
  cfg <- parse_digest_args(args)
  if (is.null(lake_root)) {
    lake_root <- if (nzchar(Sys.getenv("MLBR_LAKE_ROOT", ""))) {
      Sys.getenv("MLBR_LAKE_ROOT")
    } else {
      mlbr::default_lake()
    }
  }
  out_json <- validate_digest_out_path(cfg$out_json, lake_root)
  out_md   <- validate_digest_out_path(cfg$out_md,   lake_root)

  digest <- build_daily_ops_digest(cfg, lake_root = lake_root, now_utc = now_utc, http_get = http_get)

  should_alert <- !isTRUE(cfg$no_alert) && (
    digest$overall_status %in% c("HALT", "WARN") || isTRUE(cfg$alert_always)
  )
  alert_res <- if (should_alert) {
    pt  <- digest$paper_trader
    pto <- digest$paper_trader_outs
    dr  <- digest$demo_reconciliation
    eg  <- digest$exp092_gate
    tk  <- digest$l1_ticks
    br_bad <- digest$bronze_snapshots$dataset[digest$bronze_snapshots$status %in% c("WARN", "MISSING")]
    msg_lines <- c(
      sprintf("Date: %s | Season: %d | Overall: %s", digest$target_date, digest$season, digest$overall_status),
      sprintf("KXMLBKS: %s (PnL $%.2f, kill_E=%.2f)", pt$status, pt$cum_pnl_usd, pt$shafer_kill_e),
      sprintf("KXMLBOUTS: %s (PnL $%.2f, kill_E=%.2f)", pto$status, pto$cum_pnl_usd, pto$shafer_kill_e),
      sprintf("Demo Recon: %s (anomalies=%d) | EXP-092 Gate: %s", dr$status, dr$n_anomalies, eg$verdict),
      sprintf("L1 Ticks: %s | Bronze issues: %s", tk$status, if (length(br_bad) > 0L) paste(br_bad, collapse = ",") else "none")
    )
    res_a <- tryCatch(
      send_ops_alert(
        severity    = if (digest$overall_status == "HALT") "HALT" else if (digest$overall_status == "WARN") "WARN" else "INFO",
        title       = sprintf("Daily Ops Digest %s (%s)", digest$overall_status, digest$target_date),
        message     = paste(msg_lines, collapse = "\n"),
        webhook_url = webhook_url,
        http_post   = alert_http_post
      ),
      error = function(e) {
        list(status = "ERROR", format = "unknown", target = "", message = scrub_alert_text(conditionMessage(e)))
      }
    )
    if (identical(res_a$status, "ERROR")) {
      warning(sprintf("Daily ops alert failed (non-fatal): %s", res_a$message), call. = FALSE)
    }
    res_a
  } else {
    list(status = "NOT_TRIGGERED", format = "none", target = "", message = "Overall status does not require alert.")
  }
  digest$alert_status <- alert_res$status

  md_txt <- format_daily_ops_digest_md(digest)

  if (!is.null(out_json)) {
    atomic_write_text(jsonlite::toJSON(digest, auto_unbox = TRUE, pretty = TRUE, na = "null"), out_json)
  }
  if (!is.null(out_md)) {
    atomic_write_text(md_txt, out_md)
  }
  invisible(list(digest = digest, markdown = md_txt, alert = alert_res, out_json = out_json, out_md = out_md))
}

if (sys.nframe() == 0L) {
  res <- run_daily_ops_digest(commandArgs(trailingOnly = TRUE))
  cat(res$markdown, "\n")
  if (!is.null(res$out_json)) message(sprintf("[daily_ops_digest] wrote JSON -> %s", res$out_json))
  if (!is.null(res$out_md))   message(sprintf("[daily_ops_digest] wrote MD   -> %s", res$out_md))
}
