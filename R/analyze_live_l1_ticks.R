#!/usr/bin/env Rscript
# ==============================================================================
# EXP-092 / EXP-108: Live L1 Tick Latency, Repricing & Go/No-Go Gate Analyzer
# ==============================================================================
# Reads sub-second Kalshi L1 & MLB pitch-end Parquet partitions written by
# `R/ingest/log_live_l1_ticks.py` and evaluates the quantitative Spring Training
# 2027 Go/No-Go promotion gate (`LIVE_READY`, `HOLD_LATENCY`, `HOLD_DEPTH`,
# `HOLD_CLOCK`, `INSUFFICIENT_DATA`).
#
# Invariants:
#   - Strictly read-only on raw L1 ticks; zero live order submission.
#   - Full-tick denominators (missing/one-sided book depth counts as 0 contracts,
#     unverified NA NTP counts as FALSE, negative feed_lag_sec < -1s fails clock).
#   - Pitcher-scoped pre-t0 -> post-t0 repricing latency (never cross-game noise).
#   - ADR-021: Optional JSON reports are confined (rejecting symlinks on data/,
#     data/paper_trading/, and any child) inside gitignored `data/paper_trading/`.
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(arrow)
  library(dplyr)
  library(tibble)
  library(jsonlite)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

assert_not_symlink_l1 <- function(p) {
  lnk <- suppressWarnings(Sys.readlink(p))
  if (!is.na(lnk) && nzchar(lnk)) {
    stop(sprintf("ADR-021 VIOLATION: symlink rejected in confined path (%s -> %s).", p, lnk), call. = FALSE)
  }
  invisible(TRUE)
}

resolve_l1_out_path <- function(path, lake_root) {
  if (is.null(path)) return(NULL)
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) {
    stop("ADR-021 VIOLATION: output path must be a non-empty character scalar.", call. = FALSE)
  }
  norm_in <- sub("/+$", "", gsub("\\\\", "/", trimws(path)))
  if (!nzchar(norm_in) || grepl("(^|/)\\.\\.(/|$)", norm_in)) {
    stop(sprintf("ADR-021 VIOLATION: path traversal rejected: %s", path), call. = FALSE)
  }
  lake_real <- normalizePath(lake_root, winslash = "/", mustWork = TRUE)
  data_dir <- file.path(lake_real, "data")
  allowed_raw <- file.path(lake_real, "data/paper_trading")
  assert_not_symlink_l1(data_dir)
  assert_not_symlink_l1(allowed_raw)
  if (!dir.exists(allowed_raw)) dir.create(allowed_raw, recursive = TRUE, showWarnings = FALSE)
  allowed <- normalizePath(allowed_raw, winslash = "/", mustWork = TRUE)
  expected_allowed <- paste0(lake_real, "/data/paper_trading")
  if (!identical(allowed, expected_allowed)) {
    stop(sprintf("ADR-021 VIOLATION: data/paper_trading resolved outside lake_root (%s).", allowed), call. = FALSE)
  }

  cand <- if (grepl("^(/|[A-Za-z]:)", norm_in)) norm_in else file.path(lake_real, norm_in)
  cur <- cand
  tail_parts <- character(0L)
  while (!file.exists(cur) && dirname(cur) != cur) {
    assert_not_symlink_l1(cur)
    tail_parts <- c(basename(cur), tail_parts)
    cur <- dirname(cur)
  }
  assert_not_symlink_l1(cur)
  base_real <- normalizePath(cur, winslash = "/", mustWork = TRUE)
  full_out <- if (length(tail_parts) == 0L) base_real else do.call(file.path, as.list(c(base_real, tail_parts)))
  if (!startsWith(full_out, paste0(allowed, "/"))) {
    stop(sprintf("ADR-021 VIOLATION: report output must reside inside %s (got %s).", allowed, full_out), call. = FALSE)
  }
  full_out
}

read_l1_partitions <- function(sub_dir) {
  if (!dir.exists(sub_dir)) return(tibble())
  files <- sort(list.files(sub_dir, pattern = "\\.parquet$", recursive = TRUE, full.names = TRUE))
  if (length(files) == 0L) return(tibble())
  bind_rows(lapply(files, arrow::read_parquet)) |> as_tibble()
}

summarize_pitch_lag <- function(pitches_df) {
  if (is.null(pitches_df) || nrow(pitches_df) == 0L) {
    return(tibble(
      n_pitches = 0L, n_games = 0L, min_feed_lag_sec = NA_real_,
      p50_feed_lag_sec = NA_real_, p90_feed_lag_sec = NA_real_,
      p99_feed_lag_sec = NA_real_, pct_under_20s = NA_real_,
      n_negative_lag = 0L, pct_negative_lag = NA_real_,
      ntp_synced_rate = NA_real_
    ))
  }
  req <- c("game_pk", "feed_lag_sec", "ntp_synced")
  miss <- setdiff(req, names(pitches_df))
  if (length(miss) > 0L) {
    stop(sprintf("mlb_pitches missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  lags_all <- as.numeric(pitches_df$feed_lag_sec)
  lags_fin <- lags_all[is.finite(lags_all)]
  # Treat NA ntp_synced as unverified (FALSE) in full denominator
  ntp_ok <- coalesce(as.logical(pitches_df$ntp_synced), FALSE)

  tibble(
    n_pitches        = as.integer(nrow(pitches_df)),
    n_games          = as.integer(n_distinct(pitches_df$game_pk)),
    min_feed_lag_sec = if (length(lags_fin) > 0L) min(lags_fin) else NA_real_,
    p50_feed_lag_sec = if (length(lags_fin) > 0L) as.numeric(quantile(lags_fin, 0.50, names = FALSE)) else NA_real_,
    p90_feed_lag_sec = if (length(lags_fin) > 0L) as.numeric(quantile(lags_fin, 0.90, names = FALSE)) else NA_real_,
    p99_feed_lag_sec = if (length(lags_fin) > 0L) as.numeric(quantile(lags_fin, 0.99, names = FALSE)) else NA_real_,
    pct_under_20s    = if (length(lags_fin) > 0L) mean(lags_fin >= -1.0 & lags_fin <= 20.0) else NA_real_,
    n_negative_lag   = as.integer(sum(lags_fin < -1.0)),
    pct_negative_lag = if (length(lags_fin) > 0L) mean(lags_fin < -1.0) else NA_real_,
    ntp_synced_rate  = mean(ntp_ok)
  )
}

summarize_kalshi_l1_series <- function(kalshi_df) {
  if (is.null(kalshi_df) || nrow(kalshi_df) == 0L) {
    return(tibble(
      series = character(), n_ticks = integer(), n_tickers = integer(),
      med_spread_c = numeric(), p90_spread_c = numeric(), pct_spread_le_6c = numeric(),
      med_bid_size = numeric(), med_ask_size = numeric(), p25_min_side_size = numeric(),
      pct_depth_ge_25 = numeric(), med_rtt_ms = numeric(),
      max_abs_clock_skew_ms = numeric(), ntp_synced_rate = numeric()
    ))
  }
  req <- c("series", "ticker", "spread", "yes_bid_size", "yes_ask_size",
           "rtt_ms", "http_clock_skew_ms", "ntp_synced")
  miss <- setdiff(req, names(kalshi_df))
  if (length(miss) > 0L) {
    stop(sprintf("kalshi_l1 missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }

  # Full-tick denominators: missing/one-sided book depth counts as 0 contracts,
  # missing spread counts as FALSE for pct_spread_le_6c, missing NTP counts as FALSE.
  kalshi_df |>
    mutate(
      series      = toupper(as.character(series)),
      spread_c    = as.numeric(spread) * 100.0,
      bid_sz      = coalesce(as.numeric(yes_bid_size), 0.0),
      ask_sz      = coalesce(as.numeric(yes_ask_size), 0.0),
      min_side_sz = pmin(bid_sz, ask_sz),
      abs_skew_ms = abs(as.numeric(http_clock_skew_ms)),
      ntp_ok      = coalesce(as.logical(ntp_synced), FALSE)
    ) |>
    group_by(series) |>
    summarise(
      n_ticks               = as.integer(n()),
      n_tickers             = as.integer(n_distinct(ticker)),
      med_spread_c          = if (any(is.finite(spread_c))) median(spread_c[is.finite(spread_c)]) else NA_real_,
      p90_spread_c          = if (any(is.finite(spread_c))) as.numeric(quantile(spread_c[is.finite(spread_c)], 0.90, names = FALSE)) else NA_real_,
      pct_spread_le_6c      = mean(is.finite(spread_c) & spread_c <= 6.0 + 1e-9),
      med_bid_size          = median(bid_sz),
      med_ask_size          = median(ask_sz),
      p25_min_side_size     = as.numeric(quantile(min_side_sz, 0.25, names = FALSE)),
      pct_depth_ge_25       = mean(min_side_sz >= 25.0),
      med_rtt_ms            = if (any(is.finite(as.numeric(rtt_ms)))) median(as.numeric(rtt_ms)[is.finite(as.numeric(rtt_ms))]) else NA_real_,
      max_abs_clock_skew_ms = if (any(is.finite(abs_skew_ms))) max(abs_skew_ms[is.finite(abs_skew_ms)]) else NA_real_,
      ntp_synced_rate       = mean(ntp_ok),
      .groups               = "drop"
    ) |>
    arrange(series)
}

extract_pitcher_surname_token <- function(name_vec) {
  s <- toupper(trimws(as.character(name_vec %||% "")))
  s <- gsub("[^A-Z ]", "", s)
  vapply(strsplit(s, "\\s+"), function(parts) {
    parts <- parts[nzchar(parts)]
    if (length(parts) == 0L) "" else tail(parts, 1L)
  }, character(1L))
}

format_kalshi_date_token_from_date <- function(date_vec) {
  months_en <- c("JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC")
  d <- suppressWarnings(as.Date(date_vec))
  out <- rep("", length(d))
  ok <- !is.na(d)
  if (any(ok)) {
    lt <- as.POSIXlt(d[ok])
    yr2 <- sprintf("%02d", (lt$year + 1900L) %% 100L)
    mo3 <- months_en[lt$mon + 1L]
    dy2 <- sprintf("%02d", lt$mday)
    out[ok] <- paste0(yr2, mo3, dy2)
  }
  out
}

format_kalshi_et_date_token <- function(epoch_ms_vec) {
  months_en <- c("JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC")
  nums <- suppressWarnings(as.numeric(epoch_ms_vec))
  out <- rep("", length(nums))
  ok <- is.finite(nums)
  if (any(ok)) {
    ts <- as.POSIXct(nums[ok] / 1000.0, origin = "1970-01-01", tz = "UTC")
    lt <- as.POSIXlt(ts, tz = "America/New_York")
    yr2 <- sprintf("%02d", (lt$year + 1900L) %% 100L)
    mo3 <- months_en[lt$mon + 1L]
    dy2 <- sprintf("%02d", lt$mday)
    out[ok] <- paste0(yr2, mo3, dy2)
  }
  out
}

compute_repricing_latency <- function(pitches_df,
                                      kalshi_df,
                                      series_filter = "KXMLBKS",
                                      window_sec = 180.0,
                                      pre_window_sec = 120.0,
                                      min_move = 0.01) {
  empty_res <- tibble(
    series = toupper(series_filter), n_events = 0L, n_matched_events = 0L,
    n_repriced = 0L, p50_reprice_lag_sec = NA_real_, p90_reprice_lag_sec = NA_real_
  )
  if (is.null(pitches_df) || nrow(pitches_df) == 0L || is.null(kalshi_df) || nrow(kalshi_df) == 0L) {
    return(empty_res)
  }
  if (!all(c("pitch_end_epoch_ms", "is_strikeout_event", "pitcher_name") %in% names(pitches_df)) ||
      !all(c("recv_ts_utc_ms", "series", "ticker", "yes_bid", "yes_ask") %in% names(kalshi_df))) {
    return(empty_res)
  }

  k_sub <- kalshi_df |>
    filter(toupper(as.character(series)) == toupper(series_filter)) |>
    mutate(
      ts_ms     = suppressWarnings(as.numeric(recv_ts_utc_ms)),
      mid       = 0.5 * (suppressWarnings(as.numeric(yes_bid)) + suppressWarnings(as.numeric(yes_ask))),
      ticker_up = toupper(as.character(ticker))
    ) |>
    filter(is.finite(ts_ms), is.finite(mid)) |>
    arrange(ticker, ts_ms)

  ev <- pitches_df |>
    filter(as.logical(is_strikeout_event) == TRUE, is.finite(suppressWarnings(as.numeric(pitch_end_epoch_ms)))) |>
    mutate(
      t0_ms      = suppressWarnings(as.numeric(pitch_end_epoch_ms)),
      surname    = extract_pitcher_surname_token(pitcher_name),
      dt_tok     = format_kalshi_et_date_token(t0_ms),
      dt_prev    = format_kalshi_et_date_token(t0_ms - 86400000.0),
      et_hour    = as.POSIXlt(as.POSIXct(t0_ms / 1000.0, origin = "1970-01-01", tz = "UTC"), tz = "America/New_York")$hour
    )
  ev$game_dt_tok <- if ("game_date" %in% names(ev)) {
    format_kalshi_date_token_from_date(ev$game_date)
  } else {
    rep("", nrow(ev))
  }

  if (nrow(k_sub) == 0L || nrow(ev) == 0L) return(empty_res)

  # Scope strictly to the event pitcher's tickers on the event's ET game date
  # (preferring MLB game_date when present, with prior-day ET fallback for post-midnight
  # 00:00-05:59 ET West Coast / extra-inning pitches) and anchor baseline m0
  # strictly at or before t0 (last tick in [t0 - pre_window_ms, t0]).
  lags <- numeric(0L)
  n_matched <- 0L
  t_win_ms <- as.numeric(window_sec) * 1000.0
  t_pre_ms <- as.numeric(pre_window_sec) * 1000.0
  by_tkr <- split(k_sub, k_sub$ticker_up)
  all_tkr_names <- names(by_tkr)

  for (i in seq_len(nrow(ev))) {
    sn <- ev$surname[i]
    if (!nzchar(sn)) next
    cand_dates <- if (nzchar(ev$game_dt_tok[i])) {
      ev$game_dt_tok[i]
    } else if (!is.na(ev$et_hour[i]) && ev$et_hour[i] < 6L) {
      unique(c(ev$dt_tok[i], ev$dt_prev[i]))
    } else {
      ev$dt_tok[i]
    }
    cand_dates <- cand_dates[nzchar(cand_dates)]
    if (length(cand_dates) == 0L) next

    date_match <- Reduce(`|`, lapply(cand_dates, function(d) grepl(paste0("-", d), all_tkr_names, fixed = TRUE)))
    tkr_hits <- all_tkr_names[
      date_match & grepl(paste0("-", sn, "(-|$)"), all_tkr_names)
    ]
    if (length(tkr_hits) == 0L) next
    n_matched <- n_matched + 1L

    t0 <- ev$t0_ms[i]
    best_lag <- NA_real_
    for (tk in tkr_hits) {
      sub_tk <- by_tkr[[tk]]
      idx_pre <- which(sub_tk$ts_ms <= t0 & sub_tk$ts_ms >= t0 - t_pre_ms)
      idx_post <- which(sub_tk$ts_ms > t0 & sub_tk$ts_ms <= t0 + t_win_ms)
      if (length(idx_pre) == 0L || length(idx_post) == 0L) next
      m0 <- sub_tk$mid[tail(idx_pre, 1L)]
      moved <- idx_post[abs(sub_tk$mid[idx_post] - m0) >= min_move - 1e-9]
      if (length(moved) > 0L) {
        lag_s <- (sub_tk$ts_ms[moved[1L]] - t0) / 1000.0
        if (is.na(best_lag) || lag_s < best_lag) best_lag <- lag_s
      }
    }
    if (is.finite(best_lag)) lags <- c(lags, best_lag)
  }

  tibble(
    series              = toupper(series_filter),
    n_events            = as.integer(nrow(ev)),
    n_matched_events    = as.integer(n_matched),
    n_repriced          = as.integer(length(lags)),
    p50_reprice_lag_sec = if (length(lags) > 0L) as.numeric(quantile(lags, 0.50, names = FALSE)) else NA_real_,
    p90_reprice_lag_sec = if (length(lags) > 0L) as.numeric(quantile(lags, 0.90, names = FALSE)) else NA_real_
  )
}

evaluate_spring_training_gate <- function(pitch_tbl,
                                          series_tbl,
                                          min_pitches = 500L,
                                          min_ticks = 500L,
                                          max_p90_lag_sec = 20.0,
                                          min_depth_25_rate = 0.50,
                                          max_med_spread_c = 6.0,
                                          min_ntp_rate = 0.95,
                                          max_skew_ms = 2000.0,
                                          max_neg_lag_rate = 0.01) {
  kks <- if (is.data.frame(series_tbl) && nrow(series_tbl) > 0L && "series" %in% names(series_tbl)) {
    series_tbl |> filter(series == "KXMLBKS")
  } else {
    tibble()
  }
  n_p <- if (is.data.frame(pitch_tbl) && nrow(pitch_tbl) > 0L && !is.na(pitch_tbl$n_pitches[1L])) {
    as.integer(pitch_tbl$n_pitches[1L])
  } else 0L
  n_k <- if (nrow(kks) > 0L && !is.na(kks$n_ticks[1L])) as.integer(kks$n_ticks[1L]) else 0L

  if (n_p < min_pitches || n_k < min_ticks) {
    return(list(
      verdict = "INSUFFICIENT_DATA",
      reasons = sprintf("Need >= %d pitches (have %d) and >= %d KXMLBKS ticks (have %d).",
                        min_pitches, n_p, min_ticks, n_k)
    ))
  }

  verdict <- "LIVE_READY"
  reasons <- character(0L)

  ntp_p <- pitch_tbl$ntp_synced_rate[1L]
  ntp_k <- kks$ntp_synced_rate[1L]
  skew  <- kks$max_abs_clock_skew_ms[1L]
  neg_r <- if ("pct_negative_lag" %in% names(pitch_tbl)) pitch_tbl$pct_negative_lag[1L] else 0.0
  min_l <- if ("min_feed_lag_sec" %in% names(pitch_tbl)) pitch_tbl$min_feed_lag_sec[1L] else 0.0
  clock_fail <- is.na(ntp_p) || ntp_p < min_ntp_rate || is.na(ntp_k) || ntp_k < min_ntp_rate ||
                (!is.na(skew) && skew > max_skew_ms) ||
                (!is.na(neg_r) && neg_r > max_neg_lag_rate) ||
                (!is.na(min_l) && min_l < -1.0)
  if (clock_fail) {
    verdict <- "HOLD_CLOCK"
    reasons <- c(reasons, sprintf("Clock/NTP gate failed (ntp_pitch=%.3f, ntp_kalshi=%.3f, max_skew=%.0fms, min_lag=%.2fs).",
                                  coalesce(ntp_p, 0), coalesce(ntp_k, 0), coalesce(skew, NA_real_), coalesce(min_l, NA_real_)))
  }

  p90_lag <- pitch_tbl$p90_feed_lag_sec[1L]
  if (is.na(p90_lag) || p90_lag > max_p90_lag_sec) {
    if (verdict == "LIVE_READY") verdict <- "HOLD_LATENCY"
    reasons <- c(reasons, sprintf("Latency gate failed (P90 feed_lag=%.2fs > %.1fs).",
                                  coalesce(p90_lag, Inf), max_p90_lag_sec))
  }

  d25 <- kks$pct_depth_ge_25[1L]
  msp <- kks$med_spread_c[1L]
  if (is.na(d25) || d25 < min_depth_25_rate || is.na(msp) || msp > max_med_spread_c) {
    if (verdict == "LIVE_READY") verdict <- "HOLD_DEPTH"
    reasons <- c(reasons, sprintf("Liquidity/depth gate failed (pct_depth_ge_25=%.1f%% < %.0f%% or med_spread=%.2fc > %.1fc).",
                                  coalesce(d25 * 100, 0), min_depth_25_rate * 100, coalesce(msp, Inf), max_med_spread_c))
  }

  if (verdict == "LIVE_READY") {
    reasons <- sprintf("All EXP-092 gates passed: P90 lag=%.2fs (<=%.1fs), KXMLBKS med_spread=%.2fc (<=%.1fc), depth>=25=%.1f%% (>=%.0f%%).",
                       p90_lag, max_p90_lag_sec, msp, max_med_spread_c, d25 * 100, min_depth_25_rate * 100)
  }
  list(verdict = verdict, reasons = paste(reasons, collapse = " "))
}

analyze_live_l1_ticks <- function(lake_root = NULL,
                                  ticks_rel = "data/raw/markets_history/kalshi/live_l1_ticks",
                                  out_json = NULL,
                                  min_pitches = 500L,
                                  min_ticks = 500L) {
  if (is.null(lake_root)) {
    lake_root <- if (nzchar(Sys.getenv("MLBR_LAKE_ROOT", ""))) Sys.getenv("MLBR_LAKE_ROOT") else mlbr::default_lake()
  }
  ticks_dir <- if (grepl("^(/|[A-Za-z]:)", ticks_rel)) ticks_rel else file.path(lake_root, ticks_rel)
  kalshi_df <- read_l1_partitions(file.path(ticks_dir, "kalshi_l1"))
  pitch_df  <- read_l1_partitions(file.path(ticks_dir, "mlb_pitches"))

  pitch_tbl   <- summarize_pitch_lag(pitch_df)
  series_tbl  <- summarize_kalshi_l1_series(kalshi_df)
  reprice_tbl <- compute_repricing_latency(pitch_df, kalshi_df, series_filter = "KXMLBKS")
  gate        <- evaluate_spring_training_gate(pitch_tbl, series_tbl,
                                               min_pitches = min_pitches, min_ticks = min_ticks)

  report <- list(
    generated_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    verdict          = gate$verdict,
    reasons          = gate$reasons,
    pitch_lag        = pitch_tbl,
    kalshi_series    = series_tbl,
    repricing        = reprice_tbl
  )

  resolved_json <- resolve_l1_out_path(out_json, lake_root)
  if (!is.null(resolved_json)) {
    dir.create(dirname(resolved_json), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile("l1_gate_tmp_", tmpdir = dirname(resolved_json), fileext = ".json")
    on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
    writeLines(jsonlite::toJSON(report, auto_unbox = TRUE, pretty = TRUE, na = "null"), tmp, useBytes = TRUE)
    if (!file.rename(tmp, resolved_json)) {
      stop(sprintf("Atomic rename failed writing %s", resolved_json), call. = FALSE)
    }
  }
  report
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  out_json <- "data/paper_trading/exp092_gate_report_latest.json"
  i <- 1L
  while (i <= length(args)) {
    if (args[i] == "--out-json") {
      if (i >= length(args) || !nzchar(args[i + 1L])) {
        stop("--out-json requires a file path.", call. = FALSE)
      }
      out_json <- args[i + 1L]; i <- i + 2L
    } else {
      stop(sprintf("Unknown CLI argument: %s", args[i]), call. = FALSE)
    }
  }
  rep <- analyze_live_l1_ticks(out_json = out_json)
  cat(sprintf("[analyze_live_l1_ticks] verdict=%s | %s\n", rep$verdict, rep$reasons))
}
