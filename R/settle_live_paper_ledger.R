#!/usr/bin/env Rscript
# ==============================================================================
# EOD Settlement & Health Tracker for Live KXMLBKS Paper-Trading Ledgers
# ==============================================================================
# Strictly read-only: fetches MLB StatsAPI boxscores (or uses injected http_get)
# to settle completed games in gitignored `data/paper_trading/` ledgers.
# NEVER submits live orders. NEVER writes to `data/gold/` or `site/` (ADR-021).
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(tibble)
})

`%||%` <- function(a, b) if (!is.null(a)) a else b

atomic_write_parquet_settle <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- sprintf("%s.tmp.%d", path, Sys.getpid())
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  write_parquet(df, tmp, compression = "zstd")
  if (!file.rename(tmp, path)) {
    stop(sprintf("Atomic rename failed writing %s", path), call. = FALSE)
  }
  invisible(path)
}

assert_safe_paper_dir <- function(out_dir) {
  norm_dir <- tolower(gsub("\\\\", "/", out_dir))
  if (grepl("(^|/)data/gold(/|$)", norm_dir) || grepl("(^|/)site(/|$)", norm_dir)) {
    stop("ADR-021 VIOLATION: settlement output must NOT write to data/gold/ or site/.", call. = FALSE)
  }
  invisible(TRUE)
}

default_http_get_settle <- function(url, timeout_sec = 10) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Package 'jsonlite' is required for EOD settlement.", call. = FALSE)
  }
  cmd <- sprintf("curl -sS --fail --max-time %d %s", as.integer(timeout_sec), shQuote(url))
  raw_txt <- suppressWarnings(system(cmd, intern = TRUE))
  status <- attr(raw_txt, "status")
  if (!is.null(status) && status != 0L) {
    stop(sprintf("HTTP GET failed (exit %d) for URL: %s", status, url), call. = FALSE)
  }
  jsonlite::fromJSON(paste(raw_txt, collapse = "\n"), simplifyVector = FALSE)
}

parse_ip_to_outs <- function(ip_val) {
  if (is.null(ip_val) || length(ip_val) == 0L || is.na(ip_val)) return(NA_integer_)
  s <- trimws(as.character(ip_val))
  if (!nzchar(s)) return(NA_integer_)
  parts <- strsplit(s, ".", fixed = TRUE)[[1]]
  whole <- suppressWarnings(as.integer(parts[1]))
  rem   <- if (length(parts) >= 2L) suppressWarnings(as.integer(parts[2])) else 0L
  if (is.na(whole) || is.na(rem) || whole < 0L || rem < 0L || rem > 2L) return(NA_integer_)
  as.integer(whole * 3L + rem)
}

#' Fetch MLB Final Boxscore Strikeouts & Outs Recorded for a Single Game
#'
#' Returns a list with `is_final` (logical) and `pitchers` tibble
#' (`game_pk`, `sp_mlbam`, `actual_so`, `actual_outs`). Never settles non-Final games.
fetch_mlb_game_final_so <- function(game_pk, http_get = default_http_get_settle) {
  gpk <- as.integer(game_pk)
  url <- sprintf("https://statsapi.mlb.com/api/v1.1/game/%d/feed/live", gpk)
  js <- http_get(url)
  abstract_state <- as.character(js$gameData$status$abstractGameState %||% "")
  # MLB reports postponed and cancelled games as abstractGameState "Final" too.
  detailed_state <- as.character(js$gameData$status$detailedState %||% "")
  is_final <- identical(abstract_state, "Final") &&
    !grepl("^(Postponed|Cancelled|Suspended)", detailed_state)
  # Postponed/cancelled games have no boxscore to settle from; Kalshi settles those
  # markets itself (see settle_from_kalshi). Suspended games may resume, so they wait.
  not_played <- identical(abstract_state, "Final") && grepl("^(Postponed|Cancelled)", detailed_state)
  if (!is_final) {
    return(list(is_final = FALSE, not_played = not_played, abstract_state = abstract_state,
                pitchers = tibble(game_pk = integer(), sp_mlbam = integer(),
                                  actual_so = integer(), actual_outs = integer())))
  }

  rows <- list()
  for (side in c("home", "away")) {
    players <- js$liveData$boxscore$teams[[side]]$players
    if (is.null(players)) next
    for (pl in players) {
      pid <- suppressWarnings(as.integer(pl$person$id %||% NA_integer_))
      pstats <- pl$stats$pitching
      if (is.na(pid) || is.null(pstats) || length(pstats) == 0L) next
      so   <- suppressWarnings(as.integer(pstats$strikeOuts %||% NA_integer_))
      outs <- suppressWarnings(as.integer(pstats$outs %||% NA_integer_))
      if (is.na(outs)) outs <- parse_ip_to_outs(pstats$inningsPitched)
      if (!is.na(so) || !is.na(outs)) {
        rows[[length(rows) + 1L]] <- tibble(game_pk = gpk, sp_mlbam = pid,
                                            actual_so = so, actual_outs = outs)
      }
    }
  }
  p_tbl <- if (length(rows) > 0L) bind_rows(rows) |> distinct(game_pk, sp_mlbam, .keep_all = TRUE)
           else tibble(game_pk = integer(), sp_mlbam = integer(),
                       actual_so = integer(), actual_outs = integer())
  list(is_final = TRUE, not_played = FALSE, abstract_state = abstract_state, pitchers = p_tbl)
}

#' Fetch a Kalshi Market's Final Settlement (Public, Read-Only)
#'
#' Returns `finalized` (logical), `result` (`"yes"`, `"no"`, `"scalar"` or `""`) and
#' `yes_value`, the dollars one YES contract paid (1 / 0, or Kalshi's "fair market
#' price" for a `scalar` result, e.g. a scratched starter).
fetch_kalshi_market_settlement <- function(ticker, http_get = default_http_get_settle) {
  url <- sprintf("https://api.elections.kalshi.com/trade-api/v2/markets/%s", utils::URLencode(ticker, reserved = TRUE))
  m <- http_get(url)$market %||% list()
  status <- as.character(m$status %||% "")
  result <- tolower(as.character(m$result %||% ""))
  finalized <- status %in% c("finalized", "settled") && result %in% c("yes", "no", "scalar")
  yes_value <- switch(result,
    yes = 1.0, no = 0.0,
    scalar = {
      v <- suppressWarnings(as.numeric(m$settlement_value_dollars %||% m$settlement_value %||% NA_real_))
      if (!is.na(v) && v > 1.0) v <- v / 100.0
      v
    },
    NA_real_)
  if (isTRUE(finalized) && !is.finite(yes_value)) finalized <- FALSE
  list(finalized = finalized, result = result, yes_value = yes_value)
}

# Settle pending orders on postponed/cancelled games at Kalshi's own final result.
# Orders whose market is not finalized yet stay pending and are retried next run.
settle_from_kalshi <- function(df, not_played_gpks, http_get = default_http_get_settle) {
  idx <- which(is.na(df$pnl_usd) & df$contracts > 0L & as.integer(df$game_pk) %in% not_played_gpks)
  if (length(idx) == 0L) return(df)
  if (!("ticker" %in% names(df))) {
    warning("Ledger has no `ticker` column; orders on postponed/cancelled games stay pending.", call. = FALSE)
    return(df)
  }
  now_str <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  for (tk in unique(df$ticker[idx])) {
    st <- tryCatch(fetch_kalshi_market_settlement(tk, http_get = http_get), error = function(e) {
      warning(sprintf("Failed to fetch Kalshi settlement for %s: %s", tk, conditionMessage(e)), call. = FALSE)
      list(finalized = FALSE)
    })
    if (!isTRUE(st$finalized)) next
    rows <- idx[df$ticker[idx] == tk]
    payout <- ifelse(df$side[rows] == "YES", st$yes_value, 1.0 - st$yes_value)
    df$pnl_usd[rows] <- df$contracts[rows] * payout - df$stake_usd[rows]
    if (st$result %in% c("yes", "no")) {
      df$y_out[rows] <- as.integer(st$result == "yes")
      df$won[rows] <- ifelse(df$side[rows] == "YES", df$y_out[rows] == 1L, df$y_out[rows] == 0L)
    }
    df$settle_source[rows] <- paste0("kalshi_", st$result)
    df$settled_utc[rows] <- now_str
  }
  df
}

#' Settle a Live KXMLBKS or KXMLBOUTS Paper-Trading Ledger Parquet File Idempotently
#'
#' Computes `actual_so` / `actual_outs`, `y_out`, `won`, and `pnl_usd` for all Final games in
#' `ledger_path`, leaves non-Final games untouched (`NA`), writes updated ledger
#' back to `ledger_path`, and returns daily health metrics.
settle_paper_ledger <- function(ledger_path,
                                summary_path = NULL,
                                http_get = default_http_get_settle,
                                prop_type = NULL) {
  assert_safe_paper_dir(dirname(ledger_path))
  if (!is.null(summary_path)) assert_safe_paper_dir(dirname(summary_path))
  if (!file.exists(ledger_path)) {
    stop(sprintf("Ledger file not found: %s", ledger_path), call. = FALSE)
  }

  df <- read_parquet(ledger_path) |> as_tibble()
  req_cols <- c("game_pk", "game_date", "sp_mlbam", "strike", "side", "contracts", "stake_usd")
  miss <- setdiff(req_cols, names(df))
  if (length(miss) > 0L) {
    stop(sprintf("Ledger missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  if (nrow(df) == 0L) {
    return(list(status = "EMPTY", n_orders = 0L, n_settled = 0L, n_pending = 0L,
                orders = df, daily = tibble()))
  }

  if (is.null(prop_type)) {
    if ("prop_type" %in% names(df) && length(df$prop_type) > 0L && identical(tolower(as.character(df$prop_type[1L])), "outs")) {
      prop_type <- "outs"
    } else if (grepl("^live_outs_paper_ledger_", basename(ledger_path))) {
      prop_type <- "outs"
    } else {
      prop_type <- "so"
    }
  }
  prop_type <- tolower(as.character(prop_type))
  if (!(prop_type %in% c("so", "outs"))) {
    stop(sprintf("Invalid prop_type '%s': must be 'so' or 'outs'.", prop_type), call. = FALSE)
  }

  if (prop_type == "outs") {
    if (!("actual_outs" %in% names(df))) df$actual_outs <- NA_integer_
  } else {
    if (!("actual_so" %in% names(df)))   df$actual_so   <- NA_integer_
  }
  if (!("y_out" %in% names(df)))       df$y_out       <- NA_integer_
  if (!("won" %in% names(df)))         df$won         <- NA
  if (!("pnl_usd" %in% names(df)))     df$pnl_usd     <- NA_real_
  if (!("settled_utc" %in% names(df))) df$settled_utc <- NA_character_
  if (!("settle_source" %in% names(df))) {
    df$settle_source <- ifelse(is.na(df$pnl_usd), NA_character_, "mlb_boxscore")
  }

  # pnl_usd marks a settled order; y_out stays NA for Kalshi scalar settlements (no binary outcome).
  pending_gpks <- unique(as.integer(df$game_pk[is.na(df$pnl_usd) & df$contracts > 0L]))
  so_list <- list()
  not_played_gpks <- integer()
  for (gpk in pending_gpks) {
    res <- tryCatch(
      fetch_mlb_game_final_so(gpk, http_get = http_get),
      error = function(e) {
        warning(sprintf("Failed to fetch boxscore for game_pk=%d: %s", gpk, conditionMessage(e)), call. = FALSE)
        list(is_final = FALSE, pitchers = tibble(game_pk = integer(), sp_mlbam = integer(),
                                                 actual_so = integer(), actual_outs = integer()))
      }
    )
    if (isTRUE(res$is_final) && nrow(res$pitchers) > 0L) {
      so_list[[length(so_list) + 1L]] <- res$pitchers
    }
    if (isTRUE(res$not_played)) not_played_gpks <- c(not_played_gpks, gpk)
  }

  if (length(so_list) > 0L) {
    stat_tbl <- bind_rows(so_list) |> distinct(game_pk, sp_mlbam, .keep_all = TRUE)
    now_str <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    if (prop_type == "outs") {
      df <- df |>
        mutate(game_pk = as.integer(game_pk), sp_mlbam = as.integer(sp_mlbam)) |>
        left_join(stat_tbl |> select(game_pk, sp_mlbam, fetched_val = actual_outs), by = c("game_pk", "sp_mlbam")) |>
        mutate(
          newly_settled = is.na(pnl_usd) & !is.na(fetched_val) & contracts > 0L,
          actual_outs   = ifelse(newly_settled, as.integer(fetched_val), as.integer(actual_outs)),
          strike_req    = as.integer(ceiling(as.numeric(strike))),
          y_out         = ifelse(newly_settled, as.integer(actual_outs >= strike_req), as.integer(y_out)),
          won           = ifelse(newly_settled, ifelse(side == "YES", y_out == 1L, y_out == 0L), won),
          pnl_usd       = ifelse(newly_settled, ifelse(won, contracts * 1.0 - stake_usd, -stake_usd), pnl_usd),
          settled_utc   = ifelse(newly_settled, now_str, settled_utc),
          settle_source = ifelse(newly_settled, "mlb_boxscore", settle_source)
        ) |>
        select(-fetched_val, -newly_settled, -strike_req)
    } else {
      df <- df |>
        mutate(game_pk = as.integer(game_pk), sp_mlbam = as.integer(sp_mlbam)) |>
        left_join(stat_tbl |> select(game_pk, sp_mlbam, fetched_val = actual_so), by = c("game_pk", "sp_mlbam")) |>
        mutate(
          newly_settled = is.na(pnl_usd) & !is.na(fetched_val) & contracts > 0L,
          actual_so     = ifelse(newly_settled, as.integer(fetched_val), as.integer(actual_so)),
          # Kalshi KXMLBKS floor_strike (e.g. "5+" -> floor_strike=5, or 4.5 -> >=5):
          # For integer strike K ("K+"), YES wins iff actual_so >= K; for half-integer K.5, >= floor(K.5)+1 == ceiling(strike).
          strike_req    = as.integer(ceiling(as.numeric(strike))),
          y_out         = ifelse(newly_settled, as.integer(actual_so >= strike_req), as.integer(y_out)),
          won           = ifelse(newly_settled, ifelse(side == "YES", y_out == 1L, y_out == 0L), won),
          pnl_usd       = ifelse(newly_settled, ifelse(won, contracts * 1.0 - stake_usd, -stake_usd), pnl_usd),
          settled_utc   = ifelse(newly_settled, now_str, settled_utc),
          settle_source = ifelse(newly_settled, "mlb_boxscore", settle_source)
        ) |>
        select(-fetched_val, -newly_settled, -strike_req)
    }
  }

  df <- settle_from_kalshi(df, not_played_gpks, http_get = http_get)

  atomic_write_parquet_settle(df, ledger_path)

  # Build daily health summary across settled orders (including calibration & PitchNet shadow coverage)
  has_depth  <- "capped_depth" %in% names(df)
  has_pmodel <- "p_model" %in% names(df)
  has_pn     <- "pn_whiff_p_cum" %in% names(df)
  daily <- df |>
    filter(contracts > 0L) |>
    mutate(game_date = as.Date(game_date)) |>
    group_by(game_date) |>
    summarise(
      n_orders        = n(),
      n_settled       = sum(!is.na(pnl_usd)),
      n_pending         = sum(is.na(pnl_usd)),
      total_contracts   = sum(contracts, na.rm = TRUE),
      settled_contracts = sum(contracts[!is.na(pnl_usd)], na.rm = TRUE),
      total_stake_usd   = sum(stake_usd, na.rm = TRUE),
      settled_stake   = sum(stake_usd[!is.na(pnl_usd)], na.rm = TRUE),
      settled_pnl_usd = sum(pnl_usd, na.rm = TRUE),
      settled_roi     = ifelse(settled_stake > 0, settled_pnl_usd / settled_stake, NA_real_),
      win_rate        = ifelse(any(!is.na(y_out)), mean(won[!is.na(y_out)]), NA_real_),
      depth_cap_rate  = if (has_depth) mean(as.logical(capped_depth), na.rm = TRUE) else NA_real_,
      settled_logloss = if (has_pmodel) {
        pm  <- as.numeric(p_model)
        idx <- !is.na(y_out) & is.finite(pm)
        if (any(idx)) {
          pc <- pmin(pmax(pm[idx], 1e-6), 1.0 - 1e-6)
          yy <- as.numeric(y_out[idx])
          mean(-(yy * log(pc) + (1.0 - yy) * log(1.0 - pc)))
        } else NA_real_
      } else NA_real_,
      settled_brier   = if (has_pmodel) {
        pm  <- as.numeric(p_model)
        idx <- !is.na(y_out) & is.finite(pm)
        if (any(idx)) mean((pm[idx] - as.numeric(y_out[idx]))^2) else NA_real_
      } else NA_real_,
      pn_shadow_coverage = if (has_pn) {
        idx <- !is.na(y_out)
        if (any(idx)) mean(is.finite(as.numeric(pn_whiff_p_cum[idx]))) else NA_real_
      } else NA_real_,
      .groups = "drop"
    )

  if (!is.null(summary_path) && nrow(daily) > 0L) {
    dir.create(dirname(summary_path), recursive = TRUE, showWarnings = FALSE)
    if (file.exists(summary_path)) {
      prev <- read_parquet(summary_path) |> as_tibble() |> mutate(game_date = as.Date(game_date))
      comb <- bind_rows(prev |> filter(!(game_date %in% daily$game_date)), daily) |> arrange(game_date)
      atomic_write_parquet_settle(comb, summary_path)
    } else {
      atomic_write_parquet_settle(daily, summary_path)
    }
  }

  list(
    status    = "OK",
    n_orders  = sum(df$contracts > 0L),
    n_settled = sum(!is.na(df$pnl_usd) & df$contracts > 0L),
    n_pending = sum(is.na(df$pnl_usd) & df$contracts > 0L),
    orders    = df,
    daily     = daily
  )
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  lake <- if (nzchar(Sys.getenv("MLBR_LAKE_ROOT", ""))) Sys.getenv("MLBR_LAKE_ROOT") else mlbr::default_lake()
  paper_dir <- if (length(args) >= 1L) args[1] else file.path(lake, "data/paper_trading")
  assert_safe_paper_dir(paper_dir)
  k_ledgers    <- sort(list.files(paper_dir, pattern = "^live_kprop_paper_ledger_.*\\.parquet$", full.names = TRUE))
  outs_ledgers <- sort(list.files(paper_dir, pattern = "^live_outs_paper_ledger_.*\\.parquet$", full.names = TRUE))
  if (length(k_ledgers) == 0L && length(outs_ledgers) == 0L) {
    cat(sprintf("No live paper-trading ledgers found in %s.\n", paper_dir))
    quit(save = "no", status = 0L)
  }
  k_sum_path    <- file.path(paper_dir, "live_kprop_daily_settlement.parquet")
  outs_sum_path <- file.path(paper_dir, "live_outs_daily_settlement.parquet")
  for (lp in k_ledgers) {
    res <- settle_paper_ledger(lp, summary_path = k_sum_path, prop_type = "so")
    cat(sprintf("Settled [KXMLBKS] %s: orders=%d | settled=%d | pending=%d\n",
                basename(lp), res$n_orders, res$n_settled, res$n_pending))
  }
  for (lp in outs_ledgers) {
    res <- settle_paper_ledger(lp, summary_path = outs_sum_path, prop_type = "outs")
    cat(sprintf("Settled [KXMLBOUTS] %s: orders=%d | settled=%d | pending=%d\n",
                basename(lp), res$n_orders, res$n_settled, res$n_pending))
  }
}