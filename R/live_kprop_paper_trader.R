#!/usr/bin/env Rscript
# ==============================================================================
# Live End-of-Inning KXMLBKS Paper-Trading Runner (ADR-045 Operationalization)
# ==============================================================================
# Operationalizes the audited EXP-047 live KXMLBKS taker alpha:
#   - Checkpoints: End of Innings I = 1:5 (strictly starting pitchers via sp_keys_df)
#   - Model: mlbr::fit_live_hook_survival(..., cross_fit = TRUE) +
#            mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = ...) +
#            mlbr::bullpen_workload_features() +
#            mlbr::live_count_prop_prob()
#   - Execution discipline (ADR-045):
#       * Deduplicated 1 best-edge strike per (game_pk, sp_mlbam, inning)
#       * Exact order-level Kalshi taker fee via mlbr::kalshi_taker_fee()
#       * Adverse slippage cushion (default +1c)
#       * Strict Fractional Kelly <= 0.02x, per-checkpoint cap <= 0.50% SOD bankroll
#       * Intraday max-daily-risk cap (causal in both replay and live modes; zero y_out lookahead)
#       * Paper-only (NEVER submits live orders; ADR-021 out_dir guard blocks data/gold & site)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(duckdb)
  library(DBI)
  library(tibble)
})

parse_cli_args <- function(args) {
  cfg <- list(
    mode           = "replay",
    start_date     = "2026-07-01",
    end_date       = "2026-07-05",
    tier           = "T5",
    kelly_mult     = 0.02,
    cap_per_trade  = 0.005,
    max_daily_risk = 0.25,
    slippage_c     = 1.0,
    max_contracts  = NA_integer_,
    min_vol_20m    = 0.0,
    bankroll_init  = 10000.0,
    dry_run        = TRUE,
    once           = FALSE,
    poll_sec       = 30.0,
    max_runtime_sec = NA_real_,
    exec_mode      = "paper",
    live_date      = format(Sys.Date(), "%Y-%m-%d"),
    side                   = "all",
    out_dir                = "data/paper_trading",
    ignore_circuit_breaker = FALSE,
    september_cal          = FALSE,
    pitchnet_shadow        = FALSE,
    unified_v21            = FALSE,
    pitchnet_bat_seed      = FALSE
  )
  i <- 1L
  while (i <= length(args)) {
    a <- args[i]
    val <- if (i < length(args)) args[i + 1L] else NA_character_
    if (a == "--mode")                { cfg$mode <- val; i <- i + 2L }
    else if (a == "--start-date")     { cfg$start_date <- val; i <- i + 2L }
    else if (a == "--end-date")       { cfg$end_date <- val; i <- i + 2L }
    else if (a == "--tier")           { cfg$tier <- toupper(val); i <- i + 2L }
    else if (a == "--kelly")          { cfg$kelly_mult <- as.numeric(val); i <- i + 2L }
    else if (a == "--cap")            { cfg$cap_per_trade <- as.numeric(val); i <- i + 2L }
    else if (a == "--max-daily-risk") { cfg$max_daily_risk <- as.numeric(val); i <- i + 2L }
    else if (a == "--slippage-c")     { cfg$slippage_c <- as.numeric(val); i <- i + 2L }
    else if (a == "--max-contracts")  { cfg$max_contracts <- as.integer(val); i <- i + 2L }
    else if (a == "--min-vol-20m")    { cfg$min_vol_20m <- as.numeric(val); i <- i + 2L }
    else if (a == "--bankroll")       { cfg$bankroll_init <- as.numeric(val); i <- i + 2L }
    else if (a == "--out-dir")        { cfg$out_dir <- val; i <- i + 2L }
    else if (a == "--dry-run")        { cfg$dry_run <- TRUE; i <- i + 1L }
    else if (a == "--ignore-circuit-breaker") { cfg$ignore_circuit_breaker <- TRUE; i <- i + 1L }
    else if (a == "--september-cal")          { cfg$september_cal <- TRUE; i <- i + 1L }
    else if (a == "--pitchnet-shadow")        { cfg$pitchnet_shadow <- TRUE; i <- i + 1L }
    else if (a == "--unified-v21")            { cfg$unified_v21 <- TRUE; i <- i + 1L }
    else if (a == "--pitchnet-bat-seed")      { cfg$pitchnet_bat_seed <- TRUE; i <- i + 1L }
    else if (a == "--once")           { cfg$once <- TRUE; i <- i + 1L }
    else if (a == "--poll-sec")       { cfg$poll_sec <- as.numeric(val); i <- i + 2L }
    else if (a == "--max-runtime-sec"){
      parsed_rt <- suppressWarnings(as.numeric(val))
      if (is.na(val) || !nzchar(val) || is.na(parsed_rt) || !is.finite(parsed_rt) || parsed_rt <= 0) {
        stop("Invalid --max-runtime-sec: must be a positive finite number.", call. = FALSE)
      }
      cfg$max_runtime_sec <- parsed_rt; i <- i + 2L
    }
    else if (a == "--exec-mode")      { cfg$exec_mode <- tolower(val); i <- i + 2L }
    else if (a == "--date")           { cfg$live_date <- val; i <- i + 2L }
    else if (a == "--side")           { cfg$side <- tolower(val); i <- i + 2L }
    else { stop(sprintf("Unknown CLI argument: %s", a), call. = FALSE) }
  }
  validate_trader_config(cfg)
}

validate_trader_config <- function(cfg) {
  if (!(cfg$mode %in% c("replay", "live"))) {
    stop("Invalid --mode: must be 'replay' or 'live'.", call. = FALSE)
  }
  if (!(cfg$tier %in% c("T5", "T6"))) {
    stop("Invalid --tier: must be 'T5' (spread<=6c, edge>=5c) or 'T6' (spread<=4c, edge>=8c).", call. = FALSE)
  }
  if (is.na(cfg$kelly_mult) || cfg$kelly_mult <= 0 || cfg$kelly_mult > 0.05) {
    stop("ADR-045 RISK GUARDRAIL VIOLATION: --kelly must be in (0, 0.05] (recommended 0.02).", call. = FALSE)
  }
  if (is.na(cfg$cap_per_trade) || cfg$cap_per_trade <= 0 || cfg$cap_per_trade > 0.02) {
    stop("ADR-045 RISK GUARDRAIL VIOLATION: --cap must be in (0, 0.02] (recommended 0.005).", call. = FALSE)
  }
  if (is.na(cfg$max_daily_risk) || cfg$max_daily_risk <= 0 || cfg$max_daily_risk > 0.50) {
    stop("ADR-045 RISK GUARDRAIL VIOLATION: --max-daily-risk must be in (0, 0.50].", call. = FALSE)
  }
  if (is.na(cfg$slippage_c) || cfg$slippage_c < 0 || cfg$slippage_c > 5) {
    stop("Invalid --slippage-c: must be in [0, 5].", call. = FALSE)
  }
  if (identical(cfg$mode, "live") && cfg$slippage_c > 2) {
    stop("ADR-086 LIVE GUARDRAIL VIOLATION: --slippage-c must be <= 2 in live mode (EXP-088 proved ROI turns negative at 5c and 95% CI crosses 0 at 3c).", call. = FALSE)
  }
  if (is.null(cfg$max_contracts)) cfg$max_contracts <- NA_integer_
  if (identical(cfg$mode, "live") && is.na(cfg$max_contracts)) {
    cfg$max_contracts <- 25L
  }
  if (!is.na(cfg$max_contracts) && (cfg$max_contracts < 1L || (identical(cfg$mode, "live") && cfg$max_contracts > 50L))) {
    stop("ADR-090 LIVE DEPTH GUARDRAIL VIOLATION: --max-contracts must be in [1, 50] in live mode (default 25; EXP-090 proved Q_max=100 walks slippage past 2c and quadruples Max DD).", call. = FALSE)
  }
  if (is.na(cfg$min_vol_20m) || cfg$min_vol_20m < 0) {
    stop("Invalid --min-vol-20m: must be non-NA and >= 0.", call. = FALSE)
  }
  if (is.na(cfg$bankroll_init) || cfg$bankroll_init <= 0) {
    stop("Invalid --bankroll: must be > 0.", call. = FALSE)
  }
  if (is.na(cfg$out_dir) || !nzchar(cfg$out_dir) ||
      grepl("^(/|[A-Za-z]:)", cfg$out_dir) ||
      grepl("(^|/)\\.\\.(/|$)", cfg$out_dir) ||
      grepl("^(data/gold|site)(/|$)", cfg$out_dir)) {
    stop("ADR-021 GUARDRAIL VIOLATION: --out-dir must be a relative path outside data/gold and site.", call. = FALSE)
  }
  if (is.null(cfg$poll_sec))  cfg$poll_sec  <- 30.0
  if (is.null(cfg$max_runtime_sec)) cfg$max_runtime_sec <- NA_real_
  if (is.null(cfg$exec_mode)) cfg$exec_mode <- "paper"
  if (is.null(cfg$side))      cfg$side      <- "all"
  if (is.null(cfg$live_date)) cfg$live_date <- format(Sys.Date(), "%Y-%m-%d")
  if (is.null(cfg$once))      cfg$once      <- FALSE
  if (is.na(cfg$poll_sec) || cfg$poll_sec < 10 || cfg$poll_sec > 300) {
    stop("Invalid --poll-sec: must be in [10, 300].", call. = FALSE)
  }
  if (!is.na(cfg$max_runtime_sec) && (!is.finite(cfg$max_runtime_sec) || cfg$max_runtime_sec <= 0)) {
    stop("Invalid --max-runtime-sec: must be a positive finite number.", call. = FALSE)
  }
  if (identical(cfg$exec_mode, "live")) {
    stop("ADR-092 GUARDRAIL VIOLATION: --exec-mode live is blocked in paper trader until Spring Training 2027 latency gate passes (use 'paper', 'dry-run', or 'demo').", call. = FALSE)
  }
  if (!(cfg$exec_mode %in% c("paper", "dry-run", "demo"))) {
    stop("Invalid --exec-mode: must be 'paper', 'dry-run', or 'demo'.", call. = FALSE)
  }
  if (isTRUE(cfg$ignore_circuit_breaker) && !identical(cfg$exec_mode, "paper")) {
    stop("ADR-085 GUARDRAIL VIOLATION: --ignore-circuit-breaker is forbidden when --exec-mode != 'paper'.", call. = FALSE)
  }
  if (!(cfg$side %in% c("all", "no_only"))) {
    stop("Invalid --side: must be 'all' or 'no_only'.", call. = FALSE)
  }
  d_chk <- suppressWarnings(tryCatch(as.Date(cfg$live_date, format = "%Y-%m-%d"), error = function(e) as.Date(NA)))
  if (is.na(d_chk) || format(d_chk, "%Y-%m-%d") != as.character(cfg$live_date)) {
    stop("Invalid --date: must be YYYY-MM-DD.", call. = FALSE)
  }
  cfg$max_spread <- if (cfg$tier == "T5") 0.06 else 0.04
  cfg$min_edge   <- if (cfg$tier == "T5") 0.05 else 0.08
  cfg
}

#' Score and deduplicate live KXMLBKS checkpoint quotes into paper orders
score_and_select_orders <- function(quotes_df, cfg) {
  req <- c("game_pk", "game_date", "sp_mlbam", "inning", "strike",
           "p_model", "yes_bid", "yes_ask", "vol_20m")
  miss <- setdiff(req, names(quotes_df))
  if (length(miss) > 0L) {
    stop("score_and_select_orders(): missing required columns: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  slip <- cfg$slippage_c / 100.0
  fee_m <- cfg$fee_multiplier %||% 0.5   # KXMLBKS series fee_multiplier
  cand <- quotes_df |>
    mutate(spread = yes_ask - yes_bid) |>
    filter(
      !is.na(yes_bid), !is.na(yes_ask), !is.na(p_model),
      yes_bid > 0, yes_ask < 1, spread >= 0,
      spread <= cfg$max_spread,
      coalesce(vol_20m, 0.0) >= cfg$min_vol_20m
    ) |>
    mutate(
      p_yes_eff    = pmin(yes_ask + slip, 0.99),
      p_no_eff     = pmin((1.0 - yes_bid) + slip, 0.99),
      # Unrounded unit fee for screening (exact order-level round_up applied once n_c is sized)
      fee_yes_unit = mlbr::kalshi_taker_fee(p_yes_eff, multiplier = fee_m, contracts = 1L, round_up = FALSE),
      fee_no_unit  = mlbr::kalshi_taker_fee(p_no_eff,  multiplier = fee_m, contracts = 1L, round_up = FALSE),
      edge_yes     = p_model - (p_yes_eff + fee_yes_unit),
      edge_no      = (1.0 - p_model) - (p_no_eff + fee_no_unit),
      side         = ifelse(edge_yes >= edge_no, "YES", "NO"),
      edge         = pmax(edge_yes, edge_no),
      p_side       = ifelse(side == "YES", p_model, 1.0 - p_model),
      p_eff_side   = ifelse(side == "YES", p_yes_eff, p_no_eff),
      cost_unit_est = ifelse(side == "YES", p_yes_eff + fee_yes_unit, p_no_eff + fee_no_unit),
      top_of_book_size = if (all(c("yes_bid_size_fp", "yes_ask_size_fp") %in% names(quotes_df))) {
        ifelse(side == "YES", as.numeric(yes_ask_size_fp), as.numeric(yes_bid_size_fp))
      } else {
        NA_real_
      }
    ) |>
    filter(edge >= cfg$min_edge, cost_unit_est > 0.01, cost_unit_est < 0.99) |>
    group_by(game_pk, sp_mlbam, inning) |>
    slice_max(edge, n = 1L, with_ties = FALSE) |>
    ungroup()

  if ("ts_chk" %in% names(cand)) {
    cand <- cand |> arrange(game_date, ts_chk, game_pk, inning, sp_mlbam)
  } else {
    cand <- cand |> arrange(game_date, game_pk, inning, sp_mlbam)
  }
  cand
}

#' Strictly causal intraday sizing (max-daily-risk cap, zero y_out lookahead) + EOD settlement
size_and_settle_paper_orders <- function(orders_df, cfg) {
  if (nrow(orders_df) == 0L) {
    return(list(orders = tibble(), daily = tibble(), end_bankroll = cfg$bankroll_init))
  }
  if ("ts_chk" %in% names(orders_df)) {
    orders_df <- orders_df[order(orders_df$game_date, orders_df$ts_chk, orders_df$game_pk, orders_df$inning), , drop = FALSE]
  } else {
    orders_df <- orders_df[order(orders_df$game_date, orders_df$game_pk, orders_df$inning), , drop = FALSE]
  }

  days <- sort(unique(orders_df$game_date))
  bankroll <- cfg$bankroll_init
  peak <- bankroll
  out_orders <- vector("list", length(days))
  out_daily  <- vector("list", length(days))

  for (i in seq_along(days)) {
    sub <- orders_df[orders_df$game_date == days[i], , drop = FALSE]
    sod_b <- bankroll
    max_day_stake <- sod_b * cfg$max_daily_risk
    cum_day_stake <- 0.0

    sub$sod_bankroll <- sod_b
    sub$kelly_frac   <- 0.0
    sub$contracts    <- 0L
    sub$order_fee    <- 0.0
    sub$stake_usd    <- 0.0
    sub$pnl_usd      <- NA_real_
    sub$halted_cap   <- FALSE
    sub$capped_depth <- FALSE
    has_depth_col    <- "top_of_book_size" %in% names(sub)

    # Pass 1 (Strictly causal intraday): size orders using ONLY SOD bankroll & cumulative intraday stake
    for (j in seq_len(nrow(sub))) {
      p_win <- sub$p_side[j]
      p_eff <- sub$p_eff_side[j]
      c_est <- sub$cost_unit_est[j]
      if (is.na(p_win) || is.na(p_eff) || is.na(c_est) || c_est <= 0 || c_est >= 1) next

      f_full <- (p_win - c_est) / (1.0 - c_est)
      f_bet  <- min(max(f_full * cfg$kelly_mult, 0.0), cfg$cap_per_trade)
      target_stake <- sod_b * f_bet

      if (cum_day_stake + target_stake > max_day_stake + 1e-9) {
        sub$halted_cap[j] <- TRUE
        next
      }

      n_c <- as.integer(floor(target_stake / c_est))
      if (n_c <= 0L) next
      # Orderbook top-of-book depth cap (when live book size is available)
      if (has_depth_col && is.finite(sub$top_of_book_size[j])) {
        depth_cap <- as.integer(floor(max(sub$top_of_book_size[j], 0.0)))
        if (depth_cap <= 0L) {
          sub$capped_depth[j] <- TRUE
          next
        }
        if (n_c > depth_cap) {
          n_c <- depth_cap
          sub$capped_depth[j] <- TRUE
        }
      }
      # ADR-090 per-signal contract depth cap (prevents book-walking past 2c IOC boundary)
      if (!is.null(cfg$max_contracts) && !is.na(cfg$max_contracts) && n_c > cfg$max_contracts) {
        n_c <- as.integer(cfg$max_contracts)
        sub$capped_depth[j] <- TRUE
      }
      # Exact order-level Kalshi taker fee rounded up to nearest cent
      fee_ord <- mlbr::kalshi_taker_fee(p_eff, multiplier = cfg$fee_multiplier %||% 0.5, contracts = n_c, round_up = TRUE)
      actual_stake <- n_c * p_eff + fee_ord
      # Trim 1 contract if rounding pushed over per-trade cap
      while (n_c > 0L && actual_stake > sod_b * cfg$cap_per_trade + 1e-6) {
        n_c <- n_c - 1L
        fee_ord <- if (n_c > 0L) mlbr::kalshi_taker_fee(p_eff, multiplier = cfg$fee_multiplier %||% 0.5, contracts = n_c, round_up = TRUE) else 0.0
        actual_stake <- n_c * p_eff + fee_ord
      }
      if (n_c <= 0L) next

      sub$kelly_frac[j] <- f_bet
      sub$contracts[j]  <- n_c
      sub$order_fee[j]  <- fee_ord
      sub$stake_usd[j]  <- actual_stake
      cum_day_stake     <- cum_day_stake + actual_stake
    }

    # Pass 2 (End-of-day settlement): settle realized outcomes AFTER all intraday sizing is complete
    day_pnl <- 0.0
    if ("y_out" %in% names(sub)) {
      for (j in seq_len(nrow(sub))) {
        n_c <- sub$contracts[j]
        if (n_c <= 0L || is.na(sub$y_out[j])) next
        won <- ifelse(sub$side[j] == "YES", sub$y_out[j] == 1L, sub$y_out[j] == 0L)
        pnl <- if (won) (n_c * 1.0 - sub$stake_usd[j]) else -sub$stake_usd[j]
        sub$pnl_usd[j] <- pnl
        day_pnl <- day_pnl + pnl
      }
    }

    bankroll <- max(sod_b + day_pnl, 1.0)
    peak <- max(peak, bankroll)
    out_orders[[i]] <- sub
    out_daily[[i]] <- tibble(
      game_date    = days[i],
      n_signals    = nrow(sub),
      n_filled     = sum(sub$contracts > 0L),
      n_halted_cap = sum(sub$halted_cap),
      sod_bankroll = sod_b,
      day_stake    = cum_day_stake,
      day_pnl_usd  = day_pnl,
      eod_bankroll = bankroll,
      drawdown_pct = (bankroll - peak) / peak
    )
  }
  list(
    orders = bind_rows(out_orders),
    daily  = bind_rows(out_daily),
    end_bankroll = bankroll
  )
}


# Seasons the trader reads, derived from the dates instead of hardcoded years.
# `pool_prior = TRUE` (live mode) also uses last season's telemetry, so Opening
# Day has training data. The batter seed season is the one before the earliest
# season read, so no PA is counted twice (seed + telemetry).
resolve_trader_seasons <- function(lake, d_start, d_end = d_start, pool_prior = FALSE) {
  wanted <- seq.int(as.integer(format(as.Date(d_start), "%Y")),
                    as.integer(format(as.Date(d_end), "%Y")))
  candidates <- if (isTRUE(pool_prior)) c(min(wanted) - 1L, wanted) else wanted
  ts_root <- file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps")
  have <- candidates[dir.exists(file.path(ts_root, paste0("season=", candidates)))]
  if (length(have) == 0L) {
    stop(sprintf("No live_pitch_timestamps partition for season(s) %s under %s.",
                 paste(candidates, collapse = ", "), ts_root), call. = FALSE)
  }
  list(ts_seasons = have,
       sched_seasons = sort(unique(c(have, wanted))),
       seed_season = min(have) - 1L,
       ticker_yy = sprintf("%02d", wanted %% 100L))
}

# `use_snapshots = TRUE` (live mode) reads the newest dated copy written by
# R/ingest/snapshot_schedule_daily.R, because schedule-<season>.parquet is never refreshed
# (postponed games stay "Postponed", rescheduled games keep their old date). It falls back
# to schedule-<season>.parquet for a season with no snapshot. Replay keeps the static file
# so locked replays stay reproducible.
load_trader_schedule <- function(lake, seasons, use_snapshots = FALSE) {
  paths <- file.path(lake, "data/raw/mlbmeta", sprintf("schedule-%d.parquet", seasons))
  if (isTRUE(use_snapshots)) {
    roots <- unique(c(lake, Sys.getenv("MLBR_LAKE_ROOT"), mlbr::default_lake(), "."))
    snap_file <- file.path(roots[nzchar(roots)], "R/ingest/snapshot_schedule_daily.R")
    snap_file <- snap_file[file.exists(snap_file)][1]
    if (is.na(snap_file)) stop("R/ingest/snapshot_schedule_daily.R not found.", call. = FALSE)
    snap_env <- new.env(parent = globalenv())
    sys.source(snap_file, envir = snap_env)
    for (i in seq_along(seasons)) {
      snap <- snap_env$latest_schedule_snapshot(lake, seasons[i])
      if (!is.null(snap)) paths[i] <- snap
    }
  }
  missing <- paths[!file.exists(paths)]
  if (length(missing) > 0L) {
    stop(sprintf("Missing schedule file(s): %s", paste(missing, collapse = ", ")), call. = FALSE)
  }
  bind_rows(lapply(paths, function(p) {
    open_dataset(p) |>
      select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
      collect()
  })) |>
    mutate(game_date = as.Date(game_date)) |>
    distinct(game_pk, .keep_all = TRUE)
}

load_trader_live_ts <- function(lake, seasons) {
  bind_rows(lapply(seasons, function(s) {
    open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps", paste0("season=", s))) |>
      collect()
  }))
}

kalshi_ticker_year_sql <- function(ticker_yy) {
  paste0("(", paste(sprintf("ticker LIKE '%%-%s%%'", ticker_yy), collapse = " OR "), ")")
}

load_prior_season_batter_seed <- function(lake, season = 2025L) {  # default kept for models/53-56
  pat <- file.path(lake, sprintf("data/raw/statcast/statcast-%d-*.parquet", as.integer(season)))
  if (length(Sys.glob(pat)) == 0L) {
    warning(sprintf("No Statcast files for batter seed season %d; next3_k_prior falls back to league rate.", season),
            call. = FALSE)
    return(NULL)
  }
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbGetQuery(con, sprintf(
    "SELECT CAST(batter AS INTEGER) AS batter_id, COUNT(*) AS pa_seed, SUM(CASE WHEN events LIKE 'strikeout%%' THEN 1 ELSE 0 END) AS k_seed FROM read_parquet('%s', union_by_name=true) WHERE events IS NOT NULL AND batter IS NOT NULL GROUP BY 1",
    pat
  )) |> as_tibble()
}

# ADR-097 PitchNet-Bat batter K-resistance seed (exp097_batter_traits_2024_2026.parquet)
load_pitchnet_bat_batter_seed <- function(lake, season = 2025L) {
  p <- file.path(lake, "data/processed/exp097_batter_traits_2024_2026.parquet")
  if (!file.exists(p)) {
    message("PitchNet-Bat traits Parquet not found; falling back to raw prior-season Statcast batter seed.")
    return(load_prior_season_batter_seed(lake, season))
  }
  d <- arrow::read_parquet(p) |>
    filter(as.integer(game_year) == as.integer(season), !is.na(batter_id), n_pa > 0L)
  if (nrow(d) == 0L) {
    message(sprintf("No PitchNet-Bat rows for season %d; falling back to raw prior-season batter seed.", as.integer(season)))
    return(load_prior_season_batter_seed(lake, season))
  }
  d |>
    transmute(
      batter_id = as.integer(batter_id),
      pa_seed   = as.integer(pmax(n_pa, 1L)),
      k_adj     = pmin(pmax(k_rate - 0.18 * coalesce(b2b_resid_eb, 0.0) + 0.10 * coalesce(o_chase_resid_eb, 0.0), 0.05), 0.55),
      k_seed    = k_adj * pa_seed
    ) |>
    select(batter_id, pa_seed, k_seed)
}

# Spring training, exhibition and All-Star games are never traded or checked.
NON_COMPETITIVE_GAME_TYPES <- c("S", "E", "A")

# Pitch telemetry starts in 2026; every season=YYYY partition is read, so a new season needs no edit.
load_live_pitches <- function(lake) {
  open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps")) |>
    collect() |>
    select(-any_of("season"))
}

load_live_schedule <- function(lake) {
  files <- Sys.glob(file.path(lake, "data/raw/mlbmeta/schedule-*.parquet"))
  files <- files[as.integer(sub("^.*schedule-([0-9]{4})\\.parquet$", "\\1", files)) >= 2026L]
  if (length(files) == 0L) stop("No schedule-YYYY.parquet (2026+) in the lake.", call. = FALSE)
  bind_rows(lapply(files, function(f) {
    read_parquet(f, col_select = c("game_pk", "official_date", "teams_home_team_id", "teams_away_team_id")) |>
      transmute(game_pk, game_date = as.Date(official_date), teams_home_team_id, teams_away_team_id)
  })) |>
    distinct(game_pk, .keep_all = TRUE)
}

UNIFIED_V21_TERMS <- c("pn21_csw_post", "pn21_wh_post", "pn21_k_p", "pn21_ew_post", "pn21_ent_post", "c99_mu_k")

ensure_batter_priors_csv <- function(lake, prior_season) {
  yr <- as.integer(prior_season)
  if (is.na(yr) || yr < 2020L) return(NULL)
  out_csv <- file.path(lake, "data", "gold", sprintf("batter_priors_%d.csv", yr))
  if (file.exists(out_csv)) return(out_csv)
  lcon <- mlbr::lake_duckdb(lake)
  on.exit(DBI::dbDisconnect(lcon, shutdown = TRUE), add = TRUE)
  bp_df <- DBI::dbGetQuery(lcon, sprintf("
    SELECT
      CAST(batter AS BIGINT) AS batter_id,
      CAST((COALESCE(SUM(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN TRY_CAST(bat_speed AS DOUBLE) END), 0.0) + 30.0 * 71.5) /
           (COUNT(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN 1 END) + 30.0) AS DOUBLE) AS bat_speed_prior,
      CAST((COALESCE(SUM(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN TRY_CAST(swing_length AS DOUBLE) END), 0.0) + 30.0 * 7.3) /
           (COUNT(CASE WHEN TRY_CAST(bat_speed AS DOUBLE) >= 55.0 THEN 1 END) + 30.0) AS DOUBLE) AS swing_length_prior,
      CAST((COALESCE(SUM(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) IS NOT NULL THEN TRY_CAST(launch_speed AS DOUBLE) END), 0.0) + 30.0 * 88.5) /
           (COUNT(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) IS NOT NULL THEN 1 END) + 30.0) AS DOUBLE) AS ev_prior,
      CAST((COALESCE(SUM(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) >= 95.0 THEN 1.0 ELSE 0.0 END), 0.0) + 30.0 * 0.38) /
           (COUNT(CASE WHEN description = 'hit_into_play' AND TRY_CAST(launch_speed AS DOUBLE) IS NOT NULL THEN 1 END) + 30.0) AS DOUBLE) AS hardhit_prior
    FROM v_statcast
    WHERE game_year = %d AND game_type = 'R' AND batter IS NOT NULL
    GROUP BY 1
    ORDER BY 1
  ", yr))
  if (nrow(bp_df) == 0L) return(NULL)
  dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(bp_df, out_csv, row.names = FALSE)
  out_csv
}

# ADR-074: the whiff and called-strike heads are conditional (on swing / on take),
# so CSW is their swing-weighted marginal, never their sum.
PN21_CSW_SQL <- "p.pn21_p_swing * p.pn21_p_whiff + (1.0 - p.pn21_p_swing) * p.pn21_p_cs"

pn21_inning_sql <- function(yr_sql, csw_expr = PN21_CSW_SQL) {
  sprintf("
    WITH p_inn AS (
      SELECT CAST(p.game_pk AS INTEGER) AS game_pk, CAST(p.pitcher AS INTEGER) AS sp_mlbam,
             CASE WHEN s.inning_topbot = 'Top' THEN 'top' ELSE 'bottom' END AS half_inning,
             CAST(s.inning AS INTEGER) AS inning, COUNT(*) AS n_p,
             SUM(%s) AS sum_csw, SUM(p.pn21_p_whiff) AS sum_whiff,
             SUM(p.pn21_p_k) AS sum_k, SUM(p.pn21_ewoba_bip) AS sum_ewoba, SUM(p.pn21_next_entropy) AS sum_ent
      FROM v_statcast_pitchnet_v21 p
      INNER JOIN v_statcast s ON p.game_year = s.game_year AND p.game_pk = s.game_pk
        AND p.at_bat_number = s.at_bat_number AND p.pitch_number = s.pitch_number
      WHERE p.game_year IN (%s) AND p.game_type = 'R' AND s.inning BETWEEN 1 AND 5
      GROUP BY p.game_pk, p.pitcher, s.inning_topbot, s.inning
    )
    SELECT game_pk, sp_mlbam, half_inning, inning,
      SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_n_cum,
      SUM(sum_csw) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) / SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_csw_cum,
      SUM(sum_whiff) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) / SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_whiff_cum,
      SUM(sum_k) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) / SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_k_cum,
      SUM(sum_ewoba) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) / SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_ewoba_cum,
      SUM(sum_ent) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) / SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_ent_cum
    FROM p_inn
  ", csw_expr, yr_sql)
}

# Scorer output -> per-inning join frame. The scorer's `pn21_csw_cum` is the legacy
# sum of conditional heads, so the model reads `pn21_csw_marginal_cum`.
clean_pn21_live <- function(pn21_raw) {
  if (!("pn21_csw_marginal_cum" %in% names(pn21_raw))) {
    stop("PitchNet v2.1 scorer output lacks pn21_csw_marginal_cum.", call. = FALSE)
  }
  pn21_raw |>
    transmute(
      game_pk        = as.integer(game_pk),
      sp_mlbam       = as.integer(pitcher_id),
      half_inning    = tolower(as.character(half_inning)),
      inning         = as.integer(inning),
      pn21_n_cum     = as.numeric(pn21_n_cum),
      pn21_csw_cum   = as.numeric(pn21_csw_marginal_cum),
      pn21_whiff_cum = as.numeric(pn21_whiff_cum),
      pn21_k_cum     = as.numeric(pn21_k_cum),
      pn21_ewoba_cum = as.numeric(pn21_ewoba_cum),
      pn21_ent_cum   = as.numeric(pn21_ent_cum)
    ) |>
    distinct(game_pk, sp_mlbam, half_inning, inning, .keep_all = TRUE)
}

load_unified_v21_training_context <- function(lake, seasons_int) {
  seasons_int <- sort(unique(as.integer(seasons_int)))
  seasons_int <- seasons_int[is.finite(seasons_int)]
  if (length(seasons_int) == 0L) stop("load_unified_v21_training_context(): seasons_int is empty.", call. = FALSE)
  yr_sql <- paste(seasons_int, collapse = ", ")
  lcon <- mlbr::lake_duckdb(lake)
  on.exit(DBI::dbDisconnect(lcon, shutdown = TRUE), add = TRUE)
  pn21_inn <- DBI::dbGetQuery(lcon, pn21_inning_sql(yr_sql)) |> as_tibble()

  c99_paths <- vapply(
    seasons_int,
    function(yr) file.path(lake, sprintf("data/processed/exp069_arm_preds_%d.parquet", yr)),
    character(1)
  )
  c99_paths <- c99_paths[file.exists(c99_paths)]
  c99_k <- if (length(c99_paths) > 0L) {
    c99_raw <- bind_rows(lapply(c99_paths, read_parquet)) |> filter(arm == "D2_Orthogonal_OAA")
    bind_rows(
      c99_raw |> transmute(game_pk = as.integer(game_id), half_inning = "top", c99_mu_k = as.numeric(mean_home_sp_k)),
      c99_raw |> transmute(game_pk = as.integer(game_id), half_inning = "bottom", c99_mu_k = as.numeric(mean_away_sp_k))
    ) |>
      distinct(game_pk, half_inning, .keep_all = TRUE)
  } else {
    tibble(game_pk = integer(), half_inning = character(), c99_mu_k = numeric())
  }
  list(pn21_inn = pn21_inn, c99_k = c99_k)
}

# League prior for pn21_whiff_cum, which is P(whiff | swing) (EXP-075).
PN21_PRIOR_WH <- 0.389

compute_sp_pn21_priors <- function(chk_joined, latest_only = FALSE) {
  base <- chk_joined |>
    filter(!is.na(pn21_n_cum)) |>
    group_by(sp_mlbam, game_date, game_pk) |>
    summarise(
      p_e   = max(pn21_n_cum),
      csw_e = pn21_csw_cum[which.max(inning)] * max(pn21_n_cum),
      wh_e  = pn21_whiff_cum[which.max(inning)] * max(pn21_n_cum),
      ew_e  = pn21_ewoba_cum[which.max(inning)] * max(pn21_n_cum),
      .groups = "drop"
    )
  if (isTRUE(latest_only)) {
    return(
      base |>
        group_by(sp_mlbam) |>
        summarise(
          pn21_dyn_csw = (sum(csw_e) + 150 * 0.285) / (sum(p_e) + 150),
          pn21_dyn_wh  = (sum(wh_e)  + 150 * PN21_PRIOR_WH) / (sum(p_e) + 150),
          pn21_dyn_ew  = (sum(ew_e)  + 150 * 0.315) / (sum(p_e) + 150),
          .groups = "drop"
        )
    )
  }
  base |>
    group_by(sp_mlbam, game_date) |>
    summarise(p = sum(p_e), csw = sum(csw_e), wh = sum(wh_e), ew = sum(ew_e), .groups = "drop") |>
    arrange(sp_mlbam, game_date) |>
    group_by(sp_mlbam) |>
    mutate(
      cp = cumsum(p) - p, cc = cumsum(csw) - csw, cw = cumsum(wh) - wh, ce = cumsum(ew) - ew,
      pn21_dyn_csw = (cc + 150 * 0.285) / (cp + 150),
      pn21_dyn_wh  = (cw + 150 * PN21_PRIOR_WH) / (cp + 150),
      pn21_dyn_ew  = (ce + 150 * 0.315) / (cp + 150)
    ) |>
    ungroup() |>
    select(sp_mlbam, game_date, pn21_dyn_csw, pn21_dyn_wh, pn21_dyn_ew)
}

attach_unified_v21_features <- function(chk_df, pn21_inn, c99_k = NULL, sp_pn21_prior_df = NULL) {
  d <- chk_df |>
    mutate(
      game_pk     = as.integer(game_pk),
      sp_mlbam    = as.integer(sp_mlbam),
      half_inning = tolower(as.character(half_inning)),
      inning      = as.integer(inning)
    ) |>
    left_join(pn21_inn, by = c("game_pk", "sp_mlbam", "half_inning", "inning"))

  if (!is.null(c99_k) && nrow(c99_k) > 0L) {
    d <- d |> left_join(c99_k, by = c("game_pk", "half_inning"))
  } else if (!("c99_mu_k" %in% names(d))) {
    d$c99_mu_k <- NA_real_
  }

  if (is.null(sp_pn21_prior_df)) {
    pr_u <- compute_sp_pn21_priors(d, latest_only = FALSE)
    d <- d |> left_join(pr_u, by = c("sp_mlbam", "game_date"))
  } else {
    d <- d |> left_join(sp_pn21_prior_df, by = "sp_mlbam")
  }

  d |>
    mutate(
      pn21_n       = coalesce(as.numeric(pn21_n_cum), 0.0),
      pn21_dyn_csw = coalesce(as.numeric(pn21_dyn_csw), 0.285),
      pn21_dyn_wh  = coalesce(as.numeric(pn21_dyn_wh),  PN21_PRIOR_WH),
      pn21_dyn_ew  = coalesce(as.numeric(pn21_dyn_ew),  0.315),
      pn21_csw_post = (pn21_n * coalesce(as.numeric(pn21_csw_cum),   pn21_dyn_csw) + 40 * pn21_dyn_csw) / (pn21_n + 40),
      pn21_wh_post  = (pn21_n * coalesce(as.numeric(pn21_whiff_cum), pn21_dyn_wh)  + 40 * pn21_dyn_wh)  / (pn21_n + 40),
      pn21_k_p      = coalesce(as.numeric(pn21_k_cum), 0.055),
      pn21_ew_post  = (pn21_n * coalesce(as.numeric(pn21_ewoba_cum), pn21_dyn_ew)  + 40 * pn21_dyn_ew)  / (pn21_n + 40),
      pn21_ent_post = (pn21_n * coalesce(as.numeric(pn21_ent_cum),   1.35)         + 40 * 1.35)         / (pn21_n + 40),
      c99_mu_k      = coalesce(as.numeric(c99_mu_k), as.numeric(mu_so))
    )
}

run_historical_replay <- function(cfg, lake = mlbr::default_lake()) {
  d_start <- as.Date(cfg$start_date)
  d_end   <- as.Date(cfg$end_date)
  if (is.na(d_start) || is.na(d_end) || d_end < d_start) {
    stop("Invalid replay date range.", call. = FALSE)
  }

  cat(sprintf("=== LIVE KXMLBKS PAPER TRADER [REPLAY %s to %s | Tier=%s | Kelly=%.3fx | Cap=%.2f%% | Slip=+%.1fc] ===\n",
              d_start, d_end, cfg$tier, cfg$kelly_mult, cfg$cap_per_trade * 100, cfg$slippage_c))

  seasons <- resolve_trader_seasons(lake, d_start, d_end, pool_prior = FALSE)
  sched <- load_trader_schedule(lake, seasons$sched_seasons)

  live_ts <- load_trader_live_ts(lake, seasons$ts_seasons) |>
    mutate(
      game_date = as.Date(game_date),
      ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts) else as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))
    )

  # Identify starting pitchers strictly via earliest (at_bat_index, pitch_number) per (game_pk, half_inning)
  sp_keys <- live_ts |>
    filter(inning == 1L) |>
    arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
    group_by(game_pk, half_inning) |>
    summarise(sp_mlbam = as.integer(first(pitcher_id)), .groups = "drop")

  bp_feat <- mlbr::bullpen_workload_features(live_ts, sched)
  bat_seed <- if (isTRUE(cfg$pitchnet_bat_seed)) {
    load_pitchnet_bat_batter_seed(lake, seasons$seed_season)
  } else {
    load_prior_season_batter_seed(lake, seasons$seed_season)
  }
  pkt_feat <- mlbr::lineup_pocket_k_features(live_ts, batter_seed_df = bat_seed, innings = 1:5)
  chk_bio <- mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = sp_keys, innings = 1:5) |>
    mutate(game_date = as.Date(game_date), sp_mlbam = as.integer(sp_mlbam),
           half_inning = tolower(as.character(half_inning))) |>
    left_join(bp_feat |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d),
              by = c("game_pk", "half_inning")) |>
    left_join(pkt_feat |> select(game_pk, half_inning, inning, next3_k_prior),
              by = c("game_pk", "half_inning", "inning")) |>
    mutate(
      bp_pitches_3d = coalesce(bp_pitches_3d, 0.0),
      bp_pitches_7d = coalesce(bp_pitches_7d, 0.0),
      next3_k_prior = coalesce(next3_k_prior, 0.224)
    )

  # Strictly causal (d < t) starter-only K rate, CSW & Whiff prior (EXP-050 / ADR-048)
  sp_prior <- chk_bio |>
    group_by(sp_mlbam, game_date, game_pk) |>
    summarise(bf = max(final_bf), k = max(actual_so), csw = max(csw_so_far),
              whiff = max(whiff_so_far), p = max(pitches_so_far), .groups = "drop") |>
    group_by(sp_mlbam, game_date) |>
    summarise(bf = sum(bf), k = sum(k), csw = sum(csw), whiff = sum(whiff), p = sum(p), .groups = "drop") |>
    arrange(sp_mlbam, game_date) |>
    group_by(sp_mlbam) |>
    mutate(
      cum_bf = cumsum(bf) - bf, cum_k = cumsum(k) - k,
      cum_p  = cumsum(p) - p,   cum_csw = cumsum(csw) - csw,
      cum_whiff = cumsum(whiff) - whiff,
      dyn_k     = (cum_k + 60 * 0.225) / (cum_bf + 60),
      dyn_csw   = (cum_csw + 150 * 0.285) / (cum_p + 150),
      dyn_whiff = (cum_whiff + 150 * 0.115) / (cum_p + 150),
      mu_so     = pmax(dyn_k * 22.0, 2.0)
    ) |>
    ungroup() |>
    select(sp_mlbam, game_date, dyn_k, dyn_csw, dyn_whiff, mu_so)

  chk_all <- chk_bio |>
    left_join(sp_prior, by = c("sp_mlbam", "game_date")) |>
    mutate(
      dyn_k     = coalesce(dyn_k, 0.225),
      dyn_csw   = coalesce(dyn_csw, 0.285),
      dyn_whiff = coalesce(dyn_whiff, 0.115),
      mu_so     = coalesce(mu_so, 4.8)
    )

  tr_df <- chk_all |> filter(game_date < d_start)
  re_df <- chk_all |> filter(game_date >= d_start, game_date <= d_end)
  if (nrow(tr_df) < 500L) stop("Insufficient strictly pre-replay training checkpoints.", call. = FALSE)
  if (nrow(re_df) == 0L)  stop("No checkpoints found in replay date window.", call. = FALSE)

  cat(sprintf("Strictly causal starter-only train max_date=%s (n=%d) | Replay window=%s..%s (n=%d)\n",
              max(tr_df$game_date), nrow(tr_df), min(re_df$game_date), max(re_df$game_date), nrow(re_df)))

  surv <- mlbr::fit_live_hook_survival(train_df = tr_df, newdata = re_df, cross_fit = TRUE, n_folds = 5L)
  re_df$mu_rem    <- mlbr::apply_september_k_calibration(surv$predictions$mu_rem, re_df$inning, re_df$game_date, enabled = isTRUE(cfg$september_cal))
  re_df$theta_rem <- surv$predictions$theta_rem
  re_df$alpha_nb  <- 1.0 / pmax(re_df$theta_rem, 0.25)
  re_df$mu_rem_u21   <- NA_real_
  re_df$alpha_nb_u21 <- NA_real_

  # ADR-070: Opt-in Unified PitchNet v2.1 + C99 GameSimulator v2 50/50 Blend (K5)
  if (isTRUE(cfg$unified_v21)) {
    u21_res <- tryCatch({
      u21_ctx <- load_unified_v21_training_context(lake, seasons$ts_seasons)
      chk_u <- attach_unified_v21_features(chk_all, u21_ctx$pn21_inn, c99_k = u21_ctx$c99_k)
      tr_u <- chk_u |> filter(game_date < d_start)
      re_u <- chk_u |> filter(game_date >= d_start, game_date <= d_end)
      surv_u <- mlbr::fit_live_hook_survival(
        train_df = tr_u, newdata = re_u, cross_fit = TRUE, n_folds = 5L,
        stage2_extra_terms = UNIFIED_V21_TERMS
      )
      mu_u <- mlbr::apply_september_k_calibration(
        surv_u$predictions$mu_rem, re_df$inning, re_df$game_date,
        enabled = isTRUE(cfg$september_cal)
      )
      list(mu = mu_u, alpha = 1.0 / pmax(surv_u$predictions$theta_rem, 0.25))
    }, error = function(e) {
      warning(sprintf("Unified v2.1 replay blend unavailable (falling back to M4): %s", conditionMessage(e)), call. = FALSE)
      NULL
    })
    if (!is.null(u21_res)) {
      re_df$mu_rem_u21   <- u21_res$mu
      re_df$alpha_nb_u21 <- u21_res$alpha
      cat("Unified v2.1 (K5 50/50 Blend: M4 + Silver PitchNet v2.1 + C99 c99_mu_k) ACTIVE.\n")
    }
  }

  half_ts <- live_ts |>
    filter(!is.na(ts_epoch)) |>
    group_by(game_pk, inning, half_inning) |>
    summarise(ts_chk = max(ts_epoch), .groups = "drop")
  re_df <- re_df |>
    select(-any_of("ts_chk")) |>
    left_join(half_ts, by = c("game_pk", "inning", "half_inning")) |>
    filter(!is.na(ts_chk))

  con <- dbConnect(duckdb())
  on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)

  mdir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market/series=KXMLBKS")
  cdir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS")

  mkts <- dbGetQuery(con, sprintf("
    SELECT ticker, event_ticker, yes_sub_title, floor_strike, result
    FROM read_parquet('%s/*.parquet', union_by_name=true)
    WHERE %s AND result IN ('yes', 'no') AND floor_strike IS NOT NULL
  ", mdir, kalshi_ticker_year_sql(seasons$ticker_yy))) |> as_tibble()

  # Starter-only crosswalk (disambiguates duplicate reliever names like Yunior Marte)
  cw <- live_ts |>
    inner_join(sp_keys, by = c("game_pk", "half_inning")) |>
    filter(as.integer(pitcher_id) == sp_mlbam, !is.na(pitcher_name)) |>
    distinct(sp_mlbam, pitcher_name) |>
    mutate(name_key = mlbr::normalize_pitcher_key(pitcher_name)) |>
    group_by(name_key) |>
    filter(n() == 1L) |>
    ungroup()

  ev_suf <- sub("^KXMLBKS-", "", mkts$event_ticker)
  mkts <- mkts |>
    mutate(
      game_date = as.Date(substr(ev_suf, 1, 7), format = "%y%b%d"),
      name_key  = mlbr::normalize_pitcher_key(trimws(sub(":.*$", "", yes_sub_title))),
      strike    = as.numeric(floor_strike),
      y_out     = as.integer(result == "yes")
    ) |>
    filter(game_date >= d_start, game_date <= d_end) |>
    inner_join(cw |> select(name_key, sp_mlbam), by = "name_key") |>
    # Disambiguate doubleheaders: drop any (sp_mlbam, game_date) that maps to >1 event_ticker
    group_by(sp_mlbam, game_date) |>
    filter(n_distinct(event_ticker) == 1L) |>
    ungroup()

  # Also ensure 1 unique game_pk per (sp_mlbam, game_date) in re_df
  re_unique <- re_df |>
    group_by(sp_mlbam, game_date) |>
    filter(n_distinct(game_pk) == 1L) |>
    ungroup()

  joined <- re_unique |>
    select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, mu_rem, alpha_nb, mu_rem_u21, alpha_nb_u21) |>
    inner_join(mkts |> select(ticker, sp_mlbam, game_date, strike, y_out),
               by = c("sp_mlbam", "game_date"), relationship = "many-to-many")

  # Paper fill: first quote in the 2-minute window starting this long after the half-inning ends.
  fill_lag <- as.integer(cfg$fill_lag_sec %||% 60L)
  duckdb::duckdb_register(con, "tmp_rep", joined |> select(ticker, game_pk, sp_mlbam, inning, ts_chk) |> distinct())
  snaps <- dbGetQuery(con, sprintf("
    WITH c AS (
      SELECT ticker, TRY_CAST(ts AS BIGINT) AS ts,
             CASE WHEN TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) > 1.0 THEN TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) / 100.0 ELSE TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) END AS yb,
             CASE WHEN TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) > 1.0 THEN TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) / 100.0 ELSE TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) END AS ya,
             COALESCE(TRY_CAST(volume AS DOUBLE), 0.0) AS vol
      FROM read_parquet('%s/*.parquet', union_by_name=true)
      WHERE ticker IN (SELECT DISTINCT ticker FROM tmp_rep)
    ),
    post AS (
      SELECT k.ticker, k.game_pk, k.sp_mlbam, k.inning, c.yb, c.ya,
             ROW_NUMBER() OVER (PARTITION BY k.ticker, k.game_pk, k.sp_mlbam, k.inning ORDER BY c.ts ASC) AS rn
      FROM tmp_rep k INNER JOIN c ON k.ticker = c.ticker
      WHERE c.ts >= k.ts_chk + %d AND c.ts <= k.ts_chk + %d
        AND c.yb IS NOT NULL AND c.ya IS NOT NULL AND c.yb > 0 AND c.ya < 1 AND c.ya >= c.yb
    ),
    pre_vol AS (
      SELECT k.ticker, k.game_pk, k.sp_mlbam, k.inning, SUM(c.vol) AS vol_20m
      FROM tmp_rep k INNER JOIN c ON k.ticker = c.ticker
      WHERE c.ts >= k.ts_chk - 1200 AND c.ts <= k.ts_chk
      GROUP BY 1, 2, 3, 4
    )
    SELECT p.ticker, p.game_pk, p.sp_mlbam, p.inning,
           p.yb AS yes_bid, p.ya AS yes_ask, COALESCE(v.vol_20m, 0.0) AS vol_20m
    FROM post p
    LEFT JOIN pre_vol v
      ON p.ticker = v.ticker AND p.game_pk = v.game_pk AND p.sp_mlbam = v.sp_mlbam AND p.inning = v.inning
    WHERE p.rn = 1
  ", cdir, fill_lag, fill_lag + 120L)) |> as_tibble()
  duckdb::duckdb_unregister(con, "tmp_rep")

  quotes <- joined |>
    inner_join(snaps, by = c("ticker", "game_pk", "sp_mlbam", "inning")) |>
    mutate(
      p_m4    = mlbr::live_count_prop_prob(k_so_far, mu_rem, strike, overdispersion = alpha_nb),
      p_u21   = ifelse(is.finite(mu_rem_u21),
                       mlbr::live_count_prop_prob(k_so_far, mu_rem_u21, strike, overdispersion = alpha_nb_u21),
                       p_m4),
      p_model = if (isTRUE(cfg$unified_v21)) 0.50 * p_m4 + 0.50 * p_u21 else p_m4
    )

  selected <- score_and_select_orders(quotes, cfg)
  if (identical(cfg$side, "no_only")) selected <- selected |> filter(side == "NO")
  settled  <- size_and_settle_paper_orders(selected, cfg)

  dir.create(file.path(lake, cfg$out_dir), recursive = TRUE, showWarnings = FALSE)
  write_parquet(settled$daily, file.path(lake, cfg$out_dir, "live_kprop_daily_summary.parquet"))

  tot_stake <- sum(settled$orders$stake_usd, na.rm = TRUE)
  tot_pnl   <- sum(settled$orders$pnl_usd,   na.rm = TRUE)
  cat(sprintf("Replay complete: %d deduplicated paper orders | Stake=$%.2f | Net PnL=$%.2f (ROI=%+.2f%%) | End Bankroll=$%.2f\n",
              nrow(settled$orders), tot_stake, tot_pnl,
              if (tot_stake > 0) 100 * tot_pnl / tot_stake else 0,
              settled$end_bankroll))
  print(settled$daily)
  invisible(list(
    train_max_date = max(tr_df$game_date),
    n_train_rows   = nrow(tr_df),
    orders         = settled$orders,
    daily          = settled$daily,
    quotes         = quotes
  ))
}


# ==============================================================================
# LIVE PAPER-ONLY POLLING DAEMON (Read-Only MLB Stats API + Kalshi Public API)
# ==============================================================================
# NEVER submits live orders. NEVER requires or uses Kalshi API auth keys.
# All HTTP requests are injected via `http_get` for deterministic mocked testing.

`%||%` <- function(a, b) if (!is.null(a)) a else b

default_http_get <- function(url, timeout_sec = 10) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Package 'jsonlite' is required for live polling.", call. = FALSE)
  }
  cmd <- sprintf("curl -sS --fail --max-time %d %s", as.integer(timeout_sec), shQuote(url))
  raw_txt <- suppressWarnings(system(cmd, intern = TRUE))
  status <- attr(raw_txt, "status")
  if (!is.null(status) && status != 0L) {
    stop(sprintf("HTTP GET failed (exit %d) for URL: %s", status, url), call. = FALSE)
  }
  jsonlite::fromJSON(paste(raw_txt, collapse = "\n"), simplifyVector = FALSE)
}

fetch_mlb_live_schedule <- function(game_date = Sys.Date(), http_get = default_http_get) {
  d_str <- format(as.Date(game_date), "%Y-%m-%d")
  url <- sprintf("https://statsapi.mlb.com/api/v1/schedule?sportId=1&date=%s", d_str)
  js <- http_get(url)
  dates <- js$dates
  if (is.null(dates) || length(dates) == 0L) {
    return(tibble(game_pk = integer(), game_date = as.Date(character()), game_type = character(),
                  abstract_state = character(), detailed_state = character(),
                  home_team_id = integer(), away_team_id = integer()))
  }
  rows <- list()
  for (dt in dates) {
    games <- dt$games
    if (is.null(games)) next
    for (g in games) {
      rows[[length(rows) + 1L]] <- tibble(
        game_pk        = as.integer(g$gamePk %||% NA_integer_),
        game_date      = as.Date(d_str),
        game_type      = as.character(g$gameType %||% ""),
        abstract_state = as.character(g$status$abstractGameState %||% ""),
        detailed_state = as.character(g$status$detailedState %||% ""),
        home_team_id   = as.integer(g$teams$home$team$id %||% NA_integer_),
        away_team_id   = as.integer(g$teams$away$team$id %||% NA_integer_)
      )
    }
  }
  if (length(rows) == 0L) {
    return(tibble(game_pk = integer(), game_date = as.Date(character()), game_type = character(),
                  abstract_state = character(), detailed_state = character(),
                  home_team_id = integer(), away_team_id = integer()))
  }
  bind_rows(rows) |> distinct(game_pk, .keep_all = TRUE)
}

fetch_mlb_live_game_pitches <- function(game_pk, game_date = Sys.Date(), http_get = default_http_get) {
  d_arg <- as.Date(game_date)
  url <- sprintf("https://statsapi.mlb.com/api/v1.1/game/%d/feed/live", as.integer(game_pk))
  js <- http_get(url)
  mlbr::parse_mlb_live_feed_pitches(js, game_pk = as.integer(game_pk)) |>
    mutate(game_date = d_arg)
}

fetch_mlb_live_game_bundle <- function(game_pk, game_date = Sys.Date(), http_get = default_http_get) {
  d_arg <- as.Date(game_date)
  url <- sprintf("https://statsapi.mlb.com/api/v1.1/game/%d/feed/live", as.integer(game_pk))
  js <- http_get(url)
  list(
    pitches       = mlbr::parse_mlb_live_feed_pitches(js, game_pk = as.integer(game_pk)) |>
                      mutate(game_date = d_arg),
    batting_order = mlbr::parse_mlb_live_feed_batting_order(js, game_pk = as.integer(game_pk))
  )
}

resolve_paper_out_dir <- function(lake, out_dir) {
  if (!nzchar(lake) || grepl("^(/|[A-Za-z]:)", out_dir)) out_dir else file.path(lake, out_dir)
}

# Start-of-day bankroll for sizing: initial bankroll plus paper PnL settled before as_of_date (ADR-045
# caps are defined against SOD bankroll, and the replay compounds it the same way).
resolve_sod_bankroll <- function(out_dir, bankroll_init, as_of_date) {
  settle_path <- file.path(out_dir, "live_kprop_daily_settlement.parquet")
  if (!file.exists(settle_path)) return(bankroll_init)
  daily <- arrow::read_parquet(settle_path)
  pnl <- sum(daily$settled_pnl_usd[as.Date(daily$game_date) < as.Date(as_of_date)], na.rm = TRUE)
  max(bankroll_init + pnl, 1.0)
}

# Read-only pre-flight check against EOD settled ledger health (R/report_paper_trading.R)
check_paper_circuit_breaker <- function(out_dir,
                                        bankroll_init = 10000.0,
                                        dd_warn = -0.12,
                                        dd_halt = -0.25,
                                        dd5_warn = -0.08,
                                        lake = mlbr::default_lake()) {
  settle_path <- file.path(out_dir, "live_kprop_daily_settlement.parquet")
  if (!file.exists(settle_path)) {
    return(list(status = "OK", reason = "No prior settled ledger found (fresh start).", health = NULL))
  }
  daily <- arrow::read_parquet(settle_path)
  if (is.null(daily) || nrow(daily) == 0L) {
    return(list(status = "OK", reason = "Settled ledger empty.", health = NULL))
  }
  rpt_env <- new.env(parent = globalenv())
  rpt_file <- if (nzchar(lake) && file.exists(file.path(lake, "R/report_paper_trading.R"))) {
    file.path(lake, "R/report_paper_trading.R")
  } else {
    "R/report_paper_trading.R"
  }
  if (!file.exists(rpt_file)) {
    stop(sprintf("Required circuit-breaker reporter missing: %s", rpt_file), call. = FALSE)
  }
  sys.source(rpt_file, envir = rpt_env)
  h <- rpt_env$compute_paper_health(
    daily,
    bankroll_init = bankroll_init,
    dd_warn       = dd_warn,
    dd_halt       = dd_halt,
    dd5_warn      = dd5_warn
  )
  reason <- sprintf("circuit_status=%s | cur_dd=%.2f%% | cur_5d_dd=%.2f%% | shafer_E=%.2f | kill_E=%.2f | bankroll=$%.2f",
                    h$circuit_status[1L], 100 * h$cur_dd[1L], 100 * h$cur_5d_dd[1L],
                    h$shafer_e_val[1L], h$shafer_kill_e[1L], h$end_bankroll[1L])
  list(status = as.character(h$circuit_status[1L]), reason = reason, health = h)
}

# Fix #2: Compute max_outs strictly on starter pitches (pitcher_id == sp_mlbam)
# so mid-inning reliever hooks are NEVER emitted as completed starter checkpoints.
detect_completed_sp_checkpoints <- function(live_pitches_df, max_inning = 5L) {
  empty_out <- tibble(game_pk = integer(), half_inning = character(), inning = integer(),
                      sp_mlbam = integer(), sp_name = character(), ts_chk = numeric())
  if (is.null(live_pitches_df) || nrow(live_pitches_df) == 0L) return(empty_out)
  p <- live_pitches_df |>
    mutate(
      game_pk     = as.integer(game_pk),
      inning      = as.integer(inning),
      half_inning = tolower(as.character(half_inning)),
      pitcher_id  = as.integer(pitcher_id),
      ts_epoch    = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts)
                    else suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
    )
  sp_keys <- p |>
    filter(inning == 1L) |>
    arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
    group_by(game_pk, half_inning) |>
    summarise(sp_mlbam = first(pitcher_id),
              sp_name  = as.character(first(pitcher_name)),
              .groups  = "drop")
  if (nrow(sp_keys) == 0L) return(empty_out)

  p |>
    inner_join(sp_keys, by = c("game_pk", "half_inning")) |>
    filter(pitcher_id == sp_mlbam, inning >= 1L, inning <= as.integer(max_inning)) |>
    group_by(game_pk, half_inning, inning, sp_mlbam, sp_name) |>
    summarise(
      max_outs = suppressWarnings(max(as.integer(outs_after), na.rm = TRUE)),
      ts_chk   = suppressWarnings(max(ts_epoch, na.rm = TRUE)),
      .groups  = "drop"
    ) |>
    filter(is.finite(max_outs), max_outs >= 3L, is.finite(ts_chk)) |>
    select(game_pk, half_inning, inning, sp_mlbam, sp_name, ts_chk) |>
    arrange(ts_chk, game_pk, inning)
}

fetch_kalshi_open_kprop_markets <- function(series_ticker = "KXMLBKS",
                                            status = "open",
                                            max_pages = 5L,
                                            http_get = default_http_get) {
  parse_px <- function(dol_val, cent_val) {
    v <- suppressWarnings(as.numeric(dol_val %||% NA_real_))
    if (is.na(v)) v <- suppressWarnings(as.numeric(cent_val %||% NA_real_))
    if (!is.na(v) && v > 1.0) v <- v / 100.0
    v
  }
  rows <- list()
  cursor <- NULL
  for (pg in seq_len(as.integer(max_pages))) {
    url <- sprintf("https://api.elections.kalshi.com/trade-api/v2/markets?series_ticker=%s&status=%s&limit=200",
                   series_ticker, status)
    if (!is.null(cursor) && nzchar(cursor)) {
      url <- paste0(url, "&cursor=", utils::URLencode(cursor, reserved = TRUE))
    }
    js <- http_get(url)
    mkts <- js$markets
    if (is.null(mkts) || length(mkts) == 0L) break
    for (m in mkts) {
      yb <- parse_px(m$yes_bid_dollars, m$yes_bid)
      ya <- parse_px(m$yes_ask_dollars, m$yes_ask)
      vol <- suppressWarnings(as.numeric(m$volume_fp %||% m$volume %||% 0.0))
      if (is.na(vol)) vol <- 0.0
      yb_sz <- suppressWarnings(as.numeric(m$yes_bid_size_fp %||% m$yes_bid_size %||% NA_real_))
      ya_sz <- suppressWarnings(as.numeric(m$yes_ask_size_fp %||% m$yes_ask_size %||% NA_real_))
      rows[[length(rows) + 1L]] <- tibble(
        ticker          = as.character(m$ticker %||% ""),
        event_ticker    = as.character(m$event_ticker %||% ""),
        status          = as.character(m$status %||% ""),
        yes_sub_title   = as.character(m$yes_sub_title %||% ""),
        strike          = suppressWarnings(as.numeric(m$floor_strike %||% NA_real_)),
        yes_bid         = yb,
        yes_ask         = ya,
        yes_bid_size_fp = yb_sz,
        yes_ask_size_fp = ya_sz,
        vol_20m         = vol
      )
    }
    cursor <- js$cursor
    if (is.null(cursor) || !nzchar(cursor)) break
  }
  if (length(rows) == 0L) {
    return(tibble(ticker = character(), event_ticker = character(), status = character(),
                  yes_sub_title = character(), strike = numeric(),
                  yes_bid = numeric(), yes_ask = numeric(),
                  yes_bid_size_fp = numeric(), yes_ask_size_fp = numeric(),
                  vol_20m = numeric()))
  }
  bind_rows(rows) |> filter(!is.na(strike), !is.na(yes_bid), !is.na(yes_ask))
}

#' Optionally route sized KXMLBKS orders to python/execution/ (dry-run or Kalshi Demo Sandbox)
dispatch_kprop_orders_to_adapter <- function(orders_df,
                                             cfg,
                                             lake = mlbr::default_lake(),
                                             cb_health = NULL,
                                             cum_stake_before = 0.0,
                                             submit_fn = NULL) {
  exec_mode <- tolower(cfg$exec_mode %||% "paper")
  if (exec_mode == "paper" || is.null(orders_df) || nrow(orders_df) == 0L) {
    return(orders_df)
  }
  if (!(exec_mode %in% c("dry-run", "demo"))) {
    stop(sprintf("Unsupported exec_mode '%s' in dispatch_kprop_orders_to_adapter().", exec_mode), call. = FALSE)
  }

  if (is.null(submit_fn)) {
    bridge_path <- if (file.exists("R/execution_bridge.R")) {
      "R/execution_bridge.R"
    } else if (file.exists("../R/execution_bridge.R")) {
      "../R/execution_bridge.R"
    } else {
      file.path(lake, "R/execution_bridge.R")
    }
    bridge_env <- new.env(parent = globalenv())
    sys.source(bridge_path, envir = bridge_env)
    build_fn  <- bridge_env$build_kalshi_order_intent
    submit_fn <- function(intent) {
      bridge_env$submit_kalshi_order_intent(intent, mode = exec_mode, lake_root = lake)
    }
  } else {
    build_fn <- function(...) list(...)
  }

  sod_b <- if (is.null(cfg$sod_bankroll)) cfg$bankroll_init else cfg$sod_bankroll
  kill_e <- if (!is.null(cb_health) && "shafer_kill_e" %in% names(cb_health)) as.numeric(cb_health$shafer_kill_e[1L]) else 1.0
  n_days <- if (!is.null(cb_health) && "n_days" %in% names(cb_health)) as.integer(cb_health$n_days[1L]) else 0L
  cb_st  <- if (!is.null(cb_health) && "circuit_status" %in% names(cb_health)) as.character(cb_health$circuit_status[1L]) else "OK"
  if (!is.finite(kill_e)) kill_e <- 1.0
  if (is.na(n_days)) n_days <- 0L
  if (is.na(cb_st) || !nzchar(cb_st)) cb_st <- "OK"

  orders_df$exec_mode     <- exec_mode
  orders_df$exec_status   <- NA_character_
  orders_df$exec_order_id <- NA_character_

  running_stake <- as.numeric(cum_stake_before %||% 0.0)
  max_slip_c <- min(2L, max(0L, as.integer(round(as.numeric(cfg$slippage_c %||% 1.0)))))
  for (j in seq_len(nrow(orders_df))) {
    side_j <- toupper(as.character(orders_df$side[j]))
    raw_q <- if (side_j == "YES") as.numeric(orders_df$yes_ask[j]) * 100.0
             else (1.0 - as.numeric(orders_df$yes_bid[j])) * 100.0
    best_q <- max(1L, min(99L, as.integer(round(raw_q))))
    raw_lim <- as.integer(round(as.numeric(orders_df$p_eff_side[j]) * 100.0))
    lim_p  <- max(best_q, min(99L, best_q + max_slip_c, raw_lim))
    cid    <- sprintf("kxmlbks-%d-%d-i%d-%s",
                      as.integer(orders_df$game_pk[j]),
                      as.integer(orders_df$sp_mlbam[j]),
                      as.integer(orders_df$inning[j]),
                      tolower(side_j))
    res_j <- tryCatch({
      intent <- build_fn(
        client_order_id     = cid,
        series_ticker       = "KXMLBKS",
        ticker              = as.character(orders_df$ticker[j]),
        side                = side_j,
        count               = as.integer(orders_df$contracts[j]),
        limit_price_cents   = lim_p,
        best_quote_cents    = best_q,
        expected_fee_usd    = as.numeric(orders_df$order_fee[j]),
        sod_bankroll_usd    = as.numeric(sod_b),
        cum_daily_stake_usd = running_stake,
        shafer_kill_e       = kill_e,
        n_settled_days      = n_days,
        circuit_status      = cb_st
      )
      submit_fn(intent)
    }, error = function(e) {
      warning(sprintf("Execution adapter (%s) rejected/failed order %s: %s",
                      exec_mode, cid, conditionMessage(e)), call. = FALSE)
      list(status = "ERROR", order_id = NA_character_)
    })
    orders_df$exec_status[j]   <- as.character(res_j$status %||% "UNKNOWN")
    orders_df$exec_order_id[j] <- as.character(res_j$order_id %||% NA_character_)
    if (!identical(orders_df$exec_status[j], "ERROR")) {
      running_stake <- running_stake + as.numeric(orders_df$stake_usd[j])
    }
  }
  orders_df
}

# Execute one strictly read-only, deduplicated, freshness-guarded live poll cycle
run_live_paper_poll_cycle <- function(cfg,
                                      fit_obj,
                                      sp_prior_df,
                                      bp_df,
                                      ledger_path,
                                      game_date = Sys.Date(),
                                      http_get = default_http_get,
                                      hist_pitches_df = NULL,
                                      batter_seed_df = NULL,
                                      seen_path = paste0(ledger_path, ".seen.rds"),
                                      now_utc = as.numeric(Sys.time()),
                                      max_age_sec = 180.0,
                                      min_age_sec = 60.0,
                                      pitchnet_scorer = mlbr::score_live_pitchnet_checkpoints,
                                      fit_obj_u21 = NULL,
                                      sp_pn21_prior_df = NULL,
                                      c99_k_df = NULL,
                                      pitchnet_v21_scorer = mlbr::score_live_pitchnet_v21_checkpoints,
                                      batter_priors_path = NULL,
                                      lake = mlbr::default_lake()) {
  d_today <- as.Date(game_date)
  sched <- fetch_mlb_live_schedule(d_today, http_get = http_get)
  live_games <- sched |> filter(abstract_state == "Live", !(game_type %in% NON_COMPETITIVE_GAME_TYPES))
  if (nrow(live_games) == 0L) {
    return(list(status = "NO_LIVE_GAMES", n_live_games = 0L, n_new_orders = 0L, orders = tibble()))
  }

  # Fix #1: Persist ALL evaluated checkpoint keys (not just filled orders)
  existing_ledger <- if (file.exists(ledger_path)) read_parquet(ledger_path) else tibble()
  seen_file_keys  <- if (file.exists(seen_path)) as.character(readRDS(seen_path)) else character()
  ledger_keys     <- if (nrow(existing_ledger) > 0L) {
    paste(existing_ledger$game_pk, existing_ledger$sp_mlbam, existing_ledger$inning, sep = "_")
  } else character()
  seen_keys <- unique(c(seen_file_keys, ledger_keys))
  cum_stake_today <- if (nrow(existing_ledger) > 0L && "stake_usd" %in% names(existing_ledger)) {
    ok_rows <- as.Date(existing_ledger$game_date) == d_today
    if ("exec_status" %in% names(existing_ledger)) {
      ok_rows <- ok_rows & (is.na(existing_ledger$exec_status) | existing_ledger$exec_status != "ERROR")
    }
    sum(existing_ledger$stake_usd[ok_rows], na.rm = TRUE)
  } else 0.0

  # Fix #4: Log warning on per-game feed fetch failure (never silently swallow)
  bundle_list <- lapply(live_games$game_pk, function(gpk) {
    tryCatch(fetch_mlb_live_game_bundle(gpk, d_today, http_get = http_get),
             error = function(e) {
               warning(sprintf("Live feed fetch failed for game_pk=%d: %s", gpk, conditionMessage(e)), call. = FALSE)
               NULL
             })
  })
  bundle_list <- Filter(function(x) !is.null(x) && !is.null(x$pitches) && nrow(x$pitches) > 0L, bundle_list)
  if (length(bundle_list) == 0L) {
    return(list(status = "NO_LIVE_PITCHES", n_live_games = nrow(live_games), n_new_orders = 0L, orders = tibble()))
  }
  live_pitches <- bind_rows(lapply(bundle_list, `[[`, "pitches"))
  live_bo      <- bind_rows(lapply(bundle_list, `[[`, "batting_order"))
  all_done <- detect_completed_sp_checkpoints(live_pitches, max_inning = 5L) |>
    mutate(chk_key = paste(game_pk, sp_mlbam, inning, sep = "_"))

  new_chks <- all_done |> filter(!(chk_key %in% seen_keys))
  if (nrow(new_chks) == 0L) {
    return(list(status = "NO_NEW_CHECKPOINTS", n_live_games = nrow(live_games), n_new_orders = 0L, orders = tibble()))
  }

  # Fix #1: every checkpoint that finishes evaluation (including stale and 0-order ones)
  # is persisted so it is NEVER re-evaluated against future market prices. It is recorded
  # only on completion: if a request errors, the next poll retries it, still bounded by
  # the freshness cutoff below.
  # Checkpoints younger than min_age_sec are left unrecorded for a later poll: the audited
  # replay only enters in [ts_chk + 60s, ts_chk + 180s].
  too_young <- is.finite(max_age_sec) & (now_utc - new_chks$ts_chk) < min_age_sec &
    (now_utc - new_chks$ts_chk) >= -60.0
  young_keys <- new_chks$chk_key[too_young]
  new_chks <- new_chks[!too_young, , drop = FALSE]
  if (nrow(new_chks) == 0L && length(young_keys) > 0L) {
    return(list(status = "AWAITING_ENTRY_WINDOW", n_live_games = nrow(live_games), n_new_orders = 0L, orders = tibble()))
  }
  finish <- function(status, orders = tibble()) {
    dir.create(dirname(seen_path), recursive = TRUE, showWarnings = FALSE)
    saveRDS(unique(c(seen_keys, new_chks$chk_key)), seen_path)
    list(status = status, n_live_games = nrow(live_games), n_new_orders = nrow(orders), orders = orders)
  }

  # Fix #1b: Enforce freshness cutoff on ts_chk (prevent scoring stale innings after restart)
  fresh_chks <- new_chks |>
    filter(!is.finite(max_age_sec) | ((now_utc - ts_chk) <= max_age_sec & (now_utc - ts_chk) >= min_age_sec))
  if (nrow(fresh_chks) == 0L) {
    return(finish("STALE_CHECKPOINTS_SKIPPED"))
  }

  # Fix #3: Combine strictly causal prior-start history (d < d_today) for active starters
  # so cross-start biomech deltas (dv_ff, dspin_ff, dext_ff, drel_drift) match training!
  active_sps <- unique(fresh_chks$sp_mlbam)
  sp_keys_live <- fresh_chks |> distinct(game_pk, half_inning, sp_mlbam)
  if (!is.null(hist_pitches_df) && nrow(hist_pitches_df) > 0L) {
    hist_sub <- hist_pitches_df |>
      filter(as.integer(pitcher_id) %in% active_sps, as.Date(game_date) < d_today)
    hist_keys <- hist_sub |>
      filter(inning == 1L) |>
      arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
      group_by(game_pk, half_inning) |>
      summarise(sp_mlbam = as.integer(first(pitcher_id)), .groups = "drop")
    common_cols <- intersect(names(hist_sub), names(live_pitches))
    comb_pitches <- bind_rows(hist_sub[, common_cols, drop = FALSE],
                              live_pitches[, common_cols, drop = FALSE])
    comb_keys <- bind_rows(hist_keys, sp_keys_live) |> distinct(game_pk, half_inning, .keep_all = TRUE)
    bio_all <- mlbr::pitch_biomech_fatigue_features(comb_pitches, sp_keys_df = comb_keys, innings = 1:5)
  } else {
    bio_all <- mlbr::pitch_biomech_fatigue_features(live_pitches, sp_keys_df = sp_keys_live, innings = 1:5)
  }

  # Fix #2b: Guard against 0-row / 0-col return from pitch_biomech_fatigue_features()
  if (is.null(bio_all) || nrow(bio_all) == 0L || !("sp_mlbam" %in% names(bio_all))) {
    return(finish("NO_ELIGIBLE_BIOMECH"))
  }

  sp_join_cols <- intersect(c("sp_mlbam", "dyn_k", "dyn_csw", "dyn_whiff", "mu_so"), names(sp_prior_df))
  # ts_chk comes from fresh_chks; a second copy here would be renamed ts_chk.x/.y by the join.
  bio_live <- bio_all |>
    select(-any_of("ts_chk")) |>
    mutate(game_date = as.Date(game_date), sp_mlbam = as.integer(sp_mlbam)) |>
    filter(game_date == d_today) |>
    inner_join(fresh_chks |> select(game_pk, half_inning, inning, sp_mlbam, sp_name, ts_chk),
               by = c("game_pk", "half_inning", "inning", "sp_mlbam")) |>
    left_join(sp_prior_df |> select(all_of(sp_join_cols)), by = "sp_mlbam") |>
    left_join(bp_df |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d),
              by = c("game_pk", "half_inning")) |>
    mutate(
      dyn_k         = coalesce(dyn_k, 0.225),
      dyn_csw       = coalesce(dyn_csw, 0.285),
      mu_so         = coalesce(mu_so, 4.8),
      bp_pitches_3d = coalesce(bp_pitches_3d, 0.0),
      bp_pitches_7d = coalesce(bp_pitches_7d, 0.0)
    )
  if (isTRUE(fit_obj$used_whiff) || ("dyn_whiff" %in% names(bio_live))) {
    if (!("dyn_whiff" %in% names(bio_live))) bio_live$dyn_whiff <- NA_real_
    bio_live$dyn_whiff <- coalesce(bio_live$dyn_whiff, 0.115)
  }
  if (isTRUE(fit_obj$used_next3)) {
    bo_arg <- if (nrow(live_bo) > 0L) live_bo else NULL
    pkt_live <- mlbr::lineup_pocket_k_features(live_pitches, batter_seed_df = batter_seed_df,
                                               batting_order_df = bo_arg, innings = 1:5)
    bio_live <- bio_live |>
      mutate(half_inning = tolower(as.character(half_inning))) |>
      left_join(pkt_live |> select(game_pk, half_inning, inning, next3_k_prior),
                by = c("game_pk", "half_inning", "inning")) |>
      mutate(next3_k_prior = coalesce(next3_k_prior, 0.224))
  }
  if (nrow(bio_live) == 0L) {
    return(finish("NO_ELIGIBLE_BIOMECH"))
  }

  preds <- mlbr::predict_live_hook_survival(fit_obj, bio_live)
  sc <- bio_live
  sc$p_hook_next <- preds$p_hook_next
  sc$e_rem_bf    <- preds$e_rem_bf
  sc$csw_post    <- preds$csw_post
  sc$k_post      <- preds$k_post
  sc$whiff_post  <- preds$whiff_post
  sc$mu_rem      <- mlbr::apply_september_k_calibration(preds$mu_rem, sc$inning, rep(d_today, nrow(sc)), enabled = isTRUE(cfg$september_cal))
  sc$alpha_nb    <- 1.0 / fit_obj$theta_rem
  sc$mu_rem_u21   <- NA_real_
  sc$alpha_nb_u21 <- NA_real_

  # ADR-070: Opt-in real-time Pure-ONNX PitchNet v2.1 + C99 Unified K5 50/50 Blend
  if (isTRUE(cfg$unified_v21)) {
    if (is.null(fit_obj_u21)) {
      warning("Unified v2.1 enabled in live mode without fitted `fit_obj_u21` (falling back to M4).", call. = FALSE)
    } else {
      u21_live <- tryCatch({
        pn21_raw <- if (!is.null(batter_priors_path) && "batter_priors_path" %in% names(formals(pitchnet_v21_scorer))) {
          pitchnet_v21_scorer(live_pitches, max_inning = 5L, batter_priors_path = batter_priors_path)
        } else {
          pitchnet_v21_scorer(live_pitches, max_inning = 5L)
        }
        if (is.null(pn21_raw) || !is.data.frame(pn21_raw) || nrow(pn21_raw) == 0L) {
          stop("PitchNet v2.1 ONNX scorer returned 0 rows", call. = FALSE)
        }
        pn21_clean <- clean_pn21_live(pn21_raw)
        bio_u21 <- attach_unified_v21_features(
          bio_live, pn21_clean, c99_k = c99_k_df, sp_pn21_prior_df = sp_pn21_prior_df
        )
        p_u21 <- mlbr::predict_live_hook_survival(fit_obj_u21, bio_u21)
        mu_u <- mlbr::apply_september_k_calibration(
          p_u21$mu_rem, bio_u21$inning, rep(d_today, nrow(bio_u21)),
          enabled = isTRUE(cfg$september_cal)
        )
        list(mu = mu_u, alpha = 1.0 / pmax(p_u21$theta_rem, 0.25))
      }, error = function(e) {
        warning(sprintf("Unified v2.1 live ONNX scoring failed (falling back to M4): %s", conditionMessage(e)), call. = FALSE)
        NULL
      })
      if (!is.null(u21_live)) {
        sc$mu_rem_u21   <- u21_live$mu
        sc$alpha_nb_u21 <- u21_live$alpha
      }
    }
  }

  # ADR-054: Opt-in real-time PitchNet shadow tracking (strictly read-only diagnostic;
  # NEVER modifies M4_Base mu_rem, p_model, edge, or order sizing).
  if (isTRUE(cfg$pitchnet_shadow)) {
    pn_req <- c("game_pk", "pitcher_id", "half_inning", "inning",
                "pn_n_pitches_cum", "pn_csw_p_cum", "pn_whiff_p_cum",
                "pn_k_p_cum", "pn_csw_delta_inn")
    sc_joined <- tryCatch({
      pn_df <- pitchnet_scorer(live_pitches, max_inning = 5L)
      if (is.null(pn_df) || !is.data.frame(pn_df) || nrow(pn_df) == 0L) {
        warning("PitchNet shadow scorer returned 0 rows (continuing with NA shadow columns).", call. = FALSE)
        NULL
      } else if (!all(pn_req %in% names(pn_df))) {
        warning(sprintf("PitchNet shadow scorer returned unexpected schema (missing: %s); continuing with NA shadow columns.",
                        paste(setdiff(pn_req, names(pn_df)), collapse = ", ")), call. = FALSE)
        NULL
      } else {
        pn_clean <- pn_df |>
          transmute(
            game_pk          = as.integer(game_pk),
            sp_mlbam         = as.integer(pitcher_id),
            half_inning      = tolower(as.character(half_inning)),
            inning           = as.integer(inning),
            pn_n_pitches_cum = as.integer(pn_n_pitches_cum),
            pn_csw_p_cum     = as.numeric(pn_csw_p_cum),
            pn_whiff_p_cum   = as.numeric(pn_whiff_p_cum),
            pn_k_p_cum       = as.numeric(pn_k_p_cum),
            pn_csw_delta_inn = as.numeric(pn_csw_delta_inn)
          ) |>
          distinct(game_pk, sp_mlbam, half_inning, inning, .keep_all = TRUE)
        sc |>
          mutate(half_inning = tolower(as.character(half_inning))) |>
          left_join(pn_clean, by = c("game_pk", "sp_mlbam", "half_inning", "inning"))
      }
    }, error = function(e) {
      warning(sprintf("PitchNet shadow scoring failed (continuing with M4_Base only): %s",
                      conditionMessage(e)), call. = FALSE)
      NULL
    })
    if (!is.null(sc_joined)) {
      sc <- sc_joined
    } else {
      sc$pn_n_pitches_cum <- NA_integer_
      sc$pn_csw_p_cum     <- NA_real_
      sc$pn_whiff_p_cum   <- NA_real_
      sc$pn_k_p_cum       <- NA_real_
      sc$pn_csw_delta_inn <- NA_real_
    }
  }

  open_mkts <- fetch_kalshi_open_kprop_markets("KXMLBKS", status = "open", http_get = http_get)
  if (nrow(open_mkts) == 0L) {
    return(finish("NO_OPEN_MARKETS"))
  }

  sc_u <- sc |>
    mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
    group_by(name_key) |>
    filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |>
    ungroup()

  # Fix #5 + Review B-P2-1: Parse event_date AND away/home team codes from event_ticker
  # so same-name pitchers in different games can never cross-match even if one market is halted.
  kalshi_to_mlb_id <- c(
    ARI = 109L, AZ = 109L, ATL = 144L, ATH = 133L, OAK = 133L, BAL = 110L, BOS = 111L,
    CHC = 112L, CIN = 113L, CLE = 114L, COL = 115L, CWS = 145L, CHW = 145L, DET = 116L,
    HOU = 117L, KC = 118L, KCR = 118L, LAA = 108L, LAD = 119L, MIA = 146L, MIL = 158L,
    MIN = 142L, NYM = 121L, NYY = 147L, PHI = 143L, PIT = 134L, SD = 135L, SDP = 135L,
    SEA = 136L, SF = 137L, SFG = 137L, STL = 138L, TB = 139L, TBR = 139L, TEX = 140L,
    TOR = 141L, WSH = 120L, WSN = 120L
  )
  ev_parsed <- mlbr::parse_kalshi_event_ticker(open_mkts$event_ticker)
  ev_suf <- sub("^KXMLBKS-", "", open_mkts$event_ticker)
  mkts_u <- open_mkts |>
    mutate(
      event_date = suppressWarnings(as.Date(substr(ev_suf, 1, 7), format = "%y%b%d")),
      name_key   = mlbr::normalize_pitcher_key(trimws(sub(":.*$", "", yes_sub_title))),
      ev_away_id = unname(kalshi_to_mlb_id[ev_parsed$away_code]),
      ev_home_id = unname(kalshi_to_mlb_id[ev_parsed$home_code])
    ) |>
    filter(!is.na(event_date), event_date == d_today) |>
    group_by(name_key) |>
    filter(n_distinct(event_ticker) == 1L) |>
    ungroup()

  quotes <- sc_u |>
    left_join(live_games |> select(game_pk, away_team_id, home_team_id), by = "game_pk") |>
    inner_join(mkts_u, by = "name_key", relationship = "many-to-many") |>
    filter(
      is.na(ev_away_id) | is.na(ev_home_id) | is.na(away_team_id) | is.na(home_team_id) |
      (ev_away_id == away_team_id & ev_home_id == home_team_id)
    ) |>
    mutate(
      p_m4    = mlbr::live_count_prop_prob(k_so_far, mu_rem, strike, overdispersion = alpha_nb),
      p_u21   = ifelse(is.finite(mu_rem_u21) & is.finite(alpha_nb_u21),
                       mlbr::live_count_prop_prob(k_so_far, mu_rem_u21, strike, overdispersion = alpha_nb_u21),
                       NA_real_),
      p_model = ifelse(is.finite(p_u21), 0.5 * p_m4 + 0.5 * p_u21, p_m4)
    )

  if (nrow(quotes) == 0L) {
    return(finish("NO_MATCHED_QUOTES"))
  }

  sel <- score_and_select_orders(quotes, cfg)
  if (identical(cfg$side, "no_only")) sel <- sel |> filter(side == "NO")
  if (nrow(sel) == 0L) {
    return(finish("NO_QUALIFYING_EDGES"))
  }

  sod_bankroll <- if (is.null(cfg$sod_bankroll)) cfg$bankroll_init else cfg$sod_bankroll
  rem_risk_frac <- max(cfg$max_daily_risk - cum_stake_today / sod_bankroll, 0.0)
  cfg_cycle <- cfg
  cfg_cycle$bankroll_init <- sod_bankroll
  cfg_cycle$max_daily_risk <- rem_risk_frac
  sized <- size_and_settle_paper_orders(sel, cfg_cycle)
  new_ord <- sized$orders |>
    filter(contracts > 0L) |>
    mutate(logged_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
           paper_only = tolower(cfg$exec_mode %||% "paper") %in% c("paper", "dry-run"))

  if (nrow(new_ord) > 0L && !identical(tolower(cfg$exec_mode %||% "paper"), "paper")) {
    new_ord <- dispatch_kprop_orders_to_adapter(
      new_ord, cfg,
      lake = lake,
      cb_health = cfg$cb_health,
      cum_stake_before = cum_stake_today
    )
  }

  if (nrow(new_ord) > 0L) {
    dir.create(dirname(ledger_path), recursive = TRUE, showWarnings = FALSE)
    out_ledger <- if (nrow(existing_ledger) > 0L) bind_rows(existing_ledger, new_ord) else new_ord
    tmp_ledger <- sprintf("%s.tmp.%d", ledger_path, Sys.getpid())
    write_parquet(out_ledger, tmp_ledger, compression = "zstd")
    if (!file.rename(tmp_ledger, ledger_path)) {
      unlink(tmp_ledger)
      stop(sprintf("Atomic rename failed writing paper ledger: %s", ledger_path), call. = FALSE)
    }
  }

  finish("OK", new_ord)
}

# Startup check: a daemon fed by a stale lake still produces orders, with bullpen workload and
# pitcher history silently wrong, so refuse to start instead.
check_live_inputs <- function(d_today, sched, live_ts, http_get = default_http_get) {
  d_today <- as.Date(d_today)
  api_games <- function(d) {
    tryCatch(
      fetch_mlb_live_schedule(d, http_get = http_get) |>
        filter(!(game_type %in% NON_COMPETITIVE_GAME_TYPES)),
      error = function(e) {
        warning(sprintf("Could not verify lake inputs for %s: %s", d, conditionMessage(e)), call. = FALSE)
        NULL
      })
  }
  today <- api_games(d_today)
  if (!is.null(today) && nrow(today) > 0L && !any(today$game_pk %in% sched$game_pk)) {
    stop("Lake schedule has none of today's games; run R/ingest/snapshot_schedule_daily.R.", call. = FALSE)
  }
  prior <- api_games(d_today - 1L)
  if (is.null(prior) || nrow(prior) == 0L) return(invisible(TRUE))
  done <- prior |>
    filter(abstract_state == "Final", !grepl("^(Postponed|Cancelled|Suspended)", detailed_state))
  n_missing <- sum(!(done$game_pk %in% live_ts$game_pk))
  if (n_missing == 0L) return(invisible(TRUE))
  msg <- sprintf("Lake is missing pitch data for %d of %d games completed on %s; run R/ingest/ingest_live_timestamps_daily.R.",
                 n_missing, nrow(done), d_today - 1L)
  if (n_missing == nrow(done)) stop(msg, call. = FALSE)
  warning(msg, call. = FALSE)
  invisible(FALSE)
}

run_live_paper_daemon <- function(cfg,
                                  lake = mlbr::default_lake(),
                                  http_get = default_http_get,
                                  pitchnet_scorer = mlbr::score_live_pitchnet_checkpoints,
                                  pitchnet_v21_scorer = mlbr::score_live_pitchnet_v21_checkpoints) {
  t_daemon_start <- proc.time()[["elapsed"]]
  d_today <- as.Date(cfg$live_date)
  cb_health_init <- NULL
  if (!isTRUE(cfg$ignore_circuit_breaker)) {
    cb <- check_paper_circuit_breaker(resolve_paper_out_dir(lake, cfg$out_dir), bankroll_init = cfg$bankroll_init, lake = if (nzchar(lake)) lake else mlbr::default_lake())
    cb_health_init <- cb$health
    if (identical(cb$status, "HALT")) {
      cat(sprintf("[%s] CIRCUIT BREAKER HALT: %s — refusing to poll or log new paper orders.\n",
                  format(Sys.time(), "%H:%M:%S"), cb$reason))
      return(invisible(list(status = "CIRCUIT_BREAKER_HALT", reason = cb$reason,
                            n_live_games = 0L, n_new_orders = 0L, orders = tibble())))
    } else if (identical(cb$status, "WARN")) {
      cat(sprintf("[%s] CIRCUIT BREAKER WARN: %s — continuing in dry-run paper mode.\n",
                  format(Sys.time(), "%H:%M:%S"), cb$reason))
    }
  }
  cfg$cb_health <- cb_health_init
  cfg$sod_bankroll <- resolve_sod_bankroll(resolve_paper_out_dir(lake, cfg$out_dir), cfg$bankroll_init, d_today)
  cat(sprintf("Start-of-day paper bankroll: $%.2f\n", cfg$sod_bankroll))
  cat(sprintf("=== LIVE KXMLBKS PAPER DAEMON [Date=%s | Tier=%s | Side=%s | Once=%s | Poll=%ds | DRY-RUN ONLY] ===\n",
              d_today, cfg$tier, cfg$side, cfg$once, as.integer(cfg$poll_sec)))

  # Pool last season's telemetry so Opening Day still has a training set.
  seasons <- resolve_trader_seasons(lake, d_today, pool_prior = TRUE)
  sched <- load_trader_schedule(lake, seasons$sched_seasons, use_snapshots = TRUE)

  live_ts <- load_trader_live_ts(lake, seasons$ts_seasons) |>
    mutate(game_date = as.Date(game_date)) |>
    filter(game_date < d_today)
  check_live_inputs(d_today, sched, live_ts, http_get = http_get)

  sp_keys <- live_ts |>
    filter(inning == 1L) |>
    arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
    group_by(game_pk, half_inning) |>
    summarise(sp_mlbam = as.integer(first(pitcher_id)), .groups = "drop")

  bp_feat <- mlbr::bullpen_workload_features(live_ts, sched)
  bat_seed <- if (isTRUE(cfg$pitchnet_bat_seed)) {
    load_pitchnet_bat_batter_seed(lake, seasons$seed_season)
  } else {
    load_prior_season_batter_seed(lake, seasons$seed_season)
  }
  pkt_feat <- mlbr::lineup_pocket_k_features(live_ts, batter_seed_df = bat_seed, innings = 1:5)
  chk_bio <- mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = sp_keys, innings = 1:5) |>
    mutate(game_date = as.Date(game_date), sp_mlbam = as.integer(sp_mlbam),
           half_inning = tolower(as.character(half_inning))) |>
    left_join(bp_feat |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d),
              by = c("game_pk", "half_inning")) |>
    left_join(pkt_feat |> select(game_pk, half_inning, inning, next3_k_prior),
              by = c("game_pk", "half_inning", "inning")) |>
    mutate(bp_pitches_3d = coalesce(bp_pitches_3d, 0.0), bp_pitches_7d = coalesce(bp_pitches_7d, 0.0),
           next3_k_prior = coalesce(next3_k_prior, 0.224))

  sp_prior_all <- chk_bio |>
    group_by(sp_mlbam, game_date, game_pk) |>
    summarise(bf = max(final_bf), k = max(actual_so), csw = max(csw_so_far),
              whiff = max(whiff_so_far), p = max(pitches_so_far), .groups = "drop") |>
    group_by(sp_mlbam, game_date) |>
    summarise(bf = sum(bf), k = sum(k), csw = sum(csw), whiff = sum(whiff), p = sum(p), .groups = "drop") |>
    arrange(sp_mlbam, game_date) |>
    group_by(sp_mlbam) |>
    mutate(
      cum_bf = cumsum(bf) - bf, cum_k = cumsum(k) - k,
      cum_p  = cumsum(p) - p,   cum_csw = cumsum(csw) - csw,
      cum_whiff = cumsum(whiff) - whiff,
      dyn_k     = (cum_k + 60 * 0.225) / (cum_bf + 60),
      dyn_csw   = (cum_csw + 150 * 0.285) / (cum_p + 150),
      dyn_whiff = (cum_whiff + 150 * 0.115) / (cum_p + 150),
      mu_so     = pmax(dyn_k * 22.0, 2.0)
    ) |>
    ungroup()

  tr_df <- chk_bio |>
    left_join(sp_prior_all |> select(sp_mlbam, game_date, dyn_k, dyn_csw, dyn_whiff, mu_so),
              by = c("sp_mlbam", "game_date")) |>
    mutate(dyn_k = coalesce(dyn_k, 0.225), dyn_csw = coalesce(dyn_csw, 0.285),
           dyn_whiff = coalesce(dyn_whiff, 0.115), mu_so = coalesce(mu_so, 4.8))

  fit_obj <- mlbr::fit_live_hook_survival(tr_df, cross_fit = TRUE)

  fit_obj_u21 <- NULL
  sp_pn21_prior_latest <- NULL
  c99_k_today <- NULL
  batter_priors_csv <- NULL
  if (isTRUE(cfg$unified_v21)) {
    u21_init <- tryCatch({
      u21_ctx <- load_unified_v21_training_context(lake, seasons$ts_seasons)
      tr_u <- attach_unified_v21_features(tr_df, u21_ctx$pn21_inn, c99_k = u21_ctx$c99_k)
      bp_csv <- tryCatch(
        ensure_batter_priors_csv(lake, as.integer(format(d_today, "%Y")) - 1L),
        error = function(e) {
          warning(sprintf("Batter priors CSV unavailable (falling back to league defaults): %s", conditionMessage(e)), call. = FALSE)
          NULL
        }
      )
      list(
        fit = mlbr::fit_live_hook_survival(tr_u, cross_fit = TRUE, stage2_extra_terms = UNIFIED_V21_TERMS),
        sp_priors = compute_sp_pn21_priors(tr_u, latest_only = TRUE),
        c99_k = u21_ctx$c99_k,
        batter_priors_csv = bp_csv
      )
    }, error = function(e) {
      warning(sprintf("Unified v2.1 daemon init unavailable (falling back to M4): %s", conditionMessage(e)), call. = FALSE)
      NULL
    })
    if (!is.null(u21_init)) {
      fit_obj_u21 <- u21_init$fit
      sp_pn21_prior_latest <- u21_init$sp_priors
      c99_k_today <- u21_init$c99_k
      batter_priors_csv <- u21_init$batter_priors_csv
      cat(sprintf("Unified v2.1 live daemon (K5 50/50 Blend: M4 + Pure-ONNX PitchNet v2.1 + C99 | batter_priors=%s) ACTIVE.\n",
                  if (!is.null(batter_priors_csv)) basename(batter_priors_csv) else "league-default"))
    }
  }

  sp_prior_latest <- chk_bio |>
    group_by(sp_mlbam, game_pk) |>
    summarise(bf = max(final_bf), k = max(actual_so), csw = max(csw_so_far),
              whiff = max(whiff_so_far), p = max(pitches_so_far), .groups = "drop") |>
    group_by(sp_mlbam) |>
    summarise(
      dyn_k     = (sum(k) + 60 * 0.225) / (sum(bf) + 60),
      dyn_csw   = (sum(csw) + 150 * 0.285) / (sum(p) + 150),
      dyn_whiff = (sum(whiff) + 150 * 0.115) / (sum(p) + 150),
      mu_so     = pmax(dyn_k * 22.0, 2.0),
      .groups = "drop"
    )

  # Fix #3: Compute today's strictly causal (d < d_today) bullpen workload for scheduled games
  today_sched <- sched |> filter(game_date == d_today)
  bp_today <- if (nrow(today_sched) > 0L) {
    stub_rows <- bind_rows(
      today_sched |> transmute(game_pk, game_date = d_today, half_inning = "top",
                               pitcher_id = -1L, at_bat_index = 0L, pitch_number = 1L),
      today_sched |> transmute(game_pk, game_date = d_today, half_inning = "bottom",
                               pitcher_id = -2L, at_bat_index = 0L, pitch_number = 1L)
    )
    bp_in <- bind_rows(
      live_ts |> select(game_pk, game_date, half_inning, pitcher_id, at_bat_index, pitch_number),
      stub_rows
    )
    mlbr::bullpen_workload_features(bp_in, sched) |>
      filter(game_date == d_today) |>
      select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d)
  } else {
    tibble(game_pk = integer(), half_inning = character(), bp_pitches_3d = numeric(), bp_pitches_7d = numeric())
  }

  # Combine the Statcast seed (season before the earliest telemetry season) with strictly causal (d < d_today) telemetry batter PA/K totals for live serving parity
  bat_hist <- live_ts |>
    filter(is_last_pitch_of_pa == TRUE, !is.na(batter_id)) |>
    filter(!grepl("^(caught_stealing|pickoff|stolen_base|other_out|wild_pitch|passed_ball|balk)", pa_event_type)) |>
    group_by(batter_id = as.integer(batter_id)) |>
    summarise(pa_new = as.numeric(n()), k_new = as.numeric(sum(as.integer(is_strikeout_pa), na.rm = TRUE)), .groups = "drop")
  bat_seed_live <- if (!is.null(bat_seed) && nrow(bat_seed) > 0L) {
    full_join(bat_seed |> mutate(batter_id = as.integer(batter_id)), bat_hist, by = "batter_id") |>
      transmute(batter_id,
                pa_seed = coalesce(as.numeric(pa_seed), 0.0) + coalesce(pa_new, 0.0),
                k_seed  = coalesce(as.numeric(k_seed),  0.0) + coalesce(k_new,  0.0))
  } else {
    bat_hist |> transmute(batter_id, pa_seed = pa_new, k_seed = k_new)
  }

  ledger_path <- file.path(lake, cfg$out_dir, sprintf("live_kprop_paper_ledger_%s.parquet", format(d_today, "%Y-%m-%d")))
  seen_path   <- paste0(ledger_path, ".seen.rds")

  # Fix #4: Wrap poll cycle in tryCatch so transient API blips log + retry instead of crashing daemon
  repeat {
    res <- tryCatch(
      run_live_paper_poll_cycle(cfg, fit_obj, sp_prior_latest, bp_today, ledger_path,
                                game_date = d_today, http_get = http_get,
                                hist_pitches_df = live_ts, batter_seed_df = bat_seed_live,
                                seen_path = seen_path, pitchnet_scorer = pitchnet_scorer,
                                fit_obj_u21 = fit_obj_u21, sp_pn21_prior_df = sp_pn21_prior_latest,
                                c99_k_df = c99_k_today, pitchnet_v21_scorer = pitchnet_v21_scorer,
                                batter_priors_path = batter_priors_csv, lake = lake),
      error = function(e) {
        warning(sprintf("[%s] Transient poll cycle error (will retry): %s",
                        format(Sys.time(), "%H:%M:%S"), conditionMessage(e)), call. = FALSE)
        list(status = "ERROR_RETRY", n_live_games = 0L, n_new_orders = 0L, orders = tibble())
      }
    )
    cat(sprintf("[%s] Poll status=%s | live_games=%d | new_paper_orders=%d\n",
                format(Sys.time(), "%H:%M:%S"), res$status, res$n_live_games, res$n_new_orders))
    if (isTRUE(cfg$once)) return(invisible(res))
    if (!is.null(cfg$max_runtime_sec) && !is.na(cfg$max_runtime_sec)) {
      elapsed_sec <- proc.time()[["elapsed"]] - t_daemon_start
      rem_sec <- cfg$max_runtime_sec - elapsed_sec
      if (rem_sec <= 0.0) {
        cat(sprintf("[%s] End-of-slate clean exit (elapsed=%.0fs >= max_runtime_sec=%.0fs).\n",
                    format(Sys.time(), "%H:%M:%S"), elapsed_sec, cfg$max_runtime_sec))
        return(invisible(list(status = "SLATE_COMPLETE_EXIT", n_live_games = res$n_live_games,
                              n_new_orders = 0L, orders = tibble())))
      }
      Sys.sleep(min(cfg$poll_sec, rem_sec))
    } else {
      Sys.sleep(cfg$poll_sec)
    }
  }
}

if (sys.nframe() == 0L) {
  cfg <- parse_cli_args(commandArgs(trailingOnly = TRUE))
  if (cfg$mode == "replay") {
    run_historical_replay(cfg)
  } else {
    run_live_paper_daemon(cfg)
  }
}