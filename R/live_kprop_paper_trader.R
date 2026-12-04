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
    min_vol_20m    = 0.0,
    bankroll_init  = 10000.0,
    dry_run        = TRUE,
    out_dir        = "data/paper_trading"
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
    else if (a == "--min-vol-20m")    { cfg$min_vol_20m <- as.numeric(val); i <- i + 2L }
    else if (a == "--bankroll")       { cfg$bankroll_init <- as.numeric(val); i <- i + 2L }
    else if (a == "--out-dir")        { cfg$out_dir <- val; i <- i + 2L }
    else if (a == "--dry-run")        { cfg$dry_run <- TRUE; i <- i + 1L }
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
      fee_yes_unit = mlbr::kalshi_taker_fee(p_yes_eff, multiplier = 0.5, contracts = 1L, round_up = FALSE),
      fee_no_unit  = mlbr::kalshi_taker_fee(p_no_eff,  multiplier = 0.5, contracts = 1L, round_up = FALSE),
      edge_yes     = p_model - (p_yes_eff + fee_yes_unit),
      edge_no      = (1.0 - p_model) - (p_no_eff + fee_no_unit),
      side         = ifelse(edge_yes >= edge_no, "YES", "NO"),
      edge         = pmax(edge_yes, edge_no),
      p_side       = ifelse(side == "YES", p_model, 1.0 - p_model),
      p_eff_side   = ifelse(side == "YES", p_yes_eff, p_no_eff),
      cost_unit_est = ifelse(side == "YES", p_yes_eff + fee_yes_unit, p_no_eff + fee_no_unit)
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
      # Exact order-level Kalshi taker fee rounded up to nearest cent
      fee_ord <- mlbr::kalshi_taker_fee(p_eff, multiplier = 0.5, contracts = n_c, round_up = TRUE)
      actual_stake <- n_c * p_eff + fee_ord
      # Trim 1 contract if rounding pushed over per-trade cap
      while (n_c > 0L && actual_stake > sod_b * cfg$cap_per_trade + 1e-6) {
        n_c <- n_c - 1L
        fee_ord <- if (n_c > 0L) mlbr::kalshi_taker_fee(p_eff, multiplier = 0.5, contracts = n_c, round_up = TRUE) else 0.0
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

run_historical_replay <- function(cfg, lake = Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")) {
  d_start <- as.Date(cfg$start_date)
  d_end   <- as.Date(cfg$end_date)
  if (is.na(d_start) || is.na(d_end) || d_end < d_start) {
    stop("Invalid replay date range.", call. = FALSE)
  }

  cat(sprintf("=== LIVE KXMLBKS PAPER TRADER [REPLAY %s to %s | Tier=%s | Kelly=%.3fx | Cap=%.2f%% | Slip=+%.1fc] ===\n",
              d_start, d_end, cfg$tier, cfg$kelly_mult, cfg$cap_per_trade * 100, cfg$slippage_c))

  sched26 <- open_dataset(file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")) |>
    select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
    mutate(game_date = as.Date(game_date)) |>
    distinct(game_pk, .keep_all = TRUE) |>
    collect()

  live_ts <- open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")) |>
    collect() |>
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

  bp_feat <- mlbr::bullpen_workload_features(live_ts, sched26)
  chk_bio <- mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = sp_keys, innings = 1:5) |>
    mutate(game_date = as.Date(game_date), sp_mlbam = as.integer(sp_mlbam)) |>
    left_join(bp_feat |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d),
              by = c("game_pk", "half_inning")) |>
    mutate(
      bp_pitches_3d = coalesce(bp_pitches_3d, 0.0),
      bp_pitches_7d = coalesce(bp_pitches_7d, 0.0)
    )

  # Strictly causal (d < t) starter-only K rate & CSW prior
  sp_prior <- chk_bio |>
    group_by(sp_mlbam, game_date, game_pk) |>
    summarise(bf = max(final_bf), k = max(actual_so), csw = max(csw_so_far), p = max(pitches_so_far), .groups = "drop") |>
    group_by(sp_mlbam, game_date) |>
    summarise(bf = sum(bf), k = sum(k), csw = sum(csw), p = sum(p), .groups = "drop") |>
    arrange(sp_mlbam, game_date) |>
    group_by(sp_mlbam) |>
    mutate(
      cum_bf = cumsum(bf) - bf, cum_k = cumsum(k) - k,
      cum_p  = cumsum(p) - p,   cum_csw = cumsum(csw) - csw,
      dyn_k   = (cum_k + 60 * 0.225) / (cum_bf + 60),
      dyn_csw = (cum_csw + 150 * 0.285) / (cum_p + 150),
      mu_so   = pmax(dyn_k * 22.0, 2.0)
    ) |>
    ungroup() |>
    select(sp_mlbam, game_date, dyn_k, dyn_csw, mu_so)

  chk_all <- chk_bio |>
    left_join(sp_prior, by = c("sp_mlbam", "game_date")) |>
    mutate(
      dyn_k   = coalesce(dyn_k, 0.225),
      dyn_csw = coalesce(dyn_csw, 0.285),
      mu_so   = coalesce(mu_so, 4.8)
    )

  tr_df <- chk_all |> filter(game_date < d_start)
  re_df <- chk_all |> filter(game_date >= d_start, game_date <= d_end)
  if (nrow(tr_df) < 500L) stop("Insufficient strictly pre-replay training checkpoints.", call. = FALSE)
  if (nrow(re_df) == 0L)  stop("No checkpoints found in replay date window.", call. = FALSE)

  cat(sprintf("Strictly causal starter-only train max_date=%s (n=%d) | Replay window=%s..%s (n=%d)\n",
              max(tr_df$game_date), nrow(tr_df), min(re_df$game_date), max(re_df$game_date), nrow(re_df)))

  surv <- mlbr::fit_live_hook_survival(train_df = tr_df, newdata = re_df, cross_fit = TRUE, n_folds = 5L)
  re_df$mu_rem    <- surv$predictions$mu_rem
  re_df$theta_rem <- surv$predictions$theta_rem
  re_df$alpha_nb  <- 1.0 / pmax(re_df$theta_rem, 0.25)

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
    WHERE ticker LIKE '%%-26%%' AND result IN ('yes', 'no') AND floor_strike IS NOT NULL
  ", mdir)) |> as_tibble()

  # Starter-only crosswalk (disambiguates duplicate reliever names like Yunior Marte)
  norm_k <- function(x) gsub("[^a-z0-9]", "", tolower(iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")))
  cw <- live_ts |>
    inner_join(sp_keys, by = c("game_pk", "half_inning")) |>
    filter(as.integer(pitcher_id) == sp_mlbam, !is.na(pitcher_name)) |>
    distinct(sp_mlbam, pitcher_name) |>
    mutate(name_key = norm_k(pitcher_name)) |>
    group_by(name_key) |>
    filter(n() == 1L) |>
    ungroup()

  ev_suf <- sub("^KXMLBKS-", "", mkts$event_ticker)
  mkts <- mkts |>
    mutate(
      game_date = as.Date(substr(ev_suf, 1, 7), format = "%y%b%d"),
      name_key  = norm_k(trimws(sub(":.*$", "", yes_sub_title))),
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
    select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, mu_rem, alpha_nb) |>
    inner_join(mkts |> select(ticker, sp_mlbam, game_date, strike, y_out),
               by = c("sp_mlbam", "game_date"), relationship = "many-to-many")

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
      WHERE c.ts >= k.ts_chk + 60 AND c.ts <= k.ts_chk + 180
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
  ", cdir)) |> as_tibble()
  duckdb::duckdb_unregister(con, "tmp_rep")

  quotes <- joined |>
    inner_join(snaps, by = c("ticker", "game_pk", "sp_mlbam", "inning")) |>
    mutate(
      p_model = mlbr::live_count_prop_prob(k_so_far, mu_rem, strike, overdispersion = alpha_nb)
    )

  selected <- score_and_select_orders(quotes, cfg)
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
    daily          = settled$daily
  ))
}

if (sys.nframe() == 0L) {
  cfg <- parse_cli_args(commandArgs(trailingOnly = TRUE))
  if (cfg$mode == "replay") {
    run_historical_replay(cfg)
  } else {
    cat("LIVE DRY-RUN MODE: Paper-only polling requires active MLB regular-season games.\n")
    cat("Use --mode replay --start-date YYYY-MM-DD --end-date YYYY-MM-DD for historical paper validation.\n")
  }
}
