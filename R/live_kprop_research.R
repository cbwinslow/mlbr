# ==============================================================================
# Shared building blocks for live KXMLBKS K-prop research scripts
# ==============================================================================
# models/52-56 each repeat the same checkpoint construction, Kalshi market load and
# first-quote join. New studies and audits should source this file instead:
#
#   source("R/live_kprop_paper_trader.R")   # parse_cli_args, score/size/settle
#   source("R/live_kprop_research.R")
#   chk    <- build_live_kprop_checkpoints(live_ts, sched, bat_seed)
#   fit    <- mlbr::fit_live_hook_survival(train, newdata = test, cross_fit = TRUE)
#   quotes <- kxmlbks_first_quotes(con, lake, test_with_mu, from_date = "2026-07-01")
#
# Logic is copied from models/53 (EXP-053) unchanged, so results match it.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tibble); library(DBI)
})

# End-of-inning (1-5) starter checkpoints with biomech fatigue, bullpen workload,
# lineup pocket and strictly causal (d < t) starter priors. `lineup_fn` lets audits
# swap in another lineup_pocket_k_features implementation.
build_live_kprop_checkpoints <- function(live_ts, sched, bat_seed,
                                         lineup_fn = mlbr::lineup_pocket_k_features) {
  sp_keys <- live_ts |> filter(inning == 1L) |> arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
    group_by(game_pk, half_inning) |>
    summarise(sp_mlbam = as.integer(first(pitcher_id)), sp_name = as.character(first(pitcher_name)), .groups = "drop")
  bp_feat <- mlbr::bullpen_workload_features(live_ts, sched)
  pkt <- lineup_fn(live_ts, batter_seed_df = bat_seed, innings = 1:5)
  chk <- mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = sp_keys, innings = 1:5) |>
    mutate(game_date = as.Date(game_date), sp_mlbam = as.integer(sp_mlbam), half_inning = tolower(as.character(half_inning))) |>
    left_join(sp_keys |> select(game_pk, half_inning, sp_name), by = c("game_pk", "half_inning")) |>
    left_join(bp_feat |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d), by = c("game_pk", "half_inning")) |>
    left_join(pkt |> select(game_pk, half_inning, inning, next3_k_prior), by = c("game_pk", "half_inning", "inning")) |>
    mutate(bp_pitches_3d = coalesce(bp_pitches_3d, 0.0), bp_pitches_7d = coalesce(bp_pitches_7d, 0.0),
           next3_k_prior = coalesce(next3_k_prior, 0.224))
  sp_prior <- chk |>
    group_by(sp_mlbam, game_date, game_pk) |>
    summarise(bf = max(final_bf), k = max(actual_so), csw = max(csw_so_far), whiff = max(whiff_so_far), p = max(pitches_so_far), .groups = "drop") |>
    group_by(sp_mlbam, game_date) |>
    summarise(bf = sum(bf), k = sum(k), csw = sum(csw), whiff = sum(whiff), p = sum(p), .groups = "drop") |>
    arrange(sp_mlbam, game_date) |> group_by(sp_mlbam) |>
    mutate(cum_bf = cumsum(bf) - bf, cum_k = cumsum(k) - k, cum_p = cumsum(p) - p,
           cum_csw = cumsum(csw) - csw, cum_whiff = cumsum(whiff) - whiff,
           dyn_k = (cum_k + 60 * 0.225) / (cum_bf + 60), dyn_csw = (cum_csw + 150 * 0.285) / (cum_p + 150),
           dyn_whiff = (cum_whiff + 150 * 0.115) / (cum_p + 150), mu_so = pmax(dyn_k * 22.0, 2.0)) |>
    ungroup() |> select(sp_mlbam, game_date, dyn_k, dyn_csw, dyn_whiff, mu_so)
  chk |> left_join(sp_prior, by = c("sp_mlbam", "game_date")) |>
    mutate(dyn_k = coalesce(dyn_k, 0.225), dyn_csw = coalesce(dyn_csw, 0.285),
           dyn_whiff = coalesce(dyn_whiff, 0.115), mu_so = coalesce(mu_so, 4.8))
}

# Settled KXMLBKS strike markets from `from_date` on, keyed by (game_date, pitcher name key).
# Pitcher-days with more than one event are dropped (ambiguous name match).
kxmlbks_settled_markets <- function(con, lake, from_date) {
  DBI::dbGetQuery(con, sprintf("
    SELECT ticker, event_ticker, yes_sub_title, TRY_CAST(floor_strike AS DOUBLE) AS floor_strike,
           CASE WHEN result = 'yes' THEN 1 ELSE 0 END AS y_out
    FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_market/series=KXMLBKS/*.parquet', union_by_name=true)
    WHERE result IN ('yes', 'no') AND floor_strike IS NOT NULL", lake)) |>
    as_tibble() |>
    mutate(ev_suf = sub("^KXMLBKS-", "", event_ticker),
           game_date = suppressWarnings(as.Date(substr(ev_suf, 1, 7), format = "%y%b%d")),
           name_key = mlbr::normalize_pitcher_key(trimws(sub(":.*$", "", yes_sub_title))),
           strike = as.integer(ceiling(floor_strike))) |>
    filter(!is.na(game_date), game_date >= as.Date(from_date)) |>
    group_by(game_date, name_key) |> filter(n_distinct(event_ticker) == 1L) |> ungroup()
}

# First clean quote within `window_sec` after each checkpoint, for every strike of the
# starter's market. `chk` needs game_pk, game_date, sp_mlbam, sp_name, inning, ts_chk,
# k_so_far plus any model columns listed in `keep` (e.g. "mu").
kxmlbks_first_quotes <- function(con, lake, chk, from_date, keep = "mu", window_sec = 300L) {
  mkts <- kxmlbks_settled_markets(con, lake, from_date)
  chk_u <- chk |> mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
    group_by(game_date, name_key) |> filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |> ungroup()
  pairs <- chk_u |> inner_join(mkts, by = c("game_date", "name_key"), relationship = "many-to-many") |>
    select(all_of(c("game_pk", "game_date", "sp_mlbam", "inning", "ts_chk", "k_so_far", keep, "ticker", "strike", "y_out")))
  tbl <- paste0("k_pairs_", as.integer(stats::runif(1, 1, 1e9)))
  DBI::dbWriteTable(con, tbl, pairs, overwrite = TRUE)
  on.exit(DBI::dbRemoveTable(con, tbl), add = TRUE)
  DBI::dbGetQuery(con, sprintf("
    WITH raw_c AS (
      SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
        COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
        COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask,
        COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol_20m
      FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
      INNER JOIN (SELECT DISTINCT ticker FROM %s) t ON c.ticker = t.ticker
    ),
    clean_c AS (SELECT * FROM raw_c WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL AND yes_bid > 0 AND yes_ask < 1 AND yes_ask >= yes_bid),
    first_q AS (
      SELECT p.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask, c.vol_20m, (c.yes_ask - c.yes_bid) AS spread, 0.5*(c.yes_bid + c.yes_ask) AS mid,
        ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
      FROM %s p INNER JOIN clean_c c ON p.ticker = c.ticker AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + %d
    )
    SELECT * FROM first_q WHERE rn = 1", lake, tbl, tbl, as.integer(window_sec))) |>
    as_tibble() |> mutate(game_date = as.Date(game_date))
}

# Mean binary log loss with the clipping used across EXP-05x.
binary_logloss <- function(p, y) {
  pc <- pmin(pmax(p, 1e-4), 1 - 1e-4)
  mean(ifelse(y == 1L, -log(pc), -log(1 - pc)))
}

# Paper-trader replay of one strategy on a quote table with `p_model`.
replay_paper_strategy <- function(quotes, tier = "T5", side = "no_only", slippage_c = 1) {
  cfg <- parse_cli_args(c("--tier", tier, "--kelly", "0.02", "--cap", "0.005", "--max-daily-risk", "0.25",
                          "--slippage-c", as.character(slippage_c), "--bankroll", "10000", "--side", side))
  sel <- score_and_select_orders(quotes, cfg)
  if (identical(side, "no_only")) sel <- sel |> filter(side == "NO")
  res <- size_and_settle_paper_orders(sel, cfg)
  ord <- res$orders |> filter(contracts > 0L)
  tibble(strategy = sprintf("%s_%s", tier, ifelse(side == "no_only", "NO_Only", "All")), slippage_c = slippage_c,
         n_orders = nrow(ord), stake = sum(ord$stake_usd), net_pnl = sum(ord$pnl_usd),
         roi = sum(ord$pnl_usd) / sum(ord$stake_usd), end_bankroll = res$end_bankroll,
         max_dd = min(res$daily$drawdown_pct, 0))
}
