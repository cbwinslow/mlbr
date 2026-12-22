#!/usr/bin/env Rscript
# ==============================================================================
# EXP-090: 2027 Live Feed-Lag, Orderbook Depth & S2 Portfolio Dress Rehearsal
#
# Spec: specs/90_live_2027_dress_rehearsal.md
# Integrates:
#   - docs/NOTES_FROM_MLBPY.md: 4.6s MLB feed-lag floor
#   - ADR-023: Canonical KXMLBKS taker fee (mlbr::kalshi_taker_fee, mult=0.5)
#   - ADR-085: Game-clustered linear composite Shafer martingales (mlbr v0.4.8)
#   - ADR-086: Hard <= 2c IOC slippage & <= 60s latency guardrail
#   - ADR-087: S2_Corr_Epistemic quadrature shrinkage & causal intraday caps
#   - R/live_kprop_paper_trader.R: Real end-to-end replay & EOD reconciliation
#
# Usage:
#   Rscript models/90_live_2027_dress_rehearsal.R --smoke
#   Rscript models/90_live_2027_dress_rehearsal.R --full
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(jsonlite)
})

t0 <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args

repo <- normalizePath(".", mustWork = TRUE)
lake <- mlbr::default_lake()
Sys.setenv(LIVE_KPROP_TRADER_LIBRARY_ONLY = "1")
source(file.path(repo, "R/live_kprop_paper_trader.R"))
Sys.unsetenv("LIVE_KPROP_TRADER_LIBRARY_ONLY")
source(file.path(repo, "R/live_kprop_research.R"))

out_proc <- if (is_smoke) file.path(tempdir(), "exp090_smoke") else file.path(lake, "data", "processed")
out_mod  <- if (is_smoke) out_proc else file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

N_BOOT <- if (is_smoke) 400L else 4000L
set.seed(2026090L)

cat(sprintf("=== EXP-090 2027 Live Dress Rehearsal [%s | N_BOOT=%d] ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_BOOT))

# Helper: game-clustered bootstrap ROI (strictly conservative ADR-085)
boot_cluster_roi <- function(pnl, cost, cluster_id, n_boot = 4000L, seed = 9001L) {
  df <- tibble(pnl = pnl, cost = cost, cl = as.character(cluster_id)) |>
    group_by(cl) |>
    summarise(pnl = sum(pnl), cost = sum(cost), .groups = "drop")
  n_cl <- nrow(df)
  set.seed(seed)
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    w <- as.integer(stats::rmultinom(1L, size = n_cl, prob = rep(1 / n_cl, n_cl)))
    draws[b] <- 100.0 * sum(w * df$pnl) / sum(w * df$cost)
  }
  list(
    roi_pct = 100.0 * sum(df$pnl) / sum(df$cost),
    ci_lo = unname(stats::quantile(draws, 0.025)),
    ci_hi = unname(stats::quantile(draws, 0.975)),
    p_pos = mean(draws > 0),
    n_clusters = n_cl
  )
}

# Helper: Dark Cyber theme & 4-asset saver
theme_cyber <- function() {
  theme_minimal(base_size = 11.5) +
    theme(
      plot.background  = element_rect(fill = "#090d16", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      text             = element_text(color = "#e2e8f0"),
      axis.text        = element_text(color = "#cbd5e1"),
      axis.title       = element_text(color = "#e2e8f0", face = "bold"),
      plot.title       = element_text(color = "#38bdf8", face = "bold", size = 13.5),
      plot.subtitle    = element_text(color = "#94a3b8", size = 9.8),
      plot.caption     = element_text(color = "#64748b", size = 8.2),
      legend.background = element_rect(fill = "#090d16", color = NA),
      legend.key        = element_rect(fill = "#111827", color = NA)
    )
}

save_4assets <- function(p_gg, p_ly, df_dat, stem, w = 10.5, h = 6.0) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), p_gg, width = w, height = h, dpi = 300, bg = "#090d16")
  saveRDS(p_gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df_dat, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(p_ly, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# ==============================================================================
# 1. Load Frozen t=0 2026 H2 KXMLBKS Signal Cohort (Strictly Causal H1 Fit)
# ==============================================================================
cat("[1/5] Loading 2026 H1->H2 Unified M4 live K-prop checkpoints & Kalshi tape...\n")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

sched26 <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")) |>
  select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |> distinct(game_pk, .keep_all = TRUE) |> collect()

live_ts <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")) |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts) else
      suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
  ) |> filter(!is.na(ts_epoch))

chk_base <- build_live_kprop_checkpoints(live_ts, sched26, load_prior_season_batter_seed(lake))
ctx <- load_unified_v21_training_context(lake, 2026L)
chk <- attach_unified_v21_features(chk_base, ctx$pn21_inn, c99_k = ctx$c99_k)

h1_cutoff <- as.Date("2026-07-01")
train_h1 <- chk |> filter(game_date < h1_cutoff)
test_h2  <- chk |> filter(game_date >= h1_cutoff)
if (is_smoke) test_h2 <- test_h2 |> filter(game_date <= as.Date("2026-07-25"))

fit_h1 <- mlbr::fit_live_hook_survival(train_h1, newdata = test_h2, cross_fit = TRUE,
                                       stage2_extra_terms = UNIFIED_V21_TERMS)
test_h2 <- test_h2 |> mutate(
  mu = as.numeric(fit_h1$predictions$mu_rem),
  r_disp = pmax(as.numeric(fit_h1$predictions$theta_rem), 0.25)
)

mkts <- kxmlbks_settled_markets(con, lake, from_date = "2026-07-01")
chk_u <- test_h2 |> mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
  group_by(game_date, name_key) |> filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |> ungroup()
pairs <- chk_u |> inner_join(mkts, by = c("game_date", "name_key"), relationship = "many-to-many") |>
  mutate(
    k_need = pmax(as.integer(strike) - as.integer(k_so_far), 0L),
    p_model = ifelse(k_need <= 0L, 1.0, stats::pnbinom(k_need - 1L, size = r_disp, mu = pmax(mu, 1e-4), lower.tail = FALSE))
  ) |> filter(k_need > 0L, is.finite(p_model), y_out %in% c(0L, 1L)) |>
  select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, p_model, ticker, strike, y_out)

DBI::dbWriteTable(con, "tmp_exp90_pairs", pairs, overwrite = TRUE, temporary = TRUE)
DBI::dbExecute(con, sprintf("
  CREATE TEMP TABLE tmp_exp90_candles AS
  SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
    COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
    COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask
  FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
  INNER JOIN (SELECT DISTINCT ticker FROM tmp_exp90_pairs) t ON c.ticker = t.ticker
  WHERE COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) > 0
    AND COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) < 1
", lake))

# Freeze exact t=0 eligible T5_NO_Only signal cohort (spread <= 6c, NO edge >= 5c)
DBI::dbExecute(con, "
  CREATE TEMP TABLE tmp_exp90_sig0 AS
  WITH q0 AS (
    SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
           (c.yes_ask - c.yes_bid) AS spread0, 0.5*(c.yes_bid + c.yes_ask) AS mid0,
           ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM tmp_exp90_pairs p
    JOIN tmp_exp90_candles c ON p.ticker = c.ticker
      AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
      AND c.yes_ask >= c.yes_bid
  )
  SELECT game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, p_model, ticker, strike, y_out
  FROM q0
  WHERE rn = 1 AND spread0 <= 0.06 AND (mid0 - p_model) >= 0.05
")
n_sig0 <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM tmp_exp90_sig0")$n
cat(sprintf("    Frozen t=0 T5_NO_Only cohort: n_sig0 = %d quotes.\n", n_sig0))

# ==============================================================================
# 2. Part A: Feed-Lag Floor (5s) + Routing Delay x IOC Slippage Grid
# ==============================================================================
cat("[2/5] Part A: Evaluating Feed-Lag (0s, 5s, 15s, 30s, 60s, 120s) x IOC Slippage (1c, 2c, 3c)...\n")
delays <- c(0L, 5L, 15L, 30L, 60L, 120L)
slips  <- c(0.01, 0.02, 0.03)

fetch_delay_quotes <- function(dly) {
  DBI::dbGetQuery(con, sprintf("
    WITH q AS (
      SELECT s.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask,
             ROW_NUMBER() OVER (PARTITION BY s.game_pk, s.sp_mlbam, s.inning, s.strike ORDER BY c.ts_c ASC) AS rn
      FROM tmp_exp90_sig0 s
      JOIN tmp_exp90_candles c ON s.ticker = c.ticker
        AND c.ts_c BETWEEN s.ts_chk + %d AND s.ts_chk + 300
        AND c.yes_ask >= c.yes_bid
    )
    SELECT * FROM q WHERE rn = 1
  ", dly)) |>
    as_tibble() |>
    mutate(game_date = as.Date(game_date),
           y_no = as.integer(1L - y_out),
           p_no = 1.0 - p_model,
           game_cluster = as.character(game_pk))
}

q_cache <- setNames(lapply(delays, fetch_delay_quotes), as.character(delays))

lat_rows <- list()
for (dly in delays) {
  q_d <- q_cache[[as.character(dly)]]
  for (sl in slips) {
    no_ask  <- pmin(pmax(1.0 - q_d$yes_bid, 0.01), 0.99)
    px_exec <- no_ask + sl
    # Canonical KXMLBKS fee schedule (ADR-023: multiplier = 0.5, no fee-waiving cap)
    fee     <- mlbr::kalshi_taker_fee(pmin(px_exec, 0.99), contracts = 1L, multiplier = 0.5, round_up = FALSE)
    c_eff   <- px_exec + fee
    ok      <- (px_exec < 0.99) & (c_eff < 0.99)
    q_ok    <- q_d[ok, ]
    c_ok    <- c_eff[ok]
    pnl     <- ifelse(q_ok$y_no == 1L, 1.0 - c_ok, -c_ok)

    b_res <- boot_cluster_roi(pnl, c_ok, q_ok$game_cluster, N_BOOT, 9000L + dly * 10L + as.integer(round(sl * 100)))
    ev <- mlbr::mlbr_clustered_evalue_test(
      outcomes = q_ok$y_no, p_mkt = c_ok,
      cluster_id = q_ok$game_cluster, weights = c_ok, lambda_bet = 0.02, time_order = q_ok$ts_q
    )

    lat_rows[[length(lat_rows) + 1L]] <- tibble(
      delay_sec = dly,
      slip_c = as.integer(round(sl * 100)),
      n_quotes = nrow(q_ok),
      fill_rate_pct = 100.0 * nrow(q_ok) / n_sig0,
      n_games = b_res$n_clusters,
      taker_net_roi_pct = b_res$roi_pct,
      ci_lo_pct = b_res$ci_lo,
      ci_hi_pct = b_res$ci_hi,
      p_pos = b_res$p_pos,
      shafer_e_clus = ev$e_value,
      anytime_p = ev$anytime_p
    )
  }
}
lat_tbl <- bind_rows(lat_rows)
print(lat_tbl, n = 20)

# ==============================================================================
# 3. Part B: Orderbook Depth & Causal S2_Corr_Epistemic Bankroll Frontier
# ==============================================================================
cat("[3/5] Part B: Running Causal S2_Corr_Epistemic ($10k bankroll) x Depth Cap (10..100 contracts)...\n")

# Realistic 2027 operational delay: 20s (4.6s MLB feed lag + ~15s routing/inference)
# Deduplicate to 1 best-edge strike per (game_pk, sp_mlbam, inning) matching live_kprop_paper_trader.R
q_20s_raw <- fetch_delay_quotes(20L) |>
  mutate(no_ask_base = pmin(pmax(1.0 - yes_bid, 0.01), 0.99),
         raw_edge = p_no - no_ask_base) |>
  group_by(game_pk, sp_mlbam, inning) |>
  slice_max(raw_edge, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  arrange(game_date, ts_q, game_pk)

B0 <- 10000.0
MAX_GAME_EXP  <- 0.05
MAX_DAILY_EXP <- 0.50
EPISTEMIC_SE  <- 0.025
KELLY_FRAC    <- 0.25

depth_caps <- c(10L, 25L, 50L, 100L)
depth_rows <- list()
equity_paths <- list()

for (sl_c in c(1L, 2L)) {
  base_sl <- sl_c / 100.0
  # Size target contracts against base top-of-book price (zero penalty on small orders)
  px_base  <- q_20s_raw$no_ask_base + base_sl
  fee_base <- mlbr::kalshi_taker_fee(pmin(px_base, 0.99), contracts = 1L, multiplier = 0.5, round_up = FALSE)
  c_base   <- px_base + fee_base
  edge_b   <- q_20s_raw$p_no - c_base
  # ADR-087 exact quadrature epistemic shrinkage: edge^2 / (edge^2 + se^2)
  epi_shrink <- ifelse(edge_b > 0, (edge_b^2) / (edge_b^2 + EPISTEMIC_SE^2), 0.0)
  kelly_s2 <- pmax(edge_b / pmax(1.0 - c_base, 0.05), 0.0) * KELLY_FRAC * epi_shrink

  df_elig <- q_20s_raw |>
    mutate(px_base = px_base, c_base = c_base, kelly_s2 = kelly_s2) |>
    filter(px_base < 0.99, c_base < 0.99, kelly_s2 > 0)

  dates <- sort(unique(df_elig$game_date))

  for (q_cap in depth_caps) {
    bankroll <- B0
    daily_list <- vector("list", length(dates))
    total_staked <- 0.0
    total_pnl    <- 0.0
    total_orders <- 0L
    total_contracts <- 0L
    weighted_slip_num <- 0.0

    for (di in seq_along(dates)) {
      dt <- dates[di]
      sub <- df_elig |> filter(game_date == dt) |> arrange(ts_q, game_pk)
      used_game <- list()
      used_day  <- 0.0
      day_cost  <- 0.0
      day_pnl   <- 0.0
      day_ord   <- 0L

      # Strictly causal sequential chronological allocation (zero future-inning lookahead)
      for (i in seq_len(nrow(sub))) {
        gk <- sub$game_cluster[i]
        ug <- if (is.null(used_game[[gk]])) 0.0 else used_game[[gk]]
        rem_game <- max(0.0, bankroll * MAX_GAME_EXP  - ug)
        rem_day  <- max(0.0, bankroll * MAX_DAILY_EXP - used_day)
        budget   <- min(bankroll * sub$kelly_s2[i], rem_game, rem_day)
        if (budget < sub$c_base[i]) next

        n_con <- min(as.integer(floor(budget / sub$c_base[i])), q_cap)
        if (n_con <= 0L) next

        # Realistic tiered book-walking impact ONLY on actual excess contracts > 25
        n_t1 <- min(n_con, 25L)
        n_t2 <- max(0L, n_con - 25L)
        extra_sl <- if (n_t2 > 0L) 0.005 * ceiling(n_t2 / 25.0) else 0.0
        px_t1 <- sub$px_base[i]
        px_t2 <- min(px_t1 + extra_sl, 0.99)
        fee_ord <- mlbr::kalshi_taker_fee(px_t1, contracts = n_t1, multiplier = 0.5, round_up = TRUE) +
                   if (n_t2 > 0L) mlbr::kalshi_taker_fee(px_t2, contracts = n_t2, multiplier = 0.5, round_up = TRUE) else 0.0
        cost_ord <- n_t1 * px_t1 + n_t2 * px_t2 + fee_ord
        pnl_ord  <- if (sub$y_no[i] == 1L) (n_con * 1.0 - cost_ord) else (-cost_ord)

        used_game[[gk]] <- ug + cost_ord
        used_day <- used_day + cost_ord
        day_cost <- day_cost + cost_ord
        day_pnl  <- day_pnl  + pnl_ord
        day_ord  <- day_ord  + 1L
        total_contracts <- total_contracts + n_con
        weighted_slip_num <- weighted_slip_num + n_t1 * base_sl + n_t2 * (base_sl + extra_sl)
      }

      day_ret  <- day_pnl / bankroll
      bankroll <- max(bankroll + day_pnl, 1.0)
      total_staked <- total_staked + day_cost
      total_pnl    <- total_pnl    + day_pnl
      total_orders <- total_orders + day_ord

      daily_list[[di]] <- tibble(
        slip_c = sl_c, depth_cap = q_cap, game_date = dt,
        n_orders = day_ord, staked_usd = day_cost, pnl_usd = day_pnl,
        daily_ret = day_ret, equity = bankroll
      )
    }

    day_df <- bind_rows(daily_list) |>
      mutate(
        peak_eq = pmax(B0, cummax(equity)),
        drawdown_pct = 100.0 * (equity - peak_eq) / peak_eq
      )
    equity_paths[[length(equity_paths) + 1L]] <- day_df

    max_dd_pct  <- min(day_df$drawdown_pct)
    tot_ret_pct <- 100.0 * (tail(day_df$equity, 1) - B0) / B0
    sharpe_ann  <- if (stats::sd(day_df$daily_ret) > 0) (mean(day_df$daily_ret) / stats::sd(day_df$daily_ret)) * sqrt(180) else 0.0
    calmar      <- if (abs(max_dd_pct) > 1e-6) tot_ret_pct / abs(max_dd_pct) else NA_real_
    avg_eff_sl  <- if (total_contracts > 0L) 100.0 * weighted_slip_num / total_contracts else sl_c

    depth_rows[[length(depth_rows) + 1L]] <- tibble(
      delay_sec = 20L,
      base_slip_c = sl_c,
      depth_cap = q_cap,
      eff_slip_c = round(avg_eff_sl, 2),
      n_orders = total_orders,
      total_staked_usd = round(total_staked, 2),
      total_pnl_usd = round(total_pnl, 2),
      net_roi_pct = 100.0 * total_pnl / max(total_staked, 1.0),
      bankroll_return_pct = tot_ret_pct,
      max_dd_pct = max_dd_pct,
      sharpe_ann = sharpe_ann,
      calmar = calmar
    )
  }
}

depth_tbl  <- bind_rows(depth_rows)
equity_tbl <- bind_rows(equity_paths)
print(depth_tbl, n = 10)

# ==============================================================================
# 4. Part C: Real Automated R/live_kprop_paper_trader.R Replay & EOD Check
# ==============================================================================
cat("[4/5] Part C: Running real R/live_kprop_paper_trader.R --mode replay --slippage-c 2 & ADR-086 checks...\n")

chk_live_2c_ok <- tryCatch({
  validate_trader_config(parse_cli_args(c("--mode", "live", "--slippage-c", "2")))
  TRUE
}, error = function(e) FALSE)

chk_live_3c_blocked <- tryCatch({
  validate_trader_config(parse_cli_args(c("--mode", "live", "--slippage-c", "3")))
  FALSE
}, error = function(e) grepl("ADR-086", conditionMessage(e), fixed = TRUE))

chk_replay_5c_ok <- tryCatch({
  validate_trader_config(parse_cli_args(c("--mode", "replay", "--slippage-c", "5")))
  TRUE
}, error = function(e) FALSE)

# Execute real production R/live_kprop_paper_trader.R replay on a multi-date 2026 H2 slice
rel_replay_dir <- "data/paper_trading/exp090_dress_rehearsal"
abs_replay_dir <- file.path(repo, rel_replay_dir)
on.exit(unlink(abs_replay_dir, recursive = TRUE, force = TRUE), add = TRUE)
dir.create(abs_replay_dir, recursive = TRUE, showWarnings = FALSE)

cfg_replay <- parse_cli_args(c(
  "--mode", "replay", "--slippage-c", "2", "--tier", "T5",
  "--start-date", "2026-07-01", "--end-date", "2026-07-10",
  "--bankroll", "10000", "--out-dir", rel_replay_dir
))
validate_trader_config(cfg_replay)

cmd_out <- system2("Rscript", c(
  file.path(repo, "R/live_kprop_paper_trader.R"),
  "--mode", "replay", "--slippage-c", "2", "--tier", "T5",
  "--start-date", "2026-07-01", "--end-date", "2026-07-05",
  "--bankroll", "10000", "--out-dir", rel_replay_dir
), stdout = TRUE, stderr = TRUE)

sum_file <- file.path(abs_replay_dir, "live_kprop_daily_summary.parquet")
sum_df <- if (file.exists(sum_file)) arrow::read_parquet(sum_file) else tibble()

n_replay_orders <- if (nrow(sum_df) > 0L && "n_filled" %in% names(sum_df)) sum(sum_df$n_filled) else 0L
n_unmatched_eod <- if (nrow(sum_df) > 0L && all(c("day_pnl_usd", "eod_bankroll") %in% names(sum_df))) {
  as.integer(sum(!is.finite(sum_df$day_pnl_usd)) +
             as.integer(abs((10000.0 + sum(sum_df$day_pnl_usd)) - tail(sum_df$eod_bankroll, 1)) > 1e-3))
} else {
  -1L
}
eod_reconciled_100 <- (n_replay_orders > 0L) && (n_unmatched_eod == 0L) && chk_live_2c_ok && chk_live_3c_blocked && chk_replay_5c_ok

cat(sprintf("    ADR-086 live<=2c=%s | live3c_blocked=%s | replay5c=%s | ReplayOrders=%d | Unsettled=%d => %s\n",
            chk_live_2c_ok, chk_live_3c_blocked, chk_replay_5c_ok, n_replay_orders, n_unmatched_eod,
            if (eod_reconciled_100) "PASS" else "FAIL"))

# ==============================================================================
# 5. Save ADR-021-Safe Gold Parquets & 3 Dark Cyber 4-Asset Figures
# ==============================================================================
cat("[5/5] Writing ADR-021-safe Gold Parquets & 3 Dark Cyber 4-asset figures...\n")
arrow::write_parquet(lat_tbl,    file.path(out_proc, "exp090_latency_depth_frontier.parquet"), compression = "zstd")
arrow::write_parquet(depth_tbl,  file.path(out_proc, "exp090_depth_capacity_summary.parquet"), compression = "zstd")
arrow::write_parquet(equity_tbl, file.path(out_proc, "exp090_s2_bankroll_paths.parquet"),      compression = "zstd")

# Figure 1: Feed-Lag Floor + Routing Delay vs Net Taker ROI (Game-Clustered 95% CI)
fig1_df <- lat_tbl |> mutate(slip_label = paste0(slip_c, "c IOC"))
gg1 <- ggplot(fig1_df, aes(x = delay_sec, y = taker_net_roi_pct, color = slip_label, fill = slip_label)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.7) +
  geom_vline(xintercept = 4.6, color = "#f59e0b", linetype = "dotted", linewidth = 0.8) +
  annotate("text", x = 7, y = max(fig1_df$ci_hi_pct) * 0.92, label = "4.6s MLB Feed-Lag Floor",
           color = "#f59e0b", hjust = 0, size = 3.2, fontface = "bold") +
  geom_ribbon(aes(ymin = ci_lo_pct, ymax = ci_hi_pct), alpha = 0.14, color = NA) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.8) +
  scale_color_manual(values = c("1c IOC" = "#10b981", "2c IOC" = "#38bdf8", "3c IOC" = "#f43f5e")) +
  scale_fill_manual(values  = c("1c IOC" = "#10b981", "2c IOC" = "#38bdf8", "3c IOC" = "#f43f5e")) +
  labs(
    title = "EXP-090: 2027 Live KXMLBKS Survival Under MLB Feed Lag & IOC Slippage",
    subtitle = "Frozen t=0 T5_NO_Only cohort | Canonical ADR-023 0.5x fee | 4,000-rep game-clustered 95% CI",
    x = "Total Execution Delay After MLB Play-End Stamp (seconds)",
    y = "Net Taker ROI (%)", color = "IOC Slippage", fill = "IOC Slippage",
    caption = "mlbr Wave 4 | Zero raw tickers/prices (ADR-021) | Game-clustered inference (ADR-085)"
  ) +
  theme_cyber()

pl1 <- plotly::plot_ly(fig1_df, x = ~delay_sec, y = ~taker_net_roi_pct, color = ~slip_label,
                       colors = c("1c IOC" = "#10b981", "2c IOC" = "#38bdf8", "3c IOC" = "#f43f5e"),
                       type = "scatter", mode = "lines+markers",
                       text = ~sprintf("Delay=%ds | %s | ROI=%+.2f%% [%.2f%%, %.2f%%] | Fill=%.1f%% | E_clus=%.2f",
                                       delay_sec, slip_label, taker_net_roi_pct, ci_lo_pct, ci_hi_pct, fill_rate_pct, shafer_e_clus),
                       hoverinfo = "text") |>
  plotly::layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
                 title = "EXP-090: Feed-Lag & IOC Slippage ROI Frontier",
                 xaxis = list(title = "Delay (sec)", gridcolor = "#1e293b"),
                 yaxis = list(title = "Net Taker ROI (%)", gridcolor = "#1e293b"))
save_4assets(gg1, pl1, fig1_df, "fig_90_feedlag_slippage_roi")

# Figure 2: Orderbook Depth Capacity Frontier ($10k Causal S2 Bankroll, 20s Delay)
fig2_df <- depth_tbl |> mutate(slip_label = paste0(base_slip_c, "c Base IOC"))
gg2 <- ggplot(fig2_df, aes(x = factor(depth_cap), y = total_pnl_usd, fill = slip_label)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_col(position = "dodge", width = 0.65, alpha = 0.9) +
  geom_text(aes(label = sprintf("$%+.0f\n(%.1f%% ROI)", total_pnl_usd, net_roi_pct)),
            position = position_dodge(width = 0.65), vjust = -0.3, color = "#f8fafc", size = 3.0, fontface = "bold") +
  scale_fill_manual(values = c("1c Base IOC" = "#10b981", "2c Base IOC" = "#38bdf8")) +
  labs(
    title = "EXP-090: Orderbook Depth Capacity Frontier ($10k Causal S2 Bankroll, 20s Delay)",
    subtitle = "1 best-edge strike/inning | Tiered book-walking (>25 contracts) | Causal 5% game & 50% daily caps",
    x = "Per-Signal Contract Depth Cap (Q_max)", y = "Realized H2 Dollar P&L (USD)", fill = "Base Slippage",
    caption = "mlbr Wave 4 | ADR-087 quadrature epistemic shrinkage + ADR-023 rounded taker fees"
  ) +
  theme_cyber()

pl2 <- plotly::plot_ly(fig2_df, x = ~factor(depth_cap), y = ~total_pnl_usd, color = ~slip_label,
                       colors = c("1c Base IOC" = "#10b981", "2c Base IOC" = "#38bdf8"),
                       type = "bar",
                       text = ~sprintf("Cap=%d | %s (eff %.2fc) | P&L=$%+.0f | ROI=%+.2f%% | MaxDD=%.1f%% | Calmar=%.2f",
                                       depth_cap, slip_label, eff_slip_c, total_pnl_usd, net_roi_pct, max_dd_pct, calmar),
                       hoverinfo = "text") |>
  plotly::layout(barmode = "group", paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
                 title = "EXP-090: Orderbook Depth Capacity Frontier",
                 xaxis = list(title = "Depth Cap (Contracts)", gridcolor = "#1e293b"),
                 yaxis = list(title = "Dollar P&L (USD)", gridcolor = "#1e293b"))
save_4assets(gg2, pl2, fig2_df, "fig_90_depth_capacity_frontier")

# Figure 3: Causal S2_Corr_Epistemic Daily Equity Curve (Q_max = 25 & 50, 1c vs 2c IOC)
fig3_df <- equity_tbl |>
  filter(depth_cap %in% c(25L, 50L)) |>
  mutate(curve = sprintf("%dc IOC | Q=%d", slip_c, depth_cap))

gg3 <- ggplot(fig3_df, aes(x = game_date, y = equity, color = curve)) +
  geom_hline(yintercept = B0, color = "#64748b", linetype = "dashed") +
  geom_line(linewidth = 1.05) +
  scale_color_manual(values = c("1c IOC | Q=25" = "#10b981", "1c IOC | Q=50" = "#38bdf8",
                                "2c IOC | Q=25" = "#f59e0b", "2c IOC | Q=50" = "#f43f5e")) +
  labs(
    title = "EXP-090: 2027 Dress Rehearsal — Causal S2_Corr_Epistemic Bankroll Trajectory (20s Delay)",
    subtitle = "Starting $10,000 | ADR-087 Quadrature Epistemic Kelly | Causal 5% game cap | Real 2026 H2 tape",
    x = "2026 H2 Trading Date", y = "Portfolio Equity (USD)", color = "Execution Profile",
    caption = "mlbr Wave 4 | ADR-086 + ADR-087 unified live dress rehearsal"
  ) +
  theme_cyber()

pl3 <- plotly::plot_ly(fig3_df, x = ~game_date, y = ~equity, color = ~curve,
                       colors = c("1c IOC | Q=25" = "#10b981", "1c IOC | Q=50" = "#38bdf8",
                                  "2c IOC | Q=25" = "#f59e0b", "2c IOC | Q=50" = "#f43f5e"),
                       type = "scatter", mode = "lines",
                       text = ~sprintf("%s | %s | Equity=$%.0f | DD=%.1f%%", game_date, curve, equity, drawdown_pct),
                       hoverinfo = "text") |>
  plotly::layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
                 title = "EXP-090: Causal S2_Corr_Epistemic Dress Rehearsal Equity",
                 xaxis = list(title = "Date", gridcolor = "#1e293b"),
                 yaxis = list(title = "Equity (USD)", gridcolor = "#1e293b"))
save_4assets(gg3, pl3, fig3_df, "fig_90_s2_dress_rehearsal_equity")

# Pre-Registered Gate Evaluation (includes 30s @ 2c per Spec 90)
r_5s_1c  <- lat_tbl |> filter(delay_sec == 5L,  slip_c == 1L) |> slice(1)
r_30s_1c <- lat_tbl |> filter(delay_sec == 30L, slip_c == 1L) |> slice(1)
r_5s_2c  <- lat_tbl |> filter(delay_sec == 5L,  slip_c == 2L) |> slice(1)
r_30s_2c <- lat_tbl |> filter(delay_sec == 30L, slip_c == 2L) |> slice(1)

gate_feedlag <- (r_5s_1c$ci_lo_pct > 0) && (r_30s_1c$ci_lo_pct > 0) &&
                (r_5s_2c$taker_net_roi_pct > 0) && (r_30s_2c$taker_net_roi_pct > 0)
gate_depth   <- nrow(depth_tbl) == 8L && all(is.finite(depth_tbl$net_roi_pct))
gate_eod     <- eod_reconciled_100
overall_pass <- gate_feedlag && gate_depth && gate_eod

summary_90 <- list(
  experiment = "EXP-090",
  mode = if (is_smoke) "smoke" else "full",
  elapsed_sec = round(proc.time()[["elapsed"]] - t0, 1),
  n_sig0 = n_sig0,
  n_replay_orders = n_replay_orders,
  gate_feedlag = gate_feedlag,
  gate_depth   = gate_depth,
  gate_eod     = gate_eod,
  overall_status = if (overall_pass) "VALIDATED" else "REJECTED",
  latency_frontier = lat_tbl,
  depth_capacity   = depth_tbl
)
jsonlite::write_json(summary_90, file.path(out_mod, "exp090_summary.json"), auto_unbox = TRUE, pretty = TRUE)

cat(sprintf("=== EXP-090 Complete in %.1fs | FeedLag=%s | Depth=%s | EOD=%s => %s ===\n",
            summary_90$elapsed_sec, gate_feedlag, gate_depth, gate_eod, summary_90$overall_status))
