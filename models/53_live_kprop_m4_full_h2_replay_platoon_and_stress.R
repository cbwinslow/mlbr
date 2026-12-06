#!/usr/bin/env Rscript
# ==============================================================================
# EXP-053: Full-H2 Production Paper-Trader Replay of M4 (whiff_post + next3_k_prior),
#          Platoon-Split Ablation (M5) & 10,000-Path Block-Bootstrap Stress Audit
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(duckdb); library(DBI)
  library(MASS); library(tibble); library(ggplot2); library(plotly); library(htmlwidgets)
})

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
setwd(lake)
dir.create("data/gold", recursive = TRUE, showWarnings = FALSE)
dir.create("site/figures", recursive = TRUE, showWarnings = FALSE)
source("R/live_kprop_paper_trader.R")

con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbExecute(con, "PRAGMA threads=8")

cat("=== EXP-053: Part 1 — M2 vs M4 vs M5 (Platoon-Split Lineup Pocket) Ablation ===\n")
bat_seed <- load_prior_season_batter_seed(lake)
bat_plat_25 <- DBI::dbGetQuery(con, "
  SELECT CAST(batter AS INTEGER) AS batter_id,
         CASE WHEN p_throws = stand THEN 1 ELSE 0 END AS same_hand,
         COUNT(*) AS pa_25p,
         SUM(CASE WHEN events LIKE 'strikeout%' THEN 1 ELSE 0 END) AS k_25p
  FROM read_parquet('data/raw/statcast/statcast-2025-*.parquet', union_by_name=true)
  WHERE events IS NOT NULL AND batter IS NOT NULL AND p_throws IN ('L','R') AND stand IN ('L','R')
  GROUP BY 1, 2
") |> as_tibble()

sched26 <- open_dataset("data/raw/mlbmeta/schedule-2026.parquet") |>
  select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |> distinct(game_pk, .keep_all = TRUE) |> collect()

live_ts <- open_dataset("data/raw/mlbmeta/live_pitch_timestamps/season=2026") |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts)
               else suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
  ) |> filter(!is.na(ts_epoch))

# Strictly causal d < t platoon-split batter K-rate prior (shrunk m=80 PA toward batter's overall prior)
bat_day_ov <- live_ts |>
  filter(is_last_pitch_of_pa == TRUE, !is.na(batter_id)) |>
  group_by(batter_id = as.integer(batter_id), game_date) |>
  summarise(pa = n(), k = sum(as.integer(is_strikeout_pa), na.rm = TRUE), .groups = "drop") |>
  arrange(batter_id, game_date) |> group_by(batter_id) |>
  mutate(cum_pa = cumsum(pa) - pa, cum_k = cumsum(k) - k) |> ungroup() |>
  left_join(bat_seed, by = "batter_id") |>
  mutate(k_ov = (coalesce(k_seed, 0) + cum_k + 100 * 0.224) / (coalesce(pa_seed, 0) + cum_pa + 100)) |>
  select(batter_id, game_date, k_ov)

bat_day_pl <- live_ts |>
  filter(is_last_pitch_of_pa == TRUE, !is.na(batter_id), pitch_hand %in% c("L","R"), bat_side %in% c("L","R")) |>
  mutate(batter_id = as.integer(batter_id), same_hand = as.integer(pitch_hand == bat_side)) |>
  group_by(batter_id, same_hand, game_date) |>
  summarise(pa = n(), k = sum(as.integer(is_strikeout_pa), na.rm = TRUE), .groups = "drop") |>
  arrange(batter_id, same_hand, game_date) |> group_by(batter_id, same_hand) |>
  mutate(cum_pa = cumsum(pa) - pa, cum_k = cumsum(k) - k) |> ungroup() |>
  left_join(bat_plat_25, by = c("batter_id", "same_hand")) |>
  left_join(bat_day_ov, by = c("batter_id", "game_date")) |>
  mutate(
    k_ov = coalesce(k_ov, 0.224),
    # Shrink platoon split (m = 80 PA) toward batter's overall K-rate + empirical +2.5pp same-hand / -1.5pp opp-hand prior shift
    pl_base = pmin(pmax(k_ov + ifelse(same_hand == 1L, 0.020, -0.012), 0.08), 0.45),
    k_plat = (coalesce(k_25p, 0) + cum_k + 80.0 * pl_base) / (coalesce(pa_25p, 0) + cum_pa + 80.0)
  ) |> select(batter_id, same_hand, game_date, k_plat)

pa_pl <- live_ts |>
  filter(is_last_pitch_of_pa == TRUE, inning >= 1L, inning <= 5L, !is.na(batter_id)) |>
  mutate(batter_id = as.integer(batter_id), half_inning = tolower(as.character(half_inning)),
         same_hand = as.integer(pitch_hand == bat_side)) |>
  arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
  left_join(bat_day_pl, by = c("batter_id", "same_hand", "game_date")) |>
  mutate(k_plat = coalesce(k_plat, 0.224))

sp_pl <- split(pa_pl[, c("game_pk","half_inning","inning","k_plat")], paste(pa_pl$game_pk, pa_pl$half_inning, sep="_"))
plat_pkt <- bind_rows(lapply(sp_pl, function(sub) {
  nr <- nrow(sub); slots <- ((seq_len(nr) - 1L) %% 9L) + 1L
  inns <- sort(unique(sub$inning)); out <- vector("list", length(inns))
  sk <- rep(NA_real_, 9L); ptr <- 1L
  for (j in seq_along(inns)) {
    ic <- inns[j]
    while (ptr <= nr && sub$inning[ptr] <= ic) { sk[slots[ptr]] <- sub$k_plat[ptr]; ptr <- ptr + 1L }
    n_obs <- ptr - 1L; vk <- sk[is.finite(sk)]
    lu <- if (length(vk) > 0L) mean(vk) else 0.224
    n3p <- if (all(is.finite(sk))) mean(sk[((n_obs + 0:2) %% 9L) + 1L]) else lu
    out[[j]] <- data.frame(game_pk=sub$game_pk[1L], half_inning=sub$half_inning[1L], inning=ic,
                           next3_platoon_k_prior=n3p, stringsAsFactors=FALSE)
  }
  do.call(rbind, out)
})) |> as_tibble()

sp_keys <- live_ts |> filter(inning == 1L) |> arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
  group_by(game_pk, half_inning) |>
  summarise(sp_mlbam = as.integer(first(pitcher_id)), sp_name = as.character(first(pitcher_name)), .groups = "drop")

bp_feat  <- mlbr::bullpen_workload_features(live_ts, sched26)
pkt_feat <- mlbr::lineup_pocket_k_features(live_ts, batter_seed_df = bat_seed, innings = 1:5)
chk_bio  <- mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = sp_keys, innings = 1:5) |>
  mutate(game_date = as.Date(game_date), sp_mlbam = as.integer(sp_mlbam), half_inning = tolower(as.character(half_inning))) |>
  left_join(sp_keys |> select(game_pk, half_inning, sp_name), by = c("game_pk", "half_inning")) |>
  left_join(bp_feat |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d), by = c("game_pk", "half_inning")) |>
  left_join(pkt_feat |> select(game_pk, half_inning, inning, next3_k_prior), by = c("game_pk", "half_inning", "inning")) |>
  left_join(plat_pkt, by = c("game_pk", "half_inning", "inning")) |>
  mutate(bp_pitches_3d = coalesce(bp_pitches_3d, 0.0), bp_pitches_7d = coalesce(bp_pitches_7d, 0.0),
         next3_k_prior = coalesce(next3_k_prior, 0.224), next3_platoon_k_prior = coalesce(next3_platoon_k_prior, 0.224))

sp_prior <- chk_bio |>
  group_by(sp_mlbam, game_date, game_pk) |>
  summarise(bf = max(final_bf), k = max(actual_so), csw = max(csw_so_far), whiff = max(whiff_so_far), p = max(pitches_so_far), .groups = "drop") |>
  group_by(sp_mlbam, game_date) |>
  summarise(bf = sum(bf), k = sum(k), csw = sum(csw), whiff = sum(whiff), p = sum(p), .groups = "drop") |>
  arrange(sp_mlbam, game_date) |> group_by(sp_mlbam) |>
  mutate(cum_bf = cumsum(bf) - bf, cum_k = cumsum(k) - k, cum_p = cumsum(p) - p,
         cum_csw = cumsum(csw) - csw, cum_whiff = cumsum(whiff) - whiff,
         dyn_k = (cum_k + 60*0.225)/(cum_bf + 60), dyn_csw = (cum_csw + 150*0.285)/(cum_p + 150),
         dyn_whiff = (cum_whiff + 150*0.115)/(cum_p + 150), mu_so = pmax(dyn_k * 22.0, 2.0)) |>
  ungroup() |> select(sp_mlbam, game_date, dyn_k, dyn_csw, dyn_whiff, mu_so)

chk_all <- chk_bio |> left_join(sp_prior, by = c("sp_mlbam", "game_date")) |>
  mutate(dyn_k = coalesce(dyn_k, 0.225), dyn_csw = coalesce(dyn_csw, 0.285),
         dyn_whiff = coalesce(dyn_whiff, 0.115), mu_so = coalesce(mu_so, 4.8))

tr_df <- chk_all |> filter(game_date <= as.Date("2026-06-30"))
te_df <- chk_all |> filter(game_date >= as.Date("2026-07-01"))

# M2 (whiff_post only), M4 (whiff_post + next3_k_prior via pkg/mlbr Release #8), M5 (platoon-split next3)
m2_fit <- mlbr::fit_live_hook_survival(tr_df |> select(-next3_k_prior), newdata = te_df |> select(-next3_k_prior), cross_fit = TRUE)
m4_fit <- mlbr::fit_live_hook_survival(tr_df, newdata = te_df, cross_fit = TRUE)
m5_fit <- mlbr::fit_live_hook_survival(
  tr_df |> mutate(next3_k_prior = next3_platoon_k_prior),
  newdata = te_df |> mutate(next3_k_prior = next3_platoon_k_prior),
  cross_fit = TRUE
)
stopifnot(isTRUE(m4_fit$used_whiff), isTRUE(m4_fit$used_next3))
te_df$mu_m2 <- m2_fit$predictions$mu_rem; alpha_m2 <- 1.0 / m2_fit$theta_rem
te_df$mu_m4 <- m4_fit$predictions$mu_rem; alpha_m4 <- 1.0 / m4_fit$theta_rem
te_df$mu_m5 <- m5_fit$predictions$mu_rem; alpha_m5 <- 1.0 / m5_fit$theta_rem
norm_k <- function(x) gsub("[^a-z0-9]", "", tolower(iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")))
k_mkts <- DBI::dbGetQuery(con, "
  SELECT ticker, event_ticker, yes_sub_title, TRY_CAST(floor_strike AS DOUBLE) AS floor_strike,
         CASE WHEN result = 'yes' THEN 1 ELSE 0 END AS y_out
  FROM read_parquet('data/raw/markets_history/kalshi/kalshi_market/series=KXMLBKS/*.parquet', union_by_name=true)
  WHERE result IN ('yes', 'no') AND floor_strike IS NOT NULL
") |> as_tibble() |> mutate(
  ev_suf = sub("^KXMLBKS-", "", event_ticker),
  game_date = suppressWarnings(as.Date(substr(ev_suf, 1, 7), format = "%y%b%d")),
  name_key = norm_k(trimws(sub(":.*$", "", yes_sub_title))),
  strike = as.integer(ceiling(floor_strike))
) |> filter(!is.na(game_date), game_date >= as.Date("2026-07-01")) |>
  group_by(game_date, name_key) |> filter(n_distinct(event_ticker) == 1L) |> ungroup()

te_u <- te_df |> mutate(name_key = norm_k(sp_name)) |>
  group_by(game_date, name_key) |> filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |> ungroup()

k_pairs <- te_u |> inner_join(k_mkts, by = c("game_date", "name_key"), relationship = "many-to-many") |>
  select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, mu_m2, mu_m4, mu_m5, ticker, strike, y_out)
DBI::dbWriteTable(con, "k_pairs53", k_pairs, overwrite = TRUE)

k_h2 <- DBI::dbGetQuery(con, "
  WITH raw_c AS (
    SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
      COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
      COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask,
      COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol_20m
    FROM read_parquet('data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
    INNER JOIN (SELECT DISTINCT ticker FROM k_pairs53) t ON c.ticker = t.ticker
  ),
  clean_c AS (SELECT * FROM raw_c WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL AND yes_bid > 0 AND yes_ask < 1 AND yes_ask >= yes_bid),
  first_q AS (
    SELECT p.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask, c.vol_20m, (c.yes_ask - c.yes_bid) AS spread, 0.5*(c.yes_bid + c.yes_ask) AS mid,
      ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM k_pairs53 p INNER JOIN clean_c c ON p.ticker = c.ticker AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
  )
  SELECT * FROM first_q WHERE rn = 1
") |> as_tibble() |> mutate(
  game_date = as.Date(game_date),
  p_m2 = mlbr::live_count_prop_prob(k_so_far, mu_m2, strike, overdispersion = alpha_m2),
  p_m4 = mlbr::live_count_prop_prob(k_so_far, mu_m4, strike, overdispersion = alpha_m4),
  p_m5 = mlbr::live_count_prop_prob(k_so_far, mu_m5, strike, overdispersion = alpha_m5)
)
DBI::dbDisconnect(con, shutdown = TRUE)
cat(sprintf("H2 Locked Test quotes: %d across %d games (%d active days)\n",
            nrow(k_h2), n_distinct(k_h2$game_pk), n_distinct(k_h2$game_date)))

# Part 1: M2 vs M4 vs M5 Platoon Ablation
calc_ll <- function(p, y) mean(ifelse(y == 1L, -log(pmin(pmax(p, 1e-4), 1-1e-4)), -log(pmin(pmax(1-p, 1e-4), 1-1e-4))))
plat_df <- tibble(
  model_id = c("M2_WhiffPost", "M4_Plus_Next3", "M5_Plus_PlatoonNext3"),
  n_quotes = nrow(k_h2),
  n_games  = n_distinct(k_h2$game_pk),
  brier    = c(mean((k_h2$p_m2 - k_h2$y_out)^2), mean((k_h2$p_m4 - k_h2$y_out)^2), mean((k_h2$p_m5 - k_h2$y_out)^2)),
  logloss  = c(calc_ll(k_h2$p_m2, k_h2$y_out), calc_ll(k_h2$p_m4, k_h2$y_out), calc_ll(k_h2$p_m5, k_h2$y_out)),
  stage2_next3_z = c(NA_real_,
                     summary(m4_fit$fit_k_rem)$coefficients["next3_k_prior","z value"],
                     summary(m5_fit$fit_k_rem)$coefficients["next3_k_prior","z value"])
) |> mutate(
  delta_ll_vs_m2 = logloss - logloss[model_id == "M2_WhiffPost"],
  delta_ll_vs_m4 = logloss - logloss[model_id == "M4_Plus_Next3"],
  ac1_platoon_wins = (model_id == "M5_Plus_PlatoonNext3") & (delta_ll_vs_m4 < -0.00010)
)
print(plat_df)
write_parquet(plat_df, "data/gold/kalshi_2026_live_kprop_m4_platoon_ablation.parquet")

cat("\n=== EXP-053: Part 2 — Full-H2 107-Day Production Paper-Trader Replay (M2 vs M4) ===\n")
run_prod_replay <- function(df, p_col, mod_label, tier_name, side_mode, slip_c, B = 2000L, seed = 53L) {
  cfg <- parse_cli_args(c("--tier", tier_name, "--kelly", "0.02", "--cap", "0.005",
                          "--max-daily-risk", "0.25", "--slippage-c", as.character(slip_c),
                          "--bankroll", "10000", "--side", side_mode))
  q_in <- df |> mutate(p_model = .data[[p_col]])
  sel  <- score_and_select_orders(q_in, cfg)
  if (identical(side_mode, "no_only")) sel <- sel |> filter(side == "NO")
  res  <- size_and_settle_paper_orders(sel, cfg)
  ord  <- res$orders |> filter(contracts > 0L)
  dly  <- res$daily |> mutate(model_id = mod_label, strategy = sprintf("%s_%s", tier_name, ifelse(side_mode=="no_only","NO_Only","All")), slippage_c = slip_c)

  roi_pt <- sum(ord$pnl_usd) / sum(ord$stake_usd)
  g <- ord |> group_by(game_pk) |> summarise(gp = sum(pnl_usd), gc = sum(stake_usd), .groups = "drop")
  set.seed(seed); ng <- nrow(g)
  b <- replicate(B, { idx <- sample.int(ng, ng, replace = TRUE); sum(g$gp[idx]) / sum(g$gc[idx]) })
  ci <- as.numeric(quantile(b, c(0.025, 0.975), na.rm = TRUE))

  dly_ret <- dly$day_pnl_usd / pmax(dly$sod_bankroll, 1.0)
  sharpe <- if (sd(dly_ret) > 0) mean(dly_ret) / sd(dly_ret) * sqrt(nrow(dly)) else NA_real_
  max_dd <- min(dly$drawdown_pct, 0.0)
  calmar <- if (max_dd < 0) ((res$end_bankroll / 10000.0) - 1.0) / abs(max_dd) else NA_real_

  list(
    summary = tibble(
      model_id = mod_label, tier = tier_name, side = side_mode, slippage_c = slip_c,
      strategy = sprintf("%s_%s", tier_name, ifelse(side_mode=="no_only","NO_Only","All")),
      n_days = nrow(dly), n_orders = nrow(ord), n_games = ng,
      total_stake = sum(ord$stake_usd), net_pnl = sum(ord$pnl_usd),
      roi = roi_pt, ci_lo = ci[1], ci_hi = ci[2],
      end_bankroll = res$end_bankroll, max_dd = max_dd, h2_sharpe = sharpe, calmar = calmar,
      ac2_pass = (ci[1] > 0.0)
    ),
    daily = dly
  )
}

grid <- expand.grid(
  mod = c("M2_WhiffPost", "M4_Plus_Next3"),
  tier = c("T5", "T6"),
  side = c("all", "no_only"),
  slip = c(1.0, 2.0),
  stringsAsFactors = FALSE
)
rep_list <- lapply(seq_len(nrow(grid)), function(i) {
  p_col <- ifelse(grid$mod[i] == "M2_WhiffPost", "p_m2", "p_m4")
  run_prod_replay(k_h2, p_col, grid$mod[i], grid$tier[i], grid$side[i], grid$slip[i])
})
replay_sum <- bind_rows(lapply(rep_list, `[[`, "summary"))
daily_all  <- bind_rows(lapply(rep_list, `[[`, "daily"))
print(replay_sum |> filter(slippage_c == 1.0) |> select(model_id, strategy, n_orders, roi, ci_lo, ci_hi, end_bankroll, max_dd, calmar, ac2_pass))
write_parquet(replay_sum, "data/gold/kalshi_2026_live_kprop_m4_full_h2_replay.parquet")

cat("\n=== EXP-053: Part 3 — 10,000-Path 3-Day Contiguous Block-Bootstrap Stress Test (AC3) ===\n")
run_stress <- function(dly_df, strat_label, n_paths = 10000L, block_len = 3L, seed = 530L) {
  r <- dly_df$day_pnl_usd / pmax(dly_df$sod_bankroll, 1.0)
  n_d <- length(r)
  n_blk <- ceiling(n_d / block_len)
  max_start <- max(1L, n_d - block_len + 1L)
  set.seed(seed)
  max_dds <- numeric(n_paths)
  w5_dds  <- numeric(n_paths)
  end_bs  <- numeric(n_paths)
  for (s in seq_len(n_paths)) {
    starts <- sample.int(max_start, n_blk, replace = TRUE)
    idx <- unlist(lapply(starts, function(st) st:(st + block_len - 1L)))[seq_len(n_d)]
    rr <- r[idx]
    eq <- 10000.0 * cumprod(pmax(1.0 + rr, 0.01))
    pk <- cummax(pmax(eq, 10000.0))
    max_dds[s] <- min((eq - pk) / pk, 0.0)
    # 5-day rolling return
    eq_lag <- c(10000.0, eq[seq_len(n_d - 1L)])
    eq_5   <- c(rep(10000.0, min(5L, n_d)), eq[seq_len(max(0L, n_d - 5L))])
    w5_dds[s] <- min((eq - eq_5) / pmax(eq_5, 1.0), 0.0)
    end_bs[s] <- eq[n_d]
  }
  tibble(
    strategy       = strat_label,
    n_paths        = n_paths,
    block_len_days = block_len,
    obs_max_dd     = min(dly_df$drawdown_pct, 0.0),
    p50_max_dd     = median(max_dds),
    p95_max_dd     = as.numeric(quantile(max_dds, 0.05)),
    p99_max_dd     = as.numeric(quantile(max_dds, 0.01)),
    p95_worst_5d   = as.numeric(quantile(w5_dds, 0.05)),
    prob_dd_le_25  = mean(max_dds <= -0.25),
    prob_profit    = mean(end_bs > 10000.0),
    p10_end_bank   = as.numeric(quantile(end_bs, 0.10)),
    p50_end_bank   = median(end_bs)
  )
}

stress_df <- bind_rows(lapply(c("T5_All", "T5_NO_Only", "T6_All", "T6_NO_Only"), function(st) {
  sub_d <- daily_all |> filter(model_id == "M4_Plus_Next3", strategy == st, slippage_c == 1.0) |> arrange(game_date)
  run_stress(sub_d, st)
}))
print(stress_df)
write_parquet(stress_df, "data/gold/kalshi_2026_live_kprop_m4_drawdown_stress.parquet")

cat("\n=== EXP-053: Part 4 — Generating Dark Cyber 4-Asset Figures ===\n")
theme_cyber <- theme_minimal(base_size = 12) + theme(
  plot.background = element_rect(fill = "#0D1117", color = NA), panel.background = element_rect(fill = "#0D1117", color = NA),
  panel.grid.major = element_line(color = "#21262D", linewidth = 0.4), panel.grid.minor = element_blank(),
  text = element_text(color = "#E6EDF3"), axis.text = element_text(color = "#C9D1D9"),
  plot.title = element_text(color = "#58A6FF", face = "bold", size = 14),
  plot.subtitle = element_text(color = "#8B949E", size = 10.5), legend.position = "bottom", legend.title = element_blank()
)

# Fig 1: Anonymized daily equity curve (M4 vs M2 on T5_NO_Only & T6_NO_Only at +1c)
fig1_df <- daily_all |>
  filter(slippage_c == 1.0, strategy %in% c("T5_NO_Only", "T6_NO_Only")) |>
  mutate(curve = sprintf("%s | %s", ifelse(model_id == "M4_Plus_Next3", "M4 (Whiff+Next3)", "M2 (Whiff)"), strategy)) |>
  select(game_date, curve, eod_bankroll, drawdown_pct)

p1 <- ggplot(fig1_df, aes(x = game_date, y = eod_bankroll, color = curve)) +
  geom_hline(yintercept = 10000, linetype = "dashed", color = "#8B949E", linewidth = 0.6) +
  geom_line(linewidth = 1.05, alpha = 0.92) +
  scale_color_manual(values = c(
    "M4 (Whiff+Next3) | T5_NO_Only" = "#3FB950",
    "M2 (Whiff) | T5_NO_Only"       = "#58A6FF",
    "M4 (Whiff+Next3) | T6_NO_Only" = "#D29922",
    "M2 (Whiff) | T6_NO_Only"       = "#BC8CFF"
  )) +
  scale_y_continuous(labels = function(x) sprintf("$%s", format(round(x), big.mark = ","))) +
  labs(
    title = "EXP-053: Full-H2 Paper-Trader Equity Curve — M4 (Whiff+Next3) vs. M2 (+1c Slippage)",
    subtitle = "107 active H2 days | 0.02x Kelly | 0.50% cap | 25% daily risk | Exact order-level Kalshi taker fees",
    x = "2026 Locked Test Date (H2)", y = "End-of-Day Bankroll (USD)",
    caption = "MLBR Tier 5 | R/live_kprop_paper_trader.R (pkg/mlbr Release #8) | Anonymized daily equity (ADR-021)"
  ) +
  theme_cyber

ggsave("site/figures/fig53_m4_full_h2_equity_vs_m2.png", p1, width = 10.5, height = 5.8, dpi = 300, bg = "#0D1117")
saveRDS(p1, "site/figures/fig53_m4_full_h2_equity_vs_m2.rds")
write_parquet(fig1_df, "site/figures/fig53_m4_full_h2_equity_vs_m2.parquet")

w1 <- plot_ly(fig1_df, x = ~game_date, y = ~eod_bankroll, color = ~curve,
              colors = c("#58A6FF", "#BC8CFF", "#3FB950", "#D29922"),
              type = "scatter", mode = "lines",
              text = ~sprintf("%s | %s | Bankroll: $%.0f | DD: %.1f%%", curve, game_date, eod_bankroll, drawdown_pct * 100),
              hoverinfo = "text") |>
  layout(title = list(text = "EXP-053: Full-H2 Paper-Trader Equity — M4 vs. M2 (+1c)", font = list(color = "#58A6FF")),
         paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117", font = list(color = "#E6EDF3"),
         xaxis = list(title = "", gridcolor = "#21262D"), yaxis = list(title = "Bankroll ($)", gridcolor = "#21262D"))
saveWidget(w1, "site/figures/fig53_m4_full_h2_equity_vs_m2.html", selfcontained = TRUE)
unlink("site/figures/fig53_m4_full_h2_equity_vs_m2_files", recursive = TRUE)

# Fig 2: 10,000-Path Monte Carlo MaxDD Stress Comparison
fig2_df <- bind_rows(
  stress_df |> transmute(strategy, metric = "Observed H2 MaxDD", dd_pct = obs_max_dd * 100),
  stress_df |> transmute(strategy, metric = "MC P50 MaxDD",      dd_pct = p50_max_dd * 100),
  stress_df |> transmute(strategy, metric = "MC P95 MaxDD",      dd_pct = p95_max_dd * 100),
  stress_df |> transmute(strategy, metric = "MC P99 MaxDD",      dd_pct = p99_max_dd * 100)
) |> mutate(metric = factor(metric, levels = c("Observed H2 MaxDD", "MC P50 MaxDD", "MC P95 MaxDD", "MC P99 MaxDD")))

p2 <- ggplot(fig2_df, aes(x = strategy, y = dd_pct, fill = metric)) +
  geom_col(position = position_dodge(0.75), width = 0.68, alpha = 0.92) +
  geom_hline(yintercept = -25, linetype = "dashed", color = "#F85149", linewidth = 0.8) +
  geom_hline(yintercept = -12, linetype = "dotted", color = "#D29922", linewidth = 0.7) +
  scale_fill_manual(values = c("Observed H2 MaxDD" = "#58A6FF", "MC P50 MaxDD" = "#3FB950",
                               "MC P95 MaxDD" = "#D29922", "MC P99 MaxDD" = "#F85149")) +
  labs(
    title = "EXP-053: 10,000-Path 3-Day Block-Bootstrap Drawdown Stress Test (M4 +1c)",
    subtitle = "Dashed red = -25% HALT circuit breaker | Dotted amber = -12% WARN threshold",
    x = NULL, y = "Maximum Drawdown (%)",
    caption = "MLBR Tier 5 | 10,000 simulated 107-day H2 seasons | ADR-021"
  ) +
  theme_cyber

ggsave("site/figures/fig53_m4_montecarlo_drawdown_stress.png", p2, width = 10, height = 5.6, dpi = 300, bg = "#0D1117")
saveRDS(p2, "site/figures/fig53_m4_montecarlo_drawdown_stress.rds")
write_parquet(fig2_df, "site/figures/fig53_m4_montecarlo_drawdown_stress.parquet")

w2 <- plot_ly(fig2_df, x = ~strategy, y = ~dd_pct, color = ~metric,
              colors = c("#58A6FF", "#3FB950", "#D29922", "#F85149"), type = "bar",
              text = ~sprintf("%s | %s: %.2f%%", strategy, metric, dd_pct), hoverinfo = "text") |>
  layout(barmode = "group", title = list(text = "EXP-053: 10,000-Path Monte Carlo MaxDD Stress Test (M4 +1c)", font = list(color = "#58A6FF")),
         paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117", font = list(color = "#E6EDF3"),
         xaxis = list(title = "", gridcolor = "#21262D"), yaxis = list(title = "Max Drawdown (%)", gridcolor = "#21262D"))
saveWidget(w2, "site/figures/fig53_m4_montecarlo_drawdown_stress.html", selfcontained = TRUE)
unlink("site/figures/fig53_m4_montecarlo_drawdown_stress_files", recursive = TRUE)
cat("=== EXP-053 COMPLETE ===\n")