#!/usr/bin/env Rscript
# ==============================================================================
# EXP-049: 2026 MLB ABS Challenge Regime (KB arxiv_2609_03786) &
#          Live In-Game Hook-Survival Transfer to KXMLBHA, KXMLBERA, KXMLBF5TOTAL
# Spec: specs/49_kalshi_2026_abs_regime_and_live_pitcher_props_ha_era_f5.md
# Target ADR: ADR-047
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(duckdb)
  library(DBI)
  library(tibble)
  library(stringr)
  library(ggplot2)
  library(patchwork)
  library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
SMOKE <- "--smoke" %in% args
FULL  <- "--full"  %in% args
if (!SMOKE && !FULL) SMOKE <- TRUE

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
set.seed(49L)

cat(sprintf("=== EXP-049 [%s] ===\n", if (FULL) "FULL" else "SMOKE"))

boot_ci_by_date <- function(df, stat_fn, B = 1000L, seed = 49L) {
  dates <- sort(unique(df$game_date))
  if (length(dates) < 3L) return(c(est = stat_fn(df), lo = NA_real_, hi = NA_real_))
  est <- stat_fn(df)
  set.seed(seed)
  idx_by_d <- split(seq_len(nrow(df)), df$game_date)
  n_d <- length(idx_by_d)
  vals <- numeric(B)
  for (b in seq_len(B)) {
    samp_d <- sample.int(n_d, n_d, replace = TRUE)
    rows <- unlist(idx_by_d[samp_d], use.names = FALSE)
    vals[b] <- stat_fn(df[rows, , drop = FALSE])
  }
  qs <- stats::quantile(vals, probs = c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  c(est = est, lo = qs[1], hi = qs[2])
}

logloss_vec <- function(y, p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}

sim_daily_kelly <- function(df, kelly_mult = 0.02, cap_per_trade = 0.005) {
  if (nrow(df) == 0L) {
    return(list(end_bankroll = 1.0, total_ret = 0.0, max_dd = 0.0, n_days = 0L, daily = tibble()))
  }
  df <- df[order(df$game_date), , drop = FALSE]
  days <- sort(unique(df$game_date))
  bankroll <- 1.0
  peak <- 1.0
  max_dd <- 0.0
  daily_rows <- vector("list", length(days))
  for (i in seq_along(days)) {
    sub <- df[df$game_date == days[i], , drop = FALSE]
    sod_b <- bankroll
    day_pnl <- 0.0
    for (j in seq_len(nrow(sub))) {
      p_win <- sub$p_side[j]
      c_in  <- sub$cost_per_contract[j]
      if (is.na(p_win) || is.na(c_in) || c_in <= 0 || c_in >= 1) next
      f_full <- (p_win - c_in) / (1.0 - c_in)
      f_bet  <- min(max(f_full * kelly_mult, 0.0), cap_per_trade)
      stake  <- sod_b * f_bet
      if (stake <= 0) next
      n_c <- stake / c_in
      pnl <- if (sub$side_won[j] == 1L) n_c * (1.0 - c_in) else -stake
      day_pnl <- day_pnl + pnl
    }
    bankroll <- max(sod_b + day_pnl, 1e-6)
    peak <- max(peak, bankroll)
    dd <- (bankroll - peak) / peak
    max_dd <- min(max_dd, dd)
    daily_rows[[i]] <- tibble(game_date = days[i], bankroll = bankroll, dd = dd, n_trades = nrow(sub))
  }
  list(
    end_bankroll = bankroll,
    total_ret = bankroll - 1.0,
    max_dd = max_dd,
    n_days = length(days),
    daily = bind_rows(daily_rows)
  )
}

# ==============================================================================
# PART A: 2025 (Pre-ABS) vs 2026 (ABS Challenge Era) Strike-Zone Boundary Audit
# ==============================================================================
cat("\n--- PART A: 2025 vs 2026 MLB ABS Regime Audit (KB arxiv_2609_03786) ---\n")

load_taken_season <- function(yr) {
  files <- list.files(file.path(lake, "data/raw/statcast"),
                      pattern = sprintf("^statcast-%d-.*\\.parquet$", yr),
                      full.names = TRUE)
  if (SMOKE) files <- head(files, 2L)
  ds <- open_dataset(files)
  df <- ds |>
    filter(description %in% c("called_strike", "ball"),
           !is.na(plate_x), !is.na(plate_z), !is.na(sz_top), !is.na(sz_bot)) |>
    select(game_pk, game_date, plate_x, plate_z, sz_top, sz_bot,
           balls, strikes, inning, description, fielder_2) |>
    collect()
  df$game_date <- as.Date(df$game_date)
  df$season <- as.integer(yr)
  df
}

sc25_t <- load_taken_season(2025L)
sc26_t <- load_taken_season(2026L)

ump_all <- open_dataset(file.path(lake, "data/raw/mlbmeta/umpires.parquet")) |>
  filter(position %in% c("HP", "Home Plate")) |>
  select(game_pk, umpire_id = id) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect() |>
  mutate(umpire_id = as.integer(umpire_id))
ump26 <- open_dataset(file.path(lake, "data/raw/mlbmeta/umpires-2026.parquet")) |>
  filter(official_type == "Home Plate") |>
  select(game_pk, umpire_id) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect()
ump_map <- bind_rows(ump26, ump_all) |> distinct(game_pk, .keep_all = TRUE)

sc25_t <- left_join(sc25_t, ump_map, by = "game_pk")
sc26_t <- left_join(sc26_t, ump_map, by = "game_pk")

abs25 <- mlbr::abs_zone_boundary_features(sc25_t, band_ft = 0.25, prior_n = 150)
abs26 <- mlbr::abs_zone_boundary_features(sc26_t, band_ft = 0.25, prior_n = 150)

audit_count_bias <- function(p_df, yr) {
  b <- p_df |>
    filter(in_boundary_band, balls %in% 0:3, strikes %in% 0:2) |>
    mutate(count_str = paste0(balls, "-", strikes))
  b$count_str <- stats::relevel(factor(b$count_str), ref = "0-0")
  fit <- stats::lm(is_called_strike ~ in_true_zone + count_str, data = b)
  sm <- summary(fit)$coefficients
  extract_row <- function(cnt) {
    nm <- paste0("count_str", cnt)
    if (!(nm %in% rownames(sm))) return(tibble(season = yr, metric = paste0("count_", cnt, "_vs_00"), est = NA_real_, se = NA_real_, n_band = nrow(b)))
    tibble(season = yr, metric = paste0("count_", cnt, "_vs_00"),
           est = unname(sm[nm, "Estimate"]), se = unname(sm[nm, "Std. Error"]),
           n_band = nrow(b))
  }
  cat_sd <- b |> filter(!is.na(fielder_2)) |>
    group_by(fielder_2) |> summarise(n = n(), csoe = mean(csoe_raw), .groups = "drop") |>
    filter(n >= if (SMOKE) 30L else 150L) |>
    summarise(sd_val = stats::sd(csoe), n_ent = n())
  ump_sd <- b |> filter(!is.na(umpire_id)) |>
    group_by(umpire_id) |> summarise(n = n(), csoe = mean(csoe_raw), .groups = "drop") |>
    filter(n >= if (SMOKE) 30L else 150L) |>
    summarise(sd_val = stats::sd(csoe), n_ent = n())

  acc <- mean(b$is_called_strike == b$in_true_zone)
  bind_rows(
    extract_row("0-2"), extract_row("3-0"), extract_row("1-2"), extract_row("3-1"),
    tibble(season = yr, metric = "boundary_zone_accuracy", est = acc,
           se = sqrt(acc * (1 - acc) / nrow(b)), n_band = nrow(b)),
    tibble(season = yr, metric = "catcher_csoe_sd", est = cat_sd$sd_val, se = NA_real_, n_band = cat_sd$n_ent),
  ) |> bind_rows(if (!is.na(ump_sd$sd_val)) tibble(season = yr, metric = "umpire_csoe_sd", est = ump_sd$sd_val, se = NA_real_, n_band = ump_sd$n_ent) else tibble())
}

abs_compare <- inner_join(
  audit_count_bias(abs25$pitches, 2025L) |> rename(est_2025 = est, se_2025 = se, n_2025 = n_band),
  audit_count_bias(abs26$pitches, 2026L) |> rename(est_2026 = est, se_2026 = se, n_2026 = n_band),
  by = "metric"
) |>
  mutate(
    delta_26_minus_25 = est_2026 - est_2025,
    se_diff = sqrt(se_2025^2 + se_2026^2),
    z_stat = ifelse(!is.na(se_diff) & se_diff > 0, delta_26_minus_25 / se_diff, NA_real_),
    p_value = ifelse(!is.na(z_stat), 2 * stats::pnorm(-abs(z_stat)), NA_real_)
  )
print(abs_compare)

ac1_rows <- abs_compare |> filter(metric %in% c("count_0-2_vs_00", "count_3-0_vs_00"))
ac1_pass <- any(abs(ac1_rows$delta_26_minus_25) > 0.01 & ac1_rows$p_value < 0.001, na.rm = TRUE)
cat(sprintf("AC1 (ABS Count-Pressure Compression): %s\n", ac1_pass))

ump26_csoe <- abs26$game_csoe |>
  group_by(game_pk, game_date) |>
  summarise(ump_csoe_eb = mean(ump_csoe_eb, na.rm = TRUE), .groups = "drop")

# ==============================================================================
# PART B: 2026 Live In-Game Hook-Survival Transfer (KXMLBHA, KXMLBERA, KXMLBF5TOTAL)
# ==============================================================================
cat("\n--- PART B: Building 2026 Live Pitch/Checkpoint/Survival Backbone ---\n")

sched26 <- open_dataset(file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")) |>
  select(game_pk, game_date = official_date,
         teams_home_team_id, teams_away_team_id, venue_id) |>
  mutate(game_date = as.Date(game_date)) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect()

weather26 <- open_dataset(file.path(lake, "data/raw/mlbmeta/ballpark_weather-2026.parquet")) |>
  select(game_pk, air_density_kgm3, wind_out_mph, temp_f) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect()

sc26_files <- list.files(file.path(lake, "data/raw/statcast"),
                         pattern = "^statcast-2026-.*\\.parquet$", full.names = TRUE)
if (SMOKE) sc26_files <- tail(sc26_files, 2L)

sc26 <- open_dataset(sc26_files) |>
  select(game_pk, game_date, home_team, away_team, inning, inning_topbot, at_bat_number, pitch_number,
         pitcher, events, bat_score, post_bat_score) |>
  collect() |>
  mutate(game_date = as.Date(game_date))

team_abbr_map <- sc26 |>
  group_by(game_pk) |>
  summarise(home_team_abbr = first(home_team), away_team_abbr = first(away_team), .groups = "drop")
sched26 <- left_join(sched26, team_abbr_map, by = "game_pk")

ts_ds <- open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026"))
live_ts <- ts_ds |> collect()
live_ts$game_date <- as.Date(live_ts$game_date)
if (SMOKE) {
  live_ts <- live_ts |> filter(game_pk %in% unique(sc26$game_pk))
}
live_ts$inning_topbot <- ifelse(tolower(live_ts$half_inning) == "top", "Top", "Bot")
live_ts$ts_epoch <- if (inherits(live_ts$pitch_end_ts, "POSIXt")) {
  as.numeric(live_ts$pitch_end_ts)
} else {
  as.numeric(as.POSIXct(live_ts$pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))
}

half_end_ts <- live_ts |>
  filter(!is.na(ts_epoch)) |>
  group_by(game_pk, inning, inning_topbot) |>
  summarise(ts_chk = max(ts_epoch), .groups = "drop")

full_inn_end_ts <- live_ts |>
  filter(!is.na(ts_epoch)) |>
  group_by(game_pk, inning) |>
  summarise(ts_chk = max(ts_epoch), .groups = "drop")

# Strictly causal (d < t) bullpen workload and biomech fatigue checkpoints (I = 1:5)
bp_feat <- mlbr::bullpen_workload_features(live_ts, sched26)
chk_bio <- mlbr::pitch_biomech_fatigue_features(live_ts, innings = 1:5)

# Identify starters and starter-filtered PA outcomes (Audit #4 fix: strictly pitcher == sp_mlbam)
starters <- sc26 |>
  filter(inning == 1L) |>
  arrange(game_pk, inning_topbot, at_bat_number, pitch_number) |>
  group_by(game_pk, inning_topbot) |>
  summarise(sp_mlbam = first(pitcher), game_date = first(game_date), .groups = "drop")

hit_events <- c("single", "double", "triple", "home_run")
pa_all <- sc26 |>
  arrange(game_pk, at_bat_number, pitch_number) |>
  group_by(game_pk, at_bat_number) |>
  summarise(
    game_date = first(game_date),
    inning = first(inning),
    inning_topbot = first(inning_topbot),
    pitcher = first(pitcher),
    term_event = { ev <- events[!is.na(events) & events != ""]; if (length(ev) > 0L) ev[length(ev)] else NA_character_ },
    is_hit = as.integer(!is.na(term_event) & term_event %in% hit_events),
    runs_scored = pmax(max(post_bat_score, na.rm = TRUE) - min(bat_score, na.rm = TRUE), 0L),
    is_k = as.integer(!is.na(term_event) & term_event %in% c("strikeout", "strikeout_double_play")),
    .groups = "drop"
  ) |>
  filter(!is.na(term_event) | runs_scored > 0L)

sp_pa <- pa_all |>
  inner_join(starters, by = c("game_pk", "inning_topbot", "game_date")) |>
  filter(pitcher == sp_mlbam)

sp_daily <- sp_pa |>
  group_by(sp_mlbam, game_date) |>
  summarise(bf = n(), h = sum(is_hit), r = sum(runs_scored), k = sum(is_k), .groups = "drop") |>
  arrange(sp_mlbam, game_date) |>
  group_by(sp_mlbam) |>
  mutate(
    cum_bf = cumsum(bf) - bf,
    cum_h  = cumsum(h) - h,
    cum_r  = cumsum(r) - r,
    cum_k  = cumsum(k) - k,
    sp_h_rate_eb = (cum_h + 60 * 0.220) / (cum_bf + 60),
    sp_r_rate_eb = (cum_r + 80 * 0.115) / (cum_bf + 80),
    dyn_k        = (cum_k + 60 * 0.225) / (cum_bf + 60),
    dyn_csw      = 0.285,
    mu_so        = pmax(dyn_k * 22.0, 2.0)
  ) |>
  ungroup() |>
  select(sp_mlbam, game_date, sp_h_rate_eb, sp_r_rate_eb, dyn_k, dyn_csw, mu_so)

sp_final <- sp_pa |>
  group_by(game_pk, sp_mlbam, inning_topbot, game_date) |>
  summarise(final_h = sum(is_hit), final_r = sum(runs_scored), .groups = "drop")

sp_cum_list <- lapply(1:5, function(I) {
  sp_pa |>
    filter(inning <= I) |>
    group_by(game_pk, sp_mlbam, inning_topbot, game_date) |>
    summarise(h_cum = sum(is_hit), r_cum = sum(runs_scored), .groups = "drop") |>
    mutate(inning = as.integer(I))
})
sp_cum <- bind_rows(sp_cum_list)

chk_sp <- chk_bio |>
  mutate(
    game_date = as.Date(game_date),
    sp_mlbam = as.integer(sp_mlbam),
    inning_topbot = ifelse(tolower(half_inning) == "top", "Top", "Bot"),
    inning_chk = as.integer(inning)
  ) |>
  inner_join(sp_final, by = c("game_pk", "sp_mlbam", "inning_topbot", "game_date")) |>
  inner_join(sp_cum, by = c("game_pk", "sp_mlbam", "inning_topbot", "game_date", "inning")) |>
  left_join(sp_daily, by = c("sp_mlbam", "game_date")) |>
  left_join(
    bp_feat |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d),
    by = c("game_pk", "half_inning")
  ) |>
  select(-any_of("ts_chk")) |> left_join(half_end_ts, by = c("game_pk", "inning", "inning_topbot")) |>
  mutate(
    rem_h = pmax(final_h - h_cum, 0L),
    rem_r = pmax(final_r - r_cum, 0L),
    bp_pitches_3d = coalesce(bp_pitches_3d, 0.0),
    bp_pitches_7d = coalesce(bp_pitches_7d, 0.0),
    sp_h_rate_eb = coalesce(sp_h_rate_eb, 0.220),
    sp_r_rate_eb = coalesce(sp_r_rate_eb, 0.115),
    dyn_k   = coalesce(dyn_k, 0.225),
    dyn_csw = coalesce(dyn_csw, 0.285),
    mu_so   = coalesce(mu_so, 4.8)
  )

cat(sprintf("Starter checkpoints (I=1:5): %d rows across %d games\n",
            nrow(chk_sp), n_distinct(chk_sp$game_pk)))

ha_split_date <- as.Date("2026-08-17")
if (SMOKE && sum(chk_sp$game_date < ha_split_date) < 200L) {
  ha_split_date <- stats::median(chk_sp$game_date)
}

tr_ha <- chk_sp |> filter(game_date < ha_split_date)
te_ha <- chk_sp |> filter(game_date >= ha_split_date)

surv_ha_tr <- mlbr::fit_live_hook_survival(train_df = tr_ha, newdata = NULL,  cross_fit = TRUE, n_folds = 5L)
surv_ha_te <- mlbr::fit_live_hook_survival(train_df = tr_ha, newdata = te_ha, cross_fit = TRUE, n_folds = 5L)

tr_e_rem_bf <- pmax(surv_ha_tr$predictions$e_rem_bf, 0.05)
te_ha$hook_prob_hat <- surv_ha_te$predictions$p_hook_next
te_ha$rem_bf_hat    <- pmax(surv_ha_te$predictions$e_rem_bf, 0.05)

base_rem_bf <- tr_ha |>
  group_by(inning_chk) |>
  summarise(base_rem_bf = mean(rem_bf),
            base_h_per_bf = sum(rem_h) / pmax(sum(rem_bf), 1),
            base_r_per_bf = sum(rem_r) / pmax(sum(rem_bf), 1),
            .groups = "drop")

tr_mu_r <- pmax(tr_e_rem_bf * tr_ha$sp_r_rate_eb, 0.05)
tr_var_r <- mean((tr_ha$rem_r - tr_mu_r)^2)
er_alpha <- min(max((tr_var_r - mean(tr_mu_r)) / mean(tr_mu_r^2), 0.05), 2.0)

cal_h_ratio <- sum(tr_ha$rem_h) / pmax(sum(tr_e_rem_bf * tr_ha$sp_h_rate_eb), 1)
cal_r_ratio <- sum(tr_ha$rem_r) / pmax(sum(tr_e_rem_bf * tr_ha$sp_r_rate_eb), 1)
er_share_prior <- 0.92

te_ha <- te_ha |>
  left_join(base_rem_bf, by = "inning_chk") |>
  mutate(
    rem_h_surv  = pmax(rem_bf_hat * sp_h_rate_eb * cal_h_ratio, 0.01),
    rem_er_surv = pmax(rem_bf_hat * sp_r_rate_eb * cal_r_ratio * er_share_prior, 0.01),
    rem_h_base  = pmax(base_rem_bf * base_h_per_bf, 0.01),
    rem_er_base = pmax(base_rem_bf * base_r_per_bf * er_share_prior, 0.01)
  )

cat(sprintf("Pre-launch HA/ERA split=%s | tr=%d | te=%d | er_alpha=%.3f\n",
            as.character(ha_split_date), nrow(tr_ha), nrow(te_ha), er_alpha))

con <- dbConnect(duckdb())

sched_key <- sched26 |>
  mutate(
    dt_code = toupper(format(game_date, "%y%b%d")),
    away_u  = toupper(away_team_abbr),
    home_u  = toupper(home_team_abbr)
  )

run_pitcher_series_audit <- function(series_name, obs_col, rem_surv_col, rem_base_col, alpha_od) {
  mdir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market", paste0("series=", series_name))
  cdir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_candle", paste0("series=", series_name))

  mkts <- dbGetQuery(con, sprintf("
    SELECT ticker, event_ticker, yes_sub_title, floor_strike, result
    FROM read_parquet('%s/*.parquet', union_by_name=true)
    WHERE ticker LIKE '%%-26%%' AND result IN ('yes', 'no') AND floor_strike IS NOT NULL
  ", mdir)) |> as_tibble()

  ev_suffix <- sub(paste0("^", series_name, "-"), "", mkts$event_ticker)
  mkts <- mkts |>
    mutate(
      dt_code = substr(ev_suffix, 1, 7),
      p_name = trimws(sub(":.*$", "", yes_sub_title)),
      y_out = as.integer(result == "yes"),
      strike = as.numeric(floor_strike),
      game_date = as.Date(dt_code, format = "%y%b%d")
    ) |>
    filter(!is.na(game_date))

  norm_k <- function(x) gsub("[^a-z0-9]", "", tolower(iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")))
  cw <- live_ts |>
    filter(!is.na(pitcher_id), !is.na(pitcher_name)) |>
    distinct(sp_mlbam = as.integer(pitcher_id), pitcher_name) |>
    mutate(name_key = norm_k(pitcher_name)) |>
    distinct(name_key, .keep_all = TRUE)
  mkts <- mkts |>
    mutate(name_key = norm_k(p_name)) |>
    inner_join(cw |> select(name_key, sp_mlbam), by = "name_key") |>
    filter(!is.na(sp_mlbam))

  chk_join <- te_ha |>
    filter(!is.na(ts_chk)) |>
    select(game_pk, game_date, sp_mlbam, inning_chk, ts_chk,
           obs_val = all_of(obs_col),
           rem_surv = all_of(rem_surv_col),
           rem_base = all_of(rem_base_col)) |>
    inner_join(mkts |> select(ticker, sp_mlbam, game_date, strike, y_out),
               by = c("sp_mlbam", "game_date"), relationship = "many-to-many")

  if (nrow(chk_join) == 0L) return(list(skill = tibble(), exec = tibble()))

  duckdb::duckdb_register(con, "tmp_chk", chk_join |> select(ticker, game_pk, sp_mlbam, inning_chk, ts_chk) |> distinct())
  q_snap <- sprintf("
    WITH c AS (
      SELECT ticker, TRY_CAST(ts AS BIGINT) AS ts,
             CASE WHEN TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) > 1.0 THEN TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) / 100.0 ELSE TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) END AS yb,
             CASE WHEN TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) > 1.0 THEN TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) / 100.0 ELSE TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) END AS ya,
             COALESCE(TRY_CAST(volume AS DOUBLE), 0.0) AS vol
      FROM read_parquet('%s/*.parquet', union_by_name=true)
      WHERE ticker IN (SELECT DISTINCT ticker FROM tmp_chk)
    ),
    post AS (
      SELECT k.ticker, k.game_pk, k.sp_mlbam, k.inning_chk, c.yb, c.ya, c.ts,
             ROW_NUMBER() OVER (PARTITION BY k.ticker, k.game_pk, k.sp_mlbam, k.inning_chk ORDER BY c.ts ASC) AS rn
      FROM tmp_chk k
      INNER JOIN c ON k.ticker = c.ticker
      WHERE c.ts >= k.ts_chk + 60 AND c.ts <= k.ts_chk + 180
        AND c.yb IS NOT NULL AND c.ya IS NOT NULL
        AND c.yb > 0 AND c.ya < 1 AND c.ya >= c.yb
    ),
    pre_vol AS (
      SELECT k.ticker, k.game_pk, k.sp_mlbam, k.inning_chk, SUM(c.vol) AS vol_20m
      FROM tmp_chk k
      INNER JOIN c ON k.ticker = c.ticker
      WHERE c.ts >= k.ts_chk - 1200 AND c.ts <= k.ts_chk
      GROUP BY 1, 2, 3, 4
    )
    SELECT p.ticker, p.game_pk, p.sp_mlbam, p.inning_chk,
           p.yb AS yes_bid, p.ya AS yes_ask, COALESCE(v.vol_20m, 0.0) AS vol_20m
    FROM post p
    LEFT JOIN pre_vol v
      ON p.ticker = v.ticker AND p.game_pk = v.game_pk
     AND p.sp_mlbam = v.sp_mlbam AND p.inning_chk = v.inning_chk
    WHERE p.rn = 1
  ", cdir)
  snaps <- dbGetQuery(con, q_snap) |> as_tibble()
  duckdb::duckdb_unregister(con, "tmp_chk")

  df <- chk_join |>
    inner_join(snaps, by = c("ticker", "game_pk", "sp_mlbam", "inning_chk")) |>
    mutate(
      yes_bid = ifelse(yes_bid > 1.0, yes_bid / 100.0, yes_bid),
      yes_ask = ifelse(yes_ask > 1.0, yes_ask / 100.0, yes_ask),
      mid     = 0.5 * (yes_bid + yes_ask),
      spread  = yes_ask - yes_bid,
      p_surv  = mlbr::live_count_prop_prob(obs_val, rem_surv, strike, overdispersion = alpha_od),
      p_base  = mlbr::live_count_prop_prob(obs_val, rem_base, strike, overdispersion = alpha_od)
    ) |>
    filter(mid > 0.01, mid < 0.99, spread >= 0, spread <= 0.50)

  B_boot <- if (SMOKE) 200L else 1000L
  ci_base <- boot_ci_by_date(df, function(d) (logloss_vec(d$y_out, d$p_surv) - logloss_vec(d$y_out, d$p_base)) * 1e4, B = B_boot)
  ci_mkt  <- boot_ci_by_date(df, function(d) (logloss_vec(d$y_out, d$p_surv) - logloss_vec(d$y_out, d$mid)) * 1e4, B = B_boot)

  skill_tbl <- tibble(
    series = series_name, split = "PreLaunch_OOS",
    n_quotes = nrow(df), n_games = n_distinct(df$game_pk), n_dates = n_distinct(df$game_date),
    med_spread_c = stats::median(df$spread) * 100,
    ll_base = logloss_vec(df$y_out, df$p_base),
    ll_surv = logloss_vec(df$y_out, df$p_surv),
    ll_mkt  = logloss_vec(df$y_out, df$mid),
    delta_surv_vs_base_bps = ci_base["est"], delta_surv_vs_base_lo = ci_base["lo"], delta_surv_vs_base_hi = ci_base["hi"],
    delta_surv_vs_mkt_bps  = ci_mkt["est"],  delta_surv_vs_mkt_lo  = ci_mkt["lo"],  delta_surv_vs_mkt_hi  = ci_mkt["hi"]
  )

  eval_tier <- function(tier_name, max_spr, min_edge, slip_c, vol_min = 0) {
    slip <- slip_c / 100.0
    cand <- df |>
      filter(spread <= max_spr, vol_20m >= vol_min) |>
      mutate(
        p_yes_eff = pmin(yes_ask + slip, 0.99),
        p_no_eff  = pmin((1.0 - yes_bid) + slip, 0.99),
        fee_yes   = mlbr::kalshi_taker_fee(p_yes_eff, multiplier = 0.5, contracts = 1L, round_up = TRUE),
        fee_no    = mlbr::kalshi_taker_fee(p_no_eff,  multiplier = 0.5, contracts = 1L, round_up = TRUE),
        edge_yes  = p_surv - (p_yes_eff + fee_yes),
        edge_no   = (1.0 - p_surv) - (p_no_eff + fee_no),
        best_side = ifelse(edge_yes >= edge_no, "YES", "NO"),
        best_edge = pmax(edge_yes, edge_no),
        p_side    = ifelse(best_side == "YES", p_surv, 1.0 - p_surv),
        cost_per_contract = ifelse(best_side == "YES", p_yes_eff + fee_yes, p_no_eff + fee_no),
        side_won  = ifelse(best_side == "YES", y_out, 1L - y_out),
        pnl       = ifelse(side_won == 1L, 1.0 - cost_per_contract, -cost_per_contract)
      ) |>
      filter(best_edge >= min_edge, cost_per_contract < 0.99) |>
      group_by(game_pk, sp_mlbam, inning_chk) |>
      slice_max(best_edge, n = 1L, with_ties = FALSE) |>
      ungroup()

    if (nrow(cand) < 10L) {
      return(tibble(series = series_name, tier = tier_name, slippage_c = slip_c,
                    n_trades = nrow(cand), n_dates = n_distinct(cand$game_date),
                    win_rate = NA_real_, net_roi = NA_real_, roi_lo = NA_real_, roi_hi = NA_real_,
                    kelly02_ret = NA_real_, kelly02_maxdd = NA_real_))
    }
    ci_roi <- boot_ci_by_date(cand, function(d) sum(d$pnl) / sum(d$cost_per_contract), B = B_boot)
    k02 <- sim_daily_kelly(cand, kelly_mult = 0.02, cap_per_trade = 0.005)
    tibble(
      series = series_name, tier = tier_name, slippage_c = slip_c,
      n_trades = nrow(cand), n_dates = n_distinct(cand$game_date),
      win_rate = mean(cand$side_won),
      net_roi = ci_roi["est"], roi_lo = ci_roi["lo"], roi_hi = ci_roi["hi"],
      kelly02_ret = k02$total_ret, kelly02_maxdd = k02$max_dd
    )
  }

  tiers <- list(
    list("T5_TightSpread_6c", 0.06, 0.05, 0, 0),
    list("T5_TightSpread_6c", 0.06, 0.05, 1, 0),
    list("T5_TightSpread_6c", 0.06, 0.05, 2, 0),
    list("T5_CausalVol20m",   0.06, 0.05, 0, 1),
    list("T5_CausalVol20m",   0.06, 0.05, 1, 1),
    list("T6_Tight4c_Edge8c", 0.04, 0.08, 0, 0),
    list("T6_Tight4c_Edge8c", 0.04, 0.08, 1, 0)
  )
  exec_tbl <- bind_rows(lapply(tiers, function(x) eval_tier(x[[1]], x[[2]], x[[3]], x[[4]], x[[5]])))
  list(skill = skill_tbl, exec = exec_tbl)
}

cat("\n--- Auditing KXMLBHA (Pitcher Hits Allowed, Pre-Launch OOS) ---\n")
res_ha <- run_pitcher_series_audit("KXMLBHA", "h_cum", "rem_h_surv", "rem_h_base", alpha_od = 0.0)
print(res_ha$skill)
print(res_ha$exec)

cat("\n--- Auditing KXMLBERA (Pitcher Earned Runs Allowed, Pre-Launch OOS) ---\n")
res_era <- run_pitcher_series_audit("KXMLBERA", "r_cum", "rem_er_surv", "rem_er_base", alpha_od = er_alpha)
print(res_era$skill)
print(res_era$exec)

# ==============================================================================
# PART C: KXMLBF5TOTAL (Full 2026 Season, Live End-of-Inning I = 1:4)
# ==============================================================================
cat("\n--- PART C: Auditing KXMLBF5TOTAL (Live End-of-Inning I = 1:4) ---\n")

f5_pa <- pa_all |> filter(inning <= 5L)
f5_final <- f5_pa |>
  group_by(game_pk, game_date) |>
  summarise(f5_runs_final = sum(runs_scored), .groups = "drop")

f5_chk_list <- lapply(1:4, function(I) {
  obs_I <- f5_pa |>
    filter(inning <= I) |>
    group_by(game_pk, game_date) |>
    summarise(f5_runs_cum = sum(runs_scored), .groups = "drop")
  sp_I <- chk_sp |>
    filter(inning_chk == I) |>
    mutate(side = ifelse(inning_topbot == "Top", "home_sp", "away_sp")) |>
    select(game_pk, side, pitches_so_far, sp_r_rate_eb, bp_pitches_3d, dv_ff) |>
    pivot_wider(names_from = side, values_from = c(pitches_so_far, sp_r_rate_eb, bp_pitches_3d, dv_ff))
  obs_I |> left_join(sp_I, by = "game_pk") |> mutate(inning_chk = as.integer(I))
})

f5_chk <- bind_rows(f5_chk_list) |>
  inner_join(f5_final, by = c("game_pk", "game_date")) |>
  left_join(full_inn_end_ts, by = c("game_pk", "inning_chk" = "inning")) |>
  left_join(weather26, by = "game_pk") |>
  left_join(ump26_csoe, by = c("game_pk", "game_date")) |>
  mutate(
    rem_f5_runs = pmax(f5_runs_final - f5_runs_cum, 0L),
    rem_inn = 5L - inning_chk,
    pitches_home_sp = coalesce(pitches_so_far_home_sp, 90),
    pitches_away_sp = coalesce(pitches_so_far_away_sp, 90),
    sp_r_rate_sum   = coalesce(sp_r_rate_eb_home_sp, 0.115) + coalesce(sp_r_rate_eb_away_sp, 0.115),
    bp_3d_sum       = coalesce(bp_pitches_3d_home_sp, 0) + coalesce(bp_pitches_3d_away_sp, 0),
    velo_drop_sum   = coalesce(dv_ff_home_sp, 0) + coalesce(dv_ff_away_sp, 0),
    air_density_kgm3 = coalesce(air_density_kgm3, 1.18),
    wind_out_mph     = coalesce(wind_out_mph, 0.0),
    ump_csoe_eb      = coalesce(ump_csoe_eb, 0.0)
  ) |>
  filter(!is.na(ts_chk))

f5_split_date <- as.Date("2026-07-01")
if (SMOKE && sum(f5_chk$game_date < f5_split_date) < 100L) {
  f5_split_date <- stats::median(f5_chk$game_date)
}

f5_dev  <- f5_chk |> filter(game_date < f5_split_date)
f5_test <- f5_chk |> filter(game_date >= f5_split_date)

f5_formula <- rem_f5_runs ~ factor(inning_chk) + sp_r_rate_sum + pitches_home_sp + pitches_away_sp +
  bp_3d_sum + velo_drop_sum + air_density_kgm3 + wind_out_mph + ump_csoe_eb + offset(log(rem_inn))

dev_dates <- sort(unique(f5_dev$game_date))
fold_map <- tibble(game_date = dev_dates, fold = as.integer(cut(seq_along(dev_dates), breaks = 5L, labels = FALSE)))
f5_dev <- left_join(f5_dev, fold_map, by = "game_date")
f5_dev$rem_f5_surv <- NA_real_
f5_dev$rem_f5_base <- NA_real_
for (fk in 1:5) {
  tr_f <- f5_dev |> filter(fold != fk)
  va_f <- f5_dev |> filter(fold == fk)
  m_f  <- stats::glm(f5_formula, data = tr_f, family = stats::poisson())
  b_f  <- stats::glm(rem_f5_runs ~ factor(inning_chk) + offset(log(rem_inn)), data = tr_f, family = stats::poisson())
  idx  <- which(f5_dev$fold == fk)
  f5_dev$rem_f5_surv[idx] <- pmax(stats::predict(m_f, newdata = va_f, type = "response"), 0.05)
  f5_dev$rem_f5_base[idx] <- pmax(stats::predict(b_f, newdata = va_f, type = "response"), 0.05)
}

m_f5_full <- stats::glm(f5_formula, data = f5_dev, family = stats::poisson())
b_f5_full <- stats::glm(rem_f5_runs ~ factor(inning_chk) + offset(log(rem_inn)), data = f5_dev, family = stats::poisson())
f5_test$rem_f5_surv <- pmax(stats::predict(m_f5_full, newdata = f5_test, type = "response"), 0.05)
f5_test$rem_f5_base <- pmax(stats::predict(b_f5_full, newdata = f5_test, type = "response"), 0.05)

f5_alpha <- min(max((mean((f5_dev$rem_f5_runs - f5_dev$rem_f5_surv)^2) - mean(f5_dev$rem_f5_surv)) /
                    mean(f5_dev$rem_f5_surv^2), 0.05), 2.0)
cat(sprintf("KXMLBF5TOTAL Dev=%d | Test=%d | f5_alpha=%.3f\n", nrow(f5_dev), nrow(f5_test), f5_alpha))
cm <- summary(m_f5_full)$coefficients; print(round(cm[intersect(c("sp_r_rate_sum", "bp_3d_sum", "air_density_kgm3", "wind_out_mph", "ump_csoe_eb"), rownames(cm)), , drop = FALSE], 4))

mdir_f5 <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market/series=KXMLBF5TOTAL")
cdir_f5 <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBF5TOTAL")

mkts_f5 <- dbGetQuery(con, sprintf("
  SELECT ticker, event_ticker, floor_strike, result
  FROM read_parquet('%s/*.parquet', union_by_name=true)
  WHERE ticker LIKE '%%-26%%' AND result IN ('yes', 'no') AND floor_strike IS NOT NULL
", mdir_f5)) |> as_tibble()

ev_suf_f5 <- sub("^KXMLBF5TOTAL-", "", mkts_f5$event_ticker)
mkts_f5 <- mkts_f5 |>
  mutate(
    dt_code = substr(ev_suf_f5, 1, 7),
    teams_str = substr(ev_suf_f5, 12, nchar(ev_suf_f5)),
    game_date = as.Date(dt_code, format = "%y%b%d"),
    y_out = as.integer(result == "yes"),
    strike = as.numeric(floor_strike)
  ) |>
  filter(!is.na(game_date))

sched_f5_map <- sched_key |>
  mutate(
    teams_str = paste0(away_u, home_u),
    teams_alt = paste0(
      dplyr::case_when(away_u == "ARI" ~ "AZ", away_u == "ATH" ~ "OAK", away_u == "CHW" ~ "CWS", away_u == "WSN" ~ "WSH", TRUE ~ away_u),
      dplyr::case_when(home_u == "ARI" ~ "AZ", home_u == "ATH" ~ "OAK", home_u == "CHW" ~ "CWS", home_u == "WSN" ~ "WSH", TRUE ~ home_u)
    )
  )

sched_lookup <- bind_rows(
  sched_f5_map |> select(game_pk, game_date, teams_str),
  sched_f5_map |> select(game_pk, game_date, teams_str = teams_alt)
) |>
  distinct(game_date, teams_str, game_pk) |>
  group_by(game_date, teams_str) |>
  filter(n() == 1L) |>
  ungroup()

mkts_f5 <- inner_join(mkts_f5, sched_lookup, by = c("game_date", "teams_str"))

eval_f5_split <- function(chk_df, split_name) {
  joined <- chk_df |>
    select(game_pk, game_date, inning_chk, ts_chk, f5_runs_cum, rem_f5_surv, rem_f5_base) |>
    inner_join(mkts_f5 |> select(ticker, game_pk, strike, y_out), by = "game_pk", relationship = "many-to-many")

  duckdb::duckdb_register(con, "tmp_f5", joined |> select(ticker, game_pk, inning_chk, ts_chk) |> distinct())
  q_f5 <- sprintf("
    WITH c AS (
      SELECT ticker, TRY_CAST(ts AS BIGINT) AS ts,
             CASE WHEN TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) > 1.0 THEN TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) / 100.0 ELSE TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) END AS yb,
             CASE WHEN TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) > 1.0 THEN TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) / 100.0 ELSE TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) END AS ya,
             COALESCE(TRY_CAST(volume AS DOUBLE), 0.0) AS vol
      FROM read_parquet('%s/*.parquet', union_by_name=true)
      WHERE ticker IN (SELECT DISTINCT ticker FROM tmp_f5)
    ),
    post AS (
      SELECT k.ticker, k.game_pk, k.inning_chk, c.yb, c.ya, c.ts,
             ROW_NUMBER() OVER (PARTITION BY k.ticker, k.game_pk, k.inning_chk ORDER BY c.ts ASC) AS rn
      FROM tmp_f5 k
      INNER JOIN c ON k.ticker = c.ticker
      WHERE c.ts >= k.ts_chk + 60 AND c.ts <= k.ts_chk + 180
        AND c.yb IS NOT NULL AND c.ya IS NOT NULL
        AND c.yb > 0 AND c.ya < 1 AND c.ya >= c.yb
    ),
    pre_vol AS (
      SELECT k.ticker, k.game_pk, k.inning_chk, SUM(c.vol) AS vol_20m
      FROM tmp_f5 k
      INNER JOIN c ON k.ticker = c.ticker
      WHERE c.ts >= k.ts_chk - 1200 AND c.ts <= k.ts_chk
      GROUP BY 1, 2, 3
    )
    SELECT p.ticker, p.game_pk, p.inning_chk,
           p.yb AS yes_bid, p.ya AS yes_ask, COALESCE(v.vol_20m, 0.0) AS vol_20m
    FROM post p
    LEFT JOIN pre_vol v
      ON p.ticker = v.ticker AND p.game_pk = v.game_pk AND p.inning_chk = v.inning_chk
    WHERE p.rn = 1
  ", cdir_f5)
  snaps <- dbGetQuery(con, q_f5) |> as_tibble()
  duckdb::duckdb_unregister(con, "tmp_f5")

  df <- joined |>
    inner_join(snaps, by = c("ticker", "game_pk", "inning_chk")) |>
    mutate(
      yes_bid = ifelse(yes_bid > 1.0, yes_bid / 100.0, yes_bid),
      yes_ask = ifelse(yes_ask > 1.0, yes_ask / 100.0, yes_ask),
      mid     = 0.5 * (yes_bid + yes_ask),
      spread  = yes_ask - yes_bid,
      p_surv  = mlbr::live_count_prop_prob(f5_runs_cum, rem_f5_surv, strike, overdispersion = f5_alpha),
      p_base  = mlbr::live_count_prop_prob(f5_runs_cum, rem_f5_base, strike, overdispersion = f5_alpha)
    ) |>
    filter(mid > 0.01, mid < 0.99, spread >= 0, spread <= 0.50)

  B_boot <- if (SMOKE) 200L else 1000L
  ci_base <- boot_ci_by_date(df, function(d) (logloss_vec(d$y_out, d$p_surv) - logloss_vec(d$y_out, d$p_base)) * 1e4, B = B_boot)
  ci_mkt  <- boot_ci_by_date(df, function(d) (logloss_vec(d$y_out, d$p_surv) - logloss_vec(d$y_out, d$mid)) * 1e4, B = B_boot)

  skill <- tibble(
    series = "KXMLBF5TOTAL", split = split_name,
    n_quotes = nrow(df), n_games = n_distinct(df$game_pk), n_dates = n_distinct(df$game_date),
    med_spread_c = stats::median(df$spread) * 100,
    ll_base = logloss_vec(df$y_out, df$p_base),
    ll_surv = logloss_vec(df$y_out, df$p_surv),
    ll_mkt  = logloss_vec(df$y_out, df$mid),
    delta_surv_vs_base_bps = ci_base["est"], delta_surv_vs_base_lo = ci_base["lo"], delta_surv_vs_base_hi = ci_base["hi"],
    delta_surv_vs_mkt_bps  = ci_mkt["est"],  delta_surv_vs_mkt_lo  = ci_mkt["lo"],  delta_surv_vs_mkt_hi  = ci_mkt["hi"]
  )

  eval_f5_tier <- function(tier_name, max_spr, min_edge, slip_c, vol_min = 0) {
    slip <- slip_c / 100.0
    cand <- df |>
      filter(spread <= max_spr, vol_20m >= vol_min) |>
      mutate(
        p_yes_eff = pmin(yes_ask + slip, 0.99),
        p_no_eff  = pmin((1.0 - yes_bid) + slip, 0.99),
        fee_yes   = mlbr::kalshi_taker_fee(p_yes_eff, multiplier = 0.5, contracts = 1L, round_up = TRUE),
        fee_no    = mlbr::kalshi_taker_fee(p_no_eff,  multiplier = 0.5, contracts = 1L, round_up = TRUE),
        edge_yes  = p_surv - (p_yes_eff + fee_yes),
        edge_no   = (1.0 - p_surv) - (p_no_eff + fee_no),
        best_side = ifelse(edge_yes >= edge_no, "YES", "NO"),
        best_edge = pmax(edge_yes, edge_no),
        p_side    = ifelse(best_side == "YES", p_surv, 1.0 - p_surv),
        cost_per_contract = ifelse(best_side == "YES", p_yes_eff + fee_yes, p_no_eff + fee_no),
        side_won  = ifelse(best_side == "YES", y_out, 1L - y_out),
        pnl       = ifelse(side_won == 1L, 1.0 - cost_per_contract, -cost_per_contract)
      ) |>
      filter(best_edge >= min_edge, cost_per_contract < 0.99) |>
      group_by(game_pk, inning_chk) |>
      slice_max(best_edge, n = 1L, with_ties = FALSE) |>
      ungroup()

    if (nrow(cand) < 10L) {
      return(tibble(series = paste0("KXMLBF5TOTAL_", split_name), tier = tier_name, slippage_c = slip_c,
                    n_trades = nrow(cand), n_dates = n_distinct(cand$game_date),
                    win_rate = NA_real_, net_roi = NA_real_, roi_lo = NA_real_, roi_hi = NA_real_,
                    kelly02_ret = NA_real_, kelly02_maxdd = NA_real_))
    }
    ci_roi <- boot_ci_by_date(cand, function(d) sum(d$pnl) / sum(d$cost_per_contract), B = B_boot)
    k02 <- sim_daily_kelly(cand, kelly_mult = 0.02, cap_per_trade = 0.005)
    tibble(
      series = paste0("KXMLBF5TOTAL_", split_name), tier = tier_name, slippage_c = slip_c,
      n_trades = nrow(cand), n_dates = n_distinct(cand$game_date),
      win_rate = mean(cand$side_won),
      net_roi = ci_roi["est"], roi_lo = ci_roi["lo"], roi_hi = ci_roi["hi"],
      kelly02_ret = k02$total_ret, kelly02_maxdd = k02$max_dd
    )
  }

  tiers <- list(
    list("T5_TightSpread_6c", 0.06, 0.05, 0, 0),
    list("T5_TightSpread_6c", 0.06, 0.05, 1, 0),
    list("T5_TightSpread_6c", 0.06, 0.05, 2, 0),
    list("T5_CausalVol20m",   0.06, 0.05, 0, 1),
    list("T5_CausalVol20m",   0.06, 0.05, 1, 1),
    list("T6_Tight4c_Edge8c", 0.04, 0.08, 0, 0),
    list("T6_Tight4c_Edge8c", 0.04, 0.08, 1, 0)
  )
  exec <- bind_rows(lapply(tiers, function(x) eval_f5_tier(x[[1]], x[[2]], x[[3]], x[[4]], x[[5]])))
  list(skill = skill, exec = exec)
}

res_f5_dev  <- eval_f5_split(f5_dev,  "Dev_OOF")
res_f5_test <- eval_f5_split(f5_test, "Locked_Test")
print(bind_rows(res_f5_dev$skill, res_f5_test$skill))
print(res_f5_test$exec)

dbDisconnect(con, shutdown = TRUE)

skill_all <- bind_rows(res_ha$skill, res_era$skill, res_f5_dev$skill, res_f5_test$skill)
exec_all  <- bind_rows(res_ha$exec,  res_era$exec,  res_f5_dev$exec,  res_f5_test$exec)

oos_skill <- skill_all |> filter(split %in% c("PreLaunch_OOS", "Locked_Test"))
ac2_n <- sum(oos_skill$delta_surv_vs_base_bps <= -10 & oos_skill$delta_surv_vs_base_hi < 0, na.rm = TRUE)
ac2_pass <- ac2_n >= 2L

oos_exec <- exec_all |>
  filter(series %in% c("KXMLBHA", "KXMLBERA", "KXMLBF5TOTAL_Locked_Test"),
         tier %in% c("T5_TightSpread_6c", "T6_Tight4c_Edge8c"),
         slippage_c == 1)
ac3_pass <- any(oos_exec$roi_lo > 0 & oos_exec$kelly02_ret > 0 & oos_exec$kelly02_maxdd > -0.25, na.rm = TRUE)

verdict <- if (ac1_pass && ac2_pass && ac3_pass) "ACCEPTED" else "REJECTED"
cat(sprintf("\n=== EXP-049 VERDICT: %s (AC1=%s, AC2=%s [%d/3], AC3=%s) ===\n",
            verdict, ac1_pass, ac2_pass, ac2_n, ac3_pass))

if (FULL) {
  write_parquet(abs_compare, file.path(lake, "data/gold/mlb_2025_2026_abs_regime_audit.parquet"))
  write_parquet(skill_all,   file.path(lake, "data/gold/kalshi_2026_live_ha_era_f5_model_skill.parquet"))
  write_parquet(exec_all,    file.path(lake, "data/gold/kalshi_2026_live_ha_era_f5_execution_audit.parquet"))

  fig_dir <- file.path(lake, "site/figures")
  dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

  dark_cyber_theme <- function() {
    theme_minimal(base_size = 11) +
      theme(
        plot.background  = element_rect(fill = "#0D1117", color = NA),
        panel.background = element_rect(fill = "#0D1117", color = NA),
        panel.grid.major = element_line(color = "#21262D", linewidth = 0.35),
        panel.grid.minor = element_blank(),
        text             = element_text(color = "#E6EDF3"),
        axis.text        = element_text(color = "#C9D1D9"),
        plot.title       = element_text(color = "#58A6FF", face = "bold", size = 13),
        plot.subtitle    = element_text(color = "#8B949E", size = 10),
        legend.background = element_rect(fill = "#0D1117", color = NA),
        legend.key        = element_rect(fill = "#0D1117", color = NA)
      )
  }

  save_4asset <- function(plot_obj, data_df, stem) {
    ggsave(file.path(fig_dir, paste0(stem, ".png")), plot_obj, width = 10, height = 5.5, dpi = 300, bg = "#0D1117")
    saveRDS(plot_obj, file.path(fig_dir, paste0(stem, ".rds")))
    write_parquet(data_df, file.path(fig_dir, paste0(stem, ".parquet")))
    w <- tryCatch(plotly::ggplotly(plot_obj), error = function(e) plotly::plot_ly(data = data_df, x = ~seq_len(nrow(data_df)), y = ~as.numeric(data_df[[ncol(data_df)]]), type = "scatter", mode = "markers"))
    htmlwidgets::saveWidget(w, file.path(fig_dir, paste0(stem, ".html")), selfcontained = TRUE)
  }

  fig1_df <- abs_compare |>
    filter(grepl("^count_", metric)) |>
    mutate(label = gsub("count_|_vs_00", "", metric)) |>
    pivot_longer(cols = c(est_2025, est_2026), names_to = "era", values_to = "bias_pp") |>
    mutate(era = ifelse(era == "est_2025", "2025 Pre-ABS", "2026 ABS Challenge"),
           bias_pp = bias_pp * 100)

  p1 <- ggplot(fig1_df, aes(x = label, y = bias_pp, fill = era)) +
    geom_col(position = position_dodge(width = 0.7), width = 0.62) +
    geom_hline(yintercept = 0, color = "#8B949E", linetype = "dashed") +
    scale_fill_manual(values = c("2025 Pre-ABS" = "#FF7B72", "2026 ABS Challenge" = "#3FB950")) +
    labs(
      title = "EXP-049: 2026 MLB ABS Challenge Regime Compression (0.25-ft Boundary Band)",
      subtitle = "Boundary-band called-strike bias vs. 0-0 count (percentage points, KB arxiv_2609_03786)",
      x = "Count (Balls-Strikes)", y = "Called-Strike Bias vs 0-0 (pp)", fill = NULL
    ) +
    dark_cyber_theme()
  save_4asset(p1, fig1_df, "fig49_abs_regime_compression")

  fig2_df <- exec_all |>
    filter(series == "KXMLBF5TOTAL_Locked_Test", !is.na(net_roi),
           tier %in% c("T5_TightSpread_6c", "T5_CausalVol20m", "T6_Tight4c_Edge8c")) |>
    mutate(
      slip_lbl = paste0("+", slippage_c, "c Slippage"),
      roi_pct = net_roi * 100, lo_pct = roi_lo * 100, hi_pct = roi_hi * 100
    )

  p2 <- ggplot(fig2_df, aes(x = slip_lbl, y = roi_pct, color = slip_lbl)) +
    geom_hline(yintercept = 0, color = "#8B949E", linetype = "dashed") +
    geom_linerange(aes(ymin = lo_pct, ymax = hi_pct), linewidth = 0.9) +
    geom_point(size = 3.2) +
    facet_wrap(~tier) +
    scale_color_manual(values = c("+0c Slippage" = "#58A6FF", "+1c Slippage" = "#D29922", "+2c Slippage" = "#FF7B72")) +
    labs(
      title = "EXP-049: KXMLBF5TOTAL Locked Test Net Taker ROI (KXMLBHA/ERA Uncrossable at 32c-33c Spreads)",
      subtitle = "Deduplicated 1-strike/checkpoint Net ROI after exact Kalshi taker fees (95% date-clustered bootstrap CI)",
      x = "Execution Tier", y = "Net Taker ROI (%)", color = NULL
    ) +
    dark_cyber_theme()
  save_4asset(p2, fig2_df, "fig49_live_ha_era_f5_audit")

  mlbr::lake_log_experiment(
    id = "EXP-049",
    title = "2026 ABS Challenge Regime & Live Hook-Survival Transfer (KXMLBHA, KXMLBERA, KXMLBF5TOTAL)",
    tier = 5L,
    status = verdict,
    summary = sprintf("ABS 0.25-ft boundary audit (AC1=%s) + live hook-survival transfer to KXMLBHA, KXMLBERA, KXMLBF5TOTAL (AC2=%s, AC3=%s).",
                      ac1_pass, ac2_pass, ac3_pass),
    metrics = list(ac1_pass = ac1_pass, ac2_pass = ac2_pass, ac3_pass = ac3_pass, er_alpha = er_alpha, f5_alpha = f5_alpha),
    features = c("abs_zone_boundary_features", "ump_csoe_eb", "fit_live_hook_survival", "bullpen_workload_features", "air_density_kgm3", "wind_out_mph"),
    artifacts = c(
      "data/gold/mlb_2025_2026_abs_regime_audit.parquet",
      "data/gold/kalshi_2026_live_ha_era_f5_model_skill.parquet",
      "data/gold/kalshi_2026_live_ha_era_f5_execution_audit.parquet"
    ),
    sync_manifest = FALSE,
    lake = lake
  )
  cat("Saved Gold Parquets, 4-asset figures, and logged EXP-049!\n")
}
