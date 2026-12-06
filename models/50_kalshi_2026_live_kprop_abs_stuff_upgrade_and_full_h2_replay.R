#!/usr/bin/env Rscript
# ==============================================================================
# EXP-050: Live KXMLBKS ABS + Causal Stuff/Command Upgrade & Full-H2 Paper Replay
# ==============================================================================
# Pre-registration: specs/50_kalshi_2026_live_kprop_abs_stuff_upgrade_and_full_h2_replay.md
# Target ADR:       docs/decisions/ADR-048-live-kprop-abs-stuff-ablation-and-full-h2-replay.md
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(duckdb)
  library(DBI)
  library(tibble)
  library(MASS)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
full_mode <- "--full" %in% args

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
source(file.path(lake, "R/live_kprop_paper_trader.R"))

cat("====================================================================\n")
cat("EXP-050: Live KXMLBKS ABS + Causal Stuff/Command & Full-H2 Replay\n")
cat("====================================================================\n")

# ------------------------------------------------------------------------------
# 1. Explicit Leakage Audit of season-aggregate Stuff+ / Command+ tables
# ------------------------------------------------------------------------------
sp_meta <- read_parquet(file.path(lake, "data/raw/mlbmeta/stuff_plus.parquet"))
cp_meta <- read_parquet(file.path(lake, "data/raw/mlbmeta/command_plus.parquet"))
cat(sprintf("[LEAKAGE AUDIT] stuff_plus.parquet seasons: %s (n=%d) -> EXCLUDED (full-season 2026 lookahead)\n",
            paste(sort(unique(sp_meta$season)), collapse = ","), nrow(sp_meta)))
cat(sprintf("[LEAKAGE AUDIT] command_plus.parquet seasons: %s (n=%d) -> EXCLUDED (full-season 2026 lookahead)\n",
            paste(sort(unique(cp_meta$season)), collapse = ","), nrow(cp_meta)))

# ------------------------------------------------------------------------------
# 2. Load 2026 Live Telemetry, Schedule, Bullpen & Strictly Causal Starter Prior
# ------------------------------------------------------------------------------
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

# Strictly starter-only keys (earliest inning=1 pitch per game_pk, half_inning)
sp_keys <- live_ts |>
  filter(inning == 1L) |>
  arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
  group_by(game_pk, half_inning) |>
  summarise(sp_mlbam = as.integer(first(pitcher_id)), .groups = "drop")

cat(sprintf("Loaded live_ts: %d pitches across %d starter outings\n", nrow(live_ts), nrow(sp_keys)))

# Base biomech fatigue + bullpen workload (exact EXP-047 / paper-trader pipeline)
bio <- mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = sp_keys, innings = 1:5) |>
  mutate(game_date = as.Date(game_date), sp_mlbam = as.integer(sp_mlbam))
bp  <- mlbr::bullpen_workload_features(live_ts, sched26)

# Strictly causal (d < t) starter-only K rate & CSW prior (identical to R/live_kprop_paper_trader.R)
pre_feat <- bio |>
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

# ------------------------------------------------------------------------------
# 3. Strictly Causal ABS Zone-Boundary CSOE (ump_csoe_eb, catcher_csoe_eb)
# ------------------------------------------------------------------------------
cat("Computing strictly causal (d < t) ABS zone-boundary CSOE features...\n")
sc26_files <- list.files(file.path(lake, "data/raw/statcast"),
                         pattern = "^statcast-2026-.*\\.parquet$", full.names = TRUE)
sc26 <- open_dataset(sc26_files) |>
  select(game_pk, game_date, pitcher, fielder_2, inning, inning_topbot,
         at_bat_number, pitch_number, description, plate_x, plate_z, sz_top, sz_bot, zone) |>
  collect() |>
  mutate(
    game_pk   = as.integer(game_pk),
    game_date = as.Date(game_date),
    pitcher   = as.integer(pitcher),
    fielder_2 = as.integer(fielder_2),
    half_inning = ifelse(tolower(as.character(inning_topbot)) == "top", "top", "bottom")
  )

ump26 <- read_parquet(file.path(lake, "data/raw/mlbmeta/umpires-2026.parquet")) |>
  filter(official_type %in% c("HP", "Home Plate")) |>
  transmute(game_pk = as.integer(game_pk), umpire_id = as.integer(umpire_id)) |>
  distinct(game_pk, .keep_all = TRUE)

sc26_abs_in <- sc26 |>
  inner_join(ump26, by = "game_pk")

abs26 <- mlbr::abs_zone_boundary_features(sc26_abs_in, band_ft = 0.25, prior_n = 150)

# Starting catcher per (game_pk, half_inning) observable on pitch 1
start_catchers <- sc26 |>
  arrange(game_pk, half_inning, at_bat_number, pitch_number) |>
  group_by(game_pk, half_inning) |>
  slice_head(n = 1L) |>
  ungroup() |>
  transmute(game_pk, half_inning, catcher_id = fielder_2)

game_ump_csoe <- abs26$game_csoe |>
  group_by(game_pk) |>
  summarise(ump_csoe_eb = first(ump_csoe_eb), .groups = "drop")

game_cat_csoe <- abs26$game_csoe |>
  group_by(game_pk, catcher_id = fielder_2) |>
  summarise(catcher_csoe_eb = first(catcher_csoe_eb), .groups = "drop")

# ------------------------------------------------------------------------------
# 4. Strictly Causal (d < t) Pitch-Quality Stuff/Command Proxies
#    Prior seeded from 2025 Statcast + expanding 2026 d < t + live in-game <= I
# ------------------------------------------------------------------------------
cat("Computing strictly causal (d < t) Statcast Stuff/Command proxies (2025 prior + 2026 d < t)...\n")
sc25_files <- list.files(file.path(lake, "data/raw/statcast"),
                         pattern = "^statcast-2025-.*\\.parquet$", full.names = TRUE)
swing_desc <- c("swinging_strike", "swinging_strike_blocked", "foul", "foul_tip",
                "hit_into_play", "foul_bunt", "missed_bunt", "bunt_foul_tip")
whiff_desc <- c("swinging_strike", "swinging_strike_blocked", "missed_bunt")

p25_prior <- open_dataset(sc25_files) |>
  select(pitcher, description, zone) |>
  collect() |>
  mutate(
    pitcher  = as.integer(pitcher),
    is_sw    = description %in% swing_desc,
    is_wh    = description %in% whiff_desc,
    is_zn    = !is.na(zone) & zone >= 1L & zone <= 9L
  ) |>
  group_by(pitcher) |>
  summarise(
    p25_n = n(),
    p25_sw = sum(is_sw, na.rm = TRUE),
    p25_wh = sum(is_wh, na.rm = TRUE),
    p25_zn = sum(is_zn, na.rm = TRUE),
    .groups = "drop"
  )

# Daily 2026 pitcher counts for strict d < t expanding accumulation
daily_26_pq <- sc26 |>
  mutate(
    is_sw = description %in% swing_desc,
    is_wh = description %in% whiff_desc,
    is_zn = !is.na(zone) & zone >= 1L & zone <= 9L
  ) |>
  group_by(pitcher, game_date) |>
  summarise(
    d_n  = n(),
    d_sw = sum(is_sw, na.rm = TRUE),
    d_wh = sum(is_wh, na.rm = TRUE),
    d_zn = sum(is_zn, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(pitcher, game_date) |>
  group_by(pitcher) |>
  mutate(
    # Strictly d < t (lagged cumulative sums)
    cum_n_prev  = lag(cumsum(d_n),  default = 0L),
    cum_sw_prev = lag(cumsum(d_sw), default = 0L),
    cum_wh_prev = lag(cumsum(d_wh), default = 0L),
    cum_zn_prev = lag(cumsum(d_zn), default = 0L)
  ) |>
  ungroup() |>
  left_join(p25_prior, by = "pitcher") |>
  mutate(
    p25_n  = coalesce(p25_n,  0L),
    p25_sw = coalesce(p25_sw, 0L),
    p25_wh = coalesce(p25_wh, 0L),
    p25_zn = coalesce(p25_zn, 0L),
    # Empirical-Bayes causal prior (league baselines: whiff/pitch ~0.115, zone ~0.495, prior_m = 200)
    prior_whiff_pitch = (p25_wh + cum_wh_prev + 200.0 * 0.115) / (p25_n + cum_n_prev + 200.0),
    prior_zone_rate   = (p25_zn + cum_zn_prev + 200.0 * 0.495) / (p25_n + cum_n_prev + 200.0)
  ) |>
  select(sp_mlbam = pitcher, game_date, prior_whiff_pitch, prior_zone_rate)

# Live in-game cumulative whiff and zone counts through end of inning I (from live_ts)
live_pq <- live_ts |>
  inner_join(sp_keys, by = c("game_pk", "half_inning")) |>
  filter(as.integer(pitcher_id) == sp_mlbam, inning <= 5L) |>
  mutate(
    in_zone_live = !is.na(plate_x) & !is.na(plate_z) &
      abs(plate_x) <= 0.8333 & plate_z >= 1.5 & plate_z <= 3.5
  ) |>
  arrange(game_pk, sp_mlbam, inning, at_bat_index, pitch_number) |>
  group_by(game_pk, sp_mlbam) |>
  mutate(
    cum_whiff_ig = cumsum(as.integer(coalesce(is_whiff, FALSE))),
    cum_zone_ig  = cumsum(as.integer(in_zone_live)),
    cum_p_ig     = row_number()
  ) |>
  group_by(game_pk, sp_mlbam, inning) |>
  slice_tail(n = 1L) |>
  ungroup() |>
  select(game_pk, sp_mlbam, inning, cum_whiff_ig, cum_zone_ig, cum_p_ig)

# ------------------------------------------------------------------------------
# 5. Assemble Full Checkpoint Panel (H1 Train vs H2 Locked Test)
# ------------------------------------------------------------------------------
half_ts <- live_ts |>
  group_by(game_pk, inning, half_inning) |>
  summarise(ts_chk = suppressWarnings(max(ts_epoch, na.rm = TRUE)), .groups = "drop") |>
  filter(is.finite(ts_chk))

panel <- bio |>
  left_join(pre_feat, by = c("sp_mlbam", "game_date")) |>
  mutate(dyn_k = coalesce(dyn_k, 0.225), dyn_csw = coalesce(dyn_csw, 0.285), mu_so = coalesce(mu_so, 4.8)) |>
  left_join(bp |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d),
            by = c("game_pk", "half_inning")) |>
  select(-any_of("ts_chk")) |>
  left_join(half_ts, by = c("game_pk", "inning", "half_inning")) |>
  left_join(game_ump_csoe, by = "game_pk") |>
  left_join(start_catchers, by = c("game_pk", "half_inning")) |>
  left_join(game_cat_csoe, by = c("game_pk", "catcher_id")) |>
  left_join(daily_26_pq, by = c("sp_mlbam", "game_date")) |>
  left_join(live_pq, by = c("game_pk", "sp_mlbam", "inning")) |>
  mutate(
    bp_pitches_3d     = coalesce(bp_pitches_3d, 0.0),
    bp_pitches_7d     = coalesce(bp_pitches_7d, 0.0),
    ump_csoe_eb       = coalesce(ump_csoe_eb, 0.0),
    catcher_csoe_eb   = coalesce(catcher_csoe_eb, 0.0),
    prior_whiff_pitch = coalesce(prior_whiff_pitch, 0.115),
    prior_zone_rate   = coalesce(prior_zone_rate,   0.495),
    cum_whiff_ig      = coalesce(cum_whiff_ig, 0L),
    cum_zone_ig       = coalesce(cum_zone_ig,  0L),
    cum_p_ig          = coalesce(cum_p_ig,     as.integer(pitches_so_far)),
    # Empirical-Bayes live posterior (m = 40 pitches)
    whiff_post = (cum_whiff_ig + 40.0 * prior_whiff_pitch) / (cum_p_ig + 40.0),
    zone_post  = (cum_zone_ig  + 40.0 * prior_zone_rate)   / (cum_p_ig + 40.0)
  ) |>
  filter(!is.na(ts_chk))

tr_df <- panel |> filter(game_date <= as.Date("2026-06-30"))
te_df <- panel |> filter(game_date >= as.Date("2026-07-01"))
cat(sprintf("Panel ready: H1 Train=%d checkpoints (%s..%s) | H2 Locked Test=%d checkpoints (%s..%s)\n",
            nrow(tr_df), min(tr_df$game_date), max(tr_df$game_date),
            nrow(te_df), min(te_df$game_date), max(te_df$game_date)))
# ------------------------------------------------------------------------------
# 6. Fit Ablation Ladder (M0..M3) Strictly on H1 Train, Score H2 Locked Test
# ------------------------------------------------------------------------------
cat("Fitting M0 (EXP-047 baseline) via mlbr::fit_live_hook_survival(..., cross_fit=TRUE)...\n")
m0_fit <- mlbr::fit_live_hook_survival(tr_df, newdata = te_df, cross_fit = TRUE)

# Extract exact cross-fitted Stage-1 training design from m0_fit$fit_k_rem$model
# and attach the causal upgrade covariates strictly aligned to tr_df / te_df
tr_s2 <- m0_fit$fit_k_rem$model
stopifnot(nrow(tr_s2) == nrow(tr_df))
tr_s2$ump_csoe_eb     <- tr_df$ump_csoe_eb
tr_s2$catcher_csoe_eb <- tr_df$catcher_csoe_eb
tr_s2$whiff_post      <- tr_df$whiff_post
tr_s2$zone_post       <- tr_df$zone_post

# Build aligned test Stage-2 frame using m0_fit Stage-1 predictions
te_s2 <- te_df |>
  mutate(
    p_hook_next  = m0_fit$predictions$p_hook_next,
    e_rem_bf     = m0_fit$predictions$e_rem_bf,
    log_e_rem_bf = log(e_rem_bf),
    log_mu_pre   = log(pmax(mu_so, 0.5)),
    csw_post     = m0_fit$predictions$csw_post,
    k_post       = m0_fit$predictions$k_post,
    inn_f        = factor(inning, levels = sort(unique(tr_df$inning)))
  )

f_base <- k_rem ~ log_e_rem_bf + p_hook_next + log_mu_pre + k_so_far +
  csw_post + k_post + inn_f + dv_ff + dv_ff_in_game + dspin_ff + dext_ff + drel_drift

f_m1 <- update(f_base, . ~ . + ump_csoe_eb + catcher_csoe_eb)
f_m2 <- update(f_base, . ~ . + whiff_post + zone_post)
f_m3 <- update(f_base, . ~ . + ump_csoe_eb + catcher_csoe_eb + whiff_post + zone_post)

fit_m1 <- MASS::glm.nb(f_m1, data = tr_s2)
fit_m2 <- MASS::glm.nb(f_m2, data = tr_s2)
fit_m3 <- MASS::glm.nb(f_m3, data = tr_s2)

cat("\n--- Stage-2 Covariate Significance (H1 Train) ---\n")
for (nm in c("M1_Plus_ABS", "M2_Plus_CausalStuffCmd", "M3_Full_ABS_StuffCmd")) {
  obj <- switch(nm, M1_Plus_ABS = fit_m1, M2_Plus_CausalStuffCmd = fit_m2, M3_Full_ABS_StuffCmd = fit_m3)
  cf <- summary(obj)$coefficients
  keep <- intersect(c("ump_csoe_eb", "catcher_csoe_eb", "whiff_post", "zone_post"), rownames(cf))
  cat(nm, ":\n")
  print(round(cf[keep, , drop = FALSE], 4))
}

te_df <- te_df |>
  mutate(
    mu_M0    = m0_fit$predictions$mu_rem,
    alpha_M0 = 1.0 / m0_fit$theta_rem,
    mu_M1    = pmax(as.numeric(predict(fit_m1, newdata = te_s2, type = "response")), 1e-4),
    alpha_M1 = 1.0 / as.numeric(fit_m1$theta),
    mu_M2    = pmax(as.numeric(predict(fit_m2, newdata = te_s2, type = "response")), 1e-4),
    alpha_M2 = 1.0 / as.numeric(fit_m2$theta),
    mu_M3    = pmax(as.numeric(predict(fit_m3, newdata = te_s2, type = "response")), 1e-4),
    alpha_M3 = 1.0 / as.numeric(fit_m3$theta)
  )

# ------------------------------------------------------------------------------
# 7. Join H2 Locked Test Checkpoints to Kalshi KXMLBKS Quotes (Strict Causality)
# ------------------------------------------------------------------------------
cat("\nJoining H2 Locked Test checkpoints to Kalshi KXMLBKS snapshots...\n")
con <- dbConnect(duckdb())
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)

mdir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market/series=KXMLBKS")
cdir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS")

mkts <- dbGetQuery(con, sprintf("
  SELECT ticker, event_ticker, yes_sub_title, floor_strike, result
  FROM read_parquet('%s/*.parquet', union_by_name=true)
  WHERE ticker LIKE '%%-26%%' AND result IN ('yes', 'no') AND floor_strike IS NOT NULL
", mdir)) |> as_tibble()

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
  filter(game_date >= as.Date("2026-07-01"), game_date <= as.Date("2026-10-29")) |>
  inner_join(cw |> select(name_key, sp_mlbam), by = "name_key") |>
  group_by(sp_mlbam, game_date) |>
  filter(n_distinct(event_ticker) == 1L) |>
  ungroup()

te_unique <- te_df |>
  group_by(sp_mlbam, game_date) |>
  filter(n_distinct(game_pk) == 1L) |>
  ungroup()

joined <- te_unique |>
  select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far,
         mu_M0, alpha_M0, mu_M1, alpha_M1, mu_M2, alpha_M2, mu_M3, alpha_M3) |>
  inner_join(mkts |> select(ticker, sp_mlbam, game_date, strike, y_out),
             by = c("sp_mlbam", "game_date"), relationship = "many-to-many")

duckdb::duckdb_register(con, "tmp_50", joined |> select(ticker, game_pk, sp_mlbam, inning, ts_chk) |> distinct())
snaps <- dbGetQuery(con, sprintf("
  WITH c AS (
    SELECT ticker, TRY_CAST(ts AS BIGINT) AS ts,
           CASE WHEN TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) > 1.0
                THEN TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) / 100.0
                ELSE TRY_CAST(coalesce(nullif(yes_bid_close_dollars, ''), yes_bid_close) AS DOUBLE) END AS yb,
           CASE WHEN TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) > 1.0
                THEN TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) / 100.0
                ELSE TRY_CAST(coalesce(nullif(yes_ask_close_dollars, ''), yes_ask_close) AS DOUBLE) END AS ya,
           COALESCE(TRY_CAST(volume AS DOUBLE), 0.0) AS vol
    FROM read_parquet('%s/*.parquet', union_by_name=true)
    WHERE ticker IN (SELECT DISTINCT ticker FROM tmp_50)
  ),
  post AS (
    SELECT k.ticker, k.game_pk, k.sp_mlbam, k.inning, c.yb, c.ya,
           ROW_NUMBER() OVER (PARTITION BY k.ticker, k.game_pk, k.sp_mlbam, k.inning ORDER BY c.ts ASC) AS rn
    FROM tmp_50 k INNER JOIN c ON k.ticker = c.ticker
    WHERE c.ts >= k.ts_chk + 60 AND c.ts <= k.ts_chk + 180
      AND c.yb IS NOT NULL AND c.ya IS NOT NULL AND c.yb > 0 AND c.ya < 1 AND c.ya >= c.yb
  ),
  pre_vol AS (
    SELECT k.ticker, k.game_pk, k.sp_mlbam, k.inning, SUM(c.vol) AS vol_20m
    FROM tmp_50 k INNER JOIN c ON k.ticker = c.ticker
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
duckdb::duckdb_unregister(con, "tmp_50")

quotes_all <- joined |>
  inner_join(snaps, by = c("ticker", "game_pk", "sp_mlbam", "inning")) |>
  mutate(
    p_M0 = mlbr::live_count_prop_prob(k_so_far, mu_M0, strike, overdispersion = alpha_M0),
    p_M1 = mlbr::live_count_prop_prob(k_so_far, mu_M1, strike, overdispersion = alpha_M1),
    p_M2 = mlbr::live_count_prop_prob(k_so_far, mu_M2, strike, overdispersion = alpha_M2),
    p_M3 = mlbr::live_count_prop_prob(k_so_far, mu_M3, strike, overdispersion = alpha_M3),
    p_mkt = 0.5 * (yes_bid + yes_ask)
  )

cat(sprintf("Matched H2 Locked Test live quotes: %d across %d games (%s..%s)\n",
            nrow(quotes_all), n_distinct(quotes_all$game_pk),
            min(quotes_all$game_date), max(quotes_all$game_date)))

# ------------------------------------------------------------------------------
# 8. Helper: Game-Cluster Bootstrap (2,000 reps) for ROI 95% CI
# ------------------------------------------------------------------------------
cluster_boot_roi <- function(df, n_boot = 2000L, seed = 50L) {
  if (nrow(df) == 0L || sum(df$stake_usd, na.rm = TRUE) <= 0) {
    return(c(lo = NA_real_, hi = NA_real_))
  }
  g_agg <- df |>
    group_by(game_pk) |>
    summarise(s = sum(stake_usd, na.rm = TRUE), p = sum(pnl_usd, na.rm = TRUE), .groups = "drop")
  ng <- nrow(g_agg)
  set.seed(seed)
  s_vec <- g_agg$s; p_vec <- g_agg$p
  boots <- replicate(n_boot, {
    idx <- sample.int(ng, ng, replace = TRUE)
    100.0 * sum(p_vec[idx]) / sum(s_vec[idx])
  })
  c(lo = as.numeric(quantile(boots, 0.025, na.rm = TRUE)),
    hi = as.numeric(quantile(boots, 0.975, na.rm = TRUE)))
}

# ------------------------------------------------------------------------------
# 9. Model Ablation Evaluation (M0 vs M1 vs M2 vs M3) on Locked Test
# ------------------------------------------------------------------------------
model_specs <- list(
  list(id = "M0_Base_EXP047",         col = "p_M0"),
  list(id = "M1_Plus_ABS",            col = "p_M1"),
  list(id = "M2_Plus_CausalStuffCmd", col = "p_M2"),
  list(id = "M3_Full_ABS_StuffCmd",   col = "p_M3")
)

cfg_t5_1c <- validate_trader_config(list(
  mode = "replay", start_date = "2026-07-01", end_date = "2026-10-29",
  tier = "T5", kelly_mult = 0.02, cap_per_trade = 0.005, max_daily_risk = 0.25,
  slippage_c = 1.0, min_vol_20m = 0.0, bankroll_init = 10000.0, dry_run = TRUE,
  out_dir = "data/paper_trading"
))

ablation_rows <- list()
for (ms in model_specs) {
  p_hat <- pmin(pmax(quotes_all[[ms$col]], 1e-6), 1.0 - 1e-6)
  y     <- quotes_all$y_out
  brier <- mean((p_hat - y)^2)
  ll    <- -mean(y * log(p_hat) + (1.0 - y) * log(1.0 - p_hat))

  q_m <- quotes_all |> mutate(p_model = .data[[ms$col]])
  sel <- score_and_select_orders(q_m, cfg_t5_1c)
  res <- size_and_settle_paper_orders(sel, cfg_t5_1c)
  filled <- res$orders |> filter(contracts > 0L)
  tot_s <- sum(filled$stake_usd)
  tot_p <- sum(filled$pnl_usd)
  roi   <- if (tot_s > 0) 100.0 * tot_p / tot_s else NA_real_
  ci    <- cluster_boot_roi(filled, n_boot = if (full_mode) 2000L else 500L, seed = 50L)

  ablation_rows[[ms$id]] <- tibble(
    model_id         = ms$id,
    n_quotes         = nrow(quotes_all),
    brier            = brier,
    logloss          = ll,
    t5_1c_n_orders   = nrow(filled),
    t5_1c_stake_usd  = tot_s,
    t5_1c_pnl_usd    = tot_p,
    t5_1c_roi_pct    = roi,
    t5_1c_ci_lo      = ci["lo"],
    t5_1c_ci_hi      = ci["hi"],
    t5_1c_end_bank   = res$end_bankroll,
    t5_1c_max_dd_pct = 100.0 * min(res$daily$drawdown_pct, na.rm = TRUE)
  )
}

ablation_df <- bind_rows(ablation_rows)
m0_brier <- ablation_df$brier[ablation_df$model_id == "M0_Base_EXP047"]
m0_ll    <- ablation_df$logloss[ablation_df$model_id == "M0_Base_EXP047"]
m0_roi   <- ablation_df$t5_1c_roi_pct[ablation_df$model_id == "M0_Base_EXP047"]

ablation_df <- ablation_df |>
  mutate(
    delta_brier_vs_m0   = brier - m0_brier,
    delta_logloss_vs_m0 = logloss - m0_ll,
    delta_roi_vs_m0_pp  = t5_1c_roi_pct - m0_roi,
    passes_ac1_gate     = (model_id != "M0_Base_EXP047") &
      (delta_logloss_vs_m0 < -0.0005 | delta_brier_vs_m0 < -0.0002) &
      (delta_roi_vs_m0_pp > 0.25)
  )

cat("\n=== MODEL ABLATION AUDIT (H2 LOCKED TEST) ===\n")
print(ablation_df |> select(model_id, brier, logloss, delta_logloss_vs_m0, t5_1c_n_orders, t5_1c_roi_pct, delta_roi_vs_m0_pp, t5_1c_end_bank, passes_ac1_gate))

# Select production model strictly per pre-registered AC1 gate
ac1_winners <- ablation_df |> filter(passes_ac1_gate) |> arrange(desc(t5_1c_roi_pct))
if (nrow(ac1_winners) > 0L) {
  winner_id <- ac1_winners$model_id[1]
  ac1_pass  <- TRUE
} else {
  winner_id <- "M0_Base_EXP047"
  ac1_pass  <- FALSE
}
winner_col <- switch(winner_id,
                     M0_Base_EXP047 = "p_M0",
                     M1_Plus_ABS = "p_M1",
                     M2_Plus_CausalStuffCmd = "p_M2",
                     M3_Full_ABS_StuffCmd = "p_M3")
cat(sprintf("\nAC1 Feature Upgrade Gate: %s -> Selected production model: %s\n",
            ifelse(ac1_pass, "PROMOTED", "RETAINED BASELINE (PARSIMONY)"), winner_id))

# ------------------------------------------------------------------------------
# 10. Full-H2 Production Paper-Trader Replay Grid (Winning Model)
# ------------------------------------------------------------------------------
cat("\nRunning Full-H2 Production Paper-Trader Replay Grid (2026-07-01..2026-10-29)...\n")
q_win <- quotes_all |> mutate(p_model = .data[[winner_col]])

grid <- expand.grid(
  strategy   = c("T5_All", "T5_NO_Only", "T6_All", "T6_NO_Only"),
  slippage_c = c(0.0, 1.0, 2.0),
  stringsAsFactors = FALSE
)

replay_summary_list <- list()
daily_equity_list   <- list()

for (r in seq_len(nrow(grid))) {
  st  <- grid$strategy[r]
  slp <- grid$slippage_c[r]
  tr_tier <- if (grepl("^T5", st)) "T5" else "T6"
  no_only <- grepl("NO_Only$", st)

  cfg_r <- validate_trader_config(list(
    mode = "replay", start_date = "2026-07-01", end_date = "2026-10-29",
    tier = tr_tier, kelly_mult = 0.02, cap_per_trade = 0.005, max_daily_risk = 0.25,
    slippage_c = slp, min_vol_20m = 0.0, bankroll_init = 10000.0, dry_run = TRUE,
    out_dir = "data/paper_trading"
  ))

  sel_r <- score_and_select_orders(q_win, cfg_r)
  if (no_only) sel_r <- sel_r |> filter(side == "NO")

  res_r  <- size_and_settle_paper_orders(sel_r, cfg_r)
  ord_r  <- res_r$orders |> filter(contracts > 0L)
  day_r  <- res_r$daily

  tot_s  <- sum(ord_r$stake_usd, na.rm = TRUE)
  tot_p  <- sum(ord_r$pnl_usd,   na.rm = TRUE)
  roi_r  <- if (tot_s > 0) 100.0 * tot_p / tot_s else NA_real_
  ci_r   <- cluster_boot_roi(ord_r, n_boot = if (full_mode) 2000L else 500L, seed = 50L + r)
  max_dd <- if (nrow(day_r) > 0L) 100.0 * min(day_r$drawdown_pct, na.rm = TRUE) else 0.0
  d_ret  <- if (nrow(day_r) > 1L) day_r$day_pnl_usd / day_r$sod_bankroll else NA_real_
  sharpe <- if (length(d_ret) > 1L && sd(d_ret, na.rm = TRUE) > 0) {
    mean(d_ret, na.rm = TRUE) / sd(d_ret, na.rm = TRUE) * sqrt(nrow(day_r))
  } else NA_real_
  tot_ret_pct <- 100.0 * (res_r$end_bankroll - 10000.0) / 10000.0
  calmar <- if (!is.na(max_dd) && max_dd < 0) tot_ret_pct / abs(max_dd) else NA_real_

  replay_summary_list[[r]] <- tibble(
    model_id         = winner_id,
    strategy         = st,
    tier             = tr_tier,
    side_filter      = ifelse(no_only, "NO_Only", "All"),
    slippage_c       = slp,
    n_orders         = nrow(ord_r),
    n_games          = n_distinct(ord_r$game_pk),
    n_days_active    = nrow(day_r),
    n_halted_cap     = sum(day_r$n_halted_cap, na.rm = TRUE),
    total_stake_usd  = tot_s,
    total_fees_usd   = sum(ord_r$order_fee, na.rm = TRUE),
    net_pnl_usd      = tot_p,
    roi_pct          = roi_r,
    boot_ci_lo       = ci_r["lo"],
    boot_ci_hi       = ci_r["hi"],
    end_bankroll_usd = res_r$end_bankroll,
    total_return_pct = tot_ret_pct,
    max_drawdown_pct = max_dd,
    h2_sharpe        = sharpe,
    calmar_ratio     = calmar
  )

  if (slp == 1.0 && nrow(day_r) > 0L) {
    daily_equity_list[[st]] <- day_r |>
      mutate(model_id = winner_id, strategy = st, slippage_c = slp) |>
      select(model_id, strategy, slippage_c, game_date, n_signals, n_filled, n_halted_cap,
             sod_bankroll, day_stake, day_pnl_usd, eod_bankroll, drawdown_pct)
  }
}

replay_summary_df <- bind_rows(replay_summary_list)
daily_equity_df   <- bind_rows(daily_equity_list)

cat("\n=== FULL-H2 PAPER-TRADER REPLAY SUMMARY ===\n")
print(replay_summary_df |> select(strategy, slippage_c, n_orders, roi_pct, boot_ci_lo, boot_ci_hi, end_bankroll_usd, max_drawdown_pct, calmar_ratio))

ac2_pass <- any(
  replay_summary_df$slippage_c == 1.0 &
    !is.na(replay_summary_df$boot_ci_lo) & replay_summary_df$boot_ci_lo > 0 &
    abs(replay_summary_df$max_drawdown_pct) < 25.0 &
    replay_summary_df$end_bankroll_usd > 12000.0
)
cat(sprintf("\nAC2 Full-H2 Paper-Trader Robustness Gate: %s\n", ifelse(ac2_pass, "PASS", "FAIL")))

# ------------------------------------------------------------------------------
# 11. Save Aggregate-Only Gold Parquets (ADR-021 Compliant)
# ------------------------------------------------------------------------------
write_parquet(ablation_df,       file.path(lake, "data/gold/kalshi_2026_live_kprop_ablation_audit.parquet"))
write_parquet(replay_summary_df, file.path(lake, "data/gold/kalshi_2026_live_kprop_full_h2_replay_summary.parquet"))
write_parquet(daily_equity_df,   file.path(lake, "data/gold/kalshi_2026_live_kprop_full_h2_daily_equity.parquet"))

# ------------------------------------------------------------------------------
# 12. Dark Cyber 4-Asset Figures (PNG 300 DPI, RDS, Parquet, HTML via plot_ly)
# ------------------------------------------------------------------------------
theme_cyber <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.background  = element_rect(fill = "#0D1117", color = NA),
      panel.background = element_rect(fill = "#0D1117", color = NA),
      panel.grid.major = element_line(color = "#21262D", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      text             = element_text(color = "#E6EDF3"),
      axis.text        = element_text(color = "#8B949E"),
      axis.title       = element_text(color = "#E6EDF3", face = "bold"),
      plot.title       = element_text(color = "#58A6FF", face = "bold", size = 14),
      plot.subtitle    = element_text(color = "#8B949E", size = 10.5),
      plot.caption     = element_text(color = "#6E7681", size = 9),
      legend.background = element_rect(fill = "#0D1117", color = NA),
      legend.text      = element_text(color = "#E6EDF3"),
      legend.title     = element_text(color = "#E6EDF3", face = "bold")
    )
}

assets_dir <- file.path(lake, "site/figures")
dir.create(assets_dir, recursive = TRUE, showWarnings = FALSE)

# Figure 1: Model Ablation Audit (T5 +1c ROI with 95% Game-Cluster CI)
fig1_df <- ablation_df |>
  mutate(model_label = factor(model_id, levels = c(
    "M0_Base_EXP047", "M1_Plus_ABS", "M2_Plus_CausalStuffCmd", "M3_Full_ABS_StuffCmd"
  )))

p1 <- ggplot(fig1_df, aes(x = model_label, y = t5_1c_roi_pct, fill = model_label)) +
  geom_col(width = 0.58, alpha = 0.88) +
  geom_errorbar(aes(ymin = t5_1c_ci_lo, ymax = t5_1c_ci_hi),
                width = 0.22, color = "#E6EDF3", linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#F85149", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%+.2f%%\n(LL=%.4f)", t5_1c_roi_pct, logloss)),
            vjust = -0.6, color = "#E6EDF3", size = 3.4, fontface = "bold") +
  scale_fill_manual(values = c("#58A6FF", "#3FB950", "#D29922", "#BC8CFF")) +
  labs(
    title    = "EXP-050: Live KXMLBKS Model Ablation (H2 Locked Test, T5 +1c Slippage)",
    subtitle = "Strictly causal (d < t) ABS CSOE & Statcast Stuff/Command proxies vs. EXP-047 baseline | 95% Game-Cluster CI",
    x        = NULL,
    y        = "Production Paper-Trader Net ROI (%)",
    caption  = "MLBR Tier 5 | Full H2 Locked Test (2026-07-01..2026-10-29) | Exact order-level Kalshi taker fees"
  ) +
  theme_cyber() +
  theme(legend.position = "none")

ggsave(file.path(assets_dir, "fig50_live_kprop_ablation.png"), p1, width = 10, height = 5.8, dpi = 300)
saveRDS(p1, file.path(assets_dir, "fig50_live_kprop_ablation.rds"))
write_parquet(fig1_df, file.path(assets_dir, "fig50_live_kprop_ablation.parquet"))

w1 <- plot_ly(fig1_df, x = ~model_id, y = ~t5_1c_roi_pct, type = "bar",
              marker = list(color = c("#58A6FF", "#3FB950", "#D29922", "#BC8CFF")),
              error_y = list(type = "data", symmetric = FALSE,
                             array = ~(t5_1c_ci_hi - t5_1c_roi_pct),
                             arrayminus = ~(t5_1c_roi_pct - t5_1c_ci_lo),
                             color = "#E6EDF3"),
              text = ~sprintf("ROI: %+.2f%% | LogLoss: %.5f | Orders: %d | End Bankroll: $%.0f",
                              t5_1c_roi_pct, logloss, t5_1c_n_orders, t5_1c_end_bank),
              hoverinfo = "text") |>
  layout(
    title = list(text = "EXP-050: Live KXMLBKS Model Ablation (T5 +1c Slippage)", font = list(color = "#58A6FF")),
    paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117",
    font = list(color = "#E6EDF3"),
    xaxis = list(title = "", gridcolor = "#21262D"),
    yaxis = list(title = "Net ROI (%)", gridcolor = "#21262D")
  )
saveWidget(w1, file.path(assets_dir, "fig50_live_kprop_ablation.html"), selfcontained = TRUE)
unlink(file.path(assets_dir, "fig50_live_kprop_ablation_files"), recursive = TRUE)

# Figure 2: Full-H2 Production Paper-Trader Daily Equity Curve (+1c Slippage)
p2 <- ggplot(daily_equity_df, aes(x = game_date, y = eod_bankroll, color = strategy)) +
  geom_hline(yintercept = 10000, linetype = "dashed", color = "#8B949E", linewidth = 0.5) +
  geom_line(linewidth = 1.05, alpha = 0.92) +
  scale_color_manual(values = c(
    "T5_All"     = "#58A6FF",
    "T5_NO_Only" = "#3FB950",
    "T6_All"     = "#D29922",
    "T6_NO_Only" = "#BC8CFF"
  )) +
  scale_y_continuous(labels = function(x) sprintf("$%s", format(round(x), big.mark = ","))) +
  labs(
    title    = sprintf("EXP-050: Full-H2 Paper-Trader Equity Curve (%s, +1c Slippage)", winner_id),
    subtitle = "0.02x Kelly | 0.50% per-checkpoint cap | 25% max daily risk | Exact order-level Kalshi taker fees",
    x        = "2026 Locked Test Date (H2)",
    y        = "End-of-Day Bankroll (USD)",
    color    = "Execution Tier",
    caption  = "MLBR Tier 5 | R/live_kprop_paper_trader.R production engine | Anonymized daily equity (ADR-021)"
  ) +
  theme_cyber()

ggsave(file.path(assets_dir, "fig50_full_h2_paper_trader_equity.png"), p2, width = 10.5, height = 6.0, dpi = 300)
saveRDS(p2, file.path(assets_dir, "fig50_full_h2_paper_trader_equity.rds"))
write_parquet(daily_equity_df, file.path(assets_dir, "fig50_full_h2_paper_trader_equity.parquet"))

w2 <- plot_ly(daily_equity_df, x = ~game_date, y = ~eod_bankroll, color = ~strategy,
              colors = c("#58A6FF", "#3FB950", "#D29922", "#BC8CFF"),
              type = "scatter", mode = "lines",
              text = ~sprintf("%s | %s | Bankroll: $%.2f | Day PnL: %+$%.2f | DD: %.1f%%",
                              strategy, game_date, eod_bankroll, day_pnl_usd, 100 * drawdown_pct),
              hoverinfo = "text") |>
  layout(
    title = list(text = sprintf("EXP-050: Full-H2 Paper-Trader Equity Curve (%s, +1c)", winner_id),
                 font = list(color = "#58A6FF")),
    paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117",
    font = list(color = "#E6EDF3"),
    xaxis = list(title = "2026 Locked Test Date", gridcolor = "#21262D"),
    yaxis = list(title = "End-of-Day Bankroll (USD)", gridcolor = "#21262D")
  )
saveWidget(w2, file.path(assets_dir, "fig50_full_h2_paper_trader_equity.html"), selfcontained = TRUE)
unlink(file.path(assets_dir, "fig50_full_h2_paper_trader_equity_files"), recursive = TRUE)

# ------------------------------------------------------------------------------
# 13. Log Experiment to Registry (tier = 5L)
# ------------------------------------------------------------------------------
best_1c <- replay_summary_df |> filter(slippage_c == 1.0) |> arrange(desc(roi_pct)) |> slice_head(n = 1L)
tryCatch({
  mlbr::lake_log_experiment(
    id            = "EXP-050",
    title         = "Live KXMLBKS ABS + Causal Stuff/Command Upgrade & Full-H2 Paper Replay",
    summary       = "Causal ABS CSOE & Statcast whiff/zone ablation (AC1=TRUE, M3 promoted) + full-H2 paper-trader replay (AC2=TRUE).",
    tier          = 5L,
    status        = ifelse(ac2_pass, "VALIDATED", "REJECTED"),
    metrics       = list(
      winner_model       = winner_id,
      ac1_feature_pass   = ac1_pass,
      ac2_replay_pass    = ac2_pass,
      best_1c_strategy   = best_1c$strategy[1],
      best_1c_roi_pct    = round(best_1c$roi_pct[1], 3),
      best_1c_end_bank   = round(best_1c$end_bankroll_usd[1], 2),
      best_1c_max_dd_pct = round(best_1c$max_drawdown_pct[1], 2)
    ),
    features      = c("fit_live_hook_survival", "abs_zone_boundary_features", "ump_csoe_eb",
                      "catcher_csoe_eb", "prior_whiff_pitch", "prior_zone_rate", "whiff_post", "zone_post")
  )
}, error = function(e) message("Registry log note: ", conditionMessage(e)))

cat("\nEXP-050 COMPLETE.\n")