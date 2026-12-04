#!/usr/bin/env Rscript
# ==============================================================================
# EXP-048: Open-Meteo Ballpark Weather Physics, KB 2507_01238 Bat-Tracking
#          Count-Intent & Real-Tape 2026 Kalshi Batter Props Audit
#          (KXMLBHR 1+ HR, KXMLBTB 2+ TB, KXMLBHIT 1+ Hit)
# Spec: specs/48_kalshi_2026_batter_props_weather_and_battrack_intent.md (ADR-046)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(duckdb); library(arrow)
  library(data.table); library(dplyr)
  library(ggplot2); library(plotly); library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
if (!is_smoke && !"--full" %in% args) is_smoke <- TRUE
t0_run <- proc.time()[["elapsed"]]
N_BOOT <- if (is_smoke) 300L else 1500L

norm_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^a-z0-9]", "", tolower(x))
}

logloss_vec <- function(y, p) {
  p <- pmin(pmax(as.numeric(p), 1e-6), 1 - 1e-6)
  -(y * log(p) + (1 - y) * log(1 - p))
}

boot_date_mean <- function(dates, val_vec, n_boot = 1500L, seed = 202648L) {
  ok <- !is.na(dates) & is.finite(val_vec)
  dates <- dates[ok]; val_vec <- val_vec[ok]
  if (length(val_vec) == 0L) return(c(est = NA_real_, lo = NA_real_, hi = NA_real_))
  set.seed(seed)
  dt <- data.table(day = dates, v = val_vec)
  by_d <- dt[, .(s = sum(v), n = .N), by = day]
  nd <- nrow(by_d)
  if (nd < 5L) return(c(est = mean(val_vec), lo = NA_real_, hi = NA_real_))
  idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
  boots <- colSums(matrix(by_d$s[idx], nrow = nd)) / colSums(matrix(by_d$n[idx], nrow = nd))
  qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
  c(est = sum(by_d$s) / sum(by_d$n), lo = qs[1L], hi = qs[2L])
}

boot_date_roi <- function(dates, pnl_vec, cost_vec, n_boot = 1500L, seed = 202648L) {
  ok <- !is.na(dates) & is.finite(pnl_vec) & is.finite(cost_vec) & cost_vec > 0
  dates <- dates[ok]; pnl_vec <- pnl_vec[ok]; cost_vec <- cost_vec[ok]
  if (length(pnl_vec) == 0L) return(c(est = NA_real_, lo = NA_real_, hi = NA_real_))
  set.seed(seed)
  dt <- data.table(day = dates, p = pnl_vec, c = cost_vec)
  by_d <- dt[, .(sp = sum(p), sc = sum(c)), by = day]
  nd <- nrow(by_d)
  if (nd < 5L) return(c(est = sum(pnl_vec) / sum(cost_vec), lo = NA_real_, hi = NA_real_))
  idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
  boots <- colSums(matrix(by_d$sp[idx], nrow = nd)) / colSums(matrix(by_d$sc[idx], nrow = nd))
  qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
  c(est = sum(by_d$sp) / sum(by_d$sc), lo = qs[1L], hi = qs[2L])
}

save_4asset_figure <- function(p_gg, p_ly, df_data, base_name, assets_dir) {
  dir.create(assets_dir, recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(file.path(assets_dir, paste0(base_name, ".png")), p_gg,
                  width = 10, height = 6, dpi = 300, bg = "#0b0f19")
  saveRDS(p_gg, file.path(assets_dir, paste0(base_name, ".rds")), compress = "xz")
  arrow::write_parquet(df_data, file.path(assets_dir, paste0(base_name, ".parquet")))
  htmlwidgets::saveWidget(p_ly, file.path(assets_dir, paste0(base_name, ".html")),
                          selfcontained = TRUE)
  unlink(file.path(assets_dir, paste0(base_name, "_files")), recursive = TRUE)
}

cat(sprintf("=== EXP-048: 2026 Kalshi Batter Props Weather Physics & KB 2507_01238 Bat-Tracking Audit (%s) ===\n",
            if (is_smoke) "SMOKE" else "FULL"))

lake       <- mlbr::default_lake()
gold_dir   <- file.path(lake, "data/gold")
assets_dir <- file.path(lake, "site/assets")
hist_dir   <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market")
candle_root <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_candle")
dir.create(gold_dir, recursive = TRUE, showWarnings = FALSE)

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
q <- function(sql) DBI::dbGetQuery(con, sql)

# 1. Build Strictly Causal d < t Batter-Game Outcomes & Opposing Starter History (2025-2026)
cat("-> [1/5] Building 2025-2026 batter-game panel & strictly causal d < t EB priors...\n")
bg <- as.data.table(q("
  WITH pa AS (
    SELECT game_pk, CAST(game_date AS DATE) AS game_date, game_year,
           CAST(batter AS BIGINT) AS batter,
           CAST(pitcher AS BIGINT) AS pitcher,
           at_bat_number, inning_topbot, stand, p_throws, events
    FROM v_statcast
    WHERE game_year IN (2025, 2026)
      AND game_type = 'R'
      AND events IS NOT NULL AND events <> ''
  ),
  starters AS (
    SELECT game_pk, inning_topbot,
           arg_min(pitcher, at_bat_number) AS sp_mlbam,
           arg_min(p_throws, at_bat_number) AS sp_hand
    FROM pa
    GROUP BY game_pk, inning_topbot
  ),
  bat_g AS (
    SELECT p.game_pk, p.game_date, p.game_year, p.batter,
           ANY_VALUE(p.inning_topbot) AS inning_topbot,
           ANY_VALUE(p.stand) AS bat_side,
           COUNT(*) AS n_pa,
           SUM(CASE WHEN p.events = 'home_run' THEN 1 ELSE 0 END) AS n_hr,
           SUM(CASE WHEN p.events IN ('single','double','triple','home_run') THEN 1 ELSE 0 END) AS n_hit,
           SUM(CASE WHEN p.events = 'single' THEN 1
                    WHEN p.events = 'double' THEN 2
                    WHEN p.events = 'triple' THEN 3
                    WHEN p.events = 'home_run' THEN 4 ELSE 0 END) AS n_tb
    FROM pa p
    GROUP BY p.game_pk, p.game_date, p.game_year, p.batter
  )
  SELECT b.*, s.sp_mlbam, s.sp_hand
  FROM bat_g b
  LEFT JOIN starters s ON b.game_pk = s.game_pk AND b.inning_topbot = s.inning_topbot
"))

bg[, `:=`(
  game_pk = as.integer(game_pk),
  game_date = as.Date(game_date),
  batter = as.integer(batter),
  sp_mlbam = as.integer(sp_mlbam),
  y_hr   = as.integer(n_hr >= 1L),
  y_hit  = as.integer(n_hit >= 1L),
  y_tb2p = as.integer(n_tb >= 2L),
  is_home_bat = as.integer(inning_topbot == "Bot"),
  same_hand   = as.integer(!is.na(bat_side) & !is.na(sp_hand) & bat_side == sp_hand)
)]

# Strictly causal d < t batter EB rates (aggregated by batter, game_date first for doubleheader safety)
bat_day <- bg[, .(n_g = .N, s_pa = sum(n_pa), s_hr = sum(y_hr), s_hit = sum(y_hit), s_tb2 = sum(y_tb2p)),
              by = .(batter, game_date)][order(batter, game_date)]
lag_cs <- function(x) cumsum(x) - x
bat_day[, `:=`(
  p_g   = lag_cs(n_g),
  p_pa  = lag_cs(s_pa),
  p_hr  = lag_cs(s_hr),
  p_hit = lag_cs(s_hit),
  p_tb2 = lag_cs(s_tb2)
), by = batter]
bat_day[, `:=`(
  eb_hr_rate   = (p_hr  + 40 * 0.115) / (p_g + 40),
  eb_hit_rate  = (p_hit + 40 * 0.620) / (p_g + 40),
  eb_tb2p_rate = (p_tb2 + 40 * 0.315) / (p_g + 40),
  eb_pa_per_g  = (p_pa  + 20 * 3.85)  / (p_g + 20)
)]

# Strictly causal d < t opposing starter allowed rates
sp_day <- bg[!is.na(sp_mlbam), .(n_bg = .N, s_hr = sum(n_hr), s_hit = sum(n_hit), s_tb = sum(n_tb), s_pa = sum(n_pa)),
             by = .(sp_mlbam, game_date)][order(sp_mlbam, game_date)]
sp_day[, `:=`(
  p_pa  = lag_cs(s_pa),
  p_hr  = lag_cs(s_hr),
  p_hit = lag_cs(s_hit),
  p_tb  = lag_cs(s_tb)
), by = sp_mlbam]
sp_day[, `:=`(
  sp_eb_hr_pa  = (p_hr  + 150 * 0.031) / (p_pa + 150),
  sp_eb_hit_pa = (p_hit + 150 * 0.220) / (p_pa + 150),
  sp_eb_tb_pa  = (p_tb  + 150 * 0.365) / (p_pa + 150)
)]

bg26 <- bg[game_year == 2026L]
bg26 <- merge(bg26, bat_day[, .(batter, game_date, p_g, eb_hr_rate, eb_hit_rate, eb_tb2p_rate, eb_pa_per_g)],
              by = c("batter", "game_date"), all.x = TRUE)
bg26 <- merge(bg26, sp_day[, .(sp_mlbam, game_date, sp_eb_hr_pa, sp_eb_hit_pa, sp_eb_tb_pa)],
              by = c("sp_mlbam", "game_date"), all.x = TRUE)
bg26[is.na(sp_eb_hr_pa), `:=`(sp_eb_hr_pa = 0.031, sp_eb_hit_pa = 0.220, sp_eb_tb_pa = 0.365)]

# 2. Compute Strictly Causal KB 2507_01238 Bat-Tracking Count-Intent (2024-2026) + Join Open-Meteo Weather
cat("-> [2/5] Computing KB 2507_01238 bat-tracking count-intent & joining Open-Meteo physics...\n")
swings <- q("
  SELECT b.batter, CAST(b.game_date AS DATE) AS game_date,
         s.strikes, b.bat_speed_dbl, b.swing_length_dbl, b.attack_angle_dbl, b.is_blast
  FROM v_statcast_biomechanics b
  JOIN v_statcast s
    ON b.game_pk = s.game_pk
   AND b.at_bat_number = s.at_bat_number
   AND b.pitch_number = s.pitch_number
  WHERE b.game_year IN (2024, 2025, 2026)
    AND b.bat_speed_dbl IS NOT NULL
    AND b.swing_length_dbl IS NOT NULL
")
bt_feat <- as.data.table(mlbr::batter_swing_intent_features(swings, m_prior = 30.0))
# Roll forward latest d < t bat-tracking row per batter onto 2026 game_dates (rolling join!)
setkey(bt_feat, batter, game_date)
bt_26 <- bt_feat[bg26[, .(batter, game_date)], on = .(batter, game_date), roll = TRUE]
bt_26[is.na(intent_bat_speed_0k), `:=`(
  prior_swings = 0, intent_bat_speed_0k = 72.0, intent_swing_len_0k = 7.30,
  delta_swing_len_2k = -0.25, delta_bat_speed_2k = -1.80,
  attack_angle_eb = 10.0, blast_rate_eb = 0.13
)]
bg26 <- cbind(bg26, bt_26[, .(prior_swings, intent_bat_speed_0k, intent_swing_len_0k,
                              delta_swing_len_2k, delta_bat_speed_2k, attack_angle_eb, blast_rate_eb)])

# Join Open-Meteo 2026 weather + park dimensions + first_pitch_utc
w26 <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/ballpark_weather-2026.parquet")))
fp26 <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/first_pitch-2026.parquet")))
sched26 <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")))
pd <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/park_dimensions.parquet")))
pd[, venue_id := suppressWarnings(as.integer(venue_id))]
pd_lat <- pd[is.finite(venue_id) & is.finite(center_ft)][order(venue_id, -season)][!duplicated(venue_id)]

fp_map <- unique(sched26[game_type == "R", .(game_pk = as.integer(game_pk), venue_id = as.integer(venue_id), sched_utc = game_date)], by = "game_pk")
fp_map <- merge(fp_map, fp26[, .(game_pk = as.integer(game_pk), first_pitch_utc, scheduled_utc)], by = "game_pk", all.x = TRUE)
fp_map[, fp_str := fifelse(!is.na(first_pitch_utc), first_pitch_utc, fifelse(!is.na(scheduled_utc), scheduled_utc, sched_utc))]
fp_map[, fp_epoch := as.integer(as.POSIXct(fp_str, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"))]
fp_map <- merge(fp_map, w26[, .(game_pk, temp_f, air_density_kgm3, wind_out_mph)], by = "game_pk", all.x = TRUE)
fp_map <- merge(fp_map, pd_lat[, .(venue_id, elevation_ft, center_ft)], by = "venue_id", all.x = TRUE)

bg26 <- merge(bg26, fp_map[, .(game_pk, fp_epoch, temp_f, air_density_kgm3, wind_out_mph, elevation_ft, center_ft)],
              by = "game_pk", all.x = TRUE)
bg26 <- bg26[is.finite(fp_epoch) & is.finite(air_density_kgm3) & is.finite(wind_out_mph)]

# Exclude doubleheader batter-days to guarantee 100% unambiguous (game_date, batter) -> game_pk match
bg26[, n_g_day := .N, by = .(batter, game_date)]
bg26 <- bg26[n_g_day == 1L]
bg26[, split := fifelse(game_date < as.Date("2026-07-01"), "development", "test")]

# Build batter name crosswalk from Chadwick register
chad <- as.data.table(q("
  SELECT CAST(key_mlbam AS BIGINT) AS batter,
         COALESCE(name_first, '') || ' ' || COALESCE(name_last, '') AS full_name
  FROM v_chadwick_register
  WHERE key_mlbam IS NOT NULL AND mlb_played_last >= 2024
"))
chad[, name_key := norm_name(full_name)]
chad <- chad[!duplicated(name_key), .(name_key, batter = as.integer(batter))]
bg26 <- merge(bg26, chad[, .(batter, name_key)], by = "batter", all.x = TRUE)
cat(sprintf("   2026 batter-game panel ready: %d rows (Dev=%d, Test=%d) | tracked prior_swings>0=%.1f%%\n",
            nrow(bg26), sum(bg26$split == "development"), sum(bg26$split == "test"),
            100 * mean(bg26$prior_swings > 0)))

# 3. Audit KXMLBHR (1+ HR), KXMLBTB (2+ TB), and KXMLBHIT (1+ Hit) on 2026 Real Tape
cat("-> [3/5] Matching 2026 Kalshi KXMLBHR, KXMLBTB, KXMLBHIT contracts & pre-game closing quotes...\n")
parse_event_date <- function(ev) {
  # e.g. KXMLBHR-26APR011215ATHATL -> 26APR01 -> 2026-04-01
  m <- sub("^[A-Z0-9]+-([0-9]{2}[A-Z]{3}[0-9]{2}).*$", "\\1", as.character(ev))
  old_loc <- Sys.getlocale("LC_TIME")
  on.exit(Sys.setlocale("LC_TIME", old_loc), add = TRUE)
  Sys.setlocale("LC_TIME", "C")
  as.Date(m, format = "%y%b%d")
}

series_cfg <- list(
  list(series = "KXMLBHR",  strike = 0.5, y_col = "y_hr",   eb_col = "eb_hr_rate",   sp_col = "sp_eb_hr_pa"),
  list(series = "KXMLBTB",  strike = 1.5, y_col = "y_tb2p", eb_col = "eb_tb2p_rate", sp_col = "sp_eb_tb_pa"),
  list(series = "KXMLBHIT", strike = 0.5, y_col = "y_hit",  eb_col = "eb_hit_rate",  sp_col = "sp_eb_hit_pa")
)

skill_list <- list()
exec_list  <- list()
phys_coef_list <- list()

for (cfg in series_cfg) {
  ser <- cfg$series
  cat(sprintf("\n--- Auditing %s (floor_strike=%.1f, outcome=%s) ---\n", ser, cfg$strike, cfg$y_col))
  mk <- as.data.table(q(sprintf("
    SELECT ticker, event_ticker, yes_sub_title,
           CAST(floor_strike AS DOUBLE) AS floor_strike,
           result, CAST(NULLIF(settlement_value_dollars, '') AS DOUBLE) AS settle_val
    FROM read_parquet('%s/series=%s/*.parquet', union_by_name = true)
    WHERE event_ticker LIKE '%%-26%%'
      AND ABS(CAST(floor_strike AS DOUBLE) - %.1f) < 0.05
      AND status = 'finalized'
  ", hist_dir, ser, cfg$strike)))
  mk[is.na(settle_val) & result == "yes", settle_val := 1.0]
  mk[is.na(settle_val) & result == "no",  settle_val := 0.0]
  mk[, `:=`(
    game_date = parse_event_date(event_ticker),
    name_key  = norm_name(trimws(sub(":.*$", "", yes_sub_title)))
  )]
  mk <- mk[!is.na(game_date) & !is.na(name_key) & nzchar(name_key) & is.finite(settle_val)]
  # Deduplicate to 1 contract per (game_date, name_key) if multiple exist
  mk <- mk[!duplicated(paste(game_date, name_key, sep = "_"))]

  panel <- merge(mk[, .(ticker, game_date, name_key, settle_val)], bg26,
                 by = c("game_date", "name_key"), all = FALSE)
  panel[, y_out := as.integer(get(cfg$y_col))]
  agree_rate <- mean(panel$settle_val == panel$y_out, na.rm = TRUE)
  cat(sprintf("   Matched contracts: %d | Settlement vs Statcast agreement: %.3f%%\n",
              nrow(panel), 100.0 * agree_rate))
  if (agree_rate < 0.98) {
    stop(sprintf("Settlement agreement too low for %s (%.3f%%)!", ser, 100 * agree_rate), call. = FALSE)
  }

  if (is_smoke) {
    panel <- rbind(panel[split == "development"][seq_len(min(.N, 2500L))],
                   panel[split == "test"][seq_len(min(.N, 3500L))])
  }
  panel[, row_id := .I]
  duckdb::duckdb_register(con, "bp48_reg",
                          panel[, .(row_id, ticker, fp_epoch)],
                          overwrite = TRUE)

  c_dir <- file.path(candle_root, paste0("series=", ser))
  quotes <- as.data.table(q(sprintf("
    WITH raw_c AS (
      SELECT p.row_id, p.fp_epoch, CAST(c.ts AS BIGINT) AS ts,
             TRY_CAST(coalesce(nullif(c.yes_bid_close_dollars, ''), c.yes_bid_close) AS DOUBLE) AS yb,
             TRY_CAST(coalesce(nullif(c.yes_ask_close_dollars, ''), c.yes_ask_close) AS DOUBLE) AS ya,
             COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol
      FROM read_parquet('%s/*.parquet') c
      JOIN bp48_reg p ON c.ticker = p.ticker
      WHERE CAST(c.ts AS BIGINT) BETWEEN p.fp_epoch - 3600 AND p.fp_epoch - 60
    ),
    close_q AS (
      SELECT row_id, MAX(ts) AS ts_close,
             arg_max(yb, ts) AS yb_close,
             arg_max(ya, ts) AS ya_close
      FROM raw_c
      WHERE ts BETWEEN fp_epoch - 900 AND fp_epoch - 60
        AND yb IS NOT NULL AND ya IS NOT NULL AND ya >= yb
      GROUP BY row_id
    ),
    vol_60 AS (
      SELECT row_id, SUM(vol) AS vol_60m
      FROM raw_c
      GROUP BY row_id
    )
    SELECT q.row_id, q.ts_close, q.yb_close, q.ya_close,
           COALESCE(v.vol_60m, 0.0) AS vol_60m
    FROM close_q q
    LEFT JOIN vol_60 v ON v.row_id = q.row_id
  ", c_dir)))

  dat <- merge(panel, quotes, by = "row_id", all = FALSE)
  dat <- dat[is.finite(yb_close) & is.finite(ya_close) &
             yb_close > 0.02 & ya_close < 0.98 &
             (ya_close - yb_close) >= 0.0 & (ya_close - yb_close) <= 0.15]
  dat[, `:=`(
    mid_close = 0.5 * (yb_close + ya_close),
    spread    = ya_close - yb_close,
    eb_rate   = as.numeric(get(cfg$eb_col)),
    sp_rate   = as.numeric(get(cfg$sp_col))
  )]
  cat(sprintf("   Active pre-game quotes: %d (Dev=%d, Test=%d) | med spread=%.3f | vol_60m>0=%.1f%%\n",
              nrow(dat), sum(dat$split == "development"), sum(dat$split == "test"),
              median(dat$spread), 100 * mean(dat$vol_60m > 0)))

  # 5-fold date-blocked OOF CV on Dev + Full-Dev model on Locked Test
  dev_d <- dat[split == "development"]
  tst_d <- dat[split == "test"]
  f_base <- settle_val ~ qlogis(pmin(pmax(eb_rate, 0.01), 0.99)) + sp_rate + same_hand + is_home_bat + eb_pa_per_g
  f_phys <- settle_val ~ qlogis(pmin(pmax(eb_rate, 0.01), 0.99)) + sp_rate + same_hand + is_home_bat + eb_pa_per_g +
    air_density_kgm3 + wind_out_mph + temp_f + center_ft +
    intent_bat_speed_0k + intent_swing_len_0k + delta_swing_len_2k + delta_bat_speed_2k +
    attack_angle_eb + blast_rate_eb

  u_dev <- sort(unique(dev_d$game_date))
  f_map <- ceiling(seq_along(u_dev) * 5L / length(u_dev))
  dev_d[, cv_fold := f_map[match(game_date, u_dev)]]
  dev_d[, `:=`(p_base = NA_real_, p_phys = NA_real_)]
  for (k in 1:5) {
    tr_k <- dev_d[cv_fold != k]
    va_k <- dev_d[cv_fold == k]
    idx  <- which(dev_d$cv_fold == k)
    mb_k <- glm(f_base, data = tr_k, family = binomial())
    mp_k <- glm(f_phys, data = tr_k, family = binomial())
    dev_d[idx, `:=`(
      p_base = as.numeric(predict(mb_k, newdata = va_k, type = "response")),
      p_phys = as.numeric(predict(mp_k, newdata = va_k, type = "response"))
    )]
  }
  mb_full <- glm(f_base, data = dev_d, family = binomial())
  mp_full <- glm(f_phys, data = dev_d, family = binomial())
  tst_d[, `:=`(
    p_base = as.numeric(predict(mb_full, newdata = tst_d, type = "response")),
    p_phys = as.numeric(predict(mp_full, newdata = tst_d, type = "response"))
  )]

  # Print key physical & KB 2507_01238 z-stats
  cs <- summary(mp_full)$coefficients
  key_vars <- intersect(rownames(cs), c("air_density_kgm3", "wind_out_mph", "intent_bat_speed_0k",
                                        "delta_swing_len_2k", "attack_angle_eb", "blast_rate_eb"))
  cat("   Key Dev physical & KB 2507_01238 coefficients:\n")
  print(round(cs[key_vars, , drop = FALSE], 4))
  phys_coef_list[[ser]] <- data.table(series = ser, term = key_vars,
                                      est = cs[key_vars, 1], se = cs[key_vars, 2],
                                      z = cs[key_vars, 3], pval = cs[key_vars, 4])

  all_d <- rbind(dev_d[, !("cv_fold"), with = FALSE], tst_d)
  all_d[, `:=`(
    ll_base  = logloss_vec(settle_val, p_base),
    ll_phys  = logloss_vec(settle_val, p_phys),
    ll_mkt   = logloss_vec(settle_val, mid_close),
    edge     = p_phys - mid_close,
    abs_edge = abs(p_phys - mid_close),
    side     = fifelse(p_phys >= mid_close, "YES", "NO")
  )]

  for (sp_nm in c("development", "test")) {
    sub <- all_d[split == sp_nm]
    d_pb <- boot_date_mean(sub$game_date, (sub$ll_phys - sub$ll_base) * 1e4, N_BOOT)
    d_pm <- boot_date_mean(sub$game_date, (sub$ll_phys - sub$ll_mkt)  * 1e4, N_BOOT)
    skill_list[[length(skill_list) + 1L]] <- data.table(
      series = ser, split = sp_nm, n_quotes = nrow(sub),
      med_spread = median(sub$spread),
      base_rate = mean(sub$settle_val),
      ll_base = mean(sub$ll_base), ll_phys = mean(sub$ll_phys), ll_mkt = mean(sub$ll_mkt),
      d_phys_vs_base_bps = d_pb[["est"]], d_phys_vs_base_lo = d_pb[["lo"]], d_phys_vs_base_hi = d_pb[["hi"]],
      d_phys_vs_mkt_bps  = d_pm[["est"]], d_phys_vs_mkt_lo  = d_pm[["lo"]], d_phys_vs_mkt_hi  = d_pm[["hi"]]
    )

    # Taker execution sweep
    pols <- list(
      All_Quotes    = sub,
      Edge4c_Spr6c  = sub[abs_edge >= 0.04 & spread <= 0.06],
      Edge6c_Spr6c  = sub[abs_edge >= 0.06 & spread <= 0.06],
      Edge8c_Spr6c  = sub[abs_edge >= 0.08 & spread <= 0.06],
      Edge6c_NO     = sub[side == "NO"  & abs_edge >= 0.06 & spread <= 0.06],
      Edge6c_YES    = sub[side == "YES" & abs_edge >= 0.06 & spread <= 0.06],
      Edge6c_Vol60m = sub[vol_60m > 0   & abs_edge >= 0.06 & spread <= 0.06]
    )
    for (p_nm in names(pols)) {
      pdf <- pols[[p_nm]]
      if (nrow(pdf) < 15L) next
      for (sl in c(0L, 1L, 2L)) {
        if (p_nm != "Edge6c_Spr6c" && sl == 2L) next
        slip <- sl / 100.0
        ask_b <- ifelse(pdf$side == "YES", pdf$ya_close, 1.0 - pdf$yb_close)
        p_eff <- pmin(ask_b + slip, 0.99)
        fee   <- mlbr::kalshi_taker_fee(p_eff, multiplier = 0.5, contracts = 1L, round_up = TRUE)
        cost  <- p_eff + fee
        win   <- ifelse(pdf$side == "YES", pdf$settle_val, 1.0 - pdf$settle_val)
        pnl   <- win - cost
        b     <- boot_date_roi(pdf$game_date, pnl, cost, N_BOOT)
        exec_list[[length(exec_list) + 1L]] <- data.table(
          series = ser, split = sp_nm, policy = p_nm, slippage_cents = sl,
          n_trades = nrow(pdf), med_spread = median(pdf$spread),
          mean_cost = mean(cost), win_rate = mean(win),
          net_roi_pct = 100.0 * b[["est"]],
          ci_lo_pct   = 100.0 * b[["lo"]],
          ci_hi_pct   = 100.0 * b[["hi"]]
        )
      }
    }
  }
}

skill_dt <- rbindlist(skill_list)
exec_dt  <- rbindlist(exec_list)

cat("\n=== [4/5] MODEL CALIBRATION SKILL SUMMARY (ALL 3 SERIES) ===\n")
print(skill_dt[, .(series, split, n = n_quotes, med_spr = round(med_spread, 3),
                   ll_base = round(ll_base, 4), ll_phys = round(ll_phys, 4), ll_mkt = round(ll_mkt, 4),
                   d_base_bps = round(d_phys_vs_base_bps, 1), d_base_hi = round(d_phys_vs_base_hi, 1),
                   d_mkt_bps = round(d_phys_vs_mkt_bps, 1), d_mkt_lo = round(d_phys_vs_mkt_lo, 1))])

cat("\n=== PRIMARY TAKER POLICY (Edge6c_Spr6c) SUMMARY ===\n")
print(exec_dt[policy == "Edge6c_Spr6c" & slippage_cents %in% c(0L, 1L),
              .(series, split, slip = slippage_cents, n = n_trades,
                roi = round(net_roi_pct, 2), lo = round(ci_lo_pct, 2), hi = round(ci_hi_pct, 2))])

# Pre-Registered SPEC-48 Acceptance Criteria Check
tst_sk <- skill_dt[split == "test"]
n_ac1  <- sum(tst_sk$d_phys_vs_base_hi < 0, na.rm = TRUE)
ac1_pass <- isTRUE(n_ac1 >= 2L)
ac2_pass <- isTRUE(any(tst_sk$d_phys_vs_mkt_lo <= 0, na.rm = TRUE))

ac3_pass <- FALSE
for (ser in c("KXMLBHR", "KXMLBTB", "KXMLBHIT")) {
  t0 <- exec_dt[series == ser & split == "test" & policy == "Edge6c_Spr6c" & slippage_cents == 0L]
  t1 <- exec_dt[series == ser & split == "test" & policy == "Edge6c_Spr6c" & slippage_cents == 1L]
  d0 <- exec_dt[series == ser & split == "development" & policy == "Edge6c_Spr6c" & slippage_cents == 0L]
  if (nrow(t0) == 1L && nrow(t1) == 1L && nrow(d0) == 1L &&
      isTRUE(t0$ci_lo_pct > 0 && t1$net_roi_pct > 0 && d0$net_roi_pct > 0)) {
    ac3_pass <- TRUE
  }
}
overall_status <- if (ac1_pass && ac2_pass && ac3_pass) "ACCEPTED" else "REJECTED"
cat(sprintf("\n=== SPEC-48 VERDICT: AC1=%s (%d/3 series) | AC2=%s | AC3=%s => %s ===\n",
            ac1_pass, n_ac1, ac2_pass, ac3_pass, overall_status))

if (!is_smoke) {
  cat("-> [5/5] Writing Gold Parquets, 2 Dark Cyber 4-Asset Figures & logging EXP-048...\n")
  arrow::write_parquet(skill_dt, file.path(gold_dir, "kalshi_2026_batter_props_model_skill.parquet"))
  arrow::write_parquet(exec_dt,  file.path(gold_dir, "kalshi_2026_batter_props_execution_audit.parquet"))

  # Figure 1: Physics + KB 2507_01238 Calibration Lift (LogLoss bps vs Base)
  f1_df <- skill_dt[, .(series, split, d_phys_vs_base_bps, d_phys_vs_base_lo, d_phys_vs_base_hi, d_phys_vs_mkt_bps)]
  p1_gg <- ggplot(f1_df, aes(x = series, y = d_phys_vs_base_bps, fill = split)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8") +
    geom_col(position = position_dodge(width = 0.65), width = 0.55, alpha = 0.88) +
    geom_errorbar(aes(ymin = d_phys_vs_base_lo, ymax = d_phys_vs_base_hi),
                  position = position_dodge(width = 0.65), width = 0.2, color = "#f8fafc", linewidth = 0.6) +
    scale_fill_manual(values = c("development" = "#38bdf8", "test" = "#10b981")) +
    labs(
      title = "EXP-048: Open-Meteo Physics + KB 2507_01238 Bat-Tracking Calibration Lift",
      subtitle = "LogLoss Delta (bps) vs Batter_Base (negative = better) | 95% date-clustered block bootstrap CI",
      x = "2026 Kalshi Batter Prop Series", y = "LogLoss Delta vs Base (bps)", fill = "Split"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = "#0b0f19", color = NA),
      panel.background = element_rect(fill = "#0b0f19", color = NA),
      panel.grid.major = element_line(color = "#1e293b"),
      panel.grid.minor = element_blank(),
      text = element_text(color = "#e2e8f0"),
      axis.text = element_text(color = "#cbd5e1"),
      plot.title = element_text(face = "bold", color = "#f8fafc"),
      plot.subtitle = element_text(color = "#94a3b8"),
      legend.position = "top"
    )
  p1_ly <- plotly::plot_ly(f1_df, x = ~series, y = ~d_phys_vs_base_bps, color = ~split,
                           colors = c("#38bdf8", "#10b981"), type = "bar",
                           error_y = list(type = "data", symmetric = FALSE,
                                          array = ~(d_phys_vs_base_hi - d_phys_vs_base_bps),
                                          arrayminus = ~(d_phys_vs_base_bps - d_phys_vs_base_lo),
                                          color = "#f8fafc")) |>
    plotly::layout(
      barmode = "group",
      title = list(text = "EXP-048: Physics + Bat-Tracking Calibration Lift (bps vs Base)", font = list(color = "#f8fafc")),
      paper_bgcolor = "#0b0f19", plot_bgcolor = "#0b0f19",
      font = list(color = "#e2e8f0"),
      xaxis = list(title = "", gridcolor = "#1e293b"),
      yaxis = list(title = "LogLoss Delta (bps)", gridcolor = "#1e293b")
    )
  save_4asset_figure(p1_gg, p1_ly, f1_df, "fig48_01_batter_props_physics_battrack_skill", assets_dir)

  # Figure 2: Real-Tape Taker Net ROI Across Batter-Prop Policies (Locked Test, +0c)
  f2_df <- exec_dt[split == "test" & slippage_cents == 0L &
                     policy %in% c("All_Quotes", "Edge4c_Spr6c", "Edge6c_Spr6c", "Edge8c_Spr6c", "Edge6c_NO")]
  p2_gg <- ggplot(f2_df, aes(x = policy, y = net_roi_pct, fill = series)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8") +
    geom_col(position = position_dodge(width = 0.72), width = 0.65, alpha = 0.88) +
    geom_errorbar(aes(ymin = ci_lo_pct, ymax = ci_hi_pct),
                  position = position_dodge(width = 0.72), width = 0.22, color = "#f8fafc", linewidth = 0.6) +
    scale_fill_manual(values = c("KXMLBHR" = "#f43f5e", "KXMLBTB" = "#f59e0b", "KXMLBHIT" = "#38bdf8")) +
    labs(
      title = "EXP-048: 2026 Real-Tape Pre-Game Batter Props Taker Net ROI (Locked Test, +0c)",
      subtitle = "Exact 7% Kalshi taker fees | Error bars = 95% date-clustered block bootstrap CI",
      x = NULL, y = "Net ROI (%)", fill = "Series"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = "#0b0f19", color = NA),
      panel.background = element_rect(fill = "#0b0f19", color = NA),
      panel.grid.major = element_line(color = "#1e293b"),
      panel.grid.minor = element_blank(),
      text = element_text(color = "#e2e8f0"),
      axis.text = element_text(color = "#cbd5e1"),
      axis.text.x = element_text(angle = 12, hjust = 1),
      plot.title = element_text(face = "bold", color = "#f8fafc"),
      plot.subtitle = element_text(color = "#94a3b8"),
      legend.position = "top"
    )
  p2_ly <- plotly::plot_ly(f2_df, x = ~policy, y = ~net_roi_pct, color = ~series,
                           colors = c("#38bdf8", "#f43f5e", "#f59e0b"), type = "bar",
                           error_y = list(type = "data", symmetric = FALSE,
                                          array = ~(ci_hi_pct - net_roi_pct),
                                          arrayminus = ~(net_roi_pct - ci_lo_pct),
                                          color = "#f8fafc")) |>
    plotly::layout(
      barmode = "group",
      title = list(text = "EXP-048: 2026 Batter Props Pre-Game Taker Net ROI (Locked Test)", font = list(color = "#f8fafc")),
      paper_bgcolor = "#0b0f19", plot_bgcolor = "#0b0f19",
      font = list(color = "#e2e8f0"),
      xaxis = list(title = "", gridcolor = "#1e293b"),
      yaxis = list(title = "Net ROI (%)", gridcolor = "#1e293b")
    )
  save_4asset_figure(p2_gg, p2_ly, f2_df, "fig48_02_batter_props_real_tape_roi_and_spreads", assets_dir)

  hr_t <- skill_dt[series == "KXMLBHR" & split == "test"]
  tb_t <- skill_dt[series == "KXMLBTB" & split == "test"]
  ht_t <- skill_dt[series == "KXMLBHIT" & split == "test"]
  mlbr::lake_log_experiment(
    id = "EXP-048",
    title = "Open-Meteo Ballpark Weather Physics, KB 2507_01238 Bat-Tracking Count-Intent & Real-Tape 2026 Kalshi Batter Props Audit",
    tier = 5L,
    status = overall_status,
    summary = sprintf("Locked Test dLL(Phys_KB - Base): KXMLBHR %+.1fbps, KXMLBTB %+.1fbps, KXMLBHIT %+.1fbps (AC1=%s, AC2=%s, AC3=%s)",
                      hr_t$d_phys_vs_base_bps, tb_t$d_phys_vs_base_bps, ht_t$d_phys_vs_base_bps,
                      ac1_pass, ac2_pass, ac3_pass),
    metrics = list(
      hr_dll_vs_base_bps = hr_t$d_phys_vs_base_bps,
      tb_dll_vs_base_bps = tb_t$d_phys_vs_base_bps,
      hit_dll_vs_base_bps = ht_t$d_phys_vs_base_bps,
      hr_dll_vs_mkt_bps = hr_t$d_phys_vs_mkt_bps,
      tb_dll_vs_mkt_bps = tb_t$d_phys_vs_mkt_bps,
      hit_dll_vs_mkt_bps = ht_t$d_phys_vs_mkt_bps,
      ac1_series_passed = n_ac1
    ),
    features = c("air_density_kgm3", "wind_out_mph", "temp_f", "center_ft",
                 "intent_bat_speed_0k", "intent_swing_len_0k",
                 "delta_swing_len_2k", "delta_bat_speed_2k",
                 "attack_angle_eb", "blast_rate_eb"),
    artifacts = list(
      spec = "specs/48_kalshi_2026_batter_props_weather_and_battrack_intent.md",
      adr = "ADR-046",
      gold_skill = "data/gold/kalshi_2026_batter_props_model_skill.parquet",
      gold_exec = "data/gold/kalshi_2026_batter_props_execution_audit.parquet",
      fig1 = "site/assets/fig48_01_batter_props_physics_battrack_skill.png",
      fig2 = "site/assets/fig48_02_batter_props_real_tape_roi_and_spreads.png"
    ),
    sync_manifest = FALSE,
    lake = lake
  )
}
cat(sprintf("Done in %.1fs.\n", proc.time()[["elapsed"]] - t0_run))
