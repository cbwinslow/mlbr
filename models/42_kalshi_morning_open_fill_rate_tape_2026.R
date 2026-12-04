#!/usr/bin/env Rscript
# ==============================================================================
# EXP-042: Morning-Open (t0 - 12h) Passive Maker Fill-Rate & Adverse-Selection
#          1-Minute Tape Audit on 2026 Kalshi KXMLBKS Contracts
# Spec: specs/42_kalshi_morning_open_fill_rate_tape_2026.md (ADR-040)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(duckdb); library(arrow)
  library(data.table); library(dplyr); library(MASS)
  library(ggplot2); library(plotly); library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
if (!is_smoke && !"--full" %in% args) is_smoke <- TRUE
t0 <- proc.time()[["elapsed"]]

N0_PRIOR <- 500.0
N_BOOT   <- if (is_smoke) 300L else 1500L

clip_p <- function(p, eps = 1e-6) pmin(pmax(as.numeric(p), eps), 1.0 - eps)
norm_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^a-z0-9]", "", tolower(x))
}

boot_date_ci <- function(dates, val_vec, n_boot = 1500L, seed = 202642L) {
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

boot_roi_ci <- function(dates, pnl_vec, cost_vec, n_boot = 1500L, seed = 202642L) {
  if (length(pnl_vec) == 0L || sum(cost_vec) <= 0) return(c(roi = NA_real_, lo = NA_real_, hi = NA_real_))
  set.seed(seed)
  dt <- data.table(day = dates, pnl = pnl_vec, cost = cost_vec)
  by_d <- dt[, .(pnl = sum(pnl), cost = sum(cost)), by = day]
  nd <- nrow(by_d)
  if (nd < 5L) return(c(roi = sum(pnl_vec) / sum(cost_vec), lo = NA_real_, hi = NA_real_))
  idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
  boots <- colSums(matrix(by_d$pnl[idx], nrow = nd)) / colSums(matrix(by_d$cost[idx], nrow = nd))
  qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
  c(roi = sum(by_d$pnl) / sum(by_d$cost), lo = qs[1L], hi = qs[2L])
}

add_causal_leash_features <- function(starts_dt, daily_pit_dt) {
  s <- copy(starts_dt); s[, gdate := as.Date(game_date)]
  dp <- copy(daily_pit_dt); dp[, gdate := as.Date(gdate)]
  setorder(dp, season, sp_mlbam, gdate)
  dp[, prev_gdate := shift(gdate, 1L), by = .(season, sp_mlbam)]
  dp[, days_rest := as.integer(gdate - prev_gdate)]
  dp[, prev_pitches_ema := {
    n <- .N; out <- rep(88.0, n); w_sum <- 2.0; p_sum <- 176.0; decay <- 2^(-1 / 3)
    for (i in seq_len(n)) {
      out[i] <- p_sum / w_sum
      w_sum <- w_sum * decay + 1.0
      p_sum <- p_sum * decay + n_pitches[i]
    }
    out
  }, by = .(season, sp_mlbam)]
  s <- merge(s, dp[, .(season, sp_mlbam, gdate, days_rest, prev_pitches_ema)],
             by = c("season", "sp_mlbam", "gdate"), all.x = TRUE)
  s[is.na(prev_pitches_ema), prev_pitches_ema := 88.0]
  s[, `:=`(is_post_il = as.integer(!is.na(days_rest) & days_rest >= 14L),
           is_short_rest = as.integer(!is.na(days_rest) & days_rest <= 4L))]
  s
}

cat(sprintf("=== EXP-042: Morning-Open Passive Maker Fill-Rate & Adverse-Selection Tape Audit (%s) ===\n",
            if (is_smoke) "SMOKE" else "FULL"))
lake <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
models_dir <- file.path(lake, "models")
assets_dir <- file.path(lake, "site/assets")
dir.create(models_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(assets_dir, recursive = TRUE, showWarnings = FALSE)

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
q <- function(sql) DBI::dbGetQuery(con, sql)

# 1. Fit Strictly t0-12h Causal v4 K4_MorningOpen (2024-2025) & Score 2026 Starts
#    Zero same-day lineup (opp_lineup_k), starting catcher (cat_csaa_1k), or umpire (ump_k_eb) leakage.
cat("-> [1/5] Fitting strictly t0-12h causal v4 K4_MorningOpen (2024-2025) & scoring 2026 starts...\n")
daily_pit <- as.data.table(q("
  SELECT CAST(game_year AS INTEGER) AS season, CAST(pitcher AS INTEGER) AS sp_mlbam,
         CAST(game_date AS DATE) AS gdate, COUNT(*) AS n_pitches
  FROM v_statcast_features
  WHERE game_year IN (2024, 2025, 2026) AND game_type IN ('R', 'F', 'D', 'L', 'W')
  GROUP BY 1, 2, 3
"))

# Strictly causal (d < t) opponent team rolling K-rate from Statcast (2024-2026)
p_kp2425 <- file.path(proc_dir, "dynamic_statespace_negbin_kprops_2024_2025.parquet")
kp_tr <- as.data.table(q(sprintf("
  WITH daily_pit AS (
    SELECT CAST(game_year AS INTEGER) AS season, CAST(pitcher AS INTEGER) AS sp_mlbam,
           CAST(game_date AS DATE) AS gdate, COUNT(*) AS n_pitches,
           SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw,
           SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS n_so,
           SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
           ANY_VALUE(CASE WHEN inning_topbot = 'Top' THEN away_team ELSE home_team END) AS opp_team
    FROM v_statcast_features WHERE game_year IN (2024, 2025) AND game_type IN ('R', 'F', 'D', 'L', 'W')
    GROUP BY 1, 2, 3
  ),
  team_bat AS (
    SELECT CAST(game_year AS INTEGER) AS season,
           CASE WHEN inning_topbot = 'Top' THEN away_team ELSE home_team END AS bat_team,
           CAST(game_date AS DATE) AS gdate,
           SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS t_so,
           SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS t_pa
    FROM v_statcast_features WHERE game_year IN (2024, 2025) AND game_type IN ('R', 'F', 'D', 'L', 'W')
    GROUP BY 1, 2, 3
  ),
  starts_raw AS (
    SELECT CAST(season AS INTEGER) AS season, CAST(sp_mlbam AS INTEGER) AS sp_mlbam,
           game_id, CAST(game_date AS DATE) AS game_date, sp_bf, sp_actual_so,
           eb_bf_gs, prior_exp_so, sp_ivb_slot, pf_so
    FROM read_parquet('%s') WHERE season IN (2024, 2025)
  ),
  starts AS (
    SELECT s.*, p_opp.opp_team
    FROM starts_raw s
    LEFT JOIN daily_pit p_opp
      ON s.season = p_opp.season AND s.sp_mlbam = p_opp.sp_mlbam AND s.game_date = p_opp.gdate
  ),
  dk AS (
    SELECT s.season, s.game_id, s.sp_mlbam,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.game_date) / 180.0) * d.n_csw)     AS w_csw,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.game_date) / 180.0) * d.n_pitches) AS w_p,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.game_date) / 180.0) * d.n_so)      AS w_so,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.game_date) / 180.0) * d.n_pa)      AS w_pa,
           SUM(CASE WHEN DATEDIFF('day', d.gdate, s.game_date) <= 30 THEN d.n_csw ELSE 0 END)     AS csw30,
           SUM(CASE WHEN DATEDIFF('day', d.gdate, s.game_date) <= 30 THEN d.n_pitches ELSE 0 END) AS p30
    FROM starts s LEFT JOIN daily_pit d ON s.season = d.season AND s.sp_mlbam = d.sp_mlbam
      AND d.gdate < s.game_date AND DATEDIFF('day', d.gdate, s.game_date) BETWEEN 1 AND 180
    GROUP BY 1, 2, 3
  ),
  db AS (
    SELECT s.season, s.game_id, s.sp_mlbam, SUM(p.sp_bf) AS winf_bf, COUNT(p.sp_bf) AS winf_gs
    FROM starts s LEFT JOIN starts p ON s.season = p.season AND s.sp_mlbam = p.sp_mlbam
      AND p.game_date < s.game_date AND DATEDIFF('day', p.game_date, s.game_date) BETWEEN 1 AND 180
    GROUP BY 1, 2, 3
  ),
  dt AS (
    SELECT s.season, s.game_id, s.sp_mlbam,
           SUM(tb.t_so) AS opp_so_prior, SUM(tb.t_pa) AS opp_pa_prior
    FROM starts s LEFT JOIN team_bat tb ON s.season = tb.season AND s.opp_team = tb.bat_team
      AND tb.gdate < s.game_date
    GROUP BY 1, 2, 3
  )
  SELECT s.*,
         (COALESCE(k.w_csw, 0) + 150.0*0.290) / (COALESCE(k.w_p, 0)  + 150.0) AS dyn_csw,
         (COALESCE(k.w_so, 0)  +  60.0*0.224) / (COALESCE(k.w_pa, 0) +  60.0) AS dyn_k,
         (COALESCE(b.winf_bf, 0) + 4.0*s.eb_bf_gs) / (COALESCE(b.winf_gs, 0) + 4.0) AS dyn_bf,
         (COALESCE(k.csw30, 0) + 150.0*0.290) / (COALESCE(k.p30, 0) + 150.0) AS roll_csw_30d,
         (COALESCE(t.opp_so_prior, 0) + 200.0*0.224) / (COALESCE(t.opp_pa_prior, 0) + 200.0) AS opp_team_k_causal
  FROM starts s
  LEFT JOIN dk k ON s.season = k.season AND s.game_id = k.game_id AND s.sp_mlbam = k.sp_mlbam
  LEFT JOIN db b ON s.season = b.season AND s.game_id = b.game_id AND s.sp_mlbam = b.sp_mlbam
  LEFT JOIN dt t ON s.season = t.season AND s.game_id = t.game_id AND s.sp_mlbam = t.sp_mlbam
", p_kp2425)))
kp_tr <- add_causal_leash_features(kp_tr, daily_pit[season %in% c(2024L, 2025L)])
fit_k4 <- MASS::glm.nb(sp_actual_so ~ log(prior_exp_so) + log(dyn_bf) + opp_team_k_causal + sp_ivb_slot +
                         pf_so + dyn_csw + dyn_k +
                         log(prev_pitches_ema) + is_post_il + is_short_rest + roll_csw_30d, data = kp_tr)
mu_bar_2425 <- mean(kp_tr$sp_actual_so, na.rm = TRUE)
bar_l_2425  <- mean(log(pmax(kp_tr$prior_exp_so, 0.5)), na.rm = TRUE)

kp26 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_kprop_preds_2026.parquet")))
kp26[, `:=`(season = 2026L, game_date = as.Date(game_date),
            opp_team = fifelse(is_home_sp == 1L, away_team, home_team))]
# Drop post-t0-12h columns explicitly to make lookahead structurally impossible
kp26[, c("opp_lineup_k", "cat_csaa_1k", "ump_k_eb") := NULL]
duckdb::duckdb_register(con, "kp26_keys", kp26[, .(game_pk, sp_mlbam, game_date, opp_team)])
csw30_26 <- as.data.table(q("
  WITH dp AS (
    SELECT CAST(pitcher AS INTEGER) AS sp_mlbam, CAST(game_date AS DATE) AS gdate,
           COUNT(*) AS n_pitches, SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw
    FROM v_statcast_features WHERE game_year = 2026 AND game_type IN ('R', 'F', 'D', 'L', 'W') GROUP BY 1, 2
  ),
  tb AS (
    SELECT CASE WHEN inning_topbot = 'Top' THEN away_team ELSE home_team END AS bat_team,
           CAST(game_date AS DATE) AS gdate,
           SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS t_so,
           SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS t_pa
    FROM v_statcast_features WHERE game_year = 2026 AND game_type IN ('R', 'F', 'D', 'L', 'W') GROUP BY 1, 2
  ),
  k_csw AS (
    SELECT k.game_pk, k.sp_mlbam,
           (COALESCE(SUM(d.n_csw), 0) + 150.0*0.290) / (COALESCE(SUM(d.n_pitches), 0) + 150.0) AS roll_csw_30d
    FROM kp26_keys k LEFT JOIN dp d ON k.sp_mlbam = d.sp_mlbam
      AND d.gdate < k.game_date AND DATEDIFF('day', d.gdate, k.game_date) BETWEEN 1 AND 30
    GROUP BY 1, 2
  ),
  k_opp AS (
    SELECT k.game_pk, k.sp_mlbam,
           (COALESCE(SUM(tb.t_so), 0) + 200.0*0.224) / (COALESCE(SUM(tb.t_pa), 0) + 200.0) AS opp_team_k_causal
    FROM kp26_keys k LEFT JOIN tb ON k.opp_team = tb.bat_team AND tb.gdate < k.game_date
    GROUP BY 1, 2
  )
  SELECT c.game_pk, c.sp_mlbam, c.roll_csw_30d, o.opp_team_k_causal
  FROM k_csw c JOIN k_opp o ON c.game_pk = o.game_pk AND c.sp_mlbam = o.sp_mlbam
"))
kp26 <- merge(kp26, csw30_26, by = c("game_pk", "sp_mlbam"), all.x = TRUE)
kp26[is.na(roll_csw_30d), roll_csw_30d := 0.290]
kp26[is.na(opp_team_k_causal), opp_team_k_causal := 0.224]
kp26 <- add_causal_leash_features(kp26, daily_pit[season == 2026L])
so_2026 <- as.data.table(q("SELECT CAST(game_pk AS INTEGER) AS game_pk, CAST(pitcher AS INTEGER) AS sp_mlbam, SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS actual_so FROM v_statcast_features WHERE game_year = 2026 AND game_type IN ('R', 'F', 'D', 'L', 'W') GROUP BY 1, 2"))
kp26 <- merge(kp26, so_2026, by = c("game_pk", "sp_mlbam"), all.x = TRUE)
kp26[is.na(actual_so), actual_so := 0L]
kp26[, `:=`(mu_k4_raw = as.numeric(predict(fit_k4, newdata = kp26, type = "response")),
            is_opener = as.integer(dyn_bf < 18.0))]

dk26 <- kp26[, .(sy = sum(actual_so), sm = sum(mu_k4_raw)), by = game_date]
setorder(dk26, game_date)
dk26[, `:=`(cy = shift(cumsum(sy), 1L, fill = 0.0), cm = shift(cumsum(sm), 1L, fill = 0.0))]
dk26[, delta_t := log((cy + N0_PRIOR * mu_bar_2425) / (cm + N0_PRIOR * mu_bar_2425))]
kp26 <- merge(kp26, dk26[, .(game_date, delta_t)], by = "game_date", all.x = TRUE)
kp26[, `:=`(
  mu_k4_drift = mu_k4_raw * exp(delta_t),
  theta_v4    = pmin(pmax(exp(4.709 + 2.775 * (log(pmax(mu_k4_raw, 0.5)) - bar_l_2425) -
                              1.565 * is_opener - 0.959 * is_post_il), 5.0), 500.0)
)]

# 2. Pass 1: Extract Morning-Open (t0 - 12h) Snapshot & Select P2_Best_Single_Rung Orders
cat("-> [2/5] Extracting t0-12h opening orderbook snapshots & P2 candidate orders...\n")
gate <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_gate_2026.parquet")))
actual_fp <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/first_pitch-2026.parquet")))[
  , .(game_pk = as.integer(game_pk),
      actual_first_pitch = as.POSIXct(first_pitch_utc, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OSZ"))
]
gate <- merge(gate, actual_fp, by = "game_pk", all.x = TRUE)
gate[, lead_hours := as.numeric(difftime(actual_first_pitch, cutoff, units = "hours"))]
gate[status == "included" & !is.na(lead_hours) & lead_hours > 12.0, status := "postponed_over_12h"]

ks_g <- gate[series == "KXMLBKS" & status == "included"]
ks_g[, t0_ep := as.numeric(first_pitch)]
if (is_smoke) {
  ks_g <- rbind(ks_g[window == "development"][seq_len(min(.N, 1500L))],
                ks_g[window == "test"][seq_len(min(.N, 2500L))])
}

duckdb::duckdb_register(con, "ks_gate_reg", ks_g[, .(ticker, t0_ep)])
candle_dir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS")

open_12h <- as.data.table(q(sprintf("
  WITH raw_c AS (
    SELECT c.ticker,
           CAST(c.ts AS BIGINT) AS ts,
           TRY_CAST(coalesce(nullif(c.yes_bid_close_dollars, ''), c.yes_bid_close) AS DOUBLE) AS b,
           TRY_CAST(coalesce(nullif(c.yes_ask_close_dollars, ''), c.yes_ask_close) AS DOUBLE) AS a,
           g.t0_ep
    FROM read_parquet('%s/*.parquet') c
    JOIN ks_gate_reg g ON c.ticker = g.ticker
    WHERE CAST(c.ts AS BIGINT) BETWEEN g.t0_ep - 45000 AND g.t0_ep - 43200
  )
  SELECT ticker,
         MAX(ts) FILTER (WHERE b IS NOT NULL AND a IS NOT NULL) AS ts_entry,
         arg_max(b, ts) FILTER (WHERE b IS NOT NULL AND a IS NOT NULL) AS bid_12h,
         arg_max(a, ts) FILTER (WHERE b IS NOT NULL AND a IS NOT NULL) AS ask_12h
  FROM raw_c
  GROUP BY ticker
", candle_dir)))

hist_dir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market")
mk_meta <- as.data.table(q(sprintf("
  SELECT ticker, yes_sub_title, CAST(floor_strike AS DOUBLE) AS floor_strike,
         result, CAST(NULLIF(settlement_value_dollars, '') AS DOUBLE) AS settle_val
  FROM read_parquet('%s/series=KXMLBKS/*.parquet', hive_partitioning = true, union_by_name = true)
  WHERE event_ticker LIKE '%%-26%%'
", hist_dir)))
mk_meta[is.na(settle_val) & result == "yes", settle_val := 1.0]
mk_meta[is.na(settle_val) & result == "no",  settle_val := 0.0]

ks <- merge(ks_g[, .(ticker, game_pk, day = as.Date(day), window, t0_ep, bid_close_gate = bid, ask_close_gate = ask)],
            open_12h, by = "ticker", all.x = TRUE)
ks <- merge(ks, mk_meta, by = "ticker", all.x = TRUE)
ks[, `:=`(
  q_close = 0.5 * (bid_close_gate + ask_close_gate),
  strike_int = as.integer(floor(floor_strike)),
  name_key = norm_name(trimws(sub(":.*$", "", yes_sub_title)))
)]

fg_names <- as.data.table(q("SELECT CAST(xMLBAMID AS INTEGER) AS sp_mlbam, PlayerName AS full_name, MAX(CAST(Season AS INTEGER)) AS max_yr FROM v_fangraphs_pitch WHERE xMLBAMID IS NOT NULL AND CAST(Season AS INTEGER) >= 2018 GROUP BY 1, 2"))[, key := norm_name(full_name)][order(key, -max_yr)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 1L)]
cw_names <- as.data.table(q("SELECT CAST(key_mlbam AS INTEGER) AS sp_mlbam, TRIM(name_first || ' ' || name_last) AS full_name, COALESCE(mlb_played_last, 0) AS max_yr FROM v_chadwick_register WHERE key_mlbam IS NOT NULL AND (mlb_played_last >= 2018 OR mlb_played_last IS NULL)"))[, key := norm_name(full_name)][order(key, -max_yr)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 2L)]
sc_names <- as.data.table(q("SELECT DISTINCT CAST(pitcher AS INTEGER) AS sp_mlbam, player_name FROM v_statcast WHERE game_year = 2026 AND pitcher IS NOT NULL AND player_name IS NOT NULL"))
sc_names[, full_name := ifelse(grepl(",", player_name), paste(trimws(sub("^[^,]+,", "", player_name)), trimws(sub(",.*$", "", player_name))), player_name)]
sc_names <- sc_names[, key := norm_name(full_name)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 3L)]
p_lut <- rbindlist(list(fg_names, cw_names, sc_names))[order(name_key, prio)][!duplicated(name_key), .(name_key, sp_mlbam)]

ks <- merge(ks, p_lut, by = "name_key", all.x = TRUE)
ks <- merge(ks, kp26[, .(game_pk, sp_mlbam, mu_k4_drift, theta_v4)], by = c("game_pk", "sp_mlbam"), all.x = TRUE)
ks <- ks[!is.na(mu_k4_drift) & is.finite(strike_int) & is.finite(q_close) &
         is.finite(bid_12h) & is.finite(ask_12h) & ask_12h >= bid_12h & is.finite(settle_val)]
ks[, `:=`(q_12h = 0.5 * (bid_12h + ask_12h), sp_12h = ask_12h - bid_12h,
          p_k4 = pnbinom(strike_int, size = theta_v4, mu = mu_k4_drift, lower.tail = FALSE))]
ks <- ks[q_12h > 0.01 & q_12h < 0.99]

# Select identical P2_Best_Single_Rung (edge > 4c at t0-12h mid) candidate orders
ks[, `:=`(
  fee_mid_yes = mlbr::kalshi_maker_fee(q_12h, contracts = 1L, round_up = TRUE),
  fee_mid_no  = mlbr::kalshi_maker_fee(1 - q_12h, contracts = 1L, round_up = TRUE)
)]
ks[, `:=`(
  edge_yes = p_k4 - (q_12h + fee_mid_yes),
  edge_no  = (1 - p_k4) - ((1 - q_12h) + fee_mid_no)
)]
ks[, `:=`(best_side = fifelse(edge_yes >= edge_no, "YES", "NO"),
          best_edge = pmax(edge_yes, edge_no))]

ord <- copy(ks[best_edge > 0.04])
setorder(ord, window, game_pk, sp_mlbam, -best_edge)
ord <- ord[!duplicated(ord, by = c("window", "game_pk", "sp_mlbam"))]

# Compute exact integer-cent passive limit prices (strictly non-crossing at t0-12h)
ord[, `:=`(
  bid_c = pmin(pmax(as.integer(round(bid_12h * 100.0)), 1L), 99L),
  ask_c = pmin(pmax(as.integer(round(ask_12h * 100.0)), 1L), 99L),
  mid_c = pmin(pmax(as.integer(round(q_12h   * 100.0)), 1L), 99L)
)]
# For YES buy limit: passive cap is max(bid_c, ask_c - 1)
# For NO buy limit: equivalent YES sell limit S_yes_c = 100 - L_no_c, passive floor is min(ask_c, bid_c + 1)
ord[, `:=`(
  l1_c = fifelse(best_side == "YES", bid_c, 100L - ask_c),
  l2_c = fifelse(best_side == "YES",
                 pmax(bid_c, pmin(mid_c, ask_c - 1L)),
                 pmax(100L - ask_c, pmin(100L - mid_c, (100L - bid_c) - 1L))),
  l3_c = fifelse(best_side == "YES",
                 pmax(bid_c, pmin(mid_c + 1L, ask_c - 1L)),
                 pmax(100L - ask_c, pmin((100L - mid_c) + 1L, (100L - bid_c) - 1L))),
  l4_c = fifelse(best_side == "YES", ask_c, 100L - bid_c)
)]
# Resting YES-equivalent threshold for SQL fill check (buy YES <= L; sell YES >= 100 - L)
ord[, `:=`(
  s1_yes_c = fifelse(best_side == "YES", l1_c, 100L - l1_c),
  s2_yes_c = fifelse(best_side == "YES", l2_c, 100L - l2_c),
  s3_yes_c = fifelse(best_side == "YES", l3_c, 100L - l3_c)
)]
cat(sprintf("   Selected P2 candidate orders: Dev=%d, Test=%d (median t0-12h spread=%.1fc)\n",
            sum(ord$window == "development"), sum(ord$window == "test"),
            100.0 * median(ord[window == "test"]$sp_12h, na.rm = TRUE)))

# 3. Pass 2: Causal 1-Minute Tape Fill Simulation over (ts_entry, t0 - 30m]
cat("-> [3/5] Scanning 1-minute tape in (ts_entry, t0 - 30m] for STRICT & TOUCH fills...\n")
duckdb::duckdb_register(con, "ord_reg", ord[, .(ticker, ts_entry, t0_ep, best_side, s1_yes_c, s2_yes_c, s3_yes_c)])

fills <- as.data.table(q(sprintf("
  WITH tape AS (
    SELECT c.ticker,
           CAST(c.ts AS BIGINT) AS ts,
           CAST(ROUND(TRY_CAST(coalesce(nullif(c.yes_ask_low_dollars,  ''), c.yes_ask_low)  AS DOUBLE) * 100.0) AS INTEGER) AS ask_lo_c,
           CAST(ROUND(TRY_CAST(coalesce(nullif(c.yes_bid_high_dollars, ''), c.yes_bid_high) AS DOUBLE) * 100.0) AS INTEGER) AS bid_hi_c,
           CAST(ROUND(TRY_CAST(coalesce(nullif(c.price_low_dollars,    ''), c.price_low)    AS DOUBLE) * 100.0) AS INTEGER) AS px_lo_c,
           CAST(ROUND(TRY_CAST(coalesce(nullif(c.price_high_dollars,   ''), c.price_high)   AS DOUBLE) * 100.0) AS INTEGER) AS px_hi_c,
           o.ts_entry, o.best_side, o.s1_yes_c, o.s2_yes_c, o.s3_yes_c
    FROM read_parquet('%s/*.parquet') c
    JOIN ord_reg o ON c.ticker = o.ticker
    WHERE CAST(c.ts AS BIGINT) > o.ts_entry AND CAST(c.ts AS BIGINT) <= o.t0_ep - 1800
  )
  SELECT ticker,
    COUNT(*) AS n_candles_after,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s1_yes_c OR px_lo_c < s1_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s1_yes_c OR px_hi_c > s1_yes_c))) AS fill_ts_l1_strict,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s2_yes_c OR px_lo_c < s2_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s2_yes_c OR px_hi_c > s2_yes_c))) AS fill_ts_l2_strict,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s3_yes_c OR px_lo_c < s3_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s3_yes_c OR px_hi_c > s3_yes_c))) AS fill_ts_l3_strict,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s1_yes_c OR px_lo_c <= s1_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s1_yes_c OR px_hi_c >= s1_yes_c))) AS fill_ts_l1_touch,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s2_yes_c OR px_lo_c <= s2_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s2_yes_c OR px_hi_c >= s2_yes_c))) AS fill_ts_l2_touch,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s3_yes_c OR px_lo_c <= s3_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s3_yes_c OR px_hi_c >= s3_yes_c))) AS fill_ts_l3_touch
  FROM tape
  GROUP BY ticker
", candle_dir)))

ord <- merge(ord, fills, by = "ticker", all.x = TRUE)
ord[is.na(n_candles_after), n_candles_after := 0L]

# 4. Evaluate Fill Rates, Adverse Selection, CLV & Net ROI
cat("-> [4/5] Computing fill rates, adverse-selection gaps, CLV & filled-only Net ROI...\n")

eval_tier <- function(dt_win, win_label, regime_label, tier_id, limit_col, fill_ts_col, is_taker = FALSE) {
  d <- copy(dt_win)
  d[, L := get(limit_col) / 100.0]
  d[, fee := if (is_taker) mlbr::kalshi_taker_fee(L, contracts = 1L, round_up = TRUE)
             else          mlbr::kalshi_maker_fee(L, contracts = 1L, round_up = TRUE)]
  d[, `:=`(
    cost = L + fee,
    pay  = fifelse(best_side == "YES", settle_val, 1.0 - settle_val),
    # Execution-price CLV relative to closing midpoint q_close
    clv_exec_c = 100.0 * fifelse(best_side == "YES", q_close - L, (1.0 - q_close) - L),
    # Pure midpoint movement CLV (unconfounded by limit offset)
    clv_mid_c  = 100.0 * fifelse(best_side == "YES", q_close - q_12h, q_12h - q_close)
  )]
  d[, pnl := pay - cost]

  if (is_taker) {
    d[, `:=`(is_filled = 1L, ttf_min = 0.0)]
  } else {
    fts <- d[[fill_ts_col]]
    d[, `:=`(
      is_filled = as.integer(!is.na(fts)),
      ttf_min   = fifelse(!is.na(fts), (fts - ts_entry) / 60.0, NA_real_)
    )]
  }

  df_fill <- d[is_filled == 1L]
  df_unfl <- d[is_filled == 0L]

  ci_clv_all  <- boot_date_ci(d$day, d$clv_exec_c, n_boot = N_BOOT)
  ci_clv_fill <- boot_date_ci(df_fill$day, df_fill$clv_exec_c, n_boot = N_BOOT)
  ci_clv_unfl <- boot_date_ci(df_unfl$day, df_unfl$clv_exec_c, n_boot = N_BOOT)
  ci_roi_all  <- boot_roi_ci(d$day, d$pnl, d$cost, n_boot = N_BOOT)
  ci_roi_fill <- boot_roi_ci(df_fill$day, df_fill$pnl, df_fill$cost, n_boot = N_BOOT)

  mid_clv_fill <- if (nrow(df_fill) > 0L) mean(df_fill$clv_mid_c, na.rm = TRUE) else NA_real_
  mid_clv_unfl <- if (nrow(df_unfl) > 0L) mean(df_unfl$clv_mid_c, na.rm = TRUE) else NA_real_

  tibble(
    window = win_label,
    regime = regime_label,
    tier   = tier_id,
    is_passive = !is_taker,
    n_orders   = nrow(d),
    n_filled   = nrow(df_fill),
    fill_rate_pct = 100.0 * nrow(df_fill) / max(nrow(d), 1L),
    med_ttf_min   = if (nrow(df_fill) > 0L) median(df_fill$ttf_min, na.rm = TRUE) else NA_real_,
    avg_limit_c   = 100.0 * mean(d$L, na.rm = TRUE),
    avg_fee_c     = 100.0 * mean(d$fee, na.rm = TRUE),
    clv_notional_c = ci_clv_all["est"],
    clv_filled_c   = ci_clv_fill["est"],
    clv_filled_lo_c = ci_clv_fill["lo"],
    clv_filled_hi_c = ci_clv_fill["hi"],
    clv_unfilled_c  = ci_clv_unfl["est"],
    as_gap_exec_c   = ci_clv_fill["est"] - ci_clv_unfl["est"],
    as_gap_mid_c    = mid_clv_fill - mid_clv_unfl,
    roi_notional_pct    = 100.0 * ci_roi_all["roi"],
    roi_notional_lo_pct = 100.0 * ci_roi_all["lo"],
    roi_notional_hi_pct = 100.0 * ci_roi_all["hi"],
    roi_filled_pct      = 100.0 * ci_roi_fill["roi"],
    roi_filled_lo_pct   = 100.0 * ci_roi_fill["lo"],
    roi_filled_hi_pct   = 100.0 * ci_roi_fill["hi"],
    ev_per_order_c      = 100.0 * mean(d$is_filled * d$pnl, na.rm = TRUE)
  )
}

tiers_spec <- list(
  list(id = "L1_Maker_Bid",       col = "l1_c", s = "fill_ts_l1_strict", t = "fill_ts_l1_touch", taker = FALSE),
  list(id = "L2_Maker_Mid",       col = "l2_c", s = "fill_ts_l2_strict", t = "fill_ts_l2_touch", taker = FALSE),
  list(id = "L3_Maker_Improve1c", col = "l3_c", s = "fill_ts_l3_strict", t = "fill_ts_l3_touch", taker = FALSE),
  list(id = "L4_Taker_Ask",       col = "l4_c", s = NA_character_,       t = NA_character_,      taker = TRUE)
)

res_list <- list()
for (w in c("test", "development")) {
  dw <- ord[window == w]
  if (nrow(dw) < 20L) next
  for (rg in c("STRICT", "TOUCH")) {
    for (ts in tiers_spec) {
      fcol <- if (rg == "STRICT") ts$s else ts$t
      res_list[[length(res_list) + 1L]] <- eval_tier(dw, w, rg, ts$id, ts$col, fcol, is_taker = ts$taker)
    }
  }
}
res_tbl <- bind_rows(res_list)

cat("\n=== Locked 2026 TEST Window Results (STRICT vs TOUCH) ===\n")
print(
  res_tbl |>
    filter(window == "test") |>
    select(regime, tier, n_orders, fill_rate_pct, med_ttf_min, clv_filled_c, clv_unfilled_c,
           as_gap_mid_c, roi_notional_pct, roi_filled_pct, roi_filled_lo_pct, roi_filled_hi_pct),
  n = 20, width = 160
)

test_strict_passive <- res_tbl |> filter(window == "test", regime == "STRICT", is_passive)
ac1_pass <- any(test_strict_passive$fill_rate_pct >= 25.0 & test_strict_passive$clv_filled_lo_c > 0.0, na.rm = TRUE)
ac2_pass <- any(test_strict_passive$fill_rate_pct >= 25.0 & test_strict_passive$roi_filled_pct > 0.0, na.rm = TRUE)
ac3_pass <- any(test_strict_passive$fill_rate_pct >= 25.0 & test_strict_passive$roi_filled_lo_pct > 0.0 &
                test_strict_passive$clv_filled_lo_c > 1.0, na.rm = TRUE)

cat(sprintf("\n=== Pre-Registered Gates (EXP-042, Locked 2026 Test, STRICT Fills) ===\n"))
cat(sprintf("AC1 (Fill>=25%% & +CLV 95%% CI>0): %s\nAC2 (+Filled ROI point est):     %s\nAC3 (Live/Paper Ready 95%% CI>0): %s\n",
            ac1_pass, ac2_pass, ac3_pass))

if (is_smoke) {
  cat(sprintf("\nSMOKE PASS (%.1fs): EXP-042 1-minute tape fill simulator verified cleanly.\n",
              proc.time()[["elapsed"]] - t0))
  quit(save = "no", status = 0L)
}

# 5. Save Aggregate Gold Parquet, 4-Asset Dark Cyber Figures & Log EXP-042
cat("-> [5/5] Saving aggregate Gold Parquet, 4-asset Dark Cyber figures & logging EXP-042...\n")
gold_path <- file.path(proc_dir, "kalshi_2026_morning_open_fill_rate_audit.parquet")
arrow::write_parquet(res_tbl, gold_path)

tier_levels <- c("L1_Maker_Bid", "L2_Maker_Mid", "L3_Maker_Improve1c", "L4_Taker_Ask")
df_test <- res_tbl |>
  filter(window == "test") |>
  mutate(tier_f = factor(tier, levels = tier_levels))

# Figure 1: Fill Rate & Adverse Selection (Filled vs Unfilled CLV, BOTH STRICT & TOUCH)
df_f1 <- df_test |> mutate(regime_f = factor(regime, levels = c("STRICT", "TOUCH")))
df_f1_long <- bind_rows(
  df_f1 |> transmute(regime_f, tier_f, tier, fill_rate_pct, group = "Filled Orders CLV",   val = clv_filled_c),
  df_f1 |> filter(is_passive) |> transmute(regime_f, tier_f, tier, fill_rate_pct, group = "Unfilled Orders CLV", val = clv_unfilled_c)
)
y_top_f1 <- max(c(df_f1$clv_unfilled_c, df_f1$clv_filled_c), na.rm = TRUE)
y_bot_f1 <- min(c(0, df_f1$clv_filled_c, df_f1$clv_unfilled_c), na.rm = TRUE)
df_f1_lbl <- df_f1 |> mutate(y_lbl = y_top_f1 + 1.6)

p1 <- ggplot(df_f1_long, aes(x = tier_f, y = val, fill = group)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.6) +
  geom_col(position = position_dodge(width = 0.65), width = 0.58, alpha = 0.92) +
  geom_text(aes(label = sprintf("%+.2fc", val), vjust = ifelse(val >= 0, -0.45, 1.35)),
            position = position_dodge(width = 0.65), color = "#e2e8f0", size = 2.8) +
  geom_text(data = df_f1_lbl, aes(x = tier_f, y = y_lbl,
            label = sprintf("Fill: %.1f%%\n(TTF %.0fm)", fill_rate_pct, med_ttf_min)),
            inherit.aes = FALSE, color = "#38bdf8", size = 2.7, fontface = "bold") +
  facet_wrap(~regime_f, nrow = 1) +
  scale_fill_manual(values = c("Filled Orders CLV" = "#10b981", "Unfilled Orders CLV" = "#f59e0b")) +
  coord_cartesian(ylim = c(y_bot_f1 - 1.8, y_top_f1 + 3.4)) +
  labs(title = "EXP-042: Strict t0-12h Causal Fill Rate & Adverse Selection Gap (2026 Test)",
       subtitle = "STRICT (queue-cleared) vs. TOUCH (top-of-queue) 1-minute tape fills | Zero same-day lineup/catcher/umpire leakage",
       x = "Execution Tier (Identical P2_Best_Single_Rung Candidate Set)", y = "Execution CLV vs. Closing Mid (cents)", fill = NULL) +
  mlbr::theme_cyber() + theme(legend.position = "bottom", axis.text.x = element_text(angle = 18, hjust = 1))

mlbr::save_plot_assets(p1, "fig42_morning_open_fill_vs_adverse_selection", data = df_f1, width = 12.0, height = 5.8, dir = models_dir)
file.copy(file.path(models_dir, "fig42_morning_open_fill_vs_adverse_selection.png"),
          file.path(assets_dir, "fig42_morning_open_fill_vs_adverse_selection.png"), overwrite = TRUE)

df_f1_st <- df_f1 |> filter(regime == "STRICT")
df_f1_to <- df_f1 |> filter(regime == "TOUCH")
pl1 <- plotly::plot_ly() |>
  plotly::add_bars(data = df_f1_st, x = ~tier_f, y = ~clv_filled_c, name = "Filled CLV (STRICT)", marker = list(color = "#10b981"),
                   text = ~sprintf("%s (STRICT)<br>Fill: %.1f%% (%d/%d)<br>Filled CLV: %+.2fc [%+.2f, %+.2f]",
                                   tier, fill_rate_pct, n_filled, n_orders, clv_filled_c, clv_filled_lo_c, clv_filled_hi_c),
                   hoverinfo = "text") |>
  plotly::add_bars(data = df_f1_to, x = ~tier_f, y = ~clv_filled_c, name = "Filled CLV (TOUCH)", marker = list(color = "#38bdf8"),
                   text = ~sprintf("%s (TOUCH)<br>Fill: %.1f%% (%d/%d)<br>Filled CLV: %+.2fc [%+.2f, %+.2f]",
                                   tier, fill_rate_pct, n_filled, n_orders, clv_filled_c, clv_filled_lo_c, clv_filled_hi_c),
                   hoverinfo = "text") |>
  plotly::add_bars(data = df_f1_st |> filter(is_passive), x = ~tier_f, y = ~clv_unfilled_c, name = "Unfilled CLV (STRICT)", marker = list(color = "#f59e0b"),
                   text = ~sprintf("%s (STRICT Unfilled)<br>Unfilled CLV: %+.2fc<br>AS Gap (Mid): %+.2fc",
                                   tier, clv_unfilled_c, as_gap_mid_c),
                   hoverinfo = "text") |>
  plotly::layout(barmode = "group",
                 title = list(text = "EXP-042: Strict t0-12h Causal Fill Rate & Adverse Selection (STRICT vs TOUCH)", font = list(color = "#e2e8f0", size = 15)),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 xaxis = list(title = "Execution Tier", color = "#cbd5e1", gridcolor = "#1e293b"),
                 yaxis = list(title = "Execution CLV vs. Close (cents)", color = "#cbd5e1", gridcolor = "#1e293b"),
                 legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1")))
htmlwidgets::saveWidget(pl1, file.path(models_dir, "fig42_morning_open_fill_vs_adverse_selection.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "fig42_morning_open_fill_vs_adverse_selection.html"),
          file.path(assets_dir, "fig42_morning_open_fill_vs_adverse_selection.html"), overwrite = TRUE)
unlink(file.path(models_dir, "fig42_morning_open_fill_vs_adverse_selection_files"), recursive = TRUE)

# Figure 2: Notional 100%-Fill ROI vs Real-Tape Filled-Only Net ROI (STRICT + 95% Date-Bootstrap CI)
df_f2 <- bind_rows(
  df_f1_st |> transmute(tier_f, tier, series = "Notional 100%-Fill ROI", roi = roi_notional_pct, lo = roi_notional_lo_pct, hi = roi_notional_hi_pct),
  df_f1_st |> transmute(tier_f, tier, series = "Real-Tape Filled ROI (STRICT)", roi = roi_filled_pct, lo = roi_filled_lo_pct, hi = roi_filled_hi_pct)
)

p2 <- ggplot(df_f2, aes(x = tier_f, y = roi, color = series)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.6) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.22, linewidth = 0.9,
                position = position_dodge(width = 0.45)) +
  geom_point(size = 3.6, position = position_dodge(width = 0.45)) +
  geom_text(aes(y = hi, label = sprintf("%+.1f%%", roi)),
            vjust = -0.5, size = 3.0, position = position_dodge(width = 0.45), show.legend = FALSE) +
  scale_color_manual(values = c("Notional 100%-Fill ROI" = "#38bdf8", "Real-Tape Filled ROI (STRICT)" = "#10b981")) +
  coord_cartesian(ylim = c(min(df_f2$lo, na.rm = TRUE) - 4, max(df_f2$hi, na.rm = TRUE) + 6)) +
  labs(title = "EXP-042: Notional 100%-Fill vs. Real-Tape Filled-Only Net ROI (2026 Test)",
       subtitle = "Exact Kalshi Maker/Taker Fees | 95% Game-Date Block-Bootstrap CIs | STRICT Tape Fills",
       x = "Execution Tier", y = "Net ROI on Risked Capital (%)", color = NULL) +
  mlbr::theme_cyber() + theme(legend.position = "bottom")

mlbr::save_plot_assets(p2, "fig42_morning_open_filled_roi_vs_notional", data = df_f2, width = 10.8, height = 5.6, dir = models_dir)
file.copy(file.path(models_dir, "fig42_morning_open_filled_roi_vs_notional.png"),
          file.path(assets_dir, "fig42_morning_open_filled_roi_vs_notional.png"), overwrite = TRUE)

pl2 <- plotly::plot_ly(df_f1_st, x = ~tier_f) |>
  plotly::add_trace(y = ~roi_notional_pct, name = "Notional 100%-Fill ROI", type = "scatter", mode = "markers",
                    error_y = list(type = "data", symmetric = FALSE,
                                   array = ~(roi_notional_hi_pct - roi_notional_pct),
                                   arrayminus = ~(roi_notional_pct - roi_notional_lo_pct)),
                    marker = list(size = 10, color = "#38bdf8"),
                    text = ~sprintf("%s (Notional)<br>ROI: %+.2f%% [%+.2f%%, %+.2f%%]",
                                    tier, roi_notional_pct, roi_notional_lo_pct, roi_notional_hi_pct),
                    hoverinfo = "text") |>
  plotly::add_trace(y = ~roi_filled_pct, name = "Real-Tape Filled ROI (STRICT)", type = "scatter", mode = "markers",
                    error_y = list(type = "data", symmetric = FALSE,
                                   array = ~(roi_filled_hi_pct - roi_filled_pct),
                                   arrayminus = ~(roi_filled_pct - roi_filled_lo_pct)),
                    marker = list(size = 10, color = "#10b981"),
                    text = ~sprintf("%s (STRICT Filled, %.1f%% fill)<br>ROI: %+.2f%% [%+.2f%%, %+.2f%%]<br>EV/Order: %+.2fc",
                                    tier, fill_rate_pct, roi_filled_pct, roi_filled_lo_pct, roi_filled_hi_pct, ev_per_order_c),
                    hoverinfo = "text") |>
  plotly::layout(title = list(text = "EXP-042: Notional vs. Real-Tape Filled Net ROI (2026 Test)", font = list(color = "#e2e8f0", size = 15)),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 xaxis = list(title = "Execution Tier", color = "#cbd5e1", gridcolor = "#1e293b"),
                 yaxis = list(title = "Net ROI (%)", color = "#cbd5e1", gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
                 legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1")))
htmlwidgets::saveWidget(pl2, file.path(models_dir, "fig42_morning_open_filled_roi_vs_notional.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "fig42_morning_open_filled_roi_vs_notional.html"),
          file.path(assets_dir, "fig42_morning_open_filled_roi_vs_notional.html"), overwrite = TRUE)
unlink(file.path(models_dir, "fig42_morning_open_filled_roi_vs_notional_files"), recursive = TRUE)

best_p <- test_strict_passive |> arrange(desc(roi_filled_pct)) |> slice(1)
exp_status <- if (ac1_pass && ac2_pass && ac3_pass) "VALIDATED" else "REJECTED"

mlbr::lake_log_experiment(
  id = "EXP-042-KALSHI-MORNING-OPEN-FILL-RATE-TAPE-2026",
  title = "Morning-Open (t0-12h) Passive Maker Fill-Rate & Adverse-Selection 1-Minute Tape Audit (2026 KXMLBKS)",
  tier = 5L, status = exp_status,
  summary = sprintf(
    "Simulated causal 1-minute tape fills in (ts_entry, t0-30m] for %d locked 2026 Test KXMLBKS P2 orders posted at t0-12h. Best STRICT passive tier %s: %.1f%% fill rate, filled CLV %+.2fc [%+.2f, %+.2f], mid AS gap %+.2fc, filled Net ROI %+.2f%% [%+.2f%%, %+.2f%%]. AC1=%s, AC2=%s, AC3=%s.",
    best_p$n_orders, best_p$tier, best_p$fill_rate_pct,
    best_p$clv_filled_c, best_p$clv_filled_lo_c, best_p$clv_filled_hi_c,
    best_p$as_gap_mid_c, best_p$roi_filled_pct, best_p$roi_filled_lo_pct, best_p$roi_filled_hi_pct,
    ac1_pass, ac2_pass, ac3_pass
  ),
  hypotheses = c(
    "AC1: At least one passive tier (L1-L3) achieves STRICT fill rate >= 25% and filled CLV 95% CI lower bound > 0c.",
    "AC2: At least one passive tier (L1-L3) achieves STRICT filled-only Net ROI > 0%.",
    "AC3: At least one passive tier achieves STRICT filled Net ROI 95% CI > 0% AND filled CLV 95% CI > +1.0c."
  ),
  formulas = list(
    strict_fill_yes = "MIN(yes_ask_low) <= L_yes OR MIN(price_low) < L_yes for ts in (ts_entry, t0-30m]",
    strict_fill_no  = "MAX(yes_bid_high) >= (1 - L_no) OR MAX(price_high) > (1 - L_no) for ts in (ts_entry, t0-30m]",
    adverse_selection = "AS_gap_mid = mean(CLV_mid | filled) - mean(CLV_mid | unfilled)"
  ),
  features = c("bid_12h", "ask_12h", "yes_ask_low", "yes_bid_high", "price_low", "price_high", "p_k4"),
  metrics = list(
    best_passive_tier = best_p$tier,
    fill_rate_pct = round(best_p$fill_rate_pct, 2),
    clv_filled_c = round(best_p$clv_filled_c, 3),
    as_gap_mid_c = round(best_p$as_gap_mid_c, 3),
    roi_filled_pct = round(best_p$roi_filled_pct, 3),
    roi_filled_lo_pct = round(best_p$roi_filled_lo_pct, 3),
    roi_filled_hi_pct = round(best_p$roi_filled_hi_pct, 3),
    ac1_pass = ac1_pass, ac2_pass = ac2_pass, ac3_pass = ac3_pass
  ),
  artifacts = list(
    spec = "specs/42_kalshi_morning_open_fill_rate_tape_2026.md",
    script = "models/42_kalshi_morning_open_fill_rate_tape_2026.R",
    gold = "data/processed/kalshi_2026_morning_open_fill_rate_audit.parquet",
    study = "site/analyses/42_kalshi_morning_open_fill_rate_tape_2026.qmd",
    workbook = "workbooks/lab42_kalshi_morning_open_fill_rate_tape_2026_workbook.R"
  )
)

cat(sprintf("\nFULL PASS (%s, %.1fs): Saved Gold Parquet, 4-asset figures, and logged EXP-042.\n",
            exp_status, proc.time()[["elapsed"]] - t0))
