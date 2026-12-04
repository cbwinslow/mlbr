#!/usr/bin/env Rscript
# ==============================================================================
# EXP-043: Lineup-Surprise Repricing Latency & Post-Lineup (t0 - 3h / t0 - 2h)
#          1-Minute Tape Execution Audit on 2026 Kalshi KXMLBKS
# Spec: specs/43_kalshi_lineup_drop_repricing_audit_2026.md (ADR-041)
# Uses mlbr working tools: assert_pit_causal(), kalshi_passive_limits(), kalshi_clv_summary()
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

norm_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^a-z0-9]", "", tolower(x))
}

boot_date_mean <- function(dates, val_vec, n_boot = 1500L, seed = 202643L) {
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

cat(sprintf("=== EXP-043: Lineup-Surprise Repricing Latency & Post-Lineup Tape Audit (%s) ===\n",
            if (is_smoke) "SMOKE" else "FULL"))
lake       <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
models_dir <- file.path(lake, "models")
assets_dir <- file.path(lake, "site/assets")
con        <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
q <- function(sql) DBI::dbGetQuery(con, sql)

# 1. Fit Paired Strictly Causal Models: K4_PreLineup (t0-12h) vs K4_PostLineup (t0-3h, NO umpire)
cat("-> [1/5] Fitting K4_PreLineup (t0-12h) & K4_PostLineup (t0-3h, zero umpire) with PIT guards...\n")
feats_pre  <- c("prior_exp_so", "dyn_bf", "opp_team_k_causal", "sp_ivb_slot", "pf_so",
                "dyn_csw", "dyn_k", "prev_pitches_ema", "is_post_il", "is_short_rest", "roll_csw_30d")
feats_post <- c("prior_exp_so", "dyn_bf", "opp_lineup_k", "cat_csaa_1k", "sp_ivb_slot", "pf_so",
                "dyn_csw", "dyn_k", "prev_pitches_ema", "is_post_il", "is_short_rest", "roll_csw_30d")
mlbr::assert_pit_causal(feats_pre,  horizon_hours = 12.0)
mlbr::assert_pit_causal(feats_post, horizon_hours = 3.0)

daily_pit <- as.data.table(q("
  SELECT CAST(game_year AS INTEGER) AS season, CAST(pitcher AS INTEGER) AS sp_mlbam,
         CAST(game_date AS DATE) AS gdate, COUNT(*) AS n_pitches
  FROM v_statcast_features
  WHERE game_year IN (2024, 2025, 2026) AND game_type IN ('R', 'F', 'D', 'L', 'W')
  GROUP BY 1, 2, 3
"))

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
           eb_bf_gs, prior_exp_so, opp_lineup_k, cat_csaa_1k, sp_ivb_slot, pf_so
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

fit_pre  <- MASS::glm.nb(sp_actual_so ~ log(prior_exp_so) + log(dyn_bf) + opp_team_k_causal + sp_ivb_slot +
                           pf_so + dyn_csw + dyn_k + log(prev_pitches_ema) + is_post_il + is_short_rest + roll_csw_30d, data = kp_tr)
fit_post <- MASS::glm.nb(sp_actual_so ~ log(prior_exp_so) + log(dyn_bf) + opp_lineup_k + cat_csaa_1k + sp_ivb_slot +
                           pf_so + dyn_csw + dyn_k + log(prev_pitches_ema) + is_post_il + is_short_rest + roll_csw_30d, data = kp_tr)
mu_bar_2425 <- mean(kp_tr$sp_actual_so, na.rm = TRUE)
bar_l_2425  <- mean(log(pmax(kp_tr$prior_exp_so, 0.5)), na.rm = TRUE)

kp26 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_kprop_preds_2026.parquet")))
kp26[, `:=`(season = 2026L, game_date = as.Date(game_date),
            opp_team = fifelse(is_home_sp == 1L, away_team, home_team))]
kp26[, c("ump_k_eb", "umpire_id") := NULL]
duckdb::duckdb_register(con, "kp26_keys", kp26[, .(game_pk, sp_mlbam, game_date, opp_team)])
csw_opp_26 <- as.data.table(q("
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
kp26 <- merge(kp26, csw_opp_26, by = c("game_pk", "sp_mlbam"), all.x = TRUE)
kp26[is.na(roll_csw_30d), roll_csw_30d := 0.290]
kp26[is.na(opp_team_k_causal), opp_team_k_causal := 0.224]
kp26 <- add_causal_leash_features(kp26, daily_pit[season == 2026L])
so_2026 <- as.data.table(q("SELECT CAST(game_pk AS INTEGER) AS game_pk, CAST(pitcher AS INTEGER) AS sp_mlbam, SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS actual_so FROM v_statcast_features WHERE game_year = 2026 AND game_type IN ('R', 'F', 'D', 'L', 'W') GROUP BY 1, 2"))
kp26 <- merge(kp26, so_2026, by = c("game_pk", "sp_mlbam"), all.x = TRUE)
kp26[is.na(actual_so), actual_so := 0L]
kp26[, `:=`(
  mu_pre_raw  = as.numeric(predict(fit_pre,  newdata = kp26, type = "response")),
  mu_post_raw = as.numeric(predict(fit_post, newdata = kp26, type = "response")),
  is_opener   = as.integer(dyn_bf < 18.0)
)]
for (nm in c("pre", "post")) {
  col_raw <- paste0("mu_", nm, "_raw")
  dk <- kp26[, .(sy = sum(actual_so), sm = sum(get(col_raw))), by = game_date]
  setorder(dk, game_date)
  dk[, `:=`(cy = shift(cumsum(sy), 1L, fill = 0.0), cm = shift(cumsum(sm), 1L, fill = 0.0))]
  dk[, (paste0("delta_", nm)) := log((cy + N0_PRIOR * mu_bar_2425) / (cm + N0_PRIOR * mu_bar_2425))]
  kp26 <- merge(kp26, dk[, c("game_date", paste0("delta_", nm)), with = FALSE], by = "game_date", all.x = TRUE)
}
kp26[, `:=`(
  mu_pre   = mu_pre_raw  * exp(delta_pre),
  mu_post  = mu_post_raw * exp(delta_post),
  theta_v4 = pmin(pmax(exp(4.709 + 2.775 * (log(pmax(mu_post_raw, 0.5)) - bar_l_2425) -
                           1.565 * is_opener - 0.959 * is_post_il), 5.0), 500.0)
)]

# 2. Extract H04 (t0-4h), H03 (t0-3h), H02 (t0-2h) Snapshots in One DuckDB Scan
cat("-> [2/5] Extracting t0-4h, t0-3h, and t0-2h Kalshi KXMLBKS snapshots...\n")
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

snaps <- as.data.table(q(sprintf("
  WITH raw_c AS (
    SELECT c.ticker, CAST(c.ts AS BIGINT) AS ts,
           TRY_CAST(coalesce(nullif(c.yes_bid_close_dollars, ''), c.yes_bid_close) AS DOUBLE) AS b,
           TRY_CAST(coalesce(nullif(c.yes_ask_close_dollars, ''), c.yes_ask_close) AS DOUBLE) AS a,
           g.t0_ep
    FROM read_parquet('%s/*.parquet') c
    JOIN ks_gate_reg g ON c.ticker = g.ticker
    WHERE CAST(c.ts AS BIGINT) BETWEEN g.t0_ep - 16200 AND g.t0_ep - 1800
  )
  SELECT ticker,
    arg_max(b, ts) FILTER (WHERE ts BETWEEN t0_ep - 16200 AND t0_ep - 14400 AND b IS NOT NULL AND a IS NOT NULL) AS bid_4h,
    arg_max(a, ts) FILTER (WHERE ts BETWEEN t0_ep - 16200 AND t0_ep - 14400 AND b IS NOT NULL AND a IS NOT NULL) AS ask_4h,
    MAX(ts)        FILTER (WHERE ts BETWEEN t0_ep - 12600 AND t0_ep - 10800 AND b IS NOT NULL AND a IS NOT NULL) AS ts_3h,
    arg_max(b, ts) FILTER (WHERE ts BETWEEN t0_ep - 12600 AND t0_ep - 10800 AND b IS NOT NULL AND a IS NOT NULL) AS bid_3h,
    arg_max(a, ts) FILTER (WHERE ts BETWEEN t0_ep - 12600 AND t0_ep - 10800 AND b IS NOT NULL AND a IS NOT NULL) AS ask_3h,
    MAX(ts)        FILTER (WHERE ts BETWEEN t0_ep - 9000  AND t0_ep - 7200  AND b IS NOT NULL AND a IS NOT NULL) AS ts_2h,
    arg_max(b, ts) FILTER (WHERE ts BETWEEN t0_ep - 9000  AND t0_ep - 7200  AND b IS NOT NULL AND a IS NOT NULL) AS bid_2h,
    arg_max(a, ts) FILTER (WHERE ts BETWEEN t0_ep - 9000  AND t0_ep - 7200  AND b IS NOT NULL AND a IS NOT NULL) AS ask_2h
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

ks <- merge(ks_g[, .(ticker, game_pk, day = as.Date(day), window, t0_ep, bid_close = bid, ask_close = ask)],
            snaps, by = "ticker", all.x = TRUE)
ks <- merge(ks, mk_meta, by = "ticker", all.x = TRUE)
ks[, `:=`(q_close = 0.5 * (bid_close + ask_close),
          strike_int = as.integer(floor(floor_strike)),
          name_key = norm_name(trimws(sub(":.*$", "", yes_sub_title))))]

fg_names <- as.data.table(q("SELECT CAST(xMLBAMID AS INTEGER) AS sp_mlbam, PlayerName AS full_name, MAX(CAST(Season AS INTEGER)) AS max_yr FROM v_fangraphs_pitch WHERE xMLBAMID IS NOT NULL AND CAST(Season AS INTEGER) >= 2018 GROUP BY 1, 2"))[, key := norm_name(full_name)][order(key, -max_yr)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 1L)]
cw_names <- as.data.table(q("SELECT CAST(key_mlbam AS INTEGER) AS sp_mlbam, TRIM(name_first || ' ' || name_last) AS full_name, COALESCE(mlb_played_last, 0) AS max_yr FROM v_chadwick_register WHERE key_mlbam IS NOT NULL AND (mlb_played_last >= 2018 OR mlb_played_last IS NULL)"))[, key := norm_name(full_name)][order(key, -max_yr)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 2L)]
sc_names <- as.data.table(q("SELECT DISTINCT CAST(pitcher AS INTEGER) AS sp_mlbam, player_name FROM v_statcast WHERE game_year = 2026 AND pitcher IS NOT NULL AND player_name IS NOT NULL"))
sc_names[, full_name := ifelse(grepl(",", player_name), paste(trimws(sub("^[^,]+,", "", player_name)), trimws(sub(",.*$", "", player_name))), player_name)]
sc_names <- sc_names[, key := norm_name(full_name)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 3L)]
p_lut <- rbindlist(list(fg_names, cw_names, sc_names))[order(name_key, prio)][!duplicated(name_key), .(name_key, sp_mlbam)]

ks <- merge(ks, p_lut, by = "name_key", all.x = TRUE)
ks <- merge(ks, kp26[, .(game_pk, sp_mlbam, mu_pre, mu_post, theta_v4)], by = c("game_pk", "sp_mlbam"), all.x = TRUE)
ks <- ks[!is.na(mu_post) & is.finite(strike_int) & is.finite(q_close) & is.finite(settle_val)]
ks[, `:=`(
  p_pre  = pnbinom(strike_int, size = theta_v4, mu = mu_pre,  lower.tail = FALSE),
  p_post = pnbinom(strike_int, size = theta_v4, mu = mu_post, lower.tail = FALSE)
)]
ks[, dp_lineup_c := 100.0 * (p_post - p_pre)]

# 3. Repricing Latency Curve on High Lineup-Shock Contracts (|dp_lineup_c| >= 2.0c)
cat("-> [3/5] Measuring Kalshi KXMLBKS lineup-shock repricing latency (H04 -> H03 -> H02 -> Close)...\n")
lat_specs <- list(
  list(h = "H04 (t0 - 4h)", hrs = 4.0, b = "bid_4h", a = "ask_4h"),
  list(h = "H03 (t0 - 3h)", hrs = 3.0, b = "bid_3h", a = "ask_3h"),
  list(h = "H02 (t0 - 2h)", hrs = 2.0, b = "bid_2h", a = "ask_2h")
)
lat_rows <- lapply(lat_specs, function(ls) {
  d <- ks[window == "test" & abs(dp_lineup_c) >= 2.0 & is.finite(get(ls$b)) & is.finite(get(ls$a)) & get(ls$a) >= get(ls$b)]
  d[, q_h := 0.5 * (get(ls$b) + get(ls$a))]
  d <- d[q_h > 0.01 & q_h < 0.99]
  signed_lag <- sign(d$dp_lineup_c) * 100.0 * (d$q_close - d$q_h)
  ci <- boot_date_mean(d$day, signed_lag, n_boot = N_BOOT)
  tibble(
    horizon = ls$h, hours_pre = ls$hrs,
    n_contracts = nrow(d),
    mean_abs_shock_c = mean(abs(d$dp_lineup_c)),
    med_spread_c = 100.0 * median(d[[ls$a]] - d[[ls$b]]),
    repricing_lag_c = ci["est"], lag_lo_c = ci["lo"], lag_hi_c = ci["hi"]
  )
})
lat_tbl <- bind_rows(lat_rows)
print(lat_tbl, width = 140)

# 4. Post-Lineup 1-Minute Tape Fill Simulation at H03 (t0-3h) and H02 (t0-2h)
cat("-> [4/5] Running causal 1-minute tape fill simulation at H03 (t0-3h) & H02 (t0-2h)...\n")
run_horizon_exec <- function(h_label, ts_col, bid_col, ask_col) {
  d <- copy(ks[window == "test" & is.finite(get(bid_col)) & is.finite(get(ask_col)) &
               get(ask_col) >= get(bid_col) & !is.na(get(ts_col))])
  d[, `:=`(ts_entry = get(ts_col), bid_h = get(bid_col), ask_h = get(ask_col))]
  d[, q_h := 0.5 * (bid_h + ask_h)]
  d <- d[q_h > 0.01 & q_h < 0.99 & bid_h >= 0.01 & ask_h <= 0.99]

  d[, `:=`(
    fee_yes = mlbr::kalshi_maker_fee(q_h, contracts = 1L, round_up = TRUE),
    fee_no  = mlbr::kalshi_maker_fee(1 - q_h, contracts = 1L, round_up = TRUE)
  )]
  d[, `:=`(
    edge_yes = p_post - (q_h + fee_yes),
    edge_no  = (1 - p_post) - ((1 - q_h) + fee_no)
  )]
  d[, `:=`(best_side = fifelse(edge_yes >= edge_no, "YES", "NO"),
           best_edge = pmax(edge_yes, edge_no))]

  ord <- copy(d[best_edge > 0.04])
  setorder(ord, game_pk, sp_mlbam, -best_edge)
  ord <- ord[!duplicated(ord, by = c("game_pk", "sp_mlbam"))]

  lims <- mlbr::kalshi_passive_limits(ord$bid_h, ord$ask_h, ord$best_side)
  ord <- cbind(ord, lims)

  duckdb::duckdb_register(con, "ord_h_reg", ord[, .(ticker, ts_entry, t0_ep, best_side, s1_yes_c, s2_yes_c, s3_yes_c)], overwrite = TRUE)
  fills <- as.data.table(q(sprintf("
    WITH tape AS (
      SELECT c.ticker, CAST(c.ts AS BIGINT) AS ts,
             CAST(ROUND(TRY_CAST(coalesce(nullif(c.yes_ask_low_dollars,  ''), c.yes_ask_low)  AS DOUBLE) * 100.0) AS INTEGER) AS ask_lo_c,
             CAST(ROUND(TRY_CAST(coalesce(nullif(c.yes_bid_high_dollars, ''), c.yes_bid_high) AS DOUBLE) * 100.0) AS INTEGER) AS bid_hi_c,
             CAST(ROUND(TRY_CAST(coalesce(nullif(c.price_low_dollars,    ''), c.price_low)    AS DOUBLE) * 100.0) AS INTEGER) AS px_lo_c,
             CAST(ROUND(TRY_CAST(coalesce(nullif(c.price_high_dollars,   ''), c.price_high)   AS DOUBLE) * 100.0) AS INTEGER) AS px_hi_c,
             o.ts_entry, o.best_side, o.s1_yes_c, o.s2_yes_c, o.s3_yes_c
      FROM read_parquet('%s/*.parquet') c
      JOIN ord_h_reg o ON c.ticker = o.ticker
      WHERE CAST(c.ts AS BIGINT) > o.ts_entry AND CAST(c.ts AS BIGINT) <= o.t0_ep - 1800
    )
    SELECT ticker,
      MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s1_yes_c OR px_lo_c < s1_yes_c))
                         OR (best_side = 'NO'  AND (bid_hi_c >= s1_yes_c OR px_hi_c > s1_yes_c))) AS f_l1_strict,
      MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s2_yes_c OR px_lo_c < s2_yes_c))
                         OR (best_side = 'NO'  AND (bid_hi_c >= s2_yes_c OR px_hi_c > s2_yes_c))) AS f_l2_strict,
      MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s3_yes_c OR px_lo_c < s3_yes_c))
                         OR (best_side = 'NO'  AND (bid_hi_c >= s3_yes_c OR px_hi_c > s3_yes_c))) AS f_l3_strict,
      MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s1_yes_c OR px_lo_c <= s1_yes_c))
                         OR (best_side = 'NO'  AND (bid_hi_c >= s1_yes_c OR px_hi_c >= s1_yes_c))) AS f_l1_touch,
      MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s2_yes_c OR px_lo_c <= s2_yes_c))
                         OR (best_side = 'NO'  AND (bid_hi_c >= s2_yes_c OR px_hi_c >= s2_yes_c))) AS f_l2_touch,
      MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s3_yes_c OR px_lo_c <= s3_yes_c))
                         OR (best_side = 'NO'  AND (bid_hi_c >= s3_yes_c OR px_hi_c >= s3_yes_c))) AS f_l3_touch
    FROM tape
    GROUP BY ticker
  ", candle_dir)))
  ord <- merge(ord, fills, by = "ticker", all.x = TRUE)

  subsets <- list(
    list(nm = "All_P2",       dt = ord),
    list(nm = "HighShock_P2", dt = ord[abs(dp_lineup_c) >= 2.0])
  )
  tiers <- list(
    list(id = "L1_Maker_Bid",       lcol = "l1", s = "f_l1_strict", t = "f_l1_touch", taker = FALSE),
    list(id = "L2_Maker_Mid",       lcol = "l2", s = "f_l2_strict", t = "f_l2_touch", taker = FALSE),
    list(id = "L3_Maker_Improve1c", lcol = "l3", s = "f_l3_strict", t = "f_l3_touch", taker = FALSE),
    list(id = "L4_Taker_Ask",       lcol = "l4", s = NA_character_, t = NA_character_, taker = TRUE)
  )

  out <- list()
  for (sb in subsets) {
    if (nrow(sb$dt) < 20L) next
    for (rg in c("STRICT", "TOUCH")) {
      for (tr in tiers) {
        filled_v <- if (tr$taker) rep(TRUE, nrow(sb$dt)) else !is.na(sb$dt[[if (rg == "STRICT") tr$s else tr$t]])
        s_df <- mlbr::kalshi_clv_summary(
          side = sb$dt$best_side, limit_price = sb$dt[[tr$lcol]],
          q_entry = sb$dt$q_h, q_close = sb$dt$q_close,
          settle_val = sb$dt$settle_val, game_date = sb$dt$day,
          filled = filled_v, is_taker = tr$taker, n_boot = N_BOOT, seed = 202643L
        )
        out[[length(out) + 1L]] <- bind_cols(
          tibble(horizon = h_label, subset = sb$nm, regime = rg, tier = tr$id),
          as_tibble(s_df)
        )
      }
    }
  }
  bind_rows(out)
}

exec_tbl <- bind_rows(
  run_horizon_exec("H03 (t0 - 3h)", "ts_3h", "bid_3h", "ask_3h"),
  run_horizon_exec("H02 (t0 - 2h)", "ts_2h", "bid_2h", "ask_2h")
)

cat("\n=== Locked 2026 TEST Post-Lineup Execution Results (STRICT) ===\n")
print(
  exec_tbl |>
    filter(regime == "STRICT") |>
    select(horizon, subset, tier, n_orders, fill_rate_pct, clv_filled_c, clv_filled_lo_c,
           as_gap_mid_c, roi_filled_pct, roi_filled_lo_pct, roi_filled_hi_pct),
  n = 20, width = 160
)

ac1_pass <- any(lat_tbl$hours_pre <= 3.0 & lat_tbl$lag_lo_c > 0.0, na.rm = TRUE)
st_exec  <- exec_tbl |> filter(regime == "STRICT", fill_rate_pct >= 25.0)
ac2_pass <- any(st_exec$clv_filled_lo_c > 0.0 & st_exec$roi_filled_pct > 0.0, na.rm = TRUE)
ac3_pass <- any(st_exec$clv_filled_lo_c > 1.0 & st_exec$roi_filled_lo_pct > 0.0, na.rm = TRUE)

cat(sprintf("\n=== Pre-Registered Gates (EXP-043, Locked 2026 Test, STRICT Fills) ===\n"))
cat(sprintf("AC1 (Repricing Lag > 0c at H03/H02): %s\nAC2 (+Filled CLV & +ROI):            %s\nAC3 (Live/Paper Ready 95%% CI > 0):   %s\n",
            ac1_pass, ac2_pass, ac3_pass))

if (is_smoke) {
  cat(sprintf("\nSMOKE PASS (%.1fs): EXP-043 lineup-drop latency & tape audit verified cleanly.\n",
              proc.time()[["elapsed"]] - t0))
  quit(save = "no", status = 0L)
}

# 5. Save Gold Parquets, 4-Asset Dark Cyber Figures & Log EXP-043
cat("-> [5/5] Saving Gold Parquets, 4-asset figures & logging EXP-043...\n")
arrow::write_parquet(lat_tbl,  file.path(proc_dir, "kalshi_2026_lineup_repricing_latency.parquet"))
arrow::write_parquet(exec_tbl, file.path(proc_dir, "kalshi_2026_postlineup_execution_audit.parquet"))

df_lat <- lat_tbl |> mutate(h_f = factor(horizon, levels = horizon))
p1 <- ggplot(df_lat, aes(x = h_f, y = repricing_lag_c)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.6) +
  geom_errorbar(aes(ymin = lag_lo_c, ymax = lag_hi_c), width = 0.2, color = "#38bdf8", linewidth = 0.9) +
  geom_point(size = 3.8, color = "#10b981") +
  geom_text(aes(y = lag_hi_c, label = sprintf("%+.2fc\n(n=%d, sp=%.1fc)", repricing_lag_c, n_contracts, med_spread_c)),
            vjust = -0.35, color = "#e2e8f0", size = 3.0) +
  coord_cartesian(ylim = c(min(c(0, df_lat$lag_lo_c)) - 0.5, max(df_lat$lag_hi_c) + 0.9)) +
  labs(title = "EXP-043: Kalshi KXMLBKS Lineup-Surprise Repricing Latency (2026 Test)",
       subtitle = "High-Shock Contracts (|dp_lineup| >= 2.0c) | Signed remaining move to close: sign(dp_lineup) * (q_close - q_h)",
       x = "Pre-Game Horizon", y = "Unpriced Lineup-Shock Lag to Close (cents)") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p1, "fig43_lineup_shock_repricing_curve", data = df_lat, width = 10.4, height = 5.4, dir = models_dir)
file.copy(file.path(models_dir, "fig43_lineup_shock_repricing_curve.png"),
          file.path(assets_dir, "fig43_lineup_shock_repricing_curve.png"), overwrite = TRUE)

pl1 <- plotly::plot_ly(df_lat, x = ~h_f, y = ~repricing_lag_c, type = "scatter", mode = "lines+markers",
                       error_y = list(type = "data", symmetric = FALSE,
                                      array = ~(lag_hi_c - repricing_lag_c), arrayminus = ~(repricing_lag_c - lag_lo_c)),
                       line = list(color = "#38bdf8", width = 2.5), marker = list(size = 10, color = "#10b981"),
                       text = ~sprintf("%s<br>n=%d contracts<br>Lag: %+.2fc [%+.2f, %+.2f]<br>Med Spread: %.1fc",
                                       horizon, n_contracts, repricing_lag_c, lag_lo_c, lag_hi_c, med_spread_c),
                       hoverinfo = "text") |>
  plotly::layout(title = list(text = "EXP-043: Lineup-Shock Repricing Latency Curve (2026 Test)", font = list(color = "#e2e8f0", size = 15)),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 xaxis = list(title = "Pre-Game Horizon", color = "#cbd5e1", gridcolor = "#1e293b"),
                 yaxis = list(title = "Unpriced Move to Close (cents)", color = "#cbd5e1", gridcolor = "#1e293b", zerolinecolor = "#f43f5e"))
htmlwidgets::saveWidget(pl1, file.path(models_dir, "fig43_lineup_shock_repricing_curve.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "fig43_lineup_shock_repricing_curve.html"),
          file.path(assets_dir, "fig43_lineup_shock_repricing_curve.html"), overwrite = TRUE)
unlink(file.path(models_dir, "fig43_lineup_shock_repricing_curve_files"), recursive = TRUE)

tier_levels <- c("L1_Maker_Bid", "L2_Maker_Mid", "L3_Maker_Improve1c", "L4_Taker_Ask")
df_f2 <- exec_tbl |> filter(regime == "STRICT") |> mutate(tier_f = factor(tier, levels = tier_levels))

p2 <- ggplot(df_f2, aes(x = tier_f, y = roi_filled_pct, color = subset)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.6) +
  geom_errorbar(aes(ymin = roi_filled_lo_pct, ymax = roi_filled_hi_pct), width = 0.22, linewidth = 0.85,
                position = position_dodge(width = 0.45)) +
  geom_point(size = 3.2, position = position_dodge(width = 0.45)) +
  geom_text(aes(y = roi_filled_hi_pct, label = sprintf("%+.1f%%\n(%.0f%%)", roi_filled_pct, fill_rate_pct)),
            vjust = -0.3, size = 2.7, position = position_dodge(width = 0.45), show.legend = FALSE) +
  facet_wrap(~horizon, nrow = 1) +
  scale_color_manual(values = c("All_P2" = "#38bdf8", "HighShock_P2" = "#10b981")) +
  coord_cartesian(ylim = c(min(df_f2$roi_filled_lo_pct, na.rm = TRUE) - 4, max(df_f2$roi_filled_hi_pct, na.rm = TRUE) + 8)) +
  labs(title = "EXP-043: Post-Lineup (t0-3h & t0-2h) STRICT Filled-Only Net ROI (2026 Test)",
       subtitle = "Zero umpire lookahead (assert_pit_causal 3h) | 95% Date-Bootstrap CIs | Labels show ROI & Fill %",
       x = "Execution Tier", y = "STRICT Filled-Only Net ROI (%)", color = "Order Filter") +
  mlbr::theme_cyber() + theme(legend.position = "bottom", axis.text.x = element_text(angle = 18, hjust = 1))

mlbr::save_plot_assets(p2, "fig43_postlineup_strict_filled_roi", data = df_f2, width = 12.0, height = 5.8, dir = models_dir)
file.copy(file.path(models_dir, "fig43_postlineup_strict_filled_roi.png"),
          file.path(assets_dir, "fig43_postlineup_strict_filled_roi.png"), overwrite = TRUE)

pl2 <- plotly::plot_ly(df_f2, x = ~paste(horizon, tier, sep = " | "), y = ~roi_filled_pct, color = ~subset,
                       colors = c("#38bdf8", "#10b981"), type = "scatter", mode = "markers",
                       error_y = list(type = "data", symmetric = FALSE,
                                      array = ~(roi_filled_hi_pct - roi_filled_pct),
                                      arrayminus = ~(roi_filled_pct - roi_filled_lo_pct)),
                       marker = list(size = 9),
                       text = ~sprintf("%s | %s | %s<br>n=%d (Fill %.1f%%)<br>Filled CLV: %+.2fc [%+.2f, %+.2f]<br>Filled ROI: %+.2f%% [%+.2f%%, %+.2f%%]",
                                       horizon, subset, tier, n_orders, fill_rate_pct, clv_filled_c, clv_filled_lo_c, clv_filled_hi_c,
                                       roi_filled_pct, roi_filled_lo_pct, roi_filled_hi_pct),
                       hoverinfo = "text") |>
  plotly::layout(title = list(text = "EXP-043: Post-Lineup STRICT Filled Net ROI (2026 Test)", font = list(color = "#e2e8f0", size = 15)),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 xaxis = list(title = "Horizon | Tier", color = "#cbd5e1", gridcolor = "#1e293b"),
                 yaxis = list(title = "STRICT Filled Net ROI (%)", color = "#cbd5e1", gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
                 legend = list(orientation = "h", y = -0.25, font = list(color = "#cbd5e1")))
htmlwidgets::saveWidget(pl2, file.path(models_dir, "fig43_postlineup_strict_filled_roi.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "fig43_postlineup_strict_filled_roi.html"),
          file.path(assets_dir, "fig43_postlineup_strict_filled_roi.html"), overwrite = TRUE)
unlink(file.path(models_dir, "fig43_postlineup_strict_filled_roi_files"), recursive = TRUE)

best_r <- st_exec |> arrange(desc(roi_filled_pct)) |> slice(1)
exp_status <- if (ac1_pass && ac2_pass && ac3_pass) "VALIDATED" else "REJECTED"

mlbr::lake_log_experiment(
  id = "EXP-043-KALSHI-LINEUP-DROP-REPRICING-AUDIT-2026",
  title = "Lineup-Surprise Repricing Latency & Post-Lineup (t0-3h / t0-2h) 1-Minute Tape Execution Audit (2026 KXMLBKS)",
  tier = 5L, status = exp_status,
  summary = sprintf(
    "Audited Kalshi KXMLBKS lineup-shock repricing latency (H04->H03->H02) and strictly post-lineup (zero umpire) 1-minute tape execution. H03 lag=%+.2fc, H02 lag=%+.2fc; best STRICT tier %s %s %s: %.1f%% fill, filled CLV %+.2fc [%+.2f, %+.2f], filled Net ROI %+.2f%% [%+.2f%%, %+.2f%%]. AC1=%s, AC2=%s, AC3=%s.",
    lat_tbl$repricing_lag_c[2], lat_tbl$repricing_lag_c[3],
    best_r$horizon, best_r$subset, best_r$tier, best_r$fill_rate_pct,
    best_r$clv_filled_c, best_r$clv_filled_lo_c, best_r$clv_filled_hi_c,
    best_r$roi_filled_pct, best_r$roi_filled_lo_pct, best_r$roi_filled_hi_pct,
    ac1_pass, ac2_pass, ac3_pass
  ),
  hypotheses = c(
    "AC1: High lineup-shock contracts (|dp_lineup| >= 2.0c) exhibit positive repricing lag at H03 or H02.",
    "AC2: At least one STRICT tier (fill >= 25%) at H03 or H02 achieves positive filled CLV (95% CI > 0) and positive filled Net ROI.",
    "AC3: At least one STRICT tier achieves 95% CI filled Net ROI > 0% and filled CLV > +1.0c."
  ),
  formulas = list(
    dp_lineup = "100 * (p_postlineup - p_prelineup) with assert_pit_causal(3.0) excluding umpire",
    repricing_lag = "sign(dp_lineup) * 100 * (q_close - q_h)"
  ),
  features = c("opp_lineup_k", "cat_csaa_1k", "opp_team_k_causal", "bid_3h", "ask_3h", "bid_2h", "ask_2h"),
  metrics = list(
    h04_lag_c = round(lat_tbl$repricing_lag_c[1], 3),
    h03_lag_c = round(lat_tbl$repricing_lag_c[2], 3),
    h02_lag_c = round(lat_tbl$repricing_lag_c[3], 3),
    best_tier = paste(best_r$horizon, best_r$subset, best_r$tier, sep = " | "),
    best_roi_filled_pct = round(best_r$roi_filled_pct, 3),
    best_clv_filled_c = round(best_r$clv_filled_c, 3),
    ac1_pass = ac1_pass, ac2_pass = ac2_pass, ac3_pass = ac3_pass
  ),
  artifacts = list(
    spec = "specs/43_kalshi_lineup_drop_repricing_audit_2026.md",
    script = "models/43_kalshi_lineup_drop_repricing_audit_2026.R",
    gold_latency = "data/processed/kalshi_2026_lineup_repricing_latency.parquet",
    gold_exec = "data/processed/kalshi_2026_postlineup_execution_audit.parquet",
    study = "site/analyses/43_kalshi_lineup_drop_repricing_audit_2026.qmd",
    workbook = "workbooks/lab43_kalshi_lineup_drop_repricing_audit_2026_workbook.R"
  )
)
cat(sprintf("\nFULL PASS (%s, %.1fs): Saved Gold Parquets, 4-asset figures & logged EXP-043.\n",
            exp_status, proc.time()[["elapsed"]] - t0))
