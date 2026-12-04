#!/usr/bin/env Rscript
# ==============================================================================
# EXP-041: Pre-Game Market-Efficiency Curve & Closing Line Value (CLV) Audit
#          Across 2026 Kalshi KXMLBKS 1-Minute Candles (t0-12h .. t0-30m)
# Spec: specs/41_kalshi_opening_vs_closing_clv_2026.md (ADR-039)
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
calc_ll <- function(y, p) { pc <- clip_p(p); -mean(y * log(pc) + (1 - y) * log(1 - pc)) }
norm_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^a-z0-9]", "", tolower(x))
}

boot_date_ci <- function(dates, val_vec, n_boot = 1500L, seed = 202641L) {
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

boot_roi_ci <- function(dates, pnl_vec, cost_vec, n_boot = 1500L, seed = 202641L) {
  set.seed(seed)
  dt <- data.table(day = dates, pnl = pnl_vec, cost = cost_vec)
  by_d <- dt[, .(pnl = sum(pnl), cost = sum(cost)), by = day]
  nd <- nrow(by_d)
  if (nd < 5L || sum(cost_vec) <= 0) return(c(roi = NA_real_, lo = NA_real_, hi = NA_real_))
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
  s[, `:=`(is_post_il = as.integer(!is.na(days_rest) & days_rest >= 15L),
           is_short_rest = as.integer(!is.na(days_rest) & days_rest <= 4L))]
  s
}

lake <- mlbr::default_lake(); proc_dir <- file.path(lake, "data/processed")
models_dir <- file.path(lake, "models"); assets_dir <- file.path(lake, "site/assets")
dir.create(assets_dir, showWarnings = FALSE, recursive = TRUE)
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))
q <- function(sql) DBI::dbGetQuery(con, sql)

# 1. Fit K4_v4_LiveLeash_Rest_Refit2425 strictly on 2024-2025 (zero 2026 training)
cat("-> [1/5] Fitting K4_v4_LiveLeash on 2024-2025 & scoring 2026 starts...\n")
daily_pit <- as.data.table(q("
  SELECT CAST(game_year AS INTEGER) AS season, CAST(pitcher AS INTEGER) AS sp_mlbam,
         CAST(game_date AS DATE) AS gdate, COUNT(*) AS n_pitches,
         SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw,
         SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
         SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS n_so
  FROM v_statcast_features WHERE game_year IN (2024, 2025, 2026) AND game_type IN ('R', 'F', 'D', 'L', 'W')
  GROUP BY 1, 2, 3
"))

p_kp2425 <- file.path(proc_dir, "dynamic_statespace_negbin_kprops_2024_2025.parquet")
kp_tr <- as.data.table(q(sprintf("
  WITH daily_pit AS (
    SELECT CAST(game_year AS INTEGER) AS season, CAST(pitcher AS INTEGER) AS sp_mlbam,
           CAST(game_date AS DATE) AS gdate, COUNT(*) AS n_pitches,
           SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw,
           SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
           SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS n_so
    FROM v_statcast_features WHERE game_year IN (2024, 2025) AND game_type = 'R' GROUP BY 1, 2, 3
  ),
  starts AS (
    SELECT CAST(season AS INTEGER) AS season, CAST(sp_mlbam AS INTEGER) AS sp_mlbam,
           game_id, CAST(game_date AS DATE) AS game_date, sp_bf, sp_actual_so,
           eb_bf_gs, prior_exp_so, opp_lineup_k, sp_ivb_slot, pf_so, ump_k_eb, cat_csaa_1k
    FROM read_parquet('%s') WHERE season IN (2024, 2025)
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
  )
  SELECT s.*,
         (COALESCE(k.w_csw, 0) + 150.0*0.290) / (COALESCE(k.w_p, 0)  + 150.0) AS dyn_csw,
         (COALESCE(k.w_so, 0)  +  60.0*0.224) / (COALESCE(k.w_pa, 0) +  60.0) AS dyn_k,
         (COALESCE(b.winf_bf, 0) + 4.0*s.eb_bf_gs) / (COALESCE(b.winf_gs, 0) + 4.0) AS dyn_bf,
         (COALESCE(k.csw30, 0) + 150.0*0.290) / (COALESCE(k.p30, 0) + 150.0) AS roll_csw_30d
  FROM starts s
  LEFT JOIN dk k ON s.season = k.season AND s.game_id = k.game_id AND s.sp_mlbam = k.sp_mlbam
  LEFT JOIN db b ON s.season = b.season AND s.game_id = b.game_id AND s.sp_mlbam = b.sp_mlbam
", p_kp2425)))
kp_tr <- add_causal_leash_features(kp_tr, daily_pit[season %in% c(2024L, 2025L)])
fit_k4 <- MASS::glm.nb(sp_actual_so ~ log(prior_exp_so) + log(dyn_bf) + opp_lineup_k + sp_ivb_slot +
                         pf_so + ump_k_eb + cat_csaa_1k + dyn_csw + dyn_k +
                         log(prev_pitches_ema) + is_post_il + is_short_rest + roll_csw_30d, data = kp_tr)
mu_bar_2425 <- mean(kp_tr$sp_actual_so, na.rm = TRUE)
bar_l_2425  <- mean(log(pmax(kp_tr$prior_exp_so, 0.5)), na.rm = TRUE)

kp26 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_kprop_preds_2026.parquet")))
kp26[, `:=`(season = 2026L, game_date = as.Date(game_date))]
duckdb::duckdb_register(con, "kp26_keys", kp26[, .(game_pk, sp_mlbam, game_date)])
csw30_26 <- as.data.table(q("
  WITH dp AS (
    SELECT CAST(pitcher AS INTEGER) AS sp_mlbam, CAST(game_date AS DATE) AS gdate,
           COUNT(*) AS n_pitches, SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw
    FROM v_statcast_features WHERE game_year = 2026 AND game_type IN ('R', 'F', 'D', 'L', 'W') GROUP BY 1, 2
  )
  SELECT k.game_pk, k.sp_mlbam,
         (COALESCE(SUM(d.n_csw), 0) + 150.0*0.290) / (COALESCE(SUM(d.n_pitches), 0) + 150.0) AS roll_csw_30d
  FROM kp26_keys k LEFT JOIN dp d ON k.sp_mlbam = d.sp_mlbam
    AND d.gdate < k.game_date AND DATEDIFF('day', d.gdate, k.game_date) BETWEEN 1 AND 30
  GROUP BY 1, 2
"))
kp26 <- merge(kp26, csw30_26, by = c("game_pk", "sp_mlbam"), all.x = TRUE)
kp26[is.na(roll_csw_30d), roll_csw_30d := 0.290]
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

# 2. Extract 4 Pre-Game Entry Horizons (H12, H06, H02, H005) in One DuckDB Scan
cat("-> [2/5] Scanning 2026 KXMLBKS 1-minute candles across 4 pre-game horizons...\n")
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

# Single-pass multi-horizon arg_max extraction (last valid candle in each 30-min window)
candles_4h <- as.data.table(q(sprintf("
  WITH raw_c AS (
    SELECT c.ticker,
           CAST(c.ts AS BIGINT) AS ts,
           CAST(coalesce(nullif(c.yes_bid_close_dollars, ''), c.yes_bid_close) AS DOUBLE) AS b,
           CAST(coalesce(nullif(c.yes_ask_close_dollars, ''), c.yes_ask_close) AS DOUBLE) AS a,
           g.t0_ep
    FROM read_parquet('%s/*.parquet') c
    JOIN ks_gate_reg g ON c.ticker = g.ticker
    WHERE CAST(c.ts AS BIGINT) BETWEEN g.t0_ep - 45000 AND g.t0_ep - 1800
  )
  SELECT ticker,
    arg_max(b, ts) FILTER (WHERE ts BETWEEN t0_ep - 45000 AND t0_ep - 43200 AND b IS NOT NULL AND a IS NOT NULL) AS bid_12h,
    arg_max(a, ts) FILTER (WHERE ts BETWEEN t0_ep - 45000 AND t0_ep - 43200 AND b IS NOT NULL AND a IS NOT NULL) AS ask_12h,
    arg_max(b, ts) FILTER (WHERE ts BETWEEN t0_ep - 23400 AND t0_ep - 21600 AND b IS NOT NULL AND a IS NOT NULL) AS bid_6h,
    arg_max(a, ts) FILTER (WHERE ts BETWEEN t0_ep - 23400 AND t0_ep - 21600 AND b IS NOT NULL AND a IS NOT NULL) AS ask_6h,
    arg_max(b, ts) FILTER (WHERE ts BETWEEN t0_ep - 9000  AND t0_ep - 7200  AND b IS NOT NULL AND a IS NOT NULL) AS bid_2h,
    arg_max(a, ts) FILTER (WHERE ts BETWEEN t0_ep - 9000  AND t0_ep - 7200  AND b IS NOT NULL AND a IS NOT NULL) AS ask_2h,
    arg_max(b, ts) FILTER (WHERE ts BETWEEN t0_ep - 3600  AND t0_ep - 1800  AND b IS NOT NULL AND a IS NOT NULL) AS bid_05h,
    arg_max(a, ts) FILTER (WHERE ts BETWEEN t0_ep - 3600  AND t0_ep - 1800  AND b IS NOT NULL AND a IS NOT NULL) AS ask_05h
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

ks <- merge(ks_g[, .(ticker, game_pk, day = as.Date(day), window, bid_close_gate = bid, ask_close_gate = ask)],
            candles_4h, by = "ticker", all.x = TRUE)
ks <- merge(ks, mk_meta, by = "ticker", all.x = TRUE)
ks[, `:=`(
  q_close = 0.5 * (bid_close_gate + ask_close_gate),
  y_bin = fifelse(result == "yes", 1L, fifelse(result == "no", 0L, NA_integer_)),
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
ks <- ks[!is.na(mu_k4_drift) & is.finite(strike_int) & is.finite(q_close)]
ks[, p_k4 := pnbinom(strike_int, size = theta_v4, mu = mu_k4_drift, lower.tail = FALSE)]

# 3. Evaluate Efficiency, Incremental Info, CLV & Maker ROI at Each Horizon
cat("-> [3/5] Computing Efficiency, Info (B-A), CLV & Maker ROI across 4 horizons...\n")
horizons <- list(
  list(id = "H12 (t0 - 12h)",   hrs = 12.0, b = "bid_12h", a = "ask_12h"),
  list(id = "H06 (t0 - 6h)",    hrs = 6.0,  b = "bid_6h",  a = "ask_6h"),
  list(id = "H02 (t0 - 2h)",    hrs = 2.0,  b = "bid_2h",  a = "ask_2h"),
  list(id = "H005 (t0 - 30m)",  hrs = 0.5,  b = "bid_05h", a = "ask_05h")
)

res_rows <- lapply(horizons, function(h) {
  d <- copy(ks[is.finite(get(h$b)) & is.finite(get(h$a)) & get(h$a) >= get(h$b)])
  d[, `:=`(bid_h = get(h$b), ask_h = get(h$a))]
  d[, `:=`(q_h = 0.5 * (bid_h + ask_h), sp_h = ask_h - bid_h)]
  d <- d[q_h > 0.01 & q_h < 0.99]

  tr <- d[window == "development" & !is.na(y_bin)]
  ev <- d[window == "test"        & !is.na(y_bin)]
  if (nrow(tr) < 50L || nrow(ev) < 50L) return(NULL)

  tr[, `:=`(lq = qlogis(clip_p(q_h, 1e-4)), lp = qlogis(clip_p(p_k4, 1e-4)))]
  ev[, `:=`(lq = qlogis(clip_p(q_h, 1e-4)), lp = qlogis(clip_p(p_k4, 1e-4)))]
  fit_a <- glm(y_bin ~ lq, data = tr, family = binomial())
  fit_b <- glm(y_bin ~ lq + lp, data = tr, family = binomial())
  pa <- as.numeric(predict(fit_a, newdata = ev, type = "response"))
  pb <- as.numeric(predict(fit_b, newdata = ev, type = "response"))
  ll_v <- function(y, p) { pc <- clip_p(p); -(y * log(pc) + (1 - y) * log(1 - pc)) }
  ci_ba <- boot_date_ci(ev$day, ll_v(ev$y_bin, pb) - ll_v(ev$y_bin, pa), n_boot = N_BOOT)

  # P2_Best_Single_Rung Maker @ Mid (0.5c markout, edge > 4c) + CLV vs q_close
  ev_all <- copy(d[window == "test" & is.finite(settle_val)])
  ev_all[, `:=`(
    fee_yes = mlbr::kalshi_maker_fee(q_h, contracts = 1L, round_up = TRUE),
    fee_no  = mlbr::kalshi_maker_fee(1 - q_h, contracts = 1L, round_up = TRUE)
  )]
  ev_all[, `:=`(
    edge_yes = p_k4 - (q_h + fee_yes),
    edge_no  = (1 - p_k4) - ((1 - q_h) + fee_no)
  )]
  ev_all[, `:=`(best_side = fifelse(edge_yes >= edge_no, "YES", "NO"),
                best_edge = pmax(edge_yes, edge_no))]
  trd <- ev_all[best_edge > 0.04]
  setorder(trd, game_pk, sp_mlbam, -best_edge)
  trd <- trd[!duplicated(trd, by = c("game_pk", "sp_mlbam"))]

  trd[, `:=`(
    clv_c = 100.0 * fifelse(best_side == "YES", q_close - q_h, q_h - q_close),
    cost  = fifelse(best_side == "YES", pmin(q_h + 0.005, 0.99) + fee_yes,
                                        pmin((1 - q_h) + 0.005, 0.99) + fee_no),
    pay   = fifelse(best_side == "YES", settle_val, 1 - settle_val)
  )]
  trd[, pnl := pay - cost]

  ci_clv <- boot_date_ci(trd$day, trd$clv_c, n_boot = N_BOOT)
  ci_roi <- boot_roi_ci(trd$day, trd$pnl, trd$cost, n_boot = N_BOOT)

  tibble(
    horizon = h$id, hours_pre = h$hrs,
    n_test = nrow(ev), n_dates = uniqueN(ev$day),
    ll_q_h = calc_ll(ev$y_bin, ev$q_h),
    ll_k4  = calc_ll(ev$y_bin, ev$p_k4),
    med_spread_c = 100.0 * median(ev$sp_h, na.rm = TRUE),
    delta_BA_bps = 1e4 * ci_ba["est"], delta_BA_lo = 1e4 * ci_ba["lo"], delta_BA_hi = 1e4 * ci_ba["hi"],
    n_trades = nrow(trd),
    clv_c = ci_clv["est"], clv_lo_c = ci_clv["lo"], clv_hi_c = ci_clv["hi"],
    maker_roi_pct = 100 * ci_roi["roi"], maker_lo_pct = 100 * ci_roi["lo"], maker_hi_pct = 100 * ci_roi["hi"]
  )
})
res_tbl <- bind_rows(res_rows)
print(res_tbl[, c("horizon", "n_test", "ll_q_h", "ll_k4", "med_spread_c",
                  "delta_BA_bps", "clv_c", "maker_roi_pct")], width = 140)

pre_close <- res_tbl[res_tbl$hours_pre > 0.5, ]
ac1_pass <- any(pre_close$delta_BA_hi < 0, na.rm = TRUE)
ac2_pass <- any(pre_close$delta_BA_hi < 0 & pre_close$clv_lo_c > 0, na.rm = TRUE)
ac3_pass <- any(pre_close$delta_BA_hi < 0 & pre_close$clv_lo_c > 0 & pre_close$maker_lo_pct > 0, na.rm = TRUE)
cat(sprintf("\n=== Pre-Registered Gates (EXP-041) ===\nAC1 (Early Info): %s | AC2 (+CLV): %s | AC3 (+Maker ROI): %s\n",
            ac1_pass, ac2_pass, ac3_pass))

if (is_smoke) {
  cat(sprintf("\nSMOKE PASS (%.1fs): EXP-041 pipeline verified cleanly.\n", proc.time()[["elapsed"]] - t0))
  quit(save = "no", status = 0L)
}

# 4. Save Aggregate Parquet & 4-Asset Dark Cyber Figures
cat("-> [4/5] Saving aggregate Gold Parquet & 4-asset Dark Cyber figures...\n")
arrow::write_parquet(res_tbl, file.path(proc_dir, "kalshi_2026_horizon_efficiency_clv.parquet"))

df_f1 <- res_tbl |> mutate(h_f = factor(horizon, levels = horizon))
p1 <- ggplot(df_f1, aes(x = h_f)) +
  geom_line(aes(y = ll_q_h, group = 1, color = "Kalshi Midpoint q_h"), linewidth = 1.2) +
  geom_point(aes(y = ll_q_h, color = "Kalshi Midpoint q_h"), size = 3.5) +
  geom_line(aes(y = ll_k4, group = 1, color = "mlbr v4 K4_LiveLeash"), linewidth = 1.1, linetype = "dashed") +
  geom_point(aes(y = ll_k4, color = "mlbr v4 K4_LiveLeash"), size = 3.2) +
  geom_text(aes(y = ll_q_h, label = sprintf("%.4f\n(sp=%.1fc)", ll_q_h, med_spread_c)),
            vjust = -0.6, color = "#10b981", size = 3.1) +
  scale_color_manual(values = c("Kalshi Midpoint q_h" = "#10b981", "mlbr v4 K4_LiveLeash" = "#38bdf8")) +
  coord_cartesian(ylim = c(min(df_f1$ll_q_h) - 0.008, max(df_f1$ll_k4) + 0.014)) +
  labs(title = "EXP-041: 2026 Kalshi KXMLBKS Market-Efficiency Curve (t0 - 12h to t0 - 30m)",
       subtitle = "Test Window (Jul 1+) | Kalshi midpoint Log-Loss & median bid-ask spread vs. mlbr v4",
       x = "Pre-Game Entry Horizon", y = "Test Binary Log-Loss (lower = sharper)", color = NULL) +
  mlbr::theme_cyber() + theme(legend.position = "bottom")

mlbr::save_plot_assets(p1, "clv41_01_market_efficiency_and_spread_curve", data = df_f1, width = 10.6, height = 5.4, dir = models_dir)
file.copy(file.path(models_dir, "clv41_01_market_efficiency_and_spread_curve.png"),
          file.path(assets_dir, "clv41_01_market_efficiency_and_spread_curve.png"), overwrite = TRUE)

pl1 <- plotly::plot_ly(df_f1, x = ~h_f) |>
  plotly::add_trace(y = ~ll_q_h, name = "Kalshi Midpoint q_h", type = "scatter", mode = "lines+markers",
                    line = list(color = "#10b981", width = 3), marker = list(size = 9),
                    text = ~sprintf("%s<br>n=%d<br>Kalshi LL: %.5f<br>Med Spread: %.1fc", horizon, n_test, ll_q_h, med_spread_c), hoverinfo = "text") |>
  plotly::add_trace(y = ~ll_k4, name = "mlbr v4 K4_LiveLeash", type = "scatter", mode = "lines+markers",
                    line = list(color = "#38bdf8", width = 2.5, dash = "dash"), marker = list(size = 8),
                    text = ~sprintf("%s<br>v4 K4 LL: %.5f<br>dLL(B-A): %+.2f bps", horizon, ll_k4, delta_BA_bps), hoverinfo = "text") |>
  plotly::layout(title = list(text = "EXP-041: 2026 KXMLBKS Market-Efficiency Curve", font = list(color = "#e2e8f0", size = 15)),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 xaxis = list(title = "Pre-Game Horizon", color = "#cbd5e1", gridcolor = "#1e293b"),
                 yaxis = list(title = "Test Log-Loss", color = "#cbd5e1", gridcolor = "#1e293b"),
                 legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1")))
htmlwidgets::saveWidget(pl1, file.path(models_dir, "clv41_01_market_efficiency_and_spread_curve.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "clv41_01_market_efficiency_and_spread_curve.html"),
          file.path(assets_dir, "clv41_01_market_efficiency_and_spread_curve.html"), overwrite = TRUE)
unlink(file.path(models_dir, "clv41_01_market_efficiency_and_spread_curve_files"), recursive = TRUE)

p2 <- ggplot(df_f1, aes(x = h_f, y = maker_roi_pct)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.6) +
  geom_errorbar(aes(ymin = maker_lo_pct, ymax = maker_hi_pct), width = 0.22, color = "#38bdf8", linewidth = 0.9) +
  geom_point(size = 3.5, color = "#10b981") +
  geom_text(aes(y = maker_hi_pct, label = sprintf("ROI %+.1f%%\nCLV %+.2fc (n=%d)", maker_roi_pct, clv_c, n_trades)),
            vjust = -0.35, color = "#e2e8f0", size = 3.0) +
  coord_cartesian(ylim = c(min(df_f1$maker_lo_pct, na.rm = TRUE) - 3, max(df_f1$maker_hi_pct, na.rm = TRUE) + 6)) +
  labs(title = "EXP-041: Horizon CLV & Maker @ Mid (0.5c, P2 Single-Rung) Net ROI Across Entry Times",
       subtitle = "Locked 2026 Test Window (Jul 1+) | 95% game-date block-bootstrap CIs",
       x = "Pre-Game Entry Horizon", y = "Maker @ Mid Net ROI (%)") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p2, "clv41_02_horizon_clv_and_maker_roi_2026", data = df_f1, width = 10.6, height = 5.4, dir = models_dir)
file.copy(file.path(models_dir, "clv41_02_horizon_clv_and_maker_roi_2026.png"),
          file.path(assets_dir, "clv41_02_horizon_clv_and_maker_roi_2026.png"), overwrite = TRUE)

pl2 <- plotly::plot_ly(df_f1, x = ~h_f, y = ~maker_roi_pct, type = "scatter", mode = "markers",
                       error_y = list(type = "data", symmetric = FALSE,
                                      array = ~(maker_hi_pct - maker_roi_pct), arrayminus = ~(maker_roi_pct - maker_lo_pct)),
                       marker = list(size = 10, color = "#10b981"),
                       text = ~sprintf("%s<br>Trades: %d<br>CLV: %+.2fc [%+.2f, %+.2f]<br>Maker ROI: %+.2f%% [%+.2f%%, %+.2f%%]",
                                       horizon, n_trades, clv_c, clv_lo_c, clv_hi_c, maker_roi_pct, maker_lo_pct, maker_hi_pct),
                       hoverinfo = "text") |>
  plotly::layout(title = list(text = "EXP-041: Horizon CLV & Maker @ Mid Net ROI (2026 Test)", font = list(color = "#e2e8f0", size = 15)),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 xaxis = list(title = "Pre-Game Horizon", color = "#cbd5e1", gridcolor = "#1e293b"),
                 yaxis = list(title = "Maker @ Mid Net ROI (%)", color = "#cbd5e1", gridcolor = "#1e293b", zerolinecolor = "#f43f5e"))
htmlwidgets::saveWidget(pl2, file.path(models_dir, "clv41_02_horizon_clv_and_maker_roi_2026.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "clv41_02_horizon_clv_and_maker_roi_2026.html"),
          file.path(assets_dir, "clv41_02_horizon_clv_and_maker_roi_2026.html"), overwrite = TRUE)
unlink(file.path(models_dir, "clv41_02_horizon_clv_and_maker_roi_2026_files"), recursive = TRUE)

# 5. Log EXP-041
cat("-> [5/5] Logging EXP-041 to experiments/registry.json...\n")
exp_status <- if (ac1_pass && ac2_pass && ac3_pass) "VALIDATED" else "REJECTED"
mlbr::lake_log_experiment(
  id = "EXP-041-KALSHI-OPENING-VS-CLOSING-CLV-2026",
  title = "Pre-Game Market-Efficiency Curve & Closing Line Value (CLV) Audit Across 2026 Kalshi KXMLBKS Candles",
  tier = 5L, status = exp_status,
  summary = sprintf(
    "Audited 2026 Kalshi KXMLBKS 1-minute candles across 4 pre-game horizons (t0-12h, t0-6h, t0-2h, t0-30m) using v4 K4_LiveLeash. Kalshi midpoint LL tightened from %.4f (H12) to %.4f (H005); AC1=%s, AC2=%s, AC3=%s.",
    res_tbl$ll_q_h[1], tail(res_tbl$ll_q_h, 1), ac1_pass, ac2_pass, ac3_pass
  ),
  hypotheses = c(
    "AC1: K4_v4_LiveLeash adds incremental information over early-day Kalshi midpoints (H12/H06/H02).",
    "AC2: Early-day P2_Best_Single_Rung entries capture statistically positive CLV vs closing q_close.",
    "AC3: Early-day Maker @ Mid (0.5c) achieves 95% CI ROI > 0%."
  ),
  formulas = list(clv = "CLV_i = side_i * (q_close - q_h) in cents"),
  features = c("q_12h", "q_6h", "q_2h", "q_close", "p_k4"),
  metrics = list(
    h12_ll_q = round(res_tbl$ll_q_h[1], 5), h005_ll_q = round(tail(res_tbl$ll_q_h, 1), 5),
    h12_clv_c = round(res_tbl$clv_c[1], 3), h06_clv_c = round(res_tbl$clv_c[2], 3),
    ac1_pass = ac1_pass, ac2_pass = ac2_pass, ac3_pass = ac3_pass
  ),
  artifacts = list(
    spec = "specs/41_kalshi_opening_vs_closing_clv_2026.md",
    script = "models/41_kalshi_opening_vs_closing_clv_2026.R",
    gold = "data/processed/kalshi_2026_horizon_efficiency_clv.parquet",
    study = "site/analyses/41_kalshi_opening_vs_closing_clv_2026.qmd",
    workbook = "workbooks/lab41_kalshi_opening_vs_closing_clv_2026_workbook.R"
  )
)
cat(sprintf("\nFULL PASS (%s, %.1fs): Saved aggregate Gold Parquet, 4-asset figures, and logged EXP-041.\n",
            exp_status, proc.time()[["elapsed"]] - t0))
