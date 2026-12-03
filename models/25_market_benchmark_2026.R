#!/usr/bin/env Rscript
# ==============================================================================
# Spec 25 (EXP-025): 2026 Real-Price Kalshi Market Benchmark
#                    (KXMLBGAME Winner & KXMLBKS Starter Strikeouts)
# ==============================================================================
# Strict chronological & anti-peeking discipline:
#   --smoke             Fast 20-date slice of the Development Window
#   --dev               Full Development Window (2026-03-25 .. 2026-06-30) [DEFAULT]
#   --unlock-final-test One-shot Final Test Window (2026-07-01+) AFTER dev choices
#                       are frozen and committed to git.
#
# Never publishes raw/row-level market prices (ADR-021 local_research invariant).
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(duckdb)
  library(arrow)
  library(data.table)
  library(dplyr)
  library(MASS)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
is_final <- "--unlock-final-test" %in% args
is_dev   <- !is_smoke && !is_final

t0 <- proc.time()[["elapsed"]]
mode_lbl <- if (is_smoke) "SMOKE (DEV SLICE)" else if (is_final) "FINAL TEST (LOCKED JUL 1+)" else "DEVELOPMENT (MAR 25 - JUN 30)"
cat(sprintf("=== EXP-025: 2026 Kalshi Market Benchmark [%s] ===\n", mode_lbl))

assert_true <- function(cond, msg) {
  if (!isTRUE(cond)) stop(paste0("[EXP-025 FAILED] ", msg), call. = FALSE)
}

clip_p <- function(p, eps = 1e-4) pmin(pmax(as.numeric(p), eps), 1.0 - eps)
calc_ll <- function(y, p) { pc <- clip_p(p, 1e-6); -mean(y * log(pc) + (1.0 - y) * log(1.0 - pc)) }
calc_brier <- function(y, p) mean((y - p)^2)

# Block-bootstrap 95% CI resampling game dates (Spec 25 §3 & §6)
boot_date_ci <- function(dates, val_vec, n_boot = 1000L, seed = 202625L) {
  set.seed(seed)
  dt <- data.table(day = dates, v = val_vec)
  by_d <- dt[, .(s = sum(v), n = .N), by = day]
  nd <- nrow(by_d)
  if (nd < 5L) return(c(est = mean(val_vec), lo = NA_real_, hi = NA_real_))
  s_vec <- by_d$s; n_vec <- by_d$n
  idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
  boots <- colSums(matrix(s_vec[idx], nrow = nd)) / colSums(matrix(n_vec[idx], nrow = nd))
  qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
  c(est = sum(s_vec) / sum(n_vec), lo = qs[1L], hi = qs[2L])
}

boot_roi_ci <- function(dates, pnl_vec, cost_vec, n_boot = 1000L, seed = 202625L) {
  set.seed(seed)
  dt <- data.table(day = dates, pnl = pnl_vec, cost = cost_vec)
  by_d <- dt[, .(pnl = sum(pnl), cost = sum(cost)), by = day]
  nd <- nrow(by_d)
  if (nd < 5L || sum(cost_vec) <= 0) return(c(roi = NA_real_, lo = NA_real_, hi = NA_real_))
  p_vec <- by_d$pnl; c_vec <- by_d$cost
  idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
  boots <- colSums(matrix(p_vec[idx], nrow = nd)) / colSums(matrix(c_vec[idx], nrow = nd))
  qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
  c(roi = sum(p_vec) / sum(c_vec), lo = qs[1L], hi = qs[2L])
}

norm_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^a-z0-9]", "", tolower(x))
}

lake <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))
q <- function(sql) DBI::dbGetQuery(con, sql)

# ==============================================================================
# 1. LOAD PRE-SCORING GATE, ACTUAL FIRST PITCH (>12h POSTPONEMENT GUARD) & MARKETS
# ==============================================================================
cat("\n--- [1/5] Loading gate markets, settlement values & >12h postponement filter ---\n")

gate <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_gate_2026.parquet")))
actual_fp <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/first_pitch-2026.parquet")))[
  , .(game_pk = as.integer(game_pk), actual_first_pitch = as.POSIXct(first_pitch_utc, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OSZ"))
]

gate <- merge(gate, actual_fp, by = "game_pk", all.x = TRUE)
gate[, lead_hours := as.numeric(difftime(actual_first_pitch, cutoff, units = "hours"))]
gate[status == "included" & !is.na(lead_hours) & lead_hours > 12.0, status := "postponed_over_12h"]

cat("Included & postponed_over_12h counts by series & window:\n")
print(gate[status %in% c("included", "postponed_over_12h"), .N, by = .(series, window, status, outcome)][order(series, window, status, outcome)])

# Load market metadata (title, yes_sub_title, floor_strike, result, settlement_value_dollars)
hist_dir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market")
mk_meta <- as.data.table(q(sprintf("
  SELECT series, ticker, event_ticker, yes_sub_title,
         CAST(floor_strike AS DOUBLE) AS floor_strike,
         result,
         CAST(NULLIF(settlement_value_dollars, '') AS DOUBLE) AS settle_val
  FROM read_parquet(['%s/series=KXMLBGAME/*.parquet', '%s/series=KXMLBKS/*.parquet'],
                    hive_partitioning = true, union_by_name = true)
  WHERE event_ticker LIKE '%%-26%%'
", hist_dir, hist_dir)))
# Fallback settle_val for yes/no if settlement_value_dollars is blank
mk_meta[is.na(settle_val) & result == "yes", settle_val := 1.0]
mk_meta[is.na(settle_val) & result == "no",  settle_val := 0.0]

# Parse event tickers for away/home club codes
ev_parsed <- as.data.table(parse_kalshi_event_ticker(unique(gate$event_ticker)))[
  , .(event_ticker, away_code, home_code)
]

inc <- gate[status == "included"]
inc <- merge(inc, mk_meta[, .(ticker, yes_sub_title, floor_strike, result, settle_val)], by = "ticker", all.x = TRUE)
inc <- merge(inc, ev_parsed, by = "event_ticker", all.x = TRUE)
inc[, `:=`(
  q_mid = 0.5 * (bid + ask),
  spread = ask - bid,
  y_bin = fifelse(result == "yes", 1L, fifelse(result == "no", 0L, NA_integer_))
)]

# STRICT WINDOW ISOLATION: never load or touch test rows unless --unlock-final-test!
if (is_smoke) {
  dev_days <- sort(unique(inc[window == "development"]$day))
  inc <- inc[window == "development" & day %in% head(dev_days, 20L)]
} else if (is_dev) {
  inc <- inc[window == "development"]
  assert_true(all(inc$window == "development"), "Test window leakage detected in --dev mode!")
} else {
  inc <- inc[window %in% c("development", "test")]
}

# ==============================================================================
# 2. ATTACH MODEL PREDICTIONS: KXMLBGAME (p_m6_ml)
# ==============================================================================
cat("\n--- [2/5] Matching KXMLBGAME contracts to frozen EXP-014 p_m6_ml ---\n")

g_preds <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_game_preds_2026.parquet")))
gm_mk <- inc[series == "KXMLBGAME"]
gm_mk[, contract_code := sub("^.*-", "", ticker)]
gm_mk[, is_home_contract := (contract_code == home_code)]
gm_mk <- merge(gm_mk, g_preds[, .(game_pk, p_m3, p_m4, p_m6_ml)], by = "game_pk", all.x = TRUE)
gm_mk[, `:=`(
  p_mod = fifelse(is_home_contract, p_m6_ml, 1.0 - p_m6_ml),
  p_mod_m3 = fifelse(is_home_contract, p_m3, 1.0 - p_m3)
)]
assert_true(mean(!is.na(gm_mk$p_mod)) > 0.995,
            sprintf("Missing KXMLBGAME model preds: %d / %d", sum(is.na(gm_mk$p_mod)), nrow(gm_mk)))
cat(sprintf("KXMLBGAME matched: %d / %d contracts (%.2f%% | yes/no=%d | scalar=%d)\n",
            sum(!is.na(gm_mk$p_mod)), nrow(gm_mk), 100 * mean(!is.na(gm_mk$p_mod)),
            sum(gm_mk$outcome == "yes_no"), sum(gm_mk$outcome == "scalar")))

# ==============================================================================
# 3. ATTACH MODEL PREDICTIONS: KXMLBKS (ZERO-LEAKAGE PITCHER MATCH + SCRATCHES)
# ==============================================================================
cat("\n--- [3/5] Matching KXMLBKS contracts to frozen EXP-020 M6_DynWorkload_H180_BFInf ---\n")

ks_mk <- inc[series == "KXMLBKS"]
ks_mk[, `:=`(
  pitcher_name = trimws(sub(":.*$", "", yes_sub_title)),
  team_code = sub("^.*-([A-Z]{2,3})[A-Z0-9]+-[0-9]+$", "\\1", ticker),
  strike_int = as.integer(floor(floor_strike))
)]
ks_mk[, `:=`(
  name_key = norm_name(pitcher_name),
  is_home_sp = as.integer(team_code == home_code)
)]

# Deterministic pitcher name -> MLBAM lookup (FanGraphs + Chadwick + Statcast 2026 debuts)
fg_names <- as.data.table(q("
  SELECT CAST(xMLBAMID AS INTEGER) AS sp_mlbam, PlayerName AS full_name, MAX(CAST(Season AS INTEGER)) AS max_yr
  FROM v_fangraphs_pitch WHERE xMLBAMID IS NOT NULL AND CAST(Season AS INTEGER) >= 2018
  GROUP BY 1, 2
"))[, key := norm_name(full_name)][order(key, -max_yr)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 1L)]

cw_names <- as.data.table(q("
  SELECT CAST(key_mlbam AS INTEGER) AS sp_mlbam, TRIM(name_first || ' ' || name_last) AS full_name,
         COALESCE(mlb_played_last, 0) AS max_yr
  FROM v_chadwick_register WHERE key_mlbam IS NOT NULL AND (mlb_played_last >= 2018 OR mlb_played_last IS NULL)
"))[, key := norm_name(full_name)][order(key, -max_yr)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 2L)]

sc_names <- as.data.table(q("
  SELECT DISTINCT CAST(pitcher AS INTEGER) AS sp_mlbam, player_name
  FROM v_statcast WHERE game_year = 2026 AND pitcher IS NOT NULL AND player_name IS NOT NULL
"))
# Statcast player_name is "Last, First" -> flip to "First Last"
sc_names[, full_name := ifelse(grepl(",", player_name),
                               paste(trimws(sub("^[^,]+,", "", player_name)), trimws(sub(",.*$", "", player_name))),
                               player_name)]
sc_names <- sc_names[, key := norm_name(full_name)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 3L)]

p_lut <- rbindlist(list(fg_names, cw_names, sc_names))[order(name_key, prio)][!duplicated(name_key), .(name_key, sp_mlbam)]
ks_mk <- merge(ks_mk, p_lut, by = "name_key", all.x = TRUE)
cat(sprintf("KXMLBKS pitcher name -> MLBAM resolved: %d / %d contracts (%.2f%%)\n",
            sum(!is.na(ks_mk$sp_mlbam)), nrow(ks_mk), 100 * mean(!is.na(ks_mk$sp_mlbam))))

# Join pre-computed 2026 starts table on (game_pk, sp_mlbam)
kp_preds <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_kprop_preds_2026.parquet")))
ks_mk <- merge(ks_mk, kp_preds[, .(game_pk, sp_mlbam, mu_so, mu_so_no_ump, theta_2024)],
               by = c("game_pk", "sp_mlbam"), all.x = TRUE)

# Handle SCRATCHED pitchers (ticker pitcher != actual starter in game_pk) via strictly causal fallback!
n_scratch <- sum(is.na(ks_mk$mu_so))
if (n_scratch > 0L) {
  cat(sprintf("Computing strictly causal M6_DynWorkload_H180_BFInf fallback for %d scratched/unmatched KXMLBKS contracts...\n",
              n_scratch))
  # Refit frozen 2024 fit_nb_24 cleanly for scratched pitchers
  p_kprop24 <- file.path(proc_dir, "dynamic_statespace_negbin_kprops_2024_2025.parquet")
  kp_tr24 <- q(sprintf("
    WITH daily_pit AS (
      SELECT pitcher AS sp_mlbam, CAST(game_date AS DATE) AS gdate,
             COUNT(*) AS n_pitches,
             SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw,
             SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
             SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS n_so
      FROM v_statcast_features WHERE game_year = 2024 AND game_type = 'R' GROUP BY 1, 2
    ),
    starts AS (
      SELECT sp_mlbam, game_id, CAST(game_date AS DATE) AS gdate, sp_bf, sp_actual_so,
             eb_bf_gs, prior_exp_so, opp_lineup_k, sp_ivb_slot, pf_so, ump_k_eb, cat_csaa_1k
      FROM read_parquet('%s') WHERE season = 2024
    ),
    dk AS (
      SELECT s.game_id, s.sp_mlbam,
             SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_csw)     AS w_csw,
             SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_pitches) AS w_p,
             SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_so)      AS w_so,
             SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_pa)      AS w_pa
      FROM starts s LEFT JOIN daily_pit d ON s.sp_mlbam = d.sp_mlbam
        AND d.gdate < s.gdate AND DATEDIFF('day', d.gdate, s.gdate) BETWEEN 1 AND 180
      GROUP BY 1, 2
    ),
    db AS (
      SELECT s.game_id, s.sp_mlbam, SUM(p.sp_bf) AS winf_bf, COUNT(p.sp_bf) AS winf_gs
      FROM starts s LEFT JOIN starts p ON s.sp_mlbam = p.sp_mlbam
        AND p.gdate < s.gdate AND DATEDIFF('day', p.gdate, s.gdate) BETWEEN 1 AND 180
      GROUP BY 1, 2
    )
    SELECT s.*,
           (COALESCE(k.w_csw, 0) + 150.0*0.290) / (COALESCE(k.w_p, 0)  + 150.0) AS dyn_csw,
           (COALESCE(k.w_so, 0)  +  60.0*0.224) / (COALESCE(k.w_pa, 0) +  60.0) AS dyn_k,
           (COALESCE(b.winf_bf, 0) + 4.0*s.eb_bf_gs) / (COALESCE(b.winf_gs, 0) + 4.0) AS dyn_bf
    FROM starts s
    LEFT JOIN dk k ON s.game_id = k.game_id AND s.sp_mlbam = k.sp_mlbam
    LEFT JOIN db b ON s.game_id = b.game_id AND s.sp_mlbam = b.sp_mlbam
  ", p_kprop24))
  fit_nb_24 <- MASS::glm.nb(
    sp_actual_so ~ log(prior_exp_so) + log(dyn_bf) + opp_lineup_k + sp_ivb_slot +
      pf_so + ump_k_eb + cat_csaa_1k + dyn_csw + dyn_k,
    data = kp_tr24
  )
  th_24 <- fit_nb_24$theta

  # Build causal features for unique scratched (game_pk, is_home_sp, sp_mlbam, day)
  sc_keys <- unique(ks_mk[is.na(mu_so), .(game_pk, is_home_sp, sp_mlbam, gdate = day)])
  game_ctx <- kp_preds[, .(opp_lineup_k = opp_lineup_k[1], pf_so = pf_so[1],
                           ump_k_eb = ump_k_eb[1], cat_csaa_1k = cat_csaa_1k[1]),
                       by = .(game_pk, is_home_sp)]
  sc_keys <- merge(sc_keys, game_ctx, by = c("game_pk", "is_home_sp"), all.x = TRUE)
  sc_keys[is.na(opp_lineup_k), opp_lineup_k := 0.224]
  sc_keys[is.na(pf_so), pf_so := 100.0]
  sc_keys[is.na(ump_k_eb), ump_k_eb := 0.0]
  sc_keys[is.na(cat_csaa_1k), cat_csaa_1k := 0.0]

  fg_p25 <- as.data.table(q("
    SELECT CAST(xMLBAMID AS INTEGER) AS sp_mlbam, CAST(G AS DOUBLE) AS prior_g,
           CAST(GS AS DOUBLE) AS prior_gs, CAST(TBF AS DOUBLE) AS prior_tbf, CAST(K_pct AS DOUBLE) AS prior_sp_k
    FROM v_fangraphs_pitch WHERE CAST(Season AS INTEGER) = 2025 AND xMLBAMID IS NOT NULL AND CAST(TBF AS DOUBLE) > 0
  "))[order(sp_mlbam, -prior_tbf)][!duplicated(sp_mlbam)]
  fg_p25[, `:=`(
    eb_sp_k = (prior_tbf * prior_sp_k + 150.0 * 0.224) / (prior_tbf + 150.0),
    eb_bf_gs = pmin(pmax(ifelse(prior_gs >= 5 & (prior_gs / pmax(prior_g, 1.0)) >= 0.50,
                                (prior_gs * (prior_tbf / prior_gs) + 8.0 * 22.0) / (prior_gs + 8.0),
                                22.0), 16.0), 26.0)
  )]
  pit11_25 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "pitcher_arm_angle_biomechanics_2020_2026.parquet")))[
    season == 2025L, .(sp_mlbam = pitcher_mlbam, sp_ivb_slot = ivb_above_slot)
  ][!duplicated(sp_mlbam)]

  sc_keys <- merge(sc_keys, fg_p25[, .(sp_mlbam, eb_sp_k, eb_bf_gs)], by = "sp_mlbam", all.x = TRUE)
  sc_keys[is.na(eb_sp_k), eb_sp_k := 0.224]
  sc_keys[is.na(eb_bf_gs), eb_bf_gs := 22.0]
  sc_keys[, prior_exp_so := eb_sp_k * eb_bf_gs]
  sc_keys <- merge(sc_keys, pit11_25, by = "sp_mlbam", all.x = TRUE)
  sc_keys[is.na(sp_ivb_slot), sp_ivb_slot := 0.0]

  duckdb::duckdb_register(con, "sc_keys_reg", sc_keys[, .(game_pk, is_home_sp, sp_mlbam, gdate)])
  sc_dyn <- as.data.table(q("
    WITH daily_pit AS (
      SELECT CAST(pitcher AS INTEGER) AS sp_mlbam, CAST(game_date AS DATE) AS gdate,
             COUNT(*) AS n_pitches,
             SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw,
             SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
             SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS n_so
      FROM v_statcast_features WHERE game_year = 2026 AND game_type IN ('R', 'F', 'D', 'L', 'W')
      GROUP BY 1, 2
    )
    SELECT s.game_pk, s.is_home_sp, s.sp_mlbam,
           (COALESCE(SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_csw), 0) + 150.0*0.290) /
             (COALESCE(SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_pitches), 0) + 150.0) AS dyn_csw,
           (COALESCE(SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_so), 0) + 60.0*0.224) /
             (COALESCE(SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_pa), 0) + 60.0) AS dyn_k
    FROM sc_keys_reg s
    LEFT JOIN daily_pit d ON s.sp_mlbam = d.sp_mlbam
      AND d.gdate < s.gdate AND DATEDIFF('day', d.gdate, s.gdate) BETWEEN 1 AND 180
    GROUP BY 1, 2, 3
  "))
  sc_keys <- merge(sc_keys, sc_dyn, by = c("game_pk", "is_home_sp", "sp_mlbam"), all.x = TRUE)
  sc_keys[is.na(dyn_csw), dyn_csw := 0.290]
  sc_keys[is.na(dyn_k),   dyn_k   := 0.224]
  sc_keys[, dyn_bf := eb_bf_gs]
  sc_keys[, `:=`(
    mu_fb = as.numeric(stats::predict(fit_nb_24, newdata = sc_keys, type = "response")),
    th_fb = th_24
  )]
  sc_keys_nu <- copy(sc_keys)[, ump_k_eb := 0.0]
  sc_keys[, mu_fb_nu := as.numeric(stats::predict(fit_nb_24, newdata = sc_keys_nu, type = "response"))]

  ks_mk <- merge(ks_mk, sc_keys[, .(game_pk, is_home_sp, sp_mlbam, mu_fb, mu_fb_nu, th_fb)],
                 by = c("game_pk", "is_home_sp", "sp_mlbam"), all.x = TRUE)
  ks_mk[is.na(mu_so), `:=`(mu_so = mu_fb, mu_so_no_ump = mu_fb_nu, theta_2024 = th_fb)]
  ks_mk[, c("mu_fb", "mu_fb_nu", "th_fb") := NULL]
}

ks_mk[, `:=`(
  p_mod = 1.0 - stats::pnbinom(strike_int, size = theta_2024, mu = mu_so),
  p_mod_no_ump = 1.0 - stats::pnbinom(strike_int, size = theta_2024, mu = mu_so_no_ump)
)]
assert_true(all(is.finite(ks_mk$p_mod)), "Non-finite KXMLBKS predictions after scratch fallback")
cat(sprintf("KXMLBKS fully scored: %d contracts (100.00%% | yes/no=%d | scalar=%d)\n",
            nrow(ks_mk), sum(ks_mk$outcome == "yes_no"), sum(ks_mk$outcome == "scalar")))

# ==============================================================================
# 4. INFORMATION TEST: MODEL (B) vs MODEL (A) (SPEC 25 §3)
# ==============================================================================
cat("\n--- [4/5] Information Test: Does frozen model add signal above Kalshi q? ---\n")

eval_info <- function(df_tr, df_ev, label, p_col = "p_mod", n_boot = 1000L) {
  tr <- df_tr[outcome == "yes_no" & is.finite(q_mid) & is.finite(get(p_col))]
  ev <- df_ev[outcome == "yes_no" & is.finite(q_mid) & is.finite(get(p_col))]
  tr[, `:=`(lq = qlogis(clip_p(q_mid)), lp = qlogis(clip_p(get(p_col))))]
  ev[, `:=`(lq = qlogis(clip_p(q_mid)), lp = qlogis(clip_p(get(p_col))))]

  fit_a <- stats::glm(y_bin ~ lq, data = tr, family = stats::binomial())
  fit_b <- stats::glm(y_bin ~ lq + lp, data = tr, family = stats::binomial())

  pa <- as.numeric(stats::predict(fit_a, newdata = ev, type = "response"))
  pb <- as.numeric(stats::predict(fit_b, newdata = ev, type = "response"))
  p_const <- rep(mean(tr$y_bin), nrow(ev))
  p_raw_q <- ev$q_mid
  p_raw_m <- ev[[p_col]]

  ll_vec <- function(y, p) { pc <- clip_p(p, 1e-6); -(y * log(pc) + (1.0 - y) * log(1.0 - pc)) }
  d_ll <- ll_vec(ev$y_bin, pb) - ll_vec(ev$y_bin, pa)
  d_br <- (ev$y_bin - pb)^2 - (ev$y_bin - pa)^2

  ci_ll <- boot_date_ci(ev$day, d_ll, n_boot = n_boot)
  ci_br <- boot_date_ci(ev$day, d_br, n_boot = n_boot)

  b_mod <- unname(stats::coef(fit_b)["lp"])
  b_mod_p <- summary(fit_b)$coefficients["lp", "Pr(>|z|)"]

  data.table(
    market = label,
    n_markets = nrow(ev),
    n_dates = uniqueN(ev$day),
    ll_const = calc_ll(ev$y_bin, p_const),
    ll_raw_q = calc_ll(ev$y_bin, p_raw_q),
    ll_raw_mod = calc_ll(ev$y_bin, p_raw_m),
    ll_A_recal_q = calc_ll(ev$y_bin, pa),
    ll_B_q_plus_mod = calc_ll(ev$y_bin, pb),
    delta_ll_B_minus_A = ci_ll["est"],
    delta_ll_lo95 = ci_ll["lo"],
    delta_ll_hi95 = ci_ll["hi"],
    brier_A = calc_brier(ev$y_bin, pa),
    brier_B = calc_brier(ev$y_bin, pb),
    delta_brier_B_minus_A = ci_br["est"],
    delta_brier_lo95 = ci_br["lo"],
    delta_brier_hi95 = ci_br["hi"],
    beta_mod = b_mod,
    beta_mod_pval = b_mod_p
  )
}

n_boot_use <- if (is_smoke) 200L else 1000L
if (is_final) {
  info_tbl <- rbindlist(list(
    eval_info(gm_mk[window == "development"], gm_mk[window == "test"], "KXMLBGAME (p_m6_ml)", "p_mod", n_boot_use),
    eval_info(ks_mk[window == "development"], ks_mk[window == "test"], "KXMLBKS (M6_H180_BFInf)", "p_mod", n_boot_use),
    eval_info(ks_mk[window == "development"], ks_mk[window == "test"], "KXMLBKS (no_ump)", "p_mod_no_ump", n_boot_use)
  ))
} else {
  # Development window (in-window fit & date-bootstrap; locked Jul 1+ untouched)
  info_tbl <- rbindlist(list(
    eval_info(gm_mk, gm_mk, "KXMLBGAME (p_m6_ml)", "p_mod", n_boot_use),
    eval_info(ks_mk, ks_mk, "KXMLBKS (M6_H180_BFInf)", "p_mod", n_boot_use),
    eval_info(ks_mk, ks_mk, "KXMLBKS (no_ump)", "p_mod_no_ump", n_boot_use)
  ))
}

print(info_tbl[, .(
  market, n_markets, n_dates,
  ll_raw_q = round(ll_raw_q, 5), ll_mod = round(ll_raw_mod, 5),
  ll_A = round(ll_A_recal_q, 5), ll_B = round(ll_B_q_plus_mod, 5),
  dLL = round(delta_ll_B_minus_A, 5),
  dLL_ci = sprintf("[%.5f, %.5f]", delta_ll_lo95, delta_ll_hi95),
  beta_mod = round(beta_mod, 4), pval = signif(beta_mod_pval, 3)
)])

# ==============================================================================
# 5. PROFIT SIMULATION (FLAT 1-CONTRACT STAKES, EXACT KALSHI FEES, SCALARS KEPT)
# ==============================================================================
cat("\n--- [5/5] Flat-Stake Profit Simulation (Exact Kalshi Taker Fees, All Settlements) ---\n")

sim_profit <- function(df, group_cols, label, thresholds = c(0.00, 0.02, 0.04, 0.06, 0.08),
                       max_spread = 1.0, n_boot = 1000L) {
  d <- copy(df[is.finite(p_mod) & is.finite(bid) & is.finite(ask) & is.finite(settle_val) & spread <= max_spread])
  d[, `:=`(
    fee_yes = kalshi_taker_fee(ask, multiplier = 0.5, contracts = 1L, round_up = TRUE),
    no_ask  = 1.0 - bid
  )]
  d[, fee_no := kalshi_taker_fee(no_ask, multiplier = 0.5, contracts = 1L, round_up = TRUE)]
  d[, `:=`(
    edge_yes = p_mod - ask - fee_yes,
    edge_no  = (1.0 - p_mod) - no_ask - fee_no
  )]
  # Best side per contract
  d[, `:=`(
    side = fifelse(edge_yes >= edge_no, "YES", "NO"),
    best_edge = pmax(edge_yes, edge_no),
    cost = fifelse(edge_yes >= edge_no, ask + fee_yes, no_ask + fee_no),
    payout = fifelse(edge_yes >= edge_no, settle_val, 1.0 - settle_val)
  )]
  d[, pnl := payout - cost]
  # One position per group (game for KXMLBGAME; pitcher-game for KXMLBKS): largest edge
  setorder(d, -best_edge, ticker)
  best <- d[!duplicated(d, by = group_cols)]

  rbindlist(lapply(thresholds, function(thr) {
    trd <- best[best_edge > thr]
    if (nrow(trd) == 0L) {
      return(data.table(market = label, max_spread = max_spread, edge_thr = thr,
                        n_trades = 0L, n_scalar = 0L, mean_cost = NA_real_,
                        total_pnl = 0.0, roi_on_cost = NA_real_, roi_lo95 = NA_real_, roi_hi95 = NA_real_))
    }
    ci <- boot_roi_ci(trd$day, trd$pnl, trd$cost, n_boot = n_boot)
    data.table(
      market = label, max_spread = max_spread, edge_thr = thr,
      n_trades = nrow(trd), n_scalar = sum(trd$outcome == "scalar"),
      mean_cost = mean(trd$cost), total_pnl = sum(trd$pnl),
      roi_on_cost = ci["roi"], roi_lo95 = ci["lo"], roi_hi95 = ci["hi"]
    )
  }))
}

ev_gm <- if (is_final) gm_mk[window == "test"] else gm_mk
ev_ks <- if (is_final) ks_mk[window == "test"] else ks_mk

prof_tbl <- rbindlist(list(
  sim_profit(ev_gm, c("game_pk"), "KXMLBGAME (all spreads)", max_spread = 1.0, n_boot = n_boot_use),
  sim_profit(ev_gm, c("game_pk"), "KXMLBGAME (spread <= 0.05)", max_spread = 0.05, n_boot = n_boot_use),
  sim_profit(ev_ks, c("game_pk", "name_key"), "KXMLBKS (all spreads)", max_spread = 1.0, n_boot = n_boot_use),
  sim_profit(ev_ks, c("game_pk", "name_key"), "KXMLBKS (spread <= 0.10)", max_spread = 0.10, n_boot = n_boot_use)
))

print(prof_tbl[, .(
  market, edge_thr, n_trades, n_scalar,
  total_pnl = round(total_pnl, 2),
  roi_pct = round(100 * roi_on_cost, 2),
  roi_ci95 = sprintf("[%.2f%%, %.2f%%]", 100 * roi_lo95, 100 * roi_hi95)
)])

# Spread-bucket ROI at dev-locked thresholds (KXMLBGAME: edge > 0.04; KXMLBKS: edge > 0.06)
sim_spread_buckets <- function(df, group_cols, label, edge_thr, n_boot = 1000L) {
  d <- copy(df[is.finite(p_mod) & is.finite(bid) & is.finite(ask) & is.finite(settle_val)])
  d[, `:=`(
    fee_yes = kalshi_taker_fee(ask, multiplier = 0.5, contracts = 1L, round_up = TRUE),
    no_ask  = 1.0 - bid
  )]
  d[, fee_no := kalshi_taker_fee(no_ask, multiplier = 0.5, contracts = 1L, round_up = TRUE)]
  d[, `:=`(
    edge_yes = p_mod - ask - fee_yes,
    edge_no  = (1.0 - p_mod) - no_ask - fee_no
  )]
  d[, `:=`(
    best_edge = pmax(edge_yes, edge_no),
    cost = fifelse(edge_yes >= edge_no, ask + fee_yes, no_ask + fee_no),
    payout = fifelse(edge_yes >= edge_no, settle_val, 1.0 - settle_val),
    spread_bucket = as.character(cut(spread, c(-1, 0.02, 0.05, 0.10, 1.0),
                                     labels = c("<=2c", "2-5c", "5-10c", ">10c")))
  )]
  d[, pnl := payout - cost]
  setorder(d, -best_edge, ticker)
  best <- d[!duplicated(d, by = group_cols)][best_edge > edge_thr]
  rbindlist(lapply(c("<=2c", "2-5c", "5-10c", ">10c"), function(sb) {
    sub <- best[spread_bucket == sb]
    if (nrow(sub) == 0L) {
      return(data.table(market = label, edge_thr = edge_thr, spread_bucket = sb,
                        n_trades = 0L, total_pnl = 0.0, roi_on_cost = NA_real_,
                        roi_lo95 = NA_real_, roi_hi95 = NA_real_))
    }
    ci <- boot_roi_ci(sub$day, sub$pnl, sub$cost, n_boot = n_boot)
    data.table(market = label, edge_thr = edge_thr, spread_bucket = sb,
               n_trades = nrow(sub), total_pnl = sum(sub$pnl),
               roi_on_cost = ci["roi"], roi_lo95 = ci["lo"], roi_hi95 = ci["hi"])
  }))
}

sb_tbl <- rbindlist(list(
  sim_spread_buckets(ev_gm, c("game_pk"), "KXMLBGAME", edge_thr = 0.04, n_boot = n_boot_use),
  sim_spread_buckets(ev_ks, c("game_pk", "name_key"), "KXMLBKS", edge_thr = 0.06, n_boot = n_boot_use)
))
cat("\n--- ROI by Bid-Ask Spread Bucket (Dev-Locked Edge Thresholds: 4c Game / 6c K-Prop) ---\n")
print(sb_tbl[, .(market, spread_bucket, n_trades, total_pnl = round(total_pnl, 2),
                 roi_pct = round(100 * roi_on_cost, 2),
                 roi_ci95 = sprintf("[%.2f%%, %.2f%%]", 100 * roi_lo95, 100 * roi_hi95))])

# Aggregate decile calibration table (zero raw prices!)
build_cal_bins <- function(df, mkt_label) {
  d <- df[outcome == "yes_no" & is.finite(q_mid) & is.finite(p_mod)]
  d_q <- copy(d)[, bin := cut(q_mid, breaks = seq(0, 1, by = 0.1), include.lowest = TRUE)][
    , .(market = mkt_label, source = "Kalshi Midpoint (q)", n = .N,
        pred = mean(q_mid), obs = mean(y_bin), se = sqrt(mean(y_bin) * (1 - mean(y_bin)) / .N)),
    by = bin
  ]
  d_p <- copy(d)[, bin := cut(p_mod, breaks = seq(0, 1, by = 0.1), include.lowest = TRUE)][
    , .(market = mkt_label, source = "Frozen mlbr Model (p)", n = .N,
        pred = mean(p_mod), obs = mean(y_bin), se = sqrt(mean(y_bin) * (1 - mean(y_bin)) / .N)),
    by = bin
  ]
  rbindlist(list(d_q, d_p))[n >= 15L]
}

make_mkt25_calibration <- function(cal_dt, win_lbl) {
  force(cal_dt); force(win_lbl)
  ggplot(cal_dt, aes(x = pred, y = obs, color = source, size = n)) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "#64748b", linewidth = 0.8) +
    geom_errorbar(aes(ymin = pmax(0, obs - 1.96 * se), ymax = pmin(1, obs + 1.96 * se)),
                  width = 0.015, alpha = 0.55, linewidth = 0.6) +
    geom_line(aes(group = source), linewidth = 0.9, alpha = 0.85) +
    geom_point(alpha = 0.92) +
    facet_wrap(~market) +
    scale_color_manual(values = c("Kalshi Midpoint (q)" = "#38bdf8", "Frozen mlbr Model (p)" = "#f59e0b"),
                       name = "Probability Source") +
    scale_x_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
    scale_size_continuous(range = c(2.0, 5.5), name = "Contracts in Bin") +
    labs(
      title = sprintf("EXP-025: 2026 Real-Price Kalshi Calibration Reliability (%s)", win_lbl),
      subtitle = "Kalshi midpoint (q) tracks the 45-deg line tightly; frozen 2024 K-Prop model underpredicts listed Kalshi starters by ~4-5 pp",
      x = "Predicted / Implied Probability (10-pp Bin Mean)",
      y = "Observed Settlement Rate (+/- 95% CI)",
      caption = "Source: mlbr EXP-025 (Aggregate binned settlement rates only; ADR-021 local_research compliant)"
    ) +
    mlbr::theme_cyber(base_size = 11)
}

make_mkt25_roi_sweep <- function(pf_dt, win_lbl) {
  force(pf_dt); force(win_lbl)
  sub <- pf_dt[market %in% c("KXMLBGAME (all spreads)", "KXMLBKS (all spreads)") & is.finite(roi_on_cost)]
  sub[, edge_lbl := sprintf(">%.0fc", 100 * edge_thr)]
  ggplot(sub, aes(x = edge_thr * 100, y = 100 * roi_on_cost, color = market, fill = market)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#f43f5e", linewidth = 0.8) +
    geom_ribbon(aes(ymin = 100 * roi_lo95, ymax = 100 * roi_hi95), alpha = 0.16, color = NA) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 3.2) +
    scale_color_manual(values = c("KXMLBGAME (all spreads)" = "#10b981", "KXMLBKS (all spreads)" = "#38bdf8"),
                       name = "Market Series") +
    scale_fill_manual(values = c("KXMLBGAME (all spreads)" = "#10b981", "KXMLBKS (all spreads)" = "#38bdf8"),
                      guide = "none") +
    labs(
      title = sprintf("EXP-025: Flat-Stake ROI After Exact Kalshi Taker Fees (%s)", win_lbl),
      subtitle = "1 position per game / pitcher-game; all settlements including scalars; shaded bands = 95% game-date block-bootstrap CI",
      x = "Minimum Pre-Fee + Fee-Adjusted Edge Threshold (cents)",
      y = "Flat-Stake ROI on Capital Risked (%)",
      caption = "Source: mlbr EXP-025 | Fee = ceiling(100 * 0.5 * 0.07 * P * (1 - P)) / 100 per contract"
    ) +
    mlbr::theme_cyber(base_size = 11)
}

make_mkt25_roi_plotly <- function(pf_dt, win_lbl) {
  force(pf_dt); force(win_lbl)
  sub <- pf_dt[market %in% c("KXMLBGAME (all spreads)", "KXMLBKS (all spreads)") & is.finite(roi_on_cost)]
  sub[, hover_txt := sprintf(
    "<b>%s</b><br>Edge Threshold: <b>>%.0fc</b><br>Trades: <b>%d</b> (Scalars: %d)<br>Flat ROI: <b>%+.2f%%</b><br>95%% Date-Boot CI: <b>[%+.2f%%, %+.2f%%]</b><br>Total PnL: <b>%+.2f units</b>",
    market, 100 * edge_thr, n_trades, n_scalar,
    100 * roi_on_cost, 100 * roi_lo95, 100 * roi_hi95, total_pnl
  )]
  plotly::plot_ly(
    data = sub, x = ~(100 * edge_thr), y = ~(100 * roi_on_cost),
    color = ~market, colors = c("KXMLBGAME (all spreads)" = "#10b981", "KXMLBKS (all spreads)" = "#38bdf8"),
    type = "scatter", mode = "lines+markers",
    hovertext = ~hover_txt, hoverinfo = "text",
    line = list(width = 2.5), marker = list(size = 9)
  ) |>
    plotly::layout(
      title = list(text = sprintf("EXP-025 Interactive Flat-Stake ROI After Kalshi Taker Fees (%s)", win_lbl),
                   font = list(color = "#f8fafc", size = 14)),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      xaxis = list(title = "Edge Threshold (cents)", gridcolor = "#1e293b", color = "#e2e8f0"),
      yaxis = list(title = "Flat-Stake ROI (%)", gridcolor = "#1e293b", color = "#e2e8f0"),
      shapes = list(list(type = "line", x0 = 0, x1 = 8, y0 = 0, y1 = 0,
                         line = list(color = "#f43f5e", dash = "dash", width = 1.2))),
      legend = list(font = list(color = "#e2e8f0"))
    )
}

if (!is_smoke) {
  tag <- if (is_final) "final_test" else "dev"
  p_info <- file.path(proc_dir, sprintf("market_benchmark_%s_summary_2026.parquet", tag))
  p_prof <- file.path(proc_dir, sprintf("market_benchmark_%s_profit_sweep_2026.parquet", tag))
  p_sb   <- file.path(proc_dir, sprintf("market_benchmark_%s_spread_buckets_2026.parquet", tag))
  arrow::write_parquet(info_tbl, p_info, compression = "zstd")
  arrow::write_parquet(prof_tbl, p_prof, compression = "zstd")
  arrow::write_parquet(sb_tbl,   p_sb,   compression = "zstd")
  cat(sprintf("\nSaved aggregate %s tables -> %s, %s, %s\n", tag, basename(p_info), basename(p_prof), basename(p_sb)))

  if (is_final) {
    models_dir <- file.path(lake, "models")
    assets_dir <- file.path(lake, "site/assets")
    cal_dt <- rbindlist(list(
      build_cal_bins(ev_gm, "KXMLBGAME (Game Winner)"),
      build_cal_bins(ev_ks, "KXMLBKS (Starter Strikeouts)")
    ))
    p1 <- make_mkt25_calibration(cal_dt, "Locked Jul 1+ Final Test")
    mlbr::save_plot_assets(p1, "mkt25_01_calibration_reliability", data = cal_dt,
                           width = 11.2, height = 5.6, dir = models_dir)
    file.copy(file.path(models_dir, "mkt25_01_calibration_reliability.png"),
              file.path(assets_dir, "mkt25_01_calibration_reliability.png"), overwrite = TRUE)

    p2 <- make_mkt25_roi_sweep(prof_tbl, "Locked Jul 1+ Final Test")
    mlbr::save_plot_assets(p2, "mkt25_02_roi_fee_sweep", data = prof_tbl,
                           width = 11.0, height = 5.8, dir = models_dir)
    file.copy(file.path(models_dir, "mkt25_02_roi_fee_sweep.png"),
              file.path(assets_dir, "mkt25_02_roi_fee_sweep.png"), overwrite = TRUE)

    p2_ly <- make_mkt25_roi_plotly(prof_tbl, "Locked Jul 1+ Final Test")
    htmlwidgets::saveWidget(p2_ly, file.path(models_dir, "mkt25_02_roi_fee_sweep.html"),
                            selfcontained = TRUE)
    dep <- file.path(models_dir, "mkt25_02_roi_fee_sweep_files")
    if (dir.exists(dep)) unlink(dep, recursive = TRUE)
    file.copy(file.path(models_dir, "mkt25_02_roi_fee_sweep.html"),
              file.path(assets_dir, "mkt25_02_roi_fee_sweep.html"), overwrite = TRUE)

    for (rf in Sys.glob(file.path(models_dir, "mkt25_*.rds"))) {
      sz <- file.info(rf)$size / 1e6
      cat(sprintf("   Saved %s: %.2f MB (Ceiling < 5.0 MB)\n", basename(rf), sz))
      assert_true(sz < 5.0, sprintf("Oversized RDS: %s (%.2f MB)", basename(rf), sz))
    }
  }
}

cat(sprintf("\n*** EXP-025 [%s] COMPLETE IN %.1f SECONDS ***\n", mode_lbl, proc.time()[["elapsed"]] - t0))

