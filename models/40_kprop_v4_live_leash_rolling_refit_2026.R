#!/usr/bin/env Rscript
# ==============================================================================
# EXP-040: v4 K-Prop Stack (Rolling 2024-2025 Refit + Live Pitch-Count Leash,
#          Post-IL Rest & 30d CSW%) vs. Real 2026 Kalshi KXMLBKS Prices
# Spec: specs/40_kprop_v4_live_leash_rolling_refit_2026.md (ADR-038)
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

boot_date_ci <- function(dates, val_vec, n_boot = 1500L, seed = 202640L) {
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

boot_roi_ci <- function(dates, pnl_vec, cost_vec, n_boot = 1500L, seed = 202640L) {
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

cat("-> [1/6] Extracting strictly causal 2024-2026 pitch-count, rest & 30d CSW% features...\n")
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
stopifnot(nrow(kp_tr) == 9714L)

fit_k3 <- MASS::glm.nb(sp_actual_so ~ log(prior_exp_so) + log(dyn_bf) + opp_lineup_k + sp_ivb_slot +
                         pf_so + ump_k_eb + cat_csaa_1k + dyn_csw + dyn_k, data = kp_tr)
fit_k4 <- MASS::glm.nb(sp_actual_so ~ log(prior_exp_so) + log(dyn_bf) + opp_lineup_k + sp_ivb_slot +
                         pf_so + ump_k_eb + cat_csaa_1k + dyn_csw + dyn_k +
                         log(prev_pitches_ema) + is_post_il + is_short_rest + roll_csw_30d, data = kp_tr)
stopifnot(nobs(fit_k3) == nrow(kp_tr), nobs(fit_k4) == nrow(kp_tr))
cat(sprintf("   2024-2025 Training AIC: K3_Base = %.1f vs K4_LiveLeash = %.1f (delta = %+.1f)\n",
            AIC(fit_k3), AIC(fit_k4), AIC(fit_k4) - AIC(fit_k3)))
cat(sprintf("   K4 Leash Coefs: log(prev_pitches_ema)=%+.4f | is_post_il=%+.4f | is_short_rest=%+.4f | roll_csw_30d=%+.4f\n",
            coef(fit_k4)["log(prev_pitches_ema)"], coef(fit_k4)["is_post_il"],
            coef(fit_k4)["is_short_rest"], coef(fit_k4)["roll_csw_30d"]))
mu_bar_2425 <- mean(kp_tr$sp_actual_so, na.rm = TRUE)
bar_l_2425  <- mean(log(pmax(kp_tr$prior_exp_so, 0.5)), na.rm = TRUE)

cat("-> [2/6] Scoring 2026 starts with v4 models & causal online K-drift...\n")
kp26 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_kprop_preds_2026.parquet")))
kp26[, `:=`(season = 2026L, game_date = as.Date(game_date))]

duckdb::duckdb_register(con, "kp26_keys", kp26[, .(game_pk, sp_mlbam, game_date)])
csw30_26 <- as.data.table(q("
  WITH dp AS (
    SELECT CAST(pitcher AS INTEGER) AS sp_mlbam, CAST(game_date AS DATE) AS gdate,
           COUNT(*) AS n_pitches, SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw
    FROM v_statcast_features WHERE game_year = 2026 AND game_type IN ('R', 'F', 'D', 'L', 'W')
    GROUP BY 1, 2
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

so_2026 <- as.data.table(q("
  SELECT CAST(game_pk AS INTEGER) AS game_pk, CAST(pitcher AS INTEGER) AS sp_mlbam,
         SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS actual_so
  FROM v_statcast_features WHERE game_year = 2026 AND game_type IN ('R', 'F', 'D', 'L', 'W')
  GROUP BY 1, 2
"))
kp26 <- merge(kp26, so_2026, by = c("game_pk", "sp_mlbam"), all.x = TRUE)
kp26[is.na(actual_so), actual_so := 0L]
kp26[, `:=`(
  mu_k3_raw = as.numeric(predict(fit_k3, newdata = kp26, type = "response")),
  mu_k4_raw = as.numeric(predict(fit_k4, newdata = kp26, type = "response")),
  is_opener = as.integer(dyn_bf < 18.0)
)]

add_drift <- function(dt, mu_col, mu_bar, out_col) {
  d <- dt[, .(n_s = .N, sy = sum(actual_so), sm = sum(get(mu_col))), by = game_date]
  setorder(d, game_date)
  d[, `:=`(cy = shift(cumsum(sy), 1L, fill = 0.0), cm = shift(cumsum(sm), 1L, fill = 0.0))]
  d[, dt_val := log((cy + N0_PRIOR * mu_bar) / (cm + N0_PRIOR * mu_bar))]
  stopifnot(abs(d$dt_val[1]) < 1e-12)
  m <- merge(dt, d[, .(game_date, dt_val)], by = "game_date", all.x = TRUE)
  m[, (out_col) := get(mu_col) * exp(dt_val)]
  m[, dt_val := NULL]
  m
}

kp26 <- add_drift(kp26, "mu_so",     mean(kp_tr[season == 2024L, sp_actual_so]), "mu_k2_drift")
kp26 <- add_drift(kp26, "mu_k3_raw", mu_bar_2425, "mu_k3_drift")
kp26 <- add_drift(kp26, "mu_k4_raw", mu_bar_2425, "mu_k4_drift")

bar_l_24 <- mean(log(pmax(kp_tr[season == 2024L, prior_exp_so], 0.5)))
kp26[, `:=`(
  theta_v3 = pmin(pmax(exp(4.709 + 2.775 * (log(pmax(mu_so, 0.5)) - bar_l_24) - 1.565 * is_opener), 5.0), 500.0),
  theta_v4 = pmin(pmax(exp(4.709 + 2.775 * (log(pmax(mu_k4_raw, 0.5)) - bar_l_2425) - 1.565 * is_opener - 0.959 * is_post_il), 5.0), 500.0)
)]
cat(sprintf("   2026 Post-IL starts: %d (%.2f%%) | Short-rest starts: %d (%.2f%%)\n",
            sum(kp26$is_post_il), 100 * mean(kp26$is_post_il),
            sum(kp26$is_short_rest), 100 * mean(kp26$is_short_rest)))

cat("-> [3/6] Joining to 2026 real-price Kalshi KXMLBKS gate...\n")
gate <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_gate_2026.parquet")))
actual_fp <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/first_pitch-2026.parquet")))[
  , .(game_pk = as.integer(game_pk),
      actual_first_pitch = as.POSIXct(first_pitch_utc, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OSZ"))
]
gate <- merge(gate, actual_fp, by = "game_pk", all.x = TRUE)
gate[, lead_hours := as.numeric(difftime(actual_first_pitch, cutoff, units = "hours"))]
gate[status == "included" & !is.na(lead_hours) & lead_hours > 12.0, status := "postponed_over_12h"]

hist_dir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market")
mk_meta <- as.data.table(q(sprintf("
  SELECT series, ticker, event_ticker, yes_sub_title, CAST(floor_strike AS DOUBLE) AS floor_strike,
         result, CAST(NULLIF(settlement_value_dollars, '') AS DOUBLE) AS settle_val
  FROM read_parquet('%s/series=KXMLBKS/*.parquet', hive_partitioning = true, union_by_name = true)
  WHERE event_ticker LIKE '%%-26%%'
", hist_dir)))
mk_meta[is.na(settle_val) & result == "yes", settle_val := 1.0]
mk_meta[is.na(settle_val) & result == "no",  settle_val := 0.0]

ks <- merge(gate[series == "KXMLBKS" & status == "included"],
            mk_meta[, .(ticker, yes_sub_title, floor_strike, result, settle_val)], by = "ticker", all.x = TRUE)
ks[, `:=`(day = as.Date(day), q_mid = 0.5 * (bid + ask), spread = ask - bid,
          y_bin = fifelse(result == "yes", 1L, fifelse(result == "no", 0L, NA_integer_)),
          strike_int = as.integer(floor(floor_strike)),
          name_key = norm_name(trimws(sub(":.*$", "", yes_sub_title))))]

fg_names <- as.data.table(q("SELECT CAST(xMLBAMID AS INTEGER) AS sp_mlbam, PlayerName AS full_name, MAX(CAST(Season AS INTEGER)) AS max_yr FROM v_fangraphs_pitch WHERE xMLBAMID IS NOT NULL AND CAST(Season AS INTEGER) >= 2018 GROUP BY 1, 2"))[, key := norm_name(full_name)][order(key, -max_yr)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 1L)]
cw_names <- as.data.table(q("SELECT CAST(key_mlbam AS INTEGER) AS sp_mlbam, TRIM(name_first || ' ' || name_last) AS full_name, COALESCE(mlb_played_last, 0) AS max_yr FROM v_chadwick_register WHERE key_mlbam IS NOT NULL AND (mlb_played_last >= 2018 OR mlb_played_last IS NULL)"))[, key := norm_name(full_name)][order(key, -max_yr)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 2L)]
sc_names <- as.data.table(q("SELECT DISTINCT CAST(pitcher AS INTEGER) AS sp_mlbam, player_name FROM v_statcast WHERE game_year = 2026 AND pitcher IS NOT NULL AND player_name IS NOT NULL"))
sc_names[, full_name := ifelse(grepl(",", player_name), paste(trimws(sub("^[^,]+,", "", player_name)), trimws(sub(",.*$", "", player_name))), player_name)]
sc_names <- sc_names[, key := norm_name(full_name)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 3L)]
p_lut <- rbindlist(list(fg_names, cw_names, sc_names))[order(name_key, prio)][!duplicated(name_key), .(name_key, sp_mlbam)]

ks <- merge(ks, p_lut, by = "name_key", all.x = TRUE)
ks <- merge(ks, kp26[, .(game_pk, sp_mlbam, mu_so, mu_k2_drift, mu_k3_drift, mu_k4_drift, theta_2024, theta_v3, theta_v4, is_post_il)],
            by = c("game_pk", "sp_mlbam"), all.x = TRUE)

ks_m <- ks[!is.na(mu_so) & is.finite(q_mid) & is.finite(strike_int)]
if (is_smoke) {
  ks_m <- rbind(ks_m[window == "development"][seq_len(min(.N, 1500L))],
                ks_m[window == "test"][seq_len(min(.N, 2500L))])
}
ks_m[, `:=`(
  p_k0 = pnbinom(strike_int, size = theta_2024, mu = mu_so,       lower.tail = FALSE),
  p_k2 = pnbinom(strike_int, size = theta_v3,   mu = mu_k2_drift, lower.tail = FALSE),
  p_k3 = pnbinom(strike_int, size = theta_v3,   mu = mu_k3_drift, lower.tail = FALSE),
  p_k4 = pnbinom(strike_int, size = theta_v4,   mu = mu_k4_drift, lower.tail = FALSE)
)]
cat(sprintf("   Matched KXMLBKS contracts: Dev = %d | Test = %d\n",
            nrow(ks_m[window == "development"]), nrow(ks_m[window == "test"])))

cat("-> [4/6] Evaluating AC1 (v4 vs v3), AC2 (Info over q), and AC3 (Execution Surface)...\n")
dev_bin  <- ks_m[window == "development" & !is.na(y_bin)]
test_bin <- ks_m[window == "test"        & !is.na(y_bin)]

eval_spec <- function(tr, ev, label, p_col) {
  tr <- copy(tr); ev <- copy(ev)
  tr[, `:=`(lq = qlogis(clip_p(q_mid, 1e-4)), lp = qlogis(clip_p(get(p_col), 1e-4)))]
  ev[, `:=`(lq = qlogis(clip_p(q_mid, 1e-4)), lp = qlogis(clip_p(get(p_col), 1e-4)))]
  fit_a <- glm(y_bin ~ lq, data = tr, family = binomial())
  fit_b <- glm(y_bin ~ lq + lp, data = tr, family = binomial())
  pa <- as.numeric(predict(fit_a, newdata = ev, type = "response"))
  pb <- as.numeric(predict(fit_b, newdata = ev, type = "response"))
  ll_v <- function(y, p) { pc <- clip_p(p); -(y * log(pc) + (1 - y) * log(1 - pc)) }
  ci_ba <- boot_date_ci(ev$day, ll_v(ev$y_bin, pb) - ll_v(ev$y_bin, pa), n_boot = N_BOOT)
  ci_k2 <- boot_date_ci(ev$day, ll_v(ev$y_bin, ev[[p_col]]) - ll_v(ev$y_bin, ev$p_k2), n_boot = N_BOOT)
  tibble(
    model = label, n_test = nrow(ev), n_dates = uniqueN(ev$day),
    ll_raw_q = calc_ll(ev$y_bin, ev$q_mid), ll_raw_mod = calc_ll(ev$y_bin, ev[[p_col]]),
    delta_raw_vs_v3_bps = 1e4 * ci_k2["est"], delta_raw_lo_bps = 1e4 * ci_k2["lo"], delta_raw_hi_bps = 1e4 * ci_k2["hi"],
    bias_pp = 100.0 * (mean(ev[[p_col]]) - mean(ev$y_bin)),
    delta_BA_bps = 1e4 * ci_ba["est"], delta_BA_lo_bps = 1e4 * ci_ba["lo"], delta_BA_hi_bps = 1e4 * ci_ba["hi"],
    beta_mod = unname(coef(fit_b)["lp"]), beta_pval = summary(fit_b)$coefficients["lp", "Pr(>|z|)"]
  )
}

info_tbl <- bind_rows(
  eval_spec(dev_bin, test_bin, "K0_v1_EXP025 (2024 Global)",          "p_k0"),
  eval_spec(dev_bin, test_bin, "K2_v3_EXP038 (2024 Hetero+Drift)",    "p_k2"),
  eval_spec(dev_bin, test_bin, "K3_v4_Refit2425_Base",                "p_k3"),
  eval_spec(dev_bin, test_bin, "K4_v4_LiveLeash_Rest_Refit2425",      "p_k4")
)
print(info_tbl[, c("model", "n_test", "ll_raw_q", "ll_raw_mod", "delta_raw_vs_v3_bps",
                   "bias_pp", "delta_BA_bps", "delta_BA_lo_bps", "delta_BA_hi_bps")], width = 140)

test_all <- ks_m[window == "test" & is.finite(settle_val) & is.finite(bid) & is.finite(ask)]
sim_exec <- function(dt, p_col, mode_lbl, is_maker, markout = 0.0, edge_min = 0.04) {
  d <- copy(dt); d[, p_use := get(p_col)]
  if (is_maker) {
    d[, `:=`(entry_yes = pmin(q_mid + markout, 0.99), entry_no = pmin((1 - q_mid) + markout, 0.99),
             fee_yes = mlbr::kalshi_maker_fee(q_mid, contracts = 1L, round_up = TRUE),
             fee_no  = mlbr::kalshi_maker_fee(1 - q_mid, contracts = 1L, round_up = TRUE))]
    d[, `:=`(edge_yes = p_use - (q_mid + fee_yes), edge_no = (1 - p_use) - ((1 - q_mid) + fee_no))]
  } else {
    d[, `:=`(entry_yes = ask, entry_no = 1 - bid,
             fee_yes = mlbr::kalshi_taker_fee(ask, multiplier = 0.5, contracts = 1L, round_up = TRUE),
             fee_no  = mlbr::kalshi_taker_fee(1 - bid, multiplier = 0.5, contracts = 1L, round_up = TRUE))]
    d[, `:=`(edge_yes = p_use - (entry_yes + fee_yes), edge_no = (1 - p_use) - (entry_no + fee_no))]
  }
  d[, `:=`(best_side = fifelse(edge_yes >= edge_no, "YES", "NO"), best_edge = pmax(edge_yes, edge_no))]
  d <- d[best_edge > edge_min]
  if (nrow(d) == 0L) {
    return(tibble(policy = mode_lbl, model = p_col, markout_c = 100 * markout,
                  edge_min_c = 100 * edge_min, n_trades = 0L, n_dates = 0L,
                  total_pnl = 0.0, roi_pct = NA_real_, roi_lo_pct = NA_real_, roi_hi_pct = NA_real_))
  }
  setorder(d, game_pk, sp_mlbam, -best_edge)
  d <- d[!duplicated(d, by = c("game_pk", "sp_mlbam"))]
  d[, `:=`(cost = fifelse(best_side == "YES", entry_yes + fee_yes, entry_no + fee_no),
           pay  = fifelse(best_side == "YES", settle_val, 1 - settle_val))]
  d[, pnl := pay - cost]
  ci <- boot_roi_ci(d$day, d$pnl, d$cost, n_boot = N_BOOT)
  tibble(policy = mode_lbl, model = p_col, markout_c = 100 * markout,
         edge_min_c = 100 * edge_min, n_trades = nrow(d), n_dates = uniqueN(d$day),
         total_pnl = sum(d$pnl), roi_pct = 100 * ci["roi"],
         roi_lo_pct = 100 * ci["lo"], roi_hi_pct = 100 * ci["hi"])
}

exec_tbl <- bind_rows(
  sim_exec(test_all, "p_k2", "Taker @ Ask (P2 Single-Rung)", FALSE, 0.000, 0.04),
  sim_exec(test_all, "p_k3", "Taker @ Ask (P2 Single-Rung)", FALSE, 0.000, 0.04),
  sim_exec(test_all, "p_k4", "Taker @ Ask (P2 Single-Rung)", FALSE, 0.000, 0.04),
  sim_exec(test_all, "p_k4", "Taker @ Ask (P2 Single-Rung)", FALSE, 0.000, 0.06),
  sim_exec(test_all, "p_k4", "Maker @ Mid (P2 Single-Rung)", TRUE,  0.000, 0.04),
  sim_exec(test_all, "p_k4", "Maker @ Mid (P2 Single-Rung)", TRUE,  0.005, 0.04),
  sim_exec(test_all, "p_k4", "Maker @ Mid (P2 Single-Rung)", TRUE,  0.010, 0.04),
  sim_exec(test_all, "p_k4", "Maker @ Mid (P2 Single-Rung)", TRUE,  0.020, 0.04),
  sim_exec(test_all, "p_k2", "Maker @ Mid (P2 Single-Rung)", TRUE,  0.005, 0.04)
)
print(exec_tbl, width = 140)

r_k4  <- info_tbl[info_tbl$model == "K4_v4_LiveLeash_Rest_Refit2425", ]
r_ac3 <- exec_tbl[exec_tbl$policy == "Maker @ Mid (P2 Single-Rung)" &
                    exec_tbl$model == "p_k4" & abs(exec_tbl$markout_c - 0.5) < 1e-6, ]

ac1_pass  <- is.finite(r_k4$delta_raw_hi_bps) && (r_k4$delta_raw_hi_bps < 0)
ac2_pass  <- is.finite(r_k4$delta_BA_hi_bps)  && (r_k4$delta_BA_hi_bps < 0)
ac3_pass  <- is.finite(r_ac3$roi_lo_pct)      && (r_ac3$roi_lo_pct > 0)
deploy_ok <- ac1_pass && ac2_pass && ac3_pass

cat("\n=== Pre-Registered Gates (EXP-040) ===\n")
cat(sprintf("AC1 (v4 LiveLeash beats v3 on 2026 Test): %s (%+.2f bps [%+.2f, %+.2f])\n",
            ac1_pass, r_k4$delta_raw_vs_v3_bps, r_k4$delta_raw_lo_bps, r_k4$delta_raw_hi_bps))
cat(sprintf("AC2 (v4 Incremental Info over Kalshi q): %s (%+.2f bps [%+.2f, %+.2f])\n",
            ac2_pass, r_k4$delta_BA_bps, r_k4$delta_BA_lo_bps, r_k4$delta_BA_hi_bps))
cat(sprintf("AC3 (Maker @ Mid 0.5c P2 ROI > 0%%): %s (%+.2f%% [%+.2f%%, %+.2f%%], n=%d)\n",
            ac3_pass, r_ac3$roi_pct, r_ac3$roi_lo_pct, r_ac3$roi_hi_pct, r_ac3$n_trades))
cat(sprintf("FINAL LIVE DEPLOYMENT GATE (AC1 && AC2 && AC3): %s\n", deploy_ok))

if (is_smoke) {
  cat(sprintf("\nSMOKE PASS (%.1fs): EXP-040 pipeline verified cleanly.\n", proc.time()[["elapsed"]] - t0))
  quit(save = "no", status = 0L)
}

cat("-> [5/6] Saving aggregate Gold Parquets & 4-asset Dark Cyber figures...\n")
arrow::write_parquet(info_tbl, file.path(proc_dir, "kprop_v4_kalshi_2026_info_audit.parquet"))
arrow::write_parquet(exec_tbl, file.path(proc_dir, "kprop_v4_kalshi_2026_execution_surface.parquet"))

df_f1 <- bind_rows(
  tibble(model = "Real Kalshi Midpoint q", logloss = r_k4$ll_raw_q, grp = "Market Benchmark"),
  info_tbl |> transmute(model = model, logloss = ll_raw_mod, grp = "mlbr Model")
) |> mutate(model_f = factor(model, levels = rev(model)))

p1 <- ggplot(df_f1, aes(x = model_f, y = logloss, fill = grp)) +
  geom_col(width = 0.58, alpha = 0.92) +
  geom_text(aes(label = sprintf("%.5f", logloss)), hjust = -0.1, color = "#e2e8f0", size = 3.3) +
  coord_flip(ylim = c(0.45, max(df_f1$logloss) + 0.015)) +
  scale_fill_manual(values = c("Market Benchmark" = "#10b981", "mlbr Model" = "#38bdf8")) +
  labs(title = "EXP-040: K-Prop v1 -> v3 -> v4 (Live Leash + 2024-25 Refit) vs. Real 2026 Kalshi q",
       subtitle = sprintf("Locked 2026 Test Window (Jul 1+, n = %d contracts, %d dates) | Aggregate metrics only (ADR-021)",
                          r_k4$n_test, r_k4$n_dates),
       x = NULL, y = "Out-of-Sample Binary Log-Loss (lower = better)", fill = NULL) +
  mlbr::theme_cyber() + theme(legend.position = "bottom")

mlbr::save_plot_assets(p1, "kp40_01_v1_v3_v4_vs_kalshi_2026", data = df_f1, width = 10.8, height = 5.2, dir = models_dir)
file.copy(file.path(models_dir, "kp40_01_v1_v3_v4_vs_kalshi_2026.png"),
          file.path(assets_dir, "kp40_01_v1_v3_v4_vs_kalshi_2026.png"), overwrite = TRUE)

pl1 <- plotly::plot_ly(df_f1, y = ~model_f, x = ~logloss, color = ~grp,
                       colors = c("Market Benchmark" = "#10b981", "mlbr Model" = "#38bdf8"),
                       type = "bar", orientation = "h",
                       text = ~sprintf("%s<br>2026 Test LL: %.5f", model, logloss), hoverinfo = "text") |>
  plotly::layout(title = list(text = "EXP-040: 2026 KXMLBKS Test Log-Loss (v1 -> v3 -> v4 vs. Kalshi q)", font = list(color = "#e2e8f0", size = 15)),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 xaxis = list(title = "Test Log-Loss", range = c(0.46, max(df_f1$logloss) + 0.01), color = "#cbd5e1", gridcolor = "#1e293b"),
                 yaxis = list(title = "", color = "#cbd5e1", gridcolor = "#1e293b"),
                 legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1")))
htmlwidgets::saveWidget(pl1, file.path(models_dir, "kp40_01_v1_v3_v4_vs_kalshi_2026.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "kp40_01_v1_v3_v4_vs_kalshi_2026.html"),
          file.path(assets_dir, "kp40_01_v1_v3_v4_vs_kalshi_2026.html"), overwrite = TRUE)
unlink(file.path(models_dir, "kp40_01_v1_v3_v4_vs_kalshi_2026_files"), recursive = TRUE)

df_f2 <- exec_tbl |>
  mutate(lbl = sprintf("%s | %s (mk=%.1fc, e>%.0fc)", policy, model, markout_c, edge_min_c),
         lbl_f = factor(lbl, levels = rev(lbl)),
         pos_ci = ifelse(!is.na(roi_lo_pct) & roi_lo_pct > 0, "CI > 0%", "CI spans/below 0%"))

p2 <- ggplot(df_f2, aes(x = lbl_f, y = roi_pct, color = pos_ci)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.6) +
  geom_errorbar(aes(ymin = roi_lo_pct, ymax = roi_hi_pct), width = 0.25, linewidth = 0.85) +
  geom_point(size = 3.2) +
  geom_text(aes(y = roi_hi_pct, label = sprintf("%+.1f%% (n=%d)", roi_pct, n_trades)),
            hjust = -0.08, size = 3.0, color = "#cbd5e1") +
  coord_flip(ylim = c(min(df_f2$roi_lo_pct, na.rm = TRUE) - 4, max(df_f2$roi_hi_pct, na.rm = TRUE) + 12)) +
  scale_color_manual(values = c("CI > 0%" = "#10b981", "CI spans/below 0%" = "#38bdf8")) +
  labs(title = "EXP-040: Real 2026 Kalshi KXMLBKS v4 Execution Surface (P2 Single-Rung)",
       subtitle = "Locked 2026 Test Window (Jul 1+) | 95% game-date block-bootstrap CIs",
       x = NULL, y = "Net Realized ROI (%)", color = NULL) +
  mlbr::theme_cyber() + theme(legend.position = "bottom")

mlbr::save_plot_assets(p2, "kp40_02_v4_execution_and_leash_lift_2026", data = df_f2, width = 11.4, height = 5.8, dir = models_dir)
file.copy(file.path(models_dir, "kp40_02_v4_execution_and_leash_lift_2026.png"),
          file.path(assets_dir, "kp40_02_v4_execution_and_leash_lift_2026.png"), overwrite = TRUE)

pl2 <- plotly::plot_ly(df_f2, y = ~lbl_f, x = ~roi_pct, color = ~pos_ci,
                       colors = c("CI > 0%" = "#10b981", "CI spans/below 0%" = "#38bdf8"),
                       type = "scatter", mode = "markers",
                       error_x = list(type = "data", symmetric = FALSE,
                                      array = ~(roi_hi_pct - roi_pct), arrayminus = ~(roi_pct - roi_lo_pct)),
                       marker = list(size = 9),
                       text = ~sprintf("%s<br>Trades: %d (%d dates)<br>ROI: %+.2f%% [%+.2f%%, %+.2f%%]",
                                       lbl, n_trades, n_dates, roi_pct, roi_lo_pct, roi_hi_pct), hoverinfo = "text") |>
  plotly::layout(title = list(text = "EXP-040: Real 2026 KXMLBKS v4 Execution Surface (95% Date-Bootstrap CIs)", font = list(color = "#e2e8f0", size = 15)),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 xaxis = list(title = "Net Realized ROI (%)", color = "#cbd5e1", gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
                 yaxis = list(title = "", color = "#cbd5e1", gridcolor = "#1e293b"),
                 legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1")))
htmlwidgets::saveWidget(pl2, file.path(models_dir, "kp40_02_v4_execution_and_leash_lift_2026.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "kp40_02_v4_execution_and_leash_lift_2026.html"),
          file.path(assets_dir, "kp40_02_v4_execution_and_leash_lift_2026.html"), overwrite = TRUE)
unlink(file.path(models_dir, "kp40_02_v4_execution_and_leash_lift_2026_files"), recursive = TRUE)

rds1_mb <- file.info(file.path(models_dir, "kp40_01_v1_v3_v4_vs_kalshi_2026.rds"))$size / 1e6
rds2_mb <- file.info(file.path(models_dir, "kp40_02_v4_execution_and_leash_lift_2026.rds"))$size / 1e6
cat(sprintf("Saved RDS sizes: kp40_01 = %.2f MB | kp40_02 = %.2f MB\n", rds1_mb, rds2_mb))
stopifnot(rds1_mb < 5 && rds2_mb < 5)

cat("-> [6/6] Logging EXP-040 to experiments/registry.json...\n")
exp_status <- if (deploy_ok) "VALIDATED" else "REJECTED"

mlbr::lake_log_experiment(
  id = "EXP-040-KPROP-V4-LIVE-LEASH-ROLLING-REFIT-2026",
  title = "v4 K-Prop Stack (Rolling 2024-2025 Refit + Live Pitch-Count Leash, Post-IL Rest & 30d CSW%) vs. Real 2026 Kalshi KXMLBKS Prices",
  tier = 5L, status = exp_status,
  summary = sprintf(
    "Evaluated v4 K-Prop stack (2024-2025 refit n=9,714 + causal prev_pitches_ema, is_post_il, is_short_rest, roll_csw_30d) on real 2026 Kalshi KXMLBKS Test Window (n=%d contracts, %d dates). 2024-2025 AIC improved %+.1f. AC1 (v4 raw LL vs v3): %s (%+.2f bps [%+.2f, %+.2f], LL %.5f -> %.5f vs Kalshi q %.5f). AC2 (incremental info over q): %s (%+.2f bps [%+.2f, %+.2f]). AC3 (Maker @ Mid 0.5c P2 ROI > 0%%): %s (%+.2f%% [%+.2f%%, %+.2f%%], n=%d). Live deployment: %s.",
    r_k4$n_test, r_k4$n_dates, AIC(fit_k4) - AIC(fit_k3),
    ac1_pass, r_k4$delta_raw_vs_v3_bps, r_k4$delta_raw_lo_bps, r_k4$delta_raw_hi_bps,
    info_tbl$ll_raw_mod[2], r_k4$ll_raw_mod, r_k4$ll_raw_q,
    ac2_pass, r_k4$delta_BA_bps, r_k4$delta_BA_lo_bps, r_k4$delta_BA_hi_bps,
    ac3_pass, r_ac3$roi_pct, r_ac3$roi_lo_pct, r_ac3$roi_hi_pct, r_ac3$n_trades,
    if (deploy_ok) "APPROVED" else "REJECTED"
  ),
  hypotheses = c(
    "AC1: v4 (2024-2025 refit + causal pitch-count leash, post-IL rest & 30d CSW%) beats v3 raw LL on 2026 Kalshi KXMLBKS Test.",
    "AC2: v4 adds statistically significant incremental information over real Kalshi midpoint q (Model B vs A).",
    "AC3: Maker @ Mid (0.5c markout, P2_Best_Single_Rung, edge > 4c) achieves 95% CI ROI > 0% on real 2026 Kalshi quotes."
  ),
  formulas = list(v4_kprop = "log(mu) = M6 + b_p*log(prev_pitches_ema) + b_il*I(days_rest>=15) + b_sr*I(days_rest<=4) + b_csw*roll_csw_30d"),
  features = c("prev_pitches_ema", "is_post_il", "is_short_rest", "roll_csw_30d", "dyn_bf", "delta_t"),
  metrics = list(
    train_n_2425 = nrow(kp_tr), train_aic_delta = round(AIC(fit_k4) - AIC(fit_k3), 2),
    n_test = r_k4$n_test, ll_kalshi_q = round(r_k4$ll_raw_q, 5),
    ll_v3_k2 = round(info_tbl$ll_raw_mod[2], 5), ll_v4_k3 = round(info_tbl$ll_raw_mod[3], 5),
    ll_v4_k4 = round(r_k4$ll_raw_mod, 5), delta_v4_vs_v3_bps = round(r_k4$delta_raw_vs_v3_bps, 2),
    delta_BA_bps = round(r_k4$delta_BA_bps, 2), maker_p2_roi_pct = round(r_ac3$roi_pct, 2),
    maker_p2_lo_pct = round(r_ac3$roi_lo_pct, 2), maker_p2_hi_pct = round(r_ac3$roi_hi_pct, 2),
    ac1_pass = ac1_pass, ac2_pass = ac2_pass, ac3_pass = ac3_pass, deploy_live = deploy_ok
  ),
  artifacts = list(
    spec = "specs/40_kprop_v4_live_leash_rolling_refit_2026.md",
    script = "models/40_kprop_v4_live_leash_rolling_refit_2026.R",
    info = "data/processed/kprop_v4_kalshi_2026_info_audit.parquet",
    exec = "data/processed/kprop_v4_kalshi_2026_execution_surface.parquet",
    study = "site/analyses/40_kprop_v4_live_leash_rolling_refit_2026.qmd",
    workbook = "workbooks/lab40_kprop_v4_live_leash_rolling_refit_2026_workbook.R"
  )
)

cat(sprintf("\nFULL PASS (%s, %.1fs): Saved aggregate Gold Parquets, 4-asset figures, and logged EXP-040.\n",
            exp_status, proc.time()[["elapsed"]] - t0))
